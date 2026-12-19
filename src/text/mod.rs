//! Text diffing utilities.
use alloc::borrow::{Borrow, ToOwned};
use alloc::collections::BinaryHeap;
use alloc::string::String;
use alloc::vec;
use alloc::vec::Vec;
use core::cmp::Reverse;
use core::hash::{Hash, Hasher};
use core::ops::{Index, Range};
use core::time::Duration;

mod abstraction;
mod indent;
#[cfg(feature = "inline")]
mod inline;
mod utils;

pub use self::abstraction::{DiffInput, DiffableStr, DiffableStrRef, IntoDiffInput};
#[cfg(feature = "inline")]
pub use self::inline::{InlineChange, InlineChangeMode, InlineChangeOptions};

use self::indent::{apply_indent_heuristic, line_indent};
use self::utils::{QuickSeqRatio, upper_seq_ratio};
use crate::algorithms::utils::{common_prefix_len, common_suffix_len};
use crate::algorithms::{
    Capture, Compact, DiffHook, IdentifyDistinct, NoFinishHook, Replace, diff_deadline,
    diff_with_anchors, find_anchors,
};
use crate::deadline_support::{Instant, duration_to_deadline};
use crate::udiff::UnifiedDiff;
use crate::{
    Algorithm, Change, ChangeTag, DiffOp, DiffTag, capture_diff_deadline, diff_ratio,
    group_diff_ops,
};

#[derive(Debug, Clone, Copy)]
enum Deadline {
    Absolute(Instant),
    Relative(Duration),
}

impl Deadline {
    fn into_instant(self) -> Option<Instant> {
        match self {
            Deadline::Absolute(instant) => Some(instant),
            Deadline::Relative(duration) => duration_to_deadline(duration),
        }
    }
}

/// Controls how whitespace is treated when comparing lines.
///
/// This setting only affects line diffs created with
/// [`TextDiffConfig::diff_lines`]. Original lines are retained for rendering.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
#[non_exhaustive]
pub enum WhitespaceMode {
    /// Compare whitespace exactly.
    ///
    /// This is the default.
    #[default]
    Exact,
    /// Ignore changes in the amount of whitespace, like Git's `-b` option.
    ///
    /// Runs of spaces, tabs, or line-ending characters compare as a single
    /// space, and trailing whitespace is ignored.
    IgnoreChanges,
    /// Ignore all spaces, tabs, and line-ending characters, like Git's `-w`
    /// option.
    IgnoreAll,
}

fn is_git_whitespace(byte: u8) -> bool {
    matches!(byte, b' ' | b'\t' | b'\r' | b'\n')
}

#[derive(Clone, Copy)]
pub(crate) struct WhitespaceKey<'a> {
    pub(crate) bytes: &'a [u8],
    pub(crate) mode: WhitespaceMode,
}

impl WhitespaceKey<'_> {
    fn iter(&self) -> WhitespaceIter<'_> {
        WhitespaceIter {
            bytes: self.bytes,
            mode: self.mode,
            position: 0,
        }
    }
}

impl PartialEq for WhitespaceKey<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.iter().eq(other.iter())
    }
}

impl Eq for WhitespaceKey<'_> {}

impl Hash for WhitespaceKey<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        let mut len = 0usize;
        for byte in self.iter() {
            byte.hash(state);
            len += 1;
        }
        len.hash(state);
    }
}

struct WhitespaceIter<'a> {
    bytes: &'a [u8],
    mode: WhitespaceMode,
    position: usize,
}

impl Iterator for WhitespaceIter<'_> {
    type Item = u8;

    fn next(&mut self) -> Option<Self::Item> {
        match self.mode {
            WhitespaceMode::Exact => {
                let byte = self.bytes.get(self.position).copied()?;
                self.position += 1;
                Some(byte)
            }
            WhitespaceMode::IgnoreAll => {
                while let Some(&byte) = self.bytes.get(self.position) {
                    self.position += 1;
                    if !is_git_whitespace(byte) {
                        return Some(byte);
                    }
                }
                None
            }
            WhitespaceMode::IgnoreChanges => {
                let &byte = self.bytes.get(self.position)?;
                self.position += 1;
                if !is_git_whitespace(byte) {
                    return Some(byte);
                }

                while self
                    .bytes
                    .get(self.position)
                    .copied()
                    .is_some_and(is_git_whitespace)
                {
                    self.position += 1;
                }

                // Git's -b behavior ignores trailing whitespace while
                // retaining a single separator for other whitespace runs.
                (self.position < self.bytes.len()).then_some(b' ')
            }
        }
    }
}

pub(crate) enum TextDiffSide<'a, T: DiffableStr + ?Sized> {
    BorrowedTokens(Vec<&'a T>),
    OwnedTokens(Vec<<T as ToOwned>::Owned>),
}

impl<'a, T: DiffableStr + ?Sized> TextDiffSide<'a, T> {
    pub(crate) fn from_tokenized(
        input: DiffInput<'a, T>,
        tokenize: impl FnOnce(&T) -> Vec<&T>,
    ) -> Self {
        match input {
            DiffInput::Borrowed(value) => TextDiffSide::BorrowedTokens(tokenize(value)),
            DiffInput::Owned(value) => {
                let tokens = tokenize(value.borrow())
                    .into_iter()
                    .map(ToOwned::to_owned)
                    .collect();
                TextDiffSide::OwnedTokens(tokens)
            }
        }
    }

    fn from_slices(slices: &[&'a T]) -> Self {
        TextDiffSide::BorrowedTokens(slices.to_vec())
    }

    pub(crate) fn len(&self) -> usize {
        match self {
            TextDiffSide::BorrowedTokens(slices) => slices.len(),
            TextDiffSide::OwnedTokens(slices) => slices.len(),
        }
    }

    pub(crate) fn get(&self, index: usize) -> Option<&T> {
        match self {
            TextDiffSide::BorrowedTokens(slices) => slices.get(index).copied(),
            TextDiffSide::OwnedTokens(slices) => slices.get(index).map(Borrow::borrow),
        }
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &T> {
        (0..self.len()).map(|idx| self.get(idx).expect("slice out of bounds"))
    }
}

impl<T: DiffableStr + ?Sized> Index<usize> for TextDiffSide<'_, T> {
    type Output = T;

    fn index(&self, index: usize) -> &Self::Output {
        self.get(index).expect("slice out of bounds")
    }
}

/// Iterator for [`TextDiff::iter_changes`].
pub struct TextChangesIter<'diff, 'old, 'new, T: DiffableStr + ?Sized> {
    diff: &'diff TextDiff<'old, 'new, T>,
    old_range: Range<usize>,
    new_range: Range<usize>,
    old_index: usize,
    new_index: usize,
    old_i: usize,
    new_i: usize,
    tag: DiffTag,
}

impl<'diff, 'old, 'new, T: DiffableStr + ?Sized> TextChangesIter<'diff, 'old, 'new, T> {
    fn new(diff: &'diff TextDiff<'old, 'new, T>, op: &DiffOp) -> Self {
        let (tag, old_range, new_range) = op.as_tag_tuple();
        let old_index = old_range.start;
        let new_index = new_range.start;
        let old_i = old_range.start;
        let new_i = new_range.start;
        TextChangesIter {
            diff,
            old_range,
            new_range,
            old_index,
            new_index,
            old_i,
            new_i,
            tag,
        }
    }
}

impl<'diff, 'old, 'new, T: DiffableStr + ?Sized> Iterator
    for TextChangesIter<'diff, 'old, 'new, T>
{
    type Item = Change<&'diff T>;

    fn next(&mut self) -> Option<Self::Item> {
        match self.tag {
            DiffTag::Equal => {
                if self.old_i < self.old_range.end {
                    let value = if self.diff.whitespace_mode == WhitespaceMode::Exact {
                        self.diff
                            .old_side()
                            .get(self.old_i)
                            .expect("diff operation old range out of bounds")
                    } else {
                        // Validate both sides, but render whitespace-equivalent
                        // context from the new side to match Git's behavior.
                        self.diff
                            .old_side()
                            .get(self.old_i)
                            .expect("diff operation old range out of bounds");
                        self.diff
                            .new_side()
                            .get(self.new_i)
                            .expect("diff operation new range out of bounds")
                    };
                    self.old_i += 1;
                    self.new_i += 1;
                    self.old_index += 1;
                    self.new_index += 1;
                    Some(Change {
                        tag: ChangeTag::Equal,
                        old_index: Some(self.old_index - 1),
                        new_index: Some(self.new_index - 1),
                        value,
                    })
                } else {
                    None
                }
            }
            DiffTag::Delete => {
                if self.old_i < self.old_range.end {
                    let value = self
                        .diff
                        .old_side()
                        .get(self.old_i)
                        .expect("diff operation old range out of bounds");
                    self.old_i += 1;
                    self.old_index += 1;
                    Some(Change {
                        tag: ChangeTag::Delete,
                        old_index: Some(self.old_index - 1),
                        new_index: None,
                        value,
                    })
                } else {
                    None
                }
            }
            DiffTag::Insert => {
                if self.new_i < self.new_range.end {
                    let value = self
                        .diff
                        .new_side()
                        .get(self.new_i)
                        .expect("diff operation new range out of bounds");
                    self.new_i += 1;
                    self.new_index += 1;
                    Some(Change {
                        tag: ChangeTag::Insert,
                        old_index: None,
                        new_index: Some(self.new_index - 1),
                        value,
                    })
                } else {
                    None
                }
            }
            DiffTag::Replace => {
                if self.old_i < self.old_range.end {
                    let value = self
                        .diff
                        .old_side()
                        .get(self.old_i)
                        .expect("diff operation old range out of bounds");
                    self.old_i += 1;
                    self.old_index += 1;
                    Some(Change {
                        tag: ChangeTag::Delete,
                        old_index: Some(self.old_index - 1),
                        new_index: None,
                        value,
                    })
                } else if self.new_i < self.new_range.end {
                    let value = self
                        .diff
                        .new_side()
                        .get(self.new_i)
                        .expect("diff operation new range out of bounds");
                    self.new_i += 1;
                    self.new_index += 1;
                    Some(Change {
                        tag: ChangeTag::Insert,
                        old_index: None,
                        new_index: Some(self.new_index - 1),
                        value,
                    })
                } else {
                    None
                }
            }
        }
    }
}

/// A builder type config for more complex uses of [`TextDiff`].
///
/// Requires the `text` feature.
#[derive(Clone, Debug, Default)]
pub struct TextDiffConfig {
    algorithm: Algorithm,
    newline_terminated: Option<bool>,
    deadline: Option<Deadline>,
    whitespace_mode: WhitespaceMode,
    anchors: Vec<String>,
    indent_heuristic: bool,
}

impl TextDiffConfig {
    /// Creates a default text diff configuration.
    pub const fn new() -> Self {
        TextDiffConfig {
            algorithm: Algorithm::Myers,
            newline_terminated: None,
            deadline: None,
            whitespace_mode: WhitespaceMode::Exact,
            anchors: Vec::new(),
            indent_heuristic: false,
        }
    }

    /// Changes the algorithm.
    ///
    /// The default algorithm is [`Algorithm::Myers`].
    pub fn algorithm(&mut self, alg: Algorithm) -> &mut Self {
        self.algorithm = alg;
        self
    }

    /// Sets a deadline for the diff operation.
    ///
    /// By default a diff will take as long as it takes.  For certain diff
    /// algorithms like Myers', Patience and Hunt a maximum running time can be
    /// defined after which the algorithm gives up and approximates.
    pub fn deadline(&mut self, deadline: Instant) -> &mut Self {
        self.deadline = Some(Deadline::Absolute(deadline));
        self
    }

    /// Sets a timeout for thediff operation.
    ///
    /// This is like [`deadline`](Self::deadline) but accepts a duration.
    pub fn timeout(&mut self, timeout: Duration) -> &mut Self {
        self.deadline = Some(Deadline::Relative(timeout));
        self
    }

    /// Changes the newline termination flag.
    ///
    /// The default is automatic based on input.  This flag controls the
    /// behavior of [`TextDiff::iter_changes`] and unified diff generation
    /// with regards to newlines.  When the flag is set to `false` (which
    /// is the default) then newlines are added.  Otherwise the newlines
    /// from the source sequences are reused.
    pub fn newline_terminated(&mut self, yes: bool) -> &mut Self {
        self.newline_terminated = Some(yes);
        self
    }

    /// Changes how whitespace is compared in line diffs.
    ///
    /// The default is [`WhitespaceMode::Exact`]. This setting only affects
    /// [`diff_lines`](Self::diff_lines); other tokenization modes always compare
    /// whitespace exactly.
    ///
    /// ```rust
    /// use similar::{TextDiff, WhitespaceMode};
    ///
    /// let diff = TextDiff::configure()
    ///     .whitespace_mode(WhitespaceMode::IgnoreChanges)
    ///     .diff_lines("  unchanged\n", "    unchanged\n");
    /// assert!(diff.ops().iter().all(|op| op.tag() == similar::DiffTag::Equal));
    /// ```
    pub fn whitespace_mode(&mut self, mode: WhitespaceMode) -> &mut Self {
        self.whitespace_mode = mode;
        self
    }

    /// Keeps lines starting with `prefix` aligned in line diffs.
    ///
    /// This works like `git diff --anchored=<text>`: a line that starts with
    /// `prefix` and occurs exactly once in both the old and the new text is
    /// never shown as deleted or inserted.  Instead the lines around it are.
    /// This is useful when code was moved around a known line such as a
    /// function signature.  Can be called multiple times to add more
    /// anchors.
    ///
    /// Unlike git, anchors are not limited to the patience algorithm: the
    /// configured [`algorithm`](Self::algorithm) diffs the lines between the
    /// anchors.  If anchors were reordered, the largest set of anchors that
    /// kept their relative order is used.  The anchor is matched against the
    /// raw line, independent of the [`WhitespaceMode`].
    ///
    /// This setting only affects [`diff_lines`](Self::diff_lines).  See
    /// [`diff_anchored`](crate::algorithms::diff_anchored) for the lower
    /// level API.
    ///
    /// ```rust
    /// use similar::{ChangeTag, TextDiff};
    ///
    /// let old = "a\nb\nc\nfn main() {}\n";
    /// let new = "fn main() {}\na\nb\nc\n";
    /// let diff = TextDiff::configure()
    ///     .anchor("fn main")
    ///     .diff_lines(old, new);
    /// assert!(diff
    ///     .iter_all_changes()
    ///     .filter(|change| change.value().starts_with("fn main"))
    ///     .all(|change| change.tag() == ChangeTag::Equal));
    /// ```
    pub fn anchor<S: Into<String>>(&mut self, prefix: S) -> &mut Self {
        self.anchors.push(prefix.into());
        self
    }

    /// Enables the indent heuristic for line diffs.
    ///
    /// Insertions and deletions can often be placed at several positions
    /// with the same result.  For instance when a function is added between
    /// two functions that end with the same `}` line, the inserted block can
    /// begin with the closing line of the previous function or with the new
    /// function's first line.  The indent heuristic looks at blank lines and
    /// indentation around each candidate position and picks the one that is
    /// most likely to match what a human would consider the change.  It uses
    /// the same heuristic and weights as git (`git diff --indent-heuristic`,
    /// enabled by default in git since 2.14).
    ///
    /// The heuristic also lines up insertions and deletions that can be
    /// slid next to each other so that they are reported as a replacement.
    ///
    /// The default is `false`.  This setting only affects
    /// [`diff_lines`](Self::diff_lines).
    ///
    /// ```rust
    /// use similar::{ChangeTag, TextDiff};
    ///
    /// let old = "#[test]\nfn a() {}\n\n#[test]\nfn c() {}\n";
    /// let new = "#[test]\nfn a() {}\n\n#[test]\nfn b() {}\n\n#[test]\nfn c() {}\n";
    /// let inserted = |heuristic| {
    ///     TextDiff::configure()
    ///         .indent_heuristic(heuristic)
    ///         .diff_lines(old, new)
    ///         .iter_all_changes()
    ///         .filter(|change| change.tag() == ChangeTag::Insert)
    ///         .map(|change| change.value())
    ///         .collect::<String>()
    /// };
    /// assert_eq!(inserted(false), "fn b() {}\n\n#[test]\n");
    /// assert_eq!(inserted(true), "#[test]\nfn b() {}\n\n");
    /// ```
    pub fn indent_heuristic(&mut self, yes: bool) -> &mut Self {
        self.indent_heuristic = yes;
        self
    }

    fn is_anchor(&self, line: &[u8]) -> bool {
        self.anchors
            .iter()
            .any(|prefix| line.starts_with(prefix.as_bytes()))
    }

    /// Creates a diff of lines.
    ///
    /// This splits the text `old` and `new` into lines preserving newlines
    /// in the input.  Line diffs are very common and because of that enjoy
    /// special handling in similar.  When a line diff is created with this
    /// method the `newline_terminated` flag is flipped to `true` and will
    /// influence the behavior of unified diff generation.
    ///
    /// ```rust
    /// use similar::{TextDiff, ChangeTag};
    ///
    /// let diff = TextDiff::configure().diff_lines("a\nb\nc", "a\nb\nC");
    /// let changes: Vec<_> = diff
    ///     .iter_all_changes()
    ///     .map(|x| (x.tag(), x.value()))
    ///     .collect();
    ///
    /// assert_eq!(changes, vec![
    ///    (ChangeTag::Equal, "a\n"),
    ///    (ChangeTag::Equal, "b\n"),
    ///    (ChangeTag::Delete, "c"),
    ///    (ChangeTag::Insert, "C"),
    /// ]);
    /// ```
    pub fn diff_lines<'old, 'new, Old, New, T>(&self, old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        self.diff(
            TextDiffSide::from_tokenized(old.into_diff_input(), DiffableStr::tokenize_lines),
            TextDiffSide::from_tokenized(new.into_diff_input(), DiffableStr::tokenize_lines),
            true,
        )
    }

    /// Creates a diff of words.
    ///
    /// This splits the text into words and whitespace.
    ///
    /// Note on word diffs: because the text differ will tokenize the strings
    /// into small segments it can be inconvenient to work with the results
    /// depending on the use case.  You might also want to combine word level
    /// diffs with the [`TextDiffRemapper`](crate::utils::TextDiffRemapper)
    /// which lets you remap the diffs back to the original input strings.
    ///
    /// ```rust
    /// use similar::{TextDiff, ChangeTag};
    ///
    /// let diff = TextDiff::configure().diff_words("foo bar baz", "foo BAR baz");
    /// let changes: Vec<_> = diff
    ///     .iter_all_changes()
    ///     .map(|x| (x.tag(), x.value()))
    ///     .collect();
    ///
    /// assert_eq!(changes, vec![
    ///    (ChangeTag::Equal, "foo"),
    ///    (ChangeTag::Equal, " "),
    ///    (ChangeTag::Delete, "bar"),
    ///    (ChangeTag::Insert, "BAR"),
    ///    (ChangeTag::Equal, " "),
    ///    (ChangeTag::Equal, "baz"),
    /// ]);
    /// ```
    pub fn diff_words<'old, 'new, Old, New, T>(&self, old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        self.diff(
            TextDiffSide::from_tokenized(old.into_diff_input(), DiffableStr::tokenize_words),
            TextDiffSide::from_tokenized(new.into_diff_input(), DiffableStr::tokenize_words),
            false,
        )
    }

    /// Creates a diff of characters.
    ///
    /// Note on character diffs: because the text differ will tokenize the strings
    /// into small segments it can be inconvenient to work with the results
    /// depending on the use case.  You might also want to combine word level
    /// diffs with the [`TextDiffRemapper`](crate::utils::TextDiffRemapper)
    /// which lets you remap the diffs back to the original input strings.
    ///
    /// ```rust
    /// use similar::{TextDiff, ChangeTag};
    ///
    /// let diff = TextDiff::configure().diff_chars("abcdef", "abcDDf");
    /// let changes: Vec<_> = diff
    ///     .iter_all_changes()
    ///     .map(|x| (x.tag(), x.value()))
    ///     .collect();
    ///
    /// assert_eq!(changes, vec![
    ///    (ChangeTag::Equal, "a"),
    ///    (ChangeTag::Equal, "b"),
    ///    (ChangeTag::Equal, "c"),
    ///    (ChangeTag::Delete, "d"),
    ///    (ChangeTag::Delete, "e"),
    ///    (ChangeTag::Insert, "D"),
    ///    (ChangeTag::Insert, "D"),
    ///    (ChangeTag::Equal, "f"),
    /// ]);
    /// ```
    pub fn diff_chars<'old, 'new, Old, New, T>(&self, old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        self.diff(
            TextDiffSide::from_tokenized(old.into_diff_input(), DiffableStr::tokenize_chars),
            TextDiffSide::from_tokenized(new.into_diff_input(), DiffableStr::tokenize_chars),
            false,
        )
    }

    /// Creates a diff of unicode words.
    ///
    /// This splits the text into words according to unicode rules.  This is
    /// generally recommended over [`TextDiffConfig::diff_words`] but
    /// requires a dependency.
    ///
    /// This requires the `unicode` feature.
    ///
    /// Note on word diffs: because the text differ will tokenize the strings
    /// into small segments it can be inconvenient to work with the results
    /// depending on the use case.  You might also want to combine word level
    /// diffs with the [`TextDiffRemapper`](crate::utils::TextDiffRemapper)
    /// which lets you remap the diffs back to the original input strings.
    ///
    /// ```rust
    /// use similar::{TextDiff, ChangeTag};
    ///
    /// let diff = TextDiff::configure().diff_unicode_words("ah(be)ce", "ah(ah)ce");
    /// let changes: Vec<_> = diff
    ///     .iter_all_changes()
    ///     .map(|x| (x.tag(), x.value()))
    ///     .collect();
    ///
    /// assert_eq!(changes, vec![
    ///    (ChangeTag::Equal, "ah"),
    ///    (ChangeTag::Equal, "("),
    ///    (ChangeTag::Delete, "be"),
    ///    (ChangeTag::Insert, "ah"),
    ///    (ChangeTag::Equal, ")"),
    ///    (ChangeTag::Equal, "ce"),
    /// ]);
    /// ```
    #[cfg(feature = "unicode")]
    pub fn diff_unicode_words<'old, 'new, Old, New, T>(
        &self,
        old: Old,
        new: New,
    ) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        self.diff(
            TextDiffSide::from_tokenized(
                old.into_diff_input(),
                DiffableStr::tokenize_unicode_words,
            ),
            TextDiffSide::from_tokenized(
                new.into_diff_input(),
                DiffableStr::tokenize_unicode_words,
            ),
            false,
        )
    }

    /// Creates a diff of graphemes.
    ///
    /// This requires the `unicode` feature.
    ///
    /// Note on grapheme diffs: because the text differ will tokenize the strings
    /// into small segments it can be inconvenient to work with the results
    /// depending on the use case.  You might also want to combine word level
    /// diffs with the [`TextDiffRemapper`](crate::utils::TextDiffRemapper)
    /// which lets you remap the diffs back to the original input strings.
    ///
    /// ```rust
    /// use similar::{TextDiff, ChangeTag};
    ///
    /// let diff = TextDiff::configure().diff_graphemes("💩🇦🇹🦠", "💩🇦🇱❄️");
    /// let changes: Vec<_> = diff
    ///     .iter_all_changes()
    ///     .map(|x| (x.tag(), x.value()))
    ///     .collect();
    ///
    /// assert_eq!(changes, vec![
    ///    (ChangeTag::Equal, "💩"),
    ///    (ChangeTag::Delete, "🇦🇹"),
    ///    (ChangeTag::Delete, "🦠"),
    ///    (ChangeTag::Insert, "🇦🇱"),
    ///    (ChangeTag::Insert, "❄️"),
    /// ]);
    /// ```
    #[cfg(feature = "unicode")]
    pub fn diff_graphemes<'old, 'new, Old, New, T>(
        &self,
        old: Old,
        new: New,
    ) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        self.diff(
            TextDiffSide::from_tokenized(old.into_diff_input(), DiffableStr::tokenize_graphemes),
            TextDiffSide::from_tokenized(new.into_diff_input(), DiffableStr::tokenize_graphemes),
            false,
        )
    }

    /// Creates a diff of arbitrary slices.
    ///
    /// ```rust
    /// use similar::{TextDiff, ChangeTag};
    ///
    /// let old = &["foo", "bar", "baz"];
    /// let new = &["foo", "BAR", "baz"];
    /// let diff = TextDiff::configure().diff_slices(old, new);
    /// let changes: Vec<_> = diff
    ///     .iter_all_changes()
    ///     .map(|x| (x.tag(), x.value()))
    ///     .collect();
    ///
    /// assert_eq!(changes, vec![
    ///    (ChangeTag::Equal, "foo"),
    ///    (ChangeTag::Delete, "bar"),
    ///    (ChangeTag::Insert, "BAR"),
    ///    (ChangeTag::Equal, "baz"),
    /// ]);
    /// ```
    pub fn diff_slices<'old, 'new, T: DiffableStr + ?Sized>(
        &self,
        old: &[&'old T],
        new: &[&'new T],
    ) -> TextDiff<'old, 'new, T> {
        self.diff(
            TextDiffSide::from_slices(old),
            TextDiffSide::from_slices(new),
            false,
        )
    }

    fn diff<'old, 'new, T: DiffableStr + ?Sized>(
        &self,
        old: TextDiffSide<'old, T>,
        new: TextDiffSide<'new, T>,
        lines: bool,
    ) -> TextDiff<'old, 'new, T> {
        let whitespace_mode = if lines {
            self.whitespace_mode
        } else {
            WhitespaceMode::Exact
        };
        let ops = if whitespace_mode == WhitespaceMode::Exact {
            self.capture_text_ops(&old, &new, &old, &new, lines, |value: &T| value.as_bytes())
        } else {
            let old_keys = old
                .iter()
                .map(|value| WhitespaceKey {
                    bytes: value.as_bytes(),
                    mode: whitespace_mode,
                })
                .collect::<Vec<_>>();
            let new_keys = new
                .iter()
                .map(|value| WhitespaceKey {
                    bytes: value.as_bytes(),
                    mode: whitespace_mode,
                })
                .collect::<Vec<_>>();
            self.capture_text_ops(
                &old_keys[..],
                &new_keys[..],
                &old,
                &new,
                lines,
                |key: &WhitespaceKey<'_>| key.bytes,
            )
        };
        TextDiff {
            old,
            new,
            ops,
            newline_terminated: self.newline_terminated.unwrap_or(lines),
            algorithm: self.algorithm,
            whitespace_mode,
        }
    }

    /// Captures the ops for text tokens.
    ///
    /// `old` and `new` are the sequences to compare, `raw_old` and `raw_new`
    /// the original tokens at the same indexes.  For lines, anchors and the
    /// indent heuristic are applied.
    fn capture_text_ops<Old, New, T>(
        &self,
        old: &Old,
        new: &New,
        raw_old: &TextDiffSide<'_, T>,
        raw_new: &TextDiffSide<'_, T>,
        lines: bool,
        anchor_bytes: impl Fn(&Old::Output) -> &[u8],
    ) -> Vec<DiffOp>
    where
        Old: Index<usize> + ?Sized,
        New: Index<usize> + ?Sized,
        Old::Output: Hash + Eq,
        New::Output: PartialEq<Old::Output> + Hash + Eq,
        T: DiffableStr + ?Sized,
    {
        let old_len = raw_old.len();
        let new_len = raw_new.len();
        let anchors = if lines && !self.anchors.is_empty() {
            find_anchors(old, 0..old_len, new, 0..new_len, |value| {
                self.is_anchor(anchor_bytes(value))
            })
        } else {
            Vec::new()
        };
        let mut ops = self.capture_ops(old, old_len, new, new_len, &anchors);
        if lines && self.indent_heuristic {
            apply_indent_heuristic(
                &mut ops,
                old,
                new,
                |idx| line_indent(raw_old[idx].as_bytes()),
                |idx| line_indent(raw_new[idx].as_bytes()),
            );
        }
        ops
    }

    fn capture_ops<Old, New>(
        &self,
        old: &Old,
        old_len: usize,
        new: &New,
        new_len: usize,
        anchors: &[(usize, usize)],
    ) -> Vec<DiffOp>
    where
        Old: Index<usize> + ?Sized,
        New: Index<usize> + ?Sized,
        Old::Output: Hash + Eq,
        New::Output: PartialEq<Old::Output> + Hash + Eq,
    {
        let deadline = self.deadline.and_then(|x| x.into_instant());
        let remap_to_integers = (old_len > 100 || new_len > 100)
            && !matches!(self.algorithm, Algorithm::Hunt | Algorithm::Histogram);

        if !anchors.is_empty() {
            let mut d = Compact::new(Replace::new(Capture::new()), old, new);
            if remap_to_integers {
                let ih = IdentifyDistinct::<u32>::new(old, 0..old_len, new, 0..new_len);
                diff_with_anchors(
                    self.algorithm,
                    &mut d,
                    ih.old_lookup(),
                    ih.old_range(),
                    ih.new_lookup(),
                    ih.new_range(),
                    anchors,
                    deadline,
                )
                .unwrap();
            } else {
                diff_with_anchors(
                    self.algorithm,
                    &mut d,
                    old,
                    0..old_len,
                    new,
                    0..new_len,
                    anchors,
                    deadline,
                )
                .unwrap();
            }
            return d.into_inner().into_inner().into_ops();
        }

        // Myers starts by trimming the common prefix and suffix and only
        // then decides on its heuristics, so trimming here first is
        // output-neutral and lets the integer remapping (hashing every
        // token) run on the changed middle only.  Real world edits usually
        // leave most of a file untouched which makes this a large saving.
        //
        // Patience deliberately computes uniqueness over the complete ranges
        // and the remaining algorithms run their disjoint-input fast path
        // before trimming, so they keep seeing the full input.
        if remap_to_integers && matches!(self.algorithm, Algorithm::Myers | Algorithm::RawMyers) {
            return self.capture_ops_pretrimmed(old, old_len, new, new_len, deadline);
        }

        // Only pre-scan equality when it can avoid the integer-remapping pass
        // and no timeout needs to be observed. Hunt and Histogram already trim
        // equal ranges before building their indexes, so scanning here would
        // duplicate their prefix comparison.
        let inputs_are_equal = deadline.is_none()
            && remap_to_integers
            && old_len == new_len
            && (0..old_len).all(|index| new[index] == old[index]);
        if inputs_are_equal {
            vec![DiffOp::Equal {
                old_index: 0,
                new_index: 0,
                len: old_len,
            }]
        } else if remap_to_integers {
            let ih = IdentifyDistinct::<u32>::new(old, 0..old_len, new, 0..new_len);
            capture_diff_deadline(
                self.algorithm,
                ih.old_lookup(),
                ih.old_range(),
                ih.new_lookup(),
                ih.new_range(),
                deadline,
            )
        } else {
            capture_diff_deadline(self.algorithm, old, 0..old_len, new, 0..new_len, deadline)
        }
    }

    /// Diffs the changed middle only and wraps it into the common edges.
    ///
    /// The hook chain (compaction and replace detection) still observes the
    /// full range so that the resulting ops are identical to a diff over the
    /// complete input.
    fn capture_ops_pretrimmed<Old, New>(
        &self,
        old: &Old,
        old_len: usize,
        new: &New,
        new_len: usize,
        deadline: Option<Instant>,
    ) -> Vec<DiffOp>
    where
        Old: Index<usize> + ?Sized,
        New: Index<usize> + ?Sized,
        Old::Output: Hash + Eq,
        New::Output: PartialEq<Old::Output> + Hash + Eq,
    {
        let prefix = common_prefix_len(old, 0..old_len, new, 0..new_len);
        let suffix = common_suffix_len(old, prefix..old_len, new, prefix..new_len);
        let old_middle = prefix..old_len - suffix;
        let new_middle = prefix..new_len - suffix;

        let mut d = Compact::new(Replace::new(Capture::new()), old, new);
        if prefix > 0 {
            d.equal(0, 0, prefix).unwrap();
        }
        if !old_middle.is_empty() && !new_middle.is_empty() {
            let mut middle_d = NoFinishHook::new(&mut d);
            if old_middle.len() > 100 || new_middle.len() > 100 {
                // Myers only compares old against new, so lines that only
                // occur in the new side can share one identifier.
                let ih =
                    IdentifyDistinct::<u32>::new_matching_old(old, old_middle, new, new_middle);
                diff_deadline(
                    self.algorithm,
                    &mut middle_d,
                    ih.old_lookup(),
                    ih.old_range(),
                    ih.new_lookup(),
                    ih.new_range(),
                    deadline,
                )
                .unwrap();
            } else {
                diff_deadline(
                    self.algorithm,
                    &mut middle_d,
                    old,
                    old_middle,
                    new,
                    new_middle,
                    deadline,
                )
                .unwrap();
            }
        } else if !old_middle.is_empty() {
            d.delete(old_middle.start, old_middle.len(), new_middle.start)
                .unwrap();
        } else if !new_middle.is_empty() {
            d.insert(old_middle.start, new_middle.start, new_middle.len())
                .unwrap();
        }
        if suffix > 0 {
            d.equal(old_len - suffix, new_len - suffix, suffix).unwrap();
        }
        d.finish().unwrap();
        d.into_inner().into_inner().into_ops()
    }
}

/// Captures diff op codes for textual diffs.
///
/// The exact diff behavior is depending on the underlying [`DiffableStr`].
/// For instance diffs on bytes and strings are slightly different.  You can
/// create a text diff from constructors such as [`TextDiff::from_lines`] or
/// the [`TextDiffConfig`] created by [`TextDiff::configure`].
///
/// Requires the `text` feature.
pub struct TextDiff<'old, 'new, T: DiffableStr + ?Sized> {
    old: TextDiffSide<'old, T>,
    new: TextDiffSide<'new, T>,
    ops: Vec<DiffOp>,
    newline_terminated: bool,
    algorithm: Algorithm,
    whitespace_mode: WhitespaceMode,
}

impl<'old, 'new> TextDiff<'old, 'new, str> {
    /// Configures a text differ before diffing.
    pub const fn configure() -> TextDiffConfig {
        TextDiffConfig::new()
    }

    /// Creates a diff of lines.
    ///
    /// For more information see [`TextDiffConfig::diff_lines`].
    pub fn from_lines<Old, New, T>(old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        TextDiff::configure().diff_lines(old, new)
    }

    /// Creates a diff of words.
    ///
    /// For more information see [`TextDiffConfig::diff_words`].
    pub fn from_words<Old, New, T>(old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        TextDiff::configure().diff_words(old, new)
    }

    /// Creates a diff of chars.
    ///
    /// For more information see [`TextDiffConfig::diff_chars`].
    pub fn from_chars<Old, New, T>(old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        TextDiff::configure().diff_chars(old, new)
    }

    /// Creates a diff of unicode words.
    ///
    /// For more information see [`TextDiffConfig::diff_unicode_words`].
    ///
    /// This requires the `unicode` feature.
    #[cfg(feature = "unicode")]
    pub fn from_unicode_words<Old, New, T>(old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        TextDiff::configure().diff_unicode_words(old, new)
    }

    /// Creates a diff of graphemes.
    ///
    /// For more information see [`TextDiffConfig::diff_graphemes`].
    ///
    /// This requires the `unicode` feature.
    #[cfg(feature = "unicode")]
    pub fn from_graphemes<Old, New, T>(old: Old, new: New) -> TextDiff<'old, 'new, T>
    where
        Old: IntoDiffInput<'old, Output = T>,
        New: IntoDiffInput<'new, Output = T>,
        T: DiffableStr + ?Sized,
    {
        TextDiff::configure().diff_graphemes(old, new)
    }
}

impl<'old, 'new, T: DiffableStr + ?Sized> TextDiff<'old, 'new, T> {
    /// Creates a diff of arbitrary slices.
    ///
    /// For more information see [`TextDiffConfig::diff_slices`].
    pub fn from_slices(old: &[&'old T], new: &[&'new T]) -> TextDiff<'old, 'new, T> {
        TextDiff::configure().diff_slices(old, new)
    }

    /// The name of the algorithm that created the diff.
    pub fn algorithm(&self) -> Algorithm {
        self.algorithm
    }

    /// Returns the whitespace comparison mode used for this diff.
    pub fn whitespace_mode(&self) -> WhitespaceMode {
        self.whitespace_mode
    }

    /// Returns `true` if items in the slice are newline terminated.
    ///
    /// This flag is used by the unified diff writer to determine if extra
    /// newlines have to be added.
    pub fn newline_terminated(&self) -> bool {
        self.newline_terminated
    }

    /// Returns the number of old side slices.
    pub fn old_len(&self) -> usize {
        self.old.len()
    }

    /// Returns the number of new side slices.
    pub fn new_len(&self) -> usize {
        self.new.len()
    }

    /// Returns a specific old side slice.
    pub fn old_slice(&self, index: usize) -> Option<&T> {
        self.old.get(index)
    }

    /// Returns a specific new side slice.
    pub fn new_slice(&self, index: usize) -> Option<&T> {
        self.new.get(index)
    }

    /// Iterates all old side slices.
    pub fn iter_old_slices(&self) -> impl Iterator<Item = &T> {
        self.old.iter()
    }

    /// Iterates all new side slices.
    pub fn iter_new_slices(&self) -> impl Iterator<Item = &T> {
        self.new.iter()
    }

    /// Returns an indexable lookup for the old side slices.
    pub fn old_lookup(&self) -> &impl Index<usize, Output = T> {
        &self.old
    }

    /// Returns an indexable lookup for the new side slices.
    pub fn new_lookup(&self) -> &impl Index<usize, Output = T> {
        &self.new
    }

    pub(crate) fn old_side(&self) -> &TextDiffSide<'old, T> {
        &self.old
    }

    pub(crate) fn new_side(&self) -> &TextDiffSide<'new, T> {
        &self.new
    }

    /// Return a measure of the sequences' similarity in the range `0..=1`.
    ///
    /// A ratio of `1.0` means the two sequences are a complete match, a
    /// ratio of `0.0` would indicate completely distinct sequences.
    ///
    /// ```rust
    /// # use similar::TextDiff;
    /// let diff = TextDiff::from_chars("abcd", "bcde");
    /// assert_eq!(diff.ratio(), 0.75);
    /// ```
    pub fn ratio(&self) -> f32 {
        diff_ratio(self.ops(), self.old_len(), self.new_len())
    }

    /// Iterates over the changes the op expands to.
    ///
    /// This method is a convenient way to automatically resolve the different
    /// ways in which a change could be encoded (insert/delete vs replace), look
    /// up the value from the appropriate slice and also handle correct index
    /// handling.
    ///
    /// # Panics
    ///
    /// Panics if the passed [`DiffOp`] contains indexes that are out of bounds
    /// for this diff's old/new side.
    pub fn iter_changes(&self, op: &DiffOp) -> TextChangesIter<'_, 'old, 'new, T> {
        TextChangesIter::new(self, op)
    }

    /// Returns the captured diff ops.
    pub fn ops(&self) -> &[DiffOp] {
        &self.ops
    }

    /// Isolate change clusters by eliminating ranges with no changes.
    ///
    /// This is equivalent to calling [`group_diff_ops`] on [`TextDiff::ops`].
    pub fn grouped_ops(&self, n: usize) -> Vec<Vec<DiffOp>> {
        group_diff_ops(self.ops().to_vec(), n)
    }

    /// Flattens out the diff into all changes.
    ///
    /// This is a shortcut for combining [`TextDiff::ops`] with
    /// [`TextDiff::iter_changes`].
    pub fn iter_all_changes(&self) -> impl Iterator<Item = Change<&T>> + '_ {
        self.ops().iter().flat_map(|op| self.iter_changes(op))
    }

    /// Flattens out the diff into all inline changes.
    ///
    /// This is a shortcut for combining [`TextDiff::ops`] with
    /// [`TextDiff::iter_inline_changes`].
    ///
    /// Requires the `inline` feature.
    #[cfg(feature = "inline")]
    pub fn iter_all_inline_changes(&self) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        self.ops()
            .iter()
            .flat_map(move |op| self.iter_inline_changes(op))
    }

    /// Flattens out the diff into all inline changes with an explicit deadline.
    ///
    /// This is a shortcut for combining [`TextDiff::ops`] with
    /// [`TextDiff::iter_inline_changes_deadline`].
    ///
    /// Requires the `inline` feature.
    #[cfg(feature = "inline")]
    pub fn iter_all_inline_changes_deadline(
        &self,
        deadline: Option<Instant>,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        self.ops()
            .iter()
            .flat_map(move |op| self.iter_inline_changes_deadline(op, deadline))
    }

    /// Flattens out the diff into all inline changes with custom options.
    ///
    /// This is a shortcut for combining [`TextDiff::ops`] with
    /// [`TextDiff::iter_inline_changes_with_options`].
    ///
    /// Requires the `inline` feature.
    #[cfg(feature = "inline")]
    pub fn iter_all_inline_changes_with_options(
        &self,
        options: InlineChangeOptions,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        self.ops()
            .iter()
            .flat_map(move |op| self.iter_inline_changes_with_options(op, options))
    }

    /// Flattens out the diff into all inline changes with custom options and deadline.
    ///
    /// This is a shortcut for combining [`TextDiff::ops`] with
    /// [`TextDiff::iter_inline_changes_with_options_deadline`].
    ///
    /// Requires the `inline` feature.
    #[cfg(feature = "inline")]
    pub fn iter_all_inline_changes_with_options_deadline(
        &self,
        options: InlineChangeOptions,
        deadline: Option<Instant>,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        self.ops().iter().flat_map(move |op| {
            self.iter_inline_changes_with_options_deadline(op, options, deadline)
        })
    }

    /// Utility to return a unified diff formatter.
    pub fn unified_diff<'diff>(&'diff self) -> UnifiedDiff<'diff, 'old, 'new, T> {
        UnifiedDiff::from_text_diff(self)
    }

    /// Iterates over the changes the op expands to with inline emphasis.
    ///
    /// This is very similar to [`TextDiff::iter_changes`] but it performs a second
    /// level diff on adjacent line replacements.  The exact behavior of
    /// this function with regards to how it detects those inline changes
    /// is currently not defined and will likely change over time.
    ///
    /// This method has a hardcoded 500ms deadline which is often not ideal.  For
    /// fine tuning use [`iter_inline_changes_deadline`](Self::iter_inline_changes_deadline).
    ///
    /// For full control over tokenization mode, algorithm and heuristics use
    /// [`iter_inline_changes_with_options`](Self::iter_inline_changes_with_options)
    /// or its deadline variant.
    ///
    /// Requires the `inline` feature.
    #[cfg(feature = "inline")]
    pub fn iter_inline_changes(
        &self,
        op: &DiffOp,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        use crate::deadline_support::duration_to_deadline;

        inline::iter_inline_changes(
            self,
            op,
            duration_to_deadline(Duration::from_millis(500)),
            InlineChangeOptions::default(),
        )
    }

    /// Iterates over the changes the op expands to with inline emphasis with a deadline.
    ///
    /// Like [`iter_inline_changes`](Self::iter_inline_changes) but with an explicit deadline.
    #[cfg(feature = "inline")]
    pub fn iter_inline_changes_deadline(
        &self,
        op: &DiffOp,
        deadline: Option<Instant>,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        inline::iter_inline_changes(self, op, deadline, InlineChangeOptions::default())
    }

    /// Iterates over the changes the op expands to with inline emphasis and options.
    ///
    /// Like [`iter_inline_changes`](Self::iter_inline_changes) but with custom
    /// inline refinement options.  For improved human readability of intraline
    /// edits you can enable semantic cleanup via
    /// [`InlineChangeOptions::semantic_cleanup`].
    #[cfg(feature = "inline")]
    pub fn iter_inline_changes_with_options(
        &self,
        op: &DiffOp,
        options: InlineChangeOptions,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        use crate::deadline_support::duration_to_deadline;

        inline::iter_inline_changes(
            self,
            op,
            duration_to_deadline(Duration::from_millis(500)),
            options,
        )
    }

    /// Iterates over the changes the op expands to with inline emphasis, options and deadline.
    #[cfg(feature = "inline")]
    pub fn iter_inline_changes_with_options_deadline(
        &self,
        op: &DiffOp,
        options: InlineChangeOptions,
        deadline: Option<Instant>,
    ) -> impl Iterator<Item = InlineChange<'_, T>> + '_ {
        inline::iter_inline_changes(self, op, deadline, options)
    }
}

/// Use the text differ to find `n` close matches.
///
/// `cutoff` defines the threshold which needs to be reached for a word
/// to be considered similar.  See [`TextDiff::ratio`] for more information.
///
/// ```
/// # use similar::get_close_matches;
/// let matches = get_close_matches(
///     "appel",
///     &["ape", "apple", "peach", "puppy"][..],
///     3,
///     0.6
/// );
/// assert_eq!(matches, vec!["apple", "ape"]);
/// ```
///
/// Requires the `text` feature.
pub fn get_close_matches<'a, T: DiffableStr + ?Sized>(
    word: &T,
    possibilities: &[&'a T],
    n: usize,
    cutoff: f32,
) -> Vec<&'a T> {
    let mut matches = BinaryHeap::new();
    let seq1 = word.tokenize_chars();
    let mut quick_ratio = QuickSeqRatio::new(&seq1);

    for &possibility in possibilities {
        let seq2 = possibility.tokenize_chars();

        if upper_seq_ratio(&seq1, &seq2) < cutoff || quick_ratio.calc(&seq2) < cutoff {
            continue;
        }

        let diff = TextDiff::from_slices(&seq1, &seq2);
        let ratio = diff.ratio();
        if ratio >= cutoff {
            // we're putting the word itself in reverse in so that matches with
            // the same ratio are ordered lexicographically.
            matches.push(((ratio * u32::MAX as f32) as u32, Reverse(possibility)));
        }
    }

    let mut rv = vec![];
    for _ in 0..n {
        if let Some((_, elt)) = matches.pop() {
            rv.push(elt.0);
        } else {
            break;
        }
    }

    rv
}

#[test]
fn test_captured_ops() {
    let diff = TextDiff::from_lines(
        "Hello World\nsome stuff here\nsome more stuff here\n",
        "Hello World\nsome amazing stuff here\nsome more stuff here\n",
    );
    insta::assert_debug_snapshot!(&diff.ops());
}

#[test]
fn test_captured_word_ops() {
    let diff = TextDiff::from_words(
        "Hello World\nsome stuff here\nsome more stuff here\n",
        "Hello World\nsome amazing stuff here\nsome more stuff here\n",
    );
    let changes = diff
        .ops()
        .iter()
        .flat_map(|op| diff.iter_changes(op))
        .collect::<Vec<_>>();
    insta::assert_debug_snapshot!(&changes);
}

#[test]
fn test_unified_diff() {
    let diff = TextDiff::from_lines(
        "Hello World\nsome stuff here\nsome more stuff here\n",
        "Hello World\nsome amazing stuff here\nsome more stuff here\n",
    );
    assert!(diff.newline_terminated());
    insta::assert_snapshot!(
        &diff
            .unified_diff()
            .context_radius(3)
            .header("old", "new")
            .to_string()
    );
}

#[test]
fn test_whitespace_mode_issue_94() {
    let old = "\
<foo>
  <bar/>
  <baz/>
</foo>
";
    let new = "\
<foo>
  <foo2>
    <bar/>
    <baz/>
  </foo2>
</foo>
";
    let expected = "\
@@ -1,4 +1,6 @@
 <foo>
+  <foo2>
     <bar/>
     <baz/>
+  </foo2>
 </foo>
";

    for algorithm in [
        Algorithm::Myers,
        Algorithm::RawMyers,
        Algorithm::Patience,
        Algorithm::Lcs,
        Algorithm::Hunt,
        Algorithm::Histogram,
    ] {
        let diff = TextDiff::configure()
            .algorithm(algorithm)
            .whitespace_mode(WhitespaceMode::IgnoreChanges)
            .diff_lines(old, new);
        assert_eq!(diff.whitespace_mode(), WhitespaceMode::IgnoreChanges);
        assert_eq!(diff.unified_diff().to_string(), expected, "{algorithm:?}");
    }
}

#[test]
fn test_whitespace_mode_semantics() {
    let ignore_changes = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreChanges)
        .diff_lines("  foo  bar  \n", "\tfoo bar\t\n");
    assert!(ignore_changes.unified_diff().to_string().is_empty());

    let changed_presence = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreChanges)
        .diff_lines("foo bar\n", "foobar\n");
    assert!(!changed_presence.unified_diff().to_string().is_empty());

    let ignore_all = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreAll)
        .diff_lines("foo bar\n", "foobar\n");
    assert!(ignore_all.unified_diff().to_string().is_empty());

    let exact = TextDiff::from_lines("  foo\n", "    foo\n");
    assert_eq!(exact.whitespace_mode(), WhitespaceMode::Exact);
    assert!(!exact.unified_diff().to_string().is_empty());

    let words = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreAll)
        .diff_words("foo bar", "foobar");
    assert_eq!(words.whitespace_mode(), WhitespaceMode::Exact);
    assert!(words.ops().iter().any(|op| op.tag() != DiffTag::Equal));
}

#[test]
fn test_whitespace_mode_large_input_remapping() {
    let old = (0..128)
        .map(|index| format!("  line {index}\n"))
        .collect::<String>();
    let new = (0..128)
        .map(|index| format!("    line  {index}\n"))
        .collect::<String>();
    let diff = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreChanges)
        .diff_lines(old, new);
    assert!(diff.unified_diff().to_string().is_empty());
}

#[test]
#[cfg(feature = "bytes")]
fn test_whitespace_mode_bytes() {
    let diff = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreAll)
        .diff_lines(&b"foo bar\n"[..], &b"foobar\n"[..]);
    assert!(diff.unified_diff().to_string().is_empty());
}

#[test]
fn test_line_ops() {
    let a = "Hello World\nsome stuff here\nsome more stuff here\n";
    let b = "Hello World\nsome amazing stuff here\nsome more stuff here\n";
    let diff = TextDiff::from_lines(a, b);
    assert!(diff.newline_terminated());
    let changes = diff
        .ops()
        .iter()
        .flat_map(|op| diff.iter_changes(op))
        .collect::<Vec<_>>();
    insta::assert_debug_snapshot!(&changes);

    #[cfg(feature = "bytes")]
    {
        let byte_diff = TextDiff::from_lines(a.as_bytes(), b.as_bytes());
        let byte_changes = byte_diff
            .ops()
            .iter()
            .flat_map(|op| byte_diff.iter_changes(op))
            .collect::<Vec<_>>();
        for (change, byte_change) in changes.iter().zip(byte_changes.iter()) {
            assert_eq!(change.to_string_lossy(), byte_change.to_string_lossy());
        }
    }
}

#[cfg(test)]
fn build_owned_diff() -> TextDiff<'static, 'static, str> {
    TextDiff::from_lines("a\nb\n".to_string(), "a\nc\n".to_string())
}

#[test]
fn test_owned_inputs() {
    let diff = build_owned_diff();
    let changes = diff
        .iter_all_changes()
        .map(|x| (x.tag(), x.value().to_string_lossy().into_owned()))
        .collect::<Vec<_>>();
    assert_eq!(
        changes,
        vec![
            (ChangeTag::Equal, "a\n".into()),
            (ChangeTag::Delete, "b\n".into()),
            (ChangeTag::Insert, "c\n".into()),
        ]
    );
}

#[test]
#[should_panic(expected = "old range out of bounds")]
fn test_iter_changes_panics_on_invalid_ops() {
    let diff = TextDiff::from_lines("a\n", "a\n");
    let invalid = DiffOp::Delete {
        old_index: 99,
        old_len: 1,
        new_index: 0,
    };
    let _ = diff.iter_changes(&invalid).next();
}

#[test]
fn test_virtual_newlines() {
    let diff = TextDiff::from_lines("a\nb", "a\nc\n");
    assert!(diff.newline_terminated());
    let changes = diff
        .ops()
        .iter()
        .flat_map(|op| diff.iter_changes(op))
        .collect::<Vec<_>>();
    insta::assert_debug_snapshot!(&changes);
}

#[test]
fn test_char_diff() {
    let diff = TextDiff::from_chars("Hello World", "Hallo Welt");
    insta::assert_debug_snapshot!(diff.ops());

    #[cfg(feature = "bytes")]
    {
        let byte_diff = TextDiff::from_chars("Hello World".as_bytes(), "Hallo Welt".as_bytes());
        assert_eq!(diff.ops(), byte_diff.ops());
    }
}

#[test]
fn test_ratio() {
    let diff = TextDiff::from_chars("abcd", "bcde");
    assert_eq!(diff.ratio(), 0.75);
    let diff = TextDiff::from_chars("", "");
    assert_eq!(diff.ratio(), 1.0);
}

#[test]
fn test_get_close_matches() {
    let matches = get_close_matches("appel", &["ape", "apple", "peach", "puppy"][..], 3, 0.6);
    assert_eq!(matches, vec!["apple", "ape"]);
    let matches = get_close_matches(
        "hulo",
        &[
            "hi", "hulu", "hali", "hoho", "amaz", "zulo", "blah", "hopp", "uulo", "aulo",
        ][..],
        5,
        0.7,
    );
    assert_eq!(matches, vec!["aulo", "hulu", "uulo", "zulo"]);
}

#[test]
fn test_lifetimes_on_iter() {
    let a = "1\n2\n3\n".to_string();
    let b = "1\n99\n3\n".to_string();
    let diff = TextDiff::from_lines(&a, &b);
    let changes = diff.iter_all_changes().collect::<Vec<_>>();
    insta::assert_debug_snapshot!(&changes);
}

#[test]
#[cfg(feature = "serde")]
fn test_serde() {
    let diff = TextDiff::from_lines(
        "Hello World\nsome stuff here\nsome more stuff here\n\nAha stuff here\nand more stuff",
        "Stuff\nHello World\nsome amazing stuff here\nsome more stuff here\n",
    );
    let changes = diff
        .ops()
        .iter()
        .flat_map(|op| diff.iter_changes(op))
        .collect::<Vec<_>>();
    let json = serde_json::to_string_pretty(&changes).unwrap();
    insta::assert_snapshot!(&json);
}

#[test]
#[cfg(feature = "serde")]
fn test_serde_ops() {
    let diff = TextDiff::from_lines(
        "Hello World\nsome stuff here\nsome more stuff here\n\nAha stuff here\nand more stuff",
        "Stuff\nHello World\nsome amazing stuff here\nsome more stuff here\n",
    );
    let changes = diff.ops();
    let json = serde_json::to_string_pretty(&changes).unwrap();
    insta::assert_snapshot!(&json);
}

#[test]
fn test_regression_issue_37() {
    let config = TextDiffConfig::default();
    let diff = config.diff_lines("\u{18}\n\n", "\n\n\r");
    let mut output = diff.unified_diff();
    assert_eq!(
        output.context_radius(0).to_string(),
        "@@ -1 +0,0 @@\n-\u{18}\n@@ -2,0 +2,2 @@\n+\n+\r"
    );
}

#[test]
fn test_regression_issue_95() {
    let old = "d\na\nc\nb\na\na";
    let new = "b\nd\nd\na\nd";
    let old_lines = old.split_inclusive('\n').collect::<Vec<_>>();
    let new_lines = new.split_inclusive('\n').collect::<Vec<_>>();
    let diff = TextDiff::from_lines(old, new);

    let mut old_cursor = 0;
    let mut new_cursor = 0;
    for op in diff.ops() {
        assert_eq!(
            op.old_range().start,
            old_cursor,
            "old cursor mismatch for {op:?}"
        );
        assert_eq!(
            op.new_range().start,
            new_cursor,
            "new cursor mismatch for {op:?}"
        );

        if let DiffOp::Equal {
            old_index,
            new_index,
            len,
        } = *op
        {
            assert_eq!(
                &old_lines[old_index..old_index + len],
                &new_lines[new_index..new_index + len],
                "Equal op {op:?} names unequal slices",
            );
        }

        old_cursor = op.old_range().end;
        new_cursor = op.new_range().end;
    }
    assert_eq!(old_cursor, old_lines.len());
    assert_eq!(new_cursor, new_lines.len());
}

#[cfg(test)]
fn assert_line_kept(diff: &TextDiff<'_, '_, str>, line: &str) {
    let changes = diff
        .iter_all_changes()
        .filter(|change| change.value() == line)
        .map(|change| change.tag())
        .collect::<Vec<_>>();
    assert_eq!(changes, vec![ChangeTag::Equal], "{line:?}");
}

#[test]
fn test_anchor_lines() {
    let old = "a\nb\nc\nfn main() {}\nd\n";
    let new = "fn main() {}\na\nb\nc\nd\n";
    for algorithm in [
        Algorithm::Myers,
        Algorithm::RawMyers,
        Algorithm::Patience,
        Algorithm::Histogram,
        Algorithm::Hunt,
        Algorithm::Lcs,
    ] {
        let plain = TextDiff::configure()
            .algorithm(algorithm)
            .diff_lines(old, new);
        assert!(
            plain.iter_all_changes().any(
                |change| change.value() == "fn main() {}\n" && change.tag() != ChangeTag::Equal
            ),
            "{algorithm:?}"
        );
        let diff = TextDiff::configure()
            .algorithm(algorithm)
            .anchor("fn ")
            .diff_lines(old, new);
        assert_line_kept(&diff, "fn main() {}\n");
        assert_eq!(
            diff.iter_all_changes()
                .filter(|change| change.tag() != ChangeTag::Insert)
                .map(|change| change.value())
                .collect::<String>(),
            old
        );
    }
}

#[test]
fn test_anchor_lines_large_input() {
    let body = (0..200)
        .map(|idx| format!("line {idx}\n"))
        .collect::<String>();
    let old = format!("{body}fn anchor() {{}}\n");
    let new = format!("fn anchor() {{}}\n{body}");
    for algorithm in [Algorithm::Myers, Algorithm::Patience, Algorithm::Histogram] {
        let diff = TextDiff::configure()
            .algorithm(algorithm)
            .anchor("fn anchor")
            .diff_lines(&old, &new);
        assert_line_kept(&diff, "fn anchor() {}\n");
        assert_eq!(diff.ops().len(), 3, "{algorithm:?}: {:?}", diff.ops());
    }
}

#[test]
fn test_anchor_lines_whitespace_mode() {
    let old = "a\nb\nfn x()  {}\n";
    let new = "fn x() {}\na\nb\n";
    let diff = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreChanges)
        .anchor("fn ")
        .diff_lines(old, new);
    assert_eq!(
        diff.iter_all_changes()
            .map(|change| (change.tag(), change.value()))
            .collect::<Vec<_>>(),
        vec![
            (ChangeTag::Delete, "a\n"),
            (ChangeTag::Delete, "b\n"),
            (ChangeTag::Equal, "fn x() {}\n"),
            (ChangeTag::Insert, "a\n"),
            (ChangeTag::Insert, "b\n"),
        ]
    );
}

#[test]
fn test_anchors_only_apply_to_lines() {
    let diff = TextDiff::configure().anchor("x").diff_chars("abcx", "xabc");
    let plain = TextDiff::configure().diff_chars("abcx", "xabc");
    assert_eq!(diff.ops(), plain.ops());
}

#[test]
fn test_indent_heuristic_whitespace_mode() {
    let old = "#[test]\nfn a() {}\n\n#[test]\nfn c() {}\n";
    let new = "#[test]\nfn a() {}\n\n#[test]\nfn b() {}\n\n#[test]\nfn c()  {}\n";
    let diff = TextDiff::configure()
        .whitespace_mode(WhitespaceMode::IgnoreChanges)
        .indent_heuristic(true)
        .diff_lines(old, new);
    assert_eq!(
        diff.iter_all_changes()
            .filter(|change| change.tag() != ChangeTag::Equal)
            .map(|change| change.value())
            .collect::<String>(),
        "#[test]\nfn b() {}\n\n"
    );
}
