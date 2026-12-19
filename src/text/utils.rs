use alloc::vec::Vec;
use core::hash::Hash;

use crate::algorithms::utils::stable_hash;
use crate::types::IntKeyMap;

use super::DiffableStrRef;

// quick and dirty way to get an upper sequence ratio.
pub fn upper_seq_ratio<T: PartialEq>(seq1: &[T], seq2: &[T]) -> f32 {
    let n = seq1.len() + seq2.len();
    if n == 0 {
        1.0
    } else {
        2.0 * seq1.len().min(seq2.len()) as f32 / n as f32
    }
}

/// Internal utility to calculate an upper bound for a ratio for
/// [`get_close_matches`].  This is based on Python's difflib approach
/// of considering the two sets to be multisets.
///
/// It counts the number of matches without regard to order, which is an
/// obvious upper bound.
pub struct QuickSeqRatio<'a, T: DiffableStrRef + ?Sized> {
    /// Maps each unique item to its position in `counts`.
    indexes: IntKeyMap<u64, Vec<(&'a T, usize)>>,
    counts: Vec<i32>,
    /// Scratch space for [`calc`](Self::calc), reused between calls.
    available: Vec<i32>,
}

impl<'a, T: DiffableStrRef + Hash + Eq + ?Sized> QuickSeqRatio<'a, T> {
    pub fn new(seq: &[&'a T]) -> QuickSeqRatio<'a, T> {
        let mut indexes = IntKeyMap::<u64, Vec<(&T, usize)>>::default();
        let mut counts = Vec::with_capacity(seq.len());
        for &word in seq {
            let bucket = indexes.entry(stable_hash(word)).or_default();
            if let Some((_, index)) = bucket.iter().find(|(candidate, _)| *candidate == word) {
                counts[*index] += 1;
            } else {
                bucket.push((word, counts.len()));
                counts.push(1);
            }
        }
        QuickSeqRatio {
            indexes,
            counts,
            available: Vec::new(),
        }
    }

    pub fn calc(&mut self, seq: &[&T]) -> f32 {
        let n = self.counts.len() + seq.len();
        if n == 0 {
            return 1.0;
        }

        self.available.clone_from(&self.counts);
        let mut matches = 0;
        for &word in seq {
            // Items that are not in the first sequence can never match.
            let Some(bucket) = self.indexes.get(&stable_hash(word)) else {
                continue;
            };
            if let Some((_, index)) = bucket.iter().find(|(candidate, _)| *candidate == word) {
                let available = &mut self.available[*index];
                if *available > 0 {
                    *available -= 1;
                    matches += 1;
                }
            }
        }

        2.0 * matches as f32 / n as f32
    }
}
