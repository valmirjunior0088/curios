//! How the lowering's own shapes are archived: a resolver map as its entries, sorted by key.
//!
//! Sorted because a `HashMap`'s iteration order is not deterministic, and one text compiled twice is held to store the same bytes (the bench's `reproductions`). An unordered archive would fail that on some runs and pass on others, which is the worst way for it to fail.

use {
    curios_archive::{Proxy, Via},
    std::{borrow::Borrow, collections::HashMap, hash::Hash},
};

pub struct SortedEntries;

impl<K, V> Proxy<HashMap<K, V>> for SortedEntries
where
    K: Clone + Ord + Eq + Hash,
    V: Clone,
{
    type Archivable = Vec<(K, V)>;

    fn to_archivable(map: &HashMap<K, V>) -> impl Borrow<Vec<(K, V)>> {
        let mut entries = map
            .iter()
            .map(|(key, value)| (key.clone(), value.clone()))
            .collect::<Vec<_>>();
        entries.sort_by(|(left, _), (right, _)| left.cmp(right));

        entries
    }

    /// Refused where a key does not rise past the one before it ([`curios_archive::rising`]): the entries were written sorted from a map, so a repeated key is bytes changed since.
    fn from_archivable(entries: Vec<(K, V)>) -> Result<HashMap<K, V>, String> {
        Ok(curios_archive::rising(entries)?.into_iter().collect())
    }
}

pub type OrderedMap = Via<SortedEntries>;

#[cfg(test)]
mod tests;
