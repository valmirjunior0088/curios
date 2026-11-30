//! A map that grows behind a shared reference, each entry made once and kept where it is.
//!
//! **An entry never moves.** The map is a tree with an entry to a node, each node in an allocation of its own and held by a cell written once. An entry new to the map fills an empty cell and moves nothing, so a reference handed out stays good for as long as the map is borrowed, however many entries come after it: what a reader that answers by reference keeps what it makes in.
//!
//! **It costs its entries.** A key is found down the path its hash spells, four bits to a level, through the nodes of the keys that came before it, so a map holds a node for each entry and looking a key up makes none. Keys of one hash lie along one path and are told apart by `Eq`.
//!
//! **One shape in every run.** A key is hashed by a hasher that holds no key of the process's, as [`Keyed`](crate::Keyed) hashes one, so the keys a lookup compares are a function of the keys and the order they arrived in, and a count of the comparisons repeats.

#[cfg(test)]
mod tests;

use std::{
    cell::OnceCell,
    collections::hash_map::DefaultHasher,
    hash::{Hash, Hasher},
};

/// How many bits of a hash a level of the tree reads.
const BITS: u32 = 4;

/// How many nodes may lie beneath one.
const WIDTH: usize = 1 << BITS;

/// Where a node is, or would be.
type Place<K, V> = OnceCell<Box<Node<K, V>>>;

/// An entry, and the places beneath it.
#[derive(Debug)]
struct Node<K, V> {
    key: K,
    value: V,
    beneath: [Place<K, V>; WIDTH],
}

/// A map that takes an entry through a shared reference: see the module documentation.
#[derive(Debug)]
pub struct OnceMap<K, V> {
    root: Place<K, V>,
}

impl<K, V> Default for OnceMap<K, V> {
    fn default() -> Self {
        Self {
            root: OnceCell::new(),
        }
    }
}

impl<K: Hash + Eq, V> OnceMap<K, V> {
    /// What the map holds at `key`, made by `make` the first time it is asked for.
    ///
    /// **`make` runs while nothing of its entry is held.** It may ask the map in its turn, and the first entry made at a key is the one kept: where `make` made one at this key itself, that one is handed back, and what `make` answered is dropped.
    pub fn get_or_insert_with(&self, key: K, make: impl FnOnce() -> V) -> &V {
        if let Ok(held) = self.find(&key) {
            return held;
        }

        let value = make();
        match self.find(&key) {
            Ok(held) => held,
            Err(place) => {
                let node = place.get_or_init(|| {
                    Box::new(Node {
                        key,
                        value,
                        beneath: Default::default(),
                    })
                });

                &node.value
            }
        }
    }

    /// What the map holds at `key`, or the empty place an entry at it would fill.
    fn find(&self, key: &K) -> Result<&V, &Place<K, V>> {
        let mut hasher = DefaultHasher::new();
        key.hash(&mut hasher);
        let mut hash = hasher.finish();

        let mut place = &self.root;
        while let Some(node) = place.get() {
            if node.key == *key {
                return Ok(&node.value);
            }
            place = &node.beneath[hash as usize % WIDTH];
            // Turned rather than shifted, so a path longer than the hash reads it again.
            hash = hash.rotate_right(BITS);
        }

        Err(place)
    }
}
