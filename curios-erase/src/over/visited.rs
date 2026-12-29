//! Which items an erasure over a baseline asks again.

use std::collections::BTreeSet;

/// The places of a unit's declarations an edit could have reached, found from the edit by who read what moved: the items an erasure over a baseline asks again, every other keeping its erased form unasked, nothing it read having moved.
///
/// **Seeded with what moved, and closed over the readers of it.** Erasure hands it what moved, in any order: each item the module holds otherwise than the baseline's, by the comparison of whoever holds the two ([`Visited::visit`]); each name the baseline declared and the unit does not ([`Visited::lose`]); and each reader of a part of another unit that moved, visited as an item is. [`Visited::close`] then visits every reader of a name handed on, and every reader of what those declare, by the baseline's records read backwards ([`AskedBy`](crate::AskedBy)).
///
/// **A place visited has handed its names on.** No place is held here that has not: an item walked for another reason, one the module holds at another place than the baseline did, is held beside this ([`ErasedOver`](super::ErasedOver)), so an item reached through a reader is never passed over for being walked already.
#[derive(Default)]
pub struct Visited {
    places: BTreeSet<usize>,
    /// The names whose readers are still to be visited: those the items visited declare, and those lost.
    frontier: Vec<curios_core::Global>,
}

impl Visited {
    /// Visit the item `items` holds at `place`, and hand on each name it declares, whose readers [`Visited::close`] visits: nothing where the place is visited already.
    pub fn visit(&mut self, items: &curios_core::Items, place: usize) {
        if self.places.insert(place) {
            self.frontier.extend(items.names(place));
        }
    }

    /// Hand on `name`, one the baseline declared and the unit does not: its readers are visited.
    pub fn lose(&mut self, name: curios_core::Global) {
        self.frontier.push(name);
    }

    /// Visit every reader of a name handed on, and every reader of the names those declare, until none is left: `readers` is who read a name, and `held` where the unit holds each.
    pub fn close<R: IntoIterator<Item = curios_core::Global>>(
        &mut self,
        items: &curios_core::Items,
        held: &curios_core::Places,
        readers: impl Fn(&curios_core::Global) -> R,
    ) {
        while let Some(name) = self.frontier.pop() {
            for reader in readers(&name) {
                if let Some(place) = held.place(&reader) {
                    self.visit(items, place.item());
                }
            }
        }
    }

    /// Whether the item at `place` is visited.
    pub fn holds(&self, place: usize) -> bool {
        self.places.contains(&place)
    }

    /// The places visited, in the order the unit stores them.
    pub fn places(&self) -> impl Iterator<Item = usize> + '_ {
        self.places.iter().copied()
    }
}
