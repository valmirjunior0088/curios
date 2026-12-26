//! Elaborated items stored together: what a pack keeps of the declarations it holds, one table of nodes for all of them, and what each is named by, its form consed alone.
//!
//! **One table for the items stored together.** A structure two declarations spell is one node of the run, restored once for both ([`ItemRun::of`]): consed alone, `/std`'s elaborated items take 16.72 MB against 9.27 MB in one table, and hold 2.18 times the distinct nodes.
//!
//! **Named by what it is alone.** Which items a run holds follows how they were filed, so an item is named by the digest of its form consed in a table of its own ([`ItemRun::identity`]), which says nothing of its neighbours: a unit compiled whole and the same unit compiled over a baseline name each item alike, wherever each was stored.

#[cfg(test)]
mod tests;

use {
    crate::{Item, Sharing},
    curios_archive::Pooled,
    curios_common::{Blob, Digest},
};

/// Elaborated items consed in one table, as a pack keeps them: each a member of the run, by its place in it.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct ItemRun {
    pub items: Vec<Item>,
}

impl ItemRun {
    /// The kind a pack's entry names for a member of a run of items ([`curios_common::Member`]).
    pub const KIND: u8 = 1;

    /// The bytes of a run of `items`, in their order, consed in one table: one node for each structure as it is spelled, under no position ([`Item::shared`]).
    pub fn of<'i>(items: impl IntoIterator<Item = &'i Item>) -> Result<Vec<u8>, String> {
        let sharing = Sharing::new();
        let run = ItemRun {
            items: items
                .into_iter()
                .map(|item| item.shared(&sharing))
                .collect(),
        };

        curios_archive::to_bytes(&run).map(|bytes| bytes.to_vec())
    }

    /// What `item` is named by among the objects of a cabinet: the digest of its form consed in a table of its own and archived alone.
    pub fn identity(item: &Item) -> Result<Digest, String> {
        curios_archive::to_bytes(&item.shared(&Sharing::new())).map(|bytes| Digest::of(&bytes))
    }

    /// `item` alone, as the bytes its [`identity`](ItemRun::identity) is the digest of.
    pub fn alone(item: &Item) -> Result<Blob, String> {
        curios_archive::to_bytes(&item.shared(&Sharing::new()))
            .map(|bytes| Blob::of(bytes.to_vec()))
    }

    /// The members `members` names of the run `bytes` holds, in their order, the run checked once and nothing of it restored but them: what a compile reads of a run that may hold every item of a unit.
    pub fn members(bytes: &[u8], members: &[u32]) -> Result<Vec<Item>, String> {
        let run = curios_archive::access::<ArchivedItemRun>(bytes)?;
        let pooled = Pooled::new();
        members
            .iter()
            .map(|member| {
                let item = usize::try_from(*member)
                    .ok()
                    .and_then(|member| run.items.get(member))
                    .ok_or_else(|| format!("a run holds no member {member}"))?;

                pooled.restore::<Item>(item)
            })
            .collect()
    }
}
