//! A term's hash up to its levels and sorts: one for every spelling of it apart in them alone.
//!
//! **A node's is made of its own structure and its children's.** The structure is hashed with its children, its levels and its sorts stood down, an identity read by its value as the structural hash reads one, and the children's hashes are joined to it in order. A metavariable's is its spine's, which the spine keeps as it is built ([`MetavarSpine`](super::MetavarSpine)), joined with the metavariable's identity, so no entry is visited.
//!
//! It finds a candidate and never answers: two terms of one hash are one term up to their levels and sorts, or a collision ([`Term::hash_up_to_universes`]).

#[cfg(test)]
mod tests;

use {
    super::{Metavar, Subterm, Term},
    crate::{Build, Traverse, Visit},
    std::{
        collections::hash_map::DefaultHasher,
        hash::{Hash, Hasher},
    },
};

/// The hash of `subterm`, every child's filled.
pub fn unlevelled(subterm: &Subterm) -> u64 {
    let mut hasher = DefaultHasher::new();
    subterm
        .traverse(&mut Visit::masking_levels(Term::prop(), true))
        .hash(&mut hasher);
    subterm.any_child_term(&mut |child| {
        child.unlevelled_filled().hash(&mut hasher);
        false
    });
    hasher.finish()
}

/// The hash of a metavariable's node, read off its spine's.
pub fn unlevelled_metavar(metavar: &Metavar) -> u64 {
    let mut hasher = DefaultHasher::new();
    (
        metavar.id,
        &metavar.origin,
        metavar.spine.len(),
        metavar.spine.unlevelled(),
    )
        .hash(&mut hasher);
    hasher.finish()
}
