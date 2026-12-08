/// Whether a binder/argument participates in implicit-argument insertion, and how an omitted one is filled. The marks are part of a function type's identity: conversion refuses two function types whose plicity vectors differ before comparing a single domain, which is what lets a witness key read them off a type. Erasure never reads them — its keep/drop decisions are sort-driven.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived]
pub enum Plicity {
    Explicit,
    Implicit,
    /// A `use` binder/argument: filled by witness resolution (concept lookup) rather than unification when omitted at a call site.
    Witness,
}

/// The slot a written position names among fields marked `marks`, in order: a position counts the plain fields, a hidden one taking none, as the decision that a hidden member takes no position holds; none past the last plain field.
pub fn position_slot(marks: impl IntoIterator<Item = Plicity>, position: usize) -> Option<usize> {
    marks
        .into_iter()
        .enumerate()
        .filter(|(_, mark)| *mark == Plicity::Explicit)
        .map(|(slot, _)| slot)
        .nth(position)
}

/// The written position of slot `slot` among fields marked `marks`, in order, [`position_slot`]'s inverse: the plain fields before it, and none for a hidden field, which takes no position.
pub fn slot_position(marks: impl IntoIterator<Item = Plicity>, slot: usize) -> Option<usize> {
    let mut marks = marks.into_iter();
    let position = marks
        .by_ref()
        .take(slot)
        .filter(|mark| *mark == Plicity::Explicit)
        .count();

    (marks.next()? == Plicity::Explicit).then_some(position)
}
