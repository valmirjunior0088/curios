//! How the members written at a site are matched to the slots of the telescope they fill.
//!
//! One rule serves a call's arguments, a lambda's binders, an arm's binders, a concept literal's entries and the entries after a spread. Plain members are always written, in order. Between two plain members the hidden ones — `@` and `use` — are written in order from the first of their run, and the rest of the run may be left out. A written member's slot is therefore its position in its run, never the next slot of its mark: over `(@A: Type, use Show(A), @B: Type, use Show(B), a: A, b: B)`, `(@B, a, b)` fills `A`'s slot, and `(use dict, a, b)` is refused, since the run opens with `@`.
//!
//! **One cursor, moving forward, is the whole rule.** At a hidden slot the next written member either carries the slot's mark and fills it, or is plain — or absent — and the slot is left to the elaborator; a hidden member of the other mark is out of order. Since the cursor never moves back, the written members of a run are a prefix of it with nothing kept to say so. Which slot a member fills depends on nothing written before it but how many there were, where three queues — one per mark — made `f(x, use d)` and `f(use d, @A, x)` the same call.
//!
//! **A run is the rule's unit, and the plain members pair between runs.** The hidden members of one run meet its hidden slots ([`align_run`]), which can only misplace one ([`Misplaced`]); the plain member that ends the run is the plain slot that ends it, and there alone a count can disagree ([`Misaligned::Missing`], [`Misaligned::Extra`]). A site that pairs its plain members by another rule than their order — the entries after a spread, by their labels — asks the runs alone, and so has no count to answer for.
//!
//! What a slot left out is filled with is its site's to say: a call infers or resolves it, a lambda inserts the binder, an arm binds the payload, a literal resolves the edge or, after a spread, copies it from the base. A written `_` after a mark holds a slot's place and is filled as one left out is, which is how a later member of a run is written alone.

use curios_common::Plicity;

#[cfg(test)]
mod tests;

/// How written members failed to meet their slots. Positions are 0-based: `member` among the written members, `slot` among the telescope's.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Misaligned {
    /// A plain slot with no plain member written for it.
    Missing,
    /// A plain member written with no plain slot left for it.
    Extra { member: usize },
    /// A hidden member written where a hidden slot of the other mark stands.
    Mark { member: usize, slot: usize },
    /// A hidden member with no slot left in its run: written after the run's last slot, or after the plain member the run precedes.
    Surplus { member: usize },
}

/// The plain slot a surplus hidden member stands at — the one the plain members written before it have reached — or `None` where it is written past the last plain slot. A site that binds reports the first as a mark no plain slot takes and the second as a member that claims nothing.
pub fn stands_at(slots: &[Plicity], written: &[Plicity], member: usize) -> Option<usize> {
    let plain_before = written[..member]
        .iter()
        .filter(|mark| **mark == Plicity::Explicit)
        .count();
    slots
        .iter()
        .enumerate()
        .filter(|(_, slot)| **slot == Plicity::Explicit)
        .map(|(index, _)| index)
        .nth(plain_before)
}

/// How a slot is filled: by the written member at this position among the members, or left to the elaborator, which only a hidden slot is, an `@` one or a `use` one. What it is filled with there is its site's to say.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Fill {
    Written(usize),
    /// An `@` slot left out.
    Implicit,
    /// A `use` slot left out.
    Witness,
}

impl Fill {
    /// How a slot of `mark` is filled where no member is written for it, or `None` for a plain slot, which is always written.
    fn left(mark: Plicity) -> Option<Fill> {
        match mark {
            Plicity::Explicit => None,
            Plicity::Implicit => Some(Fill::Implicit),
            Plicity::Witness => Some(Fill::Witness),
        }
    }

    /// This fill of a slot of `mark`, a hidden member written `_` read as its slot left out: it holds the slot's place and says nothing, so the slot is filled as one left out is. `placeholder` says of a written member whether it is `_`, and is asked of a hidden slot's alone.
    pub fn unless_placeholder(
        self,
        mark: Plicity,
        placeholder: impl FnOnce(usize) -> bool,
    ) -> Fill {
        match (self, Fill::left(mark)) {
            (Fill::Written(member), Some(left)) if placeholder(member) => left,
            (fill, _) => fill,
        }
    }

    /// The written member that fills the slot, or `None` where it is left out.
    pub fn member(self) -> Option<usize> {
        match self {
            Fill::Written(member) => Some(member),
            Fill::Implicit | Fill::Witness => None,
        }
    }
}

/// How the hidden members of one run failed to meet its hidden slots. Positions are 0-based within the run: `member` among its members, `slot` among its slots.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Misplaced {
    /// A member written where a slot of the other mark stands.
    Mark { member: usize, slot: usize },
    /// A member with no slot left in the run.
    Surplus { member: usize },
}

/// The members `written` for one run met with the run's `slots`, each slot its mark beside what its site holds of it, and `filled` told of each slot in order: what is held of it, and the member that fills it, numbered within the run, or `None` where it is left out. A member fills the slot whose mark it carries, so the rule compares marks and reads none. Answers how many members the run holds.
fn run<S>(
    slots: impl Iterator<Item = (Plicity, S)>,
    written: impl Iterator<Item = Plicity>,
    mut filled: impl FnMut(S, Option<usize>),
) -> Result<usize, Misplaced> {
    let mut written = written.enumerate().peekable();
    let mut taken = 0;

    for (slot, (mark, held)) in slots.enumerate() {
        match written.peek().copied() {
            None => filled(held, None),
            Some((member, written_under)) if written_under == mark => {
                filled(held, Some(member));
                written.next();
                taken += 1;
            }
            Some((member, _)) => return Err(Misplaced::Mark { member, slot }),
        }
    }

    match written.next() {
        None => Ok(taken),
        Some((member, _)) => Err(Misplaced::Surplus { member }),
    }
}

/// For each slot of one run of hidden slots, the member of `written` that fills it, or `None` where the slot is left to the elaborator: the alignment of a site whose plain members are paired with their slots already, which hands each run with the hidden members written for it.
pub fn align_run(slots: &[Plicity], written: &[Plicity]) -> Result<Vec<Option<usize>>, Misplaced> {
    let mut fills = Vec::with_capacity(slots.len());
    run(
        slots.iter().map(|mark| (*mark, ())),
        written.iter().copied(),
        |(), member| fills.push(member),
    )?;

    Ok(fills)
}

/// How each slot is filled: by a written member, or left to the elaborator, as only a hidden slot is.
pub fn align(slots: &[Plicity], written: &[Plicity]) -> Result<Vec<Fill>, Misaligned> {
    let mut fills = Vec::with_capacity(slots.len());
    let (mut slot, mut member) = (0, 0);

    loop {
        // The run that opens here: the hidden slots up to the next plain one, each beside how it is filled where left out, and the hidden members written up to the next plain one.
        let (first_slot, first_member) = (slot, member);
        member += run(
            slots[first_slot..]
                .iter()
                .map_while(|mark| Fill::left(*mark).map(|left| (*mark, left))),
            written[first_member..]
                .iter()
                .copied()
                .take_while(|mark| *mark != Plicity::Explicit),
            |left, filled| {
                fills.push(match filled {
                    Some(filled) => Fill::Written(first_member + filled),
                    None => left,
                });
            },
        )
        .map_err(|misplaced| match misplaced {
            Misplaced::Mark { member, slot } => Misaligned::Mark {
                member: first_member + member,
                slot: first_slot + slot,
            },
            Misplaced::Surplus { member } => Misaligned::Surplus {
                member: first_member + member,
            },
        })?;
        slot = fills.len();

        // The plain slot that ends the run is the plain member that ends its members.
        match (slots.get(slot), written.get(member)) {
            (Some(_), Some(_)) => {
                fills.push(Fill::Written(member));
                slot += 1;
                member += 1;
            }
            (Some(_), None) => return Err(Misaligned::Missing),
            (None, Some(_)) => return Err(Misaligned::Extra { member }),
            (None, None) => return Ok(fills),
        }
    }
}
