//! What the prover asks the elaborator's conversion of the atoms it reads a bound over, and what is answered.

use {
    curios_core::{Hearing, Term},
    curios_tracing::judged,
    std::iter,
};

/// What the prover asks of the atoms it classes ([`asked_of_atoms`](crate::asked_of_atoms)).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClassAsked<'a> {
    /// Whether two atoms are one as they stand, with nothing committed.
    One(&'a Term, &'a Term),
    /// Whether two atoms an open level or sort stood between would be one once those are joined, with nothing committed: asked of the classes of a group, to find whether every two of them would be.
    OnceJoined(&'a Term, &'a Term),
    /// A group joined, its first atom and the others, each to the first: their open levels and sorts committed one where that makes every atom one with the first, and nothing committed where it does not, so the group is joined whole or not at all.
    Joined(&'a Term, &'a [Term]),
}

/// What the elaborator's conversion answers of them ([`ClassAsked`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClassFound {
    /// The atoms are one, as asked.
    One,
    /// The atoms are not one, as asked.
    Apart,
    /// Asked [`ClassAsked::One`]: the two are not one as they stand, and an open level or sort stood between them, so joined they may be.
    Withheld,
}

impl ClassAsked<'_> {
    /// This question put to `same`, written through `hearing` as one judgment of the classing ([`Hearing::CLASSING`]): the atoms asked about, how they are asked, and what was found.
    pub fn put<E>(
        self,
        hearing: Option<&Hearing>,
        same: &mut impl FnMut(ClassAsked<'_>) -> Result<ClassFound, E>,
    ) -> Result<ClassFound, E> {
        let judged = hearing.map(|hearing| {
            let (question, asked) = match self {
                ClassAsked::One(this, that) => (hearing.are_one([this, that]), "as they stand"),
                ClassAsked::OnceJoined(this, that) => {
                    (hearing.are_one([this, that]), "once joined")
                }
                ClassAsked::Joined(first, others) => {
                    (hearing.are_one(iter::once(first).chain(others)), "joined")
                }
            };
            judged!(Hearing::CLASSING, question, asked = asked)
        });
        let found = same(self);
        if let Some(judged) = judged {
            judged.outcome(match &found {
                Ok(ClassFound::One) => curios_tracing::Outcome::Holds,
                Ok(ClassFound::Apart) => curios_tracing::Outcome::Mismatch,
                Ok(ClassFound::Withheld) => curios_tracing::Outcome::Blocked,
                Err(_) => curios_tracing::Outcome::Failed,
            });
        }

        found
    }
}

impl From<bool> for ClassFound {
    /// A yes or a no, nothing withheld.
    fn from(one: bool) -> Self {
        match one {
            true => ClassFound::One,
            false => ClassFound::Apart,
        }
    }
}
