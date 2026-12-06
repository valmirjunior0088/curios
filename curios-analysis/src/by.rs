//! What a pair is compared by, which both checkers pose their goals with and the shared chain hands its operands back with.

use curios_core::{Build, Term};

/// What a pair is compared by: what its position says of the type its two sides have.
///
/// **Three positions, and no stand-in for two of them.** A rule that is right at one is wrong at another. Eta by a type ends everywhere but at a head: a projection's head expanded is projected again, and the goal in hand is posed again without end. Two types need no lookup, and a value whose position says nothing of its type is decided by nothing else. Read off one stand-in, every rule is withheld wherever it would be wrong at one of the three.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum By {
    /// The type both sides have, which directs the comparison. Two types are compared at a sort ([`By::sort`]).
    Type(Term),
    /// The type a lookup gives the sides, where their position gives none: an arm's body, a body or a component of a pair compared at none, and the two terms a question reduction asks is about.
    Lookup,
    /// Their structure alone: a head, which is what an application or a projection takes apart. No rule a type directs is asked of it.
    Structure,
}

impl By {
    /// What two types are compared by: a sort. No rule reads which, since a sort directs none.
    pub fn sort() -> Self {
        Self::Type(Term::type_ground())
    }

    /// The type both sides have, where their position gives it.
    pub fn type_(&self) -> Option<&Term> {
        match self {
            Self::Type(type_) => Some(type_),
            Self::Lookup | Self::Structure => None,
        }
    }
}
