//! Which half of a program erasure deletes: its proofs and its types, a pair both checkers name.

/// What erasure deletes of a program, by what a term is: a proof, or a type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Erased {
    Proof,
    Type,
}

impl std::fmt::Display for Erased {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Erased::Proof => write!(formatter, "proof"),
            Erased::Type => write!(formatter, "type"),
        }
    }
}
