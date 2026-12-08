//! What applying a definition is, as its checker files it: a value the program computes from its arguments, or a proof erasure deletes with them, and of a proof each parameter its body obtains a proposition from.
//!
//! Representation, not analysis: `curios-analysis` reads a definition's body for it and each checker files what it read beside the definition's [`Applications`](crate::Applications), so a proof that calls a lemma reads what the lemma does with its argument where no checker hands it the lemma's body.

/// What applying a definition is, as its checker filed it.
///
/// **A proof is read by what it obtains from, a computed definition by what it is handed.** The program computes an application of a datum's or a type's definition, every argument first, so it obtains nothing from what the program did not compute and is no value where it is handed what is none. A proof's application is erased with its arguments unevaluated, so it is a value however it was called, and what it obtains a proposition from is what the program hands it there: [Totality of the erased program](../../documentation/design/soundness/totality-of-the-erased-program.md) has a proof obtain a proposition only from a value.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Obtains {
    /// The program computes its application: a datum's or a type's definition.
    Computed,
    /// A proof: for each parameter of its leading lambdas in order, whether its body obtains a proposition from it.
    Proof(Vec<bool>),
}

impl Obtains {
    /// Whether the definition's body obtains a proposition from its parameter at `position`: never a computed definition's, and a proof's past the parameters it states, which an argument its leading lambdas answer a function for reaches, always.
    pub fn from(&self, position: usize) -> bool {
        match self {
            Obtains::Computed => false,
            Obtains::Proof(parameters) => parameters.get(position).copied().unwrap_or(true),
        }
    }

    /// What applying a definition is where its body is read for nothing: a computed one's application, and a proof obtaining from every parameter, which [`Obtains::from`] answers past the parameters a summary states.
    pub fn unread(proof: bool) -> Self {
        match proof {
            true => Obtains::Proof(Vec::new()),
            false => Obtains::Computed,
        }
    }

    /// Whether the definition is a proof.
    pub fn is_proof(&self) -> bool {
        matches!(self, Obtains::Proof(_))
    }
}
