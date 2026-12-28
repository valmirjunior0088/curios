//! The question a completing term asks of a conversion it awaits, with spines held: what it is asked for, and what it remembers while it is asked.

use {
    super::{Conversion, Converted},
    curios_common::Keyed,
    std::{collections::HashMap, mem},
};

/// What a completing term seeks of a conversion it awaits, asked again with spines held ([`Context::holding_spines`](crate::Context::holding_spines)).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Sought {
    /// What two calls of one head agree on, met at a step of the two sides' unfolding or as two calls of a recursive member: what the program's own calls spell, taken ahead of what may read it.
    Agreement,
    /// Whatever the comparison solves, though it still waits: one operand of an operation holds two calls that agree while another waits, and an application of a metavariable imitated against a type former solves the function while its arguments do. The answers nothing in the program states are taken here alone, at whatever depth they stand ([`Solutions::seeks_solution`](super::Solutions::seeks_solution)).
    Solution,
    /// What [`Sought::Solution`] seeks, where nothing more can give the family a function's goal waits for: the `F` of `Hom(F, (X: Type) => G(Bool, X))` with `G` open is then guessed at as one no goal asks of is. Anywhere else the pair waits, since a later line may give the family.
    Guess,
}

/// A question asked with spines held.
///
/// **Its memory opens and closes with it.** What two calls come to with spines held is one answer among several, which conversion gives nowhere else, so the elaborator's own table of comparisons neither files a pair a metavariable stands in nor answers one ([`Context::remember_same`](crate::Context::remember_same)). A question for an agreement asks one pair of arguments many times, since an argument is met again inside the body it is handed to, and a pair that did not agree is answered from here until something in it is solved, which spells it otherwise.
#[derive(Debug)]
pub struct HeldSpines {
    sought: Sought,
    /// Whether what is solved now is a step's proposal ([`HeldSpines::proposes`]).
    proposes: bool,
    /// The pairs of arguments that did not agree, each spelled with what was solved as it was asked, beside where that answer stands.
    disagreed: HashMap<Keyed<Conversion>, Converted>,
}

impl HeldSpines {
    pub fn new(sought: Sought) -> Self {
        Self {
            sought,
            proposes: false,
            disagreed: HashMap::new(),
        }
    }

    /// Whether the arguments of two calls are being compared for what they propose: the calls are asked again with it taken, and it is withdrawn where they are refused.
    pub fn proposes(&self) -> bool {
        self.proposes
    }

    /// Begin or end a proposal, answering what stood before.
    pub fn set_proposes(&mut self, proposes: bool) -> bool {
        mem::replace(&mut self.proposes, proposes)
    }

    pub fn sought(&self) -> Sought {
        self.sought
    }

    /// The answer remembered of a pair that did not agree, which stands where its binders and the pairs it unfolded let it.
    pub fn disagreement(&self, conversion: &Keyed<Conversion>) -> Option<&Converted> {
        self.disagreed.get(conversion)
    }

    pub fn note_disagreement(&mut self, conversion: Keyed<Conversion>, converted: Converted) {
        self.disagreed.insert(conversion, converted);
    }
}
