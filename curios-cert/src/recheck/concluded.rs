//! What a walk concluded of a module it refused, which [`Walk`] hands on to nobody, and a walk whose judgments remember nothing.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, through which a reader's suite reaches it, so no build that ships holds it.

use {
    super::Walk,
    crate::{Certifier, Making, Refusal},
    curios_core::Certification,
};

impl Walk {
    /// Every refusal the walk reached, beside its record of each definition, which a walk that refused anything files nowhere.
    pub fn concluded(self) -> (Vec<Refusal>, Certification) {
        (self.verdicts, self.certification)
    }
}

impl Making<'static> {
    /// Each judgment within `budget`, by a certifier that remembers nothing ([`Certifier::forgetful`]).
    pub fn forgetful(budget: u64) -> Self {
        Self {
            certifier: &|budget, lent| Certifier::over(budget, lent).forgetful(),
            ..Self::within(budget)
        }
    }
}
