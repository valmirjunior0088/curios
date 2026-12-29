//! What a walk concluded of a module it refused, which [`Walk`] hands on to nobody, and a walk whose judgments remember nothing.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, through which a reader's suite reaches it, so no build that ships holds it.

use {
    super::{Judging, Refusal, Walk},
    crate::Certifier,
    curios_core::Certification,
};

impl Walk {
    /// Every refusal the walk reached, beside its record of each definition, which a walk that refused anything files nowhere.
    pub fn concluded(self) -> (Vec<Refusal>, Certification) {
        (self.verdicts, self.certification)
    }
}

impl Judging<'static> {
    /// Each judgment within `budget`, by a certifier that remembers nothing ([`Certifier::forgetful`]).
    pub fn forgetful(budget: u64) -> Self {
        Self {
            making: &|budget, lent| Certifier::over(budget, lent).forgetful(),
            ..Self::within(budget)
        }
    }
}
