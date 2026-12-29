//! What a walk concluded of a module it refused, which [`Walk`] hands on to nobody.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, through which a reader's suite reaches it, so no build that ships holds it.

use {
    super::{Certification, Walk},
    curios_cert::Refusal,
};

impl Walk {
    /// Every refusal the walk reached, beside its record of each definition, which a walk that refused anything files nowhere.
    pub fn concluded(self) -> (Vec<Refusal>, Certification) {
        (self.verdicts, self.certification)
    }
}
