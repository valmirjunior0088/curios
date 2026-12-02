//! What a suite reading through the certifier asks and a reader does not: what a reading spent, and the context it was left under.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, so no build that ships holds it.

use {
    super::*,
    curios_core::{Consumption, UniverseConstraint},
};

impl Certifier<'_> {
    /// The constraints the certifier assumes: those of the declaration whose context it took last ([`Certifier::assume_universes`]), which a suite holding the context a reading stands under reads.
    pub fn assumed_universes(&self) -> &[UniverseConstraint] {
        &self.assumed
    }
}

impl Reader<'_, '_> {
    /// What the declaration being read has consumed since its budget was last restored, which a measurement of what a reading spends takes.
    pub fn consumed(&self) -> Consumption {
        self.certifier.consumed()
    }
}
