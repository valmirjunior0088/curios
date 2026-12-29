//! What the suites read of the constraint store and no judgment does: how deep its speculation stands, and how often a constraint has been rewritten.

use super::*;

impl ConstraintStore {
    /// How many speculative scopes are open.
    pub fn speculation(&self) -> usize {
        self.speculation
    }

    /// How many times a constraint has been rewritten, whether or not the rewrite stands.
    pub fn rewritten(&self) -> u64 {
        self.epoch.count()
    }

    /// Each constraint the store holds, beside where it was raised.
    pub fn raised(&self) -> impl Iterator<Item = (&UniverseConstraint, &UniverseConstraintOrigin)> {
        self.raised
            .iter()
            .map(|raised| (&raised.constraint, &raised.origin))
    }
}
