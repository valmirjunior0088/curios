//! How each declaration a compilation judges is judged: one value, handed by every entry point of the pipeline from the invocation down to each checker, so a setting of the judgment is added in one place and reaches every path a compilation takes.

use curios_elab::DEFAULT_BUDGET;

/// How each declaration is judged, whichever checker judges it and whichever entry point compiles it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Judging {
    /// Units of reduction work each declaration may spend in either checker, restored at every declaration ([`DEFAULT_BUDGET`] states why a budget counts work rather than time).
    pub budget: u64,
}

impl Default for Judging {
    /// The default budget, [`DEFAULT_BUDGET`].
    fn default() -> Self {
        Self {
            budget: DEFAULT_BUDGET,
        }
    }
}
