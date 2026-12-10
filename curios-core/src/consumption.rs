//! What a judgment actually spent, as each checker samples it for a measurement to read.
//!
//! [`Cost`](super::Cost)'s `Category` names what a *refused* charge was for, and deliberately promises nothing about dominance — "this is the category of the refused charge, not of whatever consumed the most budget over the declaration". This is the other question, answered for the one row where it can be answered exactly and for free.
//!
//! # Why depth alone, and why that is enough
//!
//! [`Cost::FRAME`](super::Cost::FRAME) is charged once per *new peak* of guarded reduction depth, so a judgment's whole depth bill is its peak times the frame price — an identity, not an estimate, and readable off a counter both checkers already keep. Every other row would need a cumulative accumulator on the hottest path in the trusted base, which `FRAME_UNITS`' own documentation gives as the reason it is a recipe rather than a probe. So this splits a judgment two ways, exactly: what depth cost, and what everything else did.
//!
//! Depth is the only row whose size is set by the reduction *strategy* rather than by the term, so it is the only one where the two checkers can disagree about the same program, which is what this type exists to see.
//!
//! # It is an observation, never a control
//!
//! Nothing in either checker reads a [`Consumption`]. Each files what a declaration's judgment consumed as two samples where it restores its budget, while a recorder listens ([`BUDGET_CONSUMED`], [`BUDGET_DEPTH`]), so a default is set against a figure rather than a guess, and a probe states what a program costs without bisecting a budget from outside the compiler: the heaviest declaration of a recorded walk is the largest of the first sample, beside the second as it was filed with it.

/// The sample each checker files at a declaration's close while a recorder listens: the units its judgment spent, [`Consumption::units`].
pub const BUDGET_CONSUMED: &str = "budget::consumed";

/// The sample each checker files beside [`BUDGET_CONSUMED`]: the deepest guarded reduction level the declaration's judgment reached, [`Consumption::peak_depth`].
pub const BUDGET_DEPTH: &str = "budget::depth";

/// What one declaration's judgment consumed: the units it spent, and the deepest guarded reduction level it reached.
///
/// A reading of a whole walk takes its *heaviest* declaration rather than a sum, because the budget is per declaration and that is the figure a default has to clear.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Consumption {
    units: u64,
    peak_depth: usize,
}

impl Consumption {
    /// A judgment that spent `units` and reached `peak_depth` levels.
    pub fn new(units: u64, peak_depth: usize) -> Self {
        Self { units, peak_depth }
    }

    /// Everything this judgment spent, in the units a budget is denominated in.
    pub fn units(&self) -> u64 {
        self.units
    }

    /// The deepest guarded reduction level it reached: what the frame row charged for, once per new peak, so its bill is this many times [`Cost::FRAME`](super::Cost::FRAME).
    pub fn peak_depth(&self) -> usize {
        self.peak_depth
    }
}
