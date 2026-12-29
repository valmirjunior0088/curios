//! What a judgment may spend.
//!
//! Reduction is bounded by a budget, and the budget is a declaration's: it is restored in full at every declaration boundary, so whether a declaration is accepted is a fact about the declaration and never about how much the ones before it spent. Counting work rather than elapsed time is what makes the answer a fact about the program instead of about the machine that ran it. The [`Spend`] is that budget with what has been drawn from it: the work left, the depth reduction has reached, and the heaviest judgment made so far, which a measurement reads.

use {
    crate::{CASES_PART, HYPOTHESES_PART},
    curios_core::{
        BUDGET_CONSUMED, BUDGET_DEPTH, Consumption, Cost, ReduceError, TERM_LOOKS, Term,
    },
    curios_tracing::sample,
    std::{
        cell::{Cell, RefCell},
        sync::{
            Arc,
            atomic::{AtomicBool, Ordering},
        },
    },
};

/// One context's budget and what its judgments have drawn from it.
#[derive(Debug)]
pub struct Spend {
    /// Units of reduction work each declaration may spend, restored by [`Spend::restore`] at every declaration boundary. A transition costs one; a construction costs what it builds, per [`Cost`].
    budget: u64,
    /// Work left in the current declaration's budget. `Cell` because the conversion queue spends through a shared borrow.
    remaining: Cell<u64>,
    /// Whether a charge was refused since the budget was last restored ([`Spend::is_spent`]).
    refused: Cell<bool>,
    /// The value a match around is on that was being computed as the budget ran out, where one was ([`Spend::note_matched`]).
    matched: RefCell<Option<Term>>,
    /// How many guarded reduction levels are live, and the deepest this declaration has reached. `Cell` for `remaining`'s reason; see [`Spend::enter_level`].
    depth: Cell<usize>,
    peak_depth: Cell<usize>,
    /// Raised where another finished the declaration being elaborated first ([`Spend::race`]), and whether this one was cut short for it.
    overtaken: Option<Arc<AtomicBool>>,
    cut: Cell<bool>,
    /// The look count where the declaration being elaborated began, which its [`TERM_LOOKS`] sample is read from ([`Spend::restore`]).
    looked: Cell<u64>,
    /// What asking a declaration's refused bounds again may spend, all of them together and beside its budget ([`HYPOTHESES_PART`]): restored with it, and set aside and overtaken with it, so that what a report or a lint asks again draws on nothing of the attempt's. `None` in that allowance itself, and in a budget while a bound is asked again on its own ([`Spend::take_again`]).
    again: Option<Box<Spend>>,
}

/// What a question asked on a part of a budget leaves to what comes after it ([`Spend::hold_back`]): the units it may not take, and how many levels were live as it began.
pub struct HeldBack {
    units: u64,
    depth: usize,
}

impl Spend {
    /// A budget under which each declaration may spend `budget` units, and beside them what asking its refused bounds again may.
    pub fn new(budget: u64) -> Self {
        Self {
            again: Some(Box::new(Self::alone(Self::part(budget)))),
            ..Self::alone(budget)
        }
    }

    /// Of a budget of `budget` units, what asking refused bounds again may spend beside it.
    fn part(budget: u64) -> u64 {
        budget / HYPOTHESES_PART
    }

    /// `budget` units with nothing beside them.
    fn alone(budget: u64) -> Self {
        Self {
            budget,
            remaining: Cell::new(budget),
            refused: Cell::new(false),
            matched: RefCell::new(None),
            depth: Cell::new(0),
            peak_depth: Cell::new(0),
            overtaken: None,
            cut: Cell::new(false),
            looked: Cell::new(curios_core::looks()),
            again: None,
        }
    }

    /// The units a declaration has for asking its refused bounds again.
    pub fn allowance_again(&self) -> u64 {
        Self::part(self.budget)
    }

    /// Whether what is left of them is being drawn on.
    pub fn is_asked_again(&self) -> bool {
        self.again.is_none()
    }

    /// What is left of them, to be drawn on while a bound is asked again and handed back after ([`Spend::asked_again`]).
    pub fn take_again(&mut self) -> Self {
        *self
            .again
            .take()
            .expect("no bound is asked again inside one that is")
    }

    /// Take back `again`, what a bound was asked again on. Where it was cut short, so is this; a charge it refused is said beside the bound it was refused for, and is none of this budget's.
    pub fn asked_again(&mut self, again: Self) {
        if again.is_cut() {
            self.cut_short();
        }
        self.again = Some(Box::new(again));
    }

    /// The units a claim has for being proved by cases.
    pub fn allowance_of_cases(&self) -> u64 {
        self.budget / CASES_PART
    }

    /// Spend for a claim proved by cases, beside this budget: its allowance, and beside that one for asking again, since each case is asked as any claim is. What overtakes this attempt overtakes it too.
    pub fn of_cases(&self) -> Self {
        let mut cases = Self::new(self.allowance_of_cases());
        cases.race(self.overtaken.clone());

        cases
    }

    /// The units a claim took of `cases`, one [`Spend::of_cases`] made. Where it was cut short, so is this; a charge it refused is said beside the claim it was refused for, and is none of this budget's.
    pub fn took(&self, cases: &Self) -> u64 {
        if cases.is_cut() {
            self.cut_short();
        }

        cases.consumed().units()
    }

    /// Spend for an attempt that another may overtake, which `overtaken` is raised by: from then on nothing more is afforded, so the attempt ends at its next step. `None` for an attempt nobody else makes.
    pub fn race(&mut self, overtaken: Option<Arc<AtomicBool>>) {
        if let Some(again) = &mut self.again {
            again.race(overtaken.clone());
        }
        self.overtaken = overtaken;
        self.cut.set(false);
    }

    /// Spend of `allowance` for what is asked aside from this one's judgments: what overtakes this attempt overtakes it too.
    pub fn aside(&self, allowance: u64) -> Self {
        let mut aside = Self::new(allowance);
        aside.race(self.overtaken.clone());

        aside
    }

    /// Go on from what was asked on `aside`, one [`Spend::aside`] made: where it was cut short, so is this, and a charge it refused was refused here.
    pub fn resume(&self, aside: &Self) {
        self.recall(aside.is_spent());
        if aside.is_cut() {
            self.cut_short();
        }
    }

    /// Count a charge refused, where `spent` says that one was by a budget this one stands for: one set aside from it, or the one a guard's reading ran out of, where that is remembered and not made again.
    pub fn recall(&self, spent: bool) {
        self.refused.set(self.refused.get() || spent);
    }

    /// Afford nothing more, the attempt under way overtaken.
    fn cut_short(&self) {
        self.cut.set(true);
        self.remaining.set(0);
    }

    /// Whether the attempt under way was cut short: what it concludes is no conclusion of its declaration.
    pub fn is_cut(&self) -> bool {
        self.cut.get()
    }

    /// Leave no more than `part` of what is left to spend, for a question that is to take no more of it: what is held back is handed to [`Spend::give_back`] once it is answered. What it takes is charged here, where what is asked on one set aside is not.
    pub fn hold_back(&self, part: u64) -> HeldBack {
        let left = self.remaining.get();
        let units = left.saturating_sub(part);
        self.remaining.set(left - units);

        HeldBack {
            units,
            depth: self.depth.get(),
        }
    }

    /// Take back what was `held`, and the levels a question that ran out never left. An attempt cut short meanwhile affords nothing more.
    pub fn give_back(&self, held: HeldBack) {
        self.depth.set(held.depth);
        *self.matched.borrow_mut() = None;
        if !self.is_cut() {
            self.remaining.set(self.remaining.get() + held.units);
        }
    }

    /// Charge `cost` against the current declaration's budget, failing when it cannot be afforded.
    ///
    /// [`Cost::STEP`] at the three loops that drive reduction and conversion is what makes the budget bound every route into unbounded computation; a construction charge at every allocating fold is what makes it bound the *memory* those routes reach, which a transition count could not see.
    ///
    /// A saturated cost is refused without being compared, so a size that overflowed while being computed can never look affordable. That is the one case where the budget is not consulted at all, and [`Cost`]'s module documentation carries why.
    pub fn spend(&self, cost: Cost) -> Result<(), ReduceError> {
        if cost.is_refused() {
            self.refused.set(true);
            return Err(ReduceError::exhausted(self.budget, cost));
        }

        if let Some(overtaken) = &self.overtaken
            && overtaken.load(Ordering::Relaxed)
        {
            self.cut_short();
        }

        match self.remaining.get().checked_sub(cost.get()) {
            Some(remaining) => {
                self.remaining.set(remaining);
                Ok(())
            }
            None => {
                // Built before the budget moves, from bounded metadata alone — see `curios-cert`'s `Spend::spend`, which does the same thing for the same reason.
                let refusal = ReduceError::exhausted(self.budget, cost);
                self.remaining.set(0);
                self.refused.set(true);

                Err(refusal)
            }
        }
    }

    /// Enter one guarded reduction level, charging [`Cost::FRAME`] when it is deeper than any level this declaration has reached before.
    ///
    /// Per new peak rather than per call, for the reason `curios-cert`'s `Spend::enter_level` states in full: a level's native frame is reclaimed when the level returns, and reduction re-enters itself once per operand and once per spine link, so charging every call would price a stack the reduction is not holding. The certifier charges the same row the same way, which is what lets the two checkers' depth limits be compared.
    pub fn enter_level(&self) -> Result<(), ReduceError> {
        let depth = self.depth.get() + 1;
        self.depth.set(depth);

        if depth > self.peak_depth.get() {
            self.peak_depth.set(depth);
            self.spend(Cost::FRAME)?;
        }

        Ok(())
    }

    /// Leave a guarded reduction level. The peak stands; only the live count falls.
    pub fn leave_level(&self) {
        self.depth.set(self.depth.get() - 1);
    }

    /// Restore the full budget for a new declaration, and with it the depth this declaration may reach before paying again.
    ///
    /// The live count is reset for the reason `curios-cert`'s `Spend::restore_budget` states in full: [`Spend::enter_level`] increments before it charges and propagates the refusal, so an exhausted level is never left, and elaboration continues to the next declaration. A leaked level costs every later declaration [`Cost::FRAME`] for a frame nothing holds.
    ///
    /// **What the declaration it closes consumed is sampled while a recorder listens**, as [`BUDGET_CONSUMED`] and [`BUDGET_DEPTH`] — the first sample's `max` in a fold is the heaviest declaration of whatever the profiled run elaborated, and its distribution says whether that is one declaration or many near it — with [`TERM_LOOKS`] beside them, the nodes its walks looked at, as `curios-cert`'s `Spend::restore_budget` samples the three.
    pub fn restore(&self) {
        sample!(BUDGET_CONSUMED, self.consumed().units());
        sample!(BUDGET_DEPTH, self.peak_depth.get() as u64);
        sample!(TERM_LOOKS, curios_core::looks() - self.looked.get());
        self.looked.set(curios_core::looks());
        self.refill();
    }

    /// Restore the full budget, with the depth that may be reached before paying again and what asking again may spend beside it.
    fn refill(&self) {
        if let Some(again) = &self.again {
            again.refill();
        }
        self.remaining.set(self.budget);
        self.refused.set(false);
        *self.matched.borrow_mut() = None;
        self.depth.set(0);
        self.peak_depth.set(0);
    }

    /// Whether a charge was refused since the budget was last restored, here or on one set aside from it, for what was left or for its size: what was asked was then not asked to its end.
    pub fn is_spent(&self) -> bool {
        self.refused.get()
    }

    /// Note that the budget ran out as `matched`, the value of a match around, was being computed. The first noted stands: of several being computed one for another it is the innermost, and what is asked past a spent budget spends nothing.
    pub fn note_matched(&self, matched: Term) {
        self.matched.borrow_mut().get_or_insert(matched);
    }

    /// What was being computed as the budget ran out, where that was the value of a match around ([`Spend::note_matched`]).
    pub fn matched(&self) -> Option<Term> {
        self.matched.borrow().clone()
    }

    /// The units each declaration may spend.
    pub fn budget(&self) -> u64 {
        self.budget
    }

    /// The units left to spend.
    pub fn remaining(&self) -> u64 {
        self.remaining.get()
    }

    /// What the declaration being elaborated has consumed so far.
    pub fn consumed(&self) -> Consumption {
        Consumption::new(self.budget - self.remaining.get(), self.peak_depth.get())
    }
}
