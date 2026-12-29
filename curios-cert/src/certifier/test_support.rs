//! What a suite asks the certifier and no judgment does: what a declaration has spent, and a certifier whose memo stores nothing.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, through which a reader's suite reaches it, so no build that ships holds it.

use {
    super::*,
    curios_core::{ClosedMemo, Consumption, GroundSort, RecursionAt, Term},
    curios_rules::{By, HeldHeads},
    std::mem,
};

/// A memo that stores nothing, so every reduct, sort, typing and verdict is derived again. Its points where what was remembered stops standing are the storing memo's, over tables that stay empty, and the closed machine's table lives one run.
struct Uncached(Memos);

impl Memo for Uncached {
    fn held(&self, _: &RecursionAt) -> Option<HeldHeads> {
        None
    }

    fn store_held(&mut self, _: RecursionAt, _: HeldHeads) {}

    fn whnf(&self, _: &Term, _: bool, _: bool, _: bool) -> Option<Term> {
        None
    }

    fn store_whnf(&mut self, _: Term, _: bool, _: bool, _: bool, _: Term) {}

    fn sort(&self, _: &Term, _: bool, _: bool) -> Option<(Option<Prefix>, GroundSort)> {
        None
    }

    fn store_sort(&mut self, _: Term, _: bool, _: bool, _: Prefix, _: GroundSort) {}

    fn infer(&self, _: &Term, _: bool) -> Option<(Option<Prefix>, Term)> {
        None
    }

    fn store_infer(&mut self, _: Term, _: bool, _: Prefix, _: Term) {}

    fn checked(&self, _: &Term, _: &Term, _: bool) -> Option<(Option<Prefix>, ())> {
        None
    }

    fn store_checked(&mut self, _: &Term, _: &Term, _: bool, _: Prefix) {}

    fn converted(
        &self,
        _: &By,
        _: &Term,
        _: &Term,
        _: bool,
        _: bool,
    ) -> Option<(Option<Prefix>, Converted)> {
        None
    }

    fn store_converted(&mut self, _: (By, Term, Term), _: bool, _: bool, _: Prefix, _: Converted) {}

    fn closed(&mut self) -> &mut ClosedMemo {
        self.0.closed()
    }

    fn begin_closed_run(&mut self) -> Option<ClosedMemo> {
        Some(mem::take(self.0.closed()))
    }

    fn end_closed_run(&mut self, outer: Option<ClosedMemo>) {
        if let Some(outer) = outer {
            *self.0.closed() = outer;
        }
    }

    fn begin_declaration(&mut self) {
        self.0.begin_declaration();
    }

    fn begin_equations(&mut self) {
        self.0.begin_equations();
    }

    fn set_aside(&mut self, plain: bool) -> Aside {
        self.0.set_aside(plain)
    }

    fn hand_back(&mut self, aside: Aside) {
        self.0.hand_back(aside);
    }

    fn begin_binding(&mut self) {
        self.0.begin_binding();
    }
}

/// An environment that answers for no name.
struct Nothing;

impl Environment for Nothing {
    fn signature(&self, _: &Global) -> Option<Signature<'_>> {
        None
    }

    fn body(&self, _: &Global) -> Option<Body<'_>> {
        None
    }

    fn believed(&self, _: &Global) -> bool {
        false
    }

    fn reached(&self, _: &Global) -> Vec<Global> {
        Vec::new()
    }
}

impl Certifier<'_> {
    /// A certifier with nothing in scope: what a suite below the walk writes its declarations to and puts its terms to.
    pub fn new(budget: u64) -> Self {
        Self::over(budget, &Nothing)
    }

    /// [`Certifier::new`] whose memo stores nothing ([`Certifier::forgetful`]).
    pub fn uncached(budget: u64) -> Self {
        Self::new(budget).forgetful()
    }

    /// This certifier with a memo that stores nothing, every reduction derived again: what a suite holds a verdict to beside the one a compile's certifier reaches, since a memo may move a resource verdict and no other.
    pub fn forgetful(self) -> Self {
        Self {
            memos: Box::new(Uncached(Memos::new())),
            ..self
        }
    }

    /// What the declaration under judgment has consumed so far (`Spend::consumed`), which this crate's tests read between two judgments, a reader's suite through [`Reader::consumed`](crate::Reader::consumed), and the elaborator's beside its own where it holds the two to one charge.
    pub fn consumed(&self) -> Consumption {
        self.spend.consumed()
    }
}
