//! What a suite asks the certifier and no judgment does: what a declaration has spent, and a certifier whose memo stores nothing.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, through which a reader's suite reaches it, so no build that ships holds it.

use {
    super::*,
    curios_analysis::{By, Classification, Erased, HeldHeads},
    curios_common::SyntaxRegistry,
    curios_core::{ClosedMemo, Consumption, RecGroup, Term},
    std::{mem, rc::Rc},
};

/// A memo that stores nothing, so every reduct, sort, typing and verdict is derived again. Its points where what was remembered stops standing are the storing memo's, over tables that stay empty, and the closed machine's table lives one run.
struct Uncached(Memos);

impl Memo for Uncached {
    fn classification(&self, _: &Term) -> Option<Rc<Classification>> {
        None
    }

    fn store_classification(&mut self, _: Term, _: Classification) {}

    fn held(&self, _: &RecGroup) -> Option<Option<HeldHeads>> {
        None
    }

    fn store_held(&mut self, _: RecGroup, _: Option<HeldHeads>) {}

    fn whnf(&self, _: &Term, _: bool, _: bool) -> Option<Term> {
        None
    }

    fn store_whnf(&mut self, _: Term, _: bool, _: bool, _: Term) {}

    fn sort(&self, _: &Term, _: bool, _: bool) -> Option<(Option<Prefix>, Sort)> {
        None
    }

    fn store_sort(&mut self, _: Term, _: bool, _: bool, _: Prefix, _: Sort) {}

    fn half(&self, _: &Term, _: bool) -> Option<(Option<Prefix>, Option<Erased>)> {
        None
    }

    fn store_half(&mut self, _: Term, _: bool, _: Prefix, _: Option<Erased>) {}

    fn infer(&self, _: &Term, _: bool) -> Option<(Option<Prefix>, (Term, bool))> {
        None
    }

    fn store_infer(&mut self, _: Term, _: bool, _: Prefix, _: (Term, bool)) {}

    fn checked(&self, _: &Term, _: &Term, _: bool) -> Option<(Option<Prefix>, bool)> {
        None
    }

    fn store_checked(&mut self, _: &Term, _: &Term, _: bool, _: Prefix, _: bool) {}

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

    fn begin_sizes(&mut self) {
        self.0.begin_sizes();
    }

    fn discard_typings(&mut self) {
        self.0.discard_typings();
    }
}

impl Certifier<'_> {
    /// A certifier whose memo stores nothing, every reduction derived again: what a suite holds a verdict to beside the one a compile's certifier reaches, since a memo may move a resource verdict and no other.
    pub fn uncached(budget: u64, syntax: SyntaxRegistry) -> Self {
        Self {
            memos: Box::new(Uncached(Memos::new())),
            ..Self::new(budget, syntax)
        }
    }

    /// What the declaration under judgment has consumed so far (`Spend::consumed`), which this crate's tests read between two judgments, a reader's suite through [`Reader::consumed`](crate::Reader::consumed), and the elaborator's beside its own where it holds the two to one charge.
    pub fn consumed(&self) -> Consumption {
        self.spend.consumed()
    }
}
