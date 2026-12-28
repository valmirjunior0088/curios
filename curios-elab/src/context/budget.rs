//! The context's doors to the budget a judgment spends, the trace of what it asks, and the posture it stands in.

use {
    crate::{Answered, Context, DEAD_ARM_ALLOWANCE, EntryName, Error, Question},
    curios_common::Qualifier,
    curios_core::{Cost, Exhaustion, Free, Global, ReduceError, Term, Trace},
    curios_surface::{Minted, island_as_named},
    std::{
        collections::HashMap,
        mem,
        rc::Rc,
        sync::{Arc, atomic::AtomicBool},
    },
};

impl<'s> Context<'s> {
    /// What the attempt under way asked of the declarations around it, taken: its trace, which is its declaration's where the attempt stands.
    pub(crate) fn take_trace(&mut self) -> Trace<Question, Answered> {
        self.typing.traced.take()
    }

    /// Note that the judgment under way asked `question` of the declaration `name`: the part asked is the declaration's to hold. A declaration a recompile keeps is read where the context publishes it, so asking any part of one not yet published is a need ([`Needs::reads_kept`](super::Needs::reads_kept)). What waits on a declaration that has not finished is the door's to say, since one asked whether a lemma applies waits on nothing ([`Context::proof_may_apply`]).
    pub(super) fn asks(&self, name: &Global, question: fn(Global) -> Question) {
        self.typing.traced.note(question(*name), Answered::Part);
        self.reads_kept(name);
    }

    /// Take what a unit's lowering minted, declaration by declaration. Each attempt at a declaration begins its state above what that declaration's lowering minted, and the entry's above the entry's ([`Context::begin_state`]), so no identity either mints is one the other already holds.
    ///
    /// `into_core` mints the binders of every lowered scope, a metavariable for every hole and a level for every written type, and elaboration mints more of each; both draw from one identity space per declaration, so the second source starts above the first. Nothing from another declaration or another unit is in that space: no term the scope replays or the context publishes carries a local or a metavariable.
    pub(crate) fn seed(&mut self, minted: &Rc<Minted>) {
        self.underway.minted = Rc::clone(minted);
    }

    /// [`Spend::spend`](super::Spend::spend).
    pub(crate) fn spend(&self, cost: Cost) -> Result<(), ReduceError> {
        self.typing.spend.spend(cost)
    }

    /// [`Spend::race`](super::Spend::race).
    pub(crate) fn race(&mut self, overtaken: Option<Arc<AtomicBool>>) {
        self.typing.spend.race(overtaken);
    }

    /// [`Spend::is_cut`](super::Spend::is_cut).
    pub(crate) fn is_cut_short(&self) -> bool {
        self.typing.spend.is_cut()
    }

    /// [`Spend::is_spent`](super::Spend::is_spent).
    pub(crate) fn is_spent(&self) -> bool {
        self.typing.spend.is_spent()
    }

    /// Note that the budget ran out as the guard `entry` names was being computed ([`Spend::note_matched`](super::Spend::note_matched)): the value its match is on, as its author wrote it, and for a key a catch-all passed the value dispatched on, where the test is nobody's.
    pub(crate) fn note_spent_on(&self, entry: &EntryName) {
        let matched = self
            .visible_scrutinee_entries()
            .find(|(name, _)| name == entry)
            .map(|(_, held)| match &held.passed {
                Some((_, passed)) => passed.subject.clone(),
                None => held.written.0.clone(),
            });
        if let Some(matched) = matched {
            self.typing.spend.note_matched(matched);
        }
    }

    /// [`Spend::matched`](super::Spend::matched).
    pub(crate) fn spent_on(&self) -> Option<Term> {
        self.typing.spend.matched()
    }

    /// [`Spend::enter_level`](super::Spend::enter_level).
    pub(crate) fn enter_level(&self) -> Result<(), ReduceError> {
        self.typing.spend.enter_level()
    }

    /// [`Spend::leave_level`](super::Spend::leave_level).
    pub(crate) fn leave_level(&self) {
        self.typing.spend.leave_level();
    }

    /// Restore the full budget for a new declaration ([`Spend::restore`](super::Spend::restore)), and forget what was memoized under the one it closes: nothing a budget paid for outlives it.
    pub(crate) fn restore_budget(&mut self) {
        self.typing.spend.restore();
        self.typing.caches.begin_declaration();
    }

    /// `ask` on an `allowance` of its own, the declaration's budget set aside and after it what it was: for a question whose answer is no verdict, a lint's or a report's, or one that a run out answers as a no would be, so what it takes is taken from no judgment. An attempt overtaken meanwhile is cut short in it as anywhere ([`Spend::aside`](super::Spend::aside)).
    pub(crate) fn aside<R>(&mut self, allowance: u64, ask: impl FnOnce(&mut Self) -> R) -> R {
        let aside = self.typing.spend.aside(allowance);
        let budget = mem::replace(&mut self.typing.spend, aside);
        let answered = ask(self);
        let aside = mem::replace(&mut self.typing.spend, budget);
        self.typing.spend.resume(&aside);

        answered
    }

    /// [`Context::aside`] on an allowance as large as a declaration's budget: for what a report asks that may be long to compute, so that what it takes is taken from nothing else the report shows.
    pub(crate) fn aside_whole<R>(&mut self, ask: impl FnOnce(&mut Self) -> R) -> R {
        self.aside(self.typing.spend.budget(), ask)
    }

    /// The units each declaration may spend.
    pub(crate) fn budget(&self) -> u64 {
        self.typing.spend.budget()
    }

    /// [`Spend::remaining`](super::Spend::remaining).
    pub(crate) fn remaining_budget(&self) -> u64 {
        self.typing.spend.remaining()
    }

    /// What a guard may spend the first time it is read or asked: [`DEAD_ARM_ALLOWANCE`], or the whole budget where that is less.
    pub(crate) fn first_allowance(&self) -> u64 {
        DEAD_ARM_ALLOWANCE.min(self.budget())
    }

    /// What `ask` answers of `operand`, one of a fact's, apart from the declaration's budget and on what a guard may spend the first time it is read: `None` where it takes more.
    ///
    /// **One that took more is not asked again**, for as long as the declaration's answers are kept: a fact is read at every bound in its scope, and each would spend the allowance over. What a report found is let go with it ([`Context::reporting`]), so a judgment asks for itself, and its trace holds what it asked.
    pub(crate) fn within_first_allowance<R>(
        &mut self,
        operand: &Term,
        ask: impl FnOnce(&mut Self) -> Result<R, Error>,
    ) -> Result<Option<R>, Error> {
        if self.typing.caches.is_dear(operand) {
            return Ok(None);
        }
        match self.aside(self.first_allowance(), ask) {
            Ok(answered) => Ok(Some(answered)),
            Err(error) if error.is_exhausted() => {
                self.typing.caches.note_dear(operand);

                Ok(None)
            }
            Err(error) => Err(error),
        }
    }

    /// What a guard that ran out of `allowance` may spend the next time: ten times as much, and at last as much as a declaration's budget. `None` once it had that.
    pub(crate) fn next_allowance(&self, allowance: u64) -> Option<u64> {
        let budget = self.budget();

        (allowance < budget).then(|| allowance.saturating_mul(10).min(budget))
    }

    /// `ask` on no more than `part` of what is left to spend, and charged for what it takes ([`Spend::hold_back`](super::Spend::hold_back)): for a question that can be done without, so that one that never ends takes that much and leaves the rest.
    pub(crate) fn on_part<R>(&mut self, part: u64, ask: impl FnOnce(&mut Self) -> R) -> R {
        let held = self.typing.spend.hold_back(part);
        let answered = ask(self);
        self.typing.spend.give_back(held);

        answered
    }

    /// `ask`, a refused bound asked again with the facts of its arms as hypotheses, on what is left of the allowance its declaration has for that ([`HYPOTHESES_PART`](crate::HYPOTHESES_PART)), the budget set aside and after it what it was.
    pub(crate) fn on_hypotheses<R>(&mut self, ask: impl FnOnce(&mut Self) -> R) -> R {
        let again = self.typing.spend.take_again();
        let budget = mem::replace(&mut self.typing.spend, again);
        let answered = ask(self);
        let again = mem::replace(&mut self.typing.spend, budget);
        self.typing.spend.asked_again(again);

        answered
    }

    /// Whether a refused bound is being asked again where the context stands ([`Context::on_hypotheses`]).
    pub(crate) fn is_on_hypotheses(&self) -> bool {
        self.typing.spend.is_asked_again()
    }

    /// The allowance a declaration has for asking its refused bounds again ([`HYPOTHESES_PART`](crate::HYPOTHESES_PART)).
    pub(crate) fn hypotheses_allowance(&self) -> u64 {
        self.typing.spend.allowance_again()
    }

    /// The module the declaration being elaborated is declared in (empty for the root): the one the member under way is, where a group elaborates, and otherwise the item's. `None` when no surface item is being elaborated — which suppresses the representation-privacy checks (see the field's invariant).
    pub(crate) fn island(&self) -> Option<&Qualifier> {
        let item = self.underway.posture.island()?;

        Some(
            self.typing
                .frames
                .member()
                .map_or(item, |member| &member.island),
        )
    }

    /// The module `name` is declared in, its island: what the unit's lowering recorded of a name of its own ([`Minted::island`]), what the unit in scope that declares it recorded of it, and where the name itself stands for one no lowering recorded ([`island_as_named`]). Asked of another declaration it is a read of what that declaration is ([`Question::Kind`]), which states where it stands.
    pub(crate) fn island_of(&self, name: &Global) -> Qualifier {
        self.asks(name, Question::Kind);
        match self.underway.minted.shared(name) {
            Some(mints) => mints.island,
            None => self
                .typing
                .program
                .island_in_scope(name)
                .unwrap_or_else(|| island_as_named(name)),
        }
    }

    /// The module `name`, which the unit being elaborated declares, is declared in: what [`Context::island_of`] answers, with nothing asked. Where a declaration stands is its own to know, and the walk reads it of a declaration it is about to elaborate.
    pub(crate) fn own_island(&self, name: &Global) -> Qualifier {
        self.underway.minted.island(name)
    }

    /// Whether the representation of the nominal declaration `name` is closed to the declaration under way: private, `rep_public` being whether it is exported, and declared in a module the declaration under way does not stand within. A private representation is its module's and that module's submodules'. Never closed to a judgment that stands nowhere, which re-derives what elaboration already admitted ([`Context::with_suppressed_privacy`]).
    pub(crate) fn closed_representation(&self, name: &Global, rep_public: bool) -> bool {
        !rep_public
            && self
                .island()
                .is_some_and(|island| !island.is_within(&self.island_of(name)))
    }

    /// Set the current module before elaborating an item (see `elaborate_declarations_suffix`).
    pub(crate) fn set_island(&mut self, island: Qualifier) {
        // Every item boundary also lands a `define_entry` clear, but this one keeps the cache's soundness independent of that ordering.
        self.typing.caches.invalidate_for_island_change();
        self.underway.posture.stand(Some(island));
    }

    /// Run `f` where the declaration `owner` is written, `None` for an entry's final term, then stand where the context stood: a goal is reported once the walk has left the declaration that wrote it, and what its reader writes ([`Context::reader_writes`]) and what is open to them ([`Context::closed_representation`]) is asked where they stand.
    pub(crate) fn standing_at<R>(
        &mut self,
        owner: Option<Global>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let island = owner.map_or_else(Qualifier::empty, |name| self.own_island(&name));
        let declaration = mem::replace(&mut self.underway.declaration, owner);
        let stood = self.underway.posture.stand(Some(island));
        self.typing.caches.invalidate_for_island_change();
        let result = f(self);
        self.typing.caches.invalidate_for_island_change();
        self.underway.posture.stand(stood);
        self.underway.declaration = declaration;

        result
    }

    /// Run `f` with no island — suppressing the representation-privacy checks for re-derivation of already-elaborated terms, whose machinery-built projections were never subject to surface privacy in the first place. The bracket is the only way to clear an island, so no context can be left permanently altered.
    pub(crate) fn with_suppressed_privacy<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let previous = self.underway.posture.stand(None);
        let result = f(self);
        self.underway.posture.stand(previous);

        result
    }

    /// Whether a refused bound is being asked again, with the facts of its arms as hypotheses.
    pub(crate) fn asking_again(&self) -> bool {
        self.underway.posture.asking_again()
    }

    /// The proof the variable `name` stands for, where a refused bound is being asked again and `name` was put for one.
    pub(crate) fn proof_behind(&self, name: &Free) -> Option<&Term> {
        self.underway.posture.proof_behind(name)
    }

    /// Run `f` as a refused bound's second asking, `proofs` holding each variable put for a proof there beside that proof.
    pub(crate) fn with_asking_again<R>(
        &mut self,
        proofs: HashMap<Free, Term>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let previous = self.underway.posture.set_asking_again(Some(proofs));
        let result = f(self);
        self.underway.posture.set_asking_again(previous);

        result
    }

    /// Whether the procedure that proves a bound from the facts in scope is running, so it is not asked again from inside its own candidate.
    pub(crate) fn entailing(&self) -> bool {
        self.underway.posture.entailing()
    }

    /// Run `f` as that procedure, which is not asked again until `f` returns.
    pub(crate) fn with_entailing<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let previous = self.underway.posture.set_entailing(true);
        let result = f(self);
        self.underway.posture.set_entailing(previous);

        result
    }
}
