//! What a judgment writes to the universe solver while a declaration elaborates: the constraints a comparison raises, a scheme's instance at an occurrence, a fresh level or sort. Each write that moves the solver advances the memo tables' universe stamp, since a sort or a verdict judged against the solver as it stood may be another now.
//!
//! **A constraint decided as it is asked is judged**, where a hearing is in force, one a scheme restates at an occurrence as one a comparison raises: held or refused, a `level` judgment of it written as the store answers. One the store records is decided with the rest where the declaration closes its levels, which is judged there.
//!
//! Closing a declaration's levels into its scheme is none of these. The context alone holds the solver, so it alone closes them, beside the caches that closing rewrites.

#[cfg(test)]
mod test_support;

use {
    crate::{Constrained, Occurrence, RecordAt, UniverseSolver, UniverseStateToken},
    curios_common::Entropy,
    curios_core::{
        Build, Extent, Hearing, Level, Quality, Term, UniverseConstraintOrigin, UniverseContext,
        UniverseError, UniverseRole, Universes,
    },
    curios_tracing::{Outcome, judged},
    std::rc::Rc,
};

/// Write a judgment of the level constraint `question`, concluding `outcome`: one the store decided as it was asked, or one of the conflict a declaration's levels closed on.
pub fn level_judged(question: String, outcome: Outcome) {
    judged!(Hearing::LEVEL, question).outcome(outcome);
}

/// Judge the constraint `question` asks, where a hearing wrote it and the store decided it as it was asked: held, or refused; one it recorded is decided with the rest at the next check, and judged there.
fn constraint_judged(question: Option<String>, constrained: &Result<Constrained, UniverseError>) {
    let Some(question) = question else {
        return;
    };
    match constrained {
        Ok(Constrained::Held) => level_judged(question, Outcome::Holds),
        Ok(Constrained::Recorded) => {}
        Err(UniverseError::Inconsistency { .. }) => level_judged(question, Outcome::Mismatch),
        Err(_) => level_judged(question, Outcome::Failed),
    }
}

/// The universe solver borrowed for one judgment's writes, beside the hearing in force, which a constraint decided as it is asked is judged through.
pub struct UniverseMutation<'a> {
    solver: &'a mut UniverseSolver,
    stamp: &'a Entropy,
    before: UniverseStateToken,
    hearing: Option<Rc<Hearing>>,
}

impl<'a> UniverseMutation<'a> {
    pub fn new(
        solver: &'a mut UniverseSolver,
        stamp: &'a Entropy,
        hearing: Option<Rc<Hearing>>,
    ) -> Self {
        let before = solver.state_token();
        Self {
            solver,
            stamp,
            before,
            hearing,
        }
    }

    pub fn add_eq(
        &mut self,
        left: Level,
        right: Level,
        origin: UniverseConstraintOrigin,
    ) -> Result<Constrained, UniverseError> {
        let question = self
            .hearing
            .as_ref()
            .map(|hearing| hearing.equates(&left, &right));
        let constrained = self.solver.add_eq(left, right, origin);
        constraint_judged(question, &constrained);
        constrained
    }

    pub fn add_leq(
        &mut self,
        lower: Level,
        upper: Level,
        origin: UniverseConstraintOrigin,
    ) -> Result<Constrained, UniverseError> {
        let question = self
            .hearing
            .as_ref()
            .map(|hearing| hearing.bounds(&lower, &upper));
        let constrained = self.solver.add_leq(lower, upper, origin);
        constraint_judged(question, &constrained);
        constrained
    }

    /// [`UniverseSolver::add_weak_eq`], asked by `Context::meet_weakly` alone, which knows whether it may be recorded.
    pub fn add_weak_eq(&mut self, left: Level, right: Level) {
        self.solver.add_weak_eq(left, right);
    }

    pub fn settle_leq(
        &mut self,
        lower: Level,
        upper: Level,
        origin: UniverseConstraintOrigin,
    ) -> bool {
        let question = self
            .hearing
            .as_ref()
            .map(|hearing| hearing.bounds(&lower, &upper));
        let settled = self.solver.settle_leq(lower, upper, origin);
        if let Some(question) = question {
            level_judged(
                question,
                if settled {
                    Outcome::Holds
                } else {
                    Outcome::Mismatch
                },
            );
        }
        settled
    }

    pub fn unify_qualities(&mut self, this: Quality, that: Quality, site: Option<Extent>) -> bool {
        self.solver.unify_qualities(this, that, site)
    }

    pub fn joined_quality(&mut self, fields: &[Quality], at: RecordAt) -> Quality {
        self.solver.joined_quality(fields, at)
    }

    pub fn instantiate(
        &mut self,
        context: &UniverseContext,
        occurrence: Occurrence,
    ) -> Result<Universes, UniverseError> {
        let hearing = self.hearing.as_deref();
        self.solver.instantiate(
            context,
            occurrence,
            |restated| hearing.map(|hearing| hearing.bounds(&restated.lower, &restated.upper)),
            constraint_judged,
        )
    }

    pub fn instantiate_at(
        &mut self,
        context: &UniverseContext,
        universes: &Universes,
        occurrence: Occurrence,
    ) -> Result<(), UniverseError> {
        let hearing = self.hearing.as_deref();
        self.solver.instantiate_at(
            context,
            universes,
            occurrence,
            |restated| hearing.map(|hearing| hearing.bounds(&restated.lower, &restated.upper)),
            constraint_judged,
        )
    }

    /// A fresh level standing for `beside` at an occurrence of its own ([`UniverseSolver::fresh_beside`]).
    pub fn fresh_beside(
        &mut self,
        beside: &Level,
        origin: Option<UniverseConstraintOrigin>,
    ) -> Result<Level, UniverseError> {
        self.solver.fresh_beside(beside, origin).map(Level::meta)
    }

    /// The sort of a type left to inference: its quality and its level each a metavariable of its own ([`UniverseSolver::fresh_quality`]), so the first sort it is held to decides whether it is a proposition's or a type's.
    pub fn fresh_sort(&mut self) -> Term {
        let quality = self.solver.fresh_quality();
        let level = self.solver.fresh(UniverseRole::Flexible, None);
        Term::sort_at(quality, Level::meta(level))
    }

    /// The sort of a proposition left to inference: [`UniverseMutation::fresh_sort`] with its quality stated, for a part of what is known a proposition — every field of a record of propositions is one.
    pub fn fresh_prop_sort(&mut self) -> Term {
        let level = self.solver.fresh(UniverseRole::Flexible, None);
        Term::sort_at(Quality::Prop, Level::meta(level))
    }
}

impl Drop for UniverseMutation<'_> {
    fn drop(&mut self) {
        stamp_if_moved(self.solver, self.before, self.stamp);
    }
}

/// Advance `stamp` where `solver` no longer stands as it did at `before`: a normalized ground or reflexive comparison reads as no write, so asking one costs no remembered sort and no verdict.
pub fn stamp_if_moved(solver: &UniverseSolver, before: UniverseStateToken, stamp: &Entropy) {
    if solver.state_token() != before {
        stamp.fresh();
    }
}
