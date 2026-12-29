//! *Names of its own*: the function a second match on a variable is written as, so that its arm keeps the names its author gave it.
//!
//! A match on a variable whose case is known is its arm at the parts the variable is known to hold ([`Known`](super::Known)), whose names may be another term's: in the arm of `v : Vect(n)` at `cons(k, r)`, the arm `m + 1` of a match on `n` is written at `k`. The size order, which reads nothing an index solved, holds `k` below nothing of `n`. Written as the body of a function of the variable, applied where the match stands, the arm binds its name:
//!
//! ```text
//! ((x: Nat, e: Eq()(x, k + 1)) =>
//!     match x | 0 => match e end | m + 1 => match e | refl() => body end end)(n, Eq/refl())
//! ```
//!
//! `x` stands for `n`, so `m` is below it, and `e` makes `m` the `k` its body is typed with it as. Every other arm is the one `e` rules out, whatever its author wrote there, which no run takes. An application and two matches on variables are all either checker meets, so the certifier has no rule of it.
//!
//! **It is written only where a recursion is attempted again** ([`WrittenAs::Apart`](crate::WrittenAs::Apart)). `Eq/refl()` proves `Eq()(n, k + 1)` only while `n` is a variable an arm solved: opened at `y + z` the match is no term, so what the elaborator would infer through it is refused, and what it would prove is proved over a name for `y + z`, which the prover gives it, or not at all. A function written so at first would lose what is read through it today; a recursion not shown to end is opened nowhere, so one that is shown to end by it loses at most a proof that held whatever the recursion answers, and what it costs to compute a call that nothing computed before.

use {
    super::beneath_equation,
    crate::{Context, Error, equal_to_value, zonk_solved_term_metas},
    curios_common::Plicity,
    curios_core::{Atom, Build, Cases, Free, Global, InductArm, Many, Match, Scope, Subterm, Term},
};

/// The function a match on a variable known to be at one case is the body of, the arm of that case keeping names of its own.
pub struct OwnNames {
    /// `x`, applied to the variable.
    side: Free,
    /// The variable's type.
    type_: Term,
    /// `e`, applied to the proof that computes.
    equation: Free,
    /// What `e` states, over `x`.
    stated: Term,
    applied_to: [Term; 2],
    /// The family of `e`, with its one constructor and the binders of the arm at it, which nothing reads.
    family: Global,
    refl: Atom,
    payload: Vec<(Free, Plicity)>,
}

impl OwnNames {
    /// The function a match on `stands`, a variable of type `type_` known to be `value`, is written as. `None` where no program could state the equation there ([`equal_to_value`]).
    pub fn of(
        context: &mut Context,
        [stands, type_]: [&Term; 2],
        value: &Term,
    ) -> Result<Option<Self>, Error> {
        let side = context.fresh(None);
        let value = context.certifier_spelling(value);
        let Some((stated, proof)) = equal_to_value(context, (&side, type_, stands), &value)? else {
            return Ok(None);
        };
        let [stated, proof] = [stated, proof].map(|term| zonk_solved_term_metas(context, &term));

        let family = Global::Authored(context.syntax().equality.family.authored());
        let equality = context
            .induct_decl(&family)
            .expect("the family an equation was just stated at is declared");
        let refl = equality
            .constructor_order()
            .next()
            .expect("an equation has a constructor")
            .clone();
        let marks = equality
            .payload_plicities(&refl)
            .expect("a family declares each constructor of its order");

        Ok(Some(Self {
            // The proof is handed to the function from outside it, where the variable stands for itself.
            applied_to: [stands.clone(), proof.substitute(&[(side, stands.clone())])],
            side,
            type_: type_.clone(),
            equation: context.fresh(None),
            stated,
            family,
            refl,
            payload: marks
                .into_iter()
                .map(|mark| (context.fresh(None), mark))
                .collect(),
        }))
    }

    /// What the match stands over within the function.
    pub fn head(&self) -> Term {
        Term::free_var(&self.side)
    }

    /// The arm of the case the variable is at, `case` over `binders`, each at its type, with `body` as it was typed: beneath what `e` says of the arm's names ([`beneath_equation`]), which makes them the parts the body was typed with them as.
    pub fn taken(
        &self,
        context: &mut Context,
        (binders, case): (&[(Free, Term)], &Term),
        goal: &Term,
        body: Term,
    ) -> Result<Term, Error> {
        let finished = body.clone();
        let stepped = context.with_frame(|context| {
            context.assume(&self.side, &self.type_);
            for (binder, type_) in binders {
                context.assume(binder, type_);
            }
            context.refine_solved(&[(self.side, case.clone())]);
            context.assume(&self.equation, &self.stated);

            beneath_equation(
                context,
                &Term::free_var(&self.equation),
                &self.stated,
                goal,
                Box::new(|_, _| Ok(finished)),
            )
        })?;

        Ok(match stepped {
            Some(stepped) => stepped,
            None => self.matched(goal, body),
        })
    }

    /// `match e | refl() => body end`, where the match says all there is by itself.
    fn matched(&self, goal: &Term, body: Term) -> Term {
        let binders = self.payload.iter().map(|(binder, _)| binder);
        let marks = self.payload.iter().map(|(_, mark)| *mark);
        let body = Scope::close(Many(self.payload.len()), &binders.collect::<Vec<_>>(), body);
        let arm = InductArm::new(body, marks.collect());

        self.eliminated(
            goal,
            vec![(self.refl.clone(), arm)],
            Some(self.stated.clone()),
        )
    }

    /// The arm of a case the variable is not at, `match e end`.
    pub fn ruled_out(&self, goal: &Term) -> Term {
        self.eliminated(goal, Vec::new(), None)
    }

    fn eliminated(&self, goal: &Term, cases: Vec<(Atom, InductArm)>, stated: Option<Term>) -> Term {
        Subterm::Match(Match {
            head: Term::free_var(&self.equation),
            goal: goal.clone(),
            cases: Cases::Induct {
                family: self.family,
                cases,
                default: None,
                stated,
            },
        })
        .into()
    }

    /// The function, `matched` its body, applied where the match stands.
    pub fn applied(&self, matched: Term) -> Term {
        let parameters = [
            (self.side, self.type_.clone()),
            (self.equation, self.stated.clone()),
        ];

        Term::apply(Term::func(parameters, matched), self.applied_to.clone())
    }
}
