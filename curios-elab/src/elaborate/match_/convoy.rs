//! *The convoy*: the function a match on an equation is written as, so that its arm reads the equation's right side as its left.
//!
//! An arm learns from its scrutinee's indices by solving a variable, so `refl()` of a match on `e : Eq()(s, t)` teaches its arm nothing of a `t` no variable solves. Written as the body of a function of that side, applied where the match stands, it does:
//!
//! ```text
//! ((x: T, e': Eq()(s, x), p': Φ(x)) => match e' | refl() => body end)(t, e, p)
//! ```
//!
//! The goal names `x` where it named `t`, the arm solves `x` at `s`, and a proof `p : Φ(t)` standing in the goal is bound again beside it, two proofs of one proposition being one value. One that rests on an arm of the goal's own is a proof there alone, and stays there: in `match t != 0 | true => 10 / t > 1 | false => false end` the guard moves with the side, and the proof of it with the guard. An application and a match on variables are all either checker meets, so the certifier has no rule of it.
//!
//! **The goal moves and no local does.** A local keeps the type it was given, so what the arm computes from it, and from a lemma, still meets it. The arm's body is written outside the function and names neither `x` nor `e'`, so neither enters its scope: it is elaborated with `x` read as `s`, which is what the certifier solves it at, over the proofs bound again alone.
//!
//! **A side that a call of the goal computes to is looked for by a further attempt alone** ([`WrittenAs::Unfolded`]). `mirror(mirror(node(l, x, r)))` names `mirror(mirror(l))` once `mirror` has taken its arm, and the function is then stated at the goal with each such call put for what it computes to ([`unfolded_where`]), as the prover looks for a side in a statement. The two goals are one by computing, and no arm serves both: one answered by a hypothesis at `At(n)` is refused at the `P(f(n))` which that computes to with the side moved. So the text is typed at the goal as it is written, and only a declaration refused so is attempted at the other.
//!
//! **What looking costs is the declaration's own to spend**, since whether the side is found decides what the arm is typed at. What a declaration has computed already is free to compute again, so on an allowance beside the budget a line that has nothing to do with the match would decide whether a call fits. On the budget it only makes the attempt cheaper: one that spends it all stands for nothing, and the refusal of the text as it is written says that the budget ran out. Who pays is a declaration refused as it is written, a budget at most for each further way it is attempted in.
//!
//! **Neither a value nor a closed side is looked for so** ([`value_or_closed`]): `Holds(b)` is `Eq()(b, true)`, and after a match on `e : Eq()(f(n), true)` no proof of `Holds(b)` would answer it.
//!
//! **It is written only where nothing is lost by it.** Where the case already solves a variable the function would leave unsolved, where the goal does not name the side, and where the goal restated is no type, the match is the one it was.

use {
    super::{NominalSplit, circles::may_lead_back, decided, open_payload},
    crate::{
        Context, Error, KeyHead, PartAtType, WrittenAs, abstract_occurrences, arm_spelling,
        check_is_sort, children, holds_a_call, is_proof_of, is_prop, one_once_joined, reduce_with,
        solve_case_indices, unfolded_where, unfolding, value_or_closed, with_parts_at_types,
    },
    curios_common::recurse,
    curios_core::{Bound, Build, Entry, Free, Global, InductType, Probe, Subterm, Term},
    curios_rules::Invert,
    curios_surface::embed,
    std::{collections::HashSet, iter},
};

/// A parameter of the function, beside what it is applied to there.
struct Parameter {
    binder: Free,
    /// Its type, over the parameters before it.
    type_: Term,
    argument: Term,
}

/// Which right sides a match is written as a function of.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Moved {
    /// A term, and no variable, which inversion solves.
    Term,
    /// A variable inversion does not solve, the left side holding it.
    Variable,
}

/// The function a match on `e : Eq()(s, t)` is the body of.
pub struct Convoy {
    /// `s`, the side the arm reads for the other.
    left: Term,
    /// `x`, applied to `t`.
    side: Parameter,
    /// `e'`, applied to `e`.
    equation: Parameter,
    /// Each proof of the goal bound again, one another's type names ahead of it.
    proofs: Vec<Parameter>,
    /// The goal, over the parameters.
    goal: Term,
}

impl Convoy {
    /// The function `split` is written as, where it is a match on an equation whose goal names a right side no variable solves.
    pub fn of(
        context: &mut Context,
        split: &NominalSplit,
        moved: Moved,
    ) -> Result<Option<Self>, Error> {
        let equality = Global::Authored(context.syntax().equality.family.authored());
        if split.name != equality || matches!(&*split.goal, Subterm::Metavar(_)) {
            return Ok(None);
        }
        let Subterm::InductType(InductType { indices, .. }) = &*split.head_type else {
            unreachable!("a resolved scrutinee is a value of its family");
        };
        let ([left, right], [written_left, written_right]) =
            (split.actual_indices.as_slice(), indices.as_slice())
        else {
            unreachable!("an equation has two sides");
        };
        // Decided where it is read: an index solved since an arm around entered puts its value into the goal, and with it a match on a value.
        let goal = decided(&arm_spelling(context, &split.goal));
        let Some(mut moving) = Moving::of(context, right, written_right, moved)? else {
            return Ok(None);
        };
        let stands = moving.stands_in(context, &goal)?;
        let sought = moved == Moved::Term && moving.is_sought_in_calls(context, &goal);
        if !stands && !sought {
            return Ok(None);
        }
        // Asked ahead of what the goal's calls compute to, which may be long.
        if !keeps_what_is_solved(context, split, left, right)? {
            return Ok(None);
        }
        let goal = match sought {
            true => moving.unfolded(context, goal)?,
            false => Some(goal),
        };
        let Some(goal) = goal else {
            return Ok(None);
        };

        let goal = moving.proofs_bound_again(context, &goal)?;

        let (side, equation) = Self::over_its_side(context, split)?;

        // What the goal and each proof's type are read through, the proofs of both bound again already.
        let moved = moving
            .spellings
            .into_iter()
            .map(|spelling| (spelling, side.binder))
            .collect::<Vec<_>>();
        let proofs = moving
            .proofs
            .into_iter()
            .map(|again| Parameter {
                binder: again.binder,
                type_: abstract_occurrences(&again.stated, &moved),
                argument: again.proof,
            })
            .collect();
        let convoy = Self {
            left: written_left.clone(),
            goal: abstract_occurrences(&goal, &moved),
            side,
            equation,
            proofs,
        };

        Ok(convoy.is_typed(context)?.then_some(convoy))
    }

    /// The function `split` is written as where its case would solve a variable that may lead back to itself ([`may_lead_back`]): its own variable is solved in that one's place, and the equation is left standing. The goal names none of it.
    pub fn left_standing(
        context: &mut Context,
        split: &NominalSplit,
    ) -> Result<Option<Self>, Error> {
        let equality = Global::Authored(context.syntax().equality.family.authored());
        let [left, right] = split.actual_indices.as_slice() else {
            return Ok(None);
        };
        if split.name != equality
            || !solved(context, split, left, right)?.is_some_and(|solved| solved.circles)
        {
            return Ok(None);
        }

        let (side, equation) = Self::over_its_side(context, split)?;

        Ok(Some(Self {
            left: split.written_indices()[0].clone(),
            side,
            equation,
            proofs: Vec::new(),
            goal: split.goal.clone(),
        }))
    }

    /// The function's first two parameters: a variable for the right side of the equation `split` is on, and the equation with it.
    fn over_its_side(
        context: &mut Context,
        split: &NominalSplit,
    ) -> Result<(Parameter, Parameter), Error> {
        let [left, right] = split.written_indices() else {
            unreachable!("an equation has two sides");
        };
        let indices = split.indices(context)?;
        let mut telescope = indices.cursor();
        telescope.advance(split.actual_indices[0].clone());
        let Some(Entry { domain, .. }) = telescope.entry() else {
            unreachable!("an equation has two sides");
        };
        let side = Parameter {
            binder: context.fresh(None),
            type_: domain,
            // As it is written: by value a side may hold a case where the value matched is asked for at the type it was declared at, which is no term.
            argument: right.clone(),
        };
        let equation = Parameter {
            binder: context.fresh(None),
            type_: Term::induct_type_at(
                split.name,
                split.universes.clone(),
                split.params.clone(),
                vec![left.clone(), Term::free_var(&side.binder)],
            ),
            argument: split.stands.clone(),
        };

        Ok((side, equation))
    }

    /// Whether the goal and each parameter's type are types over the parameters before them. Where one is not, the term a spelling of the side stands in needs the side itself, and the match is left as it was; a refusal by the budget says nothing of it and is answered.
    fn is_typed(&self, context: &mut Context) -> Result<bool, Error> {
        let typed = context.with_frame(|context| {
            context.asking(|context| {
                for Parameter { binder, type_, .. } in self.parameters() {
                    check_is_sort(context, &embed(type_))?;
                    context.assume(binder, type_);
                }

                check_is_sort(context, &embed(&self.goal))
            })
        });

        Ok(typed.probed()?.is_some())
    }

    fn parameters(&self) -> impl Iterator<Item = &Parameter> {
        [&self.side, &self.equation].into_iter().chain(&self.proofs)
    }

    /// `term`, over the parameters, as the arm reads it: the side read as the one the equation holds it to.
    fn in_the_arm(&self, term: &Term) -> Term {
        term.substitute(&[(self.side.binder, self.left.clone())])
    }

    /// The type the arm is typed at before its case is read, the proofs bound again assumed in the frame being elaborated.
    pub fn enter(&self, context: &mut Context) -> Term {
        for proof in &self.proofs {
            context.assume(&proof.binder, &self.in_the_arm(&proof.type_));
        }

        self.in_the_arm(&self.goal)
    }

    /// The two sides of the equation as the arm reads them, which are one.
    pub fn sides_in_the_arm(&self) -> Vec<Term> {
        vec![self.left.clone(), self.left.clone()]
    }

    /// What the match inside the function is on: the equation bound again.
    pub fn head(&self) -> Term {
        Term::free_var(&self.equation.binder)
    }

    /// The instance the match inside the function eliminates.
    pub fn head_type(&self) -> &Term {
        &self.equation.type_
    }

    /// The goal the match inside the function stands at.
    pub fn goal(&self) -> &Term {
        &self.goal
    }

    /// `matched`, the match inside the function, under its parameters and applied to what each stands for: the function [`Func::kept_side`](curios_core::Func::kept_side) knows.
    pub fn applied(&self, matched: Term) -> Term {
        Term::apply(
            Term::func(
                self.parameters()
                    .map(|parameter| (parameter.binder, parameter.type_.clone())),
                matched,
            ),
            self.parameters()
                .map(|parameter| parameter.argument.clone()),
        )
    }
}

/// The side a goal is read for an occurrence of.
struct Moving {
    side: Term,
    /// What a part that converts with the side is spelled under at its head: one no spelling of the side has is not asked of.
    heads: Vec<KeyHead>,
    /// Each spelling of the side met: its own, then every one a part of the goal had.
    spellings: Vec<Term>,
    /// Each proof of the goal bound again, behind the ones its type holds.
    proofs: Vec<BoundAgain>,
}

/// A proof of the goal whose type names the side, and the binder it is bound again under.
struct BoundAgain {
    proof: Term,
    /// The proposition its place states.
    type_: Term,
    /// That proposition, over the proofs bound again ahead of it.
    stated: Term,
    binder: Free,
}

impl Moving {
    /// `side`, written as `written`, as a goal is read for it: as written, as the certifier spells it, and as it reduces, each with every `match` on a value decided, as the goal is read ([`decided`]). `None` where it is not what `moved` says.
    fn of(
        context: &mut Context,
        side: &Term,
        written: &Term,
        moved: Moved,
    ) -> Result<Option<Self>, Error> {
        let reduced = reduce_with(context, side).probed()?;
        let is_variable = iter::once(side)
            .chain(&reduced)
            .any(|spelling| matches!(&**spelling, Subterm::Var(_)));
        if is_variable != (moved == Moved::Variable) {
            return Ok(None);
        }
        let mut spellings = Vec::new();
        for spelling in [side, written].into_iter().chain(&reduced) {
            let spelling = decided(&arm_spelling(context, spelling));
            if !spellings.contains(&spelling) {
                spellings.push(spelling);
            }
        }

        Ok(Some(Self {
            side: side.clone(),
            heads: spellings.iter().filter_map(KeyHead::named).collect(),
            spellings,
            proofs: Vec::new(),
        }))
    }

    /// Whether `part`, which names no binder of the term it stands in, is the side: spelled as it was met before, or under its head and one with it ([`are_one`]).
    fn is(&mut self, context: &mut Context, part: &Term) -> Result<bool, Error> {
        if self.spellings.contains(part) {
            return Ok(true);
        }
        let one = KeyHead::named(part).is_some_and(|head| self.heads.contains(&head))
            && are_one(context, part, &self.side, true)?;
        if one {
            self.spellings.push(part.clone());
        }

        Ok(one)
    }

    /// Whether the side is looked for in what the calls of `goal` compute to: never a value nor a closed one ([`value_or_closed`]), and only by an attempt that writes a goal so ([`WrittenAs::Unfolded`]). Any other notes that one may find it there.
    fn is_sought_in_calls(&self, context: &mut Context, goal: &Term) -> bool {
        if self.spellings.iter().any(value_or_closed) || !holds_a_call(goal) {
            return false;
        }
        if context.writes_second_matches() == WrittenAs::Unfolded {
            return true;
        }
        context.note_unsought_side();

        false
    }

    /// `goal` with each call that computes to a term the side stands in put for that term, each spelling the side stands there under met. `None` where it stands in the goal neither so nor as it is written.
    fn unfolded(&mut self, context: &mut Context, goal: Term) -> Result<Option<Term>, Error> {
        let unfolded = unfolded_where(context, &goal, |context, call| {
            Ok(self.opened(context, call).probed()?.flatten())
        })?;
        // Read as the goal is: a match the call stood under may be on a value now, and its arm another than the one the side stands in.
        let goal = match unfolded {
            Some(unfolded) => decided(&arm_spelling(context, &unfolded)),
            None => goal,
        };

        Ok(self.stands_in(context, &goal)?.then_some(goal))
    }

    /// What `call` computes to, where the side stands in that. A call that is the side is left as it is, and a closed one is not computed: what it comes to names no local, and a side looked for names one.
    fn opened(&mut self, context: &mut Context, call: &Term) -> Result<Option<Term>, Error> {
        if !call.has_local_free() || self.is(context, call)? {
            return Ok(None);
        }
        let Some(unfolded) = unfolding(context, call)? else {
            return Ok(None);
        };
        let read = decided(&arm_spelling(context, &unfolded));

        Ok(self.stands_in(context, &read)?.then_some(unfolded))
    }

    /// Whether the side stands in `term`, each spelling it stands there under met.
    fn stands_in(&mut self, context: &mut Context, term: &Term) -> Result<bool, Error> {
        let mut stands = false;
        let mut read = HashSet::new();
        let mut pending = vec![term.clone()];
        while let Some(part) = pending.pop() {
            if !read.insert(part.identity()) {
                continue;
            }
            match part.reach() == 0 && self.is(context, &part)? {
                true => stands = true,
                false => pending.extend(children(&part)),
            }
        }

        Ok(stands)
    }

    /// `term` with each proof standing in it whose type names the side under the binder it is bound again by ([`Moving::bound_again`]). One whose type names a binder of `term`'s is at none the function could state, and is passed over.
    fn proofs_bound_again(&mut self, context: &mut Context, term: &Term) -> Result<Term, Error> {
        with_parts_at_types(context, term, |context, placed| {
            self.bound_again(context, placed)
        })
    }

    /// The binder the part `placed` is bound again under, one for the two at one proposition wherever they are met: `None` where it is no proof whose type names the side, or stands in an arm of the goal's own and is none where the match stands, which is where the function would be handed it. The side itself is left as it stands, the binder it moves to being put for it after.
    fn bound_again(
        &mut self,
        context: &mut Context,
        placed: &PartAtType,
    ) -> Result<Option<Term>, Error> {
        let PartAtType {
            part,
            type_,
            in_arm,
        } = *placed;
        if self.is(context, part)? {
            return Ok(Some(part.clone()));
        }
        if !self.stands_in(context, type_)? || !is_prop(context, type_)? {
            return Ok(None);
        }
        let met = self
            .proofs
            .iter()
            .find(|again| again.proof == *part && again.type_ == *type_);
        if let Some(again) = met {
            return Ok(Some(Term::free_var(&again.binder)));
        }
        if in_arm && !is_proof_of(context, part, type_)? {
            return Ok(None);
        }

        let stated = recurse(|| self.proofs_bound_again(context, type_))?;
        let binder = context.fresh(None);
        self.proofs.push(BoundAgain {
            proof: part.clone(),
            type_: type_.clone(),
            stated,
            binder,
        });

        Ok(Some(Term::free_var(&binder)))
    }
}

/// Whether `this` and `that` are one ([`one_once_joined`]). The join is `kept` of a part of a goal and the side: what stands for the side is put for the part, and nothing compares the two after. It is undone with everything else where the match is left as it was ([`NominalSplit::written_as_a_function`]).
fn are_one(context: &mut Context, this: &Term, that: &Term, kept: bool) -> Result<bool, Error> {
    one_once_joined(context, this, that, kept).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::convert_exhausted(this.clone(), that.clone(), refusal)
        })
    })
}

/// What the case of an equation between the left side and another teaches its arm.
struct Solved {
    /// Each variable of the scope, and each field read, it solves.
    read: Vec<Term>,
    /// Whether the two sides stand apart past what it solves.
    apart: bool,
    /// Whether it would solve a variable that may lead back to itself ([`may_lead_back`]), which is left out of the rest: the match is written to solve none ([`Convoy::left_standing`]).
    circles: bool,
}

/// What the case of `split`, a match on an equation, teaches with `right` for its right side: nothing where the two sides clash.
fn solved(
    context: &mut Context,
    split: &NominalSplit,
    left: &Term,
    right: &Term,
) -> Result<Option<Solved>, Error> {
    let cases = split.cases(context, iter::empty(), false);
    let [tag] = cases.as_slice() else {
        unreachable!("an equation has one constructor");
    };
    let payload = split.payload(context, tag)?;
    let indices = split.indices(context)?;

    context.with_frame(|context| {
        let (labels, targets) = open_payload(context, payload);
        let sides = [left.clone(), right.clone()];
        let Invert::Solved(solved) =
            solve_case_indices(context, &indices, &sides, &targets, &labels)?
        else {
            return Ok(None);
        };
        let (circles, solutions) =
            solved
                .solutions
                .into_iter()
                .partition::<Vec<_>, _>(|(name, value)| {
                    !labels.contains(name) && may_lead_back(context, name, value)
                });
        context.refine_solved(&solutions);
        let apart = !are_one(context, left, right, false)?;
        let read = solutions
            .iter()
            .filter(|(name, _)| !labels.contains(name))
            .map(|(name, _)| Term::free_var(name))
            .collect();

        Ok(Some(Solved {
            read,
            apart,
            circles: !circles.is_empty(),
        }))
    })
}

/// Whether the function teaches the arm of `split` what its case does not and all that it does: the sides stand apart past what the case solves, and whatever it solves is solved still where the arm reads the one as the other.
fn keeps_what_is_solved(
    context: &mut Context,
    split: &NominalSplit,
    left: &Term,
    right: &Term,
) -> Result<bool, Error> {
    let Some(today) = solved(context, split, left, right)? else {
        return Ok(false);
    };
    if !today.apart {
        return Ok(false);
    }
    let Some(beneath) = solved(context, split, left, left)? else {
        return Ok(false);
    };

    Ok(today.read.iter().all(|read| beneath.read.contains(read)))
}
