//! *The convoy*: the function a match on an equation is written as, so that its arm reads the equation's right side as its left.
//!
//! An arm learns from its scrutinee's indices by solving a variable, so `refl()` of a match on `e : Eq()(s, t)` teaches its arm nothing of a `t` no variable solves. Written as the body of a function of that side, applied where the match stands, it does:
//!
//! ```text
//! ((x: T, e': Eq()(s, x), p': Φ(x)) => match e' | refl() => body end)(t, e, p)
//! ```
//!
//! The goal names `x` where it named `t`, the arm solves `x` at `s`, and a proof `p : Φ(t)` standing in the goal is bound again beside it, two proofs of one proposition being one value. An application and a match on variables are all either checker meets, so the certifier has no rule of it.
//!
//! **The goal moves and no local does.** A local keeps the type it was given, so what the arm computes from it, and from a lemma, still meets it. The arm's body is written outside the function and names neither `x` nor `e'`, so neither enters its scope: it is elaborated with `x` read as `s`, which is what the certifier solves it at, over the proofs bound again alone.
//!
//! **It is written only where nothing is lost by it.** Where the case already solves a variable the function would leave unsolved, where the goal does not name the side, and where the goal restated is no type, the match is the one it was.

use {
    super::{NominalSplit, converts_uncommitted, open_payload},
    crate::{
        Context, Error, KeyHead, abstract_occurrences, check_is_sort, is_prop, key_spelling,
        reduce_with, refine_head, solve_case_indices,
    },
    curios_analysis::Invert,
    curios_core::{
        Bound, Build, Cases, Entry, Free, Func, Global, InductType, Match, Probe, Subterm, Term,
    },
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
    pub fn of(context: &mut Context, split: &NominalSplit) -> Result<Option<Self>, Error> {
        let equality = Global::Authored(context.syntax().equality.family.qualifier());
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
        let goal = key_spelling(context, &split.goal);
        let Some(mut moving) = Moving::of(context, right, written_right)? else {
            return Ok(None);
        };
        if !moving.stands_in(context, &goal)? || !keeps_what_is_solved(context, split, left, right)?
        {
            return Ok(None);
        }

        let mut standing = Vec::new();
        moving.proofs_in(context, &goal, &mut standing)?;

        let telescope = split.indices(context)?;
        let mut telescope = telescope.cursor();
        telescope.advance(left.clone());
        let Some(Entry { domain, .. }) = telescope.entry() else {
            unreachable!("an equation has two sides");
        };
        let side = Parameter {
            binder: context.fresh(None),
            type_: domain,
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
            argument: split.head.clone(),
        };

        // What the goal and each proof's type are read through: a proof ahead of the side, which it holds.
        let mut replaced = moving
            .spellings
            .into_iter()
            .map(|spelling| (spelling, side.binder))
            .collect::<Vec<_>>();
        let mut proofs = Vec::with_capacity(standing.len());
        for (proof, type_) in standing {
            let binder = context.fresh(None);
            proofs.push(Parameter {
                binder,
                type_: abstract_occurrences(&type_, &replaced),
                argument: proof.clone(),
            });
            replaced.insert(0, (proof, binder));
        }
        let convoy = Self {
            left: written_left.clone(),
            goal: abstract_occurrences(&goal, &replaced),
            side,
            equation,
            proofs,
        };

        Ok(convoy.is_typed(context)?.then_some(convoy))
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

    /// `matched`, the match inside the function, under its parameters and applied to what each stands for.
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

/// The side the arm reads for the other in a function [`Convoy::applied`] writes, which a report writes as the match its author wrote: `None` for any other function. Its parameters are a side, the equation to that side and the proofs bound again, and its body is the match on that equation, whose arm names neither of the first two.
pub fn kept_side(context: &mut Context, function: &Func) -> Option<Term> {
    let equality = Global::Authored(context.syntax().equality.family.qualifier());
    let mut telescope = function.telescope.cursor();
    let side = context.fresh(None);
    telescope.entry()?;
    telescope.advance(Term::free_var(&side));
    let instance = telescope.entry()?.domain;
    let Subterm::InductType(InductType { name, indices, .. }) = &*instance else {
        return None;
    };
    let [left, right] = indices.as_slice() else {
        return None;
    };
    if *name != equality || *right != Term::free_var(&side) || left.mentions_free(&side) {
        return None;
    }
    let equation = context.fresh(None);
    telescope.advance(Term::free_var(&equation));
    while telescope.entry().is_some() {
        telescope.advance(Term::free_var(&context.fresh(None)));
    }

    let body = telescope.body()?;
    let Subterm::Match(Match { head, cases, .. }) = &*body else {
        return None;
    };
    let arm = match cases {
        Cases::Induct { family, .. } if *family == equality => cases.sole_arm()?.1.body().body(),
        _ => return None,
    };
    let written = *head == Term::free_var(&equation)
        && !arm.mentions_free(&side)
        && !arm.mentions_free(&equation);

    written.then(|| left.clone())
}

/// The side a goal is read for an occurrence of.
struct Moving {
    side: Term,
    /// What a part that converts with the side is spelled under at its head: one no spelling of the side has is not asked of.
    heads: Vec<KeyHead>,
    /// Each spelling of the side met: its own, then every one a part of the goal had.
    spellings: Vec<Term>,
}

impl Moving {
    /// `side`, written as `written`, as a goal is read for it: as written, as the certifier spells it, and as it reduces. None where it is a variable, which inversion solves.
    fn of(context: &mut Context, side: &Term, written: &Term) -> Result<Option<Self>, Error> {
        let reduced = reduce_with(context, side).probed()?;
        if iter::once(side)
            .chain(&reduced)
            .any(|spelling| matches!(&**spelling, Subterm::Var(_)))
        {
            return Ok(None);
        }
        let mut spellings = Vec::new();
        for spelling in [side, written].into_iter().chain(&reduced) {
            let spelling = key_spelling(context, spelling);
            if !spellings.contains(&spelling) {
                spellings.push(spelling);
            }
        }

        Ok(Some(Self {
            side: side.clone(),
            heads: spellings.iter().filter_map(KeyHead::of).collect(),
            spellings,
        }))
    }

    /// Whether `part`, which names no binder of the term it stands in, is the side: spelled as it was met before, or under its head and converting with it, nothing committed.
    fn is(&mut self, context: &mut Context, part: &Term) -> Result<bool, Error> {
        if self.spellings.contains(part) {
            return Ok(true);
        }
        let one = KeyHead::of(part).is_some_and(|head| self.heads.contains(&head))
            && converts_uncommitted(context, part, &self.side)?;
        if one {
            self.spellings.push(part.clone());
        }

        Ok(one)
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

    /// The proofs standing in `term` whose type names the side, outermost, each beside that type and behind the ones its type holds, joined to `found`. One under a binder of `term`'s is at no type the function could state, and is passed over.
    fn proofs_in(
        &mut self,
        context: &mut Context,
        term: &Term,
        found: &mut Vec<(Term, Term)>,
    ) -> Result<(), Error> {
        let mut read = HashSet::new();
        let mut pending = vec![term.clone()];
        while let Some(part) = pending.pop() {
            if !read.insert(part.identity()) {
                continue;
            }
            if part.reach() > 0 {
                pending.extend(children(&part));
                continue;
            }
            if self.is(context, &part)? {
                continue;
            }
            let typed = context.parts_at_types(&part).probed().map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(part.clone(), refusal)
                })
            })?;
            let Some(typed) = typed else {
                pending.extend(children(&part));
                continue;
            };
            for child in children(&part) {
                let type_ = typed
                    .iter()
                    .find(|(identity, _)| *identity == child.identity())
                    .map(|(_, type_)| type_);
                match type_ {
                    Some(type_)
                        if child.reach() == 0
                            && self.stands_in(context, type_)?
                            && is_prop(context, type_)? =>
                    {
                        if !found.iter().any(|(proof, _)| *proof == child) {
                            self.proofs_in(context, type_, found)?;
                            found.push((child, type_.clone()));
                        }
                    }
                    _ => pending.push(child),
                }
            }
        }

        Ok(())
    }
}

/// What the case of an equation between the left side and another teaches its arm.
struct Solved {
    /// Each variable of the scope, and each field read, it solves.
    read: Vec<Term>,
    /// Whether the two sides stand apart past what it solves.
    apart: bool,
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
        let Invert::Solved { variables, fields } =
            solve_case_indices(context, &indices, &sides, &targets, &labels)?
        else {
            return Ok(None);
        };
        for (name, solution) in &variables {
            context.refine(name, solution);
        }
        for (read, value) in &fields {
            refine_head(context, read, value)?;
        }
        let apart = !converts_uncommitted(context, left, right)?;
        let read = variables
            .iter()
            .filter(|(name, _)| !labels.contains(name))
            .map(|(name, _)| Term::free_var(name))
            .chain(fields.into_iter().map(|(read, _)| read))
            .collect();

        Ok(Some(Solved { read, apart }))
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

/// The terms `term` holds one level down.
fn children(term: &Term) -> Vec<Term> {
    let mut children = Vec::new();
    Bound::any_term(&**term, &mut |child: &Term| {
        children.push(child.clone());
        false
    });

    children
}
