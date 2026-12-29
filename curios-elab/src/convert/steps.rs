//! What two calls of one head agree on, met as the two sides of a pair are unfolded a step at a time: how a completing term learns what an implicit is from the calls its arguments' types spell.
//!
//! `x < 64` is a call of a witness's method, which is `Nat/lt`, whose body is the operation `x + 1 <= 64`, which a rule rewrites to `x <= 63`. Reduced whole, it meets `?a < ?b` as `?a + 1 <= ?b`, and what the two calls had in common is gone. So the forms each side passes through are listed, and every two of one head are compared by their arguments, those the fewest steps down first.
//!
//! **A step proposes and never decides.** What its arguments solve is one answer among those a definition that is not injective has. The pair is asked again with that taken, by the comparison any pair is asked by, and where that refuses it what was solved is withdrawn and the next step is taken. So what is accepted here is accepted by that comparison, and the certifier, which meets no metavariable, has no rule of its own to match.

use {
    super::{
        Binders, Convert, Outcome, Pairs, Problem, Relation, apply_param_types, argument_by,
        argument_converts, asked_once, refused_before,
    },
    crate::{Context, Conversion, Met, applied_head, conjoins, disjoins, reduce_forced, stepped},
    curios_analysis::{
        By, Obligation, WeakHeadHost, member_named, step_let, two_literals, written_congruence,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Apply, Build, Cost, Instance, Intrinsic, Inward, Match, MetavarOrigin, Proj, ReduceError,
        Reducer, Subterm, Term, instantiate_universes,
    },
    std::mem,
};

/// What the arguments of two calls come to, each compared with the one in its place ([`arguments_agree`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Arguments {
    /// Each converts with the other's, by whatever that solved.
    Agree,
    /// Each does but at a `use` slot still open, which was passed over.
    AgreePastSlot,
    /// One is refused, or still waits once the rest have been asked.
    Differ,
}

/// The arguments of two calls, or the operands of two operations, each beside the one in its place with what the two are compared by.
#[derive(Default)]
struct Parts {
    paired: Vec<(By, Term, Term)>,
    /// Whether a `use` slot still open was passed over.
    past_slot: bool,
}

impl Parts {
    /// Add the arguments of two applications, each at the type the left head's telescope gives it.
    ///
    /// A `use` slot still open is passed over where spines are held: it is resolution's to fill, or reduction's where the definition keeps its dictionary, and held to the other spine's it would take a dictionary the call takes no notice of where its implicit is written.
    fn add(
        &mut self,
        context: &mut Context,
        binders: &Binders,
        this: &Apply,
        that: &Apply,
    ) -> Result<(), ReduceError> {
        let types = apply_param_types(context, binders, &this.head, &this.arguments)?;
        for (index, (this, that)) in this.arguments.iter().zip(&that.arguments).enumerate() {
            if context.holds_spines()
                && this.plicity == Plicity::Witness
                && (open_slot(context, &this.term) || open_slot(context, &that.term))
            {
                self.past_slot = true;
                continue;
            }
            self.paired.push((
                argument_by(types.as_deref(), index),
                this.term.clone(),
                that.term.clone(),
            ));
        }

        Ok(())
    }

    /// Whether every pair converts, by whatever that solves. One that waits is asked again once those beside it have solved something, so the order they are written in decides nothing: `?f(?a)` says nothing of `?f`, and holds once `through(?f, ?a)` beside it has said what both are. A round that solves nothing ends it: what waits then waits on something the two calls do not say.
    ///
    /// **Two literals end the asking before it begins** ([`two_literals`]). They are refused whatever the rest solve, so asked in their place they would be refused again for each way a call beside them is solved, and at each call that one holds. Read as they are written, they cost nothing.
    ///
    /// **So does a pair with nothing left to solve that this question refused before** ([`refused_before`]), which is looked up and not compared. A call is met again at each step of the one around it, with other of its metavariables solved, and what a nest beside such a pair solves is taken back each time the pair is reached. One not asked yet keeps its place: what tells it apart may be long to compute, where one beside it is refused at once.
    fn agree(
        self,
        context: &mut Context,
        binders: &Binders,
        pairs: &Pairs,
    ) -> Result<Arguments, ReduceError> {
        let mut paired = self.paired;
        if paired
            .iter()
            .any(|(_, this, that)| two_literals(this, that))
        {
            return Ok(Arguments::Differ);
        }
        for (by, this, that) in &paired {
            if refused_before(context, binders, pairs, by, this, that)? {
                return Ok(Arguments::Differ);
            }
        }
        loop {
            let committed = context.solutions_committed();
            let mut waiting = Vec::new();
            for (by, this, that) in paired {
                match argument_converts(context, binders, pairs, &by, &this, &that)? {
                    Some(true) => {}
                    Some(false) => return Ok(Arguments::Differ),
                    None => waiting.push((by, this, that)),
                }
            }
            if waiting.is_empty() {
                return Ok(match self.past_slot {
                    true => Arguments::AgreePastSlot,
                    false => Arguments::Agree,
                });
            }
            if context.solutions_committed() == committed {
                return Ok(Arguments::Differ);
            }
            paired = waiting;
        }
    }
}

/// What the arguments of two applications come to, compared with one another ([`Parts::agree`]).
pub fn arguments_agree(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    this: &Apply,
    that: &Apply,
) -> Result<Arguments, ReduceError> {
    let mut parts = Parts::default();
    parts.add(context, binders, this, that)?;

    parts.agree(context, binders, pairs)
}

/// Whether `term` is a `use` slot nothing has filled.
fn open_slot(context: &Context, term: &Term) -> bool {
    matches!(&**term, Subterm::Metavar(metavar)
        if matches!(metavar.origin, MetavarOrigin::Witness(_))
            && context.metavar_solution(metavar.id).is_none())
}

/// What a pair's term learns from the steps of its two sides ([`Convert::agree_at_a_step`]).
pub enum Learned {
    /// Two calls agree, and with what that solved the pair holds.
    Holds,
    /// Two calls agree, and with what that solved the pair waits still.
    Waits,
    /// No two calls agree by solving anything.
    Nothing,
}

impl Convert {
    /// Ask `problem`, whose sides hold a metavariable nothing has solved, what two calls of one head agree on: the forms its sides pass through are compared two by two, those the fewest steps down first, and the first two that agree by solving something, with the pair not refused once that is taken, are what it learns. What was solved then stands.
    pub fn agree_at_a_step(
        &mut self,
        context: &mut Context,
        problem: &Problem,
    ) -> Result<Learned, ReduceError> {
        if !context.any_unsolved([&problem.this, &problem.that]) {
            return Ok(Learned::Nothing);
        }
        let these = unfolded_forms(context, &problem.this)?;
        if these.is_empty() {
            return Ok(Learned::Nothing);
        }
        let those = unfolded_forms(context, &problem.that)?;

        for steps in 0..these.len() + those.len() {
            for (this, that) in at_steps(&these, &those, steps) {
                let committed = context.solutions_committed();
                let (solved, learned, stands) = context.kept_where(
                    |context| {
                        let arguments = context.proposing(|context| {
                            forms_agree(context, &problem.binders, &problem.pairs, this, that)
                        });
                        let solved = context.solutions_committed() != committed;
                        let learned = match arguments {
                            Ok(Arguments::Agree | Arguments::AgreePastSlot) if solved => {
                                self.asked_again(context, problem)
                            }
                            // Two calls of a definition as they are posed, one by their arguments with nothing to solve: the congruence such a pair is first compared by, in both checkers. A method read off a witness is no such call, the certifier unfolding one.
                            Ok(Arguments::Agree) if steps == 0 && calls_definition(this) => {
                                Self::one_instance(context, this, that).map(|one| match one {
                                    true => Learned::Holds,
                                    false => Learned::Nothing,
                                })
                            }
                            Ok(_) => Ok(Learned::Nothing),
                            Err(error) => Err(error),
                        };
                        let stands = matches!(learned, Ok(Learned::Holds | Learned::Waits));

                        (solved, learned, stands)
                    },
                    |(_, _, stands)| *stands,
                );
                let learned = learned?;
                if stands {
                    self.progress |= solved;
                    return Ok(learned);
                }
            }
        }

        Ok(Learned::Nothing)
    }

    /// `problem` asked again with what a step solved taken, by the comparison any pair is asked by: with no spines held, so that nothing under it takes a step of its own.
    fn asked_again(
        &self,
        context: &mut Context,
        problem: &Problem,
    ) -> Result<Learned, ReduceError> {
        let mut run = Convert::new(problem.clone(), false, self.extent, self.site.clone());
        run.telling = self.telling;

        Ok(
            match context.releasing_spines(|context| run.outcome(context))? {
                Outcome::Converts => Learned::Holds,
                Outcome::Blocked(_) => Learned::Waits,
                Outcome::Mismatch(_) => Learned::Nothing,
            },
        )
    }
}

/// The pairs of forms `steps` down in all, the left side's outermost first.
fn at_steps<'t>(
    these: &'t [Term],
    those: &'t [Term],
    steps: usize,
) -> impl Iterator<Item = (&'t Term, &'t Term)> {
    these
        .iter()
        .take(steps + 1)
        .enumerate()
        .filter_map(move |(down, this)| Some((this, those.get(steps - down)?)))
}

/// What two forms agree on where they are calls of one head, compared along the whole of their path, or one operation as it is written ([`written_congruence`], and [`connected`] of `&&` and `||`). [`Arguments::Differ`] where they are neither, and where the question has asked the two before and they did not agree ([`asked_once`]): a form is met again under each call it stands in.
fn forms_agree(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    this: &Term,
    that: &Term,
) -> Result<Arguments, ReduceError> {
    let operands = match (&**this, &**that) {
        (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => {
            let Some(operands) = written_congruence(this, that) else {
                return Ok(Arguments::Differ);
            };
            Some(operands)
        }
        (Subterm::Match(_), Subterm::Match(_)) => {
            let Some(operands) = connected(this, that) else {
                return Ok(Arguments::Differ);
            };
            Some(operands)
        }
        _ if one_head(this, that) => None,
        _ => return Ok(Arguments::Differ),
    };

    let conversion = Conversion {
        by: By::Structure,
        this: this.clone(),
        that: that.clone(),
        relation: Relation::Equal,
    };
    let mut arguments = Arguments::Differ;
    asked_once(
        context,
        binders,
        pairs,
        Met::Calls,
        conversion,
        |context, _| {
            arguments = match operands {
                Some(operands) => Parts {
                    paired: operands
                        .into_iter()
                        .map(|Obligation { by, this, that }| (by, this, that))
                        .collect(),
                    past_slot: false,
                }
                .agree(context, binders, pairs)?,
                None => path_agrees(context, binders, pairs, this, that)?,
            };

            Ok(Some(arguments != Arguments::Differ))
        },
    )?;

    Ok(arguments)
}

/// The operands of two terms that are both `&&`, or both `||`, each the match it is on its first operand: the first beside the first and the second beside the second. `None` of any other pair.
fn connected(this: &Term, that: &Term) -> Option<Vec<Obligation>> {
    let both = |joins: fn(&Term) -> Option<[&Term; 2]>| Some((joins(this)?, joins(that)?));
    let (these, those) = both(conjoins).or_else(|| both(disjoins))?;

    Some(
        these
            .into_iter()
            .zip(those)
            .map(|(this, that)| Obligation {
                by: By::Type(Term::intrinsic(Intrinsic::BoolType)),
                this: this.clone(),
                that: that.clone(),
            })
            .collect(),
    )
}

/// Whether `call` applies a definition's name, and no field of what one answers.
fn calls_definition(call: &Term) -> bool {
    matches!(&**call, Subterm::Apply(_)) && matches!(&**applied_head(call), Subterm::Instance(_))
}

/// Whether two calls take one path to one name, applying as many arguments at each step of it.
fn one_head(mut this: &Term, mut that: &Term) -> bool {
    loop {
        let ((this_step, this_head), (that_step, that_head)) = match (this.inward(), that.inward())
        {
            (Some(this), Some(that)) => (this, that),
            (None, None) => {
                return matches!(
                    (&**this, &**that),
                    (Subterm::Instance(this), Subterm::Instance(that)) if this.name == that.name
                );
            }
            (Some(_), None) | (None, Some(_)) => return false,
        };
        let one_step = match (this_step, that_step) {
            (Inward::Applied(this), Inward::Applied(that)) => {
                this.arguments.len() == that.arguments.len()
            }
            (Inward::Field(this), Inward::Field(that)) => this == that,
            (Inward::Applied(_), Inward::Field(_)) | (Inward::Field(_), Inward::Applied(_)) => {
                false
            }
        };
        if !one_step {
            return false;
        }
        (this, that) = (this_head, that_head);
    }
}

/// What the arguments of two calls of [`one_head`] come to, those of every step of the path together, the root's first.
fn path_agrees(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    mut this: &Term,
    mut that: &Term,
) -> Result<Arguments, ReduceError> {
    let mut steps = Vec::new();
    while let (Some((this_step, this_head)), Some((that_step, that_head))) =
        (this.inward(), that.inward())
    {
        if let (Inward::Applied(this), Inward::Applied(that)) = (this_step, that_step) {
            steps.push((this, that));
        }
        (this, that) = (this_head, that_head);
    }

    let mut parts = Parts::default();
    for (this, that) in steps.into_iter().rev() {
        parts.add(context, binders, this, that)?;
    }

    parts.agree(context, binders, pairs)
}

/// The forms `term` passes through as the call at its head is unfolded, the outermost first: each call, and last the operation its unfolding comes to, before any rule rewrites it, `&&` and `||` among them, which are a match. They end at a recursive member's call, which is compared as one, since a run of it passes through states nobody wrote; at a type former, whose node keeps its arguments; and where nothing is left to unfold.
fn unfolded_forms(context: &mut Context, term: &Term) -> Result<Vec<Term>, ReduceError> {
    let mut forms = Vec::new();
    let mut term = opened(context, term.clone())?;
    loop {
        if let Subterm::Intrinsic(intrinsic) = &*term {
            if !intrinsic.is_type_former() {
                forms.push(term);
            }
            return Ok(forms);
        }
        if conjoins(&term).is_some() || disjoins(&term).is_some() {
            forms.push(term);
            return Ok(forms);
        }
        let called = match term.called() {
            Some(Instance { name, .. }) if term.is_call() => *name,
            _ => return Ok(forms),
        };
        if context.called_member(&term).is_some()
            || context.induct_decl(&called).is_some()
            || context.struct_decl(&called).is_some()
        {
            return Ok(forms);
        }
        let Some(unfolded) = root_unfolded(context, &term)? else {
            return Ok(forms);
        };
        forms.push(term);
        term = opened(context, unfolded)?;
    }
}

/// The first form past its own that `sought` answers yes to, of those `term` passes through as the call at its head is unfolded: [`unfolded_forms`] read for one of them, but that a recursive member's call is unfolded too, once, since what a run of it passes through past that is a state nobody wrote. `None` where it comes to no such form.
pub fn unfolded_to(
    context: &mut Context,
    term: &Term,
    sought: impl Fn(&Term) -> bool,
) -> Result<Option<Term>, ReduceError> {
    let mut form = opened(context, term.clone())?;
    let mut recursed = false;
    loop {
        if context.called_member(&form).is_some() && mem::replace(&mut recursed, true) {
            return Ok(None);
        }
        let Some(unfolded) = root_unfolded(context, &form)? else {
            return Ok(None);
        };
        form = opened(context, unfolded)?;
        if sought(&form) {
            return Ok(Some(form));
        }
    }
}

/// What `call`, a recursion's, comes to once its run has left the recursion: the first form that is no call of it, as that form is written, so `Str` of one that answers the `T` it was handed. `None` where the run stops inside, at a match that waits.
pub fn run_out(context: &mut Context, call: &Term) -> Result<Option<Term>, ReduceError> {
    let called = |term: &Term| term.called().map(|called| called.name);
    let own = called(call);
    let mut form = call.clone();
    while called(&form) == own {
        let Some(unfolded) = root_unfolded(context, &form)? else {
            return Ok(None);
        };
        form = opened(context, unfolded)?;
    }

    Ok((!matches!(&*form, Subterm::Match(_))).then_some(form))
}

/// `call` with the definition at the root of its path in place of its name, a recursive member's body for a member, and `None` where the name stands for nothing here.
fn root_unfolded(context: &Context, call: &Term) -> Result<Option<Term>, ReduceError> {
    Ok(match &**call {
        Subterm::Apply(Apply { head, arguments }) => {
            recurse(|| root_unfolded(context, head))?.map(|head| {
                Subterm::Apply(Apply {
                    head,
                    arguments: arguments.clone(),
                })
                .into()
            })
        }
        Subterm::Proj(Proj { head, field }) => {
            recurse(|| root_unfolded(context, head))?.map(|head| {
                Subterm::Proj(Proj {
                    head,
                    field: field.clone(),
                })
                .into()
            })
        }
        Subterm::Instance(Instance { name, universes }) => match member_named(context, call) {
            Some(member) => Some(member.unfolding()),
            None => context
                .declared_value(name, universes)
                .map(|value| instantiate_universes(&value, universes))
                .transpose()
                .map_err(ReduceError::Universe)?,
        },
        _ => None,
    })
}

/// `term` reduced at its head by every step that unfolds no definition: a lambda's application, a field of a literal, a `let`, a local or a metavariable that stands for a value, and a `match` whose scrutinee, reduced, says which arm it takes.
fn opened(context: &mut Context, mut term: Term) -> Result<Term, ReduceError> {
    loop {
        context.spend(Cost::STEP)?;
        let read: Term = match &*term {
            Subterm::Apply(Apply { head, arguments }) => {
                let head = recurse(|| opened(context, head.clone()))?;
                if matches!(&*head, Subterm::Func(_)) {
                    context.spend(Cost::beta(arguments.len() as u64))?;
                }
                Subterm::Apply(Apply {
                    head,
                    arguments: arguments.clone(),
                })
                .into()
            }
            Subterm::Proj(Proj { head, field }) => Subterm::Proj(Proj {
                head: recurse(|| opened(context, head.clone()))?,
                field: field.clone(),
            })
            .into(),
            Subterm::Match(Match { head, goal, cases }) => Subterm::Match(Match {
                head: reduce_forced(context, head.clone())?,
                goal: goal.clone(),
                cases: cases.clone(),
            })
            .into(),
            Subterm::Let(let_) => {
                term = step_let(context, let_.clone())?;
                continue;
            }
            Subterm::Var(_) | Subterm::Metavar(_) => match WeakHeadHost::stands_for(context, &term)
            {
                Some(value) => {
                    term = value;
                    continue;
                }
                None => return Ok(term),
            },
            _ => return Ok(term),
        };
        match stepped(&read) {
            Some(next) => term = next,
            // A match that takes no arm is handed back as it is written and not with its scrutinee reduced: what a form's operands solve is what the program wrote.
            None if matches!(&*read, Subterm::Match(_)) => return Ok(term),
            None => return Ok(read),
        }
    }
}
