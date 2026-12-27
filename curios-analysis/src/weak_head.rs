//! The weak-head loop both checkers run, its steps and its forcing, written once over what a checker answers of its own ([`WeakHeadHost`]): its reduct table, its closed machine, the case equations in force, the fold its conversion decides, the instance a match states, and what a name stands for.

use {
    crate::{
        RESOLVED_SPELLING_LAYERS, ReductionDriver, forced_member, member_named, read_scrutinee,
        tested_dispatch, unfold_rec_apply, unfold_rec_proj,
    },
    curios_common::recurse,
    curios_core::{
        Apply, Atom, Bound, Build, Carrier, Cases, ClosedHost, ClosedMemo, Cost, Demand, Free,
        FreeMonoid, Func, Global, Hearing, Instance, Layer, Let, Match, Member, Probe, Proj,
        RecursionAt, ReduceError, Reducer, Subterm, Term, Universes, Variant, Visit, accelerable,
        eta_head, instantiate_universes, project_literal, reduce_closed, reduce_intrinsic,
        switch_arm, weak_head_value,
    },
    std::{collections::HashMap, ops::ControlFlow, rc::Rc},
};

/// What the weak-head loop asks of the checker it runs for.
pub trait WeakHeadHost: ReductionDriver {
    /// Enter one more level of the reduction's depth, charged where it is the deepest yet: each door does as it is entered.
    fn enter_level(&mut self) -> Result<(), ReduceError>;
    /// Leave the level [`WeakHeadHost::enter_level`] entered.
    fn leave_level(&mut self);
    /// What a case equation in force says of `term` by a spelling it was recorded under.
    fn refined_written(&mut self, term: &Term) -> RefinedWritten;
    /// What a case equation in force says the stuck form `value` is, by a reduced spelling.
    fn refined_reduct(&mut self, value: &Term) -> Result<Option<Term>, ReduceError>;
    /// What the checker's conversion folds the stuck operation `value` to.
    fn refolded(&mut self, value: &Term) -> Result<Option<Term>, ReduceError>;
    /// The payload the instance a closed match states builds `tag` with: `None` where the instance says nothing and the scrutinee is reduced, no payload where the match stands as it is, and the payload where it fires.
    fn stated_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError>;
    /// [`WeakHeadHost::stated_payload`] for an instance naming a local.
    fn unread_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError>;
    /// What `name`, a local or a placeholder, stands for where reduction reads it through its name.
    fn stands_for(&self, name: &Term) -> Option<Term>;
    /// The value the declaration `name` unfolds to.
    fn declared_value(&self, name: &Global, universes: &Universes) -> Option<Term>;
}

/// What an equation in force says of a term by a spelling it was recorded under ([`WeakHeadHost::refined_written`]).
pub enum RefinedWritten {
    /// It gives the term this value.
    Answer(Term),
    /// The term is a key set aside for a solution, and stands as it is spelled.
    SetAside,
    /// Nothing.
    Silent,
}

/// One step's outcome: another term to reduce, or a weak-head normal form.
enum Step {
    Continue(Term),
    Stop(Term),
}

/// Reduce `term` until its head constructor is stable: the loop each checker enters by a door of its own ([`ReductionDriver::whnf`]), where its tables, its closed machine and the levels it charges stand. Every term the loop reduces on the way goes through that door again.
pub fn weak_head(host: &mut impl WeakHeadHost, term: Term) -> Result<Term, ReduceError> {
    let mut term = term;
    // The call the loop has unfolded since it last made progress, handed back where what it unfolds to is a stuck `match` ([`kept_call`]).
    let mut call = None;
    let mut equations = EquationRun::default();

    loop {
        host.spend(Cost::STEP)?;
        if call.is_none() && term.is_call() {
            call = Some(term.clone());
        }

        // An arm's case equation is consulted *before* the term is taken apart, not only on the value it reduced to. Both points are sound for the same reason and by the same test: an equation in force is matched by `Term`'s structural equality ([`WeakHeadHost::refined_written`]), so a hit means this term *is* the registered scrutinee and the arm's hypothesis applies to it directly — and what it substitutes leads back to no term met on the way as it is written: an equation is recorded between the ends of its two sides, and not at all where they are one term ([`recorded_equation`](crate::recorded_equation)). Where the two are one term only once reduced it does lead back, and the run stops there ([`EquationRun`]). A reduced spelling can lead back too, being none the rule followed, which is what the other point answers once for.
        //
        // Asking only afterwards would make the answer depend on affording the reduction: `Lt(i, len(b))` under a guard that refined exactly that comparison would fold the intrinsic first — evaluating `b` — and consult the equation about a value it had already spent the budget to compute.
        //
        // The written spelling alone here. An equation is *recorded* under it, so this point answers the scrutinee's own occurrences — the common case, and the one whose whole cost is this comparison. The reduced spelling is what [`refined_reduct`] escalates to, at the other point, where the terms that need it arrive.
        let set_aside = match equations.written(host, &term) {
            RefinedWritten::Answer(refined) => {
                call = None;
                term = refined;
                continue;
            }
            RefinedWritten::SetAside => true,
            RefinedWritten::Silent => false,
        };
        // Whether a step from here only unfolds what stands — a call's head, a `let`, a name — rather than taking an arm or a field, which is progress past the call.
        let unfolds = matches!(
            &*term,
            Subterm::Apply(_)
                | Subterm::Let(_)
                | Subterm::Instance(_)
                | Subterm::Var(_)
                | Subterm::Metavar(_)
        );

        let closed = !term.has_local_free() && !term.has_metavar();
        // An intrinsic's allocation, for a fold that leaves it as it was to hand back ([`Term::rebuilt`]).
        let intrinsic = matches!(&*term, Subterm::Intrinsic(_)).then(|| term.clone());
        let step = match set_aside {
            // A key set aside for a solution stands as it is spelled, and is put to the second point as any stuck form is.
            true => Step::Stop(term),
            false => match Term::unwrap_or_clone(term) {
                Subterm::Intrinsic(written) => Step::Stop(
                    intrinsic
                        .expect("an intrinsic's allocation is kept")
                        .rebuilt(reduce_intrinsic(host, &written)?),
                ),
                name @ (Subterm::Var(_) | Subterm::Metavar(_)) => step_name(host, name.into()),
                Subterm::Apply(apply) => step_apply(host, apply)?,
                Subterm::Proj(proj) => step_proj(host, proj)?,
                Subterm::Func(func) => step_func(host, func)?,
                Subterm::Let(let_) => Step::Continue(step_let(host, let_)?),
                Subterm::Instance(instance) => step_instance(host, instance)?,
                // The scrutinee is reduced by a nested call, so a tower of matches, each the next one's scrutinee, costs one native frame per link. That is data-shaped depth, which is what [`recurse`] at the entry point is for.
                Subterm::Match(Match { head, goal, cases }) => {
                    // A match the instance it states decides does not reduce its scrutinee, and reads nothing of it: a match that states one eliminates a proposition, whose closed proofs are total and are its one constructor. Closed, it is its arm: at no payload where the arm names none, as the closed machine takes it, and at the payload the stated instance's indices say where it names one. Open, stating an instance of a proposition whose indices pin its payload, it is its arm at that payload where the instance is the one the constructor builds there, and stands where it is not. A match that states none is reduced by its scrutinee's value, a match on data among them, whose closed scrutinee may be a loop no checker unfolds.
                    let fired = match (cases.sole_arm(), cases.stated()) {
                        (None, _) => None,
                        (Some(_), Some(_)) if closed && cases.unread().is_some() => {
                            Some(cases.unread())
                        }
                        (Some(_), None) => None,
                        (Some((tag, arm)), Some(stated)) => match closed {
                            true => match host.stated_payload(stated, tag)? {
                                None => None,
                                Some(None) => Some(None),
                                Some(Some(payload)) => (payload.len() == arm.arity())
                                    .then(|| Some(arm.open(&payload.iter().collect::<Vec<_>>()))),
                            },
                            false => host.unread_payload(stated, tag)?.map(|payload| {
                                payload
                                    .filter(|payload| payload.len() == arm.arity())
                                    .map(|payload| arm.open(&payload.iter().collect::<Vec<_>>()))
                            }),
                        },
                    };

                    match fired {
                        Some(Some(body)) => Step::Continue(body),
                        Some(None) => {
                            Step::Stop(Term::from(Subterm::Match(Match { head, goal, cases })))
                        }
                        None => {
                            let value = host.whnf(head)?;
                            let forced = host.force_rec(value)?;

                            let read = read_scrutinee(host, &cases, &forced)?.unwrap_or(forced);

                            match step_match(read, goal, cases) {
                                Step::Stop(stuck) => match tested_dispatch(host, &stuck)? {
                                    Some(arm) => Step::Continue(arm),
                                    None => Step::Stop(stuck),
                                },
                                step => step,
                            }
                        }
                    }
                }
                // `InductType`/`Variant`, `StructType`/`Struct`, `Tuple`, `FuncType` and `Type`/`Prop` are all weak-head normal already: their sub-terms are not reduced in this position.
                other => Step::Stop(other.into()),
            },
        };

        match step {
            Step::Continue(next) => {
                if !unfolds {
                    call = None;
                }
                term = next;
            }
            Step::Stop(value) => {
                // A stuck form standing under an arm's case equation *is* that case's value, definitionally; continue from it. This is the *second* of the two probe points, and it does not merge with the one above: that one asks about a term before it is taken apart, this one about a form reduction produced, and routing this one back to the top would re-decompose a normal form forever.
                //
                // **An answer a reduced spelling gave is final**: reduction goes on from it, and puts what it comes to to no reduced spelling. A reduced spelling can itself be a case value, where what stands around an equation decides its key: under `pick(k)` assumed `none()`, an arm that solves `k` to `0` restates the equation over `pick(0)`, which settles to `none()`. Asked again, such a value would answer itself, which the loop would take for progress until the budget ran out, and two equations spelled as each other's values would trade them the same way, `box(m + n)` for `box(n + m)` and back, so that an answer is another term than what was asked about ends neither. What the equation says is kept, since it is asked once: `pick(1)` assumed `some(y)` settles to `some(x)`, and the arm may need `some(x)` to be `some(y)`. The written spellings are asked at every turn: the value a field read stands for may be another field read an equation answers.
                let refined = match equations.written(host, &value) {
                    RefinedWritten::Answer(refined) => Some(refined),
                    RefinedWritten::SetAside | RefinedWritten::Silent => {
                        equations.reduced(host, &value)?
                    }
                };
                match refined {
                    Some(refined) => {
                        call = None;
                        term = refined;
                    }
                    None => match host.refolded(&value)? {
                        // A fold the checker's own conversion decided ([`WeakHeadHost::refolded`]): what it folded to is reduced on, as an equation's answer is.
                        Some(folded) => {
                            call = None;
                            term = folded;
                        }
                        None => {
                            return Ok(kept_call(call.as_ref(), value));
                        }
                    },
                }
            }
        }
    }
}

/// What the equations in force have answered one run of the loop.
///
/// **A run that comes back to where it was takes no equation's answer more.** Where it goes from a term an equation answers depends on that term and on whether its one answer by a reduced spelling is spent, and on nothing else. So a term answered as written twice with that unchanged goes round for as long as the budget lasts: `k + 1`, recorded as `j + 1`, in an arm that makes `j` a call that computes to `k`. The run reduces on from there with no equation's answer, by either spelling, a key set aside for a solution standing as it is spelled there as anywhere, and ends at the first term it met twice, a reduct of what it began at as every term on the way is. A run that ends without this is not changed by it.
///
/// **What is kept of it is the term's it began at.** Each run starts with nothing answered and is filed under that term, so where another run entered the same circle moves neither.
#[derive(Default)]
struct EquationRun {
    /// Whether a reduced spelling has given an answer, which is final. See the `Step::Stop` arm of [`weak_head`].
    reduced: bool,
    /// Each term answered as written, beside whether `reduced` stood when it was.
    written: Vec<(Term, bool)>,
    /// Whether the run has come back to one of `written`.
    round: bool,
}

impl EquationRun {
    /// What an equation says of `term` by a spelling it was recorded under.
    fn written(&mut self, host: &mut impl WeakHeadHost, term: &Term) -> RefinedWritten {
        let said = host.refined_written(term);
        if !matches!(said, RefinedWritten::Answer(_)) {
            return said;
        }
        let place = (term.clone(), self.reduced);
        self.round |= self.written.contains(&place);
        if self.round {
            return RefinedWritten::Silent;
        }
        self.written.push(place);

        said
    }

    /// What an equation says the stuck form `value` is, by a reduced spelling.
    ///
    /// **A type former is put to none.** It is its own weak-head form, read as what it is. Put to the equations, one that names no local a key does not would have the key reduced whole to be compared with it, so a proof beside a match would pay for the value the match is on.
    fn reduced(
        &mut self,
        host: &mut impl WeakHeadHost,
        value: &Term,
    ) -> Result<Option<Term>, ReduceError> {
        // What names no local is put to no equation either, and is asked first: the mark is kept, where a former is told by its signature.
        if self.reduced || self.round || !value.has_local_free() || value.is_type_former() {
            return Ok(None);
        }
        let refined = host.refined_reduct(value)?;
        self.reduced = refined.is_some();

        Ok(refined)
    }
}

/// `term` with each operand in weak-head normal form, where it is a tagged intrinsic — the form a refinement's reduced spelling and the value probed against it are both held in. Anything else is its own canonical form.
///
/// Each operand is a [`Probe`]: an operand with no value at the type level is kept as written, so a probe that meets one misses rather than refusing the judgment it serves.
pub fn canonical_operands(host: &mut impl WeakHeadHost, term: &Term) -> Result<Term, ReduceError> {
    // A call the main loop kept is read at the stuck form its unfolding is, the form a probe reaches before the call is kept, so a key spelled through one definition meets a probe spelled through another where their unfoldings are one.
    let term = unfold_kept_call(host, term.clone())?;
    if term.head_key().is_none() {
        return Ok(term);
    }
    let Subterm::Intrinsic(intrinsic) = &*term else {
        return Ok(term);
    };

    let mut masking = Visit::masking(Term::type_ground());
    intrinsic.traverse(&mut masking);

    let mut operands = Vec::new();
    for operand in masking.take_masked_children() {
        operands.push(host.whnf(operand.clone()).probed()?.unwrap_or(operand));
    }

    let mut operands = operands.into_iter();
    let rebuilt = intrinsic.traverse(&mut Visit::rewriting(Box::new(move |_, _| {
        Some(
            operands
                .next()
                .expect("a value for every operand of the node"),
        )
    })));

    Ok(Subterm::Intrinsic(rebuilt).into())
}

/// A local or a placeholder is what its checker says it stands for ([`WeakHeadHost::stands_for`]), and the normal form it is where it stands for nothing.
fn step_name(host: &mut impl WeakHeadHost, name: Term) -> Step {
    match host.stands_for(&name) {
        Some(value) => Step::Continue(value),
        None => Step::Stop(name),
    }
}

/// Beta: open a function's telescope over the arguments applied to it.
///
/// A member's name is no function here: the folded call stays the normal form of a recursive call, and [`force`] is what demands otherwise.
fn step_apply(host: &mut impl WeakHeadHost, apply: Apply) -> Result<Step, ReduceError> {
    let Apply { head, arguments } = apply;

    let head = host.whnf(head)?;

    // A function a folded call's field holds, applied, is the rest of the projection's demand ([`step_proj`]): the path is forced whole, and stays folded where the field's call comes back restuck.
    if matches!(&*head, Subterm::Proj(_)) && host.called_member(&head).is_some() {
        let folded = Term::from(Subterm::Apply(Apply { head, arguments }));

        return Ok(Step::Stop(host.force_rec(folded)?));
    }

    Ok(match Term::unwrap_or_clone(head) {
        // Saturation is the precondition of the β step, not an assumption about it: `Telescope::open` asserts on a count mismatch, so an under- or over-applied lambda would abort the walk rather than be refused. An application that does not saturate its lambda is stuck instead, which is the conservative direction — it leaves the term for the typing rules to reject with a diagnostic, and reduction that declines to fire can never admit anything.
        Subterm::Func(Func { telescope, .. }) if telescope.len() == arguments.len() => {
            // The argument ref vector, and what `Telescope::open` costs on top of it ([`Cost::beta`]): it clones the whole boxed chain and then substitutes once per binder, so an `n`-ary beta step is `n` boxes and `n` passes rather than one.
            host.spend(Cost::beta(arguments.len() as u64))?;

            let refs = arguments
                .iter()
                .map(|argument| &argument.term)
                .collect::<Vec<_>>();
            Step::Continue(telescope.open(&refs))
        }
        head => Step::Stop(Term::from(Subterm::Apply(Apply {
            head: head.into(),
            arguments,
        }))),
    })
}

/// The spelling a dispatched scrutinee resolves to: its application spine opened a layer at a time through heads that reduce to functions — the intrinsic a concept method elaborates to, `(?w).1(a, hi)` reaching `NatLe(a, hi)` — or `None` where nothing opened, where what it reached carries no head a probe can present, or where [`RESOLVED_SPELLING_LAYERS`] did not settle it.
///
/// **Bounded rather than reduced, which is what lets an arm record it on entry.** Only heads are reduced and no argument is forced, so a guard over an expensive subject costs no evaluation of that subject; a β step fires only at the arity it saturates, as `step_apply`'s does. That is the line the elaborator's `spine_whnf` draws, and this is the spelling it registers beside the written one. Both checkers holding it is what keeps them answering the same occurrences at the same point: a dispatched guard one of them met only through its lazily settled reduct would be answered there after its operands are folded, and before they are in the other.
pub fn resolved_spelling(
    host: &mut impl WeakHeadHost,
    scrutinee: &Term,
) -> Result<Option<Term>, ReduceError> {
    let mut current = scrutinee.clone();

    // Bounded: each step consumes one application layer of an elaborated dispatch, and a spine that has not settled in the layers both checkers open is not a dispatch.
    for _ in 0..RESOLVED_SPELLING_LAYERS {
        let Subterm::Apply(Apply { head, arguments }) = &*current else {
            return Ok((current != *scrutinee && current.head_key().is_some()).then_some(current));
        };
        let head = host.whnf(head.clone())?;
        let Subterm::Func(Func { telescope, .. }) = &*head else {
            return Ok((current != *scrutinee && current.head_key().is_some()).then_some(current));
        };
        if telescope.len() != arguments.len() {
            return Ok((current != *scrutinee && current.head_key().is_some()).then_some(current));
        }

        host.spend(Cost::beta(arguments.len() as u64))?;
        let refs = arguments
            .iter()
            .map(|argument| &argument.term)
            .collect::<Vec<_>>();
        let opened = telescope.open(&refs);
        current = opened;
    }

    Ok(None)
}

/// Projection: select a component out of a tuple, a struct, or a constructor's payload.
///
/// A slot reads the literal of what it is a slot of: a tuple's slot a tuple literal's field or, through the flat runtime view `(tag, payload...)`, a constructor's payload, where slot `i + 1` is payload component `i`; and a structure's slot a field of that structure's literal, which has no tag to skip. A slot over anything else stays stuck: a slot past the literal, or a slot of one thing over a literal of another.
///
/// Both checkers and the closed machine read a slot by one statement of the rule, [`project_literal`].
fn step_proj(host: &mut impl WeakHeadHost, proj: Proj) -> Result<Step, ReduceError> {
    let Proj { head, field } = proj;

    // A projection demands the call it projects, and the demand is judged over the call's path ([`curios_core::Reducer::called_member`]), not at the record the member answers: forced whole ([`force`]), it is kept where the path got anywhere and stays folded where it restuck. A function the field holds is no progress until it is applied, as a call answering a function is none, so the projection stays folded and its application takes the path on ([`step_apply`]) — taken for progress, `w(a).0(l)` would come back a `match` on `l` that names `w` again.
    let head = host.whnf(head)?;
    if host.called_member(&head).is_some() {
        let folded = Term::from(Subterm::Proj(Proj { head, field }));
        let forced = host.force_rec(folded.clone())?;

        return Ok(Step::Stop(match &*forced {
            Subterm::Func(_) => folded,
            _ => forced,
        }));
    }
    let head = host.force_rec(head)?;

    Ok(match project_literal(&field, head) {
        Ok(component) => Step::Continue(component),
        Err(head) => Step::Stop(Term::from(Subterm::Proj(Proj { head, field }))),
    })
}

/// Eta for functions: `(x) => f(x)` is `f`, provided each argument stands under its binder's mark and `f` does not itself mention `x`. Across a mark the two are functions at two types plicity holds apart, so `(@x) => f(x)` stays as written. The loop and the closed machine contract by one statement of the rule, [`eta_head`]; the charge for the probe is the loop's.
///
/// Contracting here rather than only at conversion means the two spellings have one normal form, so every consumer of a weak-head normal form sees them as the same term without having to know the rule.
fn step_func(host: &mut impl WeakHeadHost, func: Func) -> Result<Step, ReduceError> {
    let arity = func.telescope.len();

    // Three arity-sized vectors — the probe binders, their occurrences, and the refs handed to `open` — plus the opening itself. Charged even though the probe usually fails, because the probe is what allocates.
    host.spend(
        Cost::collection(arity as u64)
            .saturating_mul(3)
            .saturating_add(Cost::term(1).saturating_mul(arity as u64)),
    )?;

    let binders = (0..arity)
        .map(|_| host.fresh_binder(None))
        .collect::<Vec<_>>();

    Ok(match eta_head(&func, &binders) {
        Some(head) => Step::Continue(head),
        None => Step::Stop(Term::from(Subterm::Func(func))),
    })
}

/// Zeta: substitute a `let`'s bindings into its tail.
///
/// Binding each value as a fresh definition and opening the tail over *those* would avoid copying a value into every use, but spell reducts with names the term does not have. A substitution is visibly the rule, and an environment is a second place a variable's meaning can come from. Bindings are non-recursive and bind left to right, so binding `i` sees exactly the values before it.
pub fn step_let(host: &mut impl WeakHeadHost, let_: Let) -> Result<Term, ReduceError> {
    // One values vector, and a fresh ref vector at every binding — so the ref vectors together are triangular in the run's length, which Curios makes as long as a program likes.
    let bindings = let_.bindings().len() as u64;
    host.spend(
        Cost::collection(bindings)
            .saturating_add(Cost::buffer(
                bindings.saturating_mul(bindings.saturating_add(1)) / 2,
            ))
            .saturating_add(Cost::term(1).saturating_mul(bindings)),
    )?;

    let mut values: Vec<Term> = Vec::with_capacity(let_.bindings().len());

    for binding in let_.bindings() {
        let refs = values.iter().collect::<Vec<_>>();
        values.push(binding.value().instantiate(&refs));
    }

    let refs = values.iter().collect::<Vec<_>>();

    Ok(let_.tail().open(&refs))
}

/// Delta: unfold a definition at the instance its reference states, which is the one position a definition unfolds from, and only where the instance states its scheme whole ([`curios_core::UniverseContext::stated_by`]); otherwise the reference is the normal form it is.
fn step_instance(host: &mut impl WeakHeadHost, instance: Instance) -> Result<Step, ReduceError> {
    let Instance { name, universes } = instance;

    let reduct = match host.declared_value(&name, &universes) {
        Some(reduct) => reduct,
        None => return Ok(Step::Stop(Term::instance(name, universes))),
    };

    Ok(Step::Continue(
        instantiate_universes(&reduct, &universes).map_err(ReduceError::Universe)?,
    ))
}

/// `term` with its redex contracted, where it is one no name is unfolded for: a `match` whose scrutinee is a value its arms tell apart, by the step a reduction takes (`step_match`), and a projection of a literal ([`project_literal`]). `None` where `term` is no such redex. Nothing beneath it is reduced, so what a report shows of a term is the term with what no reader would write taken away, and no definition opened.
pub fn contracted(term: &Term) -> Option<Term> {
    match &**term {
        Subterm::Match(Match { head, goal, cases }) => {
            match step_match(head.clone(), goal.clone(), cases.clone()) {
                Step::Continue(arm) => Some(arm),
                Step::Stop(_) => None,
            }
        }
        // A projection stuck on what is no literal is no redex.
        Subterm::Proj(Proj { head, field }) => project_literal(field, head.clone()).ok(),
        _ => None,
    }
}

/// Iota: dispatch a `match` on the value `forced` its scrutinee reduced to.
///
/// An arm binds that value's payload components directly. They are themselves unreduced — a `Variant` is a weak-head normal form whose sub-terms this strategy never entered — so binding them is call-by-name, not call-by-value.
fn step_match(forced: Term, goal: Term, cases: Cases) -> Step {
    match cases {
        Cases::Bool {
            false_case,
            true_case,
        } => match forced.as_bool() {
            Some(false) => Step::Continue(false_case),
            Some(true) => Step::Continue(true_case),
            None => Step::Stop(Term::from(Subterm::Match(Match {
                head: forced,
                goal,
                cases: Cases::Bool {
                    false_case,
                    true_case,
                },
            }))),
        },

        // A dispatch takes its arm by the rule the closed machine takes it by ([`switch_arm`]): a key's where the scrutinee is that literal, the catch-all where it is a literal no key names or, for a natural, a successor floor past every key, and none where it may yet be a key.
        Cases::Switch { keys, default } => match switch_arm(&keys, &default, &forced) {
            Some(arm) => Step::Continue(arm.clone()),
            None => Step::Stop(Term::from(Subterm::Match(Match {
                head: forced,
                goal,
                cases: Cases::Switch { keys, default },
            }))),
        },

        Cases::Induct {
            family,
            cases,
            default,
            stated,
        } => {
            if let Subterm::Variant(Variant { tag, payload, .. }) = &*forced {
                match cases.iter().find(|(candidate, _)| candidate == tag) {
                    // The arm's binders must match the payload it is opened at. Typing establishes that, but only once it reaches the elimination — and a `match` standing in a type position is reduced *before* anything types it, which is the ordering typing itself depends on. Opening an arm asserts it, so one that does not match would abort the walk; the match is left stuck instead, the catch-all being the arm of the constructors no arm names and so none of this one's.
                    Some((_, arm)) if arm.arity() == payload.len() => {
                        let refs = payload.iter().collect::<Vec<_>>();
                        return Step::Continue(arm.open(&refs));
                    }
                    Some(_) => {}
                    // A constructor with no arm of its own takes the catch-all, which binds nothing.
                    None => {
                        if let Some(default) = &default {
                            return Step::Continue(default.clone());
                        }
                    }
                }
            }

            Step::Stop(Term::from(Subterm::Match(Match {
                head: forced,
                goal,
                cases: Cases::Induct {
                    family,
                    cases,
                    default,
                    stated,
                },
            })))
        }

        // The case split of a native free-monoid carrier (`Nat`/`Bytes`/`List`). `FreeMonoid::uncons` owns the carrier-specific one-step decode; the cons arm binds the peeled generator (absent for the unary `Nat`) and the tail.
        Cases::FreeMonoid { carrier } => {
            let layer = match &carrier {
                Carrier::Nat { .. } => FreeMonoid::Unary,
                Carrier::Bytes { .. } => FreeMonoid::Bytes,
                Carrier::List { .. } => FreeMonoid::List,
            }
            .uncons(Term::unwrap_or_clone(forced));

            match layer {
                Layer::Empty => Step::Continue(match carrier {
                    Carrier::Nat { empty_case, .. }
                    | Carrier::Bytes { empty_case, .. }
                    | Carrier::List { empty_case, .. } => empty_case,
                }),
                Layer::Cons { head: elem, tail } => Step::Continue(match &carrier {
                    Carrier::Nat { cons_case, .. } => cons_case.open(&[&tail]),
                    Carrier::Bytes { cons_case, .. } | Carrier::List { cons_case, .. } => cons_case
                        .open(&[
                            elem.as_ref()
                                .expect("a Bytes/List cons layer carries a head"),
                            &tail,
                        ]),
                }),
                Layer::Stuck(stuck) => Step::Stop(Term::from(Subterm::Match(Match {
                    head: stuck.into(),
                    goal,
                    cases: Cases::FreeMonoid { carrier },
                }))),
            }
        }
    }
}

/// Unfold a recursive call that some eliminator demands the value of.
///
/// The main loop treats a recursive call as a normal form, which is what keeps a recursive definition from unfolding forever at every occurrence. An eliminator that actually needs the value calls this, which unfolds and re-reduces until it reaches one.
///
/// An unfolding is kept when it achieved something, and there are three ways to have achieved something. A **head constructor** means an eliminator can absorb the result — a productive definition exposing `cons(x, f(k))` has made progress even though `f` is still named underneath. A reduct **carrying no member of the group** means the recursion is finished — `f(0, acc)` reducing to `acc` is an answer, and an answer is not less of one for being a variable. **A call past an arm** means a match was taken apart to reach it — `f(s(k), acc)` reducing to `f(k, s(acc))` is a step, whether or not the next one sticks, and so is `every([x, ..t])` reducing to `both(p(x), every(t))`, whose head is another definition's. What is discarded is the remaining case: an unfolding that took no arm, or that ends on a `match` written in place, still neutral and still naming the group it was a call on. Returning the folded spelling of that call instead is what stops the unfold-and-restuck cycle — without it a recursive function on a symbolic argument grows one more copy of its own body at every demand and never reaches a normal form.
///
/// **A match in place is no call.** What a call is handed is run whatever the values, so a total recursion ends every chain of them; an arm is run in its case alone, and `f(i)` reducing to `match i < n | true => f(i + 1) | false => 0 end` would be opened again at `i + 1`, and again.
///
/// Reading the head alone cannot separate *stuck* from *finished*, since both are neutral; reading the occurrence alone cannot separate *restuck* from *productive*, since both name the group. The clause needs both, and whether an arm was taken since. So of the calls the chain unfolds it keeps the last whose group the neutral form it ends on names, unless that form is a call past an arm, and that form where it names none (`LastCalls`).
///
/// **Which group is asked is no part of the rule.** The chain may pass through any number of them before it sticks, and the one it sticks on need be neither the forced term's nor the last it entered: a method that hands its match to another recursive function sticks in that function's answer, on its own recursion. A rule that gave the forced term's group a test of its own would hand back the first call of the chain with every arm taken since discarded, and one that asked each call only of its own next unfolding would do so in that case. Unfolding the kept call anew follows the same chain to the same end, which is why it comes back itself.
///
/// The closed machine keeps the same call, by a guard a call.
///
/// A non-productive group still spins until the budget runs out, as long as something demands its value — every outcome here is idempotent, so this decides which reducts survive, never whether the walk stops.
///
/// A call of a definition the main loop kept (`kept_call`) is its own forced form, stuck as the `match` it unfolds to is: a folded call, as `documentation/design/soundness/conversion-recurrence.md` states one.
pub fn force(host: &mut impl WeakHeadHost, term: Term) -> Result<Term, ReduceError> {
    let mut calls = LastCalls::new();
    if let Some(member) = forced_member(host, &term)? {
        calls.enter(&member, term.clone());
    }
    let mut term = term;

    loop {
        host.spend(Cost::STEP)?;

        // A member named bare steps to its body.
        if let Some(member) = member_named(host, &term) {
            term = host.whnf(member.unfolding())?;
            continue;
        }

        // What a step from here is taken from, shared and never rebuilt: an equal term of another allocation carries none of the facts this one has cached.
        let call = term.clone();
        let folded = host.called_member(&term).is_some();
        match Term::unwrap_or_clone(term) {
            // A call of a definition the main loop kept is stuck as the `match` it unfolds to is: the main loop has unfolded it already, so unfolding it again here would only reach the call once more, at the cost of an unfolding at every demand.
            Subterm::Apply(_) if !folded && call.is_call() => {
                return Ok(calls.keep(host, call));
            }
            // An application no unfolding opens is stuck as a `match` on a variable is, and ends the chain as one does.
            Subterm::Apply(apply) => {
                term = match unfold_rec_apply(host, apply)? {
                    Some(body) => calls.step(host, call, body)?,
                    None => return Ok(calls.keep(host, call)),
                };
            }
            // A projection of a folded call is that call's path, unfolded and kept by the same test; any other projection no unfolding opens is stuck.
            Subterm::Proj(proj) => {
                term = match unfold_rec_proj(host, proj)? {
                    Some(body) => calls.step(host, call, body)?,
                    None => return Ok(calls.keep(host, call)),
                };
            }
            other => {
                let stuck = matches!(
                    other,
                    Subterm::Match(_) | Subterm::Var(_) | Subterm::Metavar(_) | Subterm::Proj(_)
                );
                let value: Term = other.into();

                if !stuck {
                    return Ok(value);
                }

                return Ok(calls.keep(host, value));
            }
        }
    }
}

/// What [`force`] may come back to: for each recursion its chain has entered, at the levels it was named at, the last call unfolded there, numbered in the order of the unfoldings.
///
/// **Looked up by a name, and asked after in at most one walk.** A chain may enter a recursion at new levels at every step, so what it has entered is bounded by its steps and by nothing smaller, and an entry for each searched in turn would cost the square of the chain. Whether the neutral it ends on names one is a walk of that neutral, taken once, at the end.
#[derive(Default)]
pub struct LastCalls {
    last: HashMap<RecursionAt, (u64, Term)>,
    /// The recursion each member's name stands for, at whichever levels it was entered, for every recursion entered.
    recursions: HashMap<Global, RecursionAt>,
    steps: u64,
    /// The last of the unfoldings that took an arm on the way to an application or a projection, zero where none did.
    arm: u64,
}

impl LastCalls {
    pub fn new() -> Self {
        Self::default()
    }

    /// Take `call` for the last unfolded in `member`'s recursion.
    pub fn enter(&mut self, member: &Member, call: Term) {
        let recursion = member.recursion();
        for name in recursion.names() {
            self.recursions
                .entry(*name)
                .or_insert_with(|| recursion.clone());
        }
        self.steps += 1;
        self.last.insert(recursion.clone(), (self.steps, call));
    }

    /// Take the step from `call` to the `body` it unfolds to, at its weak-head form.
    pub fn step(
        &mut self,
        host: &mut impl WeakHeadHost,
        call: Term,
        body: Term,
    ) -> Result<Term, ReduceError> {
        if let Some(member) = host.called_member(&call) {
            if !self.last.contains_key(member.recursion()) {
                host.spend(Cost::buffer(2))?;
            }
            self.enter(&member, call);
        }

        let reached = host.whnf(body.clone())?;
        if past_an_arm(host, body, &reached)? {
            self.arm = self.steps;
        }

        Ok(reached)
    }

    /// The form the chain is left at where it ends on the neutral `value`: of the calls taken, the last in a group `value` names, or else `value`, which it also is where an arm was taken from that call on and `value` is no match. A folded call that nothing unfolds is itself the last of the chain. A chain that entered no group has no call for `value` to name, and `value` is its answer unwalked.
    pub fn keep(self, host: &impl WeakHeadHost, value: Term) -> Term {
        if self.last.is_empty() || host.called_member(&value).is_some() {
            return value;
        }

        // Steps are numbered from one, so zero is a value that names no group the chain entered. The walk ends early at the last step, which no other can follow.
        let mut latest = 0;
        let (ControlFlow::Break(()) | ControlFlow::Continue(())) =
            value.try_instances(|instance| {
                let entered = self
                    .recursions
                    .get(&instance.name)
                    .and_then(|recursion| self.last.get(&recursion.renamed(&instance.universes)));
                latest = latest.max(entered.map_or(0, |(step, _)| *step));
                match latest == self.steps {
                    true => ControlFlow::Break(()),
                    false => ControlFlow::Continue(()),
                }
            });

        if self.arm >= latest && !matches!(&*value, Subterm::Match(_)) {
            return value;
        }

        self.last
            .into_values()
            .find(|(step, _)| *step == latest)
            .map_or(value, |(_, call)| call)
    }
}

/// Whether `reached`, an application or a projection the main loop took `body` to, stands past an arm, a field or an equation's answer: whether it is none of the forms `body` is by the steps that only unfold it. `false` of any other form, which [`force`] tells apart by itself.
pub fn past_an_arm(
    host: &mut impl WeakHeadHost,
    mut body: Term,
    reached: &Term,
) -> Result<bool, ReduceError> {
    if !matches!(&**reached, Subterm::Apply(_) | Subterm::Proj(_)) {
        return Ok(false);
    }

    while body != *reached {
        // What a function whose body is a match reaches is past that match, so the body is not opened to see it.
        if let Subterm::Apply(apply) = &*body
            && let Subterm::Func(func) = &*apply.head
            && matches!(&**func.telescope.terminal(), Subterm::Match(_))
        {
            return Ok(true);
        }

        host.spend(Cost::STEP)?;
        let step = match Term::unwrap_or_clone(body.clone()) {
            name @ (Subterm::Var(_) | Subterm::Metavar(_)) => step_name(host, name.into()),
            Subterm::Apply(apply) => step_apply(host, apply)?,
            Subterm::Let(let_) => Step::Continue(step_let(host, let_)?),
            Subterm::Instance(instance) => step_instance(host, instance)?,
            Subterm::Proj(proj) => match step_proj(host, proj)? {
                Step::Continue(_) => return Ok(true),
                stuck => stuck,
            },
            // A match, or any form no unfolding opens: what was reached is past it.
            _ => return Ok(true),
        };
        body = match step {
            Step::Continue(next) => next,
            // Stuck, it is the form it was with its head reduced, or what forcing a recursion's call on its path came to, which is past an arm wherever it is another.
            Step::Stop(stuck) => {
                let head = |host: &mut _, head: &Term| ReductionDriver::whnf(host, head.clone());
                let respelled = match &*body {
                    Subterm::Apply(apply) => Term::from(Subterm::Apply(Apply {
                        head: head(host, &apply.head)?,
                        arguments: apply.arguments.clone(),
                    })),
                    Subterm::Proj(proj) => Term::from(Subterm::Proj(Proj {
                        head: head(host, &proj.head)?,
                        field: proj.field.clone(),
                    })),
                    _ => stuck,
                };
                return Ok(respelled != *reached);
            }
        };
    }

    Ok(false)
}

/// Whether one unfolding of the folded call `folded`, at its weak-head form `reduct`, re-sticks: a stuck form, no folded call, that still mentions the group `folded` is a call on, reached past no arm or a `match` written in place. It is what [`force`] asks of where its chain ends, asked of one step. A head constructor, a reduct free of the group, another folded call, or a call past an arm is an unfolding that took its match apart.
pub fn restuck(
    host: &mut impl WeakHeadHost,
    folded: &Term,
    reduct: &Term,
) -> Result<bool, ReduceError> {
    let Some(member) = forced_member(host, folded)? else {
        return Ok(false);
    };
    // An application or a projection no unfolding opens is stuck as a `match` on a variable is, as a forcing reads one.
    let stuck = matches!(
        &**reduct,
        Subterm::Match(_)
            | Subterm::Var(_)
            | Subterm::Metavar(_)
            | Subterm::Proj(_)
            | Subterm::Apply(_)
    ) && host.called_member(reduct).is_none();
    if !stuck || !member.recursion().is_named_by(reduct) {
        return Ok(false);
    }

    let body = match (member_named(host, folded), &**folded) {
        (Some(named), _) => Some(named.unfolding()),
        (None, Subterm::Apply(apply)) => unfold_rec_apply(host, apply.clone())?,
        (None, Subterm::Proj(proj)) => unfold_rec_proj(host, proj.clone())?,
        (None, _) => None,
    };
    // A call nothing unfolds took no arm.
    let Some(body) = body else {
        return Ok(true);
    };
    let reached = host.whnf(body.clone())?;

    Ok(!past_an_arm(host, body, &reached)?)
}

/// `term` past every call `kept_call` kept, each unfolded until the stuck `match` its unfolding is: the form a reader of that `match`'s inside reads.
pub fn unfold_kept_call(host: &mut impl WeakHeadHost, mut term: Term) -> Result<Term, ReduceError> {
    loop {
        let Subterm::Apply(apply) = &*term else {
            return Ok(term);
        };
        // A member's call is no call the main loop unfolded: it is folded, and a demand's to open.
        if !term.is_call() || host.called_member(&term).is_some() {
            return Ok(term);
        }
        match unfold_rec_apply(host, apply.clone())? {
            Some(unfolded) => term = host.whnf(unfolded)?,
            None => return Ok(term),
        }
    }
}

/// What the main loop hands back for a `call` it unfolded to `value` since it last made progress: `call` itself where `value` is the stuck `match` its unfolding ends on, and `value` otherwise — [`force`]'s rule for a recursive member's call, for every definition, so what reduction hands back of a call follows neither whether its definition names itself nor whether the call was reached at the root, past a field or an arm, or as an operand a fold forces. The call kept is the first one unfolded since the last arm, field or answer.
///
/// A call of a recursion's member stands under its name, a normal form here, and never steps to the `match` its body is stuck on: the member's rule keeps it ([`force`]).
fn kept_call(call: Option<&Term>, value: Term) -> Term {
    match (call, &*value) {
        (Some(call), Subterm::Match(_)) => call.clone(),
        _ => value,
    }
}

/// The one definitional unfolding [`force`] withholds: a folded recursive spelling — a member named, or applied — stepped to the weak-head form of its body. `None` for every other shape.
///
/// `force` keeps the folded spelling as a recursive call's normal form, while the same call reached by unfolding is the member's body at the argument, a match stuck where the argument is a variable; conversion consults this to see the two spellings as one.
pub fn unfold_spelling(
    host: &mut impl WeakHeadHost,
    term: &Term,
) -> Result<Option<Term>, ReduceError> {
    if let Some(member) = member_named(host, term) {
        return Ok(Some(host.whnf(member.unfolding())?));
    }

    let unfolded = match &**term {
        Subterm::Apply(apply) => unfold_rec_apply(host, apply.clone())?,
        Subterm::Proj(proj) => unfold_rec_proj(host, proj.clone())?,
        _ => None,
    };

    match unfolded {
        Some(unfolded) => Ok(Some(host.whnf(unfolded)?)),
        None => Ok(None),
    }
}

/// `term` in weak-head normal form, as an argument is read for its size: [`weak_head`]'s loop over what `host` answers, but that no recursion is opened. A call of one stands as it is written wherever the loop meets it, at the head, as a scrutinee, under a field or as an operand a fold asks for, as one not shown to end stands everywhere. No equation in force answers either, what an arm says of a size being the reader's to know. The instance a construction states is `host`'s to read, recursions open: the certifier's door withholds the equations from it too, and the elaborator grades where none names what it reads.
///
/// A closed term goes to the closed machine, as it does at each checker's own door, so a fold over a long list written out costs it no native level an element. The machine asks the same host what a name is, and so opens no recursion either.
pub fn reduce_folded(
    host: &mut (impl WeakHeadHost + ClosedHost),
    reducts: &mut Reducts,
    term: Term,
) -> Result<Term, ReduceError> {
    Folded { host, reducts }.whnf(term)
}

/// What a reader of sizes has reduced so far ([`reduce_folded`]). It is no table of its checker's, since a term's reduct there may be another, and is good for as long as what the terms' locals stand for is.
#[derive(Default)]
pub struct Reducts {
    terms: HashMap<Term, Term>,
    /// What the closed machine's runs answered on the way.
    closed: ClosedMemo,
}

/// What [`reduce_folded`] runs the loop and the closed machine over: `host`, telling them of no recursion.
struct Folded<'h, H> {
    host: &'h mut H,
    reducts: &'h mut Reducts,
}

impl<H: WeakHeadHost + ClosedHost> Reducer for Folded<'_, H> {
    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        unfold_kept_call(self, term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.whnf(term)
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.whnf(term)
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        self.host.spend(cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        self.host.fresh_binder(hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        self.host.hearing()
    }

    fn equations_in_force(&self) -> bool {
        false
    }
}

impl<H: WeakHeadHost + ClosedHost> ClosedHost for Folded<'_, H> {
    fn closed_body(&self, name: &Free) -> Option<&Term> {
        self.host.closed_body(name)
    }

    fn closed_body_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.host.closed_body_at(name, universes)
    }

    fn stated_payload(
        &mut self,
        stated: &Term,
        tag: &Atom,
    ) -> Result<Option<Vec<Term>>, ReduceError> {
        ClosedHost::stated_payload(self.host, stated, tag)
    }

    fn payload_proofs(&self, family: &Global, tag: &Atom) -> Option<Vec<bool>> {
        self.host.payload_proofs(family, tag)
    }

    fn closed_memo(&mut self) -> &mut ClosedMemo {
        &mut self.reducts.closed
    }
}

impl<H: WeakHeadHost + ClosedHost> ReductionDriver for Folded<'_, H> {
    fn whnf(&mut self, term: Term) -> Result<Term, ReduceError> {
        if weak_head_value(&term) {
            return Ok(term);
        }
        if let Some(reduct) = self.reducts.terms.get(&term) {
            return Ok(reduct.clone());
        }

        self.host.enter_level()?;
        let reduct = match accelerable(&term) {
            true => reduce_closed(self, term.clone(), Demand::Whnf),
            false => recurse(|| weak_head(self, term.clone())),
        };
        self.host.leave_level();

        let reduct = reduct?;
        self.reducts.terms.insert(term, reduct.clone());

        Ok(reduct)
    }

    /// `term` itself: a demand opens a recursion's call and nothing else, and there is none here.
    fn force_rec(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }
}

impl<H: WeakHeadHost + ClosedHost> WeakHeadHost for Folded<'_, H> {
    fn enter_level(&mut self) -> Result<(), ReduceError> {
        self.host.enter_level()
    }

    fn leave_level(&mut self) {
        self.host.leave_level();
    }

    fn refined_written(&mut self, _: &Term) -> RefinedWritten {
        RefinedWritten::Silent
    }

    fn refined_reduct(&mut self, _: &Term) -> Result<Option<Term>, ReduceError> {
        Ok(None)
    }

    fn refolded(&mut self, _: &Term) -> Result<Option<Term>, ReduceError> {
        Ok(None)
    }

    fn stated_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
        WeakHeadHost::stated_payload(self.host, instance, tag)
    }

    fn unread_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
        self.host.unread_payload(instance, tag)
    }

    fn stands_for(&self, name: &Term) -> Option<Term> {
        self.host.stands_for(name)
    }

    fn declared_value(&self, name: &Global, universes: &Universes) -> Option<Term> {
        self.host.declared_value(name, universes)
    }
}
