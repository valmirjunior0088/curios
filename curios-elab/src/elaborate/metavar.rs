use {
    super::{
        attempt_discharge, insert_implicit_argument, insert_witness_argument, method_call,
        method_type,
    },
    crate::{
        BoundAt, Context, Decision, Error, LawOf, Mode, ParkedWork, SlotPositions,
        attempt_witness_goal, equal_to_itself, expect_as, held_as, lowered_mention, read_decision,
        reduce_with, stuck_on_metavar,
    },
    curios_common::Plicity,
    curios_core::{
        Build, CalleeId, Entry, Free, Global, Metavar, MetavarOrigin, MetavarSpine, Subterm, Term,
        Universes,
    },
    curios_surface::{Lowered, Method, Node, Transient},
};

pub fn elaborate_metavar(
    context: &mut Context,
    metavar: &Metavar,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let id = metavar.id;

    match mode {
        // Birth: freeze the local context as Γ and record the type the hole is checked against. Births happen once per id; a later traversal checks the type the hole has where it stands, its recorded type read through this occurrence's spine, against `expected`, which may name binders a second traversal opened under new names, as an action under a `!` is read twice.
        Mode::Check(expectation) => {
            let expected = expectation.type_.clone();
            if let Some(entry) = context.metavar_entry(id) {
                let result = context
                    .metavar_type_at(metavar)
                    .expect("a metavariable with an entry has a type");
                // `into_core` mints a hole *bare* (`Term::hole`), and the birth arm below rebuilds it over its frozen Γ — but that rebuild lands in the *returned* term, not in the node the traversal read. A node reached a second time in checking position therefore arrives bare again, and returning it unchanged puts a spineless copy of a birthed hole into a compared type, which is exactly what `solve`'s spine-arity invariant forbids. Re-attach the identity spine here so both traversals hand the same term downstream.
                //
                // Only the bare case is repaired: an occurrence that already carries a spine may be carrying a *substituted* one, opened under binders the birth Γ does not have, and that is the delayed substitution the whole representation exists to keep.
                let restored =
                    (metavar.spine.is_empty() && !entry.telescope().is_empty()).then(|| {
                        MetavarSpine::identity_over(entry.telescope().iter().map(|(name, _)| name))
                    });
                expect_as(context, term, &result, &expectation)?;

                let Some(spine) = restored else {
                    return Ok((occurrence(term), expected));
                };
                let rebuilt = Term::metavar_birthed(id, metavar.origin.clone(), spine);
                let rebuilt = match term.extent() {
                    Some(extent) => rebuilt.with_extent(extent),
                    None => rebuilt,
                };
                Ok((rebuilt, expected))
            } else {
                // Rebuild the hole with the identity spine over its frozen telescope: the rebuilt term is what flows downstream, so every surviving occurrence carries the delayed substitution. Telescope and spine are the shared per-Γ snapshot.
                let spine = context.birth_here(id, expected.clone());
                if let Some(extent) = term.extent() {
                    context.note_written(id, extent);
                    if matches!(metavar.origin, MetavarOrigin::Goal) {
                        context.note_goal_extent(id, extent);
                    }
                }

                // A metavariable born with witness provenance is a witness goal, attempted the moment it is born — how a term built ahead of elaboration (a derived witness body) supplies a `use` argument under a provenance of its own, where `elaborate_apply` would otherwise name the goal after the applied function.
                if let MetavarOrigin::Witness(provenance) = &metavar.origin {
                    attempt_witness_goal(context, id, &expected, provenance.clone(), term)?;
                }
                // And one born a derived law's question is a bound, asked of the procedure that proves one from the facts in scope here, where the arm it stands in states them.
                if let MetavarOrigin::Law(_) = &metavar.origin {
                    context.note_proposition(id);
                    let at = BoundAt::Law;
                    if attempt_discharge(context, id, &expected, &at)? {
                        context.park(
                            ParkedWork::Discharge {
                                slot: id,
                                bound: expected.clone(),
                                at,
                            },
                            term.clone(),
                        );
                    }
                }

                let rebuilt = Term::metavar_birthed(id, metavar.origin.clone(), spine);
                let rebuilt = match term.extent() {
                    Some(extent) => rebuilt.with_extent(extent),
                    None => rebuilt,
                };
                Ok((rebuilt, expected))
            }
        }
        // A hole in synthesis position has no type to offer — unless it was already born in a checking position, in which case report its type where it stands.
        Mode::Infer => match context.metavar_type_at(metavar) {
            Some(type_) => Ok((occurrence(term), type_)),
            // A written goal, though, must survive to zonk's report rather than die here: a fresh silent hole stands in as its type (a hole so only the goal itself reports; the report then shows the stand-in — `?N` — if nothing ever pins it). Birth mirrors the checking arm, with the stand-in as `result`.
            None if matches!(metavar.origin, MetavarOrigin::Goal) => {
                let sort = context.universes_mut().fresh_sort();
                let result = context.fresh_hole_metavar(sort, term.extent());
                let spine = context.birth_here(id, result.clone());
                if let Some(extent) = term.extent() {
                    context.note_goal_extent(id, extent);
                }

                let rebuilt = Term::metavar_birthed(id, metavar.origin.clone(), spine);
                let rebuilt = match term.extent() {
                    Some(extent) => rebuilt.with_extent(extent),
                    None => rebuilt,
                };
                Ok((rebuilt, result))
            }
            None => Err(Error::CannotInfer),
        },
    }
}

/// A metavariable met where it is read, as the term it is: its spine holds terms of Core, so no form of lowering's stands in the node, and one elaboration embedded is read back as the term it was.
fn occurrence(term: &Lowered) -> Term {
    term.core()
        .expect("a metavariable's spine holds terms of Core")
}

/// Whether a reduced term is headed by an unsolved metavariable — including a stuck application of one — and so may yet be solved to any rigid shape. An expectation of that kind may be solved to the reference's own hidden-headed function type, so insertion must not fire on it.
pub fn flexible(context: &Context, term: &Term) -> bool {
    match &**term {
        Subterm::Metavar(Metavar { id, .. }) => context.metavar_solution(*id).is_none(),
        Subterm::Apply(apply) => flexible(context, &apply.head),
        _ => false,
    }
}

/// Whether `term`, a bare variable whose type leads with a hidden binder and holds a plain one to η-expand over, waits at `expected`: an expectation stuck on an unsolved metavariable under an elimination — a match on one, a projection of one, a recursive call on one — has not decided whether that binder is inserted, so the check parks until a solution decides it, as a lambda, a tuple or a numeral waits on the same reading ([`stuck_on_metavar`]). A flexible expectation is not one: the turnaround solves it to the reference's own type.
pub fn waits_as_reference(
    context: &mut Context,
    term: &Lowered,
    expected: &Term,
) -> Result<bool, Error> {
    let type_ = match &**term {
        Node::Core(Subterm::Var(var)) => var
            .as_free()
            .and_then(|free| context.assumption(free))
            .cloned(),
        Node::Transient(Transient::Name(name)) => context.declared_type(name).cloned(),
        Node::Transient(Transient::Method(method)) => method_type(context, method),
        _ => return Ok(false),
    };
    let Some(type_) = type_ else {
        return Ok(false);
    };
    // A reference whose type is the expectation as written is checked by that identity, whatever either reduces to: nothing is inserted between a type and itself, so nothing waits, and neither is run to learn it.
    if type_ == *expected {
        return Ok(false);
    }
    let hidden = match &*reduce_with(context, &type_)? {
        Subterm::FuncType(ft) => {
            matches!(
                ft.plicities().first(),
                Some(Plicity::Implicit | Plicity::Witness)
            ) && ft.plicities().contains(&Plicity::Explicit)
        }
        _ => false,
    };
    if !hidden {
        return Ok(false);
    }
    let reduced = reduce_with(context, expected)?;

    Ok(stuck_on_metavar(context, &reduced) && !flexible(context, &reduced))
}

/// Implicit-eta on the check turnaround. A reference whose type leads with an implicit binder, checked against a concrete *explicit* function type, has its leading implicits inserted as metavariables and is eta-expanded over the remaining explicit binders — so a bare `cat : (@T, List T, List T) -> List T` is accepted where `(List B, List B) -> List B` is expected, instead of demanding `(l, r) => cat(l, r)`. Implicit insertion is otherwise an application-site mechanism (`elaborate_apply`); this is the one extension into value position. Producing a full lambda (rather than a partial application) keeps erase/CPS untouched: the output is an ordinary closure over a saturated call.
///
/// Fires only for `Var`/`Proj` heads whose first list holds a plain binder to η-expand over, and only against a ground explicit-arrow expectation: the reference is then the function it names at an instance, its hidden binders instantiated as a call instantiates them, and never anything but a function. A list of hidden binders alone is no η-form: a bare name never stands for its empty call, so against any other expectation the reference is the function it names, and a mismatch is reported as written. An expectation stuck on a metavariable must not fire, since it may still come to the reference's own polymorphic type: a flexible one is solved to it by the turnaround, and a bare variable at one stuck under an elimination has parked before reaching here ([`waits_as_reference`]); the expected-not-hidden gate likewise preserves polymorphic-value assignment (`let f : (@z : A) -> … = …` keeps its implicit). It is purely additive: when it does not fire, or the inserted shape does not convert, the check proceeds as it would without it.
pub fn insert_implicits_on_check(
    context: &mut Context,
    term: &Lowered,
    rebuilt: Term,
    type_: Term,
    expected: &Term,
) -> Result<(Term, Term), Error> {
    if !matches!(
        &**term,
        Node::Core(Subterm::Var(_) | Subterm::Proj(_))
            | Node::Transient(Transient::Name(_) | Transient::Method(_))
    ) {
        return Ok((rebuilt, type_));
    }
    // The identity [`waits_as_reference`] reads, for its reason: a type takes no hidden argument to stand where itself is wanted.
    if type_ == *expected {
        return Ok((rebuilt, type_));
    }

    let inferred = reduce_with(context, &type_)?;
    let Subterm::FuncType(ift) = &*inferred else {
        return Ok((rebuilt, type_));
    };
    if matches!(ift.plicities().first(), Some(Plicity::Explicit) | None)
        || !ift.plicities().contains(&Plicity::Explicit)
    {
        return Ok((rebuilt, type_));
    }

    let expected_reduced = reduce_with(context, expected)?;
    let Subterm::FuncType(eft) = &*expected_reduced else {
        return Ok((rebuilt, type_));
    };
    if matches!(
        eft.plicities().first(),
        Some(Plicity::Implicit | Plicity::Witness)
    ) {
        return Ok((rebuilt, type_));
    }

    let ift = ift.clone();
    let func_label = match &**term {
        Node::Transient(Transient::Method(Method { concept, field })) => CalleeId::Method {
            concept: *concept,
            field: field.clone(),
        },
        _ => lowered_mention(term).map_or(CalleeId::Anonymous, CalleeId::Function),
    };

    // Walk the head's telescope: implicit binders become fresh metavariables (the inserted arguments), witness binders fresh metavariables with resolution goals, explicit binders fresh lambda parameters (the eta variables). `head_args` records all in telescope order so the body re-applies the head fully saturated; `open` threads the dependent substitution so a later binder mentioning an earlier one is instantiated.
    let mut head_args: Vec<(Plicity, Term)> = Vec::new();
    let mut binders: Vec<(Free, Term)> = Vec::new();
    let output = context.with_frame(|context| -> Result<Term, Error> {
        let mut cursor = ift.telescope.cursor();
        let mut positions = SlotPositions::default();
        while let Some(Entry {
            mark, hint, domain, ..
        }) = cursor.entry()
        {
            match mark {
                Plicity::Implicit => {
                    let position = positions.next(Plicity::Implicit);
                    let arg = insert_implicit_argument(
                        context,
                        &domain,
                        hint,
                        &func_label,
                        term,
                        position,
                    )?;
                    cursor.advance(arg.clone());
                    head_args.push((Plicity::Implicit, arg));
                }
                Plicity::Witness => {
                    let position = positions.next(Plicity::Witness);
                    let arg = insert_witness_argument(
                        context,
                        &domain,
                        &func_label,
                        term,
                        position,
                        true,
                        None,
                    )?;
                    cursor.advance(arg.clone());
                    head_args.push((Plicity::Witness, arg));
                }
                Plicity::Explicit => {
                    positions.next(Plicity::Explicit);
                    let label = context.advance_assumed(&mut cursor, &domain);
                    let var = Term::free_var(&label);
                    binders.push((label, domain));
                    head_args.push((Plicity::Explicit, var));
                }
            }
        }
        Ok(cursor.body().expect("a cursor past every entry"))
    })?;

    // A method's η-form is opened at the arguments rather than applied to them, as its call is ([`method_call`]).
    let opened = head_args.iter().map(|(_, arg)| arg).collect::<Vec<_>>();
    let body = match &**term {
        Node::Transient(Transient::Method(_)) => method_call(context, &rebuilt, &opened),
        _ => None,
    }
    .unwrap_or_else(|| Term::apply_marked(rebuilt, head_args));

    let func_type = Term::func_type(binders.clone(), output);
    Ok((Term::func(binders, body), func_type))
}

/// Whether `reduct`, what a bound reduced to ([`Trivial::Reduct`]), is a proposition nothing proves: the library's `False`, or a family with no constructors, as `/std/Cli/Refused` names a declaration's problems. A bound no proof discharges, whatever the facts in scope, so its report advises writing none.
pub fn reduces_to_false(context: &Context, reduct: &Term) -> bool {
    match &**reduct {
        Subterm::Instance(named) => {
            named.name == Global::Authored(context.syntax().proof.false_type.qualifier())
        }
        Subterm::InductType(family) => context
            .induct_decl(&family.name)
            .is_some_and(|family| family.constructors().is_empty()),
        _ => false,
    }
}

/// What [`trivially_inhabited`] makes of a proposition.
pub enum Trivial {
    /// Its proof.
    Proof(Term),
    /// No proof, and what the proposition reduced to: what a caller that mints a hole for an undischarged bound records for the report that hole becomes, where it tells a reader more than the bound does. A decision is named as the library names it, `False` where it fails and `Holds(b)` where it is open, and never as the equation either is.
    Reduct(Term),
}

/// The canonical inhabitant of `type_`, when it has exactly one and no argument is needed to build it, or the reflexivity it states.
///
/// **An equality of a term with itself is proved as written**, a decision by `Eql/Lawful`'s `refl` and an equation by `Eq/refl()` ([`equal_to_itself`]), before the proposition is reduced: `Holds(length(xs) == length(xs))` reads no list, here or in the certifier. Not by a law of the recursion being elaborated, which may be the very proof under way: [`crate::entail`] asks that one, last.
///
/// **This is not proof search.** The answer is unique, so there is no choice to make, nothing to backtrack over, and no incompleteness to reason about — it is the introduction-side counterpart of the singleton condition `singleton_eliminable` applies to elimination, and of proof irrelevance, which already holds that every inhabitant of a proposition is interchangeable. This rule only says that where exactly one exists and it takes no arguments, the elaborator may write it down.
///
/// Recognised narrowly: the goal must reduce to the equation of a decision with `true`, and the decision to `true` ([`read_decision`]). That covers every *decided* proposition, which is the whole family `/sys`'s preconditions are drawn from, however it is written. Another equation whose sides reduce to one term is the procedure's, asked last, since telling that they do may compute them whole; and a user's own single-nullary-constructor proposition is not discharged.
///
/// A *spent* budget is not an answer. A decision failing to reach `true` because it ran out of steps is not evidence that the proposition is untrue, so the failure propagates instead of collapsing into `None`: the caller's fallback mints a hole, and a hole minted here reports as an uninferred implicit against a caller who may well have established the bound. That reads as the user's fault at the argument rather than as the resource limit it is, and it is the one place where an exhausted budget could be mistaken for a judgment.
///
/// **A search beside it, not in it.** Where this answers nothing, [`crate::entail`] may still prove the bound from the facts in scope — a separate, fallible step with its own contract, after which this remains a unique answer or none.
pub fn trivially_inhabited(context: &mut Context, type_: &Term) -> Result<Trivial, Error> {
    if let Some(proof) = equal_to_itself(context, type_, LawOf::Another)? {
        return Ok(Trivial::Proof(proof));
    }
    let reduced = reduce_with(context, type_)?;

    Ok(match read_decision(context, &reduced)? {
        Some(Decision::Held) => Trivial::Proof(reflexivity_of(context, &reduced)),
        Some(Decision::Refuted) => {
            let empty = Global::Authored(context.syntax().proof.false_type.qualifier());

            Trivial::Reduct(Term::instance(empty, Universes::default()))
        }
        // One written as an equation is handed on as it is written.
        Some(Decision::Open { stated, .. }) if !matches!(&**type_, Subterm::InductType(_)) => {
            Trivial::Reduct(held_as(context, &stated))
        }
        Some(Decision::Open { .. }) | None => Trivial::Reduct(reduced),
    })
}

/// `Eq/refl()` of the equation `reduced`, both of whose sides are `true`: at the instance the equation stands at, its two arguments written, so nothing of it is left to solve.
fn reflexivity_of(context: &Context, reduced: &Term) -> Term {
    let Subterm::InductType(equation) = &**reduced else {
        unreachable!("a decision that holds is stated by an equation");
    };
    let refl = Global::Authored(context.syntax().equality.refl.qualifier());

    Term::apply_marked(
        Term::instance(refl, equation.universes.clone()),
        [
            (Plicity::Implicit, equation.params[0].clone()),
            (Plicity::Implicit, equation.indices[1].clone()),
        ],
    )
}
