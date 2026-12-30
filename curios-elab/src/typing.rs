#[cfg(test)]
mod tests;

use {
    super::{
        AwaitId, Beside, Binders, BoundAt, Context, DeadArm, ESCAPE_ALLOWANCE, Error, Expectation,
        HeldConversion, HeldFrames, Mode, OpenEmbedding, Opened, Outcome, ParkedChoice,
        ParkedConversion, ParkedProblem, ParkedWork, Problem, Reporting, ShapedLiteral, Sides,
        SortReader, Sought, Spines, Unfit, Unread, UnsortedSlot, Waiting, Watched, Whose, align,
        answer_witness, callee, compare_answers, convert_outcome, decided_at, elaborate,
        elaborate_func_settle, equal_in_its_arm, escape_of, escaped, hold_spines, mismatch,
        mismatch_at, mismatch_waited, no_witness_error, numeral_default, obligation_shown, pending,
        problem_outcome, reduce_forced, reduces_to_false, resolved_for_display, retry_discharge,
        retry_witness, slot_of, subsume_outcome, synth_neutral, unnamed_monad, waits_as_reference,
        waits_for_its_goal, written_intrinsic_former, zonk_solved_term_metas,
    },
    crate::{
        Passed, Reported, SlotPositions, TupleLiteral, TypedUse, UntypedName, answer_withheld,
        asks_for_its_bound, at_one_instance, called_parts, check_is_sort, declared_quality,
        is_prop_under, key_spelling, method_type, sort_of, sort_of_in, tuple_literal,
    },
    curios_common::{Plicity, Symbol},
    curios_core::{
        Advance, ArgumentSite, Bound, Build, CalleeId, Enter, Entry, Exhaustion, Extent, Free,
        Func, FuncType, Global, HeadKey, Intrinsic, Keys, Mention, Metavar, MetavarId,
        MetavarOrigin, MetavarSpine, Names, Probe, Quality, ReduceError, Reducer, Sort, Subterm,
        Telescope, Term, Traverse, Universes, Visit, former_marks,
    },
    curios_rules::{
        Invert, RESOLVED_SPELLING_LAYERS, Solved, another_case, blocker, catch_all_tests,
        scrutinee_solution, solve_indices, unfold_kept_call, unfold_rec_apply, written_as_a_case,
    },
    curios_surface::{Lowered, Method, Node, Transient, embed},
    curios_tracing::profile,
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet, HashSet},
        rc::Rc,
    },
};

/// `elaborate` in `Check` mode, returning the *elaborated* term. Drives `term` against a known `ty` — the rebuilt, de-Bruijn-correct subterm whose lambda domains are solved and whose binders are re-closed. Elaboration is authoritative: this output, not the original lowered term, is what flows on to `zonk`/`erase`. `ty` is of the caller's own making, the slot of no callee ([`check_as`]).
pub fn check(context: &mut Context, term: &Lowered, ty: Term) -> Result<Term, Error> {
    check_as(context, term, Expectation::own(ty))
}

/// [`check`] against `expectation`, which names the slot of a callee `term` fills where it fills one.
pub fn check_as(
    context: &mut Context,
    term: &Lowered,
    expectation: Expectation,
) -> Result<Term, Error> {
    elaborate(context, term, Mode::Check(expectation)).map(|(term, _)| term)
}

pub fn reduce_with(context: &mut Context, term: &Term) -> Result<Term, Error> {
    reduce_forced(context, term.clone()).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(term.clone(), refusal)
        })
    })
}

/// `term` past every call reduction kept, its unfolding stuck ([`unfold_kept_call`]), for a reader of a stuck `match`'s inside, with an exhausted budget mapped to an error as [`reduce_with`] maps it.
pub fn unfolded_with(context: &mut Context, term: &Term) -> Result<Term, Error> {
    unfold_kept_call(context, term.clone()).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(term.clone(), refusal)
        })
    })
}

/// The sort term (`Type`/`Prop`) `type_` inhabits — what a type-former reports as its type-of-a-type, so a proposition checks against `Prop`. Wraps `sort_of`, mapping an exhausted budget to an error like the helpers above. Asked of a type built where the context stands, every local it names in scope, so no sort is read of it only where the attempt read a declaration before it finished, which cuts the attempt short ([`Error::Unfinished`]).
pub fn sort_term(context: &mut Context, type_: &Term) -> Result<Term, Error> {
    let sort = sort_of(context, type_).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(type_.clone(), refusal)
        })
    })?;

    match sort {
        Some(sort) => Ok(sort.term()),
        None if !context.needs_nothing() => Err(Error::Unfinished),
        None => unreachable!("a type built where the context stands is read its sort"),
    }
}

/// Whether `type_` is known to be a strict proposition: its sort is read and is `Prop` ([`is_prop_under`]). Wraps `sort_of`, mapping an exhausted budget like the helpers above.
pub fn is_prop(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    is_prop_in(context, &mut Opened::default(), type_, SortReader::IsProp)
}

/// [`is_prop`] under the binders a surrounding walk has opened, asked by the reader named `reader` ([`is_prop_under`]).
///
/// The binders are threaded rather than assumed into the [`Context`], because `Context::assume` bumps the mutation stamp that validates the memoization caches. A seeding walk that assumed instead would invalidate them at every binder it descended through.
pub fn is_prop_in(
    context: &mut Context,
    opened: &mut Opened,
    type_: &Term,
    reader: SortReader,
) -> Result<bool, Error> {
    is_prop_under(context, &Binders::default(), opened, type_, reader).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(type_.clone(), refusal)
        })
    })
}

/// The quality of the sort `type_` inhabits, as far as it is solved: the one its head's declaration settles where it settles one ([`declared_quality`]), read before anything is run, and otherwise `sort_of`'s, `None` where that reads no sort, mapping an exhausted budget like the helpers above.
pub fn quality_of(context: &mut Context, type_: &Term) -> Result<Option<Quality>, Error> {
    quality_of_in(context, &mut Opened::default(), type_)
}

/// [`quality_of`] under the binders `opened` holds, each at its type: what a type naming one is read by where its scope is gone.
fn quality_of_in(
    context: &mut Context,
    opened: &mut Opened,
    type_: &Term,
) -> Result<Option<Quality>, Error> {
    declared_quality(context, &Binders::default(), opened, type_)
        .and_then(|declared| match declared {
            Some(quality) => Ok(Some(quality)),
            None => sort_of_in(context, opened, type_).map(|sort| sort.map(|sort| sort.quality)),
        })
        .map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(type_.clone(), refusal)
            })
        })
}

/// Hold `type_` to a proposition where a rule admits nothing else of it: answers whether it is one, having decided its sort where that was a quality nothing had solved. A type, a sort its declaration leaves to a caller, and a type no sort is read of, is none. `site` is the term the rule is asked of, which a `Sort` this decides is reported with.
pub fn hold_prop(context: &mut Context, type_: &Term, site: Option<Extent>) -> Result<bool, Error> {
    let Some(quality) = quality_of(context, type_)? else {
        return Ok(false);
    };
    SortReader::HoldProp.answering(context, quality);

    Ok(match quality {
        Quality::Prop => true,
        quality @ Quality::Meta(_) => context.same_quality_at(quality, Quality::Prop, site),
        Quality::Type | Quality::Param(_) => false,
    })
}

/// Whether a value of `type_` is a proof, under the binders a surrounding walk has opened, each with its declared type: `type_` is a proposition, or a function that ultimately answers one. A sort is neither, so a type and a family are not.
///
/// It is what a published item's binders are asked, once, as the item is published ([`crate::state_proof_binders`]), and what the closed machine then leaves as written. The question is narrower than erasure's, whether a value is a proof or a type, on purpose. Erasure computes neither a proof nor a type, but a judgment reads a type: conversion compares the reduct it is handed, and two instances of a definition apart in a level are one type or two by whether they reach it as written or as what they unfold to. A proof's value is read by nothing.
///
/// A `true` holds at every instantiation, since a proposition and a function into one stay what they are under any substitution, and a `false` says only that this reading computes the value.
pub fn is_proof_in(
    context: &mut Context,
    opened: &mut Opened,
    type_: &Term,
) -> Result<bool, Error> {
    let mark = opened.len();
    let verdict = proof_end(context, opened, type_);
    opened.truncate(mark);
    verdict
}

/// [`is_proof_in`]'s walk, a loop past each function's parameters to what it ultimately returns, each opened binder joining `opened`. A function type takes its codomain's quality, so a type whose head's declaration settles its quality ([`declared_quality`]) answers by it, a function-type alias by the sort it publishes, its domains unopened.
fn proof_end(context: &mut Context, opened: &mut Opened, type_: &Term) -> Result<bool, Error> {
    let mut type_ = type_.clone();
    loop {
        // A proposition known by its head is one, and a type known by its head none, with nothing run to read it.
        let declared =
            declared_quality(context, &Binders::default(), opened, &type_).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(type_.clone(), refusal)
                })
            })?;
        if let Some(quality) = declared {
            return Ok(quality.is_prop());
        }

        let reduced = reduce_with(context, &type_)?;
        type_ = match &*reduced {
            Subterm::FuncType(FuncType { telescope, .. }) => {
                let mut cursor = telescope.cursor();
                while let Some(Entry { domain, .. }) = cursor.entry() {
                    opened.push(cursor.advance_fresh(|hint| context.fresh(hint)), domain);
                }
                cursor.body().expect("a cursor past every entry")
            }
            _ => return is_prop_in(context, opened, &type_, SortReader::IsProofIn),
        };
    }
}

/// Where a term of the declaration decided the sort `type_` stands at, that sort being a `Sort` the declaration wrote ([`UniverseSolver::written_decision`](crate::UniverseSolver::written_decision)): the term, where its check was recorded. `None` where `type_` stands at no such sort. A refusal that follows from the decision asks before it names a sort its reader did not write.
///
/// A type at a written `Sort` is a variable or an application of one, so the sort is read off the neutral's own type, where the written quality still stands for itself.
pub fn decided_sort_of(context: &mut Context, type_: &Term) -> Option<Option<Extent>> {
    let reduced = reduce_forced(context, type_.clone()).ok()?;
    let sort = synth_neutral(context, &Binders::default(), &Opened::default(), &reduced).ok()??;

    match &*reduce_forced(context, sort).ok()? {
        Subterm::Sort(Sort { quality, .. }) => context.universes().written_decision(*quality),
        _ => None,
    }
}

/// Hold `term`, of type `inferred`, to the type `expected`: the subsumption relation `A ≤ B`, as `curios_cert`'s `subsumes` decides it — `Type u ≤ Type v` and `Prop u ≤ Prop v` under the level algebra, `Π(x:A).B ≤ Π(x:A').B'` when `A ≡ A'` and `B ≤ B'`, and conversion otherwise. See `documentation/design/theory/subsumption-is-a-relation-not-a-traversal-order.md`.
///
/// **The function-type case is what makes this a relation rather than a traversal artifact.** Checking a λ against a Π pushes the comparison to the leaves, where a head-only rule suffices; checking a *name* against one does not, and the Π is formed and compared whole. Domains stay invariant, as they do in the certifier: reading one covariantly would hand a function that takes only small arguments a large one.
///
/// It is asked of conversion at [`Relation::Below`](crate::Relation::Below), so the relation is the problem's and no property of a walk made here: a function type's domains are equations and its codomain keeps the relation, a pair that waits on a metavariable is parked as the subsumption it is, and its retry resumes as one.
pub fn expect(
    context: &mut Context,
    term: &Lowered,
    inferred: &Term,
    expected: &Term,
) -> Result<(), Error> {
    expect_as(context, term, inferred, &Expectation::own(expected.clone()))
}

/// [`expect`] against `expectation`: a refusal of `term` there names the slot it fills, and so does the retry of a problem that waits.
pub fn expect_as(
    context: &mut Context,
    term: &Lowered,
    inferred: &Term,
    expectation: &Expectation,
) -> Result<(), Error> {
    expect_of(context, term, None, inferred, expectation)
}

/// [`expect_as`] of a term whose elaboration, `given`, is in hand, so a refusal says where what was given is the very type expected of it ([`mismatch`]).
pub fn expect_elaborated(
    context: &mut Context,
    term: &Lowered,
    given: &Term,
    inferred: &Term,
    expectation: &Expectation,
) -> Result<(), Error> {
    expect_of(context, term, Some(given), inferred, expectation)
}

/// [`expect_as`], with what `term` elaborated to where its caller has it in hand.
fn expect_of(
    context: &mut Context,
    term: &Lowered,
    given: Option<&Term>,
    inferred: &Term,
    expectation: &Expectation,
) -> Result<(), Error> {
    profile!("typing::expect_as");
    let expected = &expectation.type_;
    let site = expectation.site.as_ref();
    let outcome =
        subsume_outcome(context, inferred, expected, term.extent(), site).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::convert_exhausted(inferred.clone(), expected.clone(), refusal)
            })
        })?;

    held(context, term, given, inferred, expectation, outcome)
}

/// Hold `stated`, the annotation of a parameter of `term`, equal to the domain `due` says a call expects of it, where that is still open: the body reads the parameter at the one and every caller hands an argument at the other, so neither may stand above the other.
pub fn equate(
    context: &mut Context,
    term: &Lowered,
    stated: &Term,
    due: &Expectation,
) -> Result<(), Error> {
    let expected = &due.type_;
    let outcome =
        convert_outcome(context, &Term::type_ground(), stated, expected).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::convert_exhausted(stated.clone(), expected.clone(), refusal)
            })
        })?;

    held(context, term, None, stated, due, outcome)
}

/// What `outcome`, a comparison of the type `term` has with the one expected of it, comes to: nothing, a refusal, or what waits.
fn held(
    context: &mut Context,
    term: &Lowered,
    given: Option<&Term>,
    inferred: &Term,
    expectation: &Expectation,
    outcome: Outcome,
) -> Result<(), Error> {
    let expected = &expectation.type_;

    match outcome {
        Outcome::Converts => context.retry_parked(),
        Outcome::Mismatch(beside) => Err(mismatch_at(
            context,
            term,
            given,
            inferred,
            expectation,
            beside,
        )),
        // Undecided: blocked on unsolved metavariables. Park the goals to be retried when a watched metavariable is solved and succeed provisionally: an oracle reads what still waits as its question undecided.
        Outcome::Blocked(goals) => {
            let types = Rc::new(Sides {
                inferred: inferred.clone(),
                expected: expected.clone(),
                annotation: expectation.annotation,
            });
            for goal in goals {
                context.park(
                    ParkedWork::Conversion {
                        problem: goal,
                        types: Rc::clone(&types),
                        site: expectation.site.clone(),
                    },
                    term.clone(),
                );
            }
            context.retry_parked()
        }
    }
}

/// Whether a *weak-head-reduced* term is stuck on an unsolved metavariable as a form checked against it reads one ([`waits_on_unsolved_metavar`]): a `match` waits on its head alone.
///
/// Nothing about such a term is decided yet: reduction cannot proceed until some metavariable is solved. Conversion already treats each such shape as [`Outcome::Blocked`](crate::Outcome) rather than as a mismatch; this is the same reading for the checked-only introduction forms, which otherwise refuse a program one step before the turnaround that would have solved the blocker. `Count(?L)` is the case that motivates reading a `match`: the payload type of a description-indexed constructor, stuck until the index is known.
pub fn stuck_on_metavar(context: &Context, reduced: &Term) -> bool {
    waits_on_unsolved_metavar(context, reduced, MatchWaits::OnItsHead)
}

/// Whether `type_` is stuck ([`stuck_on_metavar`]) on a goal the declaration wrote, so that what it comes to is its author's to say yet.
pub fn stuck_on_goal(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    let reduced = reduce_with(context, type_)?;

    Ok(stuck_on_metavar(context, &reduced)
        && reduced.metavars().iter().any(|id| {
            context.goal_extent(*id).is_some() && context.metavar_solution(*id).is_none()
        }))
}

/// Where a stuck `match` waits on a metavariable, as the question asked of it reads one.
#[derive(Clone, Copy)]
pub enum MatchWaits {
    /// On its head, which alone a solution unsticks: what a form checked against the `match` waits for, a solution in an arm leaving it stuck where it is.
    OnItsHead,
    /// On anything its node mentions: what conversion waits for, a solution in its head folding it, and one in an arm making the arm compare equal.
    OnItsNode,
}

/// Whether `term`, already in weak-head normal form, waits on an unsolved metavariable: headed by one; an intrinsic operation still carrying one, never a type former, whose head no solution of an operand changes; a `match`, where `matches` reads it; a folded recursive call, or a call reduction kept, with an argument that mentions one; or an elimination — application, projection — headed by such a shape. A shape that waits on no unsolved metavariable waits on nothing a solution could change.
pub fn waits_on_unsolved_metavar(context: &Context, term: &Term, matches: MatchWaits) -> bool {
    let unsolved = |term: &Term| {
        term.metavars()
            .iter()
            .any(|id| context.metavar_solution(*id).is_none())
    };

    // A folded recursive call, and a call of a definition reduction kept, does not wear its blocker on its head, since `force_rec` hands the call itself back when unfolding cannot choose an arm, so what reduction is waiting for sits in an *argument* — any of the call's ([`Subterm::call_arguments`]), a member's own, one applied past them, or one a field of it is applied to. The argument is read as unfolding reads it, after reduction, which its unreduced shape does not foretell — `measure(?c % 3)` is an application of a lambda — so one mentioning an unsolved metavariable blocks the call.
    if term.is_call() || Reducer::called_member(context, term).is_some() {
        return term.call_arguments().into_iter().any(unsolved);
    }

    match &**term {
        Subterm::Metavar(Metavar { id, .. }) => context.metavar_solution(*id).is_none(),
        Subterm::Intrinsic(intrinsic) => !intrinsic.is_type_former() && unsolved(term),
        Subterm::Match(matched) => match matches {
            MatchWaits::OnItsHead => waits_on_unsolved_metavar(context, &matched.head, matches),
            MatchWaits::OnItsNode => unsolved(term),
        },
        Subterm::Proj(proj) => waits_on_unsolved_metavar(context, &proj.head, matches),
        Subterm::Apply(apply) => waits_on_unsolved_metavar(context, &apply.head, matches),
        _ => false,
    }
}

/// Whether the written `domain` of a binder states its type: one left out is a hole, and a written `?` asks for it.
pub fn states_a_type(domain: &Lowered) -> bool {
    !matches!(&**domain, Node::Core(Subterm::Metavar(_)))
}

/// Whether `func` writes the type of any parameter of its own: most lambdas write none, and one that writes none has nothing to give.
fn writes_a_type(func: &Func<Lowered>) -> bool {
    (0..func.telescope.len())
        .filter_map(|at| func.telescope.entry_type(at))
        .any(states_a_type)
}

/// The domain written of each binder of `func`, in the order they are written: a hole where none is.
fn annotations(context: &mut Context, func: &Func<Lowered>) -> Vec<Lowered> {
    let mut written = Vec::with_capacity(func.telescope.len());
    let mut cursor = func.telescope.cursor();
    while let Some(Entry { domain, .. }) = cursor.entry() {
        written.push(domain);
        cursor.advance_fresh(|hint| context.fresh(hint));
    }

    written
}

/// Whether every domain of `func` is written: a lambda whose type its annotations and body state, with nothing left for a term beside it to give.
pub fn annotated(context: &mut Context, func: &Func<Lowered>) -> bool {
    annotations(context, func).iter().all(states_a_type)
}

/// Add to `given` the metavariables `annotation` solves as soon as it is compared with `expected`, the type its parameter is expected at: those that stand opposite a part of it that is written. The two are read side by side, part by part where the annotation is a call of the former `expected` is of ([`opposite`]), so a hole in it, `@_` or a hidden argument left out, gives nothing where it stands and takes nothing from what is written beside it. An annotation spelled another way, by an alias or a local, gives all that stands in `expected` where it holds no hole, and nothing where it holds one.
fn given_by_an_annotation(
    context: &Context,
    annotation: &Lowered,
    expected: &Term,
    given: &mut BTreeSet<MetavarId>,
) {
    let expected = zonk_solved_term_metas(context, expected);
    let mut pending = vec![(annotation.clone(), expected)];
    while let Some((written, expected)) = pending.pop() {
        if !states_a_type(&written) || !expected.has_metavar() {
            continue;
        }
        if let Subterm::Metavar(metavar) = &*expected {
            given.insert(metavar.id);
        } else if let Some(pairs) = opposite(context, &written, &expected) {
            pending.extend(
                pairs
                    .into_iter()
                    .filter_map(|(written, part)| Some((written?, part))),
            );
        } else if !holds_a_hole(context, &written) {
            standing_in(&expected, given);
        }
    }
}

/// Solve what the annotations of `func`, a lambda that waits at `expected`, give of the types its parameters are expected at ([`given_by_an_annotation`]), and say whether one gave anything.
fn annotations_give(
    context: &mut Context,
    func: &Func<Lowered>,
    expected: &Term,
) -> Result<bool, Error> {
    let reduced = reduce_with(context, expected)?;
    let Subterm::FuncType(expected) = &*reduced else {
        return Ok(false);
    };
    let marks = expected.plicities();
    let Ok(fills) = align(&marks, &func.plicities()) else {
        return Ok(false);
    };

    context.with_frame(|context| {
        let mut written = func.telescope.cursor();
        let mut walk = expected.telescope.cursor();
        let mut gave = false;
        for (mark, fill) in marks.into_iter().zip(fills) {
            let Entry { domain, .. } = walk.entry().expect("a mark stands at an entry");
            let name = match fill.member() {
                Some(_) => {
                    let Entry {
                        domain: annotation, ..
                    } = written.entry().expect("a binder was written for this slot");
                    let domain = reduce_with(context, &domain)?;
                    let mut given = BTreeSet::new();
                    given_by_an_annotation(context, &annotation, &domain, &mut given);
                    gave |= !given.is_empty() && agrees(context, &annotation, &domain, &given)?;

                    written.advance_fresh(|hint| context.fresh(hint))
                }
                None => context.fresh(None),
            };
            context.enter(&name, &domain, mark);
            walk.advance(Term::free_var(&name));
        }

        Ok(gave)
    })
}

/// Hold `annotation` to `expected`, the type its parameter is expected at, as its lambda's own reading will, and say whether the two are one and that solved a part of `given`, what the annotation stands opposite, with no part of its own left open. What they solve stands then, and each yes leaves one part fewer to be given, so a term asks as often as it has parts. It is undone otherwise and nothing is said of it here: the lambda is read all the same, and reports it where it stands.
fn agrees(
    context: &mut Context,
    annotation: &Lowered,
    expected: &Term,
    given: &BTreeSet<MetavarId>,
) -> Result<bool, Error> {
    context.kept_where(
        |context| {
            let written = context
                .with_oracle(|context| check_is_sort(context, annotation))
                .probed();

            written.and_then(|written| {
                let Some((written, _)) = written else {
                    return Ok(false);
                };
                let outcome = convert_outcome(context, &Term::type_ground(), &written, expected)
                    .map_err(|error| {
                        Error::from_reduce(error, |refusal| {
                            Error::convert_exhausted(written.clone(), expected.clone(), refusal)
                        })
                    })?;

                Ok(matches!(outcome, Outcome::Converts)
                    && !context.any_unsolved([&written])
                    && given
                        .iter()
                        .any(|id| context.metavar_solution(*id).is_some()))
            })
        },
        |agreed| *agreed,
    )
}

/// Whether `annotation` leaves out a part of `expected`, the type its parameter is expected at, that what the term awaiting the lambda has yet to read may give ([`Context::may_be_given`]): the element of `Run()` opposite `Run(@?A)`. The two are read side by side as [`given_by_an_annotation`] reads them. An annotation spelled another way leaves out all that stands open in `expected` where it holds a hole, and nothing where it holds none.
fn left_by_an_annotation(context: &Context, annotation: &Lowered, expected: &Term) -> bool {
    let expected = zonk_solved_term_metas(context, expected);
    let mut pending = vec![(Some(annotation.clone()), expected)];
    while let Some((written, expected)) = pending.pop() {
        if !context.may_be_given(&expected) {
            continue;
        }
        let Some(written) = written.filter(states_a_type) else {
            return true;
        };
        match opposite(context, &written, &expected) {
            Some(pairs) => pending.extend(pairs),
            None if holds_a_hole(context, &written) => return true,
            None => {}
        }
    }

    false
}

/// Whether `written` holds a hole, or leaves out an argument of the call it is, which elaboration fills with one: `Run()`, for `Run(@_)`.
fn holds_a_hole(context: &Context, written: &Lowered) -> bool {
    written.has_metavar()
        || matches!(written.head_name(), Some(Mention::Declaration(name))
            if arguments_of(context, written, &name)
                .is_some_and(|arguments| arguments.iter().any(Option::is_none)))
}

/// Each argument of `written`, a call of the former `expected` is an instance of, beside the part of `expected` it stands opposite, and `None` beside a part opposite an argument the call leaves out: `None` whole where `written` is no such call, applied in full.
fn opposite(
    context: &Context,
    written: &Lowered,
    expected: &Term,
) -> Option<Vec<(Option<Lowered>, Term)>> {
    let (name, parts) = match &**expected {
        // Two that are not one former are refused as soon as they are compared, whatever either gives.
        Subterm::Intrinsic(former) => {
            let node = written_intrinsic_former(context.syntax().roots.sys, written)?;
            let Node::Core(Subterm::Intrinsic(said)) = &*node else {
                return None;
            };
            let said = said.operands().into_iter().cloned().map(Some);

            return Some(said.zip(former.operands().into_iter().cloned()).collect());
        }
        Subterm::StructType(former) => (former.name, former.params.clone()),
        Subterm::InductType(former) => (
            former.name,
            [former.params.as_slice(), former.indices.as_slice()].concat(),
        ),
        _ => return None,
    };
    if written.head_name() != Some(Mention::Declaration(name)) {
        return None;
    }
    let arguments = arguments_of(context, written, &name)?;

    (arguments.len() == parts.len()).then(|| arguments.into_iter().zip(parts).collect())
}

/// The argument `written`, a call of the declaration `name`, gives each of its slots, and `None` for one it leaves out: `None` whole where the call is not applied in full, or `name` takes none.
fn arguments_of(
    context: &Context,
    written: &Lowered,
    name: &Global,
) -> Option<Vec<Option<Lowered>>> {
    let mut calls = Vec::new();
    let mut head = written;
    while let Node::Core(Subterm::Apply(call)) = &**head {
        calls.push(&call.arguments);
        head = &call.head;
    }
    let arguments = calls.into_iter().rev().flatten().collect::<Vec<_>>();
    let marks = arguments
        .iter()
        .map(|argument| argument.plicity)
        .collect::<Vec<_>>();
    let slots = former_marks(context.written_assumption(name)?)?;
    let fills = align(&slots, &marks).ok()?;

    Some(
        fills
            .into_iter()
            .map(|fill| Some(arguments[fill.member()?].term.clone()))
            .collect(),
    )
}

/// Add to `given` the metavariables that stand in `expected` as a type or an index of their own, `expected` itself or a part beneath type formers alone. One that a `match`, a projection or a call holds decides what a type comes to, and one that is applied has no one answer, so the comparison waits for either.
fn standing_in(expected: &Term, given: &mut BTreeSet<MetavarId>) {
    expected.walk(
        &mut (given, HashSet::new()),
        |(given, seen), node| {
            if !node.has_metavar() || !seen.insert(node.identity()) {
                return Enter::Skip(());
            }
            match &**node {
                Subterm::Metavar(metavar) => {
                    given.insert(metavar.id);
                    Enter::Skip(())
                }
                former if former.is_type_former() => Enter::Descend,
                _ => Enter::Skip(()),
            }
        },
        |_, _, _| (),
    );
}

/// What a form that cannot be elaborated yet waits for ([`waits_for`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Wait {
    /// What it cannot be read without: its type, a parameter's, or the type a premise it is handed is of.
    Whole,
    /// A part alone of a parameter's type, which no annotation gives: the parts beside it may, and its own body where they do not.
    Part,
}

/// Whether `arg` waits at all ([`waits_for`]).
pub fn blocked_on_metavar(
    context: &mut Context,
    arg: &Lowered,
    ty: &Term,
    pinned: &BTreeSet<MetavarId>,
) -> Result<bool, Error> {
    Ok(waits_for(context, arg, ty, pinned)?.is_some())
}

/// What `arg` waits for, where it is a form that cannot be elaborated yet because the type structure it needs is an unsolved metavariable: a tuple literal, a numeral or a `!` whose whole expected type is stuck on one, or a lambda whose whole expected type is or that leaves unannotated a parameter whose expected type is, or holds a part the term awaiting it may still give, or that annotates one with a type that leaves such a part out, or that is handed a premise whose concept is applied to one no annotation of its gives, or a bare variable whose type leads with a hidden binder at an expected type stuck on one under an elimination, or a match that splits into cases at a goal holding one still to be given. (A lambda only needs the types of its parameters: the body, which may project any, can't be checked while one is unknown, and reads an annotated one at its annotation; its codomain may stay a metavariable.) Synthesizable forms wait for nothing: they have a turnaround of their own and must run eagerly so their solutions feed the result unification. A list literal is one of them: it is a list whatever it holds, and each element waits by itself.
///
/// Every form that parks itself as a checking problem is answered here by the predicate it parked under, since a retry asks this before it elaborates ([`retry_checking`]): a form this did not know would be elaborated, park itself again under a fresh placeholder and fill the one it had, which a drain reads as a solution landed, without end.
pub fn waits_for(
    context: &mut Context,
    arg: &Lowered,
    ty: &Term,
    pinned: &BTreeSet<MetavarId>,
) -> Result<Option<Wait>, Error> {
    let is_lambda = matches!(&**arg, Node::Core(Subterm::Func(_)));
    let is_tuple = tuple_literal(arg).is_some();
    // A numeral waits as they do, on its whole type and nothing else: it is realized at whatever that comes to.
    let is_numeral = matches!(&**arg, Node::Transient(Transient::NumLit(_)));
    // A `!` waits on its whole type, which names the monad it sequences in, whatever keeps that from its reader.
    let is_bang = matches!(&**arg, Node::Transient(Transient::Bang(_)));
    // A bare variable, a declaration's name or a method's waits on the reading that parked it ([`waits_as_reference`]).
    if matches!(
        &**arg,
        Node::Core(Subterm::Var(_)) | Node::Transient(Transient::Name(_) | Transient::Method(_))
    ) {
        return Ok(waits_as_reference(context, arg, ty)?.then_some(Wait::Whole));
    }
    if let Node::Transient(Transient::Matrix(matrix)) = &**arg {
        return Ok(waits_for_its_goal(context, matrix, ty)?.then_some(Wait::Whole));
    }
    if !is_lambda && !is_tuple && !is_numeral && !is_bang {
        return Ok(None);
    }
    let reduced = reduce_with(context, ty)?;
    if stuck_on_metavar(context, &reduced) {
        // A tuple, a numeral, a `!` or a lambda whose whole expected type is stuck on an unsolved metavar — a bare one, or a reduction waiting on one.
        return Ok(Some(Wait::Whole));
    }
    Ok(match &*reduced {
        Subterm::FuncType(expected) if is_lambda => {
            // A lambda that leaves unannotated a parameter whose expected type is stuck: its body may need that type's structure (to project the parameter), so postpone it until a sibling argument (e.g. `p : Parse(Bytes, A)`, or the fold's initial accumulator) gives it. An annotated one waits for nothing but a part its annotation leaves out ([`left_by_an_annotation`]), its body reading it at the annotation, and neither does an implicit slot the lambda leaves out, which its body cannot name. A premise's concept says by what it is applied to which goals of the body it answers, so while that is open the lambda waits as well, but for what an annotation gives before the body is read ([`given_by_an_annotation`]). Every binder it writes is looked at, at the slot it fills — `(t, (acc, i)) => …` projects its second parameter — each slot opened under a fresh variable so a later domain's dependency on an earlier binder is a stuck reduction rather than a bound index.
            let mut domain_blocked = false;
            let mut open_in_part = false;
            if let Node::Core(Subterm::Func(func)) = &**arg
                && let Ok(fills) = align(&expected.plicities(), &func.plicities())
            {
                let written = annotations(context, func);
                let mut walk = expected.telescope.cursor();
                let mut premised = BTreeSet::new();
                let mut stated = Vec::new();
                for fill in fills {
                    let Entry { mark, domain, .. } =
                        walk.entry().expect("a slot stands at an entry");
                    let reduced_domain = reduce_with(context, &domain)?;
                    match fill.member().map(|member| &written[member]) {
                        Some(annotation) if states_a_type(annotation) => {
                            open_in_part |= mark != Plicity::Witness
                                && left_by_an_annotation(context, annotation, &reduced_domain);
                            stated.push((annotation, reduced_domain));
                        }
                        Some(_) if stuck_on_metavar(context, &reduced_domain) => {
                            domain_blocked = true;
                            break;
                        }
                        // Open in a part alone, `{A, Nat}` with `A` still to be given: the body may read that part, as a match's arms may.
                        Some(_)
                            if mark != Plicity::Witness
                                && context.may_be_given(&zonk_solved_term_metas(
                                    context,
                                    &reduced_domain,
                                )) =>
                        {
                            open_in_part = true;
                        }
                        // A member of the group being checked stands for a slot its group alone fills, which no part of the call solves.
                        _ if mark == Plicity::Witness => premised.extend(
                            context
                                .unsolved_among(reduced_domain.metavars())
                                .into_iter()
                                .filter(|id| !context.is_rec_slot(*id)),
                        ),
                        _ => {}
                    }
                    walk.advance_fresh(|hint| context.fresh(hint));
                }
                if !domain_blocked && !premised.is_empty() {
                    let mut given = BTreeSet::new();
                    for (annotation, expected) in stated {
                        given_by_an_annotation(context, annotation, &expected, &mut given);
                    }
                    domain_blocked = !premised.is_subset(&given);
                }
            }
            // ...or a lambda whose *codomain* still carries an unsolved metavar that the result type will pin: postpone until `expect(output, expected)` solves it, so the body is checked against the refined codomain. This is the `let !`-continuation case — `(x) => …` checked against `?dom => Parse(Bytes, ?B)`, where `?dom` is already pinned by the bind's action but `?B` (the bind's own result type) is solved only by the turnaround. `pinned` holds the metavars `expect` will address, and is empty where that turnaround would not ground `?B` but alias it, which the eager body must then ground instead.
            let waits = domain_blocked
                || reduced
                    .metavars()
                    .iter()
                    .any(|id| pinned.contains(id) && context.metavar_solution(*id).is_none());
            match waits {
                true => Some(Wait::Whole),
                false => open_in_part.then_some(Wait::Part),
            }
        }
        _ => None,
    })
}

/// Whether metavar `id` is solved *all the way down*: solved, and every metavar in its solution is itself transitively ground. `metavar_solution` only sees one level, and a solution can still embed unsolved metavars, so `expected_ground` needs this transitive view to be sure the turnaround will actually pin a result metavar rather than alias it flex-flex. A filled recursive slot is ground and not walked: it stands for its member, and it is the one solution the occurs check does not hold, filled with a body that may name it again, through a signature read through the slots or another solution, so stopping there is what ends the walk.
///
/// Followed by a loop, each metavariable once: the premise of a witness is solved to a term that holds the next premise's, so a chain of solutions is as long as the type the search read is deep.
pub fn transitively_ground(context: &Context, id: MetavarId) -> bool {
    let mut read = BTreeSet::new();
    let mut pending = vec![id];
    while let Some(id) = pending.pop() {
        if !read.insert(id) {
            continue;
        }
        match context.metavar_solution(id) {
            None => return false,
            Some(_) if context.is_rec_slot(id) => {}
            Some(solution) => pending.extend(solution.metavars().iter().copied()),
        }
    }

    true
}

impl Context<'_> {
    /// Retry parked constraints woken by freshly landed solutions, to fixpoint. A woken goal re-runs standing on the frames it holds: converts and is dropped, mismatches and errors at its origin, or re-parks still blocked. Each round consumes wake signals and ids solve exactly once, so this terminates.
    pub fn retry_parked(&mut self) -> Result<(), Error> {
        // Most ask with nothing solved since, and a span for each of those would cost a recording more than the retries it tells.
        if !self.has_newly_solved() {
            return Ok(());
        }
        profile!("typing::retry_parked");

        loop {
            let woken = self.wake_parked();
            if woken.is_empty() {
                return Ok(());
            }

            for parked in woken {
                retry_one(self, parked)?;
            }
        }
    }

    /// Complete the awaiting term `term`, which has read its parts and met its expectation: retry what a solution woke, take one choice among the problems it awaits, and start again, until none is left to take. Each choice is taken only here, where nothing the term reads can inform it any more, so what the term is admitted at does not follow the order of its parts, but between two matches that wait on one part nothing else gives, or two functions, of which the first written is read first. Inside an oracle only what waits of the oracle's own is taken.
    pub fn complete(&mut self, term: Option<AwaitId>) -> Result<(), Error> {
        if !self.own_waits() {
            return Ok(());
        }

        let mut taken = BTreeSet::new();
        loop {
            self.retry_parked()?;
            if !self.take_choice(term, &mut taken)? {
                return Ok(());
            }
        }
    }

    /// Solve what the annotations of a lambda `term` awaits give of the types its parameters are expected at, of the first lambda one of which gives something, and say whether any did.
    fn read_annotations(&mut self, term: Option<AwaitId>) -> Result<bool, Error> {
        let (choices, _) = self.choices_awaited_by(term);
        for choice in &choices {
            let Some(Waiting::Lambda(func)) = choice.waiting() else {
                continue;
            };
            if !writes_a_type(func) {
                continue;
            }
            let gave = self.standing_on(&choice.frames, |context| {
                annotations_give(context, func, &choice.expected.type_)
            })?;
            if gave {
                return Ok(true);
            }
        }

        Ok(false)
    }

    /// Take one choice among the problems `term` awaits, the first there is in the order they are taken in, each committing less than the next and able to decide it: what a lambda that waits writes of its parameters' types ([`Context::read_annotations`]), which is no choice at all, then a `use` slot's goal that waited for what the term's parts say outright of its type and for nothing more, answered as where it stands ([`ask_witness_goal`](crate::ask_witness_goal)), then a match whose goal nothing has completed, which is no choice but an argument still to be read, then what two calls of one head agree on in the conversions parked apart, then a lambda whose parameters' types are open in a part alone, which needs no choice either, then a `use` slot's witness, then a literal's shape, then the numerals' default, then a lambda whose annotations state its whole type, then whatever else the conversions parked apart would solve with spines held, and last a lambda with a domain left open, at the function type its expectation has come to or, where it has come to none, at the type its annotations and body state. What two calls agree on is what the term's own arguments spell, and each choice after it may read it; a dictionary decides what a type beside it reduces to, a shape commits less than a default, a default less than a lambda's check at the type it states, and what is imitated is one function among several, taken after them. `taken` holds what was taken already — a metavariable shaped or defaulted, a lambda's placeholder — so a choice conversion could not commit is not offered again. Answers whether one was taken.
    fn take_choice(
        &mut self,
        term: Option<AwaitId>,
        taken: &mut BTreeSet<MetavarId>,
    ) -> Result<bool, Error> {
        // What a lambda that waits writes of its parameters' types is no choice, and comes ahead of every one: a premise, a default or two calls that agree would give in its place a type its own text denies.
        if self.read_annotations(term)? {
            return Ok(true);
        }

        // The parts are read, so what they say outright of a goal's type is said. What answers the goal comes ahead of what would only be chosen for want of it: a lambda is read at the type a premise gives its parameter, and no arm, no two calls that agree and no default gives another in its place.
        if self.answer_witnesses(term, self.witnesses_ahead(term))? {
            return Ok(true);
        }

        let (choices, links) = self.choices_awaited_by(term);
        // A match ahead of every choice: it is an argument the term has yet to read, and what its arms say of the part of its goal left open is what the program wrote.
        if let Some(choice) = choices
            .iter()
            .find(|choice| matches!(choice.waiting(), Some(Waiting::Match)))
        {
            self.leave_to_arms(&choice.expected.type_);
            self.check_choice(choice)?;
            return Ok(true);
        }

        // What two calls agree on, ahead of what may read it: a lambda whose parameter is open in that part, a `use` slot, a literal, a default.
        if self.hold_awaited_spines(term, Sought::Agreement)? {
            return Ok(true);
        }

        // A lambda whose parameters' types are open in a part alone, ahead of every choice too: its body may be what gives that part, to a literal or a lambda beside it. One that waits for a parameter's type whole, or for a premise's, is not read until nothing else can give it.
        for choice in &choices {
            if !matches!(choice.waiting(), Some(Waiting::Lambda(_)))
                || taken.contains(&choice.placeholder)
            {
                continue;
            }
            let wait = self.standing_on(&choice.frames, |context| {
                waits_for(
                    context,
                    &choice.written,
                    &choice.expected.type_,
                    &BTreeSet::new(),
                )
            })?;
            if wait == Some(Wait::Part) {
                taken.insert(choice.placeholder);
                self.check_choice(choice)?;
                return Ok(true);
            }
        }

        // A `use` slot first: a dictionary decides what a method's type reduces to, and so what a literal beside it is read at.
        if self.answer_witnesses(term, self.witnesses_awaited_by(term))? {
            return Ok(true);
        }

        if choices.is_empty() {
            return self.hold_awaited_spines(term, Sought::Solution);
        }

        // Each check with what its type has come to, and the bare metavariable where that is one.
        let mut waiting = Vec::with_capacity(choices.len());
        for choice in choices {
            let reduced = self.standing_on(&choice.frames, |context| {
                reduce_with(context, &choice.expected.type_)
            })?;
            let bare = match &*reduced {
                Subterm::Metavar(metavar) if self.metavar_solution(metavar.id).is_none() => {
                    Some(metavar.clone())
                }
                _ => None,
            };
            waiting.push((bare, reduced, choice));
        }
        // What waits in each check is read once where its choice is looked for, with the literal the choice works on ([`Waiting`]): the first of a kind on a bare metavariable no choice was taken for is the one taken.
        let shape = waiting
            .iter()
            .find_map(|(bare, _, parked)| match (parked.waiting(), bare) {
                (Some(Waiting::Shape(tuple)), Some(metavar)) if !taken.contains(&metavar.id) => {
                    Some((metavar, tuple, parked))
                }
                _ => None,
            });
        if let Some((metavar, tuple, choice)) = shape {
            taken.insert(metavar.id);
            self.shape(metavar, tuple, choice)?;
            return Ok(true);
        }

        let numeral = waiting
            .iter()
            .find_map(|(bare, _, parked)| match (parked.waiting(), bare) {
                (Some(Waiting::Numeral(_)), Some(metavar)) if !taken.contains(&metavar.id) => {
                    Some((metavar.id, parked))
                }
                _ => None,
            });
        if let Some((first, choice)) = numeral {
            taken.insert(first);

            // The metavariables held to the first by the conversions parked between them: numerals wait on one type where it is one metavariable, or two a parked conversion holds together.
            let mut held = BTreeSet::from([first]);
            loop {
                let before = held.len();
                for link in &links {
                    if link.iter().any(|id| held.contains(id)) {
                        held.extend(link.iter().copied());
                    }
                }
                if held.len() == before {
                    break;
                }
            }
            let literals =
                waiting
                    .iter()
                    .filter_map(|(bare, _, parked)| match (parked.waiting(), bare) {
                        (Some(Waiting::Numeral(literal)), Some(metavar))
                            if held.contains(&metavar.id) =>
                        {
                            Some(literal)
                        }
                        _ => None,
                    });
            let default = numeral_default(self, literals)?;
            expect_choice(self, choice, &default)?;
            return Ok(true);
        }

        // The lambdas that wait on a bare metavariable, each with whether a domain of it is left open.
        let mut bare = Vec::new();
        for (open, _, parked) in &waiting {
            if let Some(Waiting::Lambda(func)) = parked.waiting()
                && open.is_some()
                && !taken.contains(&parked.placeholder)
            {
                bare.push((!annotated(self, func), func, parked));
            }
        }

        // One whose every domain is annotated: nothing its term reads gives it a function type any more, and its annotations state one. That type is written and no guess, so it is taken ahead of the guesses it may decide.
        if let Some(&(_, func, choice)) = bare.iter().find(|(open, ..)| !open) {
            taken.insert(choice.placeholder);
            self.settle(func, choice)?;
            return Ok(true);
        }

        // A lambda whose expectation has become a function type and that still waits, a domain of it being open.
        let lambda = waiting.iter().find(|(_, reduced, parked)| {
            matches!(parked.waiting(), Some(Waiting::Lambda(_)))
                && matches!(&**reduced, Subterm::FuncType(_))
                && !taken.contains(&parked.placeholder)
        });

        // What the parked conversions would solve with spines held comes ahead of a lambda with a domain left open: it may be what gives the domain, and a body read without it is read blind. An action's type lifted into its region's monad is held to the continuation's parameter so. With such a lambda next, a function whose goal has yet to state it is guessed at rather than waited for ([`Sought::Guess`]), once nothing else the term awaits is solved.
        if self.hold_awaited_spines(term, Sought::Solution)? {
            return Ok(true);
        }
        if (lambda.is_some() || !bare.is_empty())
            && self.hold_awaited_spines(term, Sought::Guess)?
        {
            return Ok(true);
        }

        // Nothing its term reads or holds can give the lambda's domain any more, so the body is what grounds it.
        if let Some((_, _, choice)) = lambda {
            taken.insert(choice.placeholder);
            self.check_choice(choice)?;
            return Ok(true);
        }

        // A lambda on a bare metavariable with a domain left open, the annotated ones having been taken above: checked at the type its annotations and its body state.
        if let Some(&(_, func, choice)) = bare.first() {
            taken.insert(choice.placeholder);
            self.settle(func, choice)?;
            return Ok(true);
        }

        Ok(false)
    }

    /// Check the term of `choice` at its expectation as that has come to stand, standing on the frames it holds, and fill its placeholder. Out of the store while it is checked, as a literal is while it is shaped.
    fn check_choice(&mut self, choice: &ParkedChoice) -> Result<(), Error> {
        let Some(parked) = self.take_checking(choice.placeholder) else {
            return Ok(());
        };
        let question = self.retried(&parked.work);
        let checked = self.retrying(question, parked.flow, |context| {
            context.standing_on(&choice.frames, |context| {
                let expected = choice.expected.clone().read_now(&choice.written);
                check_as(context, &choice.written, expected)
            })
        })?;
        self.fill_placeholder(choice.placeholder, checked);

        Ok(())
    }

    /// Ask each conversion `term` awaits again with spines held ([`hold_spines`]), for what is `sought` of it: two calls of one head inside it agree by whatever that solves, one answer among those a definition that is not injective has, and an application of an unsolved metavariable met against a type former's node is imitated, one function among those it may stand for. Every such conversion first offers what it would solve, nothing committed, and two that give one metavariable two answers refuse the term, naming the metavariable and both; then each is held but one another has answered in part, and what is decided so leaves the store, the pairs it left undecided waiting in its place. So of two that disagree neither settles the call by having been parked first. One that learned nothing of an agreement is asked for one again only once something in it is solved ([`ParkedProblem::disagreed`]). Answers whether one was held.
    fn hold_awaited_spines(
        &mut self,
        term: Option<AwaitId>,
        sought: Sought,
    ) -> Result<bool, Error> {
        let conversions = self.conversions_awaited_by(term);
        let mut offers = Vec::new();
        for conversion in &conversions {
            if sought == Sought::Agreement && conversion.disagreed {
                continue;
            }
            if let Some(HeldConversion { solved, .. }) =
                self.spines_of(conversion, sought, Spines::Offered)?
            {
                offers.push((conversion, solved));
            } else if sought == Sought::Agreement {
                self.note_disagreed(conversion.at);
            }
        }

        let mut answers = BTreeMap::<MetavarId, &Term>::new();
        for (conversion, solved) in &offers {
            for (id, another) in solved {
                let Some(one) = answers.get(id).copied() else {
                    answers.insert(*id, another);
                    continue;
                };
                let compared = compare_answers(self, *id, one, another).map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::convert_exhausted(one.clone(), another.clone(), refusal)
                    })
                })?;
                if let Outcome::Mismatch(beside) = compared {
                    let ParkedConversion {
                        problem,
                        origin,
                        frames,
                        ..
                    } = conversion;
                    // Two answers apart only because one would carry a binder out of its scope leave no choice between them for the reader to write.
                    if let Some(Beside::Escaping(escaping)) = beside {
                        let refusal =
                            self.standing_on(frames, |context| escaped(context, *escaping));
                        return Err(refusal.at_opt(origin.extent()));
                    }
                    // Named by its own occurrence: the sides may leave other metavariables open, an implicit the answers say nothing of among them. Read behind what was solved since the conversion parked, which may be what brought it in.
                    let [this, that] = [&problem.this, &problem.that]
                        .map(|side| zonk_solved_term_metas(self, side));
                    let origins = metavar_origins(&[&this, &that]);
                    let watched = watched(self, *id, origins.get(id).map(|(origin, _)| origin));

                    return Err(
                        Error::ambiguous_spines(watched, one.clone(), another.clone())
                            .at_opt(origin.extent()),
                    );
                }
            }
        }

        let mut held = BTreeSet::new();
        let mut left = Vec::new();
        for (conversion, solved) in &offers {
            // One another has answered in part is compared first as any pair is, by the retry that answer wakes.
            if solved
                .iter()
                .any(|(id, _)| self.metavar_solution(*id).is_some())
            {
                continue;
            }
            if let Some(decided) = self.spines_of(conversion, sought, Spines::Held)? {
                held.insert(conversion.at);
                left.push((*conversion, decided.left));
            }
        }
        self.drop_conversions(&held);
        // What a held conversion left undecided waits in its place, with the frames it holds.
        for (conversion, problems) in left {
            for problem in problems {
                self.repark(
                    ParkedWork::Conversion {
                        problem,
                        types: Rc::clone(&conversion.types),
                        site: conversion.site.clone(),
                    },
                    conversion.origin.clone(),
                    conversion.frames.clone(),
                );
            }
        }

        Ok(!held.is_empty())
    }

    /// [`hold_spines`] of a conversion a term awaits, standing on the frames it holds.
    fn spines_of(
        &mut self,
        conversion: &ParkedConversion,
        sought: Sought,
        reading: Spines,
    ) -> Result<Option<HeldConversion>, Error> {
        let ParkedConversion {
            problem, frames, ..
        } = conversion;
        self.standing_on(frames, |context| {
            hold_spines(context, problem, sought, reading).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::convert_exhausted(problem.this.clone(), problem.that.clone(), refusal)
                })
            })
        })
    }

    /// Check the lambda of `choice`, parked on a bare metavariable, at the type its annotations state, and hold that type to the metavariable: a domain left open stands as a metavariable named after its binder, and the body states the codomain ([`elaborate_func_settle`]). Only an expectation can supply a hidden binder, and this is where none is coming: a function type with hidden binders handed to the lambda afterwards is refused, as it is for a lambda bound with no call around it.
    fn settle(&mut self, func: &Func<Lowered>, choice: &ParkedChoice) -> Result<(), Error> {
        // Out of the store while it is checked, as a literal is while it is shaped.
        let Some(parked) = self.take_checking(choice.placeholder) else {
            return Ok(());
        };
        let question = self.retried(&parked.work);
        self.retrying(question, parked.flow, |context| {
            // The check that waited, judged as the term's completion settles it, as a retry judges one through `elaborate`.
            let typing = context.open_typing(&choice.written, Some(&choice.expected.type_));
            let settled = settled(context, func, choice);
            if let Some(typing) = typing {
                context.close_typing(typing, &settled);
            }

            settled.map(|_| ())
        })
    }

    /// Give the bare metavariable `metavar`, as the check's type came to it, the shape of the tuple literal that waits on it: a non-dependent product of one open type a field, labelled as the literal is.
    ///
    /// The literal is checked at the product first, and each field that says what it is of itself is read in its turn ([`Context::structure`]), and only then is the product held to `metavar`: a product is a proposition where every field is one, which the fields alone say, so held to `metavar` unread it would be sized as a type's whatever it came to hold. Every other literal that waits on `metavar` is checked at the product by the wake, each filling what the other left open.
    ///
    /// A part is a type left to inference, at a sort of its own: a proposition's where `metavar`'s own sort is one, every field of a record of propositions being one, and its quality open otherwise. Its level is bounded by the field it is given and by the product it stands in, as a field's is where a product is synthesized from its fields.
    fn shape(
        &mut self,
        metavar: &Metavar,
        literal: TupleLiteral,
        choice: &ParkedChoice,
    ) -> Result<(), Error> {
        let TupleLiteral { fields, names } = literal;
        // Out of the store while it is checked, so a wake its own fields set off cannot run it a second time.
        let Some(parked) = self.take_checking(choice.placeholder) else {
            return Ok(());
        };
        let question = self.retried(&parked.work);
        self.retrying(question, parked.flow, |context| {
            let sort = context
                .metavar_type_at(metavar)
                .expect("a metavariable waited on has a birth record");

            let (product, parts, checked, declared) =
                context.standing_on(&choice.frames, |context| {
                    let declared = match &*reduce_with(context, &sort)? {
                        Subterm::Sort(Sort { quality, .. }) => {
                            Some(context.universes().quality(*quality))
                        }
                        _ => None,
                    };
                    let mut typed = Vec::with_capacity(fields.len());
                    let mut parts = Vec::with_capacity(fields.len());
                    for position in 0..fields.len() {
                        let part = match declared {
                            Some(Quality::Prop) => context.universes_mut().fresh_prop_sort(),
                            _ => context.universes_mut().fresh_sort(),
                        };
                        let (part, hole) = context.fresh_hole(part, choice.written.extent());
                        parts.push(part);
                        // `names` is empty for a tuple written with no label, so the label is read by position.
                        let name = names.get(position).and_then(|name| name.as_deref());
                        typed.push((context.fresh(name), hole));
                    }
                    let product = Term::tuple_type(typed);
                    let checked = check(context, &choice.written, product.clone())?;

                    Ok::<_, Error>((product, parts, checked, declared))
                })?;
            context.fill_placeholder(choice.placeholder, checked);

            for part in parts {
                context.structure(part)?;
            }

            expect_choice(context, choice, &product)?;
            // Where the metavariable was declared a type, the product is read again once the item has settled its fields ([`Context::hold_shapes`]). Where its sort was left to inference there is nothing declared to hold it to.
            if declared == Some(Quality::Type) {
                context.note_shaped(ShapedLiteral {
                    choice: choice.clone(),
                    metavar: metavar.clone(),
                });
            }

            Ok(())
        })
    }

    /// Read the form parked on the bare metavariable `id`, a part of a shape, where it says what it is of itself, with nothing beside it to wait for: a literal takes its shape, and a lambda whose every domain is annotated the type its annotations and body state. Any other form is left parked, a lambda with a domain left open among them, which a literal beside it may give.
    fn structure(&mut self, id: MetavarId) -> Result<(), Error> {
        let Some((metavar, inner)) = self.choice_waiting_on(id) else {
            return Ok(());
        };

        match inner.waiting() {
            Some(Waiting::Shape(tuple)) => self.shape(&metavar, tuple, &inner),
            Some(Waiting::Lambda(func)) if annotated(self, func) => self.settle(func, &inner),
            _ => Ok(()),
        }
    }

    /// Hold each product a literal shaped, at a metavariable declared a `Type`, to that sort, now that the item has settled what the product's fields are. A product is sized where it is held to its metavariable, and a field still open there — a lambda, typed after it — is read as a type's whatever it comes to hold, so a record of propositions where a `Type` is declared would be the certifier's to refuse. It is refused here, as it is where every field is read before the product is held.
    fn hold_shapes(&mut self) -> Result<(), Error> {
        for ShapedLiteral { choice, metavar } in self.take_shaped() {
            if self.metavar_solution(metavar.id).is_none() {
                continue;
            }
            let declared = self
                .metavar_type_at(&metavar)
                .expect("a solved metavariable has a birth record");
            let refused = self.standing_on(&choice.frames, |context| {
                // The metavariable's solution where the literal stands. The check's type as written may be another term that reduces to the metavariable, an alias applied to it, which reads as that term and never as the product.
                let product =
                    zonk_solved_term_metas(context, &Term::from(Subterm::Metavar(metavar.clone())));
                if quality_of(context, &product)? != Some(Quality::Prop) {
                    return Ok(None);
                }

                Ok::<_, Error>(Some(
                    match &metavar.origin {
                        MetavarOrigin::Implicit(site) => {
                            let slot = slot_of(context, site);
                            pending(context, [&product], move |reporting, [product]| {
                                Error::implicit_at_other_sort(
                                    slot,
                                    resolved_for_display(reporting, &product),
                                    true,
                                )
                            })
                        }
                        _ => {
                            let sort = sort_term(context, &product)?;
                            mismatch(context, &choice.written, None, &sort, &declared, None)
                        }
                    }
                    // Placed inside the stand, as a choice's own refusal is ([`expect_choice`]): the reader stands where the literal does.
                    .at_opt(choice.written.extent())
                    .in_scope(context.reader_scope()),
                ))
            })?;
            if let Some(error) = refused {
                return Err(error);
            }
        }

        Ok(())
    }

    /// Retry every currently parked problem once without requiring the store to become empty, and take the choices no term awaits any more, as a term's completion takes its own ([`Context::complete`]): the item is the outermost term. Declaration finalization uses this to settle work that is already decidable before closing universe metas, while witness goals that genuinely depend on a later declaration remain parked. The choices are taken here and not left to the drain, since two of them mint levels, which are the declaration's only while its own are open: nothing closes a level minted past that.
    pub fn sweep_parked(&mut self) -> Result<(), Error> {
        let parked = self.take_parked();
        for goal in parked {
            retry_one(self, goal)?;
        }

        self.complete(None)
    }

    /// Answer each of `slots`, `use` slots `term` awaits, whose goal resolution can decide ([`answer_witness`]), in one pass and before anything they woke is retried: two slots a parked conversion holds together are each resolution's to name, at an instance of its own, where a retry between them would hand the second the first's answer, and which of the two resolution named would follow the order they were parked in. Every goal is asked again each time, since one whose key was flex may have come to a head with a choice taken since. Answers whether a slot was solved.
    fn answer_witnesses(
        &mut self,
        term: Option<AwaitId>,
        slots: Vec<MetavarId>,
    ) -> Result<bool, Error> {
        let mut answered = false;
        for slot in slots {
            let Some(ParkedProblem {
                work:
                    ParkedWork::Witness {
                        slot,
                        goal,
                        provenance,
                        ..
                    },
                origin,
                frames,
                ..
            }) = self.take_witness(slot)
            else {
                continue;
            };
            let (written, held) = (origin.clone(), frames.clone());
            answer_witness(self, slot, goal, provenance, origin, frames).map_err(
                |error| match term {
                    // What parked the goal is the argument the slot serves, where it serves one, and a missing witness alone is told there, which says so itself. Any other refusal is the call's, which the walk out of the term that awaited the slot places, as it does where the goal is answered on the spot.
                    Some(_) => read_where_it_waited(self, error, &held),
                    None => told_where_it_waited(self, error, &written, &held),
                },
            )?;
            answered |= self.metavar_solution(slot).is_some();
        }

        Ok(answered)
    }

    /// Take the monad an embedding embeds into for the one it embeds from ([`OpenEmbedding::name_source`]), in every goal that waits for its source alone, and answer whether one was. `taken` holds the slot of each goal it was taken in, so one that waits for something else as well is asked once.
    ///
    /// **A goal waits alone** where no other contends with it ([`OpenEmbedding::contends`]) and no check still to be read may name what it would settle ([`OpenEmbedding::may_be_named_by`]). A `!` region whose own monad is open is such a check: a use inside it decides as one outside it does, whichever is read first.
    ///
    /// **One round names them all, and nothing they wake is read before it ends**, so the order they were written in decides nothing: which goals wait alone follows from what waits, two that do share nothing either would settle, and the next round begins from what all of them left.
    ///
    /// Asked of the drain alone, where the item is read whole: taken as a term completes, it would decide for `let a = through(Monad/pure(1));` what a use of `a` below it names.
    fn name_source(&mut self, taken: &mut BTreeSet<MetavarId>) -> Result<bool, Error> {
        let mut open = Vec::new();
        for slot in self.witnesses_awaited_by(None) {
            let Some(ParkedProblem {
                work:
                    ParkedWork::Witness {
                        slot,
                        goal,
                        provenance,
                        ahead,
                    },
                origin,
                frames,
                ..
            }) = self.take_witness(slot)
            else {
                continue;
            };
            let embedding =
                self.standing_on(&frames, |context| OpenEmbedding::of(context, &goal))?;
            open.extend(
                embedding.map(|embedding| (slot, embedding, origin.clone(), frames.clone())),
            );
            self.repark(
                ParkedWork::Witness {
                    slot,
                    goal,
                    provenance,
                    ahead,
                },
                origin,
                frames,
            );
        }

        let unread = self.uses_to_be_read();
        let mut named = false;
        for (slot, embedding, origin, frames) in &open {
            let alone = !open.iter().any(|(_, other, ..)| embedding.contends(other))
                && !unread
                    .iter()
                    .any(|(waits, uses)| embedding.may_be_named_by(waits, uses));
            if !alone || taken.contains(slot) {
                continue;
            }
            if self.standing_on(frames, |context| embedding.name_source(context, origin))? {
                taken.insert(*slot);
                named = true;
            }
        }

        Ok(named)
    }

    /// What each check that waits is waiting for, beside what its term uses that is open still: every metavariable in the type of a local the term names. The term has not been read, so what it says of them is not known.
    fn uses_to_be_read(&mut self) -> Vec<(BTreeSet<MetavarId>, BTreeSet<MetavarId>)> {
        self.waiting_checks()
            .into_iter()
            .map(|(term, frames, watching)| {
                self.standing_on(&frames, |context| {
                    let named = term
                        .mentions()
                        .locals()
                        .filter_map(|name| context.assumption(name))
                        .flat_map(Term::metavars)
                        .collect::<Vec<_>>();

                    (
                        context.unsolved_among(watching),
                        context.unsolved_among(named),
                    )
                })
            })
            .collect()
    }

    /// Drain the parked store ([`Context::drain_store`]), then hold each product a literal shaped to the sort its metavariable was declared at ([`Context::hold_shapes`]), and refuse a record held to a type whose fields all came to propositions ([`UniverseSolver::propositions_held_to_a_type`](crate::UniverseSolver::propositions_held_to_a_type)). Run after each top-level item and after the entrypoint body, so an unresolvable constraint is attributed to the definition that produced it and held frames do not pile up.
    pub(crate) fn drain_parked(&mut self) -> Result<(), Error> {
        self.drain_store()?;
        self.hold_shapes()?;

        // Told after the shapes, whose report says the slot and the type.
        match self.universes().propositions_held_to_a_type() {
            Some(site) => Err(Error::record_of_propositions().at_opt(site)),
            None => Ok(()),
        }
    }

    /// Seek the proof of each omitted slot whose sort was open where it was made ([`UnsortedSlot`]) and has come to a proposition's, as one that was a bound from the start is sought ([`retry_discharge`]), and answer whether any was. One whose sort is open still is asked again at the next round, and one that is a value is unification's, as it was.
    fn seek_unsorted(&mut self) -> Result<bool, Error> {
        let mut sought = false;
        for unsorted in self.take_unsorted() {
            if self.metavar_solution(unsorted.slot).is_some() {
                continue;
            }
            let frames = self
                .metavar_entry(unsorted.slot)
                .map(|entry| entry.frames().clone())
                .expect("an omitted slot has a birth record");
            let quality =
                self.standing_on(&frames, |context| quality_of(context, &unsorted.type_))?;
            match quality {
                Some(Quality::Prop) => {
                    let UnsortedSlot {
                        slot,
                        type_,
                        origin,
                    } = unsorted;
                    self.note_proposition(slot);
                    retry_discharge(self, slot, type_, BoundAt::Argument, origin, frames)?;
                    sought = true;
                }
                Some(Quality::Meta(_)) => self.note_unsorted(unsorted),
                Some(Quality::Type | Quality::Param(_)) | None => {}
            }
        }

        Ok(sought)
    }

    /// Retry everything parked to a fixpoint, taking what no term awaited as a term's completion takes its own and then the source of an embedding nothing named ([`Context::name_source`]), then a function over types whose goal nothing completed ([`Sought::Guess`]), and report any survivor as a mismatch at its origin.
    fn drain_store(&mut self) -> Result<(), Error> {
        profile!("typing::drain_store");
        let mut taken = BTreeSet::new();
        loop {
            self.retry_parked()?;
            // Each slot is sought once, so this ends.
            if self.seek_unsorted()? {
                continue;
            }

            let remaining = self.take_parked();
            if remaining.is_empty() {
                return Ok(());
            }

            // Final sweep: attempt everything once more — a goal parked after the last solution landed has never been retried.
            let before = remaining.len();
            for parked in remaining {
                retry_one(self, parked)?;
            }

            // No progress in a full sweep: the rest can never resolve. A conversion held up by written goals alone is not an error but the goals' own report — the batch at module end names each `?`, and this obligation goes with it as what the hole must make true; the program never compiles with a goal in it, so the dropped constraint is never unchecked. Anything else reports the first survivor at its origin.
            if self.parked_len() >= before && !self.has_newly_solved() {
                // What no term awaits is the item's to answer, by the ranks a term completes by ([`Context::complete`]), before anything is reported.
                if self.take_choice(None, &mut taken)?
                    || self.name_source(&mut taken)?
                    || self.hold_awaited_spines(None, Sought::Guess)?
                {
                    continue;
                }

                let survivors = self.take_parked();
                // Which report the survivors get is a report's own question, asked on a budget of its own: one that ran out may have hidden a better one, which the report told in its place says ([`Error::ran_out`]).
                let (unread, unread_ran_out) = self.aside_whole(|context| {
                    let unread = match waits_on_a_refused_witness(context, &survivors) {
                        true => Err(Error::Poisoned),
                        false => unread_arguments(context, &survivors),
                    };

                    (unread, context.is_spent())
                });
                let mut unread = unread?;
                let held = held_to_a_domain(self, &survivors);
                let (mut escape, escape_ran_out) = escape_told(self, &survivors, &held);
                let told = |error: Error, ran_out: bool| match ran_out {
                    true => error.ran_out(),
                    false => error,
                };
                for parked in survivors {
                    let ParkedProblem {
                        work,
                        origin: parked_origin,
                        frames,
                        watching,
                        ..
                    } = parked;
                    if let ParkedWork::Conversion { problem: goal, .. } = &work
                        && let Some(goals) = blocked_on_written_goals(self, &watching, goal)
                    {
                        let (this, that) = obligation_shown(self, &goal.this, &goal.that);
                        self.note_goal_obligation(goals, this, that);
                        continue;
                    }
                    // A conversion or a witness goal held up by a lambda's parameter nothing typed is that parameter's report: the domain stays unsolved, so the program is refused at the binder, by name, and what is surrendered here is never unchecked.
                    let waits = waited_on(self, &watching, &work);
                    if waits.keys().any(|id| held.contains(id)) {
                        continue;
                    }
                    // One that waits on an argument a survivor gives a type for, which the argument is not read off, is that argument's report, whichever of the two the drain meets first.
                    if let Some(at) = unread
                        .iter()
                        .position(|(id, _)| waits.contains_key(id) || watching.contains(id))
                    {
                        return Err(unread.swap_remove(at).1);
                    }
                    if let Some(escape) = escape.take() {
                        return Err(told(escape, unread_ran_out));
                    }
                    let refused = match work {
                        ParkedWork::Conversion {
                            problem: goal,
                            site,
                            ..
                        } => {
                            // A conversion stuck between two witness holes reads as a bare metavariable mismatch; name the unresolved witness it actually is instead.
                            match self
                                .witness_hole(&goal.this)
                                .or_else(|| self.witness_hole(&goal.that))
                            {
                                Some((origin, witness_goal)) => no_witness_error(
                                    self,
                                    &witness_goal,
                                    &origin,
                                    parked_origin.extent().as_ref(),
                                ),
                                // A watched blocker that is itself blocked names a goal that merely waited. Follow the chain to what nothing was ever going to solve and report *that* instead.
                                None if let Some(error) =
                                    root_blocker_error(self, &watching, parked_origin.extent()) =>
                                {
                                    error
                                }
                                // A survivor of the drain is postponed, not rigidly mismatched — the retry's own Mismatch arm reports rigid disagreements. Say so, naming the blockers it watched: a rigid mismatch means the program is wrong, a postponement means inference never gained the structure to decide.
                                None => {
                                    let blockers =
                                        watched_blockers(self, &watching, &goal.this, &goal.that);
                                    let refined = frames.refined();
                                    let written = parked_origin.clone();
                                    let stood_on = frames.clone();
                                    pending(
                                        self,
                                        [&goal.this, &goal.that],
                                        move |reporting, [this, that]| {
                                            // An action whose monad nothing named is told the premise that names it, since no hole of the lift around it is its reader's to write.
                                            if let Some(told) =
                                                unnamed_monad(reporting, &written, &that, &stood_on)
                                            {
                                                return told;
                                            }

                                            Error::postponed_conversion(
                                                resolved_for_display(reporting, &this),
                                                resolved_for_display(reporting, &that),
                                                blockers,
                                                refined,
                                            )
                                        },
                                    )
                                    .checked_as(site.as_ref())
                                }
                            }
                        }
                        ParkedWork::Checking { term, expected, .. } => match &*term {
                            // A parked bang is a region that never named its monad; report it as that, not as a generic stalled check.
                            Node::Transient(Transient::Bang(_)) => {
                                Error::bang_region_undetermined()
                            }
                            _ => {
                                let blockers = watched_blockers(
                                    self,
                                    &watching,
                                    &expected.type_,
                                    &expected.type_,
                                );
                                pending(self, [&expected.type_], move |reporting, [type_]| {
                                    Error::postponed_check(
                                        resolved_for_display(reporting, &type_),
                                        blockers,
                                    )
                                })
                                .checked_as(expected.site.as_ref())
                            }
                        },
                        ParkedWork::Witness {
                            goal, provenance, ..
                        } => no_witness_error(
                            self,
                            &goal,
                            &provenance,
                            parked_origin.extent().as_ref(),
                        ),
                        // A bound that never came to truth is its hole's to report: zonk names the binder and the bound, which is the report such a hole gets whether or not it was ever parked.
                        ParkedWork::Discharge { .. } => continue,
                    };
                    let refused = told(refused, unread_ran_out || escape_ran_out);
                    return Err(told_where_it_waited(self, refused, &parked_origin, &frames));
                }
                return Ok(());
            }
        }
    }
}

/// The first of the conversions `survivors` that a solution carrying a binder out of its scope left undecided, told as that ([`escape_of`]), whichever survivor the drain meets first: a dictionary or a type beside it waits on what it would have solved. A conversion written goals hold up is theirs to report, and one held up by a lambda's parameter nothing typed is that parameter's, `held` being what those wait on ([`held_to_a_domain`]).
///
/// Asked on an allowance of its own ([`ESCAPE_ALLOWANCE`]): a report that spent the declaration's budget asking would tell a spent budget in place of what is wrong. A question that runs out, or that reduction refuses, tells nothing, and what survived is told as undecided, which it is; whether one ran out is answered beside it, for that report to say.
fn escape_told(
    context: &mut Context,
    survivors: &[ParkedProblem],
    held: &BTreeSet<MetavarId>,
) -> (Option<Error>, bool) {
    context.aside(ESCAPE_ALLOWANCE, |context| {
        let escape = survivors.iter().find_map(|parked| {
            let ParkedWork::Conversion { problem, .. } = &parked.work else {
                return None;
            };
            let waits = waited_on(context, &parked.watching, &parked.work);
            if waits.keys().any(|id| held.contains(id))
                || blocked_on_written_goals(context, &parked.watching, problem).is_some()
            {
                return None;
            }
            let told = context.standing_on(&parked.frames, |context| {
                let escaping = escape_of(context, problem).ok().flatten()?;

                Some(escaped(context, escaping))
            })?;

            Some(told_where_it_waited(
                context,
                told,
                &parked.origin,
                &parked.frames,
            ))
        });

        (escape, context.is_spent())
    })
}

/// The written goals a surviving conversion is held up by, when they are all that holds it up: every still-unsolved watched metavariable occurs in the goal with `Goal` provenance. `None` when any blocker is anything else — an uninferred implicit, a witness, a hole no occurrence names — or when nothing is watched at all, since a conversion nothing could wake is not the goals' to carry.
fn blocked_on_written_goals(
    context: &Context,
    watching: &BTreeSet<MetavarId>,
    goal: &Problem,
) -> Option<BTreeSet<MetavarId>> {
    let origins = metavar_origins(&[&goal.this, &goal.that]);
    let unsolved: BTreeSet<MetavarId> = watching
        .iter()
        .copied()
        .filter(|id| context.metavar_solution(*id).is_none())
        .collect();
    if unsolved.is_empty() {
        return None;
    }
    unsolved
        .iter()
        .all(|id| matches!(origins.get(id), Some((MetavarOrigin::Goal, _))))
        .then_some(unsolved)
}

/// What a surviving conversion or witness goal waits on: the metavariables it watched that are still unsolved and those standing unsolved in it behind the solutions landed since, each with whether it stands there as a lambda's domain ([`MetavarOrigin::Domain`]).
fn waited_on(
    context: &Context,
    watching: &BTreeSet<MetavarId>,
    work: &ParkedWork,
) -> BTreeMap<MetavarId, bool> {
    let waited = match work {
        ParkedWork::Conversion { problem: goal, .. } => vec![&goal.this, &goal.that],
        ParkedWork::Witness { goal, .. } => vec![goal],
        _ => return BTreeMap::new(),
    };
    let waited = waited
        .into_iter()
        .map(|term| zonk_solved_term_metas(context, term))
        .collect::<Vec<_>>();
    let origins = metavar_origins(&waited.iter().collect::<Vec<_>>());

    watching
        .iter()
        .chain(origins.keys())
        .filter(|id| context.metavar_solution(**id).is_none())
        .map(|id| {
            let domain = matches!(origins.get(id), Some((MetavarOrigin::Domain(_), _)));
            (*id, domain)
        })
        .collect()
}

/// The metavariables the drain's survivors wait on that are held, through the survivors themselves, to a lambda's domain nothing has given. A survivor need not name the domain to wait for it: an operator's operand type is held to the parameter's by one parked conversion and to the body's by another, and which of the two the drain meets first is no fact about the program.
fn held_to_a_domain(context: &Context, survivors: &[ParkedProblem]) -> BTreeSet<MetavarId> {
    let waited = survivors
        .iter()
        .map(|parked| waited_on(context, &parked.watching, &parked.work))
        .collect::<Vec<_>>();
    let mut held = waited
        .iter()
        .flat_map(|ids| ids.iter().filter(|(_, domain)| **domain).map(|(id, _)| *id))
        .collect::<BTreeSet<_>>();
    loop {
        let before = held.len();
        for ids in &waited {
            if ids.keys().any(|id| held.contains(id)) {
                held.extend(ids.keys().copied());
            }
        }
        if held.len() == before {
            return held;
        }
    }
}

/// Whether a goal among `survivors` waits on a function over types that a refused witness would have stated, the function being keyed by the type another survivor gives it: `Monad(?M)` beside `?M(Nat)` given a `Back(Nat, Bool)`. What is left open is then that refusal's dependent, and says nothing, as a goal resolved at such a key does ([`Error::Poisoned`]). Where a type or a goal cannot be read, the survivors are reported as any others.
fn waits_on_a_refused_witness(context: &mut Context, survivors: &[ParkedProblem]) -> bool {
    let mut given = BTreeMap::new();
    for parked in survivors {
        let ParkedWork::Conversion { problem, .. } = &parked.work else {
            continue;
        };
        let sides = context.standing_on(&parked.frames, |context| {
            let this = reduce_with(context, &problem.this).ok()?;
            let that = reduce_with(context, &problem.that).ok()?;

            Some([(this.clone(), that.clone()), (that, this)])
        });
        for (applied, type_) in sides.into_iter().flatten() {
            if let Subterm::Apply(apply) = &*applied
                && let Subterm::Metavar(hole) = &*apply.head
                && let Some(head) = HeadKey::of_whnf(&type_)
            {
                given.entry(hole.id).or_insert(head);
            }
        }
    }

    survivors.iter().any(|parked| {
        let ParkedWork::Witness { goal, .. } = &parked.work else {
            return false;
        };

        context.standing_on(&parked.frames, |context| {
            answer_withheld(context, goal, &given).unwrap_or(false)
        })
    })
}

/// The reports of the implicit arguments that are functions of types and that a survivor gives a type for which they are not read off, each by its argument, in the survivors' order.
fn unread_arguments(
    context: &mut Context,
    survivors: &[ParkedProblem],
) -> Result<Vec<(MetavarId, Error)>, Error> {
    survivors
        .iter()
        .filter_map(|parked| {
            let (this, that, slot) = match &parked.work {
                ParkedWork::Conversion { problem, site, .. } => {
                    (problem.this.clone(), problem.that.clone(), site.clone())
                }
                // A numeral is of the type it would take where nothing said otherwise.
                ParkedWork::Checking { term, expected, .. } => match &**term {
                    Node::Transient(Transient::NumLit(literal)) => {
                        let default = match numeral_default(context, [literal]) {
                            Ok(default) => default,
                            Err(error) => return Some(Err(error)),
                        };
                        (default, expected.type_.clone(), expected.site.clone())
                    }
                    _ => return None,
                },
                ParkedWork::Witness { .. } | ParkedWork::Discharge { .. } => return None,
            };

            context.standing_on(&parked.frames, |context| {
                let (id, error) = unread(context, &this, &that, slot.as_ref(), survivors)?;
                let error = error
                    .at_opt(parked.origin.extent())
                    .in_scope(context.reader_scope());

                Some(Ok((id, error)))
            })
        })
        .collect()
}

/// The report of the implicit argument one of `this` and `that` applies, where the other is a type it is not read off ([`Unread`]), headed by the call whose slot `slot` the type was given to: that call's own argument may have been solved to another call's, which was given nothing. Nothing where neither side is such an application or the type fits, or where that cannot be told, and the pair is then reported as any other left open.
fn unread(
    context: &mut Context,
    this: &Term,
    that: &Term,
    slot: Option<&ArgumentSite>,
    survivors: &[ParkedProblem],
) -> Option<(MetavarId, Error)> {
    let this = reduce_with(context, &zonk_solved_term_metas(context, this)).ok()?;
    let that = reduce_with(context, &zonk_solved_term_metas(context, that)).ok()?;
    let (metavar, arity, wanted, given) =
        [(&this, &that), (&that, &this)]
            .into_iter()
            .find_map(|(wanted, given)| {
                let Subterm::Apply(apply) = &**wanted else {
                    return None;
                };
                let Subterm::Metavar(metavar) = &*apply.head else {
                    return None;
                };

                Some((metavar.clone(), apply.arguments.len(), wanted, given))
            })?;
    let MetavarOrigin::Implicit(site) = &metavar.origin else {
        return None;
    };
    if !given.is_type_former() {
        return None;
    }
    let arguments = match &**given {
        Subterm::InductType(family) => family.params.iter().chain(&family.indices).collect(),
        Subterm::StructType(structure) => structure.params.iter().collect(),
        Subterm::Intrinsic(
            Intrinsic::ListType(element) | Intrinsic::BoxType(element) | Intrinsic::IoType(element),
        ) => vec![element],
        _ => Vec::new(),
    };
    let type_ = context.metavar_type_at(&metavar)?;
    let count = arguments.len();
    let unfit = match count.checked_sub(arity) {
        Some(prefix) => Some(unfit_argument(context, &type_, &arguments[prefix..])?),
        None => None,
    };

    let member = slot.and_then(|slot| applied_member(context, slot));
    let slot = slot_of(context, member.as_ref().unwrap_or(site));
    let concept = survivors.iter().find_map(|parked| {
        let ParkedWork::Witness { goal, .. } = &parked.work else {
            return None;
        };
        let goal = zonk_solved_term_metas(context, goal);
        match &*goal {
            Subterm::StructType(concept) if metavar_origins(&[&goal]).contains_key(&metavar.id) => {
                Some(concept.name)
            }
            _ => None,
        }
    });
    let told = move |reporting: &mut Reporting, [type_, given, wanted]: [Term; 3], unfit| {
        let Subterm::Apply(wanted) = &*wanted else {
            unreachable!("an application of an unsolved metavariable is held as one");
        };
        let unread = Unread {
            given: Box::new(resolved_for_display(reporting, &given).into()),
            applied: wanted
                .params()
                .map(|argument| resolved_for_display(reporting, argument).into())
                .collect(),
            unfit,
            concept,
        };

        Error::unread_implicit(slot, resolved_for_display(reporting, &type_), unread)
    };
    let error = match &unfit {
        None => pending(context, [&type_, given, wanted], move |reporting, terms| {
            told(reporting, terms, Unfit::Short(count))
        }),
        Some((argument, domain)) => pending(
            context,
            [&type_, given, wanted, argument, domain],
            move |reporting, [type_, given, wanted, argument, domain]| {
                let unfit = Unfit::Argument {
                    argument: Box::new(resolved_for_display(reporting, &argument).into()),
                    domain: Box::new(resolved_for_display(reporting, &domain).into()),
                };
                told(reporting, [type_, given, wanted], unfit)
            },
        ),
    };

    Some((metavar.id, error))
}

/// The slot of the member a callee applies in the type of its slot `slot`, where the callee names it: `M`'s, of the first plain slot of `Monad/bind`, which takes an `M(A)`. Nothing where the slot's type is no such application, where the callee's type is not in hand, and where the callee answers a function, since a slot is counted within its own list.
fn applied_member(context: &mut Context, slot: &ArgumentSite) -> Option<ArgumentSite> {
    let type_ = match &slot.callee {
        CalleeId::Function(Mention::Declaration(name)) => context.declared_type(name)?.clone(),
        CalleeId::Method { concept, field } => {
            let method = Method {
                concept: *concept,
                field: field.clone(),
            };
            method_type(context, &method)?
        }
        _ => return None,
    };
    let Subterm::FuncType(function) = &*type_ else {
        return None;
    };
    if matches!(&**function.telescope.terminal(), Subterm::FuncType(_)) {
        return None;
    }

    let mut positions = SlotPositions::default();
    let mut members: Vec<(Free, ArgumentSite)> = Vec::new();
    let mut cursor = function.telescope.cursor();
    while let Some(Entry {
        mark, hint, domain, ..
    }) = cursor.entry()
    {
        let position = positions.next(mark);
        if position == slot.position && mark == slot.plicity {
            let Subterm::Apply(apply) = &*domain else {
                return None;
            };
            let Subterm::Var(var) = &*apply.head else {
                return None;
            };
            let head = var.as_free()?;

            return members
                .into_iter()
                .find(|(member, _)| member == head)
                .map(|(_, site)| site)
                .filter(|site| site.parameter.is_some());
        }
        let site = ArgumentSite {
            callee: slot.callee.clone(),
            parameter: hint.map(Symbol::new),
            plicity: mark,
            position,
        };
        let member = context.fresh(None);
        cursor.advance(Term::free_var(&member));
        members.push((member, site));
    }

    None
}

/// The first of `arguments` that is nothing the function `type_` types takes in its place, beside what it takes there: nothing where each may be, one whose check is not decided among them.
fn unfit_argument(
    context: &mut Context,
    type_: &Term,
    arguments: &[&Term],
) -> Option<(Term, Term)> {
    let type_ = reduce_with(context, type_).ok()?;
    let Subterm::FuncType(function) = &*type_ else {
        return None;
    };
    let mut cursor = function.telescope.cursor();
    for &argument in arguments {
        let domain = cursor.entry()?.domain;
        let checked = context.retracting(|context| {
            context.with_frame(|context| {
                context.with_oracle(|context| check(context, &embed(argument), domain.clone()))
            })
        });
        if let Err(error) = checked {
            let refused = error.refusal().is_none() && !error.is_undecided();
            return refused.then(|| (argument.clone(), domain));
        }
        cursor.advance(argument.clone());
    }

    None
}

/// Render what a surviving conversion goal waits on, the metavariables it watched that are still unsolved and those standing unsolved in its sides behind the solutions landed since, each by what it *is* — the implicit or witness argument it fills, the written goal it stands for — never by its id: an id is elaboration state the reader cannot decode, and two blockers rendering alike decides nothing, for the reason the printer's anonymous-metavariable axis gives. Insertion provenance rides the *occurrence*, not the birth entry, so both sides are scanned for the watched ids; a watched metavariable no occurrence names (solved away from the spelling, or watched through a spine) is one left to inference.
fn watched_blockers(
    context: &Context,
    watching: &BTreeSet<MetavarId>,
    this: &Term,
    that: &Term,
) -> Vec<Watched> {
    // Read behind what was solved since the conversion parked: a blocker a solution brought in stands in neither side as written.
    let (this, that) = (
        &zonk_solved_term_metas(context, this),
        &zonk_solved_term_metas(context, that),
    );
    let origins = metavar_origins(&[this, that]);
    watching
        .iter()
        .chain(origins.keys())
        .filter(|id| context.metavar_solution(**id).is_none())
        .collect::<BTreeSet<_>>()
        .into_iter()
        .map(|id| watched(context, *id, origins.get(id).map(|(origin, _)| origin)))
        .collect()
}

/// A metavariable by what it is, read off the provenance an occurrence of it carries: what a report names it by. One no occurrence names is told as one left to inference is (`left_to_inference`).
pub fn watched(context: &Context, id: MetavarId, origin: Option<&MetavarOrigin>) -> Watched {
    match origin {
        Some(MetavarOrigin::Implicit(site)) => {
            let bind = context.syntax().monad.bind;
            let sequenced = matches!(
                &site.callee,
                CalleeId::Method { concept, field }
                    if *concept == Global::Authored(bind.concept.authored()) && field == bind.field
            );
            Watched::Implicit {
                slot: slot_of(context, site),
                written: !sequenced,
            }
        }
        Some(MetavarOrigin::Witness(origin)) => Watched::Witness {
            callee: callee(context, &origin.func),
            role: origin.role.clone(),
        },
        Some(MetavarOrigin::Law(_)) => {
            Watched::Described("a law a derivation asks for".to_string())
        }
        // Named by the extent the goal was born with, never by an occurrence's: substituted into a declaration's type, the goal rides the extent of the binder it replaced, which would name the declaration rather than the `?`. Where that is in a file is the report's to say.
        Some(MetavarOrigin::Goal) => Watched::Goal(context.goal_extent(id).copied()),
        Some(MetavarOrigin::Domain(binder)) => Watched::Described(match binder {
            Some(binder) => format!("the type of the parameter `{binder}`"),
            None => "the type of a parameter".to_string(),
        }),
        Some(MetavarOrigin::Hole) | None => left_to_inference(context, id),
    }
}

/// The metavariable `id`, which fills no slot a program names, as a report tells one: by whether it stands for a type or a term, which its own type says. Its reader left it out, so there is no name of theirs to give it.
fn left_to_inference(context: &Context, id: MetavarId) -> Watched {
    let of_a_type = context
        .metavar_entry(id)
        .is_some_and(|entry| matches!(&**entry.result(), Subterm::Sort(_)));

    Watched::Described(
        match of_a_type {
            true => "a type left to inference",
            false => "a term left to inference",
        }
        .to_string(),
    )
}

/// The refusal of `value`, used as `used` says at the type `type_`, a weak-head reduct, where that type waits on a metavariable nothing has solved ([`stuck_on_metavar`]). `None` where it waits on none, and where it waits on a member of the recursion being elaborated, whose own report says so.
pub fn undetermined_type(
    context: &Context,
    value: &Term,
    type_: &Term,
    used: TypedUse,
) -> Option<Error> {
    if !stuck_on_metavar(context, type_)
        || type_.metavars().iter().any(|id| context.is_rec_slot(*id))
    {
        return None;
    }
    let named = match &**value {
        Subterm::Var(var) => var.as_free().copied().filter(Free::nameable),
        _ => None,
    };
    let subject = named.map(|name| match context.bound_by_a_pattern(&name) {
        true => UntypedName::Pattern(name),
        false => UntypedName::Binder(name),
    });
    let open = match blocker(type_).map(|leaf| &**leaf) {
        Some(Subterm::Metavar(Metavar { id, origin, .. })) => {
            Some(Box::new(watched(context, *id, Some(origin))))
        }
        _ => None,
    };

    Some(Error::UndeterminedType {
        used,
        subject,
        open,
    })
}

/// A metavariable's insertion provenance and the extent of the occurrence it was read off — what a report names a blocker by.
pub type Provenance = (MetavarOrigin, Option<Extent>);

/// Every metavariable occurrence across `terms` that carries an origin, by id, with the extent of its first occurrence.
///
/// Memoized on node identity: the hook only records an id's first occurrence, which a memoized walk still reaches first, and `convert`'s solver asks this of a candidate — a reduct, whose tree can be exponential in its depth — whenever it postpones one.
pub fn metavar_origins(terms: &[&Term]) -> BTreeMap<MetavarId, Provenance> {
    let origins: Rc<RefCell<BTreeMap<MetavarId, Provenance>>> =
        Rc::new(RefCell::new(BTreeMap::new()));
    for term in terms {
        let sink = Rc::clone(&origins);
        let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| {
            if let Subterm::Metavar(Metavar { id, origin, .. }) = &**term {
                sink.borrow_mut()
                    .entry(*id)
                    .or_insert_with(|| (origin.clone(), term.extent()));
            }
            None
        }));
        let _: Term = term.traverse(&mut visit);
    }
    Rc::try_unwrap(origins)
        .map(RefCell::into_inner)
        .unwrap_or_else(|shared| shared.borrow().clone())
}

/// The spines `id` occurs at in `term`, one per occurrence: what a restriction spells the embedding metavariable's entries through ([`Context::metavar_restriction`]).
pub fn metavar_spines(term: &Term, id: MetavarId) -> Vec<MetavarSpine> {
    let spines: Rc<RefCell<Vec<MetavarSpine>>> = Rc::new(RefCell::new(Vec::new()));
    let sink = Rc::clone(&spines);
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| {
        if let Subterm::Metavar(Metavar {
            id: occurring,
            spine,
            ..
        }) = &**term
            && *occurring == id
        {
            sink.borrow_mut().push(spine.clone());
        }
        None
    }));
    let _: Term = term.traverse(&mut visit);
    Rc::try_unwrap(spines)
        .map(RefCell::into_inner)
        .unwrap_or_else(|shared| shared.borrow().clone())
}

/// `term` with each label of a block read as the value `values` pairs it with, the last binding first since a value may name the bindings before its own. Captured and released, which reaches a metavariable's spine: what a block's end makes of whatever its type still names ([`Context::block_restriction`]).
pub fn read_by_value(term: Term, values: &[(Free, Term)]) -> Term {
    values.iter().rev().fold(term, |term, (label, value)| {
        match term.mentions_free(label) {
            true => term.capture(&[label]).instantiate(&[value]),
            false => term,
        }
    })
}

/// `term` with each name `values` pairs with a value read as that value wherever the term names it outside a metavariable's occurrence, which is kept as it stands: its spine is the renaming a restriction reads the occurrence through ([`Context::metavar_restriction`]), and a value written into it is no renaming. A value is inserted as it stands under whatever binders enclose the name, so it carries no loose index.
pub fn read_outside_spines(term: &Term, values: &[(Free, Term)]) -> Term {
    if values.is_empty() {
        return term.clone();
    }
    for (_, value) in values {
        assert!(
            value.closed(),
            "a value read for its name carries a loose index"
        );
    }

    // Sorted stably by name, so a name read twice finds its first value at the first place it sorts to, as a search in the given order would.
    let mut values = values.to_vec();
    values.sort_by_key(|(read, _)| *read);
    let names = Names::new(values.iter().map(|(read, _)| *read));
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| match &**term {
        Subterm::Metavar(_) => Some(term.clone()),
        Subterm::Var(var) => Some(
            var.as_free()
                .and_then(|name| {
                    let at = values.partition_point(|(read, _)| read < name);
                    values.get(at).filter(|(read, _)| read == name)
                })
                .map_or_else(|| term.clone(), |(_, value)| value.clone()),
        ),
        _ => match term.mentions_any(&names) {
            true => None,
            false => Some(term.clone()),
        },
    }));
    term.traverse(&mut visit)
}

/// The locals `term` names outside its metavariables' occurrences: those [`read_outside_spines`] reads, so a reader gathering values for it gathers none it would leave standing in a spine, which is as wide as the scope the occurrence was born in. Read off the term's free set where it holds no metavariable, and otherwise by a walk that visits each node once, passes over every occurrence and every subterm that names no local, and reads a subterm that holds no metavariable off its free set.
pub fn locals_outside_spines(term: &Term) -> BTreeSet<Free> {
    let locals = |term: &Term| term.mentions().locals().copied().collect::<Vec<_>>();
    if !term.has_metavar() {
        return locals(term).into_iter().collect();
    }
    let mut state = (HashSet::new(), BTreeSet::new());
    term.walk(
        &mut state,
        |(seen, found), node| {
            if !seen.insert(node.identity())
                || !node.has_local_free()
                || matches!(&**node, Subterm::Metavar(_))
            {
                return Enter::Skip(());
            }
            if !node.has_metavar() {
                found.extend(locals(node));
                return Enter::Skip(());
            }
            Enter::Descend
        },
        |_, _, _| (),
    );
    state.1
}

/// The lambda of `choice` checked at the type its annotations state and that type held to its expectation ([`Context::settle`]): the term rebuilt, its placeholder filled with it, and the type stated.
fn settled(
    context: &mut Context,
    func: &Func<Lowered>,
    choice: &ParkedChoice,
) -> Result<(Term, Term), Error> {
    let (rebuilt, stated) = context.standing_on(&choice.frames, |context| {
        elaborate_func_settle(context, func, &choice.written)
    })?;
    context.fill_placeholder(choice.placeholder, rebuilt.clone());
    expect_choice(context, choice, &stated)?;

    Ok((rebuilt, stated))
}

/// The type `inferred` of `choice`'s term held to what the choice expects of it, where the term stands ([`expect_as`]). A choice is settled as the item's choices drain, outside the walk that places a refusal at each term it unwinds through, so its refusal is placed here, at the term the choice was written as and with its reader standing where that term does: unplaced, it would be told at the declaration the term is written in.
fn expect_choice(
    context: &mut Context,
    choice: &ParkedChoice,
    inferred: &Term,
) -> Result<(), Error> {
    context.standing_on(&choice.frames, |context| {
        expect_as(context, &choice.written, inferred, &choice.expected).map_err(|error| {
            error
                .at_opt(choice.written.extent())
                .in_scope(context.reader_scope())
        })
    })
}

fn retry_one(context: &mut Context, parked: ParkedProblem) -> Result<(), Error> {
    let ParkedProblem {
        work,
        origin,
        frames,
        watching,
        flow,
        ..
    } = parked;

    let question = context.retried(&work);
    let (written, held) = (origin.clone(), frames.clone());
    context
        .retried_under(&watching, |context| {
            context.retrying(question, flow, |context| {
                retry_work(context, work, origin, frames)
            })
        })
        .map_err(|error| told_where_it_waited(context, error, &written, &held))
}

/// `error`, what refused a problem that waited, told where the problem stands: at `written`, the term that parked it, and to a reader standing in `frames`, which it parked in. What waited outlives the walk that places a refusal at each term it unwinds through and stands its reader there, so it is given both here, and one that says either already keeps it.
fn told_where_it_waited(
    context: &mut Context,
    error: Error,
    written: &Lowered,
    frames: &HeldFrames,
) -> Error {
    read_where_it_waited(context, error.at_opt(written.extent()), frames)
}

/// `error`, what refused a problem that waited, told to a reader standing in `frames`, which the problem parked in, and its place left to the walk it unwinds through.
fn read_where_it_waited(context: &mut Context, error: Error, frames: &HeldFrames) -> Error {
    let scope = context.standing_on(frames, |context| context.reader_scope());

    error.in_scope(scope)
}

/// Retry one problem's work standing on the frames it holds ([`retry_one`]).
fn retry_work(
    context: &mut Context,
    work: ParkedWork,
    origin: Lowered,
    frames: HeldFrames,
) -> Result<(), Error> {
    let (goal, types, site) = match work {
        ParkedWork::Conversion {
            problem,
            types,
            site,
        } => (problem, types, site),
        ParkedWork::Checking {
            term,
            expected,
            placeholder,
        } => return retry_checking(context, term, expected, placeholder, origin, frames),
        ParkedWork::Witness {
            slot,
            goal,
            provenance,
            ahead,
        } => {
            retry_witness(context, slot, goal, provenance, ahead, origin, frames);
            return Ok(());
        }
        ParkedWork::Discharge { slot, bound, at } => {
            return retry_discharge(context, slot, bound, at, origin, frames);
        }
    };

    enum Retry {
        Converts,
        Mismatch(Error),
        Blocked(Vec<Problem>),
    }

    let outcome = context.standing_on(&frames, |context| {
        Ok(
            match problem_outcome(context, goal.clone(), origin.extent(), site.as_ref())? {
                Outcome::Converts => Retry::Converts,
                // Held here, standing on the problem's frames: the sides are read through whatever solutions have landed, so the report names the actual disagreement rather than the metavariables it arrived wrapped in, and it is built standing on these frames where it is reported. A stranded `!` reaches its report through this arm — the region's own type only settles after the sequencing has parked — so the origin is what decides which message it gets.
                // Told of the two types the comparison began from, as one refused at once is.
                Outcome::Mismatch(beside) => {
                    Retry::Mismatch(mismatch_waited(context, &origin, &types, &goal, beside))
                }
                Outcome::Blocked(goals) => Retry::Blocked(goals),
            },
        )
    });

    let outcome = outcome.map_err(|error: ReduceError| {
        Error::from_reduce(error, |refusal| {
            Error::convert_exhausted(goal.this.clone(), goal.that.clone(), refusal)
        })
    })?;

    match outcome {
        Retry::Converts => Ok(()),
        Retry::Mismatch(error) => Err(error.checked_as(site.as_ref())),
        Retry::Blocked(goals) => {
            for goal in goals {
                context.repark(
                    ParkedWork::Conversion {
                        problem: goal,
                        types: Rc::clone(&types),
                        site: site.clone(),
                    },
                    origin.clone(),
                    frames.clone(),
                );
            }
            Ok(())
        }
    }
}

/// Retry a parked *checking problem*: standing on the frames it holds, the expected type either still reduces to a bare metavariable (re-park) or has gained structure — run the check for real and fill the placeholder with the rebuilt term. Errors propagate carrying the term's own extents.
///
/// The term is elaborated here for the first time, and no second: a term's lowering-minted holes are birthed where it is first elaborated, and an occurrence rebuilt by another run would drop their spines. So whatever runs a parked check holds it out of the store, and nothing but its check fills its placeholder ([`Context::fill_placeholder`]).
fn retry_checking(
    context: &mut Context,
    term: Lowered,
    expected: Expectation,
    placeholder: MetavarId,
    origin: Lowered,
    frames: HeldFrames,
) -> Result<(), Error> {
    let rebuilt = context.standing_on(&frames, |context| {
        // Re-park while the term is still blocked on its expected type's structure — the same predicate that parked it, with the result-directed refinements off: at retry there is no output turnaround left to wait for, so a codomain-only block checks eagerly.
        if blocked_on_metavar(context, &term, &expected.type_, &BTreeSet::new())? {
            return Ok(None);
        }

        let expected = expected.clone().read_now(&term);
        elaborate(context, &term, Mode::Check(expected)).map(|(rebuilt, _)| Some(rebuilt))
    })?;

    match rebuilt {
        Some(rebuilt) => context.fill_placeholder(placeholder, rebuilt),
        None => context.repark(
            ParkedWork::Checking {
                term,
                expected,
                placeholder,
            },
            origin,
            frames,
        ),
    }

    Ok(())
}

/// Register a counterfactual match-arm refinement of a scrutinee, so a context hypothesis whose type mentions it reduces at the arm's value. The frame holding the refinement is scoped to the arm, so the (counterfactual) assumption does not leak. Two keyings, by head shape:
///
/// - a `Var` reduces to the value (`refine`), and a local `let` is refined through its definition alone: the certifier reads a scrutinee by value, so the definition is what it matches on, and a name refined beside it could come to disagree with it;
/// - any other head — a stuck application like `classify(c)` / `Nat/in_range(...)`, or a projection, which a `Bool`/`Nat` match on a tuple field, a character's code or a string's bytes scrutinizes — is recorded in the term-keyed scrutinee store (`refine_scrutinee`) under its key, which reads the local definitions it names by value (`key_spelling`). An occurrence spelled otherwise is met at the entry's reduced spelling. Where an equation in force gives it that case already, or the case holds it, none is recorded (`Context::records_or_leaves`).
///
/// A scrutinee's *indices* are not refined here: an arm solves their equations with `curios_rules::solve_indices`, the certifier's own function, and records the variables it solves. Keying a non-variable index — a constructor, a stuck application — as an equation on the index itself would record the reverse of what the inverter pins, or a fact the certifier does not have.
///
/// Nothing is recorded under a spelling the recording rule refuses ([`Context::records_of`]), one that names neither a local nor a loop — judged on the scrutinee as the certifier spells it, its local definitions substituted and the variables the arms around it refined spelled as their values ([`Context::certifier_spelling`]), and again on each spelling the term-keyed store would hold: an equation one checker records and the other does not reads a dead arm two ways.
///
/// Both rest on one premise — the arm is reached only when the scrutinee *equals* the case's value — and every scrutinee has it, because a term of non-`Io` type denotes one value.
///
/// That is a typing fact, not an analysis, because every host operation returns `Io`. `Box/get(b)` denotes differently before and after a `Box/set`, and an equation for it would read one term as `true` in one arm and `false` in a nested one — an equation between two `Bool` literals, and from there a closed inhabitant of `False` — but it has type `Io(T)`, which is opaque and has no cases, so it cannot be a scrutinee at all. And no inhabitant of `(Bool) -> Bool` performs an effect, so `f(true)` fixes a value for every possible caller binding, a binder `f` included.
pub fn refine_head(context: &mut Context, head: &Term, value: &Term) -> Result<(), Error> {
    if !context.records_of(&context.certifier_spelling(head)) {
        return Ok(());
    }

    match &**head {
        Subterm::Var(var) => {
            if var.as_free().is_some() {
                refine_case(context, head, [value, value], &[])?;
            }
        }
        _ => {
            if !context.records_or_leaves(head, value) {
                return Ok(());
            }

            let mut spellings = scrutinee_spellings(context, head)?;
            spellings.retain(|(key, _)| context.records_of(key));
            context.refine_scrutinee_spellings(spellings, value);
        }
    }

    Ok(())
}

/// Refine a match's scrutinee to its case ([`refine_head`]) and the variables the case's index equations solve, as one solution: the local the scrutinee is, read through what a `let` stands for and what an arm around solved, is solved with them, to the case read through what they solve, and every equation in force is restated once ([`Context::solve`]), as the certifier restates it. A scrutinee that is no local is assumed first, so the solution restates its equation with the others.
///
/// **A variable is solved once.** One an arm around solved to a constructor or a literal is that value here, as it is to the certifier, so a second match on it solves nothing and re-types nothing: an arm at another case than the value's, which no value takes, is checked in the scope it stands in, wherever a local was bound and whichever way its type names the variable.
///
/// **What a local's type says of the scrutinee is read as `read_as`**, the case itself but where that is at another type than the scrutinee was declared at ([`enter_induct_case`]).
pub fn refine_case(
    context: &mut Context,
    head: &Term,
    [value, read_as]: [&Term; 2],
    solutions: &[(Free, Term)],
) -> Result<(), Error> {
    let [case, read_as] = [value, read_as].map(|term| term.substitute(solutions));
    let mut refined = solutions.to_vec();
    let mut moving = solutions.to_vec();
    // A `let` and a variable an arm around this one solved are not solved here, each being read through what it already stands for.
    let scrutinee = matched_on(context, head);
    match solved_local(context, &scrutinee) {
        Some(name) => {
            // The scrutinee's own name, where that is one an arm around solved to the variable solved here, moves with it.
            moving.extend(scrutinee_solution(&*context, head, &read_as));
            refined.push((name, case));
            if !moving.iter().any(|(moved, _)| *moved == name) {
                moving.push((name, read_as));
            }
        }
        None => refine_head(context, &scrutinee, value)?,
    }
    context.solve(&refined, &moving);

    Ok(())
}

/// What the certifier, which reads a match's scrutinee by value, matches on in place of `scrutinee`: a local read through a `let` to what it stands for, and through a variable an arm around solved to its solution. Asked before an arm records its case, past which the local reads as that.
pub fn matched_on(context: &Context, scrutinee: &Term) -> Term {
    let mut matched = scrutinee.clone();
    while let Subterm::Var(var) = &*matched
        && let Some(name) = var.as_free()
        && let Some(read) = context
            .definition_body(name)
            .or_else(|| context.refinement_of(name))
            .cloned()
    {
        matched = read;
    }

    matched
}

/// The local `scrutinee` is, where its case is recorded ([`Context::records_of`]).
fn solved_local(context: &Context, scrutinee: &Term) -> Option<Free> {
    match &**scrutinee {
        Subterm::Var(var) if context.records_of(&context.certifier_spelling(scrutinee)) => {
            var.as_free().copied()
        }
        _ => None,
    }
}

/// The most-general solution of a case's index equations, `actuals ~ targets` over the case's `binders` and the outer variables, read at the family's index telescope `indices`, each side as the certifier is handed it ([`Context::certifier_spelling`]). A variable an arm in force refined is spelled as its value there, so the outer variables are the same locals to both checkers and none is one an arm already solved, and the occurs check reads what the elaborator's store would read back.
///
/// **Asked before the scrutinee is recorded as its case** ([`refine_head`]), as the certifier solves a case before it assumes the case's value. The occurs check follows every equation in force, and the scrutinee's own leads from each local the scrutinee names to the case's binders: recorded first, `f(n)` standing for `refl(z)` leads from `n` to `z`, and `z` is not solved to the `g(n)` its index says it is.
pub fn solve_case_indices(
    context: &mut Context,
    indices: &Telescope<()>,
    actuals: &[Term],
    targets: &[Term],
    binders: &[Free],
) -> Result<Invert, Error> {
    let spelled = |terms: &[Term]| {
        terms
            .iter()
            .map(|term| context.certifier_spelling(term))
            .collect::<Vec<_>>()
    };
    let (actuals, targets) = (spelled(actuals), spelled(targets));

    solve_indices(context, indices, &actuals, &targets, binders)
}

/// The family a match's scrutinee is a value of, as an inductive arm is entered at (`enter_induct_case`): its name, its instance, its parameters and its actual indices.
pub struct InductCase<'a> {
    pub name: &'a Global,
    pub universes: &'a Universes,
    pub params: &'a [Term],
    pub actual_indices: &'a [Term],
    /// The name bound above the match that keeps the type the scrutinee was declared at, where one is.
    pub kept: Option<&'a Term>,
}

impl InductCase<'_> {
    /// The family's index telescope at its parameters and universes: what a case's index equations are read at ([`solve_case_indices`]).
    fn indices(&self, context: &Context) -> Result<Telescope<()>, Error> {
        context
            .induct_facet(self.name, self.universes, |at| at.indices_at(self.params))
            .expect("a case's family is registered")
            .map_err(Error::from)
    }
}

/// Enter the arm at `value` of a match on `head`, a value of a type of the language's own, in the frame being elaborated: the frame is told what arm it is ([`Context::open_arm`]), and the scrutinee is refined to the case with the locals its solution re-types ([`refine_case`]). An arm on a variable an arm around it already solved refines and re-types by what the variable was solved to, which is nothing where that is a constructor or a literal. Elaboration enters an arm by this, and so does the writer of a report.
///
/// The local the certifier matches on is typed as its case is, as [`enter_induct_case`] states.
pub fn enter_value_case(context: &mut Context, head: &Term, value: &Term) -> Result<(), Error> {
    let settled = match matched_local(context, head) {
        Some((name, declared)) if context.of_the_scope(&declared) => {
            Some((name, reduce_with(context, &declared)?)).filter(|(_, type_)| *type_ != declared)
        }
        _ => None,
    };
    context.open_arm(head, value);
    refine_case(context, head, [value, value], &[])?;
    if let Some((name, type_)) = settled {
        context.assume(&name, &type_);
    }

    Ok(())
}

/// The local the certifier matches on for `scrutinee` ([`matched_on`]), with the type it stands at.
fn matched_local(context: &Context, scrutinee: &Term) -> Option<(Free, Term)> {
    match &*matched_on(context, scrutinee) {
        Subterm::Var(var) => {
            let name = *var.as_free()?;
            let type_ = context.assumption(&name)?.clone();

            Some((name, type_))
        }
        _ => None,
    }
}

/// What an inductive arm assumes of its scrutinee ([`enter_induct_case`]).
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum ScrutineeCase {
    /// That it is the case, and of the case's type: a match's own scrutinee.
    Whole,
    /// That it is the case, its declared type kept: an equation a report writes a match on where elaboration wrote a function of it ([`Func::kept_side`]), whose arm is typed over the function's parameter and leaves the equation as it was declared.
    Value,
    /// Nothing of it: the parameter of such a function, which nothing an arm is written with names and its scope does not hold, or a scrutinee read to be at another case.
    Unbound,
}

/// What entering an inductive arm answers ([`enter_induct_case`]).
pub struct EnteredCase {
    /// The type of the case's value: the family at the case's targets.
    pub type_: Term,
    /// What a type formed over the scrutinee where the match stands says in its place: the case, or the name that keeps the scrutinee's own type, where the case is at another.
    pub read_as: Term,
    /// What the index equations hold each variable to.
    pub solutions: Vec<(Free, Term)>,
    /// The side each was read off, in their order, as its index was written ([`Solved::written`]).
    pub written: Vec<Term>,
    /// Whether the index equations clash, so that no value takes the arm.
    pub clash: bool,
}

/// Enter the arm at `value` of a match on `head`, a value of `family`, in the frame being elaborated: each binder of `labels` entered at its type in `payload` under its mark, the index equations solved, and the scrutinee held to the case as `assumed` says. Elaboration enters an arm by this, and so does the writer of a report, so the two read one scope. It touches the context and builds nothing.
///
/// The index equations are the most-general solution of the actual indices against the case's targets over the arm's binders and the outer variables, by the certifier's own function ([`solve_case_indices`]), asked before the scrutinee is recorded as its case. A definite clash solves nothing. Refinements never justify the typing, which is the goal at the case: they are convertibility aids, so the body's occurrences of a solved variable reduce at the arm's indices.
///
/// The local the certifier matches on ([`matched_on`]) is typed as its case is, at the case's targets under the solution, which is the type the certifier binds it at. A name that stands for it, a `let`'s or one an arm around solved to it, keeps the type it was declared at in both checkers. An index equation the unifier leaves standing keeps that type apart from the declared one, so an occurrence typed at the declared one is a term the certifier refuses; what the declared type states is read through a second name (`NominalSplit::second_name`). With no index the two are one type where the match stands, and a declared type that names no local is one with it for good: that is left as its reader wrote it. One that names a local, `v: x.of`, is answered anew by an arm on a fact about that local, as one that names a loop is by an arm on the loop, and is replaced as the certifier's is.
pub fn enter_induct_case(
    context: &mut Context,
    head: &Term,
    family: InductCase<'_>,
    value: &Term,
    labels: &[Free],
    payload: Telescope<Vec<Term>>,
    assumed: ScrutineeCase,
) -> Result<EnteredCase, Error> {
    let mut cursor = payload.cursor();
    for label in labels {
        let Entry { mark, domain, .. } = cursor
            .entry()
            .expect("a case's binders parallel its telescope");
        context.enter(label, &domain, mark);
        cursor.advance(Term::free_var(label));
    }
    let targets = cursor
        .body()
        .expect("a case's binders parallel its telescope");
    let type_ = Term::induct_type_at(
        *family.name,
        family.universes.clone(),
        family.params.to_vec(),
        targets.clone(),
    );

    let indices = family.indices(context)?;
    let inversion = solve_case_indices(context, &indices, family.actual_indices, &targets, labels)?;
    let (Solved { solutions, written }, clash) = match inversion {
        Invert::Solved(solved) => (solved, false),
        Invert::Impossible => (Solved::default(), true),
    };

    // Where an index and the case's target for it are two still, the case is at another type than the scrutinee was declared at, `Vect(k + 1)` and not `Vect(List/length(xs))`, so a type formed over the scrutinee, `Eq()(g(xs, v), 0)`, is none with the case for it. The name above the match is at the type the scrutinee was declared at, and computes to the case. It is right wherever it is put, so the two are asked as they are written, with nothing computed.
    let one = |(actual, target): (&Term, &Term)| {
        actual.substitute(&solutions) == target.substitute(&solutions)
    };
    let apart = !clash && !family.actual_indices.iter().zip(&targets).all(one);
    if apart && assumed != ScrutineeCase::Unbound {
        context.hold_case_apart();
    }
    let read_as = match family.kept {
        Some(kept) if assumed == ScrutineeCase::Whole && apart => kept.clone(),
        _ => value.clone(),
    };
    let matched = matched_local(context, head);
    match assumed {
        ScrutineeCase::Whole | ScrutineeCase::Value => {
            context.open_arm(head, value);
            refine_case(context, head, [value, &read_as], &solutions)?;
            // A `match` on the scrutinee is its case's arm, which the name that keeps the declared type would hide from a reader of the type as it is written. Each local is read once, at its innermost binding: at one an arm typed again since, it is at a type it no longer has.
            if read_as != *value {
                let case = value.substitute(&solutions);
                let decided = context
                    .birth_telescope()
                    .iter()
                    .filter_map(|(name, type_)| {
                        let decided = decided_at(type_, &read_as, &case);
                        (decided != *type_).then_some((*name, decided))
                    })
                    .collect();
                context.assume_all(decided);
            }
        }
        ScrutineeCase::Unbound => context.refine_solved(&solutions),
    }
    if assumed == ScrutineeCase::Whole
        && let Some((name, declared)) = matched
        && (!family.actual_indices.is_empty() || context.of_the_scope(&declared))
    {
        context.assume(&name, &type_.substitute(&solutions));
    }

    Ok(EnteredCase {
        type_,
        read_as,
        solutions,
        written,
        clash,
    })
}

/// Enter what a dispatch on `head` takes past every one of `keys`, in the frame being elaborated: each key's test failed, as the certifier types it ([`catch_all_tests`]), and is named by the key of `passed` it is the test of, which are `keys` in their order.
pub fn enter_catch_all(
    context: &mut Context,
    head: &Term,
    keys: &Keys,
    passed: &[Passed],
) -> Result<(), Error> {
    let failed = Term::intrinsic(Intrinsic::Bool(false));
    let tests = catch_all_tests(head, keys).collect::<Vec<_>>();
    assert_eq!(tests.len(), passed.len(), "each key passed is named");
    for (test, passed) in tests.iter().zip(passed) {
        context.naming(passed, |context| refine_head(context, test, &failed))?;
    }

    Ok(())
}

/// What `head`, a scrutinee, comes to where the context stands. The one answer to which case a scrutinee computes to: what leaves the other cases' arms unwritten asks it, and so does the report of an arm that is never taken ([`refuted_guard`]).
///
/// It is read by value, where a part is what its name stands for. Where that leaves a part a call computes, the names are kept instead: after `let y = half(n);`, `some(y)` holds `y`, which is computed once, where it is bound.
pub fn comes_to(context: &mut Context, head: &Term) -> Result<Term, Error> {
    let spelled = context.by_value(head);
    let value = reduce_with(context, &spelled)?;

    match called_parts(context, &value).is_empty() {
        true => Ok(value),
        false => reduce_with(context, head),
    }
}

/// Why the arm at `value` of a match on `head` is never taken, where its own guard says so: the guard is always a case other than `value`, and an error its body raises is reported as one in a dead arm — which is where a proof resting on the guard fails, since no equation is recorded under a spelling that names neither a local nor a loop ([`Context::records_of`]). `None` where the guard is the arm's own case, or no literal or constructor at all — a guard its locals decide stays stuck. Asked where the arm's own equation answers nothing, once its frame has closed or on the frames beneath it: under it the guard is the arm's case, whatever it computes to.
///
/// A budget spent asking is handed up, here as by [`contradicted_guard`] and [`overruled_guard`]: that the guard was not computed says nothing of the arm, and whether that refuses a declaration or is said beside a report is the asker's to know.
pub fn refuted_guard(
    context: &mut Context,
    head: &Term,
    value: &Term,
) -> Result<Option<DeadArm>, Error> {
    let Some(case) = comes_to(context, head).probed()? else {
        return Ok(None);
    };
    if another_case(context, &case, value).probed()? != Some(true) {
        return Ok(None);
    }

    Ok(Some(never_asked(
        context,
        Whose::Own,
        [head, &case, value],
        called_parts(context, &case),
    )))
}

/// Why no value takes `arm`, whose scrutinee `head` always comes to `case` and never to `asked`, the case it assumes, `called` being each part of `case` that a match without the arm would compute again. A scrutinee written as a value is no guard: what it comes to is what the reader wrote, so it is told once, beside the case it never is. It is asked of `head` as written, since a local that names a value is a guard that is always it.
pub fn never_asked(
    context: &Context,
    arm: Whose,
    [head, case, asked]: [&Term; 3],
    called: Vec<Term>,
) -> DeadArm {
    let called = called.into_iter().map(Reported::from).collect();
    match written_as_a_case(context, head) {
        true => DeadArm::Written {
            arm,
            scrutinee: case.clone().into(),
            asked: asked.clone().into(),
            called,
        },
        false => DeadArm::Guard {
            arm,
            guard: head.clone().into(),
            case: case.clone().into(),
            called,
        },
    }
}

/// Why the arm whose frame is the innermost of `arm` is never taken, where a guard around it says so, with the case that guard always is there: an equation the arm withholds, since what the arm solved moves its scrutinee, and which computes to another case than the one its own arm assumed ([`overturned`]). Where the solution leaves the scrutinee naming no local, a proof resting on that guard fails in the arm, since the equation answers nothing there ([`Context::certifier_spelling`], and the withholding `Context::solve` does). Asked with the frames of `arm` in force.
///
/// The arm may be left out where the equation is proved outside it, which is how the case is closed when no arm names it (`Compiler::overturned`, `elaborate/matrix.rs`). What an arm around assumed and recorded nothing of closes none.
pub fn contradicted_guard(
    context: &mut Context,
    arm: &HeldFrames,
) -> Result<Option<DeadArm>, Error> {
    // One that recorded nothing is withheld nowhere: the arm moved it where the frames outside spell it otherwise.
    let outside = arm.outside();
    let mut moved = arm.unrecorded();
    moved.retain(|(guard, _)| {
        let spelled = context.certifier_spelling(guard);

        context.standing_alone_on(&outside, |context| context.certifier_spelling(guard)) != spelled
    });
    let withheld = arm
        .withheld()
        .into_iter()
        .map(|entry| ((entry.original, entry.value), true));
    let moved = moved.into_iter().map(|assumed| (assumed, false));
    for ((guard, asked), recorded) in withheld.chain(moved) {
        let overturned = overturned(context, &outside, &guard, &asked).probed()?;
        let Some((handed, case)) = overturned.flatten() else {
            continue;
        };
        let excuses = recorded
            && context
                .standing_alone_on(&outside, |context| {
                    equal_in_its_arm(context, &guard, &handed, &asked)
                })
                .probed()?
                .flatten()
                .is_some();

        return Ok(Some(never_asked(
            context,
            Whose::Around { excuses },
            [&guard, &case, &asked],
            called_parts(context, &case),
        )));
    }

    Ok(None)
}

/// The case `guard`, which an arm in force on the frames of `held` assumed to be `asked`, comes to where the context stands, further in, where that is another, beside the guard as it was read there ([`handed_back`]). `None` where it comes to that case, to none, or cannot be read so.
///
/// **It is read past its own equation**, which every arm since restates at what it solved: under `0 < List/length(xs)` at a `List(A)`, the arm that puts `[]` for `xs` holds that `0 < List/length([])` is `true`, a term that names `A` still, and the guard as it is written is answered so without being computed. The certifier reads it so too, of an arm it is to refuse, with the arm closed.
pub fn overturned(
    context: &mut Context,
    held: &HeldFrames,
    guard: &Term,
    asked: &Term,
) -> Result<Option<(Term, Term)>, Error> {
    let handed = context.standing_alone_on(held, |context| handed_back(context, guard))?;
    let Some(handed) = handed else {
        return Ok(None);
    };
    let case = reduce_with(context, &handed)?;

    Ok(another_case(context, &case, asked)?.then_some((handed, case)))
}

/// `guard` by value, each local it names handed back by a function applied to it, `((ys: List(A)) => ys)(xs)` for `xs`: the same term to conversion, and one no equation is recorded under, so in either checker it computes as far as what its locals stand for lets it, where the guard as it is written is answered by its equation first. A type is left as it stands, no case being of one. `None` where it names a definition still being checked, which computes to nothing.
///
/// **A call of a recursion is read past it as well** ([`past_a_recursion`]): reduction stops at such a call and puts it to the equations before anything opens it, and conversion, which compares its arguments, holds it one with the guard as it is written.
fn handed_back(context: &mut Context, guard: &Term) -> Result<Option<Term>, Error> {
    let guard = context.by_value(&zonk_solved_term_metas(context, guard));
    let named = guard.mentions().locals().copied().collect::<Vec<_>>();
    let mut handed = Vec::new();
    for name in named {
        if context.is_recursive_member(&name) {
            return Ok(None);
        }
        let Some(type_) = context.assumption(&name) else {
            return Ok(None);
        };
        let type_ = zonk_solved_term_metas(context, type_);
        if matches!(&*type_, Subterm::Sort(_)) {
            continue;
        }
        let parameter = context.fresh(None);
        let function = Term::func([(parameter, type_)], Term::free_var(&parameter));
        handed.push((name, Term::apply(function, [Term::free_var(&name)])));
    }

    past_a_recursion(context, guard.substitute(&handed)).map(Some)
}

/// `guard`, where the call it is comes to a call of a recursion, as what that call unfolds to, one step into its body and with nothing of it reduced; and `guard` as it is where it comes to none. Where the recursion's `match` is stuck it is the call to conversion, so the call's equation answers it, and where it is not, it computes.
fn past_a_recursion(context: &mut Context, guard: Term) -> Result<Term, Error> {
    let mut opened = guard.clone();
    let mut recursive = false;
    // Bounded as a dispatch's layers are: a definition may be a call of another any number of times over, or of itself.
    for _ in 0..RESOLVED_SPELLING_LAYERS {
        let Subterm::Apply(apply) = &*opened else {
            break;
        };
        recursive |= Reducer::called_member(context, &opened).is_some();
        let unfolded = unfold_rec_apply(context, apply.clone()).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(guard.clone(), refusal)
            })
        })?;
        let Some(unfolded) = unfolded else {
            break;
        };
        opened = unfolded;
    }

    Ok(match recursive {
        true => opened,
        false => guard,
    })
}

/// Why no value takes an arm whose guards cannot all be what their arms assume: the innermost guard in force that the others decide otherwise, read with its own equation withheld and every other in view, with the case they give it. No checker leaves an arm out for it, each answering a guard by the innermost equation that speaks of it, so it is said beside a bound given up and excuses nothing, where [`contradicted_guard`] excuses an arm elaboration built.
pub fn overruled_guard(context: &mut Context) -> Result<Option<DeadArm>, Error> {
    let height = context.scrutinee_height();
    let guards = context
        .visible_scrutinee_entries()
        .map(|(name, entry)| (name, entry.original.clone(), entry.value.clone()))
        .collect::<Vec<_>>();
    for (name, guard, asked) in guards {
        let spelled = context.certifier_spelling(&guard);
        let otherwise =
            context.with_equation_withheld(height, name.depth(), name.equation(), |context| {
                let Some(case) = reduce_with(context, &spelled).probed()? else {
                    return Ok(None);
                };
                let another = another_case(context, &case, &asked).probed()?;

                Ok::<_, Error>((another == Some(true)).then_some(case))
            })?;
        if let Some(case) = otherwise {
            return Ok(Some(never_asked(
                context,
                Whose::Around { excuses: false },
                [&guard, &case, &asked],
                called_parts(context, &case),
            )));
        }
    }

    Ok(None)
}

/// The spellings a scrutinee that is no variable is met by, each with the term it was registered from: as written, and resolved through a concept dispatch where it has one.
fn scrutinee_spellings(context: &mut Context, head: &Term) -> Result<Vec<(Term, Term)>, Error> {
    // Registered on the *cheap* key: the scrutinee by value, with nothing of it reduced. Reducing it here would make a guard cost its operand's evaluation before any use of the fact — see `key_spelling`. An occurrence this spelling does not meet is met at the stuck form reduction leaves it as, against the entry's reduced spelling (`reduce`'s `refined_reduct`), which is settled when a probe first needs it rather than at every site that records one.
    let canonical = key_spelling(context, head);

    // A concept-dispatched scrutinee (`a <= hi`) elaborates to the method projected out of the witness — `(?w).1(a, hi)` — which is not the shape the reducer probes: by then it has become the intrinsic normal form `NatLe(a, hi)`. Registering only the verbatim key leaves the arm unrefined, silently, while the equivalent `Nat/le(a, hi)` spelling refines. Register the probed form alongside it so both spellings agree.
    let resolved = match canonical.head_key().is_none() {
        true => spine_whnf(context, head)?
            .map(|spined| {
                let key = key_spelling(context, &spined);
                (key, spined)
            })
            .filter(|(resolved, _)| resolved.head_key().is_some()),
        false => None,
    };
    let resolved = match resolved {
        Some((key, _)) if at_one_instance(context, &key, &canonical).unwrap_or(false) => None,
        resolved => resolved,
    };

    // The operands disagree the same way and are deliberately *not* re-registered here. Their spellings differ by a fold and by an unfolded local as well as by a wrapper, so bringing them together is reduction — and reduction at registration is what would make a guard cost its subject's evaluation before any use of the fact, which is the whole reason `key_spelling` reduces nothing. `reduce`'s `settle` does it at the first probe that needs it instead, under a ceiling and once per entry, from the key.
    let mut spellings = vec![(canonical, head.clone())];
    spellings.extend(resolved);
    Ok(spellings)
}

/// A scrutinee's applied spine taken to weak-head normal form one application layer at a time, or `None` when it is not an application spine or nothing moved.
///
/// Bounded rather than reduced: it opens layers and stops, so it never forces an argument. That is what makes it usable at *registration*, where reducing would cost the guard its subject's evaluation.
fn spine_whnf(context: &mut Context, term: &Term) -> Result<Option<Term>, Error> {
    let mut current = term.clone();

    // Bounded: each step consumes one application layer of an elaborated dispatch, and a runaway is a bug rather than something to spin on.
    for step in 0..RESOLVED_SPELLING_LAYERS {
        let Some(opened) = open_layer(context, &current)? else {
            return Ok((step > 0).then_some(current));
        };
        current = opened;
    }

    Ok(None)
}

/// One application layer of `term` opened: its head reduced to a function and the body instantiated at the arguments as written, or `None` where `term` is no application or its head reduces to no function of its arity. No argument is reduced.
///
/// A layer opens only at the arity it saturates, as the certifier's `resolved_spelling` does: a layer whose arguments do not match the lambda its head reduces to is left where it stands. An elaborated application is saturated against its head's type, so no program is known to reach the check; without it, a term built wrong would reach `Telescope::open`'s assertion as a panic.
pub fn open_layer(context: &mut Context, term: &Term) -> Result<Option<Term>, Error> {
    let Subterm::Apply(apply) = &**term else {
        return Ok(None);
    };
    let Subterm::Func(Func { telescope, .. }) = &*reduce_with(context, &apply.head)? else {
        return Ok(None);
    };
    let args = apply.params().collect::<Vec<_>>();
    if telescope.len() != args.len() {
        return Ok(None);
    }
    Ok(Some(telescope.open(&args)))
}

/// The error for the *root* of a blocking chain, when a surviving conversion goal waited on a metavariable that was itself blocked.
///
/// `Convert::solve`'s embedded-metavariable guard postpones a candidate carrying an unsolved metavariable of a wider context, and records the edge (`Context::note_solve_blockers`). Walking those edges reaches the metavariable nothing was ever going to solve — characteristically an undischarged decided bound riding inside a helper whose body the candidate unfolded — and reporting it is the difference between naming the proposition the author must discharge, at the call that demands it, and naming an implicit they never wrote, at a line that is not where the fault is.
///
/// Only a *terminal* implicit argument is reported: one whose own blockers have all been solved, so it is the end of the chain rather than another waiter, and one whose provenance yields the same message a lone undischarged bound already gets. Everything else falls through to the postponement report, which is the honest answer when no better one exists.
fn root_blocker_error(
    context: &mut Context,
    watching: &BTreeSet<MetavarId>,
    fallback: Option<Extent>,
) -> Option<Error> {
    let mut seen: BTreeSet<MetavarId> = BTreeSet::new();
    let mut frontier: Vec<MetavarId> = watching.iter().copied().collect();
    let mut root: Option<(MetavarId, ArgumentSite, Option<Extent>)> = None;

    while let Some(id) = frontier.pop() {
        if !seen.insert(id) {
            continue;
        }

        for (blocker, origin, extent) in context.solve_blockers(id) {
            if context.metavar_solution(*blocker).is_some() {
                continue;
            }

            let terminal = context
                .solve_blockers(*blocker)
                .iter()
                .all(|(next, _, _)| context.metavar_solution(*next).is_some());

            if terminal && let MetavarOrigin::Implicit(implicit) = origin {
                root = Some((*blocker, implicit.clone(), *extent));
            }

            frontier.push(*blocker);
        }
    }

    let (id, origin, extent) = root?;
    let (bound, proposition, reduct, refusal) = context.metavar_entry(id).map(|entry| {
        (
            entry.result().clone(),
            entry.proposition(),
            entry.reduct().cloned(),
            entry.refusal().cloned(),
        )
    })?;

    // Only a *proposition* is a bound. An implicit whose type is a sort is a type argument — `@A: Type` — and there is nothing it could have discharged, so "nothing discharged Type" would name an obligation the author never had while burying the postponement that actually explains the goal. Report the root only where the root reads as one.
    if !proposition {
        return None;
    }
    // One whose search was denied a refused lemma is that refusal's dependent, and so is what waited on it.
    if refusal.as_ref().is_some_and(|refusal| refusal.denied()) {
        return Some(Error::Poisoned);
    }

    let slot = slot_of(context, &origin);
    let asked_for = asks_for_its_bound(context, &slot);
    let refuted = reduct
        .as_ref()
        .is_some_and(|reduct| reduces_to_false(context, reduct));
    Some(
        pending(context, [&bound], move |reporting, [bound]| {
            Error::undischarged_bound(
                slot,
                resolved_for_display(reporting, &bound),
                reduct,
                refuted,
                asked_for,
                refusal,
            )
        })
        // The blocker's own occurrence rides inside a candidate the reducer built, which need not have kept an extent; the waiting goal's origin is then the nearest honest place to point.
        .at_opt(extent.or(fallback)),
    )
}
