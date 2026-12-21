use {
    super::{Expectation, Mode, elaborate, park_checking},
    crate::{
        Context, ErasedSite, Error, blocked_on_metavar, check_is_sort, exhausted_bound, expect_as,
        expect_elaborated, reduce_with, sort_term,
    },
    curios_core::{Build, Free, Intrinsic, Operand, Produced, Subterm, Term},
    curios_surface::{Lowered, embed},
    std::collections::BTreeSet,
};

fn list_type(elem: Term) -> Term {
    Subterm::Intrinsic(Intrinsic::ListType(elem)).into()
}

/// Check every element of a `List` literal against an already-determined element type, returning the rebuilt elements. Shared by the two ways the element type is fixed: borrowed from `expected` when checking, or a fresh metavar when inferring (see [`elaborate_intrinsic`] and [`synth_intrinsic`]'s `List` arm).
fn check_list_elems(
    context: &mut Context,
    elems: &[Lowered],
    elem_type: &Term,
) -> Result<Vec<Term>, Error> {
    let mut elaborated = Vec::with_capacity(elems.len());

    for elem in elems {
        elaborated.push(
            elaborate(
                context,
                elem,
                Mode::Check(Expectation::own(elem_type.clone())),
            )?
            .0,
        );
    }

    Ok(elaborated)
}

/// `intrinsic` with its first `done.len()` operands as they elaborated, and each one after them as [`unread`].
///
/// The partial rebuild is what makes the walk below streaming rather than one pass: an operand's declared type may mention an operand before it — `List/get`'s list is at `List(element)` — so the signature is read again once each operand has elaborated, off the node holding what the ones before it elaborated to.
fn with_elaborated(intrinsic: &Intrinsic<Lowered>, done: &[Term]) -> Intrinsic {
    let mut ready = done.iter();

    intrinsic.map(|_| {
        ready
            .next()
            .cloned()
            .unwrap_or_else(|| Term::free_var(&unread()))
    })
}

/// The variable an operand not yet elaborated stands as where the signature is read ([`with_elaborated`]): one no declaration mints, so a demand that read such an operand would name it, and none may ([`synth_intrinsic`]).
fn unread() -> Free {
    Free::local(u64::MAX, None)
}

/// Whether `demand` names `local`.
fn names(demand: &Operand, local: &Free) -> bool {
    match demand {
        Operand::At(type_) => type_.mentions_free(local),
        Operand::IsType => false,
        Operand::Function { domains, codomain } => domains
            .iter()
            .chain([codomain])
            .any(|type_| type_.mentions_free(local)),
    }
}

/// Elaborate every operand of `intrinsic`, the node `term` holds, against the type this operation demands of it, and hand back the rebuilt node with its result type.
///
/// The demands are `Intrinsic::signature`'s, which is also what the certifier checks against — so elaboration and re-checking cannot disagree about an operand's type, and neither restates a row.
fn synth_intrinsic(
    context: &mut Context,
    intrinsic: &Intrinsic<Lowered>,
    term: &Lowered,
) -> Result<(Intrinsic, Term), Error> {
    let written = intrinsic.operands();
    let mut done: Vec<Term> = Vec::new();

    loop {
        let current = with_elaborated(intrinsic, &done);
        let signature = current.signature(&context.syntax());

        // The table and the traversal are two statements of one operand list; zipping them is only sound while they agree, and a disagreement is this crate's bug rather than the term's.
        assert_eq!(
            written.len(),
            signature.operands.len(),
            "`signature` and `operands` disagree about {intrinsic:?}",
        );

        let Some(demand) = signature.operands.get(done.len()) else {
            let type_ = match signature.produced {
                Produced::Fixed(type_) => check_is_sort(context, &embed(&type_))?.0,
                Produced::Sort => sort_term(context, &Term::intrinsic(current.clone()))?,
            };

            return Ok((current, type_));
        };
        assert!(
            !names(demand, &unread()),
            "an operand's demand reads the operands before it alone: {intrinsic:?}",
        );

        done.push(elaborate_demand(
            context,
            written[done.len()],
            demand,
            || term.clone(),
        )?);
    }
}

/// Elaborate one operand against what its operation demands of it, and hand back the rebuilt operand; `operation` is the operation as it was written, which a refusal of a bound names. Shared by the intrinsics and by foreign calls, whose demands `curios_core::foreign_signature` states in the same vocabulary, so a type operand or an operand at a wire type is elaborated one way whichever operation holds it. `operation` renders the node for a bound that fails to terminate.
pub fn elaborate_demand(
    context: &mut Context,
    operand: &Lowered,
    demand: &Operand,
    operation: impl FnOnce() -> Lowered,
) -> Result<Term, Error> {
    Ok(match demand {
        // A directly written bound: the same re-report the implicit fill in `apply.rs` makes, since a subject not known to terminate is refused by name either way.
        Operand::At(type_) => {
            elaborate(
                context,
                operand,
                Mode::Check(Expectation::own(type_.clone())),
            )
            .map_err(|error| {
                exhausted_bound(
                    context,
                    error,
                    type_,
                    ErasedSite::OperandBound(Box::new(operation())),
                )
            })?
            .0
        }
        Operand::IsType => check_is_sort(context, operand)?.0,
        Operand::Function { domains, codomain } => {
            let params = domains
                .iter()
                .map(|domain| (context.fresh(None), domain.clone()))
                .collect::<Vec<_>>();
            let expected = Term::func_type(params, codomain.clone());

            // A lambda one of whose domains is still open waits as a call's argument does: `List/map`'s function reads an element whose shape the list's own literals have yet to give, and the operation's completion gives it before the body is read.
            let blocked = !context.parking_suppressed()
                && blocked_on_metavar(context, operand, &expected, &BTreeSet::new(), false)?;
            match blocked {
                true => park_checking(context, operand, &Expectation::own(expected))?.0,
                false => elaborate(context, operand, Mode::Check(Expectation::own(expected)))?.0,
            }
        }
    })
}

pub fn elaborate_intrinsic(
    context: &mut Context,
    term: &Lowered,
    intrinsic: &Intrinsic<Lowered>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    // `List` is bidirectional. Checking against a concrete `List(T)`, it borrows the element type from `expected` — definitional, so each element is checked against the known type (better errors, and numeric element literals pick the right numeric type). Any other expected shape — a stuck `?M(?A)` awaiting the flex-apply imitation included — falls through to `synth_intrinsic`, which mints a fresh element-type metavar; the check-after-infer unification then equates `List(?T)` with the expected type (pinning `?M := List`, or reporting the genuine mismatch).
    if let (
        Intrinsic::List {
            element: _,
            items: elems,
        },
        Mode::Check(expected),
    ) = (intrinsic, &mode)
        && let Subterm::Intrinsic(Intrinsic::ListType(elem_type)) =
            &*reduce_with(context, &expected.type_)?
    {
        let elaborated = check_list_elems(context, elems, elem_type)?;

        return Ok((
            Term::intrinsic(Intrinsic::List {
                element: elem_type.clone(),
                items: elaborated.into(),
            }),
            expected.type_.clone(),
        ));
    }

    // `ListConcat` mirrors `List`'s bidirectionality — and must, because the lowering of a spread list literal `[a, ..xs, b]` mints a fresh metavar for the element-type slot. Checking against a concrete `List(T)`, solve the slot against `expected` FIRST (`expect` unifies `List(slot)` with it), so the operands — the literal chunks especially — elaborate against the known element type instead of default-solving it from the first element. Any other expected shape falls through to `synth_intrinsic`, exactly as for `List`.
    if let (
        Intrinsic::ListConcat {
            element: type_slot,
            operands,
        },
        Mode::Check(expected),
    ) = (intrinsic, &mode)
        && let Subterm::Intrinsic(Intrinsic::ListType(_)) = &*reduce_with(context, &expected.type_)?
    {
        let type_slot = check_is_sort(context, type_slot)?.0;
        expect_as(context, term, &list_type(type_slot.clone()), expected)?;

        // A chunk of the literal is checked at the list type the literal states, of its own making.
        let mut elaborated = Vec::with_capacity(operands.len());
        for operand in operands {
            elaborated.push(
                elaborate(
                    context,
                    operand,
                    Mode::Check(Expectation::own(expected.type_.clone())),
                )?
                .0,
            );
        }

        return Ok((
            Term::intrinsic(Intrinsic::ListConcat {
                element: type_slot,
                operands: elaborated,
            }),
            expected.type_.clone(),
        ));
    }

    let (intrinsic, type_) = synth_intrinsic(context, intrinsic, term)?;
    let elaborated = Term::intrinsic(intrinsic);
    if let Mode::Check(expected) = &mode {
        expect_elaborated(context, term, &elaborated, &type_, expected)?;
    }

    Ok((elaborated, type_))
}
