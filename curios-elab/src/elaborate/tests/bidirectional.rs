//! Checking and inference: a term checked against its type or inferring one, a hole born where it is met, and a literal realized at its type.

use {
    crate::elaborate::test_support::*,
    crate::*,
    curios_common::test_support::*,
    curios_core::{
        Anchor, Anchored, Build, Entrypoint, Exhaustion, Extent, Intrinsic, MetavarId,
        MetavarOrigin, Subterm, Term, Universes,
    },
    curios_num::{Integer, Natural, test_support::*},
    curios_surface::{HoleKey, Lowered, Numeral, embed},
};

#[test]
fn infer_synthesizes_an_intrinsic_type() {
    let mut context = context();

    let (term, type_) = elaborate(&mut context, &embed(&nat_lit(0)), Mode::Infer).unwrap();

    assert_eq!(term, nat_lit(0));
    assert_eq!(type_, nat());
}

#[test]
fn check_accepts_a_well_typed_term() {
    let mut context = context();

    let (term, type_) = elaborate(
        &mut context,
        &embed(&nat_lit(3)),
        Mode::Check(Expectation::own(nat())),
    )
    .unwrap();

    assert_eq!(term, nat_lit(3));
    assert_eq!(type_, nat());
}

#[test]
fn check_rejects_a_type_mismatch() {
    let mut context = context();

    let bool_ = Subterm::Intrinsic(Intrinsic::BoolType).into();
    let result = elaborate(
        &mut context,
        &embed(&nat_lit(3)),
        Mode::Check(Expectation::own(bool_)),
    );

    let refused = result.unwrap_err().shown(&mut context);
    assert!(
        matches!(refused.raised(), Error::TypeMismatch { .. }),
        "{refused:?}"
    );
}

#[test]
fn naturally_checked_func_elaborates_against_a_function_type() {
    let mut context = context();

    // `\ _ -> 0` checked against `(_ : Nat) -> Nat`.
    let x = context.fresh(Some("x"));
    let func_type = Term::func_type([(x, nat())], nat());
    let func = Term::func([(x, Term::hole(0))], nat_lit(0));

    let (term, type_) = elaborate(
        &mut context,
        &embed(&func),
        Mode::Check(Expectation::own(func_type.clone())),
    )
    .unwrap();

    // Elaboration is authoritative: the rebuilt lambda carries its domain solved from the expected function type, so the hole is gone and the term is meta-free.
    assert!(term.metavars().is_empty());
    assert_eq!(type_, func_type);
}

/// A lambda whose parameter neither an annotation nor its body types is inferred with that type left open, for what stands after it to give, and refused by the parameter's name where the term is closed and nothing gave it.
#[test]
fn a_func_nothing_types_is_inferred_with_its_domain_left_open() {
    let mut context = context();

    let x = context.fresh(Some("x"));
    let func = Term::func([(x, Term::hole(0))], nat_lit(0));
    let (term, _) = elaborate(&mut context, &embed(&func), Mode::Infer)
        .expect("the parameter's type is left open");

    let refused = zonk(&context, &term).expect_err("nothing gave the parameter's type");
    assert!(
        matches!(
            refused.raised(),
            Error::DomainNeverDetermined { binder } if binder.as_deref() == Some("x")
        ),
        "{refused:?}"
    );
}

#[test]
fn annotated_func_infers_a_function_type() {
    let mut context = context();

    // `(x : Nat) => x` synthesizes `(Nat) -> Nat` on its own — no expected type.
    let x = context.fresh(Some("x"));
    let func = Term::func([(x, nat())], Term::free_var(&x));
    let (term, type_) = elaborate(&mut context, &embed(&func), Mode::Infer).unwrap();

    // Meta-free, and convertible (alpha-insensitive) to the expected function type; a structural `assert_eq!` would trip only on the cosmetic fresh binder label the Infer arm generates.
    assert!(term.metavars().is_empty());
    assert!(
        convert(
            &mut context,
            &Term::type_ground(),
            &type_,
            &Term::func_type([(x, nat())], nat())
        )
        .unwrap()
    );
}

#[test]
fn check_on_a_hole_births_it_freezing_the_local_context() {
    let mut context = context();

    // `x : Nat` is a genuine *local* binder — assumed inside a frame, the way a lambda or match body brings one into scope. Only locals are frozen into a metavariable's Γ; top-level definitions are excluded (a solution may mention them as globals instead — see `Context::identity_snapshot`), so the binder must be inside a frame to appear here. Checking the hole `?0` against `Nat` births it, recording `Nat` as its type and the in-scope locals as its frozen Γ.
    let x = context.fresh(Some("x"));
    let (term, type_) = context.with_frame(|context| {
        context.assume(&x, &nat());
        let hole = Term::hole(0);
        elaborate(context, &embed(&hole), Mode::Check(Expectation::own(nat()))).unwrap()
    });

    // Birth rebuilds the hole with the identity spine over its frozen Γ — the delayed substitution that keeps its eventual solution aligned through every later `close`/`open`.
    assert_eq!(
        term,
        Term::metavar_birthed(0, MetavarOrigin::Hole, vec![Term::free_var(&x)])
    );
    assert_eq!(type_, nat());

    let entry = context.metavar_entry(MetavarId(0)).expect("hole was born");
    assert_eq!(*entry.result(), nat());
    assert_eq!(
        entry.telescope().iter().cloned().collect::<Vec<_>>(),
        vec![(x, nat())]
    );
}

#[test]
fn infer_on_an_unborn_hole_cannot_infer() {
    let mut context = context();

    let refused = elaborate(&mut context, &embed(&Term::hole(0)), Mode::Infer).unwrap_err();

    assert!(
        matches!(refused.raised(), Error::CannotInfer),
        "{refused:?}"
    );
}

#[test]
fn infer_on_an_unborn_goal_births_it_with_a_meta_type() {
    let mut context = context();
    context.attempt(&[]);
    // The goal as lowering writes it, minted where the attempt opens, so the stand-in type metavariable minted after it cannot collide with it.
    let goal = context
        .open_entry(&Entrypoint {
            body: Lowered::lowered_goal(HoleKey(0)),
            type_: None,
        })
        .body;

    // A written goal in synthesis position does not die with `CannotInfer`: a fresh unmarked metavariable stands in as its type, and the goal is birthed under it so zonk can report it.
    let (term, type_) = elaborate(&mut context, &goal, Mode::Infer).unwrap();

    assert!(matches!(&*term, Subterm::Metavar(m) if m.id == MetavarId(0)));
    assert!(matches!(&*type_, Subterm::Metavar(m) if m.id == MetavarId(1)));

    let entry = context.metavar_entry(MetavarId(0)).expect("goal was born");
    assert_eq!(*entry.result(), type_);
}

#[test]
fn a_num_lit_that_overflows_flt_is_refused() {
    let mut context = context();
    let flt = || Term::intrinsic(Intrinsic::FltType);

    // 2^2048 rounds to infinity in the model, a value no literal spells — refused like an out-of-range Byte.
    let huge = Lowered::num_lit(Numeral::Natural(Natural::from(2u32).pow(2048)));
    assert!(matches!(
        elaborate(&mut context, &huge, Mode::Check(Expectation::own(flt()))),
        Err(Error::FltLiteralOutOfRange { .. })
    ));

    // A magnitude inside the finite range still resolves at `Flt`.
    let small = Lowered::num_lit(Numeral::Natural(Natural::from(42u32)));
    let (term, _) = elaborate(&mut context, &small, Mode::Check(Expectation::own(flt()))).unwrap();
    assert_eq!(term, Term::intrinsic(Intrinsic::Flt(floating(42.0))));
}

// Beneath the library no `/std/ops/Number` is declared, so a numeral at a type that realizes none has no call to be and is refused against the type.
#[test]
fn a_num_lit_at_a_type_that_realizes_none_is_refused_where_number_is_not_declared() {
    let mut context = context();
    let bytes = Term::intrinsic(Intrinsic::BytesType);
    let five = Lowered::num_lit(Numeral::Natural(Natural::from(5u32)));

    let refused = elaborate(&mut context, &five, Mode::Check(Expectation::own(bytes)))
        .unwrap_err()
        .shown(&mut context);
    assert!(
        matches!(refused.raised(), Error::TypeMismatch { .. }),
        "{refused:?}"
    );
}

#[test]
fn a_num_lit_realizes_at_bool_only_for_zero_and_one() {
    let mut context = context();
    let bool_ = || Term::intrinsic(Intrinsic::BoolType);

    // `0` and `1` are the two bits, selected only by an expected `Bool` — the rule that lets a packed literal's constant atoms be numerals.
    let zero = Lowered::num_lit(Numeral::Natural(Natural::from(0u32)));
    let (term, _) = elaborate(&mut context, &zero, Mode::Check(Expectation::own(bool_()))).unwrap();
    assert_eq!(term, Term::intrinsic(Intrinsic::Bool(false)));

    let one = Lowered::num_lit(Numeral::Natural(Natural::from(1u32)));
    let (term, _) = elaborate(&mut context, &one, Mode::Check(Expectation::own(bool_()))).unwrap();
    assert_eq!(term, Term::intrinsic(Intrinsic::Bool(true)));

    // Anything past a bit is refused, like an out-of-range Byte.
    let two = Lowered::num_lit(Numeral::Natural(Natural::from(2u32)));
    assert!(matches!(
        elaborate(&mut context, &two, Mode::Check(Expectation::own(bool_()))),
        Err(Error::BoolLiteralOutOfRange { .. })
    ));

    // A negative literal has no `Bool` realization: it reports a mismatch rather than realizing.
    let negative = Lowered::num_lit(Numeral::Integer(Integer::from(-1i32)));
    let refused = elaborate(
        &mut context,
        &negative,
        Mode::Check(Expectation::own(bool_())),
    )
    .unwrap_err()
    .shown(&mut context);
    assert!(
        matches!(refused.raised(), Error::TypeMismatch { .. }),
        "{refused:?}"
    );
}

/// Two monads the budget cannot compare propagate the refusal, rather than passing for one, compatible with any region, and letting the `!` go ahead on that reading.
#[test]
fn two_monads_the_budget_cannot_compare_propagate_the_refusal() {
    let mut context = Context::new(100_000, SYNTAX);
    let (loop_, former) = (context.fresh(Some("loop")), context.fresh(Some("M")));
    context.define(&loop_, &Term::free_var(&loop_), None);
    let (state, value) = (context.fresh(None), context.fresh(None));
    context.assume(
        &former,
        &Term::func_type(
            [(state, nat()), (value, Term::type_ground())],
            Term::type_ground(),
        ),
    );
    let mut monad = |state: Term| {
        let action = Term::apply(Term::free_var(&former), [state, nat()]);

        monad_of(&mut context, &action, &Term::type_ground())
            .expect("a variable is read with no reduction")
            .expect("a variable applied")
    };
    let (this, that) = (monad(Term::free_var(&loop_)), monad(nat_lit(0)));

    let compared = monads_differ(&mut context, &this, &that);

    assert!(compared.is_err_and(|spent| spent.is_exhausted()));
}

/// A method named by its path is called by opening its form at the arguments, and each argument keeps where it was written there, as an operator's operand does: the form's variables were written nowhere, and an argument placed by the variable it replaces would stand nowhere either.
#[test]
fn a_method_called_by_its_path_keeps_each_arguments_place() {
    let mut context = context();
    let extent = |start| Extent {
        anchor: Anchor::of(Anchored::Entry),
        start,
        end: start + 1,
        stamp: 0,
    };
    let (a, b) = (context.fresh(Some("a")), context.fresh(Some("b")));
    let form = Term::func(
        vec![(a, nat()), (b, nat())],
        Term::apply(
            Term::instance(nominal("add"), Universes::default()),
            [Term::free_var(&a), Term::free_var(&b)],
        ),
    );
    let (first, second) = (
        nat_lit(1).with_extent(extent(0)),
        nat_lit(2).with_extent(extent(4)),
    );

    let call = method_call(&mut context, &form, &[&first, &second]).expect("a call of the form");

    let Subterm::Apply(apply) = &*call else {
        panic!("the call is no application: {call:?}");
    };
    let places = apply
        .arguments
        .iter()
        .map(|argument| argument.term.extent())
        .collect::<Vec<_>>();
    assert_eq!(places, [Some(extent(0)), Some(extent(4))]);
}
