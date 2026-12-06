use {
    crate::*,
    curios_analysis::test_support::*,
    curios_cert::{Certifier, carries_information},
    curios_common::Qualifier,
    curios_core::{
        Build, Constructors, Free, Global, InductDecl, Intrinsic, Level, MetavarId, Subterm,
        Telescope, Term, UniverseContext,
    },
};

#[test]
fn display_unbound_variable() {
    let err = Error::unbound_variable(Subterm::Intrinsic(Intrinsic::NatType), None);
    assert_eq!(
        err.faithful(&SYNTAX).to_string(),
        "unknown name\n  `Nat` is not in scope"
    );
}

#[test]
fn display_not_a_function() {
    let err = Error::not_a_function(
        Subterm::Intrinsic(Intrinsic::NatType),
        Subterm::Intrinsic(Intrinsic::NatType),
    );
    assert_eq!(
        err.faithful(&SYNTAX).to_string(),
        "not a function\n  applied: a term of type `Nat`, which takes no argument"
    );
}

#[test]
fn display_type_mismatch_shows_both_types() {
    let err = Error::type_mismatch(
        Subterm::Intrinsic(Intrinsic::NatType),
        Subterm::Intrinsic(Intrinsic::BoolType),
    );
    let s = err.faithful(&SYNTAX).to_string();
    assert!(s.contains("Nat"), "should contain inferred Nat: {s}");
    assert!(s.contains("Bool"), "should contain expected Bool: {s}");
}

// A witness for a parameterless concept has its own variant: `InvalidWitnessHead` at a fabricated position 0 would tell the user "parameter 1" of a concept that has none, where the dedicated variant states the actual rule — key on parameter heads, or supply the concept through a local `use` binder.
#[test]
fn display_parameterless_witness_concept_states_the_rule() {
    let err = Error::parameterless_witness_concept(Global::Authored(Qualifier::from(["Nothing"])));
    assert_eq!(
        err.faithful(&SYNTAX).to_string(),
        "unkeyed witness\n  the concept `/Nothing` has no parameters to key on\n  a global witness keys on its concept's parameter heads\n  supply a parameterless concept through a local `use` binder"
    );
}

/// Each level sums the one below with itself, sixty over, around a hole at the base: a tree past anything a walk per path finishes, and a graph of sixty-one nodes.
fn doubled_around_a_hole() -> Term {
    let mut term = Term::hole(0);
    for _ in 0..60 {
        term = Term::intrinsic(Intrinsic::nat_add(term.clone(), term));
    }
    term
}

/// Reading a candidate's metavariables for a blocked solve costs the candidate's graph, not its tree.
#[test]
fn metavariable_origins_are_read_once_per_node() {
    let origins = metavar_origins(&[&doubled_around_a_hole()]);

    assert_eq!(origins.keys().copied().collect::<Vec<_>>(), [MetavarId(0)]);
}

/// The predicate deciding what a `Prop` may carry is written twice, and this is where the two are put to each other.
///
/// [`is_prop`] is this side's answer and `curios_cert::carries_information` is the certifier's. The large-elimination guard's singleton condition and the `Prop`-field rule both turn on one or the other, with the shared `pinned_by_targets` walk supplying the rest of each. A disagreement matters in one direction: a certifier that additionally exempted a position whose *type is a universe* — a position holding a type — reasoning that erasure deletes a type either way, would admit a closed inhabitant of `False`. `curios-cert/src/recheck/proposition_tests.rs` holds that derivation.
///
/// No compile could have observed the disagreement. This side refuses such a declaration during elaboration, so the certifier's copy is asked only about declarations that already passed here. So the comparison has to be made directly, as `curios-cert`'s `satisfy` module does for universe contexts.
///
/// Both checkers are told the same single thing — one nullary `Prop`-sorted family — and nothing else, so a disagreement here is about the rule rather than about what either was handed. That declaration is unavoidable rather than convenient: `Prop` is itself `Type`-sorted, so no closed proposition can be built out of intrinsics and type formers alone. Without it the table would compare only *informative* types against each other, agreeing perfectly while testing nothing; the control below is what catches that.
///
/// The table spans the shapes the rule turns on: both universes, a proof, a `Π` into a proposition beside a `Π` into a *universe* — a type family, not a proposition — a `Σ` whose fields are all propositions, and the unit type, which is `Type`-sorted deliberately, being what an effect returns, so calling it a proposition would erase it.
#[test]
fn both_checkers_decide_non_informativeness_alike() {
    let mut context = Context::new(100_000, SYNTAX);
    let mut certifier = Certifier::new(100_000, SYNTAX);

    let nat = || Term::intrinsic(Intrinsic::NatType);
    let binder = |index: u64| Free::local(index, Some("x"));

    // A `Prop`-sorted family has to be declared: `Prop` itself is `Type`-sorted, so no closed proposition can be built out of intrinsics and type formers alone. Registering it in both checkers is the whole of the setup either one needs.
    let held = Global::Authored(Qualifier::from(["Held"]));
    let declaration = InductDecl::new(
        UniverseContext::default(),
        Telescope::done(Telescope::done(())),
        Constructors::default(),
        Term::prop(),
        Qualifier::from(["Held"]),
        true,
    );
    context
        .register_induct(&held, declaration.clone())
        .expect("the family registers");
    certifier
        .declare_induct(&held, &declaration)
        .expect("a name is declared once");
    let proof = || Term::induct_type(held, Vec::<Term>::new(), Vec::<Term>::new());

    let types = vec![
        ("Nat", nat()),
        ("Bool", Term::intrinsic(Intrinsic::BoolType)),
        ("List(Nat)", Term::intrinsic(Intrinsic::ListType(nat()))),
        // The position the exemption would get wrong: a term at `Type` is a type, and conversion reads it back in full.
        ("Type 0", Term::type_ground()),
        (
            "Type 1",
            Term::type_at(Level::zero().succ().expect("level zero has a successor")),
        ),
        // The other universe, which the same exemption would cover.
        ("Prop", Term::prop()),
        ("the unit type", Term::tuple_type_unit()),
        // A proof, which is the one thing that genuinely carries nothing.
        ("a proposition", proof()),
        // `Π` into a proposition is a proposition whatever it quantifies over, a level above what it ranges over, which is what makes `(n : Nat) -> P(n)` erasable.
        (
            "(Nat) -> a proposition",
            Term::func_type([(binder(0), nat())], proof()),
        ),
        // `Π` into a *universe* is a type family, not a proposition: `Prop` is itself `Type`-sorted.
        (
            "(Nat) -> Prop",
            Term::func_type([(binder(1), nat())], Term::prop()),
        ),
        (
            "(Nat) -> Type 0",
            Term::func_type([(binder(2), nat())], Term::type_ground()),
        ),
        (
            "a record of propositions",
            Term::tuple_type([(binder(3), proof()), (binder(4), proof())]),
        ),
        (
            "a record mixing a proposition with data",
            Term::tuple_type([(binder(5), proof()), (binder(6), nat())]),
        ),
    ];

    let mut verdicts = Vec::new();
    for (label, type_) in &types {
        let elaborator = is_prop(&mut context, type_).expect("the elaborator classifies it");
        let certifier_says =
            !carries_information(&mut certifier, type_).expect("the certifier classifies it");

        assert_eq!(
            elaborator,
            certifier_says,
            "the two checkers disagree about `{label}`: the elaborator calls it {}, the certifier calls it {}",
            match elaborator {
                true => "non-informative",
                false => "informative",
            },
            match certifier_says {
                true => "non-informative",
                false => "informative",
            },
        );
        verdicts.push(elaborator);
    }

    // The control: a table that had drifted to all-informative, or all-non-informative, would pass this while comparing nothing.
    assert!(
        verdicts.contains(&true),
        "no type in the table is non-informative",
    );
    assert!(
        verdicts.contains(&false),
        "no type in the table is informative",
    );
}

/// A guard's resolved spelling opens a layer only at the arity it saturates, as the certifier's `resolved_spelling` does: a two-parameter lambda applied to one argument stops the walk where it stands, where opening it would reach `Telescope::open`'s assertion as a panic. The control is the same lambda saturated, whose layer opens.
#[test]
fn a_layer_whose_arguments_do_not_saturate_its_lambda_stops_the_walk() {
    let mut context = Context::with_default_budget(SYNTAX);
    let nat = Term::intrinsic(Intrinsic::NatType);
    let (x, y, a) = (
        context.fresh(Some("x")),
        context.fresh(Some("y")),
        context.fresh(Some("a")),
    );
    let first = Term::func([(x, nat.clone()), (y, nat)], Term::free_var(&x));

    let short = Term::apply(first.clone(), [Term::free_var(&a)]);
    let walked = super::spine_whnf(&mut context, &short).expect("the walk reduces heads only");
    assert_eq!(walked, None);

    let saturated = Term::apply(first, [Term::free_var(&a), Term::free_var(&a)]);
    let walked = super::spine_whnf(&mut context, &saturated).expect("the walk reduces heads only");
    assert_eq!(walked, Some(Term::free_var(&a)));
}
