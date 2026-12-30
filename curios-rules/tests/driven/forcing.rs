//! Index forcings through a real checker: a binder forced twice, a binder or family out of reach, the outer solution a pinned binder is rewritten through, two struct literals taken apart, a field read solved, a solution held back while an equation its type names stands, and a literal taken apart against a call.

use {
    super::test_support::*,
    curios_cert::{Certifier, Error},
    curios_common::Authored,
    curios_core::{
        Build, DEFAULT_BUDGET, Free, Func, FuncType, Global, GroundSort, Intrinsic, Level, Nat,
        ReduceError, StructDecl, StructType, Subterm, Telescope, Term, UniverseContext, Universes,
    },
    curios_num::Integer,
    curios_rules::{Invert, another_case, invert_indices, solve_indices},
    std::slice,
};

/// The index telescope a case's equations are read at: one index at each of `types`, in their order, none naming another.
fn indexed(types: impl IntoIterator<Item = Term>) -> Telescope<()> {
    Telescope::build(
        (800..)
            .zip(types)
            .map(|(id, type_)| (Free::local(id, None), type_)),
        (),
    )
}

/// The bound `field_fits` states, as `fits_its_variable` states it of a variable: a field read whose field is declared at a sort keeps a value only where the judge holds the value's own sort below that sort.
///
/// The value is the literal `Type 4`, whose sort every reader computes as `Type 5`, met at `a.0` for a record `a` whose one field is declared at `Type 5`, which holds it, and at `Type 0`, which does not, and the equation is the one the rule says is dropped.
#[test]
fn a_field_at_a_sort_keeps_only_a_value_its_sort_holds() {
    let target = Term::type_at(Level::constant(4));

    for (declared, held) in [(5, true), (0, false)] {
        let mut certifier = certifier();
        let record = Global::Authored(Authored::from(["Any"]));
        certifier
            .declare_struct(
                &record,
                &StructDecl {
                    universe_context: UniverseContext::default(),
                    arity: Telescope::done(Telescope::build(
                        [(
                            Free::local(1, Some("T")),
                            Term::type_at(Level::constant(declared)),
                        )],
                        (),
                    )),
                    result_sort: GroundSort::Type(Level::constant(declared + 1)),
                    rep_public: true,
                    polarities: Vec::new(),
                    variances: Vec::new(),
                },
            )
            .expect("a name is declared once");
        let a = Free::local(900, Some("a"));
        certifier.assume(
            &a,
            &Term::from(Subterm::StructType(StructType {
                name: record,
                universes: Universes::default(),
                params: Vec::new(),
            })),
        );
        let read = Term::proj_struct(Term::free_var(&a), record, 0);

        let Invert::Solved { fields, .. } = solve_indices(
            &mut certifier,
            &indexed([Term::type_at(Level::constant(5))]),
            slice::from_ref(&read),
            slice::from_ref(&target),
            &[],
        )
        .expect("the certifier answers") else {
            panic!("at Type {declared}: a reachable case was reported unreachable");
        };
        match held {
            true => assert_eq!(fields, vec![(read, target.clone())], "at Type {declared}"),
            false => assert!(fields.is_empty(), "at Type {declared}: {fields:?}"),
        }
    }
}

/// The bound `fits_its_variable` states, put to the function that states it: a variable assumed at a sort keeps a value only where the judge holds the value's own sort below that sort, an outer variable and a case's binder alike.
///
/// The value is the literal `Type 4`, whose sort every reader computes as `Type 5`. Assumed at `Type 5` the variable holds it; assumed at `Type 0` it does not, and the solution is the one the rule says is dropped.
#[test]
fn a_variable_at_a_sort_keeps_only_a_value_its_sort_holds() {
    let target = Term::type_at(Level::constant(4));

    for (label, assumed, held, binder) in [
        (
            "an outer variable, the value's sort below its own",
            5,
            true,
            false,
        ),
        ("an outer variable, above its own", 0, false, false),
        ("a binder, the value's sort below its own", 5, true, true),
        ("a binder, above its own", 0, false, true),
    ] {
        let mut certifier = certifier();
        let variable = Free::local(900, Some("X"));
        certifier.assume(&variable, &Term::type_at(Level::constant(assumed)));

        let (actual, case) = (Term::free_var(&variable), target.clone());
        let (actuals, targets, binders) = match binder {
            false => ([actual], [case], Vec::new()),
            true => ([case], [actual], vec![variable]),
        };
        let Invert::Solved {
            variables: solutions,
            ..
        } = solve_indices(
            &mut certifier,
            &indexed([Term::type_at(Level::constant(5))]),
            &actuals,
            &targets,
            &binders,
        )
        .expect("the certifier answers")
        else {
            panic!("{label}: a reachable case was reported unreachable");
        };

        match held {
            true => assert_eq!(solutions, vec![(variable, target.clone())], "{label}"),
            false => assert!(solutions.is_empty(), "{label}: {solutions:?}"),
        }
    }
}

/// The function type `(Nat) -> Type level`, and the function `(_: Nat) => Type level`, each binding a parameter of its own.
fn into_type(level: u32) -> Term {
    Term::from(Subterm::FuncType(FuncType {
        telescope: Telescope::build(
            [(Free::local(801, None), Term::intrinsic(Intrinsic::NatType))],
            Term::type_at(Level::constant(level)),
        ),
    }))
}

fn constantly_type(level: u32) -> Term {
    Term::from(Subterm::Func(Func {
        telescope: Telescope::build(
            [(Free::local(802, None), Term::intrinsic(Intrinsic::NatType))],
            Term::type_at(Level::constant(level)),
        ),
    }))
}

/// The bound `fits_its_variable` states of a variable declared at a function into a sort: the value, applied to the function type's parameters, keeps only where what it answers is held below the type's answer, as a variable at a sort keeps a value only where the sort holds it.
///
/// The value is `(_: Nat) => Type 4`, whose answer every reader sorts at `Type 5`, met at an index of `(Nat) -> Type 5` by a variable assumed at `(Nat) -> Type 5`, which holds it, and at `(Nat) -> Type 0`, which does not.
#[test]
fn a_variable_at_a_function_into_a_sort_keeps_only_a_value_its_answer_holds() {
    let target = constantly_type(4);

    for (assumed, held) in [(5, true), (0, false)] {
        let mut certifier = certifier();
        let variable = Free::local(900, Some("X"));
        certifier.assume(&variable, &into_type(assumed));

        let Invert::Solved {
            variables: solutions,
            ..
        } = solve_indices(
            &mut certifier,
            &indexed([into_type(5)]),
            &[Term::free_var(&variable)],
            slice::from_ref(&target),
            &[],
        )
        .expect("the certifier answers")
        else {
            panic!("at (Nat) -> Type {assumed}: a reachable case was reported unreachable");
        };
        match held {
            true => assert_eq!(
                solutions,
                vec![(variable, target.clone())],
                "at (Nat) -> Type {assumed}"
            ),
            false => assert!(
                solutions.is_empty(),
                "at (Nat) -> Type {assumed}: {solutions:?}"
            ),
        }
    }
}

/// `(A: Type 0) => g(A)`, where `g` is declared over `Type 1`, says nothing of `g` past `Type 0`, and reduction leaves it as it is written: met by a variable of its own type it is that variable's value, whole and on either side, and met by another cut down so it solves neither. Two variables of the equation's own type are one.
#[test]
fn a_function_cut_down_to_smaller_types_solves_no_function_it_was_cut_from() {
    let over = |level: u32| {
        Term::func_type(
            [(
                Free::local(801, None),
                Term::type_at(Level::constant(level)),
            )],
            Term::intrinsic(Intrinsic::NatType),
        )
    };
    let cut = |function: &Free| {
        let parameter = Free::local(802, None);
        Term::func(
            [(parameter, Term::type_at(Level::constant(0)))],
            Term::apply(Term::free_var(function), [Term::free_var(&parameter)]),
        )
    };
    let [f, h, g, k] = [900, 901, 902, 903].map(|id| Free::local(id, None));

    for (label, actual, target, binders, solved) in [
        (
            "cut down, against a binder",
            cut(&g),
            Term::free_var(&f),
            vec![f],
            vec![(f, cut(&g))],
        ),
        (
            "a variable, against one cut down",
            Term::free_var(&f),
            cut(&g),
            vec![g],
            vec![(f, cut(&g))],
        ),
        ("both cut down", cut(&g), cut(&k), vec![k], Vec::new()),
        (
            "both of the equation's type",
            Term::free_var(&f),
            Term::free_var(&h),
            vec![h],
            vec![(f, Term::free_var(&h))],
        ),
    ] {
        let mut certifier = certifier();
        for (name, level) in [(f, 0), (h, 0), (g, 1), (k, 1)] {
            certifier.assume(&name, &over(level));
        }
        let Invert::Solved { variables, .. } = solve_indices(
            &mut certifier,
            &indexed([over(0)]),
            &[actual],
            &[target],
            &binders,
        )
        .expect("the certifier answers") else {
            panic!("{label}: a reachable case was reported unreachable");
        };
        assert_eq!(variables, solved, "{label}");
    }
}

/// The same bound for a field read, as `field_fits` states it: the value `(_: Nat) => Type 4` met at `a.0` for a record `a` whose one field is declared at `(Nat) -> Type 5`, which holds it, and at `(Nat) -> Type 0`, which does not.
#[test]
fn a_field_at_a_function_into_a_sort_keeps_only_a_value_its_answer_holds() {
    let target = constantly_type(4);

    for (declared, held) in [(5, true), (0, false)] {
        let mut certifier = certifier();
        let record = Global::Authored(Authored::from(["Any"]));
        certifier
            .declare_struct(
                &record,
                &StructDecl {
                    universe_context: UniverseContext::default(),
                    arity: Telescope::done(Telescope::build(
                        [(Free::local(1, Some("F")), into_type(declared))],
                        (),
                    )),
                    result_sort: GroundSort::Type(Level::constant(declared + 1)),
                    rep_public: true,
                    polarities: Vec::new(),
                    variances: Vec::new(),
                },
            )
            .expect("a name is declared once");
        let a = Free::local(900, Some("a"));
        certifier.assume(
            &a,
            &Term::from(Subterm::StructType(StructType {
                name: record,
                universes: Universes::default(),
                params: Vec::new(),
            })),
        );
        let read = Term::proj_struct(Term::free_var(&a), record, 0);

        let Invert::Solved { fields, .. } = solve_indices(
            &mut certifier,
            &indexed([into_type(5)]),
            slice::from_ref(&read),
            slice::from_ref(&target),
            &[],
        )
        .expect("the certifier answers") else {
            panic!("at (Nat) -> Type {declared}: a reachable case was reported unreachable");
        };
        match held {
            true => assert_eq!(
                fields,
                vec![(read, target.clone())],
                "at (Nat) -> Type {declared}"
            ),
            false => assert!(fields.is_empty(), "at (Nat) -> Type {declared}: {fields:?}"),
        }
    }
}

/// A variable the judge holds no type for keeps no value, as a field whose type is not read keeps none: whether the value's sort sits below the variable's is a question nothing answers. The value is the literal `Type 4`, met at a binder assumed nowhere.
#[test]
fn a_variable_the_judge_holds_no_type_for_keeps_no_value() {
    let target = Term::type_at(Level::constant(4));
    let mut certifier = certifier();
    let variable = Free::local(900, Some("X"));

    let Invert::Solved {
        variables: solutions,
        ..
    } = solve_indices(
        &mut certifier,
        &indexed([Term::type_at(Level::constant(5))]),
        slice::from_ref(&target),
        &[Term::free_var(&variable)],
        slice::from_ref(&variable),
    )
    .expect("the certifier answers")
    else {
        panic!("a reachable case was reported unreachable");
    };

    assert!(solutions.is_empty(), "{solutions:?}");
}

/// A binder forced in two index positions is one equation between its two forcings: the first solves it, and the second, read through that solution, is an equation between the two values, which deletion, conflict and injectivity decide as they decide any.
///
/// Every fixture forces one binder in the first index position and again in the second — the shape `refl(@z) : (z, z)` meets at `Eq()(a, b)` — and the first two differ in nothing but the family's sort, which is what makes them a control pair rather than two unrelated cases.
///
/// At a proposition the two forcings `a()` and `b()` are one value by irrelevance, so the equation between them is deleted and the first forcing's solution stands: sound because `Eq : Prop` makes the system definitionally K. At a relevant family the same two are constructors a program tells apart, and each forcing was reached by injective steps, so the case is reachable only if `a()` is `b()`: the verdict is `Impossible`, the conflict rule arriving through a non-linear target, and it is what lets `match h end` close a hypothesis `Eq()(false, true)`. The third fixture is the control on *that*: two forcings that neither are one value nor clash — one opaque function at two arguments, which may well agree — leave the equation between them undecided, and the first forcing's solution stands beside it.
///
/// `Impossible` excuses an arm from being checked at all, and an arm excused wrongly at a `Prop`-sorted family is the vacuous-elimination route to a closed inhabitant of `False`, routed there from index inversion. So the proposition's verdict is the one this holds hardest: the equation between the forcings is put to the walk a linear position is put to, whose tag test is licensed by the family's sort.
#[test]
fn a_binder_forced_twice_is_one_equation_between_its_forcings() {
    enum Verdict {
        Survives,
        Impossible,
    }

    for (label, sort, opaque, expected) in [
        (
            "a proposition, whose two inhabitants irrelevance identifies",
            GroundSort::Prop(Level::zero()),
            false,
            Verdict::Survives,
        ),
        (
            "a relevant family, whose two constructors a program tells apart",
            GroundSort::Type(Level::zero()),
            false,
            Verdict::Impossible,
        ),
        (
            "a relevant family, at two values nothing tells apart or together",
            GroundSort::Type(Level::zero()),
            true,
            Verdict::Survives,
        ),
    ] {
        let mut certifier = certifier();
        let family = declare(&mut certifier, "Forced", sort);
        let family_type = Term::induct_type(family, Vec::<Term>::new(), Vec::<Term>::new());
        let binder = Free::local(900, Some("p"));
        let opaque_function = Free::local(901, Some("g"));
        let argument = Free::local(902, Some("x"));

        certifier.assume(&binder, &family_type);
        certifier.assume(
            &opaque_function,
            &Term::func_type([(argument, family_type.clone())], family_type.clone()),
        );

        let inhabitant = |tag| {
            let constructed = Term::variant(family, Vec::<Term>::new(), tag, Vec::<Term>::new());
            match opaque {
                true => Term::apply(Term::free_var(&opaque_function), [constructed]),
                false => constructed,
            }
        };
        let target = Term::free_var(&binder);

        let outcome = invert_indices(
            &mut certifier,
            None,
            &[inhabitant("a"), inhabitant("b")],
            &[target.clone(), target],
            slice::from_ref(&binder),
        )
        .expect("inversion is a total function of finished terms");

        let solutions = match (outcome, expected) {
            (Invert::Impossible, Verdict::Impossible) => continue,
            (Invert::Impossible, _) => panic!(
                "{label}: a re-forced binder was reported unreachable, which excuses the arm from being checked"
            ),
            (Invert::Solved { .. }, Verdict::Impossible) => {
                panic!("{label}: two forcings that clash left the case reachable")
            }
            (
                Invert::Solved {
                    variables: solutions,
                    ..
                },
                Verdict::Survives,
            ) => solutions,
        };

        assert_eq!(
            solutions,
            vec![(binder, inhabitant("a"))],
            "{label}: the binder is solved to its first forcing and to nothing else",
        );
    }
}

/// The clash rule's license is the registry, and a family the registry cannot answer for must not clash.
///
/// Two different constructors of one family definitely clash only when the family is *relevant*: at a `Prop`-sorted family irrelevance makes every inhabitant the same value, so reading tag disjointness there contradicts conversion, and an arm excused as impossible on that reading is the vacuous-elimination route to a closed inhabitant of `False`. The sort is read out of `induct_decl`, so the whole of that protection rests on the lookup answering — and a lookup that answered nothing and fell through to the tag check would answer `Impossible`: the analysis deciding the strong verdict *because* it was blind, where every other blindness on this seam — an unknown positivity name, an undecodable size, an unassumed binder — turns into a refusal. The branch is unreachable from either checker as far as the walks are known, a well-typed variant's family being registered wherever the term came from, and it is pinned anyway: the conservative answer is not the obvious one to write, and nothing else in the workspace would notice the wrong one.
///
/// The control pair holds what the rule must not move: the same position with the declaration present still clashes at a relevant sort, and still yields nothing at `Prop`.
#[test]
fn a_family_the_registry_cannot_answer_for_does_not_clash() {
    let inhabitant = |family: &Global, tag: &str| {
        Term::variant(*family, Vec::<Term>::new(), tag, Vec::<Term>::new())
    };

    // The subject: the family was never declared, so the sort read is blind.
    let mut blind = certifier();
    let family = Global::Authored(Authored::from(["Blind"]));
    let outcome = invert_indices(
        &mut blind,
        None,
        &[inhabitant(&family, "a")],
        &[inhabitant(&family, "b")],
        &[],
    )
    .expect("inversion is a total function of finished terms");
    assert!(
        matches!(outcome, Invert::Solved { variables: ref solutions, .. } if solutions.is_empty()),
        "a family the registry cannot answer for was decided rather than refused",
    );

    for (label, sort, impossible) in [
        (
            "a relevant family's two constructors definitely clash",
            GroundSort::Type(Level::zero()),
            true,
        ),
        (
            "a proposition's two constructors are one value and yield nothing",
            GroundSort::Prop(Level::zero()),
            false,
        ),
    ] {
        let mut sighted = certifier();
        let family = declare(&mut sighted, "Blind", sort);
        let outcome = invert_indices(
            &mut sighted,
            None,
            &[inhabitant(&family, "a")],
            &[inhabitant(&family, "b")],
            &[],
        )
        .expect("inversion is a total function of finished terms");
        assert_eq!(matches!(outcome, Invert::Impossible), impossible, "{label}");
    }
}

/// An outer variable inside an index is solved, and only a local.
///
/// A case whose target is `1`, met at an actual index `n + 1`, is reachable only when `n` is `0`: the peel reduces the pair to `0` against `n`, and the unifier solves the outer variable there. Both checkers get it from `solve_indices`. The control drops the one fact the rule reads from its driver: with `n` not a local the walk opened, it is a name no case can refine, and nothing is solved.
#[test]
fn an_outer_variable_inside_an_index_is_solved() {
    let n = Free::local(900, Some("n"));
    let nat = |k: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(k)));
    let actual = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), nat(1)));

    for (label, local) in [("a local", true), ("a name no case refines", false)] {
        let mut certifier = certifier();
        if local {
            certifier.assume(&n, &Term::intrinsic(Intrinsic::NatType));
        }

        let Invert::Solved {
            variables: solutions,
            ..
        } = solve_indices(
            &mut certifier,
            &indexed([Term::intrinsic(Intrinsic::NatType)]),
            slice::from_ref(&actual),
            &[nat(1)],
            &[],
        )
        .expect("the certifier answers")
        else {
            panic!("{label}: a reachable case was reported unreachable");
        };

        match local {
            true => assert_eq!(solutions, vec![(n, nat(0))], "{label}"),
            false => assert!(solutions.is_empty(), "{label}: {solutions:?}"),
        }
    }
}

/// A case is solved as one idempotent substitution: a binder solved to a value naming an outer variable is rewritten through what that variable is solved to.
///
/// Actuals `(n + 1, n + 1)` against targets `(k, 1)`: the first position solves `k := n + 1`, and the second learns `n := 0`. Applied one after the other the pair would leave `k` naming a variable the same substitution replaces; made idempotent, `k`'s value no longer mentions `n` at all.
#[test]
fn a_case_is_solved_as_one_idempotent_substitution() {
    let mut certifier = certifier();
    let n = Free::local(900, Some("n"));
    let k = Free::local(901, Some("k"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    certifier.assume(&n, &nat_type);
    certifier.assume(&k, &nat_type);

    let actual = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), nat(1)));
    let Invert::Solved {
        variables: solutions,
        ..
    } = solve_indices(
        &mut certifier,
        &indexed([nat_type.clone(), nat_type]),
        &[actual.clone(), actual],
        &[Term::free_var(&k), nat(1)],
        slice::from_ref(&k),
    )
    .expect("the certifier answers")
    else {
        panic!("a reachable case was reported unreachable");
    };

    let value_of = |name: &Free| {
        solutions
            .iter()
            .find(|(solved, _)| solved == name)
            .map(|(_, value)| value.clone())
    };
    assert_eq!(
        value_of(&n),
        Some(nat(0)),
        "the outer variable: {solutions:?}"
    );
    let pinned = value_of(&k).expect("the binder is pinned");
    assert!(
        !pinned.mentions_free(&n),
        "the pinned value still names what the substitution replaces: {pinned:?}"
    );
}

/// An outer variable forced twice is one equation between its two values: a local forced to two values a program tells apart leaves the case with no value, and one forced to two inhabitants of a proposition is forced to one value twice.
///
/// Actuals `(x, x)` against targets `(a(), b())`, for a case with no binder. `x` is solved to `a()`, and the second position is then `a() ~ b()`. At a relevant family the two clash and the case is impossible, which is what leaves a written arm untyped by the certifier and may leave it out. At a proposition the same two are one value, so the case stays reachable: read as a clash there, an arm would go unchecked on the strength of two proofs being told apart.
#[test]
fn an_outer_variable_forced_twice_clashes_only_where_its_forcings_are_told_apart() {
    for (label, sort, impossible) in [
        (
            "a relevant family, whose two constructors a program tells apart",
            GroundSort::Type(Level::zero()),
            true,
        ),
        (
            "a proposition, whose two inhabitants irrelevance identifies",
            GroundSort::Prop(Level::zero()),
            false,
        ),
    ] {
        let mut certifier = certifier();
        let family = declare(&mut certifier, "Forced", sort);
        let x = Free::local(900, Some("x"));
        let forced = Term::induct_type(family, Vec::<Term>::new(), Vec::<Term>::new());
        certifier.assume(&x, &forced);

        let inhabitant = |tag| Term::variant(family, Vec::<Term>::new(), tag, Vec::<Term>::new());
        let actuals = [Term::free_var(&x), Term::free_var(&x)];
        let targets = [inhabitant("a"), inhabitant("b")];

        let outcome = solve_indices(
            &mut certifier,
            &indexed([forced.clone(), forced]),
            &actuals,
            &targets,
            &[],
        )
        .expect("the certifier answers");
        assert_eq!(matches!(outcome, Invert::Impossible), impossible, "{label}");
    }
}

/// A value is another case than an arm's where it names a case as it stands and the unifier that excuses an absent arm finds the two in a definite clash. Both checkers know an arm no reduction takes by this: the certifier types none, and the elaborator words its refusal of one.
///
/// The controls are what the rule must not answer: the arm's own case, a term that names no case as it stands — a variable, a successor over one — and two constructors of a proposition, which conversion holds to be one value.
#[test]
fn a_value_is_another_case_only_where_it_names_one_that_clashes() {
    let mut certifier = certifier();
    let relevant = declare(&mut certifier, "Relevant", GroundSort::Type(Level::zero()));
    let proposition = declare(
        &mut certifier,
        "Proposition",
        GroundSort::Prop(Level::zero()),
    );
    let n = Free::local(900, Some("n"));
    let pred = Free::local(901, Some("pred"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    certifier.assume(&n, &nat_type);
    certifier.assume(&pred, &nat_type);

    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let bool_ = |value: bool| Term::intrinsic(Intrinsic::Bool(value));
    let int = |value: i32| Term::intrinsic(Intrinsic::Int(Integer::from(value)));
    let byte = |value: u8| Term::intrinsic(Intrinsic::Byte(value));
    let successor = |of: &Free| Term::intrinsic(Intrinsic::nat_add(Term::free_var(of), nat(1)));
    let constructed = |family: Global, tag: &str| {
        Term::variant(family, Vec::<Term>::new(), tag, Vec::<Term>::new())
    };

    for (label, scrutinee, case, binders, expected) in [
        (
            "a literal against the other literal",
            bool_(false),
            bool_(true),
            Vec::new(),
            true,
        ),
        (
            "a literal against itself",
            bool_(true),
            bool_(true),
            Vec::new(),
            false,
        ),
        (
            "an integer against another",
            int(5),
            int(3),
            Vec::new(),
            true,
        ),
        (
            "an integer against itself",
            int(3),
            int(3),
            Vec::new(),
            false,
        ),
        ("a byte against another", byte(5), byte(3), Vec::new(), true),
        ("a byte against itself", byte(3), byte(3), Vec::new(), false),
        (
            "zero against a successor",
            nat(0),
            successor(&pred),
            vec![pred],
            true,
        ),
        (
            "a positive literal against zero",
            nat(2),
            nat(0),
            Vec::new(),
            true,
        ),
        (
            "a positive literal against a successor",
            nat(2),
            successor(&pred),
            vec![pred],
            false,
        ),
        (
            "a successor over a variable against zero",
            successor(&n),
            nat(0),
            Vec::new(),
            false,
        ),
        (
            "a variable against a literal",
            Term::free_var(&n),
            nat(0),
            Vec::new(),
            false,
        ),
        (
            "two constructors of a relevant family",
            constructed(relevant, "a"),
            constructed(relevant, "b"),
            Vec::new(),
            true,
        ),
        (
            "one constructor of a relevant family",
            constructed(relevant, "a"),
            constructed(relevant, "a"),
            Vec::new(),
            false,
        ),
        (
            "two constructors of a proposition",
            constructed(proposition, "a"),
            constructed(proposition, "b"),
            Vec::new(),
            false,
        ),
    ] {
        assert_eq!(
            another_case(&mut certifier, &scrutinee, &case, &binders)
                .expect("the certifier answers"),
            expected,
            "{label}",
        );
    }
}

/// Two index terms nested five thousand layers deep, a pair a layer, and their type: `first` says which field of a layer holds the next. They differ only at the bottom, `0` against `1`, so no structural shortcut answers them and the descent is forced the whole way.
fn towers(first: bool) -> (Term, [Term; 2]) {
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let layer = |next: Term, other: Term| match first {
        true => [next, other],
        false => [other, next],
    };
    let type_ = (0..5_000).fold(nat_type.clone(), |type_, level| {
        let [left, right] = layer(type_, nat_type.clone());
        Term::tuple_type([
            (Free::local(1_000 + 2 * level, None), left),
            (Free::local(1_001 + 2 * level, None), right),
        ])
    });
    let sides = [0, 1]
        .map(|bottom| (0..5_000).fold(nat(bottom), |term, _| Term::tuple(layer(term, nat(0)))));

    (type_, sides)
}

/// Depth is bought with stack: a pair of index terms nested five thousand layers deep is inverted on the default test-thread stack, whichever of a layer's two fields holds the next. In the first, each layer is read by a call of its own; in the last, every layer is read in one loop.
///
/// What this guards is the shape `.claude/rules/rust.md` asks of every walk over data-shaped depth. The answer is a clash, which is what the intrinsic carriers' deduction says of two different literals.
#[test]
fn a_deep_pair_of_index_terms_is_inverted_on_the_default_stack() {
    for first in [true, false] {
        let mut certifier = Certifier::new(DEFAULT_BUDGET);
        let (type_, [actual, target]) = towers(first);

        assert!(
            matches!(
                solve_indices(&mut certifier, &indexed([type_]), &[actual], &[target], &[]),
                Ok(Invert::Impossible)
            ),
            "nested in the first field: {first}"
        );
    }
}

/// The stack a pair of index terms is read on is paid for from the budget, a frame a level, as a reduction's is: a budget short of five thousand frames refuses the pair whose layers are each read by a call of their own, and takes the one read in one loop.
#[test]
fn a_pair_of_index_terms_is_read_as_deep_as_the_budget_buys() {
    let read = |first: bool| {
        let (type_, [actual, target]) = towers(first);

        solve_indices(
            &mut certifier(),
            &indexed([type_]),
            &[actual],
            &[target],
            &[],
        )
    };

    assert!(matches!(
        read(true),
        Err(Error::Reduce(ReduceError::Exhausted { .. }))
    ));
    assert!(matches!(read(false), Ok(Invert::Impossible)));
}

/// Two `List` literals over `Nat` apart in an element, or in their lengths, are no case a value meets: inverted pointwise as a tuple's fields are, and by length where the strip leaves runs alone, through the certifier that judges them.
#[test]
fn two_list_literals_apart_in_an_element_or_in_length_are_impossible() {
    let list = |items: &[u64]| {
        Term::intrinsic(Intrinsic::List {
            element: Term::intrinsic(Intrinsic::NatType),
            items: items
                .iter()
                .map(|item| Term::intrinsic(Intrinsic::Nat(Nat::new(*item))))
                .collect(),
        })
    };

    for (label, actual, target) in [
        ("an element", list(&[0]), list(&[1])),
        ("a length", list(&[0]), list(&[1, 2])),
    ] {
        let lists = Term::intrinsic(Intrinsic::ListType(Term::intrinsic(Intrinsic::NatType)));
        let verdict = solve_indices(
            &mut certifier(),
            &indexed([lists]),
            &[actual],
            &[target],
            &[],
        )
        .expect("the certifier answers");

        assert!(matches!(verdict, Invert::Impossible), "{label}");
    }
}

/// Two literals of one structure are one value exactly where their fields are, as two tuples are: actuals `(P { u, v })` against targets `(P { 1, 2 })` solve `u := 1` and `v := 2`. The control is two literals of two structures, which no rule takes apart, and which solve nothing.
#[test]
fn two_literals_of_one_structure_are_taken_apart_field_by_field() {
    let mut certifier = certifier();
    let (u, v) = (Free::local(900, Some("u")), Free::local(901, Some("v")));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    certifier.assume(&u, &nat_type);
    certifier.assume(&v, &nat_type);
    let literal = |path: &str, fields: [Term; 2]| {
        Term::struct_at(
            Global::Authored(Authored::from([path])),
            Universes::default(),
            Vec::<Term>::new(),
            fields,
        )
    };
    let written = literal("P", [Term::free_var(&u), Term::free_var(&v)]);
    let structure = |path: &str| {
        Term::from(Subterm::StructType(StructType {
            name: Global::Authored(Authored::from([path])),
            universes: Universes::default(),
            params: Vec::new(),
        }))
    };

    for (target, solved) in [
        (
            literal("P", [nat(1), nat(2)]),
            vec![(u, nat(1)), (v, nat(2))],
        ),
        (literal("Q", [nat(1), nat(2)]), Vec::new()),
    ] {
        let Invert::Solved {
            variables: solutions,
            ..
        } = solve_indices(
            &mut certifier,
            &indexed([structure("P")]),
            slice::from_ref(&written),
            slice::from_ref(&target),
            &[],
        )
        .expect("the certifier answers")
        else {
            panic!("a reachable case was reported unreachable");
        };
        assert_eq!(solutions, solved, "against {target:?}");
    }
}

/// A variable met against a struct literal that holds it as a proper part is the cycle rule's clash, a literal being a layer injectivity takes apart: actuals `(w)` against targets `(W { (w, 0) })` make the case one no value reaches. The control holds an opaque function's value there, which may be `w` itself, and stands aside.
#[test]
fn a_variable_met_against_a_struct_literal_holding_it_is_a_cycle() {
    let mut certifier = certifier();
    let (w, f) = (Free::local(900, Some("w")), Free::local(901, Some("f")));
    let record = Global::Authored(Authored::from(["W"]));
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let structure = Term::from(Subterm::StructType(StructType {
        name: record,
        universes: Universes::default(),
        params: Vec::new(),
    }));
    // Whether a value of it is data is read off its declaration.
    certifier
        .declare_struct(
            &record,
            &StructDecl {
                universe_context: UniverseContext::default(),
                arity: Telescope::done(Telescope::build(
                    [(
                        Free::local(1, Some("next")),
                        Term::tuple_type([
                            (Free::local(2, None), structure.clone()),
                            (Free::local(3, None), Term::intrinsic(Intrinsic::NatType)),
                        ]),
                    )],
                    (),
                )),
                result_sort: GroundSort::Type(Level::constant(0)),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .expect("a name is declared once");
    certifier.assume(&w, &structure);
    let holding = |part: Term| {
        Term::struct_at(
            record,
            Universes::default(),
            Vec::<Term>::new(),
            [Term::tuple([part, nat(0)])],
        )
    };

    for (part, impossible) in [
        (Term::free_var(&w), true),
        (Term::apply(Term::free_var(&f), [Term::free_var(&w)]), false),
    ] {
        let outcome = solve_indices(
            &mut certifier,
            &indexed([structure.clone()]),
            &[Term::free_var(&w)],
            &[holding(part.clone())],
            &[],
        )
        .expect("the certifier answers");
        assert_eq!(
            matches!(outcome, Invert::Impossible),
            impossible,
            "{part:?}"
        );
    }
}

/// A proof between a variable and the value that holds it is no layer of the cycle rule: actuals `(x)` against targets `(T/c(Squash/c(x)))`, `Squash` a proposition, stand aside, since any two proofs are one and `x` may be the value itself. The control holds `x` with no proof between and is a cycle. It fails where the walk goes beneath a constructor without asking whether its family is relevant.
#[test]
fn a_variable_met_against_a_constructor_holding_it_beneath_a_proof_is_no_cycle() {
    let mut certifier = certifier();
    let family = |path: &str| Global::Authored(Authored::from([path]));
    let type_ =
        |path: &str| Term::induct_type(family(path), Vec::<Term>::new(), Vec::<Term>::new());
    for (path, held, sort) in [
        ("T", "Squash", GroundSort::Type(Level::zero())),
        ("Squash", "T", GroundSort::Prop(Level::zero())),
        ("L", "L", GroundSort::Type(Level::zero())),
    ] {
        certifier
            .declare_induct(&family(path), &single_payload(type_(held), sort))
            .expect("a name is declared once");
    }
    let built =
        |path: &str, payload: Term| Term::variant(family(path), Vec::<Term>::new(), "c", [payload]);
    let (x, l) = (Free::local(900, Some("x")), Free::local(901, Some("l")));
    certifier.assume(&x, &type_("T"));
    certifier.assume(&l, &type_("L"));

    for (path, variable, target, impossible) in [
        ("L", &l, built("L", Term::free_var(&l)), true),
        (
            "T",
            &x,
            built("T", built("Squash", Term::free_var(&x))),
            false,
        ),
    ] {
        let outcome = solve_indices(
            &mut certifier,
            &indexed([type_(path)]),
            &[Term::free_var(variable)],
            &[target],
            &[],
        )
        .expect("the certifier answers");
        assert_eq!(
            matches!(outcome, Invert::Impossible),
            impossible,
            "a variable of `{path}`"
        );
    }
}

/// The occurs check reads through the field reads equated so far, as it reads through the solutions: actuals `(p.0, q)` against targets `(f(q), g(p))` equate `p.0` with `f(q)`, and `q := g(p)` would then hand `p.0` a value that names its own root, so `q` stays unsolved and the field equation stands as found.
#[test]
fn a_variable_is_not_solved_to_a_value_a_field_equation_holds_it_in() {
    let mut certifier = certifier();
    let (p, q) = (Free::local(900, Some("p")), Free::local(901, Some("q")));
    let (f, g) = (Free::local(902, Some("f")), Free::local(903, Some("g")));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    certifier.assume(
        &p,
        &Term::tuple_type([(Free::local(904, Some("x")), nat_type.clone())]),
    );
    certifier.assume(&q, &nat_type);
    let read = Term::proj(Term::free_var(&p), 0);
    let applied = |head: &Free, argument: &Free| {
        Term::apply(Term::free_var(head), [Term::free_var(argument)])
    };

    let Invert::Solved { variables, fields } = solve_indices(
        &mut certifier,
        &indexed([nat_type.clone(), nat_type]),
        &[read.clone(), Term::free_var(&q)],
        &[applied(&f, &q), applied(&g, &p)],
        &[],
    )
    .expect("the certifier answers") else {
        panic!("a reachable case was reported unreachable");
    };
    assert!(variables.is_empty(), "{variables:?}");
    assert_eq!(fields, vec![(read, applied(&f, &q))]);
}

/// A root solved after one of its fields turns that field's equation into one between the solution's field and the value: actuals `((p.0, p))` against targets `((3, (5,)))` equate `p.0` with `3`, then solve `p := (5,)`, and `5 ~ 3` clashes, so the case is one no value reaches. The control's literal holds `3`, and the case stands with `p` solved and no field equation left.
#[test]
fn a_root_solved_after_its_field_turns_the_fields_equation() {
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    for (held, impossible) in [(5, true), (3, false)] {
        let mut certifier = certifier();
        let p = Free::local(900, Some("p"));
        let nat_type = Term::intrinsic(Intrinsic::NatType);
        let inner = Term::tuple_type([(Free::local(901, Some("x")), nat_type.clone())]);
        certifier.assume(&p, &inner);
        let actual = Term::tuple([Term::proj(Term::free_var(&p), 0), Term::free_var(&p)]);
        let target = Term::tuple([nat(3), Term::tuple([nat(held)])]);
        let outer = Term::tuple_type([
            (Free::local(902, Some("first")), nat_type),
            (Free::local(903, Some("second")), inner),
        ]);

        let outcome = solve_indices(&mut certifier, &indexed([outer]), &[actual], &[target], &[])
            .expect("the certifier answers");
        match (outcome, impossible) {
            (Invert::Impossible, true) => {}
            (Invert::Solved { variables, fields }, false) => {
                assert_eq!(variables, vec![(p, Term::tuple([nat(3)]))]);
                assert!(fields.is_empty(), "{fields:?}");
            }
            (_, impossible) => panic!("at ({held},): impossible should be {impossible}"),
        }
    }
}

/// A variable is solved only where its equation is homogeneous: over the indices `(A: Type, a: A, k: Nat)`, actuals `(f(c), m, n)` against targets `(Nat, 0, 1)` leave `f(c) ~ Nat` standing, so `m ~ 0` is between values of two types and `m` stays unsolved, while `n ~ 1`, whose type names nothing, is solved. Over `(A: Type, a: Nat, k: Nat)` the second index names nothing either, and `m` is solved too.
#[test]
fn a_standing_equation_holds_back_the_ones_whose_type_names_it() {
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let (f, c) = (Free::local(900, Some("f")), Free::local(901, Some("c")));
    let (m, n) = (Free::local(902, Some("m")), Free::local(903, Some("n")));
    let (a, k) = (Free::local(904, Some("A")), Free::local(905, Some("k")));
    let held = Term::apply(Term::free_var(&f), [Term::free_var(&c)]);

    for (label, named, solved) in [
        (
            "an index typed by the one before it",
            true,
            vec![(n, nat(1))],
        ),
        (
            "an index typed by none before it",
            false,
            vec![(m, nat(0)), (n, nat(1))],
        ),
    ] {
        let (second, type_of_m) = match named {
            true => (Term::free_var(&a), held.clone()),
            false => (nat_type.clone(), nat_type.clone()),
        };
        let mut certifier = certifier();
        certifier.assume(
            &f,
            &Term::func_type(
                [(Free::local(906, Some("x")), nat_type.clone())],
                Term::type_at(Level::constant(0)),
            ),
        );
        certifier.assume(&c, &nat_type);
        certifier.assume(&m, &type_of_m);
        certifier.assume(&n, &nat_type);
        let indices = Telescope::build(
            [
                (a, Term::type_at(Level::constant(0))),
                (Free::local(907, Some("a")), second),
                (k, nat_type.clone()),
            ],
            (),
        );

        let Invert::Solved { variables, .. } = solve_indices(
            &mut certifier,
            &indices,
            &[held.clone(), Term::free_var(&m), Term::free_var(&n)],
            &[nat_type.clone(), nat(0), nat(1)],
            &[],
        )
        .expect("the certifier answers") else {
            panic!("{label}: a reachable case was reported unreachable");
        };
        assert_eq!(variables, solved, "{label}");
    }
}

/// A literal taken apart against a call is one equation per slot, each solved as any is, and a variable at a sort keeps only a value its sort holds there too: `(A) ~ g(c)`, `g` returning a record whose one field is declared at `Type 5`, is `A ~ g(c).0`, whose value's sort is `Type 5`. Assumed at `Type 5`, `A` holds it and is solved; assumed at `Type 0` it does not, and the slot stands.
#[test]
fn a_slot_a_literal_is_taken_apart_at_keeps_only_a_value_its_variable_holds() {
    let (g, c, a) = (
        Free::local(900, Some("g")),
        Free::local(901, Some("c")),
        Free::local(902, Some("A")),
    );
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let call = Term::apply(Term::free_var(&g), [Term::free_var(&c)]);

    for (declared, solved) in [(5, true), (0, false)] {
        let mut certifier = certifier();
        certifier.assume(
            &g,
            &Term::func_type(
                [(Free::local(903, Some("x")), nat_type.clone())],
                Term::tuple_type([(
                    Free::local(904, Some("T")),
                    Term::type_at(Level::constant(5)),
                )]),
            ),
        );
        certifier.assume(&c, &nat_type);
        certifier.assume(&a, &Term::type_at(Level::constant(declared)));

        let returned = Term::tuple_type([(
            Free::local(905, Some("T")),
            Term::type_at(Level::constant(5)),
        )]);
        let Invert::Solved { variables, .. } = solve_indices(
            &mut certifier,
            &indexed([returned]),
            &[Term::tuple([Term::free_var(&a)])],
            slice::from_ref(&call),
            &[],
        )
        .expect("the certifier answers") else {
            panic!("at {declared}: a reachable case was reported unreachable");
        };
        let expected = match solved {
            true => vec![(a, Term::proj(call.clone(), 0))],
            false => Vec::new(),
        };
        assert_eq!(variables, expected, "at {declared}");
    }
}

/// A pair met a second time stands where the equation that unified it does, and so does every equation it is a part of. Over the indices `(s: {Type}, t: {{Type}}, a: t.0.0, k: Nat)`, the actuals `(S, (S,), m, n)` and the targets `(T, (T,), 0, 1)`, where `S` is `(f(c),)` and `T` is `(Nat,)`, leave `f(c) ~ Nat` standing in the first index and in the second, so `m ~ 0`, whose type names the second, is between values of two types and `m` stays unsolved. It does whether `S` and `T` are one node at both places, where the second is answered as the pair it is, or are built anew.
#[test]
fn a_pair_met_again_stands_in_every_equation_that_holds_it() {
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let (f, c) = (Free::local(900, Some("f")), Free::local(901, Some("c")));
    let (m, n) = (Free::local(902, Some("m")), Free::local(903, Some("n")));
    let t = Free::local(904, Some("t"));
    let held = Term::apply(Term::free_var(&f), [Term::free_var(&c)]);
    let one = |id: u64, type_: Term| Term::tuple_type([(Free::local(id, None), type_)]);
    let sort = Term::type_at(Level::constant(0));

    for (label, is_shared) in [("one node", true), ("a node built anew", false)] {
        let mut certifier = certifier();
        certifier.assume(
            &f,
            &Term::func_type(
                [(Free::local(905, Some("x")), nat_type.clone())],
                sort.clone(),
            ),
        );
        certifier.assume(&c, &nat_type);
        certifier.assume(&m, &held);
        certifier.assume(&n, &nat_type);
        let indices = Telescope::build(
            [
                (Free::local(906, Some("s")), one(907, sort.clone())),
                (t, one(908, one(909, sort.clone()))),
                (
                    Free::local(910, Some("a")),
                    Term::proj(Term::proj(Term::free_var(&t), 0), 0),
                ),
                (Free::local(911, Some("k")), nat_type.clone()),
            ],
            (),
        );
        let (first, first_case) = (Term::tuple([held.clone()]), Term::tuple([nat_type.clone()]));
        let (second, second_case) = match is_shared {
            true => (first.clone(), first_case.clone()),
            false => (Term::tuple([held.clone()]), Term::tuple([nat_type.clone()])),
        };

        let Invert::Solved { variables, .. } = solve_indices(
            &mut certifier,
            &indices,
            &[
                first,
                Term::tuple([second]),
                Term::free_var(&m),
                Term::free_var(&n),
            ],
            &[first_case, Term::tuple([second_case]), nat(0), nat(1)],
            &[],
        )
        .expect("the certifier answers") else {
            panic!("{label}: a reachable case was reported unreachable");
        };
        assert_eq!(variables, vec![(n, nat(1))], "{label}");
    }
}

/// An equation held along many paths is counted once by each of its holders: sixty-four pairs, each holding the one beneath it twice, over an equation that is set aside, taken up again once `n` is solved and set aside again, are inverted at the cost of the pairs and not of the paths to the top, which are two to the sixty-fourth.
#[test]
fn an_equation_held_along_many_paths_is_counted_once_a_holder() {
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
    let (f, c) = (Free::local(900, Some("f")), Free::local(901, Some("c")));
    let n = Free::local(902, Some("n"));
    let sort = Term::type_at(Level::constant(0));
    let mut certifier = certifier();
    certifier.assume(
        &f,
        &Term::func_type(
            [(Free::local(903, Some("x")), nat_type.clone())],
            sort.clone(),
        ),
    );
    certifier.assume(&c, &nat_type);
    certifier.assume(&n, &nat_type);

    let mut actual = Term::apply(Term::free_var(&f), [Term::free_var(&c)]);
    let mut target = nat_type.clone();
    let mut type_ = sort;
    for _ in 0..64 {
        actual = Term::tuple([actual.clone(), actual]);
        target = Term::tuple([target.clone(), target]);
        type_ = Term::tuple_type([
            (Free::local(904, None), type_.clone()),
            (Free::local(905, None), type_),
        ]);
    }

    let Invert::Solved { variables, .. } = solve_indices(
        &mut certifier,
        &indexed([type_, nat_type]),
        &[actual, Term::free_var(&n)],
        &[target, one.clone()],
        &[],
    )
    .expect("the certifier answers") else {
        panic!("a reachable case was reported unreachable");
    };
    assert_eq!(variables, vec![(n, one)]);
}

/// An equation held back frees its variable for the ones after it. Over the indices `(s: {Type}, t: {{Type}}, a: t.0.0, b: Nat, k: Nat)`, the actuals `(S, (S,), m, m, m)` and the targets `(T, (T,), g(v), 0, 1)`, where `S` is `(Nat,)` and `T` is `(f(c),)`, leave `Nat ~ f(c)` standing in the first index and in the second, so `m ~ g(v)`, whose type names the second, solves nothing, `m ~ 0` does, and `0 ~ 1` makes the case one no value reaches. With `0` for the `1` the case stands and `m` is `0`. Both hold whether `S` and `T` are one node at both places or are built anew.
#[test]
fn a_variable_an_equation_held_back_leaves_is_solved_by_the_next() {
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let (f, c) = (Free::local(900, Some("f")), Free::local(901, Some("c")));
    let (g, v) = (Free::local(902, Some("g")), Free::local(903, Some("v")));
    let (m, t) = (Free::local(904, Some("m")), Free::local(905, Some("t")));
    let applied = |head: &Free, argument: &Free| {
        Term::apply(Term::free_var(head), [Term::free_var(argument)])
    };
    let one = |id: u64, type_: Term| Term::tuple_type([(Free::local(id, None), type_)]);
    let sort = Term::type_at(Level::constant(0));
    let function =
        |answer: Term| Term::func_type([(Free::local(906, Some("x")), nat_type.clone())], answer);

    let mut answers = Vec::new();
    for is_shared in [true, false] {
        for last in [1, 0] {
            let mut certifier = certifier();
            certifier.assume(&f, &function(sort.clone()));
            certifier.assume(&c, &nat_type);
            certifier.assume(&g, &function(applied(&f, &c)));
            certifier.assume(&v, &nat_type);
            certifier.assume(&m, &nat_type);
            let indices = Telescope::build(
                [
                    (Free::local(907, Some("s")), one(908, sort.clone())),
                    (t, one(909, one(910, sort.clone()))),
                    (
                        Free::local(911, Some("a")),
                        Term::proj(Term::proj(Term::free_var(&t), 0), 0),
                    ),
                    (Free::local(912, Some("b")), nat_type.clone()),
                    (Free::local(913, Some("k")), nat_type.clone()),
                ],
                (),
            );
            let first = Term::tuple([nat_type.clone()]);
            let first_case = Term::tuple([applied(&f, &c)]);
            let (second, second_case) = match is_shared {
                true => (first.clone(), first_case.clone()),
                false => (
                    Term::tuple([nat_type.clone()]),
                    Term::tuple([applied(&f, &c)]),
                ),
            };

            let outcome = solve_indices(
                &mut certifier,
                &indices,
                &[
                    first,
                    Term::tuple([second]),
                    Term::free_var(&m),
                    Term::free_var(&m),
                    Term::free_var(&m),
                ],
                &[
                    first_case,
                    Term::tuple([second_case]),
                    applied(&g, &v),
                    nat(0),
                    nat(last),
                ],
                &[],
            )
            .expect("the certifier answers");
            let solved = match outcome {
                Invert::Solved { variables, .. } => Some(variables),
                Invert::Impossible => None,
            };
            answers.push((is_shared, last, solved));
        }
    }

    assert_eq!(
        answers,
        vec![
            (true, 1, None),
            (true, 0, Some(vec![(m, nat(0))])),
            (false, 1, None),
            (false, 0, Some(vec![(m, nat(0))])),
        ]
    );
}

/// A problem reads a pair of indices once however it was built: two lists of sixty-four elements alike at no place, met at two index positions, spend what they spend at one node each and what they spend with every part written out again. The control meets them at one position and spends less than two readings would, so the second is what is spared.
#[test]
fn a_pair_met_again_is_read_once_however_it_was_built() {
    let element = Term::intrinsic(Intrinsic::NatType);
    let list = |name: &Free| {
        let single = Term::intrinsic(Intrinsic::List {
            element: element.clone(),
            items: vec![Term::free_var(name)].into(),
        });
        (0..6).fold(single, |below, _| {
            Term::intrinsic(Intrinsic::list_concat(
                element.clone(),
                [below.clone(), below],
            ))
        })
    };
    let (x, y) = (Free::local(900, Some("x")), Free::local(901, Some("y")));
    let spent = |actuals: &[Term], targets: &[Term]| {
        let mut certifier = certifier();
        for name in [&x, &y] {
            certifier.assume(name, &element);
        }
        let outcome = invert_indices(&mut certifier, None, actuals, targets, &[])
            .expect("the budget reads the lists");
        assert!(matches!(outcome, Invert::Solved { .. }));

        certifier.consumed().units()
    };

    let (actual, target) = (list(&x), list(&y));
    let shared = spent(
        &[actual.clone(), actual.clone()],
        &[target.clone(), target.clone()],
    );
    let apart = spent(&[list(&x), list(&x)], &[list(&y), list(&y)]);
    let once = spent(&[actual], &[target]);

    assert_eq!(shared, apart);
    assert_eq!(shared, once);
    assert!(once > 64 * 3, "each element is paid for: {once}");
}
