//! Parked goals: retried under the refinements and binders they parked under, woken by their type's solution, and resumed in the direction they parked in.

use {
    crate::convert::{convert_under, test_support::*},
    crate::*,
    curios_analysis::By,
    curios_common::Plicity,
    curios_core::{
        Atom, Build, Constructors, GroundSort, InductDecl, Intrinsic, Level, MetavarId, Telescope,
        Term, UniverseContext, test_support::BuildMatch,
    },
    curios_surface::embed,
    std::rc::Rc,
};

/// The types of a comparison whose own say nothing here.
fn numbers() -> Sides {
    Sides {
        inferred: nat_type(),
        expected: nat_type(),
        annotation: false,
    }
}

// === Parked-constraint retries ==============================================

#[test]
fn parked_goals_retry_under_their_frozen_refinements() {
    let mut context = context();
    let b = context.fresh(Some("b"));

    // Park (inside an arm-like frame) a goal that converts only through the frame's counterfactual refinement: `b` reduces to `Nat` via `refine`, not via any definition.
    context.with_frame(|context| {
        context.assume(&b, &Term::type_ground());
        context.refine(&b, &nat_type());
        context.park(
            ParkedWork::Conversion {
                problem: Problem {
                    by: By::sort(),
                    this: Term::free_var(&b),
                    that: nat_type(),
                    binders: Binders::default(),
                    pairs: Pairs::default(),
                    relation: Relation::Equal,
                    flow: None,
                },
                types: Rc::new(numbers()),
                site: None,
            },
            embed(&Term::free_var(&b)),
        );
    });

    // The frame is gone; the drain retries under the frozen one, where the refinement still holds and the goal converts.
    assert!(context.drain_parked().is_ok());
}

// A parked conversion watches the type it is compared at as it watches its two sides: postponed because that type is unsolved, it is woken where the type's metavariable is solved and does not wait for the drain's last sweep.
#[test]
fn a_parked_goal_is_woken_by_its_types_solution() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_ground());
    context.park(
        ParkedWork::Conversion {
            problem: Problem {
                by: By::Type(Term::hole(0)),
                this: nat(1),
                that: nat(1),
                binders: Binders::default(),
                pairs: Pairs::default(),
                relation: Relation::Equal,
                flow: None,
            },
            types: Rc::new(numbers()),
            site: None,
        },
        embed(&nat(1)),
    );
    assert!(context.wake_parked().is_empty());

    context.solve_metavar(MetavarId(0), nat_type());

    assert_eq!(context.wake_parked().len(), 1);
}

#[test]
fn parked_goals_without_their_refinement_mismatch() {
    let mut context = context();
    let b = context.fresh(Some("b"));

    // Control: the same goal parked without the refinement cannot convert, and the drain reports it at its origin.
    context.with_frame(|context| {
        context.assume(&b, &Term::type_ground());
        context.park(
            ParkedWork::Conversion {
                problem: Problem {
                    by: By::sort(),
                    this: Term::free_var(&b),
                    that: nat_type(),
                    binders: Binders::default(),
                    pairs: Pairs::default(),
                    relation: Relation::Equal,
                    flow: None,
                },
                types: Rc::new(numbers()),
                site: None,
            },
            embed(&Term::free_var(&b)),
        );
    });

    let refused = context.drain_parked().unwrap_err().shown(&mut context);
    assert!(
        matches!(refused.raised(), Error::TypeMismatch { .. }),
        "{refused:?}"
    );
}

/// A goal conversion surrenders is retried under the binders it was posed under. Two eliminations of one scrutinee hand on, in their arm, a proof the arm binds: one through an elimination stuck on an unsolved metavariable, at a type the same metavariable decides, the other the arm's second proof. No type says what the pair is while the metavariable is unsolved, so it is surrendered as blocked; once it is solved the first side reduces to the arm's first proof, and the two are one by the proposition the arm's binders were opened at. Retried under no binder they are two labels nothing types, and stay apart — which is what the verdict would be, following whether the goal parked, were the binders kept anywhere but with the goal.
#[test]
fn a_goal_surrendered_under_a_binder_is_retried_under_it() {
    let mut context = context();
    let family = |context: &mut Context, path: &str, constructors, sort| {
        context
            .register_induct(
                &nominal(path),
                InductDecl::new(
                    UniverseContext::empty(),
                    Telescope::done(Telescope::done(())),
                    constructors,
                    sort,
                    true,
                ),
            )
            .unwrap();

        Term::induct_type(nominal(path), Vec::<Term>::new(), Vec::<Term>::new())
    };
    // `induct P : Prop` and `induct Pair : Type | two(a : P, b : P)`.
    let proposition = family(
        &mut context,
        "P",
        Constructors::default(),
        GroundSort::Prop(Level::zero()),
    );
    let (a, b) = (context.fresh(Some("a")), context.fresh(Some("b")));
    let pair = family(
        &mut context,
        "Pair",
        Vec::from([(
            Atom::from("two"),
            curios_core::test_support::case(
                0,
                Telescope::build(
                    [(a, proposition.clone()), (b, proposition.clone())],
                    Vec::new(),
                ),
                vec![Plicity::Explicit, Plicity::Explicit],
            ),
        )])
        .try_into()
        .unwrap(),
        GroundSort::Type(Level::zero()),
    );
    let scrutinee = context.fresh(Some("t"));
    context.assume(&scrutinee, &pair);
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type());

    // `match t | two(a, b) => (<handed on>, 1) end`, at the ambient `{P, Nat}`.
    let (x, y) = (context.fresh(Some("x")), context.fresh(Some("y")));
    let result = Term::tuple_type([(x, proposition.clone()), (y, nat_type())]);
    let handing_on = |context: &mut Context, through_the_hole: bool| {
        let (a, b) = (context.fresh(Some("a")), context.fresh(Some("b")));
        // `match ?0 | 0 => a | pred + 1 => a end` at `match ?0 | 0 => P | pred + 1 => P end`, both stuck until the metavariable is solved.
        let pred = context.fresh(Some("pred"));
        let handed = match through_the_hole {
            true => Term::nat_match(
                Term::hole(0),
                Term::nat_match(
                    Term::hole(0),
                    Term::prop(),
                    proposition.clone(),
                    &pred,
                    proposition.clone(),
                ),
                Term::free_var(&a),
                &pred,
                Term::free_var(&a),
            ),
            false => Term::free_var(&b),
        };

        Term::induct_match(
            nominal("Two"),
            Term::free_var(&scrutinee),
            result.clone(),
            [("two", vec![a, b], Term::tuple([handed, nat(1)]))],
        )
    };
    let (this, that) = (
        handing_on(&mut context, true),
        handing_on(&mut context, false),
    );

    let Ok(Outcome::Blocked(goals)) = convert_under(
        &mut context,
        &Binders::default(),
        &Pairs::default(),
        &By::Lookup,
        &this,
        &that,
    ) else {
        panic!("a pair stuck on an unsolved metavariable was decided");
    };
    let [goal] = &goals[..] else {
        panic!(
            "one goal is stuck on the metavariable, and {} were surrendered",
            goals.len()
        );
    };
    context.solve_metavar(MetavarId(0), nat(0));

    assert!(matches!(
        convert_under(
            &mut context,
            &goal.binders,
            &goal.pairs,
            &goal.by,
            &goal.this,
            &goal.that
        ),
        Ok(Outcome::Converts)
    ));
    assert!(matches!(
        convert_under(
            &mut context,
            &Binders::default(),
            &Pairs::default(),
            &goal.by,
            &goal.this,
            &goal.that
        ),
        Ok(Outcome::Mismatch(_))
    ));
}

// A goal parked at below resumes at below. `Type 0 ≤ ?0` waits on `?0`; solved to `Type 1`, the retry finds `Type 0` below it, where an equation would compare the two levels and refuse.
#[test]
fn a_goal_parked_at_below_resumes_at_below() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_at(Level::constant(2)));
    context.park(
        ParkedWork::Conversion {
            problem: Problem {
                by: By::sort(),
                this: Term::type_ground(),
                that: Term::hole(0),
                binders: Binders::default(),
                pairs: Pairs::default(),
                relation: Relation::Below,
                flow: None,
            },
            types: Rc::new(numbers()),
            site: None,
        },
        embed(&Term::hole(0)),
    );
    context.solve_metavar(MetavarId(0), Term::type_at(Level::constant(1)));

    assert!(context.drain_parked().is_ok());
}

// Control: the same goal parked as an equation is refused once `?0` is `Type 1`.
#[test]
fn a_goal_parked_at_equal_resumes_at_equal() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_at(Level::constant(2)));
    context.park(
        ParkedWork::Conversion {
            problem: Problem {
                by: By::sort(),
                this: Term::type_ground(),
                that: Term::hole(0),
                binders: Binders::default(),
                pairs: Pairs::default(),
                relation: Relation::Equal,
                flow: None,
            },
            types: Rc::new(numbers()),
            site: None,
        },
        embed(&Term::hole(0)),
    );
    context.solve_metavar(MetavarId(0), Term::type_at(Level::constant(1)));

    let refused = context.drain_parked().unwrap_err().shown(&mut context);
    assert!(
        matches!(refused.raised(), Error::UniverseInconsistency { .. }),
        "{refused:?}"
    );
}

/// A literal beside a side a lookup types at another type is apart from it, except where a metavariable holds that side stuck: it may yet reduce to the literal, so the pair waits. `match ?0 | 0 => () | pred + 1 => () end` at `match c | false => Nat | true => {} end`, a type that stays stuck, is `()` once `?0` is solved. The control is the same elimination on a variable, which is apart from the literal outright.
#[test]
fn a_literal_waits_for_a_side_a_metavariable_holds_stuck() {
    let mut context = context();
    let [c, n, pred] = ["c", "n", "pred"].map(|name| context.fresh(Some(name)));
    context.assume(&c, &Term::intrinsic(Intrinsic::BoolType));
    context.assume(&n, &nat_type());
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type());
    let unit = Term::tuple(Vec::<Term>::new());
    let eliminated = |scrutinee: Term| {
        let revealed = Term::bool_match(
            Term::free_var(&c),
            Term::type_ground(),
            nat_type(),
            Term::tuple_type_unit(),
        );

        Term::nat_match(scrutinee, revealed, unit.clone(), &pred, unit.clone())
    };
    let compared = |context: &mut Context, this: &Term| {
        convert_under(
            context,
            &Binders::default(),
            &Pairs::default(),
            &By::Lookup,
            this,
            &unit,
        )
    };

    let waiting = eliminated(Term::hole(0));
    assert!(matches!(
        compared(&mut context, &waiting),
        Ok(Outcome::Blocked(_))
    ));
    assert!(matches!(
        compared(&mut context, &eliminated(Term::free_var(&n))),
        Ok(Outcome::Mismatch(_))
    ));

    context.solve_metavar(MetavarId(0), nat(0));
    assert!(matches!(
        compared(&mut context, &waiting),
        Ok(Outcome::Converts)
    ));
}
