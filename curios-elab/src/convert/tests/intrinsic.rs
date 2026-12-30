//! Congruence through every intrinsic operand, and the carriers that compare element-wise.

use {
    crate::convert::test_support::*,
    crate::*,
    curios_core::{
        Build, Free, Intrinsic, Level, MetavarId, MetavarOrigin, Nat, Subterm, Term, UniverseRole,
        Variance,
    },
    curios_num::Binary,
};

/// A question asked again with nothing written since is answered from what it was answered, at the one transition every question spends: the comparison is made once.
#[test]
fn a_question_asked_again_in_a_quiet_stretch_costs_a_transition() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));
    context.assume(&x, &Term::intrinsic(Intrinsic::NatType));
    context.assume(&y, &Term::intrinsic(Intrinsic::NatType));
    let sum = |left: &Free, right: &Free| {
        Term::intrinsic(Intrinsic::nat_add(
            Term::intrinsic(Intrinsic::nat_mul(
                Term::free_var(left),
                Term::free_var(right),
            )),
            Term::free_var(right),
        ))
    };
    let (this, that) = (sum(&x, &y), sum(&y, &x));

    let before = context.consumed().units();
    assert_eq!(same_uncommitted(&mut context, &this, &that), Ok(false));
    let first = context.consumed().units() - before;
    assert_eq!(same_uncommitted(&mut context, &that, &this), Ok(false));
    let second = context.consumed().units() - before - first;

    assert_eq!(second, 1, "the second asking spends its transition alone");
    assert!(
        first > second,
        "where the first made the comparison: {first}"
    );

    // A write ends the stretch, what a verdict read being free to have changed: the comparison is made again, over the reducts the first left.
    let z = context.fresh(Some("z"));
    context.assume(&z, &Term::intrinsic(Intrinsic::NatType));
    let spent = context.consumed().units();
    assert_eq!(same_uncommitted(&mut context, &this, &that), Ok(false));
    assert!(context.consumed().units() - spent > second);
}

/// A refusal answers each pair it was reached through, and not the pair asked about alone: of two operations stacked sixty high and apart at the foot, a story more is told apart off the stories beneath it, at one cost however many they are, where the first asking walked to the foot.
#[test]
fn a_refusal_answers_every_pair_it_was_reached_through() {
    let mut context = context();
    let [x, y, by] = ["x", "y", "by"].map(|hint| {
        let name = context.fresh(Some(hint));
        context.assume(&name, &Term::intrinsic(Intrinsic::NatType));
        Term::free_var(&name)
    });
    let story = |under: &Term| Term::intrinsic(Intrinsic::nat_mul(under.clone(), by.clone()));
    let stacked =
        |foot: &Term, height: usize| (0..height).fold(foot.clone(), |foot, _| story(&foot));
    let (mut this, mut that) = (stacked(&x, 60), stacked(&y, 60));

    let mut asked = |this: &Term, that: &Term| {
        let before = context.consumed().units();
        assert_eq!(same_uncommitted(&mut context, this, that), Ok(false));
        context.consumed().units() - before
    };
    let walked = asked(&this, &that);
    let costs = [(); 3].map(|()| {
        (this, that) = (story(&this), story(&that));
        asked(&this, &that)
    });

    assert_eq!(costs, [costs[0]; 3], "a story more costs one story");
    assert!(
        costs[0] * 10 < walked,
        "where the first asking walked sixty: {} against {walked}",
        costs[0]
    );
}

#[test]
fn intrinsic_nat_add_recurses_into_operands() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    let this = func(
        [&x],
        Subterm::Intrinsic(Intrinsic::nat_add(
            Term::free_var(&x),
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))),
        )),
    );

    let that = func(
        [&y],
        Subterm::Intrinsic(Intrinsic::nat_add(
            Term::free_var(&y),
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))),
        )),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_flt_neg_recurses_into_operand() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    let this = func(
        [&x],
        Subterm::Intrinsic(Intrinsic::flt_neg(Term::free_var(&x))),
    );

    let that = func(
        [&y],
        Subterm::Intrinsic(Intrinsic::flt_neg(Term::free_var(&y))),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_nat_to_int_recurses_into_operand() {
    let mut context = context();

    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));
    let this = func(
        [&x],
        Subterm::Intrinsic(Intrinsic::nat_to_int(Term::free_var(&x))),
    );
    let that = func(
        [&y],
        Subterm::Intrinsic(Intrinsic::nat_to_int(Term::free_var(&y))),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_list_compares_element_wise() {
    let mut context = context();

    let this = Subterm::Intrinsic(Intrinsic::List {
        element: Term::intrinsic(Intrinsic::NatType),
        items: vec![
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))).into(),
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(2usize))).into(),
        ]
        .into(),
    })
    .into();

    let that = Subterm::Intrinsic(Intrinsic::List {
        element: Term::intrinsic(Intrinsic::NatType),
        items: vec![
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))).into(),
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(2usize))).into(),
        ]
        .into(),
    })
    .into();

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_list_rejects_different_lengths() {
    let mut context = context();

    let this = Subterm::Intrinsic(Intrinsic::List {
        element: Term::intrinsic(Intrinsic::NatType),
        items: vec![Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))).into()].into(),
    })
    .into();

    let that = Subterm::Intrinsic(Intrinsic::List {
        element: Term::intrinsic(Intrinsic::NatType),
        items: vec![
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))).into(),
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(2usize))).into(),
        ]
        .into(),
    })
    .into();

    assert_eq!(conv(&mut context, &this, &that), Ok(false));
}

#[test]
fn intrinsic_bytes_type_is_equal_to_itself() {
    let mut context = context();

    let this = Subterm::Intrinsic(Intrinsic::BytesType).into();
    let that = Subterm::Intrinsic(Intrinsic::BytesType).into();

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_bytes_literal_compares_bytes() {
    let mut context = context();

    assert_eq!(
        conv(
            &mut context,
            &Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![1, 2]))).into(),
            &Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![1, 2]))).into(),
        ),
        Ok(true)
    );

    assert_eq!(
        conv(
            &mut context,
            &Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![1, 2]))).into(),
            &Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![1, 3]))).into(),
        ),
        Ok(false)
    );
}

#[test]
fn intrinsic_bytes_len_recurses_into_operand() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    let this = func(
        [&x],
        Subterm::Intrinsic(Intrinsic::bytes_len(Term::free_var(&x))),
    );
    let that = func(
        [&y],
        Subterm::Intrinsic(Intrinsic::bytes_len(Term::free_var(&y))),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_bytes_get_recurses_into_operands() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let a = context.fresh(Some("a"));
    let y = context.fresh(Some("y"));
    let b = context.fresh(Some("b"));

    let this = func(
        [&x],
        func(
            [&a],
            Subterm::Intrinsic(Intrinsic::bytes_get(
                Term::free_var(&x),
                Term::free_var(&a),
                qed(),
            )),
        ),
    );

    let that = func(
        [&y],
        func(
            [&b],
            Subterm::Intrinsic(Intrinsic::bytes_get(
                Term::free_var(&y),
                Term::free_var(&b),
                qed(),
            )),
        ),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

#[test]
fn intrinsic_bytes_concat_recurses_into_operands() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let a = context.fresh(Some("a"));
    let y = context.fresh(Some("y"));
    let b = context.fresh(Some("b"));

    let this = func(
        [&x],
        func(
            [&a],
            Subterm::Intrinsic(Intrinsic::bytes_concat([
                Term::free_var(&x),
                Term::free_var(&a),
            ])),
        ),
    );

    let that = func(
        [&y],
        func(
            [&b],
            Subterm::Intrinsic(Intrinsic::bytes_concat([
                Term::free_var(&y),
                Term::free_var(&b),
            ])),
        ),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

// A concatenation computes on its first operand, so one standing last is read after the operands before it and is the flat spelling, past heads apart as they stand that conversion holds one, a call at `n + m` and one at a call that comes to it. One standing first is no part of the flat run: its regrouping is `/std`'s `List/concat/assoc`, and no step. `curios_cert`'s twin shares the name.
#[test]
fn a_concatenation_standing_last_converts_with_its_flat_spelling_past_unlike_heads() {
    let mut context = context();
    let g = context.fresh(Some("g"));
    let n = context.fresh(Some("n"));
    let m = context.fresh(Some("m"));
    let t = context.fresh(Some("t"));
    let h = context.fresh(Some("h"));

    let sum = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), Term::free_var(&m)));
    let x = context.fresh(Some("x"));
    let respelled = Term::apply(
        Term::func(
            [(x, nat_type())],
            Term::intrinsic(Intrinsic::nat_add(Term::free_var(&x), Term::free_var(&m))),
        ),
        [Term::free_var(&n)],
    );
    let head = |argument: &Term| Term::apply(Term::free_var(&g), [argument.clone()]);
    let single = Term::intrinsic(Intrinsic::List {
        element: nat_type(),
        items: vec![Term::free_var(&h)].into(),
    });
    let cat = |operands: Vec<Term>| Term::intrinsic(Intrinsic::list_concat(nat_type(), operands));

    let last = cat(vec![
        head(&sum),
        cat(vec![Term::free_var(&t), single.clone()]),
    ]);
    let first = cat(vec![
        cat(vec![head(&sum), Term::free_var(&t)]),
        single.clone(),
    ]);
    let flat = cat(vec![head(&respelled), Term::free_var(&t), single]);

    assert_eq!(
        conv(
            &mut context,
            &func([&g, &n, &m, &t, &h], last),
            &func([&g, &n, &m, &t, &h], flat.clone()),
        ),
        Ok(true)
    );
    assert_eq!(
        conv(
            &mut context,
            &func([&g, &n, &m, &t, &h], first),
            &func([&g, &n, &m, &t, &h], flat),
        ),
        Ok(false)
    );
}

#[test]
fn intrinsic_bytes_slice_recurses_into_operands() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let a = context.fresh(Some("a"));
    let p = context.fresh(Some("p"));
    let y = context.fresh(Some("y"));
    let b = context.fresh(Some("b"));
    let q = context.fresh(Some("q"));

    let this = func(
        [&x],
        func(
            [&a],
            func(
                [&p],
                Subterm::Intrinsic(Intrinsic::bytes_slice(
                    Term::free_var(&x),
                    Term::free_var(&a),
                    Term::free_var(&p),
                    qed(),
                )),
            ),
        ),
    );

    let that = func(
        [&y],
        func(
            [&b],
            func(
                [&q],
                Subterm::Intrinsic(Intrinsic::bytes_slice(
                    Term::free_var(&y),
                    Term::free_var(&b),
                    Term::free_var(&q),
                    qed(),
                )),
            ),
        ),
    );

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
}

// A `Bool` connective steps as its definition does, a match on its first operand, and stands as written where that operand is stuck: absorption's shape is apart from the bare term it equals at every assignment, a law of `/std`'s, and a disjunction whose first operand is `false` is its second. The certifier's twin shares the name.
#[test]
fn a_bool_tree_converts_with_the_bare_term_only_where_its_definition_steps_to_it() {
    let mut context = context();
    let (b, c) = (
        Term::free_var(&context.fresh(Some("b"))),
        Term::free_var(&context.fresh(Some("c"))),
    );
    let truth = |value: bool| Term::intrinsic(Intrinsic::Bool(value));
    let or = |left: Term, right: Term| {
        Term::bool_match(
            left,
            Term::intrinsic(Intrinsic::BoolType),
            right,
            truth(true),
        )
    };
    let absorbed = or(b.clone(), Term::conjoined(b.clone(), c));
    let stepped = or(truth(false), b.clone());

    assert_eq!(conv(&mut context, &absorbed, &b), Ok(false));
    assert_eq!(conv(&mut context, &b, &absorbed), Ok(false));
    assert_eq!(conv(&mut context, &stepped, &b), Ok(true));
}

/// Two applications of one `Nat`-valued operation are one number where conversion holds their operands one. Over `Wrap`, invariant in its level, `len(Wrap.{0}(Nat))` and `len(Wrap.{1}(Nat))` are not, their instances decided apart, and `len(Wrap.{u}(Nat))`, its level open, is one with `len(Wrap.{0}(Nat))` by joining `u` to `0`, a constraint the declaration's close decides as it decides every other (`variance`'s suite). The control is two different operands at one instance, which are apart. The certifier's twin of this proposition shares the name.
#[test]
fn one_operation_is_one_number_where_conversion_holds_its_operands_one() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Invariant);
    let length = |level: Level, carrier: Term| {
        Term::intrinsic(Intrinsic::bytes_len(Term::induct_type_at(
            nominal("Wrap"),
            [level],
            [carrier],
            Vec::<Term>::new(),
        )))
    };
    let open = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));

    assert_ne!(
        conv(
            &mut context,
            &length(Level::constant(0), nat_type()),
            &length(Level::constant(1), nat_type())
        ),
        Ok(true)
    );
    assert_eq!(
        conv(
            &mut context,
            &length(open, nat_type()),
            &length(Level::constant(0), nat_type())
        ),
        Ok(true)
    );
    assert_eq!(
        conv(
            &mut context,
            &length(Level::constant(0), nat_type()),
            &length(Level::constant(0), Term::intrinsic(Intrinsic::BoolType))
        ),
        Ok(false)
    );
}

/// What two lists lead with: `[?0, ..?1]` against a longer literal pairs the one written element and leaves the tail what the literal has left, where the congruence would compare a run of one element with a run of three and stop at their lengths.
#[test]
fn a_lists_unknown_tail_is_solved_to_what_a_longer_literal_has_left() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type());
    context.birth_metavar(
        MetavarId(1),
        Vec::new(),
        Term::intrinsic(Intrinsic::ListType(nat_type())),
    );

    let literal = |items: Vec<Term>| {
        Term::intrinsic(Intrinsic::List {
            element: nat_type(),
            items: items.into(),
        })
    };
    let cons = Term::intrinsic(Intrinsic::list_concat(
        nat_type(),
        [literal(vec![Term::hole(0)]), Term::hole(1)],
    ));

    assert_eq!(
        conv(&mut context, &cons, &literal(vec![nat(1), nat(2), nat(3)])),
        Ok(true)
    );
    assert_eq!(context.metavar_solution(MetavarId(0)), Some(&nat(1)));
    assert_eq!(
        context.metavar_solution(MetavarId(1)),
        Some(&literal(vec![nat(2), nat(3)]))
    );
}

/// The same split against a concatenation: the tail is everything past the first element, the literal's other element and the two operands behind it.
#[test]
fn a_lists_unknown_tail_is_solved_past_a_longer_prefix_and_a_concatenation() {
    let mut context = context();
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));
    let list_type = Term::intrinsic(Intrinsic::ListType(nat_type()));
    context.assume(&a, &list_type);
    context.assume(&b, &list_type);
    let scope = vec![(a, list_type.clone()), (b, list_type.clone())];
    context.birth_metavar(MetavarId(0), scope.clone(), nat_type());
    context.birth_metavar(MetavarId(1), scope, list_type);

    let spine = vec![Term::free_var(&a), Term::free_var(&b)];
    let literal = |items: Vec<Term>| {
        Term::intrinsic(Intrinsic::List {
            element: nat_type(),
            items: items.into(),
        })
    };
    let cat = |operands: Vec<Term>| Term::intrinsic(Intrinsic::list_concat(nat_type(), operands));
    let cons = cat(vec![
        literal(vec![Term::metavar_birthed(
            0,
            MetavarOrigin::Hole,
            spine.clone(),
        )]),
        Term::metavar_birthed(1, MetavarOrigin::Hole, spine),
    ]);
    let written = cat(vec![
        literal(vec![nat(1), nat(2)]),
        Term::free_var(&a),
        Term::free_var(&b),
    ]);

    assert_eq!(conv(&mut context, &cons, &written), Ok(true));
    assert!(context.metavar_solution(MetavarId(0)).is_some());
    assert!(context.metavar_solution(MetavarId(1)).is_some());
    // What was solved makes the two spellings one, by reduction alone.
    assert_eq!(conv(&mut context, &cons, &written), Ok(true));
}

/// Two runs are taken apart at what both end with, whatever either begins with: `[..?0, ?1]` leaves `?1` the last element of the other side, and `?0` all that stands ahead of it. Past a part that stands, a cut inside what follows is none: `[..a, 2, 3]` is `[..[..a, 2], 3]` by a law alone. Where the other side ends in no element nothing is solved, and a run shorter than what the other holds is another one.
#[test]
fn a_runs_unknown_front_is_solved_to_what_stands_ahead_of_its_last_element() {
    let list_type = Term::intrinsic(Intrinsic::ListType(nat_type()));
    let literal = |items: Vec<Term>| {
        Term::intrinsic(Intrinsic::List {
            element: nat_type(),
            items: items.into(),
        })
    };
    let asked = |written: &dyn Fn(Term) -> Vec<Term>| {
        let mut context = context();
        let a = context.fresh(Some("a"));
        context.assume(&a, &list_type);
        let scope = vec![(a, list_type.clone())];
        context.birth_metavar(MetavarId(0), scope.clone(), list_type.clone());
        context.birth_metavar(MetavarId(1), scope, nat_type());
        let hole = |at| Term::metavar_birthed(at, MetavarOrigin::Hole, vec![Term::free_var(&a)]);
        let cat =
            |operands: Vec<Term>| Term::intrinsic(Intrinsic::list_concat(nat_type(), operands));
        let grown = cat(vec![hole(0), literal(vec![hole(1)])]);
        let written = match written(Term::free_var(&a)) {
            parts if parts.len() == 1 => parts[0].clone(),
            parts => cat(parts),
        };

        let first = conv(&mut context, &grown, &written).unwrap();
        // What was solved makes the two spellings one, by reduction alone.
        assert_eq!(conv(&mut context, &grown, &written), Ok(first));

        first.then(|| context.metavar_solution(MetavarId(1)).cloned())
    };

    let three = || Some(Some(nat(3)));
    assert_eq!(
        asked(&|_| vec![literal(vec![nat(1), nat(2), nat(3)])]),
        three()
    );
    assert_eq!(asked(&|a| vec![a, literal(vec![nat(3)])]), three());
    assert_eq!(asked(&|a| vec![a, literal(vec![nat(2), nat(3)])]), None);
    assert_eq!(
        asked(&|a| vec![literal(vec![nat(1)]), a, literal(vec![nat(2), nat(3)])]),
        None
    );
    assert_eq!(
        asked(&|a| vec![literal(vec![nat(1)]), a, literal(vec![nat(3)])]),
        three()
    );
    assert_eq!(asked(&|a| vec![literal(vec![nat(3)]), a]), None);
    assert_eq!(asked(&|_| vec![literal(Vec::new())]), None);
}
