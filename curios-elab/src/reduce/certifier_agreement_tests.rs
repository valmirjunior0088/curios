//! The certifier in `curios-cert` re-decides reduction from the term alone, through a strategy of its own that shares none of this crate's machinery — no metavariable store, no refinement layer, no elaboration caches. These tests are the check that the two agree where they must.
//!
//! Agreement is worth asserting precisely because the implementations are separate. If the certifier simply called this reducer the tests would be tautologies; because it does not, a divergence here is a real disagreement about what a term computes to, and one of the two is wrong.
//!
//! The known *deliberate* divergence is internal to reduction and invisible in the result: a match arm binds a projection of the scrutinee here and the payload itself there. Both land on the same weak-head normal form, which is exactly what these assertions pin.
//!
//! One case puts an arm's equation in, where the two sides meet it through different doors: the certifier through its arm rule, which is all its public surface offers, and the elaborator through the reducer under the equation registered as an arm registers it.

use {
    super::test_support::*,
    crate::*,
    curios_analysis::test_support::*,
    curios_cert::Certifier,
    curios_common::Qualifier,
    curios_core::{
        DefinitionKind, Free, Global, Intrinsic, Nat, RecGroup, Reducer, Subterm, Term,
        UniverseContext, Universes,
    },
};

/// The certifier these fixtures are put to.
fn certifier() -> Certifier<'static> {
    Certifier::new(100_000, SYNTAX)
}

/// Reduce `term` both ways and require the same answer.
fn agree(term: Term) {
    let mut context = context();
    let mut certifier = certifier();

    let elaborated = super::reduce_forced(&mut context, term.clone());
    let checked = certifier.reduce_forced(term.clone());

    assert_eq!(
        elaborated, checked,
        "the elaborator and the certifier disagree on {term:?}",
    );
}

#[test]
fn beta_agrees() {
    let mut context = context();
    let x = context.fresh(Some("x"));

    agree(Term::apply(
        Term::func([(x, Term::type_ground())], Term::free_var(&x)),
        [nat(9)],
    ));
}

#[test]
fn intrinsic_folds_agree() {
    agree(Term::intrinsic(Intrinsic::nat_add(nat(20), nat(22))));
    agree(Term::intrinsic(Intrinsic::nat_mul(nat(6), nat(7))));
    agree(Term::intrinsic(Intrinsic::nat_lt(nat(2), nat(3))));
}

#[test]
fn a_stuck_intrinsic_agrees() {
    let mut context = context();
    let n = context.fresh(Some("n"));

    agree(Term::intrinsic(Intrinsic::nat_add(
        Term::free_var(&n),
        nat(0),
    )));
    agree(Term::intrinsic(Intrinsic::nat_add(
        nat(1),
        Term::free_var(&n),
    )));
}

#[test]
fn zeta_agrees_despite_different_mechanisms() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    agree(Term::let_(
        &x,
        Term::intrinsic(Intrinsic::NatType),
        nat(4),
        Term::let_(
            &y,
            Term::intrinsic(Intrinsic::NatType),
            Term::intrinsic(Intrinsic::nat_add(Term::free_var(&x), nat(5))),
            Term::intrinsic(Intrinsic::nat_mul(Term::free_var(&x), Term::free_var(&y))),
        ),
    ));
}

#[test]
fn iota_agrees_despite_different_arm_binding() {
    let mut context = context();
    let payload = context.fresh(Some("a"));

    agree(Term::induct_match(
        Term::variant(nominal("E"), Vec::<Term>::new(), "some", [nat(42)]),
        Term::intrinsic(Intrinsic::NatType),
        [
            ("none", Vec::<Free>::new(), nat(0)),
            (
                "some",
                vec![payload],
                Term::intrinsic(Intrinsic::nat_add(Term::free_var(&payload), nat(1))),
            ),
        ],
    ));
}

#[test]
fn a_nat_case_split_agrees() {
    let mut context = context();
    let pred = context.fresh(Some("pred"));

    agree(Term::nat_match(
        nat(5),
        Term::intrinsic(Intrinsic::NatType),
        nat(0),
        &pred,
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&pred), nat(2))),
    ));
}

#[test]
fn a_stuck_match_agrees() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let pred = context.fresh(Some("pred"));

    agree(Term::nat_match(
        Term::free_var(&n),
        Term::intrinsic(Intrinsic::NatType),
        nat(0),
        &pred,
        Term::free_var(&pred),
    ));
}

#[test]
fn projection_agrees() {
    agree(Term::proj(Term::tuple([nat(10), nat(20), nat(30)]), 2));
    agree(Term::proj(
        Term::variant(nominal("E"), Vec::<Term>::new(), "some", [nat(42)]),
        1,
    ));
    agree(Term::proj_struct(
        Term::struct_(nominal("S"), Vec::<Term>::new(), [nat(42)]),
        nominal("S"),
        0,
    ));
}

// A slot reads the literal of what it is a slot of and no other: a tuple's over a structure's literal, and a structure's over a tuple or over another structure's literal, stays where it stands in both reducers.
#[test]
fn a_slot_of_one_thing_over_a_literal_of_another_stays_stuck_in_both() {
    let literal = || Term::struct_(nominal("S"), Vec::<Term>::new(), [nat(42)]);

    for stuck in [
        Term::proj(literal(), 0),
        Term::proj_struct(literal(), nominal("T"), 0),
        Term::proj_struct(Term::tuple([nat(42)]), nominal("S"), 0),
    ] {
        assert_eq!(certifier().reduce_forced(stuck.clone()), Ok(stuck.clone()));
        agree(stuck);
    }
}

#[test]
fn recursion_agrees_to_a_literal_and_stays_folded_otherwise() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let pred = context.fresh(Some("pred"));
    let countdown = context.fresh(Some("countdown"));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);

    let body = Term::func(
        [(n, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&n),
            nat_type.clone(),
            nat(0),
            &pred,
            Term::apply(Term::free_var(&countdown), [Term::free_var(&pred)]),
        ),
    );

    let group = [(
        countdown,
        Term::func_type([(n, nat_type.clone())], nat_type),
        body,
    )];

    agree(Term::rec(
        group.clone(),
        Term::apply(Term::free_var(&countdown), [nat(4)]),
    ));
    agree(Term::rec(
        group,
        Term::apply(Term::free_var(&countdown), [Term::free_var(&x)]),
    ));
}

// Forcing a block whose tail reaches the call of another group's member keeps that call as it stands, in both reducers, where one unfolding of it re-sticks on its own group: unfolded, it would be its body at the call's argument, which a reader would read again on every path that reaches it. A block whose tail reaches its own sibling's re-stuck call is handed back whole, forcing keeping the forced term's group as it always has. Each caller takes a parameter it leaves unread, so its body is no η-redex its reduction would contract to the callee alone. Mutation-checked: with the other group's call unfolded, as when the re-stick question was asked of the forced term's group alone, the first block forces to `countdown`'s body stuck on `x`; with a sibling's call kept as another group's is, the second forces to `countdown(x)`.
#[test]
fn forcing_keeps_another_groups_restuck_call_and_hands_back_its_own() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let m = context.fresh(Some("m"));
    let k = context.fresh(Some("k"));
    let pred = context.fresh(Some("pred"));
    let countdown = context.fresh(Some("countdown"));
    let outer = context.fresh(Some("outer"));
    let first = context.fresh(Some("first"));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let arrow = Term::func_type([(n, nat_type.clone())], nat_type.clone());
    let caller = Term::func_type(
        [(m, nat_type.clone()), (k, nat_type.clone())],
        nat_type.clone(),
    );
    let counting = Term::func(
        [(n, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&n),
            nat_type.clone(),
            nat(0),
            &pred,
            Term::apply(Term::free_var(&countdown), [Term::free_var(&pred)]),
        ),
    );
    let calling = |callee: Term| {
        Term::func(
            [(m, nat_type.clone()), (k, nat_type.clone())],
            Term::apply(callee, [Term::free_var(&m)]),
        )
    };

    let inner = Term::rec_proj(
        RecGroup::closing(vec![(countdown, arrow.clone(), counting.clone())]),
        0,
    );
    let reaching = Term::rec(
        [(outer, caller.clone(), calling(inner.clone()))],
        Term::apply(Term::free_var(&outer), [Term::free_var(&x), nat(0)]),
    );
    agree(reaching.clone());
    assert_eq!(
        certifier().reduce_forced(reaching),
        Ok(Term::apply(inner, [Term::free_var(&x)]))
    );

    let siblings = Term::rec(
        [
            (first, caller, calling(Term::free_var(&countdown))),
            (countdown, arrow, counting),
        ],
        Term::apply(Term::free_var(&first), [Term::free_var(&x), nat(0)]),
    );
    agree(siblings.clone());
    assert_eq!(certifier().reduce_forced(siblings.clone()), Ok(siblings));
}

// A member answering a record is called through its field, as a recursive witness's method is. The call computes to its literal, and on a variable stays the folded call in both reducers, forced or reached as an operand: the record the member answers is no progress past which the field's call may restick.
#[test]
fn recursion_through_a_field_agrees_to_a_literal_and_stays_folded_otherwise() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let pred = context.fresh(Some("pred"));
    let counter = context.fresh(Some("counter"));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let count = nominal("Count");
    let call = |argument: Term| {
        Term::apply(
            Term::proj_struct(Term::free_var(&counter), count, 0),
            [argument],
        )
    };

    let method = Term::func(
        [(n, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&n),
            nat_type.clone(),
            nat(0),
            &pred,
            call(Term::free_var(&pred)),
        ),
    );
    let group = [(
        counter,
        Term::struct_type(count, Vec::<Term>::new()),
        Term::struct_(count, Vec::<Term>::new(), [method]),
    )];

    agree(Term::rec(group.clone(), call(nat(4))));

    let restuck = Term::rec(group.clone(), call(Term::free_var(&x)));
    agree(restuck.clone());
    assert_eq!(certifier().reduce_forced(restuck.clone()), Ok(restuck));

    let operand = Term::rec(
        group,
        Term::intrinsic(Intrinsic::nat_add(call(Term::free_var(&x)), nat(1))),
    );
    agree(operand.clone());
    let forced = certifier().reduce_forced(operand).expect("a sum reduces");
    let Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(_, left))) = &*forced else {
        panic!("the sum stays a successor of the call: {forced:?}");
    };
    assert!(left.is_folded(), "the operand unfolded restuck: {left:?}");
}

/// A guard answers its own definition one unfolding down, in both checkers.
///
/// With `small(x) = x < 10`, the type `T = match n < 10 | true => Nat | false => Bool` is `Nat` in the true arm of `match small(n)` and `Bool` in the false one — the guard itself, met unfolded. The certifier settles the guard's reduced spelling and answers `n < 10` from it, and the elaborator settles reduced spellings the same way — comparing guards only as written, it would refuse. So the certifier is asked to accept the match whose arms inhabit `T` at `0` and `false`, and the elaborator to reduce `T` to each carrier under the arm's equation. Mutation-checked: without `reduce::refined_reduct`, the elaborator's `T` stays a stuck match in both arms.
#[test]
fn a_guard_answers_its_definition_one_unfolding_down() {
    let mut context = context();
    let mut certifier = certifier();
    let n = context.fresh(Some("n"));
    let small = Global::Authored(Qualifier::from(["small"]));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let bool_type = Term::intrinsic(Intrinsic::BoolType);

    let small_type = Term::func_type([(x, nat_type.clone())], bool_type.clone());
    let small_body = Term::func(
        [(x, nat_type.clone())],
        Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&x), nat(10))),
    );
    let guard = Term::apply(
        Term::instance(small, Universes::default()),
        [Term::free_var(&n)],
    );
    // The carrier the unfolded guard picks: `Nat` below ten, `Bool` otherwise.
    let carrier = Term::bool_match(
        Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(10))),
        Term::type_ground(),
        bool_type.clone(),
        nat_type.clone(),
    );

    certifier
        .define(
            &small,
            &small_type,
            &small_body,
            &UniverseContext::default(),
        )
        .expect("a name is declared once");
    certifier.assume(&n, &nat_type);
    let split = Term::bool_match(
        guard.clone(),
        carrier.clone(),
        Term::intrinsic(Intrinsic::Bool(false)),
        nat(0),
    );
    assert_eq!(
        curios_cert::check(&mut certifier, &split, &carrier),
        Ok(()),
        "the certifier answers the unfolded guard in each arm"
    );

    context.define_declaring(&small, &small_type, &small_body, &DefinitionKind::Authored);
    context.assume(&n, &nat_type);
    for (value, expected) in [(true, nat_type), (false, bool_type)] {
        let reduced = context.with_frame(|context| {
            refine_head(context, &guard, &Term::intrinsic(Intrinsic::Bool(value)))
                .expect("the arm's equation registers");
            super::reduce(context, carrier.clone())
        });
        assert_eq!(
            reduced,
            Ok(expected),
            "the elaborator answers the unfolded guard in the {value} arm"
        );
    }
}

/// A call of a definition whose unfolding is a stuck `match` is its own weak-head form in both strategies, reached plainly and under a forced demand: `pred(n)`, with `pred(x) = match x | 0 => 0 | p + 1 => p end`, is that call, as a recursive member's call stays folded where its unfolding sticks again, and `pred(4)` is the `3` it computes. Mutation-checked at each strategy's statement alone, the elaborator's `kept_call` and the certifier's: unfolding the call there hands back the `match`.
#[test]
fn a_call_whose_unfolding_is_stuck_is_its_weak_head_form_in_both_strategies() {
    let mut context = context();
    let mut certifier = certifier();
    let n = context.fresh(Some("n"));
    let x = context.fresh(Some("x"));
    let p = context.fresh(Some("p"));
    let pred = Global::Authored(Qualifier::from(["pred"]));
    let nat_type = Term::intrinsic(Intrinsic::NatType);

    let pred_type = Term::func_type([(x, nat_type.clone())], nat_type.clone());
    let pred_body = Term::func(
        [(x, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&x),
            nat_type.clone(),
            nat(0),
            &p,
            Term::free_var(&p),
        ),
    );
    certifier
        .define(&pred, &pred_type, &pred_body, &UniverseContext::default())
        .expect("a name is declared once");
    certifier.assume(&n, &nat_type);
    context.define_declaring(&pred, &pred_type, &pred_body, &DefinitionKind::Authored);
    context.assume(&n, &nat_type);

    let call = |argument: Term| Term::apply(Term::instance(pred, Universes::default()), [argument]);
    let stuck = call(Term::free_var(&n));
    assert_eq!(
        super::reduce(&mut context, stuck.clone()),
        Ok(stuck.clone())
    );
    assert_eq!(
        super::reduce_forced(&mut context, stuck.clone()),
        Ok(stuck.clone())
    );
    assert_eq!(certifier.reduce(stuck.clone()), Ok(stuck.clone()));
    assert_eq!(certifier.reduce_forced(stuck.clone()), Ok(stuck));

    assert_eq!(super::reduce_forced(&mut context, call(nat(4))), Ok(nat(3)));
    assert_eq!(certifier.reduce_forced(call(nat(4))), Ok(nat(3)));
}

/// A match on data that turns closed under a beta step stands in both strategies where its scrutinee unfolds to nothing: `((x) => match loop | c() => 7 end)(n)` is open, so neither checker hands it to the closed machine, and the step makes the match closed with `loop`, a name of `F(1)` declared with no value, as a definition whose recursion does not descend is. A match reads nothing of its scrutinee only where it states the proposition it eliminates, and one on data is taken by its scrutinee's value. Mutation-checked at each strategy's statement, the elaborator's `reduce` and the certifier's `whnf`, each alone: firing on data by its shape reads `7` past `loop`.
#[test]
fn a_match_on_data_over_a_name_with_no_value_stands_in_both_strategies() {
    let mut context = context();
    let mut certifier = certifier();
    let n = context.fresh(Some("n"));
    let x = context.fresh(Some("x"));
    let looping = Global::Authored(Qualifier::from(["loop"]));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let family = Term::induct_type(nominal("F"), Vec::<Term>::new(), [nat(1)]);

    context.declare(&looping, &family);
    certifier
        .declare(&looping, &family, &UniverseContext::default())
        .expect("declared once");
    certifier.assume(&n, &nat_type);
    context.assume(&n, &nat_type);

    let matched = Term::induct_match(
        Term::instance(looping, Universes::default()),
        nat_type.clone(),
        [("c", Vec::<Free>::new(), nat(7))],
    );
    let applied = Term::apply(
        Term::func([(x, nat_type.clone())], matched.clone()),
        [Term::free_var(&n)],
    );

    let elaborated = super::reduce_forced(&mut context, applied.clone()).expect("reduces");
    let checked = certifier.reduce_forced(applied).expect("reduces");
    assert_eq!(elaborated, checked);
    assert!(
        matches!(&*elaborated, Subterm::Match(_)),
        "a match on data over `loop` stood: {elaborated:?}"
    );
}
