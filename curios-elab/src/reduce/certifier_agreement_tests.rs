//! Both checkers run one weak-head loop (`curios_analysis::weak_head`), each entering it by a door of its own and answering what it asks: the certifier from the term alone, and this crate beside a metavariable store, a refinement layer and the elaboration's tables. These tests are the check that the two agree where they must.
//!
//! What they hold is the doors and the answers, since a divergence there is a real disagreement about what a term computes to. They hold no rule of the loop: one wrong there is wrong on both sides alike, and it is the closed machine, written apart, that `curios-cert`'s `the_closed_machine_agrees_with_the_strategy` holds the loop to.
//!
//! One case puts an arm's equation in, where the two sides meet it through different doors: the certifier through its arm rule, which is all its public surface offers, and the elaborator through the reducer under the equation registered as an arm registers it.

use {
    super::test_support::*,
    crate::{test_support::hold, *},
    curios_cert::Certifier,
    curios_common::{Qualifier, test_support::*},
    curios_core::{
        Build, DefinitionKind, Free, Global, Intrinsic, Nat, RecMember, Recursion, Reducer,
        Subterm, Term, UniverseContext, Universes,
        test_support::{BuildMatch, recursing},
    },
};

/// The certifier these fixtures are put to.
fn certifier() -> Certifier<'static> {
    certifier_over([])
}

/// A certifier holding each of `recursions`.
fn certifier_over<const N: usize>(recursions: [&Recursion; N]) -> Certifier<'static> {
    let mut certifier = Certifier::new(100_000, SYNTAX);
    for recursion in recursions {
        curios_cert::test_support::hold(&mut certifier, recursion);
    }

    certifier
}

/// The components of the tuple `term` is.
fn components<const N: usize>(term: &Term) -> [Term; N] {
    let Subterm::Tuple(tuple) = &**term else {
        panic!("a fixture's terms stand in a tuple: {term:?}")
    };

    tuple
        .fields
        .clone()
        .try_into()
        .expect("a tuple of as many terms as the fixture reads")
}

/// Reduce `term` both ways and require the same answer.
fn agree(term: Term) {
    agree_over([], term);
}

/// [`agree`] where both hold each of `recursions`.
fn agree_over<const N: usize>(recursions: [&Recursion; N], term: Term) {
    let mut context = context();
    for recursion in recursions {
        hold(&mut context, recursion);
    }
    let mut certifier = certifier_over(recursions);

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
        nominal("E"),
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

    let group = [RecMember {
        label: countdown,
        type_: Term::func_type([(n, nat_type.clone())], nat_type),
        body,
    }];

    let (recursion, countdown) = recursing("fixture", true, group, Term::free_var(&countdown));
    agree_over([&recursion], Term::apply(countdown.clone(), [nat(4)]));
    agree_over([&recursion], Term::apply(countdown, [Term::free_var(&x)]));
}

/// One reduction costs both reducers the same: a β step is charged by the one formula `curios-core` states (`Cost::beta`), and a forced demand of what was just reduced is answered from each one's table. So a literal forced, a β step, and a recursive call run to a literal, left folded on a variable, or taking a step before it folds spend in the certifier what they spend here.
#[test]
fn one_reduction_costs_both_reducers_the_same() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let pred = context.fresh(Some("pred"));
    let countdown = context.fresh(Some("countdown"));
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let group = [RecMember {
        label: countdown,
        type_: Term::func_type([(n, nat_type.clone())], nat_type.clone()),
        body: Term::func(
            [(n, nat_type.clone())],
            Term::nat_match(
                Term::free_var(&n),
                nat_type.clone(),
                nat(0),
                &pred,
                Term::apply(Term::free_var(&countdown), [Term::free_var(&pred)]),
            ),
        ),
    }];
    let (recursion, countdown) = recursing("fixture", true, group, Term::free_var(&countdown));
    let call = |argument: Term| Term::apply(countdown.clone(), [argument]);

    for (named, term) in [
        ("a literal", nat(9)),
        (
            "a β step to a variable",
            Term::apply(
                Term::func([(y, nat_type.clone())], Term::free_var(&y)),
                [Term::free_var(&x)],
            ),
        ),
        ("a call run to a literal", call(nat(4))),
        ("a call left folded on a variable", call(Term::free_var(&x))),
        (
            "a call that takes a step before it folds",
            call(Term::intrinsic(Intrinsic::NatAdd(
                Term::free_var(&x),
                nat(1),
            ))),
        ),
    ] {
        let (mut elaborator, mut certifier) = (self::context(), certifier_over([&recursion]));
        hold(&mut elaborator, &recursion);
        let elaborated = super::reduce_forced(&mut elaborator, term.clone());
        let checked = certifier.reduce_forced(term);

        assert_eq!(elaborated, checked, "the two disagree on {named}");
        assert_eq!(
            elaborator.consumed().units(),
            certifier.consumed().units(),
            "the elaborator and the certifier charge {named} differently"
        );
    }
}

// Of the calls a force unfolds, both reducers keep the last whose group the stuck form names, whichever group it is: a block whose tail reaches another group's call forces to that call, and one whose tail reaches its own sibling's to the sibling's. Unfolded, either would be its body at the call's argument, which a reader would read again on every path that reaches it. Each caller takes a parameter it leaves unread, so its body is no η-redex its reduction would contract to the callee alone.
#[test]
fn forcing_keeps_the_last_call_its_stuck_form_names_whichever_group_it_is_of() {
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

    let (inner_recursion, inner) = recursing(
        "inner",
        true,
        [RecMember {
            label: countdown,
            type_: arrow.clone(),
            body: counting.clone(),
        }],
        Term::free_var(&countdown),
    );
    let (outer_recursion, reaching) = recursing(
        "outer",
        true,
        [RecMember {
            label: outer,
            type_: caller.clone(),
            body: calling(inner.clone()),
        }],
        Term::apply(Term::free_var(&outer), [Term::free_var(&x), nat(0)]),
    );
    let recursions = [&inner_recursion, &outer_recursion];
    agree_over(recursions, reaching.clone());
    assert_eq!(
        certifier_over(recursions).reduce_forced(reaching),
        Ok(Term::apply(inner, [Term::free_var(&x)]))
    );

    let siblings = vec![
        RecMember {
            label: first,
            type_: caller,
            body: calling(Term::free_var(&countdown)),
        },
        RecMember {
            label: countdown,
            type_: arrow,
            body: counting,
        },
    ];
    let (recursion, members) = recursing(
        "siblings",
        true,
        siblings,
        Term::tuple([Term::free_var(&first), Term::free_var(&countdown)]),
    );
    let [first, countdown] = components(&members);
    let reaching = Term::apply(first, [Term::free_var(&x), nat(0)]);
    agree_over([&recursion], reaching.clone());
    assert_eq!(
        certifier_over([&recursion]).reduce_forced(reaching),
        Ok(Term::apply(countdown, [Term::free_var(&x)]))
    );
}

// A call that takes its arms before it sticks is kept where they leave it, in both reducers, a function's and a method's alike: `moving(x + 2, y)` is `moving(x, y + 1 + 1)`, with the accumulator its arms wrote. Forcing the call kept hands it back.
#[test]
fn a_call_that_takes_its_arms_is_kept_where_they_leave_it() {
    let mut context = context();
    let [n, acc, pred, moving, x, y] =
        ["n", "acc", "pred", "moving", "x", "y"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let mover = nominal("Mover");
    let more = |term: Term, by: usize| Term::intrinsic(Intrinsic::nat_add(term, nat(by)));
    let moved = |callee: Term| {
        Term::func(
            [(n, nat_type.clone()), (acc, nat_type.clone())],
            Term::nat_match(
                Term::free_var(&n),
                nat_type.clone(),
                Term::free_var(&acc),
                &pred,
                Term::apply(
                    callee,
                    [Term::free_var(&pred), more(Term::free_var(&acc), 1)],
                ),
            ),
        )
    };

    let (function_recursion, function) = recursing(
        "function",
        true,
        [RecMember {
            label: moving,
            type_: Term::func_type(
                [(n, nat_type.clone()), (acc, nat_type.clone())],
                nat_type.clone(),
            ),
            body: moved(Term::free_var(&moving)),
        }],
        Term::free_var(&moving),
    );
    let (method_recursion, witness) = recursing(
        "method",
        true,
        [RecMember {
            label: moving,
            type_: Term::struct_type(mover, Vec::<Term>::new()),
            body: Term::struct_(
                mover,
                Vec::<Term>::new(),
                [moved(Term::proj_struct(Term::free_var(&moving), mover, 0))],
            ),
        }],
        Term::free_var(&moving),
    );
    let method = Term::proj_struct(witness, mover, 0);
    let recursions = [&function_recursion, &method_recursion];

    for callee in [function, method] {
        let call = |n: Term, acc: Term| Term::apply(callee.clone(), [n, acc]);
        let begun = call(more(Term::free_var(&x), 2), Term::free_var(&y));
        let left = call(Term::free_var(&x), more(more(Term::free_var(&y), 1), 1));

        agree_over(recursions, begun.clone());
        assert_eq!(
            certifier_over(recursions).reduce_forced(begun),
            Ok(left.clone())
        );
        agree_over(recursions, left.clone());
        assert_eq!(
            certifier_over(recursions).reduce_forced(left.clone()),
            Ok(left)
        );
    }
}

/// Force `term` both ways where both hold each of `recursions`, and require the same answer, which forced again is itself.
fn agreed_over<const N: usize>(recursions: [&Recursion; N], term: Term) -> Term {
    let mut context = context();
    for recursion in recursions {
        hold(&mut context, recursion);
    }
    let mut certifier = certifier_over(recursions);

    let kept = certifier.reduce_forced(term.clone()).expect("it forces");
    assert_eq!(
        super::reduce_forced(&mut context, term),
        Ok(kept.clone()),
        "the elaborator and the certifier disagree"
    );
    assert_eq!(
        super::reduce_forced(&mut context, kept.clone()),
        Ok(kept.clone())
    );
    assert_eq!(certifier.reduce_forced(kept.clone()), Ok(kept.clone()));

    kept
}

// A recursion that hands its match to another group's function sticks in that function's answer, on its own recursion: both reducers keep its own last call, `through(x)` of `through(x + 2)`, and neither the stuck form nor the first.
#[test]
fn a_recursion_stuck_in_another_groups_answer_keeps_its_own_last_call() {
    let mut context = context();
    let [n, value, pred, pick, through, x] =
        ["n", "value", "pred", "pick", "through", "x"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let pick_type = Term::func_type(
        [(n, nat_type.clone()), (value, nat_type.clone())],
        nat_type.clone(),
    );
    let (picks_recursion, picks) = recursing(
        "picks",
        true,
        [RecMember {
            label: pick,
            type_: pick_type,
            body: Term::func(
                [(n, nat_type.clone()), (value, nat_type.clone())],
                Term::nat_match(
                    Term::free_var(&n),
                    nat_type.clone(),
                    Term::free_var(&value),
                    &pred,
                    Term::apply(
                        Term::free_var(&pick),
                        [Term::free_var(&pred), Term::free_var(&value)],
                    ),
                ),
            ),
        }],
        Term::free_var(&pick),
    );
    let (calling, recursion) = recursing(
        "calling",
        true,
        [RecMember {
            label: through,
            type_: Term::func_type([(n, nat_type.clone())], nat_type.clone()),
            body: Term::func(
                [(n, nat_type.clone())],
                Term::apply(
                    picks,
                    [
                        nat(0),
                        Term::nat_match(
                            Term::free_var(&n),
                            nat_type.clone(),
                            nat(0),
                            &pred,
                            Term::apply(Term::free_var(&through), [Term::free_var(&pred)]),
                        ),
                    ],
                ),
            ),
        }],
        Term::free_var(&through),
    );

    let call = |argument: Term| Term::apply(recursion.clone(), [argument]);
    let begun = call(Term::intrinsic(Intrinsic::nat_add(
        Term::free_var(&x),
        nat(2),
    )));
    assert_eq!(
        agreed_over([&picks_recursion, &calling], begun),
        call(Term::free_var(&x))
    );
}

// Where the stuck form names several groups the chain entered, both reducers keep the last call unfolded among theirs: `both(x)`, which is `each(both, x)`, is stuck on a form that names the two, and is the call of `each`.
#[test]
fn of_several_groups_a_stuck_form_names_the_last_entered_keeps_its_call() {
    let mut context = context();
    let [f, n, pred, each, both, x] =
        ["f", "n", "pred", "each", "both", "x"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let arrow = Term::func_type([(n, nat_type.clone())], nat_type.clone());
    let each_type = Term::func_type(
        [(f, arrow.clone()), (n, nat_type.clone())],
        nat_type.clone(),
    );
    let (eaches_recursion, eaches) = recursing(
        "eaches",
        true,
        [RecMember {
            label: each,
            type_: each_type,
            body: Term::func(
                [(f, arrow.clone()), (n, nat_type.clone())],
                Term::nat_match(
                    Term::free_var(&n),
                    nat_type.clone(),
                    nat(0),
                    &pred,
                    Term::intrinsic(Intrinsic::nat_add(
                        Term::apply(Term::free_var(&f), [Term::free_var(&pred)]),
                        Term::apply(
                            Term::free_var(&each),
                            [Term::free_var(&f), Term::free_var(&pred)],
                        ),
                    )),
                ),
            ),
        }],
        Term::free_var(&each),
    );
    let (calling, recursion) = recursing(
        "calling",
        true,
        [RecMember {
            label: both,
            type_: arrow,
            body: Term::func(
                [(n, nat_type)],
                Term::apply(eaches.clone(), [Term::free_var(&both), Term::free_var(&n)]),
            ),
        }],
        Term::free_var(&both),
    );

    let begun = Term::apply(recursion.clone(), [Term::free_var(&x)]);
    assert_eq!(
        agreed_over([&eaches_recursion, &calling], begun),
        Term::apply(eaches, [recursion, Term::free_var(&x)])
    );
}

// A call nothing unfolds ends its chain and is kept by both reducers, though an earlier call of its group was unfolded: `down(1)` reaches `held(0)`, whose member is a function only where `x` is known.
#[test]
fn a_call_nothing_unfolds_is_kept_over_the_one_that_reached_it() {
    let mut context = context();
    let [n, pred, down, held, x] =
        ["n", "pred", "down", "held", "x"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let arrow = Term::func_type([(n, nat_type.clone())], nat_type.clone());
    let members = [
        RecMember {
            label: down,
            type_: arrow.clone(),
            body: Term::func(
                [(n, nat_type.clone())],
                Term::nat_match(
                    Term::free_var(&n),
                    nat_type.clone(),
                    Term::apply(Term::free_var(&held), [nat(0)]),
                    &pred,
                    Term::apply(Term::free_var(&down), [Term::free_var(&pred)]),
                ),
            ),
        },
        RecMember {
            label: held,
            type_: arrow.clone(),
            body: Term::nat_match(
                Term::free_var(&x),
                arrow,
                Term::func([(n, nat_type)], Term::free_var(&n)),
                &pred,
                Term::free_var(&down),
            ),
        },
    ];
    let (recursion, members) = recursing(
        "fixture",
        true,
        members,
        Term::tuple([Term::free_var(&down), Term::free_var(&held)]),
    );
    let [down, held] = components(&members);

    let begun = Term::apply(down, [nat(1)]);
    let kept = Term::apply(held, [nat(0)]);
    agree_over([&recursion], begun.clone());
    assert_eq!(
        certifier_over([&recursion]).reduce_forced(begun),
        Ok(kept.clone())
    );
    agree_over([&recursion], kept.clone());
    assert_eq!(
        certifier_over([&recursion]).reduce_forced(kept.clone()),
        Ok(kept)
    );
}

// A member answering a record is called through its field, as a recursive witness's method is. The call computes to its literal, and on a variable stays the folded call in both reducers, forced or reached as an operand: the record the member answers is no progress past which the field's call may restick. A block whose tail is the call forces to it.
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
    let group = [RecMember {
        label: counter,
        type_: Term::struct_type(count, Vec::<Term>::new()),
        body: Term::struct_(count, Vec::<Term>::new(), [method]),
    }];

    let (recursion, calls) = recursing(
        "fixture",
        true,
        group,
        Term::tuple([
            call(nat(4)),
            call(Term::free_var(&x)),
            Term::intrinsic(Intrinsic::nat_add(call(Term::free_var(&x)), nat(1))),
        ]),
    );
    let [computed, restuck, operand] = components(&calls);
    agree_over([&recursion], computed);
    agree_over([&recursion], restuck.clone());
    assert_eq!(
        certifier_over([&recursion]).reduce_forced(restuck.clone()),
        Ok(restuck.clone())
    );

    agree_over([&recursion], operand.clone());
    let forced = certifier_over([&recursion])
        .reduce_forced(operand)
        .expect("a sum reduces");
    let Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(_, left))) = &*forced else {
        panic!("the sum stays a successor of the call: {forced:?}");
    };
    assert_eq!(*left, restuck, "the operand unfolded restuck");
}

/// A guard answers its own definition one unfolding down, in both checkers.
///
/// With `small(x) = x < 10`, the type `T = match n < 10 | true => Nat | false => Bool` is `Nat` in the true arm of `match small(n)` and `Bool` in the false one — the guard itself, met unfolded. The certifier settles the guard's reduced spelling and answers `n < 10` from it, and the elaborator settles reduced spellings the same way — comparing guards only as written, it would refuse. So the certifier is asked to accept the match whose arms inhabit `T` at `0` and `false`, and the elaborator to reduce `T` to each carrier under the arm's equation.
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

/// A call of a definition whose unfolding is a stuck `match` is its own weak-head form in both checkers, reached plainly and under a forced demand: `pred(n)`, with `pred(x) = match x | 0 => 0 | p + 1 => p end`, is that call, as a recursive member's call stays folded where its unfolding sticks again, and `pred(4)` is the `3` it computes.
#[test]
fn a_call_whose_unfolding_is_stuck_is_its_weak_head_form_in_both_checkers() {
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

/// A match on data that turns closed under a beta step stands in both checkers where its scrutinee unfolds to nothing: `((x) => match loop | c() => 7 end)(n)` is open, so neither checker hands it to the closed machine, and the step makes the match closed with `loop`, a name of `F(1)` declared with no value, as a definition whose recursion does not descend is. A match reads nothing of its scrutinee only where it states the proposition it eliminates, and one on data is taken by its scrutinee's value.
#[test]
fn a_match_on_data_over_a_name_with_no_value_stands_in_both_checkers() {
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
        nominal("F"),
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
