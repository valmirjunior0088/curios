//! Which two forms may be one, and that every pair passed over is one conversion refuses by form alone.

use {
    super::*,
    curios_common::Qualifier,
    curios_core::{Build, Free, Global, Universes},
};

fn local(index: u64) -> Term {
    Term::free_var(&Free::local(index, None))
}

fn nat(value: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

fn defined(name: &'static str) -> Term {
    Term::apply(
        Term::instance(
            Global::Authored(Qualifier::from([name])),
            Universes::default(),
        ),
        [local(0)],
    )
}

// A variable is one with itself alone, and with a call through it no more than with any other term.
#[test]
fn a_variable_is_one_with_itself_alone() {
    let call = Term::apply(local(0), [local(1)]);

    assert!(may_be_one(&local(0), &local(0)));
    for other in [local(1), call, nat(0), defined("f")] {
        assert!(!may_be_one(&local(0), &other), "{other:?}");
        assert!(!may_be_one(&other, &local(0)), "{other:?}");
    }
}

// Two applications of one operation are asked about until a literal of one stands beside another literal of the other: `n == 1` beside `n == 2` is two terms at a glance, and `n == 1` beside `m == 1` and beside `n == m` is not.
#[test]
fn one_operation_at_two_literals_is_two_terms() {
    let eql = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_eql(left, right));
    let at_one = eql(local(0), nat(1));

    assert!(!may_be_one(&at_one, &eql(local(0), nat(2))));
    assert!(may_be_one(&at_one, &eql(local(1), nat(1))));
    assert!(may_be_one(&at_one, &eql(local(0), local(1))));
    assert!(!may_be_one(
        &at_one,
        &Term::intrinsic(Intrinsic::nat_le(local(0), nat(1)))
    ));
    // A successor over a variable is no literal: it may be the literal beside it.
    let floored = Term::intrinsic(Intrinsic::Nat(Nat::Succ(1u32.into(), local(2))));
    assert!(may_be_one(&eql(floored, nat(1)), &eql(nat(3), nat(1))));
}

// Two literals are two as they are written. One beside itself is one, and one beside what may come to it says nothing.
#[test]
fn two_literals_are_two_where_they_differ() {
    let truth = |value| Term::intrinsic(Intrinsic::Bool(value));

    assert!(two_literals(&truth(true), &truth(false)));
    assert!(two_literals(&nat(0), &nat(1)));
    for other in [nat(1), local(0), defined("f")] {
        assert!(!two_literals(&nat(1), &other), "{other:?}");
        assert!(!two_literals(&other, &nat(1)), "{other:?}");
    }
}

// A product of a successor is the sum it steps to, the one pair of two operations conversion holds one, so an equation over either is asked of the other.
#[test]
fn a_product_and_a_sum_of_naturals_may_be_one() {
    let product = Term::intrinsic(Intrinsic::nat_mul(nat(2), local(0)));
    let sum = Term::intrinsic(Intrinsic::nat_add(local(0), local(0)));

    assert!(may_be_one(&product, &sum));
    assert!(may_be_one(&sum, &product));
    assert!(!may_be_one(
        &sum,
        &Term::intrinsic(Intrinsic::nat_sub(local(0), local(0)))
    ));
}

// A path over a variable is one only with a path over that variable, and a call of a definition with whatever its unfolding may come to that is no value and no path over a variable.
#[test]
fn a_path_is_one_with_a_path_over_its_root() {
    let field = |of: Term, position: usize| Term::proj(of, position);

    assert!(may_be_one(
        &field(local(0), 0),
        &Term::apply(local(0), [local(1)])
    ));
    assert!(!may_be_one(&field(local(0), 0), &field(local(1), 0)));
    assert!(may_be_one(&defined("f"), &defined("g")));
    assert!(!may_be_one(&defined("f"), &field(local(0), 0)));
    assert!(!may_be_one(&defined("f"), &nat(0)));
    assert!(!may_be_one(
        &defined("f"),
        &Term::intrinsic(Intrinsic::NatType)
    ));
}
