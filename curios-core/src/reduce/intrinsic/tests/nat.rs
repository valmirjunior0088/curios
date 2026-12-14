//! The steps a `Nat` quotient and remainder take, and the cancellation a symbolic operand admits.

use {
    crate::reduce::intrinsic::test_support::*,
    crate::{spine::test_support::peel_nat_terms, *},
    curios_algebra::Deduction,
    curios_common::Qualifier,
};

// A quotient and a remainder step by one case, whether the divisor fits the dividend, so each takes the steps that test decides and stands over what is left: a floor that holds a literal divisor three times is three steps, and a literal below the divisor's floor has no whole one and is what is left. The rest stand as they are, the test of each a fact of the order past the comparison's own equations: a symbol alone, which may be either side of the divisor, a dividend that holds a symbolic divisor whole, one whose floor is past a bounded divisor's bound, one that is its divisor less one, and a multiple of a symbol, whose quotient is Euclid's lemma and no step.
#[test]
fn a_quotient_and_a_remainder_step_where_the_test_of_the_divisor_is_decided() {
    let (x, y) = (symbol(0, "x"), symbol(1, "y"));
    let successor = plus(y.clone(), lit(1));
    let rows = [
        (
            "x + 7 by 2",
            plus(x.clone(), lit(7)),
            lit(2),
            Some((3, plus(x.clone(), lit(1)))),
        ),
        (
            "2 * y + x + 2 by y + 1",
            plus(plus(scaled(2, y.clone()), x.clone()), lit(2)),
            successor.clone(),
            None,
        ),
        (
            "11 * y + x by y",
            plus(scaled(11, y.clone()), x.clone()),
            y.clone(),
            None,
        ),
        (
            "x + 23 by 4 - y",
            plus(x.clone(), lit(23)),
            Term::intrinsic(Intrinsic::nat_sub(lit(4), y.clone())),
            None,
        ),
        ("x by 2", x.clone(), lit(2), None),
        ("2 * x by 2", scaled(2, x.clone()), lit(2), None),
        ("x by y + 1", x.clone(), successor.clone(), None),
        ("y by y + 1", y.clone(), successor.clone(), None),
    ];
    for (name, dividend, divisor, stepped) in rows {
        let quotient = |dividend: Term| {
            Term::intrinsic(Intrinsic::NatDiv {
                dividend,
                divisor: fold(divisor.clone()),
                non_zero: qed(),
            })
        };
        let remainder = |dividend: Term| {
            Term::intrinsic(Intrinsic::NatRem {
                dividend,
                divisor: fold(divisor.clone()),
                non_zero: qed(),
            })
        };
        let dividend = fold(dividend);
        let (steps, rest) = match stepped {
            Some((steps, rest)) => (steps, fold(rest)),
            None => (0, dividend.clone()),
        };
        let counted = match steps {
            0 => quotient(rest.clone()),
            _ => fold(plus(quotient(rest.clone()), lit(steps))),
        };
        assert_eq!(
            fold(quotient(dividend.clone())),
            counted,
            "{name}: the quotient"
        );
        assert_eq!(
            fold(remainder(dividend)),
            remainder(rest),
            "{name}: the remainder"
        );
    }

    let small = |half: fn(Term, Term) -> Intrinsic| {
        fold(Term::intrinsic(half(lit(3), plus(y.clone(), lit(4)))))
    };
    assert_eq!(
        small(|dividend, divisor| Intrinsic::NatDiv {
            dividend,
            divisor,
            non_zero: qed()
        }),
        lit(0),
        "`3 / (y + 4)`"
    );
    assert_eq!(
        small(|dividend, divisor| Intrinsic::NatRem {
            dividend,
            divisor,
            non_zero: qed()
        }),
        lit(3),
        "`3 % (y + 4)`"
    );
}

// A reader holds two summands one only as written. Two occurrences of one polymorphic name carry independently minted instances, and at two instances they are two atoms to it, as two calls at two arguments are: whether they are one number is the checker's conversion's to say, through the classing it asks of the atoms a pair hands back (`curios-analysis`'s `Classes::of`). A reader that left the levels out would hold one two terms that conversion refuses at a level where their types differ. The same summand at one instance cancels.
#[test]
fn summands_cancel_only_as_written() {
    let instanced = |level: u32| {
        Term::instance(
            Global::Authored(Qualifier::from(["g"])),
            vec![crate::Level::constant(level)],
        )
    };

    assert!(
        matches!(
            peel_nat_terms(
                &fold(plus(instanced(0), lit(1))),
                &fold(plus(instanced(0), lit(1))),
            ),
            Some(Deduction::Equal)
        ),
        "`g<0> + 1` is one number with itself",
    );
    assert!(
        matches!(
            peel_nat_terms(
                &fold(plus(instanced(0), lit(1))),
                &fold(plus(instanced(1), lit(1))),
            ),
            Some(Deduction::Equivalent(_))
        ),
        "`g<0> + 1` and `g<1> + 1` are two atoms to the reader, undecided",
    );

    let applied = |argument: Term| Term::apply(instanced(0), vec![argument]);
    assert!(
        matches!(
            peel_nat_terms(
                &fold(plus(applied(symbol(1, "x")), lit(1))),
                &fold(plus(applied(symbol(2, "y")), lit(1))),
            ),
            Some(Deduction::Equivalent(_))
        ),
        "`g<0>(x) + 1` and `g<0>(y) + 1` are undecided, not one number",
    );
}

// A product's factors are atoms as written too: a factor at two universe instances is two factors to the reader, at every pair of levels, and the product at one instance is one number with itself.
#[test]
fn a_factor_at_two_universe_instances_is_two_factors_to_the_reader() {
    let instanced = |level: u32| {
        Term::instance(
            Global::Authored(Qualifier::from(["g"])),
            vec![crate::Level::constant(level)],
        )
    };
    let product = |level: u32| {
        fold(plus(
            Term::intrinsic(Intrinsic::nat_mul(instanced(level), symbol(1, "x"))),
            lit(1),
        ))
    };

    assert!(matches!(
        peel_nat_terms(&product(0), &product(0)),
        Some(Deduction::Equal)
    ));
    for level in 1..32 {
        assert!(
            !matches!(
                peel_nat_terms(&product(0), &product(level)),
                Some(Deduction::Equal)
            ),
            "`g<0> · x + 1` and `g<{level}> · x + 1` are two numbers to the reader",
        );
    }
}

// The rules of a window, a get and a set over a sequence read any reduced `Succ` as one generator or more, so a count of none left standing over its tail is a step taken that is not there, and a proof of `False`.
#[test]
fn no_successors_over_a_term_reduce_to_the_term() {
    let over =
        |floor: u32, inner: Term| Term::intrinsic(Intrinsic::Nat(Nat::Succ(floor.into(), inner)));
    let x = symbol(0, "x");

    assert_eq!(fold(over(0, lit(0))), lit(0));
    assert_eq!(fold(over(0, x.clone())), x);
    assert_eq!(fold(over(0, over(0, lit(0)))), lit(0));
    assert_eq!(fold(over(0, over(2, x.clone()))), over(2, x.clone()));
    assert_eq!(fold(over(1, over(0, x.clone()))), over(1, x));
}
