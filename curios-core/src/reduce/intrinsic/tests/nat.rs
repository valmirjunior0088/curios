//! `Nat` bounds, the steps a quotient and a remainder take, and the cancellation a symbolic operand admits.

use {
    crate::reduce::intrinsic::{Comparison, compare_nat, nat_bound, nat_least, test_support::*},
    crate::{spine::test_support::peel_nat_terms, test_support::*, *},
    curios_algebra::Deduction,
    curios_common::Qualifier,
    curios_num::{Integer, Natural},
};

/// `Int/rem(integer, modulus)`: a natural below its modulus at every integer, the shape whose bound is read off the term alone.
fn residue(modulus: u32, integer: Term) -> Term {
    Term::intrinsic(Intrinsic::IntRem {
        dividend: integer,
        divisor: Term::intrinsic(Intrinsic::Int(Integer::from(modulus))),
        non_zero: qed(),
    })
}

// Soundness gate: `nat_bound` must never under-report, because the comparison turns a bound into a definitional equation — an under-report there is a false equation, not merely a wrong value. Every closed instantiation of each bounded shape must land at or below the bound the oracle states for the shape itself.
#[test]
fn bound_upper_bounds_every_closed_instantiation() {
    for divisor in [1i64, -2, 7, 256, -1000] {
        let residue = |dividend: Term, divisor: i64| {
            Term::intrinsic(Intrinsic::IntRem {
                dividend,
                divisor: Term::intrinsic(Intrinsic::Int(Integer::from(divisor))),
                non_zero: qed(),
            })
        };
        let shape = residue(symbol(0, "i"), divisor);
        let bound = nat_bound(&shape).expect("an integer's remainder carries a bound");
        for dividend in [-100_000i64, -256, -1, 0, 1, 5, 255, 999, 100_000] {
            let value = fold(residue(
                Term::intrinsic(Intrinsic::Int(Integer::from(dividend))),
                divisor,
            ));
            let value = value
                .as_nat()
                .expect("closed")
                .to_natural()
                .expect("literal");
            assert!(
                value <= bound,
                "Int/rem({dividend}, {divisor}) exceeded its bound"
            );
        }
    }

    // The arms below state a shape once and then substitute every sample *into that shape*, rather than rebuilding a parallel closed term by hand: a block whose closed spelling could drift from the shape the bound was read off is checking two things rather than one. Each is the block its arm owes — the gate enumerates nothing, so an arm without one leaves it passing while checking nothing.
    let x = Free::local(0, Some("x"));
    let y = Free::local(1, Some("y"));
    let z = Free::local(2, Some("z"));
    // A bounded operand for the arms that read one: an integer's remainder, the one shape whose bound is read off the term alone, its dividend a widened natural so that the samples close it.
    let digit = residue(
        256,
        Term::intrinsic(Intrinsic::NatToInt(Term::free_var(&z))),
    );
    let samples = [
        (0u32, 0u32, 0u32),
        (1, 1, 1),
        (5, 3, 17),
        (1000, 7, 255),
        (100_000, 999, 256),
        (7, 100_000, 100_000),
    ];

    let under = |shape: Term, name: &str| {
        let bound = nat_bound(&shape).expect("the shape carries a bound");
        for (left, right, sample) in samples {
            let closed = at(shape.clone(), &x, lit(left));
            let closed = at(closed, &y, lit(right));
            let closed = fold(at(closed, &z, lit(sample)));
            let value = closed
                .as_nat()
                .expect("closed")
                .to_natural()
                .expect("literal");
            assert!(
                value <= bound,
                "{name} exceeded its bound at x = {left}, y = {right}, z = {sample}",
            );
        }
    };

    // Truncated subtraction reads the left bound alone, so it has to hold at every subtrahend — including the samples far larger than the minuend, where the difference truncates to zero.
    under(
        Term::intrinsic(Intrinsic::nat_sub(digit.clone(), Term::free_var(&x))),
        "Int/rem(z, 256) - x",
    );

    // A sum and a product read both operands' bounds.
    under(
        plus(digit.clone(), digit.clone()),
        "Int/rem(z, 256) + Int/rem(z, 256)",
    );
    under(
        Term::intrinsic(Intrinsic::nat_mul(digit.clone(), digit.clone())),
        "Int/rem(z, 256) * Int/rem(z, 256)",
    );
}

// A quotient and a remainder step by one case, whether the divisor fits the dividend, so each takes the steps that test decides and stands over what is left: a floor that holds the divisor three times is three steps, a divisor with a symbol over its floor is taken where the dividend holds it whole, as often as it does, a bounded one as often as its bound fits, and a dividend below its divisor has no whole one and is what is left. The controls stand as they are: a symbol alone, which may be either side of the divisor, and a multiple of a symbol, whose quotient is Euclid's lemma and no step.
#[test]
fn a_quotient_and_a_remainder_step_where_the_divisor_is_seen_to_fit() {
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
            Some((2, x.clone())),
        ),
        (
            "11 * y + x by y",
            plus(scaled(11, y.clone()), x.clone()),
            y.clone(),
            Some((11, x.clone())),
        ),
        (
            "x + 23 by a residue of 5",
            plus(x.clone(), lit(23)),
            residue(5, y.clone()),
            Some((
                5,
                Term::intrinsic(Intrinsic::nat_sub(
                    plus(x.clone(), lit(23)),
                    scaled(5, residue(5, y.clone())),
                )),
            )),
        ),
        ("x by 2", x.clone(), lit(2), None),
        ("2 * x by 2", scaled(2, x.clone()), lit(2), None),
        ("x by y + 1", x.clone(), successor.clone(), None),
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
        fold(Term::intrinsic(half(y.clone(), plus(y.clone(), lit(1)))))
    };
    assert_eq!(
        small(|dividend, divisor| Intrinsic::NatDiv {
            dividend,
            divisor,
            non_zero: qed()
        }),
        lit(0),
        "`y / (y + 1)`"
    );
    assert_eq!(
        small(|dividend, divisor| Intrinsic::NatRem {
            dividend,
            divisor,
            non_zero: qed()
        }),
        y,
        "`y % (y + 1)`"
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

// A bounded operand decides a comparison the floors cannot: `Int/rem(i, 256)` is a stuck remainder the structural body has nothing to say about, yet it is below `256` for every `i`. The control is a natural's remainder, whose bound is Euclid's lemma and no reading of the term.
#[test]
fn a_bounded_operand_decides_a_comparison_against_a_literal() {
    let mut reducer = Folding;
    let mut against = |side: &Term, limit: u32| {
        compare_nat(&mut reducer, side.clone(), lit(limit))
            .expect("reduces")
            .0
    };
    let bounded = residue(256, symbol(0, "i"));
    assert_eq!(against(&bounded, 256), Comparison::Lt);
    assert_eq!(against(&bounded, 200), Comparison::Stuck);

    let remainder = Term::intrinsic(Intrinsic::NatRem {
        dividend: symbol(0, "x"),
        divisor: lit(256),
        non_zero: qed(),
    });
    assert_eq!(against(&remainder, 256), Comparison::Stuck);
}

// Soundness gate for the lower bound, the mirror of the gates above: `nat_least` must never over-report, because the comparison turns what a side is at least into a verdict. Each shape is taken as its fold leaves it, is at least what the gate states of it, and is held to that at every sample: a product of two floored sums is at least the product of the floors, a factor nothing is known of takes its product to zero, and a difference, a right shift and a power are at least nothing whatever they are taken from.
#[test]
fn least_lower_bounds_every_closed_instantiation() {
    let x = Free::local(0, Some("x"));
    let y = Free::local(1, Some("y"));
    let (count, other) = (Term::free_var(&x), Term::free_var(&y));
    let samples = [(0u32, 0u32), (1, 1), (5, 3), (3, 5), (0, 9), (9, 0)];
    let shl = |value: Term, count: Term| Term::intrinsic(Intrinsic::NatShl(value, count));
    let mul = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_mul(left, right));

    let above = |shape: Term, name: &str, stated: u32| {
        let reduced = fold(shape);
        let least = nat_least(&reduced);
        assert_eq!(least, Natural::from(stated), "what {name} is at least");
        for (left, right) in samples {
            let closed = at(reduced.clone(), &x, lit(left));
            let value = fold(at(closed, &y, lit(right)))
                .as_nat()
                .expect("closed")
                .to_natural()
                .expect("literal");
            assert!(
                least <= value,
                "{name} fell below its bound at x = {left}, y = {right}"
            );
        }
    };

    above(
        mul(plus(count.clone(), lit(2)), plus(other.clone(), lit(3))),
        "(x + 2) * (y + 3)",
        6,
    );
    above(
        plus(
            mul(plus(count.clone(), lit(1)), plus(other.clone(), lit(1))),
            lit(2),
        ),
        "(x + 1) * (y + 1) + 2",
        3,
    );
    above(
        mul(other.clone(), plus(count.clone(), lit(1))),
        "y * (x + 1)",
        0,
    );
    above(
        Term::intrinsic(Intrinsic::NatShr(
            plus(count.clone(), lit(4)),
            other.clone(),
        )),
        "shr(x + 4, y)",
        0,
    );
    above(
        Term::intrinsic(Intrinsic::nat_sub(
            plus(count.clone(), lit(4)),
            other.clone(),
        )),
        "(x + 4) - y",
        0,
    );
    // A power is at least nothing, whatever its base: what it is at least is a lemma by induction on its exponent.
    let pow = |base: Term, exponent: Term| Term::intrinsic(Intrinsic::NatPow(base, exponent));
    above(pow(lit(2), count.clone()), "pow(2, x)", 0);
    above(pow(lit(0), count.clone()), "pow(0, x)", 0);
    above(plus(shl(lit(1), count.clone()), lit(2)), "shl(1, x) + 2", 2);
    above(plus(count, lit(4)), "x + 4", 4);
}

/// What a sum is at least and what bounds it are read once per node: sixty levels each adding the level below to itself, over `x + 1`, a tree no walk per path finishes, answer in the graph's own size — at least two to the sixtieth, and bounded by nothing.
#[test]
fn a_shared_sum_is_bounded_once_per_node() {
    let mut term = add(sym(0, "x"), lit(1));
    for _ in 0..60 {
        term = add(term.clone(), term);
    }

    assert_eq!(nat_least(&term), Natural::from(1u64 << 60));
    assert_eq!(nat_bound(&term), None);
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
