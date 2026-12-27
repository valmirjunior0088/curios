//! The steps a shift, a bitwise operation, a power and an integer's operations take past two literals, each its defining equation's, held against the operation computed at every closed instantiation.

use {crate::reduce::intrinsic::test_support::*, crate::*, curios_num::Integer};

fn int(value: i32) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

fn and(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::NatAnd(left, right))
}

fn or(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::NatOr(left, right))
}

fn xor(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::NatXor(left, right))
}

fn shl(value: Term, count: Term) -> Term {
    Term::intrinsic(Intrinsic::NatShl(value, count))
}

fn shr(value: Term, count: Term) -> Term {
    Term::intrinsic(Intrinsic::NatShr(value, count))
}

fn pow(base: Term, exponent: Term) -> Term {
    Term::intrinsic(Intrinsic::NatPow(base, exponent))
}

// Soundness gate: a step is a definitional equation, and congruence carries a false one to `False`. Each written term is reduced open, where the step fires or leaves the operation stuck, and the reduct is then closed at every pair of values and compared with the operation computed on those values, which no step takes part in.
#[test]
fn a_step_computes_what_its_operation_does() {
    let (first, second) = (Free::local(0, Some("x")), Free::local(1, Some("y")));
    let (x, y) = (Term::free_var(&first), Term::free_var(&second));
    let over = |floor: u32, inner: &Term| plus(inner.clone(), lit(floor));

    let mut cases = Vec::new();
    let operations: [fn(Term, Term) -> Term; 3] = [and, or, xor];
    for operation in operations {
        cases.extend([
            operation(lit(0), y.clone()),
            operation(x.clone(), lit(0)),
            operation(over(1, &x), lit(0)),
            operation(over(1, &x), lit(3)),
            operation(lit(12), over(1, &y)),
            operation(over(1, &x), over(1, &y)),
            operation(over(5, &x), over(2, &y)),
            operation(over(256, &x), lit(255)),
            operation(scaled(2, over(1, &x)), over(7, &y)),
        ]);
    }
    cases.extend([
        shr(x.clone(), lit(0)),
        shr(over(9, &x), lit(3)),
        shr(over(7, &x), lit(3)),
        shr(x.clone(), over(1, &y)),
        shr(over(3, &x), over(1, &y)),
        shr(scaled(8, over(1, &x)), lit(2)),
        shl(x.clone(), lit(0)),
        shl(x.clone(), lit(3)),
        shl(over(1, &x), over(2, &y)),
        shl(lit(0), y.clone()),
        shr(
            over(300, &x),
            Term::intrinsic(Intrinsic::nat_mul(over(1, &x), over(1, &y))),
        ),
        pow(x.clone(), lit(0)),
        pow(x.clone(), lit(3)),
        pow(x.clone(), over(1, &y)),
        pow(over(1, &x), over(2, &y)),
        pow(lit(0), over(1, &y)),
        pow(lit(1), over(3, &y)),
        pow(lit(2), over(3, &plus(x.clone(), y.clone()))),
        pow(
            lit(2),
            Term::intrinsic(Intrinsic::nat_mul(over(1, &x), over(1, &y))),
        ),
    ]);

    for written in cases {
        let stepped = fold(written.clone());
        for a in 0..=20 {
            for b in 0..=20 {
                let close = |term: &Term| {
                    let closed = at(term.clone(), &first, lit(a));
                    fold(at(closed, &second, lit(b)))
                };
                assert_eq!(
                    close(&stepped),
                    close(&written),
                    "at x = {a}, y = {b}, a step took one value for another"
                );
            }
        }
    }
}

// The same at `Int`, each of whose operations steps by the form of each operand: a widened natural and `-1` less one, each as it stands and as a sum or a product of forms reduces to it.
#[test]
fn an_integers_step_computes_what_its_operation_does() {
    let (first, second) = (Free::local(0, Some("x")), Free::local(1, Some("y")));
    let (x, y) = (Term::free_var(&first), Term::free_var(&second));
    let widened = |natural: Term| Term::intrinsic(Intrinsic::NatToInt(natural));
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntAdd(left, right));
    let times = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntMul(left, right));

    let below = |natural: Term| Term::intrinsic(Intrinsic::IntSub(int(-1), widened(natural)));

    let forms = |natural: &Term| {
        [
            widened(natural.clone()),
            sum(widened(natural.clone()), int(3)),
            below(natural.clone()),
            sum(int(-4), below(natural.clone())),
            times(
                sum(widened(natural.clone()), int(2)),
                below(natural.clone()),
            ),
        ]
    };

    let mut cases = Vec::new();
    for dividend in forms(&x) {
        for divisor in [int(3), int(-4), int(1), int(-1)]
            .into_iter()
            .chain(forms(&y).into_iter().skip(1))
        {
            cases.push(Term::intrinsic(Intrinsic::int_div(
                dividend.clone(),
                divisor.clone(),
                qed(),
            )));
            cases.push(Term::intrinsic(Intrinsic::int_rem(
                dividend.clone(),
                divisor,
                qed(),
            )));
        }
        for count in [lit(0), lit(2), y.clone(), plus(y.clone(), lit(1))] {
            cases.push(Term::intrinsic(Intrinsic::IntShr(dividend.clone(), count)));
        }
        cases.push(Term::intrinsic(Intrinsic::IntAbs(dividend.clone())));
        for other in forms(&y) {
            let operations: [fn(Term, Term) -> Intrinsic; 6] = [
                Intrinsic::IntAdd,
                Intrinsic::IntSub,
                Intrinsic::IntMul,
                Intrinsic::IntAnd,
                Intrinsic::IntOr,
                Intrinsic::IntXor,
            ];
            for operation in operations {
                cases.push(Term::intrinsic(operation(dividend.clone(), other.clone())));
            }
        }
    }

    for written in cases {
        let stepped = fold(written.clone());
        assert!(
            !matches!(
                &*stepped,
                Subterm::Intrinsic(
                    Intrinsic::IntDiv { .. }
                        | Intrinsic::IntRem { .. }
                        | Intrinsic::IntShr(..)
                        | Intrinsic::IntAbs(..)
                        | Intrinsic::IntAdd(..)
                        | Intrinsic::IntMul(..)
                        | Intrinsic::IntAnd(..)
                        | Intrinsic::IntOr(..)
                        | Intrinsic::IntXor(..)
                )
            ),
            "an operation over two forms stood: {stepped:?}"
        );
        for a in 0..=12 {
            for b in 0..=12 {
                let close = |term: &Term| {
                    let closed = at(term.clone(), &first, lit(a));
                    fold(at(closed, &second, lit(b)))
                };
                assert_eq!(
                    close(&stepped),
                    close(&written),
                    "at x = {a}, y = {b}, a step took one value for another"
                );
            }
        }
    }
}

// What a step takes is its equation's and nothing more: an operation whose test is undecided is the atom it is, whatever law holds of it.
#[test]
fn a_shift_or_a_bitwise_operation_whose_test_is_undecided_stays_as_written() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));

    for written in [
        and(x.clone(), lit(0)),
        and(x.clone(), x.clone()),
        and(x.clone(), lit(255)),
        or(x.clone(), lit(0)),
        or(x.clone(), x.clone()),
        xor(x.clone(), x.clone()),
        shr(lit(0), y.clone()),
        shr(x.clone(), lit(4)),
        shr(scaled(16, x.clone()), lit(4)),
        shr(x.clone(), plus(y.clone(), lit(1))),
    ] {
        assert!(matches!(
            &*fold(written),
            Subterm::Intrinsic(
                Intrinsic::NatAnd(..)
                    | Intrinsic::NatOr(..)
                    | Intrinsic::NatXor(..)
                    | Intrinsic::NatShr(..)
            )
        ));
    }
}
