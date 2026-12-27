//! The comparisons of `Nat` and `Int`: what their defining equations answer, what they leave stuck, and that a step changes no truth value.

use {
    crate::reduce::intrinsic::{reduce_intrinsic, test_support::*},
    crate::{test_support::*, *},
    curios_num::Integer,
};

/// `comparison` folded all the way down.
fn folded(comparison: Intrinsic) -> Intrinsic {
    match reduce_intrinsic(&mut Folding, &comparison).expect("reduces") {
        Subterm::Intrinsic(intrinsic) => intrinsic,
        other => panic!("a comparison reduces to a `Bool` or to a comparison, not {other:?}"),
    }
}

fn int(value: i64) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

fn widened(natural: &Term) -> Term {
    Term::intrinsic(Intrinsic::NatToInt(natural.clone()))
}

/// `-1 - of_nat(natural)`, the form of an integer below zero.
fn negative(natural: &Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(int(-1), widened(natural)))
}

fn above(floor: u32, inner: &Term) -> Term {
    Nat::rebuild(floor.into(), inner.clone())
}

fn times(left: &Term, right: &Term) -> Term {
    Term::intrinsic(Intrinsic::nat_mul(left.clone(), right.clone()))
}

fn less(left: &Term, right: &Term) -> Term {
    Term::intrinsic(Intrinsic::nat_sub(left.clone(), right.clone()))
}

// The defining equations, at their own spellings: a zero on the left of a `<=` holds, a successor against zero fails, and the successors both sides have are taken off at once, whatever is left under them.
#[test]
fn a_comparison_of_naturals_computes_by_its_equations() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let truth = Intrinsic::Bool;
    for (comparison, reduct) in [
        (Intrinsic::nat_le(lit(0), x.clone()), truth(true)),
        (Intrinsic::nat_le(above(1, &x), lit(0)), truth(false)),
        (Intrinsic::nat_eql(lit(0), above(1, &x)), truth(false)),
        (Intrinsic::nat_eql(above(1, &x), lit(0)), truth(false)),
        (
            Intrinsic::nat_le(above(3, &x), above(5, &y)),
            Intrinsic::nat_le(x.clone(), above(2, &y)),
        ),
        (
            Intrinsic::nat_eql(above(5, &x), above(3, &y)),
            Intrinsic::nat_eql(above(2, &x), y.clone()),
        ),
        (Intrinsic::nat_le(lit(3), above(3, &x)), truth(true)),
        (Intrinsic::nat_le(above(4, &x), lit(3)), truth(false)),
        (
            Intrinsic::nat_le(above(3, &x), lit(3)),
            Intrinsic::nat_le(x.clone(), lit(0)),
        ),
    ] {
        assert_eq!(folded(comparison.clone()), reduct, "{comparison:?}");
    }
}

// A product of two successors is one, `(x + 1) * (y + 1)` being `(x + 1) * y + x + 1`, so it is at most no zero and is not zero: the product's step lays the successor bare.
#[test]
fn a_comparison_reads_a_successor_through_a_product() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let product = times(&above(1, &x), &above(1, &y));
    assert_eq!(
        folded(Intrinsic::nat_le(product.clone(), lit(0))),
        Intrinsic::Bool(false)
    );
    assert_eq!(
        folded(Intrinsic::nat_eql(lit(0), product)),
        Intrinsic::Bool(false)
    );
}

// What is true of the order and is none of its equations is left stuck, each a lemma of `/std`: a term against itself, a summand both sides have, a sum in the other order, a difference against its minuend, two floors a common divisor keeps apart, and the same at `Int`, whose forms are read where they are written and no further.
#[test]
fn no_law_of_the_order_is_read() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    let two = |term: &Term| times(&lit(2), term);
    let naturals = [
        ("x", x.clone(), x.clone()),
        (
            "x + y, x + z",
            add(x.clone(), y.clone()),
            add(x.clone(), z.clone()),
        ),
        ("x, x + y", x.clone(), add(x.clone(), y.clone())),
        ("x - y, x", less(&x, &y), x.clone()),
        ("2 * x, 2 * y + 1", two(&x), above(1, &two(&y))),
    ];
    for (name, left, right) in &naturals {
        for relation in [
            (|left, right| Intrinsic::nat_le(left, right)) as Relation,
            |left, right| Intrinsic::nat_eql(left, right),
        ] {
            let stuck = folded(relation(left.clone(), right.clone()));
            assert!(!matches!(stuck, Intrinsic::Bool(_)), "{name}: {stuck:?}");
            let stuck = folded(relation(widened(left), widened(right)));
            assert!(
                !matches!(stuck, Intrinsic::Bool(_)),
                "{name}, widened: {stuck:?}"
            );
        }
    }
    let i = sym(3, "i");
    for relation in [Intrinsic::IntLe as Relation, Intrinsic::IntEql] {
        let itself = relation(i.clone(), i.clone());
        assert_eq!(folded(itself.clone()), itself);
        let floored = |by: i64| Term::intrinsic(Intrinsic::IntAdd(i.clone(), int(by)));
        assert!(!matches!(
            folded(relation(floored(1), floored(2))),
            Intrinsic::Bool(_)
        ));
    }
}

// An integer's comparison is its naturals': of two widened naturals as they stand, of two negatives the other way about for `<=` and as they stand for `==`, and between one of each the negative is below and the two are apart.
#[test]
fn a_comparison_of_integers_is_its_naturals() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let truth = Intrinsic::Bool;
    for (comparison, reduct) in [
        (
            Intrinsic::IntLe(widened(&x), widened(&y)),
            Intrinsic::nat_le(x.clone(), y.clone()),
        ),
        (
            Intrinsic::IntLe(negative(&x), negative(&y)),
            Intrinsic::nat_le(y.clone(), x.clone()),
        ),
        (Intrinsic::IntLe(negative(&x), widened(&y)), truth(true)),
        (Intrinsic::IntLe(widened(&x), negative(&y)), truth(false)),
        (
            Intrinsic::IntEql(widened(&x), widened(&y)),
            Intrinsic::nat_eql(x.clone(), y.clone()),
        ),
        (
            Intrinsic::IntEql(negative(&x), negative(&y)),
            Intrinsic::nat_eql(x.clone(), y.clone()),
        ),
        (Intrinsic::IntEql(negative(&x), widened(&y)), truth(false)),
        (Intrinsic::IntEql(widened(&x), negative(&y)), truth(false)),
        (Intrinsic::IntLe(int(0), widened(&x)), truth(true)),
        (Intrinsic::IntLe(int(0), negative(&x)), truth(false)),
    ] {
        assert_eq!(folded(comparison.clone()), reduct, "{comparison:?}");
    }
}

// `-1 - i` takes each form of an integer to the other, so its sign test is the other answer to its operand's and is stuck where that is, at a variable: an arm's equation on `+0 <= i` is what decides it there. A complement is itself undone by a second one, at a variable as at each form.
#[test]
fn a_complement_is_undone_by_another_and_its_sign_test_is_the_other_answer() {
    let (x, i) = (sym(0, "x"), sym(1, "i"));
    let complement = |of: &Term| Term::intrinsic(Intrinsic::IntSub(int(-1), of.clone()));

    for integer in [i.clone(), widened(&x), negative(&x), int(4), int(-4)] {
        assert_eq!(
            Folding.reduce(complement(&complement(&integer))),
            Ok(integer)
        );
    }

    let sign = |of: &Term| folded(Intrinsic::IntLe(int(0), of.clone()));
    for (integer, holds) in [(widened(&x), true), (negative(&x), false)] {
        assert_eq!(sign(&integer), Intrinsic::Bool(holds));
        assert_eq!(sign(&complement(&integer)), Intrinsic::Bool(!holds));
    }
    let stuck = Intrinsic::IntLe(int(0), complement(&i));
    assert_eq!(folded(stuck.clone()), stuck);
}

// Soundness gate: whatever a comparison steps to is the comparison, at every value its symbols take. The sides are floors, sums, products and differences at `Nat`, and the two forms of an integer over them at `Int`; a literal pair is decided as the host decides it.
#[test]
fn a_step_of_a_comparison_changes_no_truth_value() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let naturals = [
        lit(0),
        lit(1),
        lit(3),
        x.clone(),
        y.clone(),
        above(1, &x),
        above(2, &y),
        add(x.clone(), y.clone()),
        above(3, &add(x.clone(), y.clone())),
        less(&x, &y),
        above(1, &less(&y, &x)),
        times(&lit(2), &x),
        times(&above(1, &x), &above(1, &y)),
        above(1, &times(&above(1, &x), &above(1, &y))),
    ];
    let integers = naturals
        .iter()
        .flat_map(|natural| [widened(natural), negative(natural)])
        .collect::<Vec<_>>();
    let naturals = naturals.to_vec();
    let at = |comparison: &Intrinsic, values: [u32; 2]| {
        let term = Term::intrinsic(comparison.clone());
        let closed =
            [(0, "x"), (1, "y")]
                .iter()
                .zip(values)
                .fold(term, |term, ((index, hint), value)| {
                    let binder = Free::local(*index, Some(*hint));
                    Scope::close(One, &[&binder], term).open(&[&lit(value)])
                });
        match &*Folding.reduce(closed).expect("reduces") {
            Subterm::Intrinsic(Intrinsic::Bool(value)) => *value,
            other => panic!("a closed comparison folds to a `Bool`, not {other:?}"),
        }
    };
    let mut decided = 0;
    for (sides, relations) in [
        (
            &naturals,
            [
                (|left, right| Intrinsic::nat_le(left, right)) as Relation,
                |left, right| Intrinsic::nat_eql(left, right),
            ],
        ),
        (&integers, [Intrinsic::IntLe as Relation, Intrinsic::IntEql]),
    ] {
        for (left, right) in sides
            .iter()
            .flat_map(|left| sides.iter().map(move |right| (left, right)))
        {
            for relation in relations {
                let comparison = relation(left.clone(), right.clone());
                let reduct = folded(comparison.clone());
                decided += usize::from(matches!(reduct, Intrinsic::Bool(_)));
                for values in (0..4).flat_map(|a| (0..4).map(move |b| [a, b])) {
                    assert_eq!(
                        at(&reduct, values),
                        at(&comparison, values),
                        "{comparison:?} steps to {reduct:?}, at {values:?}"
                    );
                }
            }
        }
    }
    assert!(decided > 100, "a grid that decided nothing holds vacuously");
}

// Two literals are decided as the host orders them, which is what the grid above reads a closed comparison by.
#[test]
fn a_comparison_of_literals_agrees_with_the_host() {
    let samples = [0u32, 1, 2, 5, 42, 255, 256, 1000];
    for (m, n) in samples
        .iter()
        .flat_map(|m| samples.iter().map(move |n| (*m, *n)))
    {
        let truth = Intrinsic::Bool;
        assert_eq!(folded(Intrinsic::nat_le(lit(m), lit(n))), truth(m <= n));
        assert_eq!(folded(Intrinsic::nat_eql(lit(m), lit(n))), truth(m == n));
        for (i, j) in [
            (i64::from(m), i64::from(n)),
            (-i64::from(m), i64::from(n)),
            (i64::from(m), -i64::from(n)),
            (-i64::from(m), -i64::from(n)),
        ] {
            assert_eq!(folded(Intrinsic::IntLe(int(i), int(j))), truth(i <= j));
            assert_eq!(folded(Intrinsic::IntEql(int(i), int(j))), truth(i == j));
        }
    }
}

// Soundness gate: the conversions preserve the number. `Int/of_nat` folds every literal — ℕ embeds in ℤ, both unbounded here — and `Int/to_nat` folds a non-negative to the same value and leaves a negative stuck like a zero divisor, never wrapping bits.
#[test]
fn conversion_folds_preserve_the_number() {
    for n in [
        0u64,
        1,
        0x3FFF_FFFF,
        0x4000_0000,
        0x7FFF_FFFF,
        0x8000_0000,
        0xFFFF_FFFF,
        0x1_0000_0000,
    ] {
        let nat = Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
        let reduced = reduce_intrinsic(&mut Inert, &Intrinsic::NatToInt(nat)).expect("reduces");
        assert_eq!(
            reduced,
            Subterm::Intrinsic(Intrinsic::Int(Integer::from(n))),
            "Int/of_nat changed the number on {n}",
        );
    }
    for i in [0i64, 1, 0x3FFF_FFFF, 0x7FFF_FFFF, 0x1_0000_0000] {
        let int = Term::intrinsic(Intrinsic::Int(Integer::from(i)));
        let reduced = reduce_intrinsic(
            &mut Inert,
            &Intrinsic::IntToNat {
                int,
                non_neg: qed(),
            },
        )
        .expect("reduces");
        assert_eq!(
            reduced,
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(i as u64))),
            "Int/to_nat changed the number on {i}",
        );
    }
    for i in [-1i64, -0x4000_0000, i32::MIN as i64, i64::MIN] {
        let int = Term::intrinsic(Intrinsic::Int(Integer::from(i)));
        let reduced = reduce_intrinsic(
            &mut Inert,
            &Intrinsic::IntToNat {
                int,
                non_neg: qed(),
            },
        );
        assert!(
            matches!(reduced, Ok(Subterm::Intrinsic(Intrinsic::IntToNat { .. }))),
            "Int/to_nat of the negative {i} did not stay stuck",
        );
    }
}
