//! `abs` folded: a literal at both signs and past the machine word, each form of an integer, and an operand no form is read off, which stands as written.

use {
    crate::reduce::intrinsic::test_support::*,
    crate::*,
    curios_num::{Integer, Natural},
};

fn abs(operand: Term) -> Term {
    Term::intrinsic(Intrinsic::IntAbs(operand))
}

fn int(value: &Integer) -> Term {
    Term::intrinsic(Intrinsic::Int(value.clone()))
}

/// Zero, and the values either side of the i31's edge and of the machine word's at both signs, with one past 64 bits.
fn integers() -> Vec<Integer> {
    [0u32, 1, 30, 31, 63, 64, 70]
        .into_iter()
        .flat_map(|bits| {
            let magnitude = Integer::from(
                Natural::one()
                    .shl_within(&Natural::from(bits), u64::MAX)
                    .expect("a shift this small is built"),
            );
            [magnitude.clone(), -magnitude]
        })
        .chain([Integer::from(0i32)])
        .collect()
}

// A literal folds to its magnitude as `curios-num` computes it, at both signs, past the i31 and past 64 bits: the fold a running program's `abs` has to agree with.
#[test]
fn a_literal_folds_to_its_magnitude() {
    for value in integers() {
        assert_eq!(
            fold(abs(int(&value))),
            Term::intrinsic(Intrinsic::Nat(Nat::new(value.magnitude()))),
            "abs({value})"
        );
    }
}

// The magnitude is the natural a widened one holds, and one more than the natural a negative one does; an integer no form is read off keeps its magnitude, whatever is known of its sign.
#[test]
fn a_magnitude_is_its_operands_form() {
    let (x, i, j) = (sym(0, "x"), sym(1, "i"), sym(2, "j"));
    let widened = Term::intrinsic(Intrinsic::NatToInt(x.clone()));
    let below = Term::intrinsic(Intrinsic::IntSub(
        int(&Integer::from(-1i32)),
        widened.clone(),
    ));

    assert_eq!(fold(abs(widened)), x);
    assert_eq!(fold(abs(below)), fold(plus(x, lit(1))));
    for standing in [
        abs(i.clone()),
        abs(Term::intrinsic(Intrinsic::IntSub(i, j))),
    ] {
        assert_eq!(fold(standing.clone()), standing);
    }
}
