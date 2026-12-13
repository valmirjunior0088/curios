//! `abs` folded: two literals' worth of grid at both signs and past the machine word, and an operand nothing leaves, which stands as written.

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

// A sum of both signs is read from one end, whichever it was written from: `abs(i - j)` and `abs(j - i)` are one term, the stuck node over one operand. An operand that already leads above zero is the node over it.
#[test]
fn a_sum_of_both_signs_is_read_from_one_end() {
    let (i, j) = (sym(0, "i"), sym(1, "j"));
    let minus =
        |left: &Term, right: &Term| Term::intrinsic(Intrinsic::IntSub(left.clone(), right.clone()));

    assert_eq!(fold(abs(minus(&i, &j))), fold(abs(minus(&j, &i))));
    assert_eq!(fold(abs(i.clone())), abs(i));
}

// A magnitude reads no sign, so an operand that leads below zero leaves no product outside its `abs` for a reducer to fold: over a reduced operand, the fold through a reducer that reduces nothing is the term the folding reducer reaches. A classing takes the fold over operands no reducer reduces again (`curios-analysis`'s `classify`), and reads what it builds as it stands.
#[test]
fn a_magnitude_leading_below_zero_builds_its_own_normal_form() {
    let (i, j) = (sym(0, "i"), sym(1, "j"));
    let minus =
        |left: &Term, right: &Term| Term::intrinsic(Intrinsic::IntSub(left.clone(), right.clone()));
    for operand in [minus(&i, &j), minus(&j, &i)] {
        let reduced = fold(operand.clone());
        let inert: Term = reduce_intrinsic(&mut Inert, &Intrinsic::IntAbs(reduced))
            .expect("the inert reducer spends nothing")
            .into();
        assert_eq!(inert, fold(abs(operand)));
    }
}
