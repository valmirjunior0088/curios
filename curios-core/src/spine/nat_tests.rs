//! What the constructors of `Nat` conclude of two naturals.

use super::{test_support::*, *};

// Inversion and conversion read two naturals by their successors: the ones both have come off, two runs of them over nought are one or two, and a successor is no nought. Nothing is concluded where a law would be needed: `x + y + 1` against `y + x + 1` is left the two sums, and two sums with no successor are no pair of its at all.
#[test]
fn two_naturals_are_taken_apart_by_their_successors() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let nat = |value: Nat| Intrinsic::Nat(value);
    let read = |left: Nat, right: Nat| peel_intrinsic(&nat(left), &nat(right));

    assert!(matches!(
        read(Nat::new(3u32), Nat::new(3u32)),
        Some(Deduction::Equal)
    ));
    assert!(matches!(
        read(Nat::new(3u32), Nat::new(5u32)),
        Some(Deduction::Impossible)
    ));
    assert!(matches!(
        read(Nat::new(0u32), nat_of(1, x.clone())),
        Some(Deduction::Impossible)
    ));
    assert!(matches!(
        read(Nat::new(2u32), nat_of(3, x.clone())),
        Some(Deduction::Impossible)
    ));
    assert!(matches!(
        read(Nat::new(5u32), nat_of(3, x.clone())),
        Some(Deduction::Equivalent((left, right)))
            if left == Term::intrinsic(nat(Nat::new(2u32))) && right == x
    ));

    let (one_way, other) = (add(x.clone(), y.clone()), add(y.clone(), x.clone()));
    assert!(matches!(
        read(nat_of(1, one_way.clone()), nat_of(1, other.clone())),
        Some(Deduction::Equivalent((left, right))) if left == one_way && right == other
    ));
    assert!(peel_intrinsic(as_intrinsic(&one_way), as_intrinsic(&other)).is_none());
}
