//! Peels that decide a value up to the order of its operands: a conjunction's leaf set, the symmetric comparisons and bitwise operations, and two comparisons' sides paired by identity.

use {
    super::{test_support::*, *},
    curios_num::Rounding,
    std::panic::{AssertUnwindSafe, catch_unwind},
};

fn and(left: Term, right: Term) -> Intrinsic {
    Intrinsic::BoolAnd(left, right)
}

// `&&` is a semilattice on its leaves, so a commuted, reassociated or repeated conjunction is the same set of leaves and the same value. Decided as a set rather than by spelling the tree one way, which is what the `&&`/`||` cliff was.
#[test]
fn peel_bool_decides_a_commuted_and_reassociated_conjunction_equal() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));

    let nested = and(Term::intrinsic(and(x.clone(), y.clone())), z.clone());
    let commuted = and(z, Term::intrinsic(and(y.clone(), x.clone())));
    assert!(
        matches!(peel_bool(&nested, &commuted), Some(Deduction::Equal)),
        "`(x && y) && z` and `z && (y && x)` are one value"
    );

    let repeated = and(Term::intrinsic(and(x.clone(), y.clone())), x.clone());
    let once = and(y, x);
    assert!(
        matches!(peel_bool(&repeated, &once), Some(Deduction::Equal)),
        "a repeated leaf is the leaf"
    );
}

// The control: unlike leaf sets are undecided, not unequal, since the values may still agree — so the peel declines to the caller's congruence and never clashes.
#[test]
fn peel_bool_declines_unlike_leaf_sets_without_clashing() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));

    let this = and(x.clone(), y);
    let that = and(x.clone(), z);
    assert!(
        matches!(peel_bool(&this, &that), Some(Deduction::Undecided)),
        "`x && y` against `x && z` is the congruence's"
    );

    let disjunction = Intrinsic::BoolOr(x.clone(), x);
    assert!(
        peel_bool(&this, &disjunction).is_none(),
        "a conjunction against a disjunction is not this peel's"
    );
}

// A symmetric comparison is one value with its operands in either order, and it is decided here rather than respelled at the fold, since a guard's refinement is keyed on its written spelling.
#[test]
fn peel_symmetric_decides_a_swapped_comparison_equal() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));

    let this = Intrinsic::nat_eql(x.clone(), y.clone());
    let that = Intrinsic::nat_eql(y.clone(), x.clone());
    assert!(
        matches!(peel_symmetric(&this, &that), Some(Deduction::Equal)),
        "`x == y` and `y == x` are one value"
    );

    let unlike = Intrinsic::nat_eql(x.clone(), z);
    assert!(
        matches!(peel_symmetric(&this, &unlike), Some(Deduction::Undecided)),
        "`x == y` against `x == z` is the congruence's"
    );

    let ordered = Intrinsic::nat_lt(x.clone(), y.clone());
    let reversed = Intrinsic::nat_lt(y, x);
    assert!(
        peel_symmetric(&ordered, &reversed).is_none(),
        "an order relation is not symmetric and is not this peel's"
    );
}

// The bitwise lattice on ℕ commutes as `xor` on `Bool` does, and for the same reason it is a peel and not a spelling: a bitwise operand may be what a guard refines on, and its key is recorded as written.
#[test]
fn peel_symmetric_decides_a_swapped_bitwise_operation_equal() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));

    for (this, that) in [
        (
            Intrinsic::NatAnd(x.clone(), y.clone()),
            Intrinsic::NatAnd(y.clone(), x.clone()),
        ),
        (
            Intrinsic::NatOr(x.clone(), y.clone()),
            Intrinsic::NatOr(y.clone(), x.clone()),
        ),
        (
            Intrinsic::NatXor(x.clone(), y.clone()),
            Intrinsic::NatXor(y.clone(), x.clone()),
        ),
    ] {
        assert!(
            matches!(peel_symmetric(&this, &that), Some(Deduction::Equal)),
            "a bitwise operation is one value with its operands swapped"
        );
    }

    let shifted = Intrinsic::NatShl(x.clone(), y.clone());
    let reversed = Intrinsic::NatShl(y, x);
    assert!(
        peel_symmetric(&shifted, &reversed).is_none(),
        "a shift is not symmetric and is not this peel's"
    );
}

// A binary64 sum, a product, `min` and `max` commute on every bit pattern, the model's NaN rule reading no operand's position, and a sum or a product commutes in the one direction it is rounded in: the direction is part of the operation, so a sum toward zero against the swapped sum toward positive is two operations, which the peel does not read and the congruence then tells apart.
//
// Mutation-checked: an `Intrinsic::algebra` that declares every direction's sum one operation decides the last pair `Equal`.
#[test]
fn peel_symmetric_decides_a_swapped_float_operation_equal_in_one_direction_alone() {
    let (a, b) = (sym(0, "a"), sym(1, "b"));
    let toward_zero = Rounding::TowardZero;

    for (this, that) in [
        (
            Intrinsic::FltAdd(toward_zero, a.clone(), b.clone()),
            Intrinsic::FltAdd(toward_zero, b.clone(), a.clone()),
        ),
        (
            Intrinsic::FltMul(toward_zero, a.clone(), b.clone()),
            Intrinsic::FltMul(toward_zero, b.clone(), a.clone()),
        ),
        (
            Intrinsic::FltMin(a.clone(), b.clone()),
            Intrinsic::FltMin(b.clone(), a.clone()),
        ),
        (
            Intrinsic::FltMax(a.clone(), b.clone()),
            Intrinsic::FltMax(b.clone(), a.clone()),
        ),
    ] {
        assert!(
            matches!(peel_symmetric(&this, &that), Some(Deduction::Equal)),
            "a float operation is one value with its operands swapped"
        );
    }

    let toward_positive = Rounding::TowardPositive;
    for (this, that) in [
        (
            Intrinsic::FltAdd(toward_zero, a.clone(), b.clone()),
            Intrinsic::FltAdd(toward_positive, b.clone(), a.clone()),
        ),
        (
            Intrinsic::FltMul(toward_zero, a.clone(), b.clone()),
            Intrinsic::FltMul(toward_positive, b.clone(), a.clone()),
        ),
    ] {
        assert!(
            peel_symmetric(&this, &that).is_none(),
            "two rounding directions are two operations"
        );
        assert!(peel_commutative(&this, &that).is_none());
    }
}

// Two comparisons' sides are paired by identity, not by the positions the linear views' rank order put them in: `y != w` against `x != y` leaves `w` against `x`, which is what solves a metavariable standing for `w` wherever its number sorts it.
#[test]
fn peel_comparison_pairs_sides_by_identity_not_by_position() {
    let (w, x, y) = (sym(0, "w"), sym(1, "x"), sym(2, "y"));
    assert_eq!(
        peel_comparison(
            &Intrinsic::NatNeq(y.clone(), w.clone()),
            &Intrinsic::NatNeq(x.clone(), y)
        ),
        Some(Conclusion::Sufficient((w, x))),
    );
}

#[test]
fn peel_comparison_decides_a_swapped_comparison_equal() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    assert_eq!(
        peel_comparison(
            &Intrinsic::IntEql(x.clone(), y.clone()),
            &Intrinsic::IntEql(y, x)
        ),
        Some(Conclusion::Equal),
    );
}

// No side in common is a pair the peel does not read, and neither is an equality against a disequality: the shape congruence keeps both.
#[test]
fn peel_comparison_declines_where_no_side_is_shared() {
    let (v, w, x, y) = (sym(0, "v"), sym(1, "w"), sym(2, "x"), sym(3, "y"));
    assert!(
        peel_comparison(
            &Intrinsic::NatEql(v, w),
            &Intrinsic::NatEql(x.clone(), y.clone())
        )
        .is_none()
    );
    assert!(
        peel_comparison(
            &Intrinsic::NatEql(x.clone(), y.clone()),
            &Intrinsic::NatNeq(x, y)
        )
        .is_none()
    );
}

// One operand paired on each side, in either position, leaves the other two as a residual that is sufficient: the congruence of a commutative operation, read without the order the operands stand in.
#[test]
fn peel_commutative_pairs_one_operand_and_hands_back_the_other_two() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    for (left, right) in [
        (and(x.clone(), y.clone()), and(x.clone(), z.clone())),
        (and(x.clone(), y.clone()), and(z.clone(), x.clone())),
        (and(y.clone(), x.clone()), and(x.clone(), z.clone())),
        (and(y.clone(), x.clone()), and(z.clone(), x.clone())),
    ] {
        assert_eq!(
            peel_commutative(&left, &right),
            Some(Conclusion::Sufficient((y.clone(), z.clone()))),
        );
    }
}

// The controls: no operand paired is no pairing, which is the one case a positional congruence would still compare; an ordered comparison and a difference keep their positions; and two operations are not one.
#[test]
fn peel_commutative_declines_where_no_operand_is_paired_or_the_operation_does_not_commute() {
    let (w, x, y, z) = (sym(0, "w"), sym(1, "x"), sym(2, "y"), sym(3, "z"));
    assert!(peel_commutative(&and(w, x.clone()), &and(y.clone(), z.clone())).is_none());
    assert!(
        peel_commutative(
            &Intrinsic::NatLt(x.clone(), y.clone()),
            &Intrinsic::NatLt(x.clone(), z.clone())
        )
        .is_none()
    );
    assert!(
        peel_commutative(
            &Intrinsic::NatSub(x.clone(), y.clone()),
            &Intrinsic::NatSub(x.clone(), z.clone())
        )
        .is_none()
    );
    assert!(peel_commutative(&and(x.clone(), y), &Intrinsic::BoolOr(x, z)).is_none());
}

// The one pair two peels of the list both read: a commuted, reassociated conjunction is one set of leaves to `peel_bool` and two operands out of order to `peel_symmetric`. The pair is answered as the stronger of the two concludes whichever is asked first, and so by the list. Mutation-checked with `strongest` answering as the first asked does: `peel_symmetric` before `peel_bool` leaves the pair undecided.
#[test]
fn a_pair_two_peels_read_is_answered_as_the_stronger_does_whichever_is_asked_first() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));

    let nested = and(Term::intrinsic(and(x.clone(), y.clone())), z.clone());
    let commuted = and(z, Term::intrinsic(and(y, x)));
    assert!(
        matches!(
            peel_symmetric(&nested, &commuted),
            Some(Deduction::Undecided)
        ),
        "two operands that are not one pair swapped"
    );
    assert!(
        matches!(peel_bool(&nested, &commuted), Some(Deduction::Equal)),
        "and one set of leaves"
    );
    for peels in [
        [peel_bool as Peel, peel_symmetric],
        [peel_symmetric, peel_bool],
    ] {
        assert!(matches!(
            strongest(&peels, &nested, &commuted),
            Some(Deduction::Equal)
        ));
    }
    assert!(matches!(
        peel_spine(&nested, &commuted),
        Some(Deduction::Equal)
    ));
}

// Two peels that part over one pair, one concluding it equal and one impossible, are refused whichever is asked first, and with a residual between them: no honest peel is either of these two, so they are written here. Mutation-checked with the assertion out: the pair is answered as the first asked concludes.
#[test]
fn two_peels_that_part_over_a_pair_are_refused_whichever_is_asked_first() {
    fn equal(_: &Intrinsic, _: &Intrinsic) -> Option<Verdict> {
        Some(Deduction::Equal)
    }
    fn impossible(_: &Intrinsic, _: &Intrinsic) -> Option<Verdict> {
        Some(Deduction::Impossible)
    }
    fn residual(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
        Some(Deduction::Equivalent((
            Term::intrinsic(left.clone()),
            Term::intrinsic(right.clone()),
        )))
    }
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let (this, that) = (and(x.clone(), y.clone()), and(y, x));

    for peels in [
        [equal as Peel, residual, impossible],
        [impossible, residual, equal],
        [residual, equal, impossible],
    ] {
        let parted = catch_unwind(AssertUnwindSafe(|| strongest(&peels, &this, &that)));

        assert!(parted.is_err());
    }
    assert!(matches!(
        strongest(&[residual as Peel, equal, equal], &this, &that),
        Some(Deduction::Equal)
    ));
}

// Why conversion asks its two sufficient pairings before the list: the list answers the pairs they take apart, undecided, and an answer ends the asking. A comparison's sides out of order are `peel_symmetric`'s to decline, and an `Int` product is one summand to `peel_int_pair`.
#[test]
fn the_list_declines_a_pair_a_sufficient_pairing_takes_apart() {
    let (w, x, y) = (sym(0, "w"), sym(1, "x"), sym(2, "y"));

    let this = Intrinsic::NatNeq(y.clone(), w.clone());
    let that = Intrinsic::NatNeq(x.clone(), y.clone());
    assert_eq!(
        peel_comparison(&this, &that),
        Some(Conclusion::Sufficient((w.clone(), x.clone()))),
    );
    assert!(matches!(
        peel_spine(&this, &that),
        Some(Deduction::Undecided)
    ));

    let this = Intrinsic::IntMul(y.clone(), w.clone());
    let that = Intrinsic::IntMul(y, x.clone());
    assert!(matches!(
        peel_monomial(&this, &that),
        Some(Conclusion::Sufficient((left, right))) if left == w && right == x
    ));
    assert!(matches!(
        peel_spine(&this, &that),
        Some(Deduction::Undecided)
    ));
}

// Two `min` trees, or two `max` trees, are one value where they hold one set of leaves, however they are nested and whichever node carries a literal offset: `min(min(x, y), z)` against `min(z, min(y, x))`, a repeated leaf against one, and `min(min(x, y) + 1, z)` against `min(x + 1, min(y + 1, z))`. Unlike sets are undecided, never unequal, a `min` against a `max` is no pair of this peel, and neither is a `Flt`'s `min`, which commutes and is no semilattice conversion decides.
#[test]
fn peel_lattice_decides_two_trees_of_one_leaf_set_equal() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    let min = |left: &Term, right: &Term| Intrinsic::NatMin(left.clone(), right.clone());
    let node = |left: &Term, right: &Term| Term::intrinsic(min(left, right));
    let raised = |term: &Term| Nat::rebuild(1u32.into(), term.clone());

    for (this, that) in [
        (min(&node(&x, &y), &z), min(&z, &node(&y, &x))),
        (min(&node(&x, &y), &x), min(&y, &x)),
        (
            min(&raised(&node(&x, &y)), &z),
            min(&raised(&x), &node(&raised(&y), &z)),
        ),
    ] {
        assert!(
            matches!(peel_lattice(&this, &that), Some(Deduction::Equal)),
            "`{this:?}` and `{that:?}` hold one set of leaves"
        );
    }

    assert!(
        matches!(
            peel_lattice(&min(&x, &y), &min(&x, &z)),
            Some(Deduction::Undecided)
        ),
        "unlike leaf sets are the congruence's"
    );
    assert!(peel_lattice(&min(&x, &y), &Intrinsic::NatMax(x.clone(), y.clone())).is_none());
    assert!(
        peel_lattice(
            &Intrinsic::FltMin(x.clone(), y.clone()),
            &Intrinsic::FltMin(y, x)
        )
        .is_none(),
        "a float's `min` is no semilattice here"
    );
}

// Two trees that share all but one leaf on each side leave those two to compare, whichever way each is nested and wherever the odd leaf stands: `min(min(w, y), z)` against `min(x, min(y, z))` leaves `w` against `x`, which is what solves a metavariable standing for `w` under an association. Two leaves over on a side are no pair, and neither are two operations.
#[test]
fn peel_lattice_leaf_hands_back_the_one_leaf_two_trees_differ_in() {
    let (w, x, y, z) = (sym(0, "w"), sym(1, "x"), sym(2, "y"), sym(3, "z"));
    let min = |left: &Term, right: &Term| Intrinsic::NatMin(left.clone(), right.clone());
    let node = |left: &Term, right: &Term| Term::intrinsic(min(left, right));

    assert_eq!(
        peel_lattice_leaf(&min(&node(&w, &y), &z), &min(&x, &node(&y, &z))),
        Some(Conclusion::Sufficient((w.clone(), x.clone()))),
    );
    assert_eq!(
        peel_lattice_leaf(&min(&y, &w), &min(&x, &y)),
        Some(Conclusion::Sufficient((w.clone(), x.clone()))),
    );
    assert!(peel_lattice_leaf(&min(&w, &y), &min(&x, &z)).is_none());
    assert!(peel_lattice_leaf(&min(&w, &y), &Intrinsic::NatMax(x, y)).is_none());
}
