//! `pow` folded: a closed power as `curios-num` computes it, and the node that stands, which is read no further.

use {crate::reduce::intrinsic::test_support::*, crate::*, curios_num::Natural};

fn pow(base: Term, exponent: Term) -> Term {
    Term::intrinsic(Intrinsic::NatPow(base, exponent))
}

fn mul(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::nat_mul(left, right))
}

fn nat(value: Natural) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

// A closed power folds to what `curios-num` computes: at zero and at one, the bases that decide a power alone, at a base in the i31, at one past it and at one past 64 bits, each to exponents that keep the power in the i31, take it past it and take it past 64 bits. `pow(0, 0)` is one, and zero and one answer at an exponent past the host's word, where no count is read. These are the folds a running program's `pow` has to agree with.
#[test]
fn a_closed_power_folds_to_the_number_crates_power() {
    let bases = [0u128, 1, 2, 3, 10, 1 << 31, (1 << 64) + 1];
    for base in bases.map(Natural::from) {
        for exponent in [0u32, 1, 2, 5, 31, 64, 70] {
            assert_eq!(
                fold(pow(nat(base.clone()), lit(exponent))),
                nat(base.pow(exponent)),
                "pow({base:?}, {exponent})"
            );
        }
    }

    let past = nat(Natural::from(u128::from(u64::MAX) + 1));
    assert_eq!(fold(pow(lit(0), past.clone())), lit(0));
    assert_eq!(fold(pow(lit(1), past)), lit(1));
}

// A power whose exponent no successor is read off stands as written, whatever its base and whatever its exponent is a sum or a product of: a power of a sum, of a product, of a power, of one and of a literal that is itself a power are atoms, their laws lemmas.
#[test]
fn a_power_whose_exponent_holds_no_successor_stands_as_written() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));

    for atom in [
        pow(x.clone(), y.clone()),
        pow(lit(2), y.clone()),
        pow(lit(0), y.clone()),
        pow(lit(1), y.clone()),
        pow(x.clone(), fold(plus(y.clone(), z.clone()))),
        pow(x.clone(), scaled(2, y.clone())),
        pow(pow(x.clone(), y.clone()), z.clone()),
    ] {
        assert_eq!(fold(atom.clone()), atom);
    }
    assert_ne!(
        fold(pow(x.clone(), plus(y.clone(), z.clone()))),
        fold(mul(pow(x.clone(), y.clone()), pow(x.clone(), z.clone()))),
    );
    assert_ne!(
        fold(pow(mul(x.clone(), y.clone()), z.clone())),
        fold(mul(pow(x.clone(), z.clone()), pow(y.clone(), z.clone()))),
    );
    assert_ne!(
        fold(pow(lit(4), y.clone())),
        fold(mul(pow(lit(2), y.clone()), pow(lit(2), y.clone()))),
    );
    assert_ne!(
        fold(pow(x.clone(), mul(y.clone(), z.clone()))),
        fold(mul(pow(x.clone(), y), pow(x, z))),
    );
}

// A left shift is the product by the power of two at its count whatever the count is, at `Nat` and at `Int`, whose power is `Nat`'s widened: at a variable, and at the sum put for it, so the equation is closed under substitution.
#[test]
fn a_left_shift_is_its_product_by_a_power_at_a_count_and_at_a_sum_put_for_it() {
    let count = Free::local(0, Some("k"));
    let k = Term::free_var(&count);
    let (x, i) = (sym(1, "x"), sym(2, "i"));
    let sum = plus(plus(sym(3, "a"), scaled(2, sym(4, "b"))), lit(1));

    for (shift, product) in [
        (
            Term::intrinsic(Intrinsic::NatShl(x.clone(), k.clone())),
            mul(x, pow(lit(2), k.clone())),
        ),
        (
            Term::intrinsic(Intrinsic::IntShl(i.clone(), k.clone())),
            Term::intrinsic(Intrinsic::IntMul(
                i,
                Term::intrinsic(Intrinsic::NatToInt(pow(lit(2), k))),
            )),
        ),
    ] {
        assert_eq!(fold(shift.clone()), fold(product.clone()));
        assert_eq!(
            fold(at(shift, &count, sum.clone())),
            fold(at(product, &count, sum.clone())),
        );
    }
}
