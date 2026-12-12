//! The algebraic rewrites a fold falls through to when its operands are not both literals.
//!
//! A total fold answers from values alone; these answer from *form* — an idempotent lattice operation on one operand, a ring identity, a self-comparison — so a term with a symbol in it still decides. Each is applied by [`then_laws`] only after the value fold declined, which is what keeps a law from ever contradicting arithmetic.

use {
    crate::{
        Build, Declaration, Intrinsic, Nat, Subterm, Term, int_is_minus_one, int_is_zero, same_atom,
    },
    curios_algebra::{Carrier, Pair, Reduct},
    curios_num::Integer,
};

/// A binary fold's laws beside its two-literal case, tried on what that case left neutral: a literal unit on one side yields the other operand, a literal absorbing element yields itself, and two structurally identical operands yield what idempotence or self-cancellation says. Every one is an equation on the carrier's values that holds for every value of its symbolic side, which is what makes it admissible in a fold both checkers share — see `documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`. Run after the fold rather than inside it because every binary helper already rebuilds its neutral from the operands it reduced, so the laws read them back off the neutral and the helpers keep one signature; a fold that produced a literal has no operands to read and passes through.
pub fn then_laws(result: Subterm, laws: impl FnOnce(&Term, &Term) -> Option<Term>) -> Subterm {
    let Subterm::Intrinsic(intrinsic) = &result else {
        return result;
    };
    let operands = intrinsic.operands();
    let [left, right] = operands.as_slice() else {
        return result;
    };
    match laws(left, right) {
        Some(term) => Term::unwrap_or_clone(term),
        None => result,
    }
}

/// The bitwise lattice on ℤ, as `curios-algebra`'s `Operation::bitwise_identity` states it: `0` absorbs `and` and is the unit of `or` and `xor`; `-1` is the unit of `and` and absorbs `or`; `and` and `or` are idempotent and `xor` self-cancels. What is read here is whether an operand is zero or `-1` and whether the two are one term. At ℕ the operations hold no law in a fold: each steps as its defining equation does (`reduce_nat_bitwise`).
pub fn bitwise_laws(left: &Term, right: &Term, op: &Intrinsic) -> Option<Term> {
    let Declaration::Operation {
        carrier: Carrier::Integer,
        operation,
        ..
    } = op.algebra()
    else {
        return None;
    };
    let pair = Pair {
        left_zero: int_is_zero(left),
        right_zero: int_is_zero(right),
        left_ones: int_is_minus_one(left),
        right_ones: int_is_minus_one(right),
        same: same_atom(Carrier::Integer, left, right),
    };
    Some(match operation.bitwise_identity(pair)? {
        Reduct::Left => left.clone(),
        Reduct::Right => right.clone(),
        Reduct::Zero => Term::intrinsic(Intrinsic::Int(Integer::from(0i32))),
        Reduct::Ones => Term::intrinsic(Intrinsic::Int(Integer::from(-1i32))),
    })
}

/// A shift by `0` is the value, and a shifted `0` is `0`, on ℤ — the two shift laws that build nothing, which is why they are the two stated here: a law beside a fold takes no reducer to charge. The one that builds, `shl(x, k) = 2ᵏ · x` for a literal `k`, is `then_coefficient`'s, which has the reducer in hand and charges the coefficient before it exists. The count is a natural.
pub fn shift_laws(left: &Term, right: &Term, op: &Intrinsic) -> Option<Term> {
    let Declaration::Operation {
        carrier: Carrier::Integer,
        operation,
        ..
    } = op.algebra()
    else {
        return None;
    };
    let pair = Pair {
        left_zero: int_is_zero(left),
        right_zero: Nat::is_zero(right),
        ..Pair::default()
    };
    operation.shift_identity(pair).map(|_| left.clone())
}
