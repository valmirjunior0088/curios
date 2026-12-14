//! The two comparisons of `Nat`, `<=` and `==`, by their defining equations.
//!
//! **A comparison is a match on its two sides and computes as one.** `0 <= n` is `true`, `m + 1 <= 0` is `false` and `m + 1 <= n + 1` is `m <= n`; `0 == 0` is `true`, a side that is zero against a successor is `false`, and two successors compare as what is under them. `Int`'s are `Nat`'s of the naturals its two forms hold ([`reduce_int_compare`](super::reduce_int_compare)).
//!
//! **Nothing else of the order is read.** That `n <= n`, that a summand both sides carry cancels, that a difference is at most its minuend, that a bound which fails is the strict one the other way: each is a lemma of `/std`, which a proof cites, so a rule of the order is checked as any theorem is and never trusted.

use {
    super::nat_case,
    crate::{Intrinsic, Nat, ReduceError, Reducer, Subterm, Term},
    curios_num::Natural,
};

/// One of the two comparisons a number is read by.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Relation {
    AtMost,
    Equal,
}

impl Relation {
    /// The comparison of two naturals.
    pub fn of_naturals(self, left: Term, right: Term) -> Intrinsic {
        match self {
            Relation::AtMost => Intrinsic::nat_le(left, right),
            Relation::Equal => Intrinsic::nat_eql(left, right),
        }
    }

    /// The comparison of two integers.
    pub fn of_integers(self, left: Term, right: Term) -> Intrinsic {
        match self {
            Relation::AtMost => Intrinsic::IntLe(left, right),
            Relation::Equal => Intrinsic::IntEql(left, right),
        }
    }

    /// What the comparison of two naturals is, where one of them is known to be zero or past it, and `None` where the match on them is stuck.
    fn ended(self, left: Reached, right: Reached) -> Option<bool> {
        match (self, left, right) {
            (Relation::AtMost, Reached::Zero, _) => Some(true),
            (Relation::Equal, Reached::Zero, Reached::Zero) => Some(true),
            (_, Reached::Successor, Reached::Zero)
            | (Relation::Equal, Reached::Zero, Reached::Successor) => Some(false),
            _ => None,
        }
    }
}

/// What a match on a natural finds.
#[derive(Clone, Copy)]
enum Reached {
    Zero,
    Successor,
    /// Neither, as of a variable: the match is stuck on it.
    Open,
}

impl Reached {
    fn of(floor: &Natural, inner: &Term) -> Self {
        match (floor.is_zero(), Nat::is_zero(inner)) {
            (false, _) => Reached::Successor,
            (true, true) => Reached::Zero,
            (true, false) => Reached::Open,
        }
    }
}

/// `left <= right` or `left == right` at `Nat`: the successors both sides have are taken off at once, so many steps of one equation, and what is left is an answer or the comparison it is stuck at.
///
/// A side whose product of two symbolic sums stands undistributed is read through it as a match on it is (`nat_case`), so taking off what is written may lay bare a successor that is not, and the sides are read again until they share none.
pub fn reduce_nat_compare(
    reducer: &mut impl Reducer,
    relation: Relation,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let mut left = reducer.reduce_forced(left.clone())?;
    let mut right = reducer.reduce_forced(right.clone())?;
    loop {
        let (left_floor, left_inner) = nat_case(reducer, &left)?;
        let (right_floor, right_inner) = nat_case(reducer, &right)?;
        let shared = (&left_floor).min(&right_floor).clone();
        let (left_floor, right_floor) = (left_floor - &shared, right_floor - &shared);

        let ended = relation.ended(
            Reached::of(&left_floor, &left_inner),
            Reached::of(&right_floor, &right_inner),
        );
        if let Some(holds) = ended {
            return Ok(Subterm::Intrinsic(Intrinsic::Bool(holds)));
        }
        // A side nothing is taken off stands as it was reduced, a product it holds undistributed.
        if shared.is_zero() {
            return Ok(Subterm::Intrinsic(relation.of_naturals(left, right)));
        }
        left = Nat::rebuild(left_floor, left_inner);
        right = Nat::rebuild(right_floor, right_inner);
    }
}
