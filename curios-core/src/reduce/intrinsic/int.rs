//! What an integer is read as by case, and the operations defined by it.
//!
//! An integer is `of_nat(n)` or, below zero, `-1 - of_nat(n)` ([`int_case`]), and its quotient, remainder, right shift and two comparisons are `Nat`'s at the natural it holds.

use {
    super::{Relation, image_bound},
    crate::{
        Build, Intrinsic, Nat, ReduceError, Reducer, Subterm, Term, int_footprint,
        int_has_stuck_product, int_normalize, int_preimage,
    },
    curios_algebra::Half,
    curios_num::{Integer, Natural},
};

/// Which of its two forms a reduced integer is written in, and the natural that form holds.
pub enum IntCase {
    /// `of_nat(n)`.
    Natural(Term),
    /// `-1 - of_nat(n)`.
    Negative(Term),
}

/// A reduced integer read as one of its two forms, `None` where its sign is written nowhere, as a variable's is not. A product of two symbolic sums is distributed first where neither form is read of it as it stands, as `nat_case` distributes one, so an operation defined by a case on the sign steps wherever conversion holds its operand one with a form.
pub fn int_case(reducer: &mut impl Reducer, term: &Term) -> Result<Option<IntCase>, ReduceError> {
    let read = int_case_as_written(reducer, term)?;
    if read.is_some() || !int_has_stuck_product(term) {
        return Ok(read);
    }
    let term = int_normalize(reducer, term.clone())?;
    int_case_as_written(reducer, &term)
}

/// [`int_case`] of a term as it stands: the natural it is the image of, or the one `-1 - term` is, each a sum as wide as the term's.
fn int_case_as_written(
    reducer: &mut impl Reducer,
    term: &Term,
) -> Result<Option<IntCase>, ReduceError> {
    reducer.spend(image_bound(&int_footprint(term)))?;
    if let Some(natural) = int_preimage(term) {
        return Ok(Some(IntCase::Natural(natural)));
    }
    let below = reducer.reduce_forced(below_zero(term.clone()))?;
    reducer.spend(image_bound(&int_footprint(&below)))?;
    Ok(int_preimage(&below).map(IntCase::Negative))
}

/// `-1 - term`, which takes each form to the other.
fn below_zero(term: Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(literal(-1), term))
}

fn literal(value: i32) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

/// `Int/div` and `Int/rem` by their defining equations, a case on the sign of each operand over `Nat`'s own: two literals fold, two forms step to `Nat`'s division by the divisor's magnitude, and an operand no form is read of leaves the division the atom it is. What else holds of the two, Euclid's identity and a remainder's being below its divisor's magnitude among it, is a lemma of `/std/Int/DivMod`.
///
/// Over the magnitudes `a` of `of_nat(a)` and `m` of the divisor, the remainder of `of_nat(a)` is `a % m` and that of `-1 - of_nat(a)` is `m - (a % m + 1)`; the quotient is `a / m` under the divisor's sign for the first, and `-1 - a / m` under it for the second.
///
/// **A step carries the division's own proof.** `Nat`'s division asks `m != 0` of the magnitude where `Int`'s asks `d != 0` of the divisor, one proposition at either form, so the reduct owes nothing. A divisor that reduces to literal zero is past the domain the bound states, which only a hypothesis stating the impossible reaches, and the division stays stuck there, as [`reduce_nat_division`](super::reduce_nat_division) leaves its own.
pub fn reduce_int_division(
    reducer: &mut impl Reducer,
    dividend: &Term,
    divisor: &Term,
    non_zero: &Term,
    half: Half,
) -> Result<Subterm, ReduceError> {
    let dividend = reducer.reduce_forced(dividend.clone())?;
    let divisor = reducer.reduce_forced(divisor.clone())?;

    let cases = match (dividend.as_int(), divisor.as_int()) {
        (_, Some(by)) if by.is_zero() => None,
        (Some(of), Some(by)) => {
            let folded = match half {
                Half::Quotient => of.div(&by).ok().map(Intrinsic::Int),
                // The remainder lies in `[0, |d|)`, a natural.
                Half::Remainder => of
                    .rem(&by)
                    .ok()
                    .map(|rest| Intrinsic::Nat(Nat::new(rest.magnitude()))),
            };
            return Ok(Subterm::Intrinsic(
                folded.expect("a divisor that is not zero divides every integer"),
            ));
        }
        _ => match int_case(reducer, &divisor)? {
            Some(by) => int_case(reducer, &dividend)?.map(|of| (of, by)),
            None => None,
        },
    };
    let non_zero = non_zero.clone();
    let Some((of, by)) = cases else {
        return Ok(Subterm::Intrinsic(match half {
            Half::Quotient => Intrinsic::IntDiv {
                dividend,
                divisor,
                non_zero,
            },
            Half::Remainder => Intrinsic::IntRem {
                dividend,
                divisor,
                non_zero,
            },
        }));
    };

    let (by, below) = match by {
        IntCase::Natural(by) => (by, false),
        IntCase::Negative(by) => (Nat::rebuild(Natural::one(), by), true),
    };
    let halved = |dividend: Term, divisor: Term| {
        Term::intrinsic(match half {
            Half::Quotient => Intrinsic::NatDiv {
                dividend,
                divisor,
                non_zero,
            },
            Half::Remainder => Intrinsic::NatRem {
                dividend,
                divisor,
                non_zero,
            },
        })
    };
    let widened = |natural: Term| Term::intrinsic(Intrinsic::NatToInt(natural));
    let stepped = match (half, of) {
        (Half::Remainder, IntCase::Natural(of)) => halved(of, by),
        (Half::Remainder, IntCase::Negative(of)) => {
            let reached = Nat::rebuild(Natural::one(), halved(of, by.clone()));
            Term::intrinsic(Intrinsic::nat_sub(by, reached))
        }
        (Half::Quotient, IntCase::Natural(of)) => signed(below, widened(halved(of, by))),
        (Half::Quotient, IntCase::Negative(of)) => {
            signed(below, below_zero(widened(halved(of, by))))
        }
    };
    Ok(Term::unwrap_or_clone(reducer.reduce_forced(stepped)?))
}

/// `term`, or `0 - term` where `negated`.
fn signed(negated: bool, term: Term) -> Term {
    match negated {
        true => Term::intrinsic(Intrinsic::IntSub(literal(0), term)),
        false => term,
    }
}

/// `Int/shr` its fold left standing, by its defining equations, a case on the value's sign over `Nat`'s own: `of_nat(n)` shifted is `of_nat(shr(n, k))`, and `-1 - of_nat(n)` is `-1 - of_nat(shr(n, k))`, the floor of a quotient by a power of two being so below zero. A value no form is read of leaves the shift the atom it is, and what else holds of it is a lemma of `/std/Int/shr`. A shift carries no proof, so the reduct owes none.
pub fn then_shift_by_case(
    reducer: &mut impl Reducer,
    result: Subterm,
) -> Result<Subterm, ReduceError> {
    let Subterm::Intrinsic(Intrinsic::IntShr(value, count)) = &result else {
        return Ok(result);
    };
    let shifted = |natural: Term| {
        Term::intrinsic(Intrinsic::NatToInt(Term::intrinsic(Intrinsic::NatShr(
            natural,
            count.clone(),
        ))))
    };
    let stepped = match int_case(reducer, value)? {
        Some(IntCase::Natural(natural)) => shifted(natural),
        Some(IntCase::Negative(natural)) => below_zero(shifted(natural)),
        None => return Ok(result),
    };
    Ok(Term::unwrap_or_clone(reducer.reduce_forced(stepped)?))
}

/// `left <= right` or `left == right` at `Int`, by four defining equations, a case on the form of each side: two widened naturals compare as their naturals, two negatives as theirs, the other way about for `<=`, and of one of each the negative is below and the two are apart. Two literals fold, and a side no form is read of leaves the comparison stuck, as a match on it would be.
///
/// **A step is put to reduction as the comparison of naturals it is**, so an arm's equation about those naturals answers it.
pub fn reduce_int_compare(
    reducer: &mut impl Reducer,
    relation: Relation,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    let decided = |holds: bool| Ok(Subterm::Intrinsic(Intrinsic::Bool(holds)));
    if let (Some(left), Some(right)) = (left.as_int(), right.as_int()) {
        return decided(match relation {
            Relation::AtMost => left <= right,
            Relation::Equal => left == right,
        });
    }

    let forms = match int_case(reducer, &left)? {
        Some(form) => int_case(reducer, &right)?.map(|other| (form, other)),
        None => None,
    };
    let stepped = match forms {
        None => return Ok(Subterm::Intrinsic(relation.of_integers(left, right))),
        Some((IntCase::Natural(left), IntCase::Natural(right))) => {
            relation.of_naturals(left, right)
        }
        Some((IntCase::Negative(left), IntCase::Negative(right))) => match relation {
            Relation::AtMost => relation.of_naturals(right, left),
            Relation::Equal => relation.of_naturals(left, right),
        },
        Some((IntCase::Natural(_), IntCase::Negative(_))) => return decided(false),
        Some((IntCase::Negative(_), IntCase::Natural(_))) => {
            return decided(relation == Relation::AtMost);
        }
    };
    Ok(Term::unwrap_or_clone(
        reducer.reduce(Term::intrinsic(stepped))?,
    ))
}
