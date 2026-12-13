//! What an integer is read as by case, with the operations defined by it, and deciding an `Int` comparison, including under symbols.
//!
//! An integer is `of_nat(n)` or, below zero, `-1 - of_nat(n)` ([`int_case`]), and its quotient, remainder and right shift are `Nat`'s at the natural it holds. A comparison is [`compare_nat`](super::compare_nat)'s signed twin over the group normal form.
//!
//! ℤ under `+` is a group, so every relation reads through the difference: `a ⋈ b` iff `a - b ⋈ 0`. [`int_cancellation`] moves that difference to the two sides by sign, and a pair whose residuals are both constants is decided by comparing them; a symbolic one by its preimages' order where both sides are widened naturals (`compare_preimages`), and by divisibility where that tells them apart ([`int_modular`]). Anything else is undecided and rebuilt from the residuals, so `i + a < i + b` and `a < b` reduce to one term, which conversion needs.

use {
    super::{Asked, image_bound, sum_bound},
    crate::{
        Build, Intrinsic, Nat, ReduceError, Reducer, Subterm, Term, int_cancellation,
        int_footprint, int_has_stuck_product, int_normalize, int_preimage, int_rebuild_cancelled,
        int_residuals, int_split_by_sign, int_terms,
    },
    curios_algebra::{Carrier, Comparison, Half, Modular},
    curios_common::recurse,
    curios_num::{Integer, Natural},
    std::collections::HashMap,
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

/// The structural outcome of comparing two `Int`s, with the operands their shared part cancelled off. A stuck product on either of two symbolic sides is distributed first, by name, and a side against a literal is read as it stands, as `compare_nat` reads a pair.
pub fn compare_int(
    reducer: &mut impl Reducer,
    left: Term,
    right: Term,
) -> Result<(Comparison, Term, Term), ReduceError> {
    compare_int_among(reducer, &mut Asked::default(), left, right)
}

/// [`compare_int`] inside a comparison that has asked about other pairs: what it is led to in turn is asked of `asked`.
pub fn compare_int_among(
    reducer: &mut impl Reducer,
    asked: &mut Asked,
    left: Term,
    right: Term,
) -> Result<(Comparison, Term, Term), ReduceError> {
    // A pair decides how much of itself to build, as `compare_nat` decides: two symbolic sides are distributed before they cancel, and a side against a literal stands, its constant and its divisor read through a product the fold left stuck.
    let (left, right) = match left.as_int().is_some() || right.as_int().is_some() {
        true => (left, right),
        false => (
            match int_has_stuck_product(&left) {
                true => int_normalize(reducer, left)?,
                false => left,
            },
            match int_has_stuck_product(&right) {
                true => int_normalize(reducer, right)?,
                false => right,
            },
        ),
    };
    let cancelled = int_cancellation(&left, &right);
    reducer.spend(sum_bound(int_residuals(&cancelled)))?;
    let (left, right) = int_rebuild_cancelled(cancelled, &left, &right);

    let outcome = match (left.as_int(), right.as_int()) {
        (Some(l), Some(r)) => Comparison::of(l.cmp(&r)),
        // Two sound verdicts, intersected: the preimages' order when both sides are widened naturals, and divisibility as `compare_nat` reads it — the argument needs every monomial to be an integer and nothing more, so it holds below zero, and the two constants are apart modulo the gcd exactly when their difference is, a product left standing read through.
        _ => {
            let pulled_back = compare_preimages(reducer, asked, &left, &right)?;
            match int_modular(&left).apart(&int_modular(&right)) {
                true => pulled_back.unequal(),
                false => pulled_back,
            }
        }
    };

    Ok((outcome, left, right))
}

/// A reduced `Int`'s constant and the divisor of its symbolic coefficients, read through every layer of its form as `nat_modular` reads a `Nat`'s. Once per node.
pub fn int_modular(term: &Term) -> Modular {
    int_modular_within(term, &mut HashMap::new())
}

/// [`int_modular`], with each node's reading remembered in `known`.
fn int_modular_within(term: &Term, known: &mut HashMap<usize, Modular>) -> Modular {
    if let Some(known) = known.get(&term.identity()) {
        return known.clone();
    }
    let modular = match &**term {
        Subterm::Intrinsic(Intrinsic::Int(value)) => Modular::literal(value.clone()),
        Subterm::Intrinsic(Intrinsic::IntAdd(left, right)) => {
            recurse(|| int_modular_within(left, known))
                .sum(&recurse(|| int_modular_within(right, known)))
        }
        Subterm::Intrinsic(Intrinsic::IntMul(left, right)) => {
            recurse(|| int_modular_within(left, known))
                .product(&recurse(|| int_modular_within(right, known)))
        }
        _ => Modular::atom(),
    };
    known.insert(term.identity(), modular.clone());
    modular
}

/// The verdict on two `Int`s that are, once their difference is split by sign, both non-negative combinations of widened naturals: the `Nat` comparison of their preimages, which is sound because ℕ → ℤ preserves and reflects order. `Stuck` for any other pair. What makes `0 <= Int/of_nat(n)` true — the floor a widened natural carries is `Nat`'s own, read through the embedding rather than restated.
///
/// It only ever decides: the neutral term the caller rebuilds on `Stuck` is its own residual pair, so a stuck comparison keeps the spelling its guard recorded.
fn compare_preimages(
    reducer: &mut impl Reducer,
    asked: &mut Asked,
    left: &Term,
    right: &Term,
) -> Result<Comparison, ReduceError> {
    // The two sides split by sign, a sum written back as wide as both, and then their preimages, a monomial for each of theirs.
    let summands = int_terms(left).1.len() + int_terms(right).1.len();
    reducer.spend(sum_bound(summands))?;
    reducer.spend(
        image_bound(&int_footprint(left)).saturating_add(image_bound(&int_footprint(right))),
    )?;
    let (left, right) = int_split_by_sign(left, right);
    match (int_preimage(&left), int_preimage(&right)) {
        (Some(left), Some(right)) => asked.verdict(reducer, Carrier::Natural, left, right),
        _ => Ok(Comparison::Stuck),
    }
}

/// Reduce an `Int` comparison through [`compare_int`]: `read` projects the outcome to this op's boolean, or `None` when the operands do not decide it, in which case the neutral term is rebuilt from the cancelled operands.
pub fn reduce_int_compare(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
    read: impl FnOnce(Comparison) -> Option<bool>,
    rebuild: impl FnOnce(Term, Term) -> Intrinsic,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    let (outcome, left, right) = compare_int(reducer, left, right)?;

    Ok(match read(outcome) {
        Some(value) => Subterm::Intrinsic(Intrinsic::Bool(value)),
        None => Subterm::Intrinsic(rebuild(left, right)),
    })
}
