mod compare;
use compare::*;

mod cost;
use cost::*;
pub use cost::{Footprint, image_bound, product_bound, sum_bound};

mod free_monoid;
use free_monoid::*;

mod laws;
use laws::*;

mod magnitude;
use magnitude::*;

mod nat;
use nat::*;

mod int;
use int::*;

mod lattice;
use lattice::*;

mod scalar;
use scalar::*;

mod sign;
use sign::*;

use {
    super::{ReduceError, Reducer},
    crate::{
        Aligned, Build, Cost, Declaration, Extremum, FUSION_CAP, FreeMonoid, Fronts, Intrinsic,
        LinearViews, Nat, Operands, Probe, Sequence, Subterm, Term, fronts, int_distributes,
        int_footprint, int_multiply, int_negate, int_of_nat, int_preimage, int_sum, int_terms,
        normalize_concat, peel_first_atom, peel_first_elem,
    },
    curios_algebra::{Comparison, Half},
    curios_num::{Binary, Floating, Integer, Natural},
};

/// The power atom over one monomial of a shift's count: `pow(2, m)` on `Nat`, which `Int` widens.
fn nat_power(monomial: Term) -> Term {
    Term::intrinsic(Intrinsic::NatPow(
        Term::intrinsic(Intrinsic::Nat(Nat::new(2usize))),
        monomial,
    ))
}

/// Two stuck comparisons spelled across the family, aligned: a negated comparison — `Bool/not` is `xor(_, true)` once unfolded — first becomes its dual, `not(a < b)` reading `b <= a`, and `not(a == b)`, which is how `a != b` is spelled, staying as it is; then two `Nat` or `Int` comparisons are read through their linear views, a disequality among them, [`LinearViews::align`], and are one proposition where those agree and otherwise both respelled in the spelling the views give. `None` when nothing moved.
///
/// Asked for by name in the conversion chain both checkers run, and **probe-side only**, on the record `documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md` keeps: a guard's refinement is keyed on the guard's written spelling, so a fold that respelled a comparison would take every later occurrence past it, where a probe respelled inside the judgment leaves every recorded key as written. Total orders only: on `Flt` every ordered comparison against a NaN is false in both directions, so its negation is not the mirror, and the negation of an `Flt` comparison stays a leaf.
pub fn align_comparisons(
    reducer: &mut impl Reducer,
    this: &Intrinsic,
    that: &Intrinsic,
) -> Result<Option<Aligned>, ReduceError> {
    let this_dual = dual_of_negated(reducer, this)?;
    let that_dual = dual_of_negated(reducer, that)?;
    let moved = this_dual.is_some() || that_dual.is_some();
    let this = this_dual.unwrap_or_else(|| this.clone());
    let that = that_dual.unwrap_or_else(|| that.clone());

    Ok(match LinearViews::default().align(&this, &that) {
        Some(Aligned::Same) => Some(Aligned::Same),
        Some(respelled @ Aligned::Respelled(_)) => {
            reducer.spend(Cost::term(2))?;
            Some(respelled)
        }
        None => moved.then(|| Aligned::Respelled(Box::new((this, that)))),
    })
}

/// The dual of a negated comparison: an `xor` with a `true` operand whose other operand forces to an ordered or equality comparison on a total order, read as the comparison that is true exactly when it is false. `None` for anything else, the `Flt` comparisons included. Each forcing is a [`Probe`]: an operand with no value at the type level is read as written.
fn dual_of_negated(
    reducer: &mut impl Reducer,
    intrinsic: &Intrinsic,
) -> Result<Option<Intrinsic>, ReduceError> {
    let Intrinsic::BoolXor(left, right) = intrinsic else {
        return Ok(None);
    };
    let left = reducer
        .reduce_forced(left.clone())
        .probed()?
        .unwrap_or_else(|| left.clone());
    let right = reducer
        .reduce_forced(right.clone())
        .probed()?
        .unwrap_or_else(|| right.clone());
    let negated = match (left.as_bool(), right.as_bool()) {
        (Some(true), _) => right,
        (_, Some(true)) => left,
        _ => return Ok(None),
    };
    let Subterm::Intrinsic(comparison) = &*negated else {
        return Ok(None);
    };
    let Some(dual) = dual_comparison(comparison) else {
        return Ok(None);
    };
    reducer.spend(Cost::term(1))?;
    Ok(Some(dual))
}

/// The comparison that is true exactly when `comparison` is false, on a total order: `a <= b` against `b < a`, spelled `b + 1 <= a` ([`Intrinsic::nat_lt`]). `None` for anything else — an equality of `Nat` or `Int`, whose negation is the `xor` with `true` that `a != b` is spelled as and no other comparison, a `Flt` comparison, whose negation against a NaN is not the mirror, and a comparison of `Bool`'s, whose negation is a law `/std` states.
///
/// Its readers: [`align_comparisons`], which spells a negated probe as its dual, and both reducers' refinement probes, which ask a case equation recorded on a guard's written spelling under the guard's dual as well — the false arm of `n <= m` is the fact `m < n`, read the other way.
///
/// Read through `curios-algebra`'s `Operation::negation`, the operands swapped where it says so.
pub fn dual_comparison(comparison: &Intrinsic) -> Option<Intrinsic> {
    let Declaration::Operation {
        carrier,
        operation,
        operands: Operands::Two([left, right]),
    } = comparison.algebra()
    else {
        return None;
    };
    let (negation, swapped) = operation.negation(carrier)?;
    let (left, right) = match swapped {
        true => (right, left),
        false => (left, right),
    };
    Intrinsic::comparison(carrier, negation, left.clone(), right.clone())
}

/// The three pointwise rows fold by one rule: two wholly literal operands of one length combine in the packed representation, and anything else keeps the node it was written as.
///
/// **A concatenation of runs is wholly literal.** [`FUSION_CAP`] keeps the node of one whose runs are long rather than recopying them, and that node is the same closed value as the run it would have fused to; every other fold a closed concatenation reaches reads its spine, and this one reads its bytes, fused here (`bytes_runs`), where a lone literal is all it read before. Both operands are read before either is fused, so a fold that declines spends nothing on the operand it could read.
///
/// **Two literals of different lengths decline to fold rather than trapping.** The bound in the type is what forbids the pair, and the checker is what enforces it; a reducer that answered here would be deciding a proposition it may not construct — the defect `Intrinsic::signature`'s module documentation records the bound fields as existing to remove — and one that panicked would turn an ill-typed term into a crash instead of a report. Declining costs reductions and never an answer, which is `FreeMonoid::single_generator`'s trade at a different seam.
fn reduce_bytes_pointwise(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
    same_length: &Term,
    combine: impl Fn(&Binary, &Binary) -> Binary,
    rebuild: impl FnOnce(Term, Term, Term) -> Intrinsic,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;

    let length = |runs: &[Binary]| runs.iter().map(Binary::len).sum::<usize>();
    if let (Some(runs_left), Some(runs_right)) = (bytes_runs(&left), bytes_runs(&right))
        && length(&runs_left) == length(&runs_right)
    {
        // A lone run is read as it stands; only a concatenation is fused, and pays for it.
        let mut run = |runs: Vec<Binary>| match runs.as_slice() {
            [run] => Ok(run.clone()),
            runs => bytes_fused(reducer, &runs.iter().collect::<Vec<_>>()),
        };
        let run_left = run(runs_left)?;
        let run_right = run(runs_right)?;

        // Three payloads: each operand normalizes into a buffer of its own, and the combined run collects into a third.
        reducer.spend(Cost::packed_bytes(run_left.len() as u64).saturating_mul(3))?;

        return Ok(Subterm::Intrinsic(Intrinsic::Bytes(combine(
            &run_left, &run_right,
        ))));
    }

    Ok(Subterm::Intrinsic(rebuild(
        left,
        right,
        same_length.clone(),
    )))
}

/// How many symbolic summands a reduced `Nat` holds over its floor.
fn nat_summands(term: &Term) -> usize {
    Nat::summands(&Nat::decompose(term).1).len()
}

/// What the literal a sum or a difference of two reduced `Nat`s computes costs, by the widths of their floors: charged where both are closed literals or each holds a floor, and nothing where one side holds none and the other's stands.
fn nat_floors_bound(left: &Term, right: &Term) -> Cost {
    let (floor_left, inner_left) = Nat::decompose(left);
    let (floor_right, inner_right) = Nat::decompose(right);
    let closed = Nat::is_zero(&inner_left) && Nat::is_zero(&inner_right);
    match closed || !(floor_left.is_zero() || floor_right.is_zero()) {
        true => operand_bound(floor_left.bits(), floor_right.bits()),
        false => Cost::NOTHING,
    }
}

/// [`nat_floors_bound`] for two reduced `Int`s and their constants, spent, answering how many symbolic summands each holds.
fn int_literals_charged(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<(usize, usize), ReduceError> {
    let (constant_left, summands_left) = int_terms(left);
    let (constant_right, summands_right) = int_terms(right);
    let closed = summands_left.is_empty() && summands_right.is_empty();
    if closed || !(constant_left.is_zero() || constant_right.is_zero()) {
        reducer.spend(operand_bound(constant_left.bits(), constant_right.bits()))?;
    }

    Ok((summands_left.len(), summands_right.len()))
}

pub fn reduce_intrinsic(
    reducer: &mut impl Reducer,
    intrinsic: &Intrinsic,
) -> Result<Subterm, ReduceError> {
    match intrinsic {
        Intrinsic::BoolType => Ok(Subterm::Intrinsic(Intrinsic::BoolType)),
        Intrinsic::Bool(value) => Ok(Subterm::Intrinsic(Intrinsic::Bool(*value))),
        Intrinsic::BoolAnd(left, right) => reduce_bool_binary(
            reducer,
            left,
            right,
            |first| match first {
                true => Branch::Second,
                false => Branch::Literal(false),
            },
            Intrinsic::BoolAnd,
        ),
        Intrinsic::BoolOr(left, right) => reduce_bool_binary(
            reducer,
            left,
            right,
            |first| match first {
                true => Branch::Literal(true),
                false => Branch::Second,
            },
            Intrinsic::BoolOr,
        ),
        Intrinsic::BoolXor(left, right) => reduce_bool_binary(
            reducer,
            left,
            right,
            |first| match first {
                true => Branch::NegatedSecond,
                false => Branch::Second,
            },
            Intrinsic::BoolXor,
        ),
        Intrinsic::BoolEql(left, right) => reduce_bool_binary(
            reducer,
            left,
            right,
            |first| match first {
                true => Branch::Second,
                false => Branch::NegatedSecond,
            },
            Intrinsic::BoolEql,
        ),
        Intrinsic::NatType => Ok(Subterm::Intrinsic(Intrinsic::NatType)),
        Intrinsic::Nat(Nat::Zero) => Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero))),
        Intrinsic::Nat(Nat::Succ(spine, inner)) => {
            let inner = reducer.reduce_forced(inner.clone())?;

            Ok(match Term::unwrap_or_clone(inner) {
                Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(j, tail))) => {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(spine.clone() + j, tail)))
                }
                inner => {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(spine.clone(), Term::from(inner))))
                }
            })
        }
        Intrinsic::ByteType => Ok(Subterm::Intrinsic(Intrinsic::ByteType)),
        Intrinsic::Byte(value) => Ok(Subterm::Intrinsic(Intrinsic::Byte(*value))),
        // A round trip through `Byte/of_nat` is the number it was handed — `Intrinsic::undone`, which is what makes `Byte` transparent to the bounds oracle: a bound established in `Nat` survives the trip, where before the trip erased it.
        Intrinsic::ByteToNat(inner) => {
            let inner = reducer.reduce_forced(inner.clone())?;
            if let Some(operand) = intrinsic.undone(&inner) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }
            Ok(Subterm::Intrinsic(match &*inner {
                Subterm::Intrinsic(Intrinsic::Byte(value)) => {
                    Intrinsic::Nat(Nat::new(usize::from(*value)))
                }
                _ => Intrinsic::ByteToNat(inner),
            }))
        }
        // A closed operand past the carrier is *left stuck* rather than masked. Masking would make this total by changing a value, which is the one thing a narrowing may not do; the `below` field states the domain instead, so a program that cannot prove its operand small does not compile rather than silently computing a different byte, and one that reaches a closed operand past it does so under a hypothesis stating the impossible, where no byte answers the narrowing.
        Intrinsic::NatToByte { nat, below } => {
            let nat = reducer.reduce_forced(nat.clone())?;
            if let Some(operand) = intrinsic.undone(&nat) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }

            let byte = nat
                .as_nat()
                .and_then(|value| value.to_natural())
                .and_then(|value| u32::try_from(&value).ok())
                .and_then(|value| u8::try_from(value).ok());
            Ok(Subterm::Intrinsic(match byte {
                Some(value) => Intrinsic::Byte(value),
                None => Intrinsic::NatToByte {
                    nat,
                    below: below.clone(),
                },
            }))
        }
        Intrinsic::NatEql(left, right) => reduce_nat_compare(
            reducer,
            left,
            right,
            |c| match c {
                Comparison::Eq => Some(true),
                Comparison::Lt | Comparison::Gt | Comparison::Ne => Some(false),
                Comparison::Le | Comparison::Ge | Comparison::Stuck => None,
            },
            Intrinsic::nat_eql,
        ),
        // Addition combines the literal successor floors and recurses on the symbolic tails: `(il + sl) + (ir + sr) = (il + ir) + (sl + sr)`. A zero tail drops by the unit law; two non-zero tails stay as the neutral `add`. Lifting the combined floor back out with `rebuild` is what makes the unit laws and successor peeling *definitional* — `Nat/add(j + 1, m)` normalises to `(Nat/add(j, m)) + 1` — so an indexed constructor's target meets the goal's expected index without unification. The floor only ever moves outward, so the rewrite terminates.
        Intrinsic::NatAdd(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;
            reducer.spend(nat_floors_bound(&left, &right))?;
            reducer.spend(sum_bound(nat_summands(&left) + nat_summands(&right)))?;
            // Through the sum normal form, which is what merges like terms: `x + x` is `2 · x`, and `2 · x + 3 · x` is `5 · x`. Idempotent by construction — `Nat::summands` reads in the order `Nat::from_linear` writes — which is what lets the reducer rebuild a sum it was handed already reduced without changing it.
            Ok(Term::unwrap_or_clone(Nat::sum(&left, &right)))
        }
        // `(il + sl) - k` for a literal subtrahend `k`: when the floor covers it (`sl ≥ k`) the borrow stays within the floor and the tail `il ≥ 0` is untouched, so the result is `il + (sl - k)`. The subtraction twin of the addition floor law (and it gives `x - 0 = x` for any `x`, the unit law `NatAdd` already has): it turns the `succ e - 1` bounds the cons-slice rule produces back into `e`, so a slice over a symbolic cons keeps reducing instead of stalling on a stuck `Nat/sub`. Both-literal subtraction with `k` overshooting the floor truncates to zero; anything else stays neutral.
        Intrinsic::NatSub(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;
            // The same cancellation the comparisons take, and for the same law: a borrow never reaches what both sides carry, so `(x + a) - (x + b)` is `a - b` and the floor law below gets to see a literal subtrahend where it would otherwise have seen a sum.
            reducer.spend(nat_floors_bound(&left, &right))?;
            let cancelled = Nat::cancellation(&left, &right);
            reducer.spend(sum_bound(Nat::residuals(&cancelled)))?;
            let (left, right) = Nat::rebuild_cancelled(cancelled, &left, &right);
            let (sl, il) = Nat::decompose(&left);
            let (k, ir) = Nat::decompose(&right);

            if Nat::is_zero(&ir) {
                if sl >= k {
                    return Ok(Term::unwrap_or_clone(Nat::rebuild(sl - k, il)));
                }
                if Nat::is_zero(&il) {
                    return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)));
                }
            }
            // A zero minuend: `0 - x = 0` for every `x`, truncation being what makes it so.
            if Nat::is_zero(&left) {
                return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)));
            }
            // A neutral left that is itself a subtraction reassociates: `(a - b) - c = a - (b + c)` holds for truncated subtraction as it does for the integers, and the right-nested form is the one where a later literal subtrahend meets `a`'s floor. The sum is reduced so the cancellation above sees its summands, and the result re-enters this arm for the laws it may now satisfy.
            if let Subterm::Intrinsic(Intrinsic::NatSub(minuend, subtrahend)) = &*left {
                let subtrahend = reducer.reduce_forced(Term::intrinsic(Intrinsic::nat_add(
                    subtrahend.clone(),
                    right.clone(),
                )))?;
                return reduce_intrinsic(reducer, &Intrinsic::nat_sub(minuend.clone(), subtrahend));
            }
            Ok(Subterm::Intrinsic(Intrinsic::nat_sub(left, right)))
        }
        // Multiplication distributes in full, through `Nat::multiply`: every summand of one operand times every summand of the other, each product a monomial in canonical factor order, the results merged as a linear combination. The literal-factor floor law `(x + 1) · 2 = x · 2 + 2`, the unit and annihilation laws, the nested-factor fold `2 · (3 · x) = 6 · x`, a literal over a symbolic sum, a symbolic factor over a symbolic sum, and `x · y = y · x` are all the one rule; the floor only ever moves outward and a monomial is never nested, so the rewrite terminates.
        Intrinsic::NatMul(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;
            // **A product of two symbolic sums is its own weak-head form.** Distribution is the one quadratic step in the `Nat` normal form — every summand of one operand against every summand of the other — and a web of definitions each naming the one before it twice made it build 1 222 222 monomials to keep 25 412, to answer a comparison a head clash settles. A product with a literal or a single symbolic summand on either side distributes here as it always did, in O(summands); only sum × sum stays stuck, and `Nat::normalize` distributes it where a value is asked for by name — see `documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`.
            if !Nat::distributes(&left, &right) {
                return Ok(Subterm::Intrinsic(Intrinsic::nat_mul(left, right)));
            }
            reducer.spend(operand_bound(
                left.as_nat().map_or(0, |value| value.bits()),
                right.as_nat().map_or(0, |value| value.bits()),
            ))?;
            // A product over a symbol is written back distributed, as wide as its operands' monomials are long.
            reducer.spend(product_bound(
                &Nat::footprint(&left),
                &Nat::footprint(&right),
            ))?;
            Ok(Term::unwrap_or_clone(Nat::multiply(&left, &right)))
        }
        Intrinsic::NatDiv {
            dividend,
            divisor,
            non_zero,
        } => reduce_nat_division(reducer, dividend, divisor, non_zero, Euclid::Quotient),
        Intrinsic::NatRem {
            dividend,
            divisor,
            non_zero,
        } => reduce_nat_division(reducer, dividend, divisor, non_zero, Euclid::Remainder),
        Intrinsic::NatLe(left, right) => reduce_nat_compare(
            reducer,
            left,
            right,
            |c| match c {
                Comparison::Lt | Comparison::Eq | Comparison::Le => Some(true),
                Comparison::Gt => Some(false),
                Comparison::Ge | Comparison::Ne | Comparison::Stuck => None,
            },
            Intrinsic::nat_le,
        ),
        // Bitwise ops fold on unbounded ℕ, which the running program computes too: `and`, `or`, `xor` on the infinite binary expansion, `shl` as `· 2^n` and `shr` as `⌊·/2^n⌋`. The backend's i31 is a fast path that grows into a boxed magnitude, never a width that truncates.
        Intrinsic::NatAnd(left, right) => {
            let masked = then_laws(
                reduce_nat_binary(
                    reducer,
                    left,
                    right,
                    |l, r| l.checked_bitand(r).map(Intrinsic::Nat),
                    Intrinsic::NatAnd,
                )?,
                |l, r| bitwise_laws(l, r, intrinsic),
            );
            then_power_division(reducer, masked)
        }
        Intrinsic::NatOr(left, right) => Ok(then_laws(
            reduce_nat_binary(
                reducer,
                left,
                right,
                |l, r| l.checked_bitor(r).map(Intrinsic::Nat),
                Intrinsic::NatOr,
            )?,
            |l, r| bitwise_laws(l, r, intrinsic),
        )),
        Intrinsic::NatXor(left, right) => Ok(then_laws(
            reduce_nat_binary(
                reducer,
                left,
                right,
                |l, r| l.checked_bitxor(r).map(Intrinsic::Nat),
                Intrinsic::NatXor,
            )?,
            |l, r| bitwise_laws(l, r, intrinsic),
        )),
        // `min` and `max`, on `Nat` and on `Int`: a semilattice on a tree's leaves with a successor that distributes (`reduce_extremum`).
        Intrinsic::NatMin(left, right)
        | Intrinsic::NatMax(left, right)
        | Intrinsic::IntMin(left, right)
        | Intrinsic::IntMax(left, right) => {
            let (extremum, _, _) =
                Extremum::of(intrinsic).expect("a `min` or a `max` over `Nat` or `Int`");
            reduce_extremum(reducer, extremum, left, right)
        }
        // `pow`: its exponent a morphism from `(ℕ, +)` into `(ℕ, ·)` at its base (`reduce_nat_pow`).
        Intrinsic::NatPow(left, right) => reduce_nat_pow(reducer, left, right),
        Intrinsic::NatShl(left, right) => {
            let shifted = then_laws(reduce_nat_shl(reducer, left, right)?, |l, r| {
                shift_laws(l, r, intrinsic)
            });
            let shifted = then_coefficient(reducer, shifted, |coefficient, value| {
                Term::intrinsic(Intrinsic::nat_mul(
                    Term::intrinsic(Intrinsic::Nat(Nat::new(coefficient))),
                    value,
                ))
            })?;
            then_power(reducer, shifted, nat_power, |coefficient, value, powers| {
                let scaled = Term::intrinsic(Intrinsic::nat_mul(
                    Term::intrinsic(Intrinsic::Nat(Nat::new(coefficient))),
                    value,
                ));
                powers.into_iter().fold(scaled, |product, power| {
                    Term::intrinsic(Intrinsic::nat_mul(product, power))
                })
            })
        }
        Intrinsic::NatShr(left, right) => {
            let shifted = then_laws(
                reduce_nat_binary(
                    reducer,
                    left,
                    right,
                    |l, r| l.checked_shr(r).map(Intrinsic::Nat),
                    Intrinsic::NatShr,
                )?,
                |l, r| shift_laws(l, r, intrinsic),
            );
            let shifted = then_power_division(reducer, shifted)?;
            then_split_shift(reducer, shifted, Intrinsic::NatShr)
        }
        Intrinsic::IntType => Ok(Subterm::Intrinsic(Intrinsic::IntType)),
        Intrinsic::Int(value) => Ok(Subterm::Intrinsic(Intrinsic::Int(value.clone()))),
        // The signed comparisons read through the group's difference, as the `Nat` family reads through cancellation: `compare_int` moves what both sides share to one side by sign, and a pair whose residuals are two constants decides.
        Intrinsic::IntEql(left, right) => reduce_int_compare(
            reducer,
            left,
            right,
            |c| match c {
                Comparison::Eq => Some(true),
                Comparison::Lt | Comparison::Gt | Comparison::Ne => Some(false),
                Comparison::Le | Comparison::Ge | Comparison::Stuck => None,
            },
            Intrinsic::IntEql,
        ),
        // Addition, subtraction and negation all land in the signed sum normal form (`int_sum`): constants fold, like monomials merge by coefficient, and a subtraction is the sum with the subtrahend's coefficients negated, so `i - i` is `0` and `(i + 1) - 1` is `i` for a symbolic `i`, as `Nat`'s form decides them for its own carrier.
        Intrinsic::IntAdd(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;
            let (minuend, subtrahend) = int_literals_charged(reducer, &left, &right)?;
            reducer.spend(sum_bound(minuend + subtrahend))?;
            Ok(Term::unwrap_or_clone(int_sum(&left, &right)))
        }
        Intrinsic::IntSub(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;
            // The negated subtrahend is a sum written back too, ahead of the difference.
            let (minuend, subtrahend) = int_literals_charged(reducer, &left, &right)?;
            reducer.spend(sum_bound(subtrahend))?;
            reducer.spend(sum_bound(minuend + subtrahend))?;
            Ok(Term::unwrap_or_clone(int_sum(&left, &int_negate(&right))))
        }
        // Distributes past a constant or a single monomial and stays stuck between two symbolic sums, the line `NatMul` draws; `int_normalize` crosses it where a comparison asks.
        Intrinsic::IntMul(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;
            if let (Some(l), Some(r)) = (left.as_int(), right.as_int()) {
                reducer.spend(operand_bound(l.bits(), r.bits()))?;
            }
            if !int_distributes(&left, &right) {
                return Ok(Subterm::Intrinsic(Intrinsic::IntMul(left, right)));
            }
            reducer.spend(product_bound(&int_footprint(&left), &int_footprint(&right)))?;
            Ok(Term::unwrap_or_clone(int_multiply(&left, &right)))
        }
        Intrinsic::IntDiv {
            dividend,
            divisor,
            non_zero,
        } => reduce_int_division(
            reducer,
            dividend,
            divisor,
            Half::Quotient,
            |dividend, divisor| Intrinsic::IntDiv {
                dividend,
                divisor,
                non_zero: non_zero.clone(),
            },
        ),
        Intrinsic::IntRem {
            dividend,
            divisor,
            non_zero,
        } => reduce_int_division(
            reducer,
            dividend,
            divisor,
            Half::Remainder,
            |dividend, divisor| Intrinsic::IntRem {
                dividend,
                divisor,
                non_zero: non_zero.clone(),
            },
        ),
        Intrinsic::IntLe(left, right) => reduce_int_compare(
            reducer,
            left,
            right,
            |c| match c {
                Comparison::Lt | Comparison::Eq | Comparison::Le => Some(true),
                Comparison::Gt => Some(false),
                Comparison::Ge | Comparison::Ne | Comparison::Stuck => None,
            },
            Intrinsic::IntLe,
        ),
        // Bitwise ops fold on unbounded ℤ, which the running program computes too: `and`, `or`, `xor` on the infinite two's-complement expansion, `shl` as `· 2^n` and `shr` as the arithmetic `⌊·/2^n⌋`. The backend's signed i31 is a fast path that grows into a boxed magnitude, never a width that truncates.
        Intrinsic::IntAnd(left, right) => {
            let masked = then_laws(
                reduce_int_binary(
                    reducer,
                    left,
                    right,
                    |left, right| Some(Intrinsic::Int(left & right)),
                    Intrinsic::IntAnd,
                )?,
                |l, r| bitwise_laws(l, r, intrinsic),
            );
            then_power_division(reducer, masked)
        }
        Intrinsic::IntOr(left, right) => Ok(then_laws(
            reduce_int_binary(
                reducer,
                left,
                right,
                |left, right| Some(Intrinsic::Int(left | right)),
                Intrinsic::IntOr,
            )?,
            |l, r| bitwise_laws(l, r, intrinsic),
        )),
        Intrinsic::IntXor(left, right) => Ok(then_laws(
            reduce_int_binary(
                reducer,
                left,
                right,
                |left, right| Some(Intrinsic::Int(left ^ right)),
                Intrinsic::IntXor,
            )?,
            |l, r| bitwise_laws(l, r, intrinsic),
        )),
        // `abs`: the operand read through what leaves it — a literal factor, a negation, a power — and what is left compared or stuck (`reduce_int_abs`).
        Intrinsic::IntAbs(operand) => reduce_int_abs(reducer, operand),
        Intrinsic::IntShl(left, right) => {
            let shifted = then_laws(
                reduce_int_shift(
                    reducer,
                    left,
                    right,
                    shift_bound,
                    |value, amount| value.shl_within(&amount, u64::MAX),
                    Intrinsic::IntShl,
                )?,
                |l, r| shift_laws(l, r, intrinsic),
            );
            let shifted = then_coefficient(reducer, shifted, |coefficient, value| {
                Term::intrinsic(Intrinsic::IntMul(
                    Term::intrinsic(Intrinsic::Int(Integer::from(coefficient))),
                    value,
                ))
            })?;
            then_power(
                reducer,
                shifted,
                |monomial| Term::intrinsic(Intrinsic::NatToInt(nat_power(monomial))),
                |coefficient, value, powers| {
                    let scaled = Term::intrinsic(Intrinsic::IntMul(
                        Term::intrinsic(Intrinsic::Int(Integer::from(coefficient))),
                        value,
                    ));
                    powers.into_iter().fold(scaled, |product, power| {
                        Term::intrinsic(Intrinsic::IntMul(product, power))
                    })
                },
            )
        }
        Intrinsic::IntShr(left, right) => {
            let shifted = then_laws(
                reduce_int_shift(
                    reducer,
                    left,
                    right,
                    |value, amount| {
                        operand_bound(
                            value,
                            amount
                                .map_or(0, |amount| u64::from(u64::BITS - amount.leading_zeros())),
                        )
                    },
                    |value, amount| Some(&value >> &amount),
                    Intrinsic::IntShr,
                )?,
                |l, r| shift_laws(l, r, intrinsic),
            );
            let shifted = then_widened_shift(reducer, shifted)?;
            let shifted = then_power_division(reducer, shifted)?;
            then_split_shift(reducer, shifted, Intrinsic::IntShr)
        }
        Intrinsic::FltType => Ok(Subterm::Intrinsic(Intrinsic::FltType)),
        Intrinsic::Flt(flt) => Ok(Subterm::Intrinsic(Intrinsic::Flt(*flt))),
        Intrinsic::FltAdd(rounding, left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.sum(r, *rounding)),
            |l, r| Intrinsic::FltAdd(*rounding, l, r),
        ),
        // A difference is the sum with its subtrahend negated, in every direction, as the model defines it: a stuck one is spelled as that sum, so a difference and the sum it is are one term, as `Int`'s difference lands in its sum's normal form. The two nodes are charged before they are built.
        Intrinsic::FltSub(rounding, left, right) => {
            let difference = reduce_flt_binary(
                reducer,
                left,
                right,
                |l, r| Intrinsic::Flt(l.difference(r, *rounding)),
                |l, r| Intrinsic::FltSub(*rounding, l, r),
            )?;
            match difference {
                Subterm::Intrinsic(Intrinsic::FltSub(rounding, minuend, subtrahend)) => {
                    reducer.spend(Cost::term(2))?;
                    let negated = Term::intrinsic(Intrinsic::FltNeg(subtrahend));
                    reduce_intrinsic(reducer, &Intrinsic::FltAdd(rounding, minuend, negated))
                }
                folded => Ok(folded),
            }
        }
        Intrinsic::FltMul(rounding, left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.product(r, *rounding)),
            |l, r| Intrinsic::FltMul(*rounding, l, r),
        ),
        Intrinsic::FltDiv(rounding, left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.quotient(r, *rounding)),
            |l, r| Intrinsic::FltDiv(*rounding, l, r),
        ),
        // `%` is C's `fmod` over binary64: the exact remainder `x - trunc(x / y) * y`, sign of the dividend, never a rounding — the value `curios-emit`'s `$flt/rem` helper computes.
        Intrinsic::FltRem(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l % r),
            Intrinsic::FltRem,
        ),
        Intrinsic::FltMin(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.min(r)),
            Intrinsic::FltMin,
        ),
        Intrinsic::FltMax(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Flt(l.max(r)),
            Intrinsic::FltMax,
        ),
        // The three sign operations each move the sign bit and read no other, so a stuck composition of them is written in the one form its magnitude and sign have (`then_flt_sign_form`).
        Intrinsic::FltCopysign(left, right) => {
            let copied = reduce_flt_binary(
                reducer,
                left,
                right,
                |l, r| Intrinsic::Flt(l.copysign(r)),
                Intrinsic::FltCopysign,
            )?;
            then_flt_sign_form(reducer, copied)
        }
        Intrinsic::FltEql(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Bool(l.eql(r)),
            Intrinsic::FltEql,
        ),
        Intrinsic::FltLt(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Bool(l.lt(r)),
            Intrinsic::FltLt,
        ),
        Intrinsic::FltLe(left, right) => reduce_flt_binary(
            reducer,
            left,
            right,
            |l, r| Intrinsic::Bool(l.le(r)),
            Intrinsic::FltLe,
        ),
        Intrinsic::FltNeg(inner) => {
            let negated = reduce_flt_unary(
                reducer,
                inner,
                |v| Some(Intrinsic::Flt(-v)),
                Intrinsic::FltNeg,
            )?;
            then_flt_sign_form(reducer, negated)
        }
        Intrinsic::FltAbs(inner) => {
            let absolute = reduce_flt_unary(
                reducer,
                inner,
                |v| Some(Intrinsic::Flt(v.abs())),
                Intrinsic::FltAbs,
            )?;
            then_flt_sign_form(reducer, absolute)
        }
        Intrinsic::FltSqrt(rounding, inner) => reduce_flt_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(v.sqrt(*rounding))),
            |inner| Intrinsic::FltSqrt(*rounding, inner),
        ),
        // A rounding to an integral value is fixed by every direction: an integral value is one each of them leaves where it is, a NaN is quieted once, and a zero or an infinity is its own integral part. So a rounding of a stuck rounding is the inner one, whichever two directions they are.
        Intrinsic::FltRoundIntegral(rounding, inner) => {
            let rounded = reduce_flt_unary(
                reducer,
                inner,
                |v| Some(Intrinsic::Flt(v.round_integral(*rounding))),
                |inner| Intrinsic::FltRoundIntegral(*rounding, inner),
            )?;
            match rounded {
                Subterm::Intrinsic(Intrinsic::FltRoundIntegral(_, inner))
                    if matches!(&*inner, Subterm::Intrinsic(Intrinsic::FltRoundIntegral(..))) =>
                {
                    Ok(Term::unwrap_or_clone(inner))
                }
                rounded => Ok(rounded),
            }
        }
        Intrinsic::FltFma(rounding, a, b, c) => reduce_flt_ternary(
            reducer,
            (a, b, c),
            |a, b, c| Intrinsic::Flt(a.fma(b, c, *rounding)),
            |a, b, c| Intrinsic::FltFma(*rounding, a, b, c),
        ),
        // The two reinterpretations, whose round-trip laws are theorems of the model rather than a postulate: every one of the 2⁶⁴ bit patterns is a distinct float, so `of_le_bytes(to_le_bytes(x))` is `x` for every `x` and `to_le_bytes(of_le_bytes(b))` is `b` for every eight-byte `b`. Each reduces back through the other — `Intrinsic::undone` — the decoding's own bound stating the eight bytes.
        Intrinsic::FltToLeBytes(inner) => {
            let inner = reducer.reduce_forced(inner.clone())?;
            if let Some(operand) = intrinsic.undone(&inner) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }

            Ok(Subterm::Intrinsic(match inner.as_flt() {
                Some(value) => Intrinsic::Bytes(value.to_le_bytes()),
                None => Intrinsic::FltToLeBytes(inner),
            }))
        }
        Intrinsic::FltOfLeBytes { bytes, eight_bytes } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;

            // Decoding what `Flt/to_le_bytes` wrote is the float it was given — `Intrinsic::undone`.
            if let Some(operand) = intrinsic.undone(&bytes) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }

            let folded = match &*bytes {
                Subterm::Intrinsic(Intrinsic::Bytes(packed)) => {
                    Floating::of_le_bytes(packed).ok().map(Intrinsic::Flt)
                }
                _ => None,
            };

            Ok(Subterm::Intrinsic(match folded {
                Some(intrinsic) => intrinsic,
                None => Intrinsic::FltOfLeBytes {
                    bytes,
                    eight_bytes: eight_bytes.clone(),
                },
            }))
        }
        // The conversions preserve the number, never the bits — a bit view belongs to explicit `Bytes` casts. `Int/of_nat` is total: ℕ embeds in ℤ, and both are unbounded here. The runtime's carrier-range traps stay where they always were, at the `into_wasm` boundary.
        Intrinsic::NatToInt(inner) => {
            let inner = reducer.reduce_forced(inner.clone())?;

            // A round trip through `Int/to_nat` is the integer it was handed — `Intrinsic::undone`. Without it a bound established in `Int` is erased by the trip, which is what `/std/Map`'s `Key(Int)` has to reconstruct an operand across.
            if let Some(operand) = intrinsic.undone(&inner) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }
            // A magnitude widened back is its operand, or the operand negated, where the comparison decides which.
            if let Some(signed) = widened_magnitude(reducer, &inner)? {
                return Ok(Term::unwrap_or_clone(signed));
            }

            // Pushed through `Nat`'s normal form — a literal folds, a floor becomes the constant, a sum and a product widen summand by summand — since the widening is a semiring homomorphism; `int_of_nat` states it.
            Ok(Term::unwrap_or_clone(int_of_nat(reducer, &inner)?))
        }
        // Into `Flt` the conversions are total and take no proof: rounding is the canonical extension of the embedding, forced by the structure the way monus is for `Nat/sub`, in whichever direction the operation names, and a magnitude past the largest finite value answers what that direction sends an overflow to.
        Intrinsic::NatToFlt(rounding, inner) => reduce_nat_unary(
            reducer,
            inner,
            |v| {
                Some(Intrinsic::Flt(Floating::of_natural(
                    &v.to_natural()?,
                    *rounding,
                )))
            },
            |inner| Intrinsic::NatToFlt(*rounding, inner),
        ),
        // `Int/to_nat` of a negative literal is a value no natural holds — left stuck like a zero divisor, never wrapped. The bound the operation states is false there, so only a hypothesis stating the impossible reaches it, and no natural answers it. A symbolic operand rebuilds the neutral term too, carrying the proof it was handed.
        Intrinsic::IntToNat { int, non_neg } => {
            let int = reducer.reduce_forced(int.clone())?;

            // The other half of the round trip: ℕ embeds in ℤ, so a natural widened to `Int` narrows back to itself whatever proof the narrowing was handed — `Intrinsic::undone` — and so does any non-negative combination of widened naturals, which is the image of its preimage. `int_preimage` reads it; a single widened atom is its one-summand case.
            if let Some(operand) = intrinsic.undone(&int) {
                return reducer.reduce(operand.clone()).map(Term::unwrap_or_clone);
            }
            if int.as_int().is_none() {
                reducer.spend(image_bound(&int_footprint(&int)))?;
                if let Some(preimage) = int_preimage(&int) {
                    return Ok(Term::unwrap_or_clone(preimage));
                }
            }

            match int
                .as_int()
                .and_then(|value| Natural::try_from(&value).ok())
            {
                Some(number) => Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(number)))),
                None => Ok(Subterm::Intrinsic(Intrinsic::IntToNat {
                    int,
                    non_neg: non_neg.clone(),
                })),
            }
        }
        Intrinsic::IntToFlt(rounding, inner) => reduce_int_unary(
            reducer,
            inner,
            |v| Some(Intrinsic::Flt(Floating::of_integer(&v, *rounding))),
            |inner| Intrinsic::IntToFlt(*rounding, inner),
        ),
        // The two narrowings truncate toward zero and answer the *exact* unbounded natural or integer: `to_nat(3.0e9)` is `3000000000`, which the running program holds as a boxed magnitude. Outside the domain each bound states, the model declines and the neutral is rebuilt, carrying the proof it was handed.
        Intrinsic::FltToNat { flt, non_neg } => reduce_flt_unary(
            reducer,
            flt,
            |v| Some(Intrinsic::Nat(Nat::new(v.to_natural().ok()?))),
            |flt| Intrinsic::FltToNat {
                flt,
                non_neg: non_neg.clone(),
            },
        ),
        Intrinsic::FltToInt { flt, finite } => reduce_flt_unary(
            reducer,
            flt,
            |v| Some(Intrinsic::Int(v.to_integer().ok()?)),
            |flt| Intrinsic::FltToInt {
                flt,
                finite: finite.clone(),
            },
        ),
        // The two halves of the exact value, each folding through the one decomposition the model states and declining outside the domain the bound states, as the narrowings do.
        Intrinsic::FltMantissa { flt, finite } => reduce_flt_unary(
            reducer,
            flt,
            |v| Some(Intrinsic::Int(v.to_dyadic().ok()?.0)),
            |flt| Intrinsic::FltMantissa {
                flt,
                finite: finite.clone(),
            },
        ),
        Intrinsic::FltExponent { flt, finite } => reduce_flt_unary(
            reducer,
            flt,
            |v| Some(Intrinsic::Int(Integer::from(v.to_dyadic().ok()?.1))),
            |flt| Intrinsic::FltExponent {
                flt,
                finite: finite.clone(),
            },
        ),
        Intrinsic::BytesType => Ok(Subterm::Intrinsic(Intrinsic::BytesType)),
        Intrinsic::Bytes(run) => Ok(Subterm::Intrinsic(Intrinsic::Bytes(run.clone()))),
        Intrinsic::BytesLen(bytes) => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            // A value read whole is counted by folding its spine, without a `Bytes/length` rebuilt per operand and handed back to the reducer, which would re-walk every sub-spine of a deep concatenation.
            if let Some(total) = FreeMonoid::Bytes.measure(&bytes) {
                return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(total))));
            }
            // `length`'s own steps, `length([h, ..t])` being `length(t) + 1`, taken together over the generators the value opens with. Past them it is stuck: that a length is a sum over a concatenation, and what a fill's or a window's is, are lemmas of `/std`'s `Bytes`.
            match Sequence::Bytes.counted(&bytes) {
                Some((count, rest)) => reducer
                    .reduce(Term::intrinsic(Intrinsic::nat_add(
                        Term::intrinsic(Intrinsic::bytes_len(rest)),
                        Term::intrinsic(Intrinsic::Nat(Nat::new(count))),
                    )))
                    .map(Term::unwrap_or_clone),
                None => Ok(Subterm::Intrinsic(Intrinsic::bytes_len(bytes))),
            }
        }
        Intrinsic::BytesEql(left, right) => {
            let left = reducer.reduce_forced(left.clone())?;
            let right = reducer.reduce_forced(right.clone())?;

            // Equality's own steps over two values read together from their fronts: two ends are equal, a generator and an end are not, and two generators are the bytes' own comparison before that of what follows them, `eql([h, ..a], [k, ..b])` being `h == k && eql(a, b)`, two literal bytes compared here. Where neither a generator nor an end is read off both it is stuck, a value against itself as any other: that every run equals itself is a lemma of `/std`'s `Bytes`, by induction.
            match fronts(&Sequence::Bytes, &left, &right, false) {
                Fronts::Equal => Ok(Subterm::Intrinsic(Intrinsic::Bool(true))),
                Fronts::Apart => Ok(Subterm::Intrinsic(Intrinsic::Bool(false))),
                Fronts::Rest(left, right) => reducer
                    .reduce(Term::intrinsic(Intrinsic::bytes_eql(left, right)))
                    .map(Term::unwrap_or_clone),
                Fronts::Heads { heads, tails } => {
                    let heads = Intrinsic::nat_eql(
                        Term::intrinsic(Intrinsic::ByteToNat(heads.0)),
                        Term::intrinsic(Intrinsic::ByteToNat(heads.1)),
                    );
                    let tails = Intrinsic::bytes_eql(tails.0, tails.1);
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::BoolAnd(
                            Term::intrinsic(heads),
                            Term::intrinsic(tails),
                        )))
                        .map(Term::unwrap_or_clone)
                }
                Fronts::Operands { .. } | Fronts::Undecided => {
                    Ok(Subterm::Intrinsic(Intrinsic::BytesEql(left, right)))
                }
            }
        }
        Intrinsic::BytesGet {
            bytes,
            index,
            in_range,
        } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            let index_reduced = reducer.reduce_forced(index.clone())?;
            let i = as_index(&index_reduced);
            // A concrete index into a literal run. One past its end is past the domain `in_range` states, which only a hypothesis stating the impossible reaches, and no byte answers it: the read stays stuck.
            if let (Subterm::Intrinsic(Intrinsic::Bytes(run)), Some(i)) = (&*bytes, i) {
                return Ok(element_of_run(run, i).unwrap_or_else(|| {
                    Subterm::Intrinsic(Intrinsic::bytes_get(
                        bytes.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    ))
                }));
            }
            // The cons head's generator: `get(append(0x[], k), 0) = k` — the base case of the cons-peel below, and the partner of `BytesSlice`'s rules. Without it the peel's symbolic head chunk is this same `append(0x[], k)`, so the `0`-index step would rebuild the redex it came from until the budget exhausted.
            if let Subterm::Intrinsic(Intrinsic::BytesAppend {
                bytes: base,
                element,
            }) = &*bytes
                && let Subterm::Intrinsic(Intrinsic::Bytes(b)) = &**base
                && b.is_empty()
                && let Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) = &*index_reduced
            {
                return reducer.reduce(element.clone()).map(Term::unwrap_or_clone);
            }
            // An index into a value measured whole is a window of one, placed by counting: the run holding it narrowed to that generator.
            match FreeMonoid::Bytes.window(
                reducer,
                &bytes,
                &index_reduced,
                &Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
                bytes_piece,
            )? {
                Some(Windowed::Parts(parts)) => {
                    if let [only] = parts.as_slice()
                        && let Some(generator) = FreeMonoid::Bytes.single_generator(only)
                    {
                        return reducer.reduce(generator).map(Term::unwrap_or_clone);
                    }
                }
                // Past the operand's end: as a literal run's, stuck.
                Some(Windowed::Past) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::bytes_get(
                        bytes.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    )));
                }
                None => {}
            }
            // A get over a cons spine peels one generator per `0`/`succ` index step: `get(cons(h, t), 0) = h` and `get(cons(h, t), succ k) = get(t, k)`.
            if let Some((head, tail)) = peel_first_atom(&bytes) {
                match &*index_reduced {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => {
                        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
                        return reducer
                            .reduce(Term::intrinsic(Intrinsic::bytes_get(
                                head,
                                zero,
                                in_range.clone(),
                            )))
                            .map(Term::unwrap_or_clone);
                    }
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                        let prev = Term::intrinsic(Intrinsic::nat_sub(index_reduced.clone(), one));
                        return reducer
                            .reduce(Term::intrinsic(Intrinsic::bytes_get(
                                tail,
                                prev,
                                in_range.clone(),
                            )))
                            .map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::bytes_get(
                bytes,
                index_reduced,
                in_range.clone(),
            )))
        }
        Intrinsic::BytesSlice {
            bytes,
            start,
            length,
            within,
        } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            let start_reduced = reducer.reduce_forced(start.clone())?;
            let length_reduced = reducer.reduce_forced(length.clone())?;
            // A window past the operand's end is past the domain `within` states, which only a hypothesis stating the impossible reaches, and no run answers it: the slice stays stuck.
            let stuck = |bytes: &Term, start: &Term, length: &Term| {
                Subterm::Intrinsic(Intrinsic::bytes_slice(
                    bytes.clone(),
                    start.clone(),
                    length.clone(),
                    within.clone(),
                ))
            };
            // A window of no generators is the empty run, whatever it is cut from and wherever: `slice`'s own step on its count, taken before the value is read. It lets a codepoint take collapse its zero-width base (`take 0`) to the empty string even over a symbolic cons. That the window of a whole value is the value is a lemma of `/std`'s `Bytes`, by induction.
            if Nat::is_zero(&length_reduced) {
                return Ok(Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())));
            }
            let s = as_index(&start_reduced);
            let n = as_index(&length_reduced);
            // A concrete slice of a literal run.
            if let (Subterm::Intrinsic(Intrinsic::Bytes(run)), Some(s), Some(n)) = (&*bytes, s, n) {
                return Ok(match s.checked_add(n).and_then(|e| run.slice(s, e)) {
                    Some(slice) => Subterm::Intrinsic(Intrinsic::Bytes(slice)),
                    None => stuck(&bytes, &start_reduced, &length_reduced),
                });
            }
            // A window over a value measured whole, placed by counting.
            match FreeMonoid::Bytes.window(
                reducer,
                &bytes,
                &start_reduced,
                &length_reduced,
                bytes_piece,
            )? {
                Some(Windowed::Parts(parts)) => {
                    return reducer
                        .reduce(Term::intrinsic(Intrinsic::bytes_concat(parts)))
                        .map(Term::unwrap_or_clone);
                }
                Some(Windowed::Past) => {
                    return Ok(stuck(&bytes, &start_reduced, &length_reduced));
                }
                None => {}
            }
            // A slice over a cons spine peels one generator per `0`/`succ` boundary step — the reduction partner of the `0x[c, ..t]` cons `/std/Str/Valid`'s proofs walk:  `slice(cons(h, t), 0, succ n) = h ++ slice(t, 0, n)`  and  `slice(cons(h, t), succ s, n) = slice(t, s, n)`.
            //
            // Advancing the start leaves the length alone: the count is invariant under peeling the base, so nothing about the window has to be recomputed to move it.
            if let Some((head, tail)) = peel_first_atom(&bytes) {
                let dec = |n: &Term| {
                    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                    Term::intrinsic(Intrinsic::nat_sub(n.clone(), one))
                };
                match (&*start_reduced, &*length_reduced) {
                    (
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)),
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))),
                    ) => {
                        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
                        let rest = Term::intrinsic(Intrinsic::bytes_slice(
                            tail,
                            zero,
                            dec(&length_reduced),
                            within.clone(),
                        ));
                        let consed = Term::intrinsic(Intrinsic::bytes_concat([head, rest]));
                        return reducer.reduce(consed).map(Term::unwrap_or_clone);
                    }
                    (Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))), _) => {
                        let sliced = Term::intrinsic(Intrinsic::bytes_slice(
                            tail,
                            dec(&start_reduced),
                            length_reduced.clone(),
                            within.clone(),
                        ));
                        return reducer.reduce(sliced).map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::bytes_slice(
                bytes,
                start_reduced,
                length_reduced,
                within.clone(),
            )))
        }
        Intrinsic::BytesAppend { bytes, element } => {
            let bytes = reducer.reduce_forced(bytes.clone())?;
            // A concrete generator is a literal `Byte`, taken as the runtime's packed-`i8` store and the optimizer's `as u8` take it. A symbolic operand reads as no generator, so it is never truncated into a run.
            let element = reducer.reduce_forced(element.clone())?;
            if let Subterm::Intrinsic(Intrinsic::Bytes(run)) = &*bytes {
                if let Some(generator) = Generator::read(&element) {
                    // Twice the whole rebuilt value: an append copies the packed payload out and then copies the extended run into a fresh buffer. Appending one generator therefore costs the length of everything appended so far, twice — which is the shape that makes a naive accumulation quadratic, and the reason it is charged rather than treated as an increment. Charged before the copy, which is why the generator is read first.
                    reducer.spend(Cost::packed_bytes(run.len() as u64 + 1).saturating_mul(2))?;

                    return Ok(Subterm::Intrinsic(Intrinsic::Bytes(
                        generator.appended_to(run),
                    )));
                }
                // A symbolic byte after nothing is the value of that one generator, which no literal spells.
                if run.is_empty() {
                    return Ok(Subterm::Intrinsic(Intrinsic::bytes_append(bytes, element)));
                }
            }

            // `append(b, k)` is `b` before the one generator `k`, by its definition, so an append is no form of its own past the one above.
            let one = Term::intrinsic(Intrinsic::bytes_append(
                Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
                element,
            ));
            reducer
                .reduce(Term::intrinsic(Intrinsic::bytes_concat([bytes, one])))
                .map(Term::unwrap_or_clone)
        }
        Intrinsic::BytesConcat { operands } => {
            let reduced: Vec<Term> = operands
                .iter()
                .map(|e| reducer.reduce_forced(e.clone()))
                .collect::<Result<_, _>>()?;
            // Normalise as the definition on the first operand computes — read away the empty operands it reads away (so `concat(0x[], a)` is `a`, and `concat(a, 0x[])` where `a` is read whole), fuse an all-literal survivor set with `Binary::concat`, collapse a lone operand; see `normalize_concat`.
            //
            // A run past `FUSION_CAP` declines to lend itself, so the concatenation keeps its node instead of copying both operands into a third.
            // The reduced operand vector, and the survivor vector the normalizer filters out of it — two collections whose length is the operand count, charged together before either exists.
            reducer.spend(Cost::collection(reduced.len() as u64).saturating_mul(2))?;

            normalize_concat(
                reduced,
                |operand: &Term| match &**operand {
                    Subterm::Intrinsic(Intrinsic::Bytes(bytes)) if bytes.len() <= FUSION_CAP => {
                        Some(bytes)
                    }
                    _ => None,
                },
                |operand| FreeMonoid::Bytes.whole(operand),
                |runs| {
                    Ok(Subterm::Intrinsic(Intrinsic::Bytes(bytes_fused(
                        reducer, &runs,
                    )?)))
                },
                |kept| Subterm::Intrinsic(Intrinsic::BytesConcat { operands: kept }),
            )
        }
        Intrinsic::BytesReplicate { count, atom } => {
            let count = reducer.reduce_forced(count.clone())?;
            let atom = reducer.reduce_forced(atom.clone())?;

            // A fill of nought is the empty run whatever its byte, which nothing of it reads: `replicate`'s first equation, as a successor count's, `replicate(n + 1, a)` being `[a, ..replicate(n, a)]`, is the second, which the readers of a front take.
            if Nat::is_zero(&count) {
                return Ok(Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())));
            }
            if let Some(n) = as_index(&count)
                && let Some(generator) = Generator::read(&atom)
            {
                // The payload the fill materializes, charged before it exists. This is the one construction here whose size an *operand names* rather than an operand carrying it, so a count the program computed is exactly what has to be priced — the budget is the whole of what stands between a fill and the machine.
                reducer.spend(Cost::packed_bytes(n as u64))?;

                return Ok(Subterm::Intrinsic(Intrinsic::Bytes(
                    generator.replicated(n),
                )));
            }

            Ok(Subterm::Intrinsic(Intrinsic::bytes_replicate(count, atom)))
        }
        Intrinsic::BytesAnd {
            left,
            right,
            same_length,
        } => reduce_bytes_pointwise(
            reducer,
            left,
            right,
            same_length,
            Binary::and,
            Intrinsic::bytes_and,
        ),
        Intrinsic::BytesOr {
            left,
            right,
            same_length,
        } => reduce_bytes_pointwise(
            reducer,
            left,
            right,
            same_length,
            Binary::or,
            Intrinsic::bytes_or,
        ),
        Intrinsic::BytesXor {
            left,
            right,
            same_length,
        } => reduce_bytes_pointwise(
            reducer,
            left,
            right,
            same_length,
            Binary::xor,
            Intrinsic::bytes_xor,
        ),
        Intrinsic::ListType(elem) => {
            let elem = reducer.reduce(elem.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::list_type(elem)))
        }
        Intrinsic::List {
            element: elem,
            items: elems,
        } => {
            let elem = reducer.reduce(elem.clone())?;
            reducer.spend(Cost::collection(elems.len() as u64))?;
            let elems = elems
                .iter()
                .map(|e| reducer.reduce(e.clone()))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(Subterm::Intrinsic(Intrinsic::List {
                element: elem,
                items: elems,
            }))
        }
        Intrinsic::ListLen {
            element: type_,
            list,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            if let Some(total) = FreeMonoid::List.measure(&list) {
                return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(total))));
            }
            // `length`'s own steps over the elements the list opens with, as `BytesLen`'s. Past them it is stuck: that a length is a sum over a concatenation, and that a map, an update and a window keep or state one, are lemmas of `/std`'s `List`.
            match Sequence::List(type_.clone()).counted(&list) {
                Some((count, rest)) => reducer
                    .reduce(Term::intrinsic(Intrinsic::nat_add(
                        Term::intrinsic(Intrinsic::list_len(type_, rest)),
                        Term::intrinsic(Intrinsic::Nat(Nat::new(count))),
                    )))
                    .map(Term::unwrap_or_clone),
                None => Ok(Subterm::Intrinsic(Intrinsic::list_len(type_, list))),
            }
        }
        Intrinsic::ListGet {
            element: type_,
            list,
            index,
            in_range,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let index_reduced = reducer.reduce_forced(index.clone())?;
            let i = as_index(&index_reduced);
            // A concrete index into a literal run, and one past its end stuck, as `BytesGet`'s is.
            if let (
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }),
                Some(i),
            ) = (&*list, i)
            {
                return Ok(match elems.get(i).cloned().map(Term::unwrap_or_clone) {
                    Some(elem) => elem,
                    None => Subterm::Intrinsic(Intrinsic::list_get(
                        type_.clone(),
                        list.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    )),
                });
            }
            // An index into a value measured whole is a window of one, placed by counting, as `BytesGet`'s is.
            match FreeMonoid::List.window(
                reducer,
                &list,
                &index_reduced,
                &Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
                |piece| list_piece(&type_, piece),
            )? {
                Some(Windowed::Parts(parts)) => {
                    if let [only] = parts.as_slice()
                        && let Some(generator) = FreeMonoid::List.single_generator(only)
                    {
                        return reducer.reduce(generator).map(Term::unwrap_or_clone);
                    }
                }
                Some(Windowed::Past) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::list_get(
                        type_.clone(),
                        list.clone(),
                        index_reduced.clone(),
                        in_range.clone(),
                    )));
                }
                None => {}
            }
            if let Some((head, tail)) = peel_first_elem(&list) {
                match &*index_reduced {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => {
                        return Ok(Term::unwrap_or_clone(head));
                    }
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                        let prev = Term::intrinsic(Intrinsic::nat_sub(index_reduced.clone(), one));
                        return reducer
                            .reduce(Term::intrinsic(Intrinsic::list_get(
                                type_,
                                tail,
                                prev,
                                in_range.clone(),
                            )))
                            .map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::list_get(
                type_,
                list,
                index_reduced,
                in_range.clone(),
            )))
        }
        Intrinsic::ListSet {
            element: type_,
            list,
            index,
            item,
            in_range,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let index_reduced = reducer.reduce_forced(index.clone())?;
            let i = as_index(&index_reduced);
            // A concrete index into a literal run writes the element there, and one past its end is stuck, as `get`'s read is.
            if let (
                Subterm::Intrinsic(Intrinsic::List {
                    element: list_elem,
                    items: elems,
                }),
                Some(i),
            ) = (&*list, i)
            {
                if i < elems.len() {
                    // A rebuilt run is charged whole, as an append's is.
                    reducer.spend(Cost::collection(elems.len() as u64))?;
                    let mut elems = elems.clone();
                    elems[i] = item.clone();
                    return reducer
                        .reduce(Term::intrinsic(Intrinsic::List {
                            element: list_elem.clone(),
                            items: elems,
                        }))
                        .map(Term::unwrap_or_clone);
                }
                return Ok(Subterm::Intrinsic(Intrinsic::list_set(
                    type_,
                    list,
                    index_reduced,
                    item.clone(),
                    in_range.clone(),
                )));
            }
            // An index into a value measured whole is written into the run that holds it, found by counting, the runs around it kept.
            if let (Some(i), Some(segments)) = (i, FreeMonoid::List.segments(&list)) {
                let mut before = 0usize;
                let mut written = false;
                let mut operands = Vec::with_capacity(segments.len());
                for (run, length) in segments {
                    match !written && i - before < length {
                        true => {
                            written = true;
                            operands.push(Term::intrinsic(Intrinsic::list_set(
                                type_.clone(),
                                run.clone(),
                                Term::intrinsic(Intrinsic::Nat(Nat::new(i - before))),
                                item.clone(),
                                in_range.clone(),
                            )));
                        }
                        false => {
                            operands.push(run.clone());
                            if !written {
                                before += length;
                            }
                        }
                    }
                }
                if !written {
                    return Ok(Subterm::Intrinsic(Intrinsic::list_set(
                        type_,
                        list,
                        index_reduced,
                        item.clone(),
                        in_range.clone(),
                    )));
                }
                reducer.spend(Cost::collection(operands.len() as u64))?;
                return reducer
                    .reduce(Term::intrinsic(Intrinsic::list_concat(type_, operands)))
                    .map(Term::unwrap_or_clone);
            }
            // A cons is written by its index's form, `set([h, ..t], 0, x) = [x, ..t]` and `set([h, ..t], i + 1, x) = [h, ..set(t, i, x)]`, under the same bound, so an induction over the list reduces through an update as it does through a read.
            if let Some((head, tail)) = peel_first_elem(&list) {
                let rebuilt = match &*index_reduced {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => Some(Intrinsic::list_concat(
                        type_.clone(),
                        [
                            Term::intrinsic(Intrinsic::List {
                                element: type_.clone(),
                                items: vec![item.clone()],
                            }),
                            tail,
                        ],
                    )),
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))) => {
                        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                        let prev = Term::intrinsic(Intrinsic::nat_sub(index_reduced.clone(), one));
                        Some(Intrinsic::list_concat(
                            type_.clone(),
                            [
                                Term::intrinsic(Intrinsic::List {
                                    element: type_.clone(),
                                    items: vec![head],
                                }),
                                Term::intrinsic(Intrinsic::list_set(
                                    type_.clone(),
                                    tail,
                                    prev,
                                    item.clone(),
                                    in_range.clone(),
                                )),
                            ],
                        ))
                    }
                    _ => None,
                };
                if let Some(rebuilt) = rebuilt {
                    return reducer
                        .reduce(Term::intrinsic(rebuilt))
                        .map(Term::unwrap_or_clone);
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::list_set(
                type_,
                list,
                index_reduced,
                item.clone(),
                in_range.clone(),
            )))
        }
        Intrinsic::ListSlice {
            element: type_,
            list,
            start,
            length,
            within,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let start_reduced = reducer.reduce_forced(start.clone())?;
            let length_reduced = reducer.reduce_forced(length.clone())?;
            // A window of no elements is the empty list, whatever it is cut from and wherever: `slice`'s own step on its count, and the base case the cons peel below bottoms out on. That the window of a whole list is the list is a lemma of `/std`'s `List`, by induction.
            if Nat::is_zero(&length_reduced) {
                return Ok(Subterm::Intrinsic(Intrinsic::List {
                    element: type_.clone(),
                    items: Vec::new(),
                }));
            }
            let s = as_index(&start_reduced);
            let n = as_index(&length_reduced);
            // A concrete slice of a literal run.
            if let (
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }),
                Some(s),
                Some(n),
            ) = (&*list, s, n)
            {
                return match s.checked_add(n).and_then(|e| elems.get(s..e)) {
                    Some(slice) => {
                        reducer.spend(Cost::collection(slice.len() as u64))?;

                        Ok(Subterm::Intrinsic(Intrinsic::List {
                            element: type_.clone(),
                            items: slice.to_vec(),
                        }))
                    }
                    // Past its end, stuck, as `BytesSlice`'s is.
                    None => Ok(Subterm::Intrinsic(Intrinsic::list_slice(
                        type_.clone(),
                        list.clone(),
                        start_reduced.clone(),
                        length_reduced.clone(),
                        within.clone(),
                    ))),
                };
            }
            // A window over a value measured whole, placed by counting.
            match FreeMonoid::List.window(
                reducer,
                &list,
                &start_reduced,
                &length_reduced,
                |piece| list_piece(&type_, piece),
            )? {
                Some(Windowed::Parts(parts)) => {
                    return reducer
                        .reduce(Term::intrinsic(Intrinsic::list_concat(type_, parts)))
                        .map(Term::unwrap_or_clone);
                }
                Some(Windowed::Past) => {
                    return Ok(Subterm::Intrinsic(Intrinsic::list_slice(
                        type_.clone(),
                        list.clone(),
                        start_reduced.clone(),
                        length_reduced.clone(),
                        within.clone(),
                    )));
                }
                None => {}
            }
            // A slice over a cons spine peels one element per `0`/`succ` boundary step, the `List` twin of `BytesSlice`'s element peel: `slice(cons(h, t), 0, succ n) = [h] ++ slice(t, 0, n)`  and  `slice(cons(h, t), succ s, n) = slice(t, s, n)` — the count riding through the second untouched.
            if let Some((head, tail)) = peel_first_elem(&list) {
                let dec = |n: &Term| {
                    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
                    Term::intrinsic(Intrinsic::nat_sub(n.clone(), one))
                };
                match (&*start_reduced, &*length_reduced) {
                    (
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)),
                        Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))),
                    ) => {
                        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
                        let rest = Term::intrinsic(Intrinsic::list_slice(
                            type_.clone(),
                            tail,
                            zero,
                            dec(&length_reduced),
                            within.clone(),
                        ));
                        let head_singleton: Term = Subterm::Intrinsic(Intrinsic::List {
                            element: type_.clone(),
                            items: vec![head],
                        })
                        .into();
                        let consed =
                            Term::intrinsic(Intrinsic::list_concat(type_, [head_singleton, rest]));
                        return reducer.reduce(consed).map(Term::unwrap_or_clone);
                    }
                    (Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(..))), _) => {
                        let sliced = Term::intrinsic(Intrinsic::list_slice(
                            type_,
                            tail,
                            dec(&start_reduced),
                            length_reduced.clone(),
                            within.clone(),
                        ));
                        return reducer.reduce(sliced).map(Term::unwrap_or_clone);
                    }
                    _ => {}
                }
            }
            Ok(Subterm::Intrinsic(Intrinsic::list_slice(
                type_,
                list,
                start_reduced,
                length_reduced,
                within.clone(),
            )))
        }
        Intrinsic::ListAppend {
            element: type_,
            list,
            item: elem,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let elem = reducer.reduce(elem.clone())?;
            match Term::unwrap_or_clone(list) {
                Subterm::Intrinsic(Intrinsic::List {
                    element: list_elem,
                    items: mut elems,
                }) => {
                    // Growing a vector reallocates it, so the whole extended run is charged rather than the one slot appended — the same reason `BytesAppend` charges its whole rebuilt value.
                    reducer.spend(Cost::collection(elems.len() as u64 + 1))?;
                    elems.push(elem);

                    Ok(Subterm::Intrinsic(Intrinsic::List {
                        element: list_elem,
                        items: elems,
                    }))
                }
                // `append(l, x)` is `l` before the one element `x`, by its definition, so an append over anything but a literal is that concatenation.
                list => {
                    let one = Term::intrinsic(Intrinsic::List {
                        element: type_.clone(),
                        items: vec![elem],
                    });
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::list_concat(
                            type_,
                            [Term::from(list), one],
                        )))
                        .map(Term::unwrap_or_clone)
                }
            }
        }
        Intrinsic::ListConcat {
            element: type_,
            operands,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let reduced: Vec<Term> = operands
                .iter()
                .map(|e| reducer.reduce_forced(e.clone()))
                .collect::<Result<_, _>>()?;
            // The `List` twin of `BytesConcat` normalisation: read away the empty lists the definition on the first operand reads away, fuse an all-literal survivor set into one flattened literal, collapse a lone operand; see `normalize_concat`.
            // A run past `FUSION_CAP` declines to lend itself, exactly as on the `Bytes` side, so a growing accumulation stops flattening its element vector into a longer one every step.
            fn literal(operand: &Term) -> Option<&Vec<Term>> {
                match &**operand {
                    Subterm::Intrinsic(Intrinsic::List {
                        element: _,
                        items: elems,
                    }) if elems.len() <= FUSION_CAP => Some(elems),
                    _ => None,
                }
            }
            reducer.spend(Cost::collection(reduced.len() as u64).saturating_mul(2))?;

            normalize_concat(
                reduced,
                literal,
                |operand| FreeMonoid::List.whole(operand),
                |runs| {
                    // One flattened vector of every operand's elements, each a retained reference rather than a rebuilt term — so this is the collection row and not the term row, and the elements it clones are reference-count bumps.
                    let slots = runs
                        .iter()
                        .map(|run| run.len() as u64)
                        .fold(0u64, u64::saturating_add);
                    reducer.spend(Cost::collection(slots))?;

                    Ok(Subterm::Intrinsic(Intrinsic::List {
                        element: type_.clone(),
                        items: runs.into_iter().flatten().cloned().collect(),
                    }))
                },
                |kept| Subterm::Intrinsic(Intrinsic::list_concat(type_.clone(), kept)),
            )
        }
        // `map` by its own steps: a literal run is its elements each through `f`, and a list that opens with elements is their images before the image of what follows them, `map([h, ..t], f)` being `[f(h), ..map(t, f)]`. Past them it is stuck, so there is no unfold of a variable: that a map distributes over a concatenation whose first operand is standing, and that mapping the identity changes nothing, are lemmas of `/std`'s `List`.
        Intrinsic::ListMap {
            from: a,
            to: b,
            list,
            function: f,
        } => {
            let a = reducer.reduce(a.clone())?;
            let b = reducer.reduce(b.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let f = reducer.reduce(f.clone())?;
            let image = |items: Vec<Term>| {
                Term::intrinsic(Intrinsic::List {
                    element: b.clone(),
                    items: items
                        .into_iter()
                        .map(|item| Term::apply(f.clone(), [item]))
                        .collect(),
                })
            };
            if let Subterm::Intrinsic(Intrinsic::List { items, .. }) = &*list {
                return reducer
                    .reduce(image(items.clone()))
                    .map(Term::unwrap_or_clone);
            }
            match Sequence::List(a.clone()).items(&list) {
                Some((items, rest)) => {
                    // The image of the elements read, one term each beside the node that holds them.
                    reducer.spend(Cost::collection(items.len() as u64))?;
                    let rest =
                        Term::intrinsic(Intrinsic::list_map(a.clone(), b.clone(), rest, f.clone()));
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::list_concat(
                            b.clone(),
                            [image(items), rest],
                        )))
                        .map(Term::unwrap_or_clone)
                }
                None => Ok(Subterm::Intrinsic(Intrinsic::list_map(a, b, list, f))),
            }
        }
        // A left fold by its own steps: a literal run applies `f` element by element from the left, and a list that opens with elements folds them into the accumulator before what follows them, `fold([h, ..t], z, f)` being `fold(t, f(h, z), f)`. Past them it is stuck: that a fold threads through a concatenation whose first operand is standing is a lemma of `/std`'s `List`.
        Intrinsic::ListFold {
            element,
            result,
            list,
            init,
            function,
        } => {
            let element = reducer.reduce(element.clone())?;
            let result = reducer.reduce(result.clone())?;
            let list = reducer.reduce_forced(list.clone())?;
            let init = reducer.reduce(init.clone())?;
            let function = reducer.reduce(function.clone())?;
            let step = |item: Term, acc: Term| Term::apply(function.clone(), [item, acc]);
            if let Subterm::Intrinsic(Intrinsic::List { items, .. }) = &*list {
                reducer.spend(Cost::collection(items.len() as u64))?;
                let folded = items
                    .iter()
                    .cloned()
                    .fold(init, |acc, item| step(item, acc));
                return reducer.reduce(folded).map(Term::unwrap_or_clone);
            }
            match Sequence::List(element.clone()).items(&list) {
                Some((items, rest)) => {
                    reducer.spend(Cost::collection(items.len() as u64))?;
                    let folded = items.into_iter().fold(init, |acc, item| step(item, acc));
                    reducer
                        .reduce(Term::intrinsic(Intrinsic::list_fold(
                            element.clone(),
                            result.clone(),
                            rest,
                            folded,
                            function.clone(),
                        )))
                        .map(Term::unwrap_or_clone)
                }
                None => Ok(Subterm::Intrinsic(Intrinsic::list_fold(
                    element.clone(),
                    result.clone(),
                    list,
                    init,
                    function.clone(),
                ))),
            }
        }
        // The handle type and handle tokens are inert values, like `Nat`/`Nat(_)`.
        Intrinsic::HandleType => Ok(Subterm::Intrinsic(Intrinsic::HandleType)),
        Intrinsic::Handle(token) => Ok(Subterm::Intrinsic(Intrinsic::Handle(*token))),
        // Every operation the host performs is an `Io`, which is to say a *description*: it denotes one inert value here and becomes a host call only at erasure, where the entrypoint boundary forces the program's description exactly once.
        //
        // These arms do not refuse: a spelling that does not fix a value must not reach a type, and it is the typing that keeps them out — a term of non-`Io` type cannot perform an effect, and an `Io` supports no elimination through which one could reach a type position. So the operands reduce, the node rebuilds, and nothing else follows.
        Intrinsic::LatchType => Ok(Subterm::Intrinsic(Intrinsic::LatchType)),
        Intrinsic::BoxType(element) => Ok(Subterm::Intrinsic(Intrinsic::BoxType(
            reducer.reduce(element.clone())?,
        ))),
        Intrinsic::Latch => Ok(Subterm::Intrinsic(Intrinsic::Latch)),
        Intrinsic::LatchTrip { latch } => Ok(Subterm::Intrinsic(Intrinsic::LatchTrip {
            latch: reducer.reduce(latch.clone())?,
        })),
        Intrinsic::LatchTripped { latch } => Ok(Subterm::Intrinsic(Intrinsic::LatchTripped {
            latch: reducer.reduce(latch.clone())?,
        })),
        Intrinsic::Box { element, value } => Ok(Subterm::Intrinsic(Intrinsic::Box {
            element: reducer.reduce(element.clone())?,
            value: reducer.reduce(value.clone())?,
        })),
        Intrinsic::BoxGet { element, target } => Ok(Subterm::Intrinsic(Intrinsic::BoxGet {
            element: reducer.reduce(element.clone())?,
            target: reducer.reduce(target.clone())?,
        })),
        Intrinsic::BoxSet {
            element,
            target,
            value,
        } => Ok(Subterm::Intrinsic(Intrinsic::BoxSet {
            element: reducer.reduce(element.clone())?,
            target: reducer.reduce(target.clone())?,
            value: reducer.reduce(value.clone())?,
        })),
        Intrinsic::IoType(result) => {
            let result = reducer.reduce(result.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_type(result)))
        }
        // A description is an inert value: its operands reduce and the node rebuilds, and no monad law fires. `bind(pure(x), f)` is deliberately *not* definitionally `f(x)` — an `Io` supports no proof for a law to be useful about, and admitting one would make conversion decide when an effect happens.
        Intrinsic::IoPure {
            result: type_,
            value,
        } => {
            let type_ = reducer.reduce(type_.clone())?;
            let value = reducer.reduce(value.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_pure(type_, value)))
        }
        Intrinsic::IoBind {
            from,
            to,
            action,
            continuation: f,
        } => {
            let from = reducer.reduce(from.clone())?;
            let to = reducer.reduce(to.clone())?;
            let action = reducer.reduce(action.clone())?;
            let f = reducer.reduce(f.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_bind(from, to, action, f)))
        }
        // Inert as the other two: no type ever advances a description, so a suspension and its handler only rebuild.
        Intrinsic::IoSuspend {
            result,
            on,
            tripped,
            cancel,
            rest,
        } => {
            let result = reducer.reduce(result.clone())?;
            let on = reducer.reduce(on.clone())?;
            let tripped = reducer.reduce(tripped.clone())?;
            let cancel = reducer.reduce(cancel.clone())?;
            let rest = reducer.reduce(rest.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_suspend(
                result, on, tripped, cancel, rest,
            )))
        }
        Intrinsic::IoAdvance {
            from,
            to,
            action,
            done,
            suspended,
        } => {
            let from = reducer.reduce(from.clone())?;
            let to = reducer.reduce(to.clone())?;
            let action = reducer.reduce(action.clone())?;
            let done = reducer.reduce(done.clone())?;
            let suspended = reducer.reduce(suspended.clone())?;
            Ok(Subterm::Intrinsic(Intrinsic::io_advance(
                from, to, action, done, suspended,
            )))
        }
    }
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod test_support;
