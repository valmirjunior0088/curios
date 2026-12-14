//! The `Nat` folds that need more than an operand pair: the quotient and the remainder, the power, the shifts and the bitwise operations, each stepped by its defining equations, and the bounds a comparison reads of what stands stuck.
//!
//! [`nat_bound`] states how large a shape can be and [`nat_least`] how small; neither may claim more than holds at every value, since a comparison turns each into a verdict.

use {
    super::{compare_nat, int_literal_division, operand_bound, shift_bound},
    crate::{
        Build, Cost, Declaration, Intrinsic, Nat, ReduceError, Reducer, Subterm, Term, int_preimage,
    },
    curios_algebra::{
        Carrier, Comparison, FloorSplit, Half, Modular, Observed, Operation, floor_law,
        power_of_two,
    },
    curios_common::recurse,
    curios_num::{Integer, Natural},
    std::{collections::HashMap, iter},
};

/// A statically known upper bound on every value a reduced term can take, or `None` where it has none: a floor over a bounded part, or an operation whose declared meaning bounds it from what its operands are observed to be.
///
/// What bounds what is `curios-algebra`'s `Operation::upper_bound`, stated once per operation with the criterion that admits it; what is decided here is which intrinsic is which operation (`Intrinsic::algebra`), and the observations the bound reads — an operand's own bound, or its literal value — each taken only where the operation reads it. Every arm is unconditional, which is what lets its callers, a comparison's floors and a widened product's, turn a bound into a definitional equation.
///
/// **A shift and a bitwise operation have no bound**, as `Operation::upper_bound` records: a left shift arrives as the product it is defined to be, and what bounds a right shift, an `and`, an `or` or a `xor` is a lemma of `/std`.
///
/// An over-report only withholds the rule; an *under*-report is a false definitional equation, which is the direction `bound_upper_bounds_every_closed_instantiation` asserts. That gate is a hand-written block per shape rather than an enumeration, so a bound added to the algebra owes it one or it passes while checking nothing. A wrong bound is a false equation and not a wrong value.
///
/// **Once per node.** A term is a graph — a `let` chain read by value names each level along every path to it — so a node's bound is remembered by its identity for the call ([`Term::identity`]), and a part shared along many paths is bounded once.
pub fn nat_bound(term: &Term) -> Option<Natural> {
    nat_bound_within(term, &mut HashMap::new())
}

/// [`nat_bound`], with each node's bound remembered in `known` as it is read.
fn nat_bound_within(term: &Term, known: &mut HashMap<usize, Option<Natural>>) -> Option<Natural> {
    let Subterm::Intrinsic(intrinsic) = &**term else {
        return None;
    };
    if let Some(bound) = known.get(&term.identity()) {
        return bound.clone();
    }
    let bound = match intrinsic {
        Intrinsic::Nat(Nat::Zero) => Some(Natural::zero()),
        Intrinsic::Nat(Nat::Succ(floor, inner)) => Operation::Sum.upper_bound(&[
            Observed {
                bound: Some(floor.clone()),
                literal: None,
            },
            Observed {
                bound: recurse(|| nat_bound_within(inner, known)),
                literal: None,
            },
        ]),
        _ => match intrinsic.algebra() {
            Declaration::Operation {
                carrier: Carrier::Natural,
                operation,
                operands,
            } => {
                let (bounds, literals) = operation.bound_reads();
                let observed = operands
                    .as_slice()
                    .iter()
                    .enumerate()
                    .map(|(at, operand)| Observed {
                        bound: bounds
                            .contains(&at)
                            .then(|| recurse(|| nat_bound_within(operand, known)))
                            .flatten(),
                        literal: literals
                            .contains(&at)
                            .then(|| {
                                operand
                                    .as_nat()
                                    .and_then(|value| value.to_natural())
                                    .or_else(|| operand.as_int().map(|value| value.magnitude()))
                            })
                            .flatten(),
                    })
                    .collect::<Vec<_>>();
                operation.upper_bound(&observed)
            }
            _ => None,
        },
    };
    known.insert(term.identity(), bound.clone());

    bound
}

/// A statically known lower bound on every value a reduced term takes: its floor over what its symbolic part is at least, and an operation's from what its operands are at least (`curios-algebra`'s `Operation::lower_bound`). Zero where nothing is known, which is no claim.
///
/// The mirror of [`nat_bound`], and held the mirrored way: an *over*-report is a false definitional equation, the direction `least_lower_bounds_every_closed_instantiation` asserts. What it buys is positivity: a sum over a floor is at least that floor and a product of two such at least theirs, so `0 < (a + 1) * (b + 1)` reduces. Read once per node, as [`nat_bound`] is.
pub fn nat_least(term: &Term) -> Natural {
    nat_least_within(term, &mut HashMap::new())
}

/// [`nat_least`], with what each node is at least remembered in `known` as it is read.
fn nat_least_within(term: &Term, known: &mut HashMap<usize, Natural>) -> Natural {
    let Subterm::Intrinsic(intrinsic) = &**term else {
        return Natural::zero();
    };
    if let Some(least) = known.get(&term.identity()) {
        return least.clone();
    }
    let least = match intrinsic {
        Intrinsic::Nat(Nat::Zero) => Natural::zero(),
        Intrinsic::Nat(Nat::Succ(floor, inner)) => {
            floor.clone() + &recurse(|| nat_least_within(inner, known))
        }
        _ => match intrinsic.algebra() {
            Declaration::Operation {
                carrier: Carrier::Natural,
                operation,
                operands,
            } => {
                let least = operands
                    .as_slice()
                    .iter()
                    .map(|operand| recurse(|| nat_least_within(operand, known)))
                    .collect::<Vec<_>>();
                operation.lower_bound(&least)
            }
            _ => Natural::zero(),
        },
    };
    known.insert(term.identity(), least.clone());

    least
}

/// A reduced `Nat`'s floor and the divisor of its symbolic coefficients, read through every layer of its form, a product the fold left stuck among them (`curios-algebra`'s `Modular`): what the divisibility reading reads of a side, distributed or not, the same on a distributed side as its summands' coefficients give. Once per node, as [`nat_bound`] is read.
pub fn nat_modular(term: &Term) -> Modular {
    nat_modular_within(term, &mut HashMap::new())
}

/// [`nat_modular`], with each node's reading remembered in `known`.
fn nat_modular_within(term: &Term, known: &mut HashMap<usize, Modular>) -> Modular {
    if let Some(known) = known.get(&term.identity()) {
        return known.clone();
    }
    let modular = match &**term {
        Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => Modular::literal(Integer::from(0)),
        Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(floor, inner))) => {
            Modular::literal(Integer::from(floor.clone()))
                .sum(&recurse(|| nat_modular_within(inner, known)))
        }
        Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) => {
            recurse(|| nat_modular_within(left, known))
                .sum(&recurse(|| nat_modular_within(right, known)))
        }
        Subterm::Intrinsic(Intrinsic::NatMul(left, right)) => {
            recurse(|| nat_modular_within(left, known))
                .product(&recurse(|| nat_modular_within(right, known)))
        }
        _ => Modular::atom(),
    };
    known.insert(term.identity(), modular.clone());
    modular
}

/// `Nat/div` and `Nat/rem` by their defining equations, each a case on whether the divisor fits the dividend: two literals fold, and any other pair takes the steps its test decides ([`nat_division_steps`]). What else holds of the two, Euclid's identity and a remainder's being below its divisor among it, is a lemma of `/std/Nat/DivMod`.
///
/// Partial, as [`reduce_nat_binary`] is not: a divisor that reduces to the literal zero is past the domain the division's bound states, which only a hypothesis stating the impossible reaches, and no natural answers it, so the division stays stuck (following `BytesGet`'s pattern) and no step is taken over it.
///
/// `rebuild` carries the *original* proof through unreduced. Its proposition is stated over the divisor, which has only been reduced, so the two are convertible and the same proof still inhabits the rebuilt bound, at every step too, since a step leaves the divisor as it is. Leaving it unreduced is deliberate besides: a bound's normal form is unobservable under proof irrelevance, and reducing into it would unfold whatever the caller proved it with, at every division this passes.
pub fn reduce_nat_division(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
    half: Half,
    rebuild: impl Fn(Term, Term) -> Intrinsic,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;

    if Nat::is_zero(&right) {
        return Ok(Subterm::Intrinsic(rebuild(left, right)));
    }
    if let (Some(dividend), Some(divisor)) = (left.as_nat(), right.as_nat()) {
        let folded = match half {
            Half::Quotient => dividend.checked_div(divisor),
            Half::Remainder => dividend.checked_rem(divisor),
        };
        if let Some(folded) = folded {
            return Ok(Subterm::Intrinsic(Intrinsic::Nat(folded)));
        }
    }

    nat_division_steps(reducer, half, &left, &right, |rest| {
        rebuild(rest, right.clone())
    })
}

/// An `Int` division its fold left neutral, in a spelling whose divisor is two to a literal count — a right shift or a mask, as [`Intrinsic::division`] reads one — folded by the laws of a literal divisor at `Int` ([`int_literal_division`]), what is left divided again in that spelling: the shift's laws are the quotient's and the mask's the remainder's, read through no rule of their own.
///
/// **The power is what this rule builds, and it is charged before it exists**, under the [`shift_bound`] [`then_coefficient`] pays for a left shift's coefficient, so `Int/shr(x, 400000000)` is refused rather than allocated; a mask's is no wider than the mask. A count past a `u64` declines, as there.
pub fn then_power_division(
    reducer: &mut impl Reducer,
    result: Subterm,
) -> Result<Subterm, ReduceError> {
    let Subterm::Intrinsic(intrinsic) = &result else {
        return Ok(result);
    };
    let Some(division) = intrinsic.division() else {
        return Ok(result);
    };
    let Some(count) = division.count().and_then(|count| count.as_nat()) else {
        return Ok(result);
    };
    let Some(exponent) = count.as_literal() else {
        return Ok(result);
    };
    let Ok(amount) = u64::try_from(exponent) else {
        return Ok(result);
    };
    reducer.spend(shift_bound(1, Some(amount)))?;
    let Some(divisor) = power_of_two(exponent) else {
        return Ok(result);
    };

    let divided = int_literal_division(
        reducer,
        division.dividend(),
        &Integer::from(divisor),
        division.half(),
        division.widened(),
        |rest| division.of(rest),
    )?;
    Ok(match divided {
        Some(divided) => Term::unwrap_or_clone(divided),
        None => result,
    })
}

/// An `Int` right shift of a widened natural, read as the widening of the natural's shift: `shr(Int/of_nat(m), k) = Int/of_nat(shr(m, k))`, a floor of a value at least zero being the natural's quotient, so the shift goes on at `Nat`, by the steps its defining equations take there. A shift carries no proof, so the reduct invents none.
pub fn then_widened_shift(
    reducer: &mut impl Reducer,
    result: Subterm,
) -> Result<Subterm, ReduceError> {
    let Subterm::Intrinsic(Intrinsic::IntShr(value, count)) = &result else {
        return Ok(result);
    };
    let Some(natural) = int_preimage(value) else {
        return Ok(result);
    };
    Ok(Term::unwrap_or_clone(reducer.reduce_forced(
        Term::intrinsic(Intrinsic::NatToInt(Term::intrinsic(Intrinsic::NatShr(
            natural,
            count.clone(),
        )))),
    )?))
}

/// Reduce both operands of a `Nat` binary intrinsic, then either `fold` the two literals or `rebuild` the neutral term from the reduced operands.
///
/// The fold is charged [`operand_bound`] before it runs, so every operation reaching here must have a result bounded by its operands' widths: a right shift and the bitwise operations do. `Nat/shl` does not and is folded by [`reduce_nat_shl`] instead.
pub fn reduce_nat_binary(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
    fold: impl FnOnce(Nat, Nat) -> Option<Intrinsic>,
    rebuild: impl FnOnce(Term, Term) -> Intrinsic,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;

    let folded = match (left.as_nat(), right.as_nat()) {
        (Some(l), Some(r)) => {
            reducer.spend(operand_bound(l.bits(), r.bits()))?;

            fold(l, r)
        }
        _ => None,
    };

    Ok(Subterm::Intrinsic(match folded {
        Some(intrinsic) => intrinsic,
        None => rebuild(left, right),
    }))
}

/// `Nat/shl`, folded under [`shift_bound`] rather than [`operand_bound`].
pub fn reduce_nat_shl(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;

    let folded = match (left.as_nat(), right.as_nat()) {
        (Some(value), Some(amount)) => {
            reducer.spend(shift_bound(value.bits(), amount.to_u64()))?;

            value.checked_shl(amount).map(Intrinsic::Nat)
        }
        _ => None,
    };

    Ok(Subterm::Intrinsic(match folded {
        Some(intrinsic) => intrinsic,
        None => Intrinsic::NatShl(left, right),
    }))
}

/// A left shift its fold and its zero laws left neutral, read as the product it is when the count is a literal: `shl(x, k) = 2ᵏ · x`, on `Nat` and on `Int` alike, where it holds below zero too.
///
/// The equation holds for every value on the unbounded carriers the type level folds, and the run time's `Nat` and `Int` grow as they do, a shift it cannot hold refused and never truncated, so no layer below can tell the two spellings apart by a value. `product` spells the carrier's own multiplication and the result goes back through the reducer, so the shift enters the sum normal form through that fold — distribution over a sum and the floor law included — and restates none of it.
///
/// **The coefficient is what this rule builds, and it is charged before it exists**, under the same [`shift_bound`] the closed fold pays: a count is a *value*, so `shl(x, 400000000)` is refused rather than allocated. A symbolic count declines, since `2ʸ` is no literal, and so does a zero one, which a zero law answers at `Int` ([`shift_laws`](super::shift_laws)) and [`then_powered`] at `Nat`.
pub fn then_coefficient(
    reducer: &mut impl Reducer,
    result: Subterm,
    product: impl FnOnce(Natural, Term) -> Term,
) -> Result<Subterm, ReduceError> {
    let (Subterm::Intrinsic(Intrinsic::NatShl(value, count))
    | Subterm::Intrinsic(Intrinsic::IntShl(value, count))) = &result
    else {
        return Ok(result);
    };
    let Some(count) = count.as_nat() else {
        return Ok(result);
    };
    let Some(exponent) = count.as_literal() else {
        return Ok(result);
    };
    let Ok(amount) = u64::try_from(exponent) else {
        return Ok(result);
    };
    reducer.spend(shift_bound(1, Some(amount)))?;

    match power_of_two(exponent) {
        Some(coefficient) => Ok(Term::unwrap_or_clone(
            reducer.reduce_forced(product(coefficient, value.clone()))?,
        )),
        None => Ok(result),
    }
}

/// `Nat/pow` by its defining equations, a case on its exponent: `pow(x, 0)` is one and `pow(x, n + 1)` is `x · pow(x, n)`. An exponent's literal floor is so many steps of the second, the base that many times over the power to what is left, `pow(x, a + f) = xᶠ · pow(x, a)`: one literal where the base is one, charged by the bits it holds before it is built, and so many factors where it is symbolic. So `pow(x, 1)` is `x`, a closed power folds, and a proof about a power recurses on its exponent's successor as a proof about any `Nat` does. An exponent no successor is read off ([`nat_case`]) leaves its case undecided, and the power is the atom it is.
///
/// **Nothing else of a power is read.** A power of a sum, of a product and of a power, a base of one over an exponent nothing is known of, and a power's being at least one are lemmas of `/std/Nat/pow`, each by induction on the exponent: no finite set of identities is complete for exponentiation over the naturals, and none is held here.
///
/// **A base of zero over a floor above zero answers zero, and a base of one its power to what is left**, neither reading how large the floor is: the first step's product holds the base, which the product's own fold takes for nought or leaves out. Under any other base a floor past what a machine counts leaves the node standing.
pub fn reduce_nat_pow(
    reducer: &mut impl Reducer,
    base: &Term,
    exponent: &Term,
) -> Result<Subterm, ReduceError> {
    let base = reducer.reduce_forced(base.clone())?;
    let exponent = reducer.reduce_forced(exponent.clone())?;
    let (floor, inner) = nat_case(reducer, &exponent)?;
    let one = || Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
    let stuck = |base: Term, exponent: Term| Subterm::Intrinsic(Intrinsic::NatPow(base, exponent));
    if floor.is_zero() {
        return Ok(match Nat::is_zero(&inner) {
            true => Term::unwrap_or_clone(one()),
            false => stuck(base, exponent),
        });
    }

    let literal = base.as_nat().and_then(|base| base.to_natural());
    if literal.as_ref().is_some_and(Natural::is_zero) {
        return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)));
    }
    // The power to what is left of the exponent, the atom every step stands over, or the one that ends them.
    let rest = match Nat::is_zero(&inner) {
        true => one(),
        false => Term::intrinsic(Intrinsic::NatPow(base.clone(), inner)),
    };
    if literal.as_ref().is_some_and(Natural::is_one) {
        return Ok(Term::unwrap_or_clone(rest));
    }
    let Ok(amount) = u64::try_from(&floor) else {
        return Ok(stuck(base, exponent));
    };

    // The base to the floor: a literal's power, or so many factors of a symbolic one.
    let (coefficient, factors) = match &literal {
        Some(value) => {
            reducer.spend(Cost::big_number(value.bits().saturating_mul(amount)))?;
            match value.pow_within(&floor, u64::MAX) {
                Some(power) => (power, 0),
                None => return Ok(stuck(base, exponent)),
            }
        }
        None => {
            reducer.spend(Cost::collection(amount))?;
            match usize::try_from(amount) {
                Ok(factors) => (Natural::one(), factors),
                Err(_) => return Ok(stuck(base, exponent)),
            }
        }
    };
    let product = iter::repeat_n(base.clone(), factors).chain([rest]).fold(
        Term::intrinsic(Intrinsic::Nat(Nat::new(coefficient))),
        |product, factor| Term::intrinsic(Intrinsic::nat_mul(product, factor)),
    );
    Ok(Term::unwrap_or_clone(reducer.reduce_forced(product)?))
}

/// A right shift whose count carries a literal floor over a symbolic part, taken in two steps — `shr(v, k₀ + f) = shr(shr(v, k₀), f)` — on `Int`, since a floored quotient by `2ᵏ⁰` and then by `2ᶠ` is the floored quotient by their product, below zero as above it. A left shift carries its count's floor as a coefficient ([`then_powered`]) and this one cannot: `shr(v, k₀ + 1)` is `shr(v, k₀) / 2`, and spelling it so would build a division node, which carries a proof that its divisor is nonzero that a reducer may not invent.
pub fn then_split_shift(
    reducer: &mut impl Reducer,
    result: Subterm,
) -> Result<Subterm, ReduceError> {
    let Subterm::Intrinsic(Intrinsic::IntShr(value, count)) = &result else {
        return Ok(result);
    };
    let (floor, inner) = Nat::decompose(count);
    if floor.is_zero() || Nat::is_zero(&inner) {
        return Ok(result);
    }
    let peeled = Intrinsic::IntShr(
        Term::intrinsic(Intrinsic::IntShr(value.clone(), inner)),
        Term::intrinsic(Intrinsic::Nat(Nat::new(floor))),
    );
    Ok(Term::unwrap_or_clone(
        reducer.reduce_forced(Term::intrinsic(peeled))?,
    ))
}

/// A left shift its fold and a literal count's coefficient left standing, as the product it is defined to be, on `Nat` and on `Int` alike, where it holds below zero too: `shl(x, k) = x · pow(2, k)`. `product` spells the carrier's own multiplication by that natural power, widened at `Int`, and the power is read by its own fold ([`reduce_nat_pow`]), so a shift states no law of its own and holds what the power's and the product's steps give it: `shl(x, k + 1)` is `2 · shl(x, k)`, `shl(1, k)` and `pow(2, k)` are one atom, and that `shl(shl(x, a), b)` is `shl(x, a + b)` is `/std/Nat/pow/of_add`'s.
pub fn then_powered(
    reducer: &mut impl Reducer,
    result: Subterm,
    product: impl FnOnce(Term, Term) -> Term,
) -> Result<Subterm, ReduceError> {
    let (Subterm::Intrinsic(Intrinsic::NatShl(value, count))
    | Subterm::Intrinsic(Intrinsic::IntShl(value, count))) = &result
    else {
        return Ok(result);
    };
    let power = Term::intrinsic(Intrinsic::NatPow(nat_two(), count.clone()));
    Ok(Term::unwrap_or_clone(
        reducer.reduce_forced(product(value.clone(), power))?,
    ))
}

/// `Nat/shr` by its defining equations, a case on its count and then on whether the divisor fits: a shift by no bits is the value, and a shift by a count with a successor is the quotient by `pow(2, count)`, stepped as a quotient is ([`nat_division_steps`]). A count no successor is read off leaves its case undecided, and the shift is the atom it is.
///
/// A shift carries no proof, which is why it is no `/` in a reduct: it is the quotient by a power of two in the one spelling that needs none, and what else holds of it is a lemma of `/std/Nat/shr`.
pub fn reduce_nat_shr(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let shifted = reduce_nat_binary(
        reducer,
        left,
        right,
        |value, count| value.checked_shr(count).map(Intrinsic::Nat),
        Intrinsic::NatShr,
    )?;
    let Subterm::Intrinsic(Intrinsic::NatShr(value, count)) = &shifted else {
        return Ok(shifted);
    };
    let (floor, inner) = nat_case(reducer, count)?;
    if floor.is_zero() {
        return Ok(match Nat::is_zero(&inner) {
            true => Term::unwrap_or_clone(value.clone()),
            false => shifted,
        });
    }
    let Some(divisor) = shift_divisor(reducer, count)? else {
        return Ok(shifted);
    };
    nat_division_steps(reducer, Half::Quotient, value, &divisor, |rest| {
        Intrinsic::NatShr(rest, count.clone())
    })
}

/// A reduced natural as a `match` reads its scrutinee: its literal floor over what is left, a floorless product of two symbolic sums distributed first ([`Nat::normalize`]). Conversion holds such a product one with the successor it distributes to, so an operation defined by a case on it steps there as a match does, and conversion stays a congruence over it.
fn nat_case(reducer: &mut impl Reducer, term: &Term) -> Result<(Natural, Term), ReduceError> {
    let (floor, inner) = Nat::decompose(term);
    if !floor.is_zero() || !Nat::has_stuck_product(term) {
        return Ok((floor, inner));
    }
    Ok(Nat::decompose(&Nat::normalize(reducer, term.clone())?))
}

/// `pow(2, count)`, what a right shift by a reduced `count` divides by: a literal count's built under the shift's own charge, before it exists, and any other's the power its fold reads. `None` where a literal count is past what can be built.
fn shift_divisor(reducer: &mut impl Reducer, count: &Term) -> Result<Option<Term>, ReduceError> {
    let Some(exponent) = count.as_nat().and_then(|count| count.to_natural()) else {
        return reducer
            .reduce_forced(Term::intrinsic(Intrinsic::NatPow(nat_two(), count.clone())))
            .map(Some);
    };
    let Ok(amount) = u64::try_from(&exponent) else {
        return Ok(None);
    };
    reducer.spend(shift_bound(1, Some(amount)))?;
    Ok(power_of_two(&exponent).map(|divisor| Term::intrinsic(Intrinsic::Nat(Nat::new(divisor)))))
}

/// A quotient or a remainder by its defining equation, a case on whether the divisor fits: where `divisor <= dividend` reduces to `true`, `dividend / divisor` is `(dividend - divisor) / divisor + 1` and `dividend % divisor` is `(dividend - divisor) % divisor`; where it reduces to `false`, the quotient is `0` and the remainder the dividend; and where the test stays stuck so does the division, left written by `stuck` over what is left of the dividend. Both operands are reduced, and the divisor is no literal zero.
///
/// **The test is put to reduction**, so it is decided wherever a match on it would be, an arm's equation in force included ([`nat_answered`]).
///
/// **A literal divisor takes at once the steps the dividend's floor covers.** `(i + f) / n` is `f / n` steps from `(i + f % n) / n` whatever `i` is, each the equation's own, so a floor costs one division and no step for each divisor it holds.
///
/// **Any other divisor takes its steps by a stride that doubles.** A step taken is followed by two at once, then four, wherever so many divisors fit what is left, and the stride is halved where they are not seen to, so `10¹² / d` under a bound on `d` and `(10¹² · d + x) / d` cost a test for each doubling of the quotient and not one for each of its units. Each stride is charged as the transition it is. A stride past one is put to the comparison alone and no arm's equation: that `2 · d <= n` an arm may assume is no case this definition takes, and what the comparison holds of so many divisors it holds of each before them, so the steps taken are the ones taken one at a time.
///
/// **A divisor that fits nought is nought**, which only an arm no value reaches assumes of it: the division stays stuck there, as over a literal zero, where a step would take nothing off the dividend and be taken again until the budget ran out.
///
/// **Nothing else is read.** No summand is taken out as a multiple, no bound closes a remainder, and a dividend that is its divisor takes the one step it takes: where the test is undecided the division is the atom it is.
pub fn nat_division_steps(
    reducer: &mut impl Reducer,
    half: Half,
    dividend: &Term,
    divisor: &Term,
    stuck: impl FnOnce(Term) -> Intrinsic,
) -> Result<Subterm, ReduceError> {
    let (mut steps, mut rest) = (Natural::zero(), dividend.clone());
    if let Some(by) = divisor.as_nat().and_then(|by| by.to_natural()) {
        let (floor, inner) = Nat::decompose(&rest);
        if let Some(FloorSplit { whole, rest: left }) = floor_law(&floor, &by) {
            (steps, rest) = (whole, Nat::rebuild(left, inner));
        }
    }
    let mut stride = Natural::one();
    let decided = loop {
        let (taken, fits) = match stride.is_one() {
            true => {
                let test = Intrinsic::nat_le(divisor.clone(), rest.clone());
                (divisor.clone(), nat_answered(reducer, test)?)
            }
            false => {
                let several = Term::intrinsic(Intrinsic::Nat(Nat::new(stride.clone())));
                let several = Intrinsic::nat_mul(several, divisor.clone());
                let taken = reducer.reduce_forced(Term::intrinsic(several))?;
                let (verdict, ..) = compare_nat(reducer, taken.clone(), rest.clone())?;
                let fit = matches!(verdict, Comparison::Lt | Comparison::Eq | Comparison::Le);
                (taken, fit.then_some(true))
            }
        };
        match fits {
            Some(true) if !Nat::is_zero(&rest) => {
                reducer.spend(Cost::STEP)?;
                rest = reducer.reduce_forced(Term::intrinsic(Intrinsic::nat_sub(rest, taken)))?;
                steps += &stride;
                stride = &stride + &stride;
            }
            _ if !stride.is_one() => stride = &stride >> &Natural::one(),
            answer => break answer == Some(false),
        }
    };
    Ok(match (half, decided) {
        (Half::Quotient, true) => Subterm::Intrinsic(Intrinsic::Nat(Nat::new(steps))),
        (Half::Quotient, false) => {
            Term::unwrap_or_clone(Nat::rebuild(steps, Term::intrinsic(stuck(rest))))
        }
        (Half::Remainder, true) => Term::unwrap_or_clone(rest),
        (Half::Remainder, false) => Subterm::Intrinsic(stuck(rest)),
    })
}

/// What reduction makes of `test`, a comparison a defining equation takes its case on: its answer, or `None` where the test stays stuck. Reduced as a match on it reduces its scrutinee, so the comparison's own fold decides it and so does an arm's equation in force.
fn nat_answered(reducer: &mut impl Reducer, test: Intrinsic) -> Result<Option<bool>, ReduceError> {
    Ok(match &*reducer.reduce(Term::intrinsic(test))? {
        Subterm::Intrinsic(Intrinsic::Bool(holds)) => Some(*holds),
        _ => None,
    })
}

/// One of `and`, `or` and `xor` at `Nat`.
#[derive(Clone, Copy)]
pub enum Bitwise {
    And,
    Or,
    Xor,
}

impl Bitwise {
    /// The operation over two bits, which is the whole of what it is: every equation below is this table read at a position.
    fn bit(self, left: bool, right: bool) -> bool {
        match self {
            Bitwise::And => left & right,
            Bitwise::Or => left | right,
            Bitwise::Xor => left ^ right,
        }
    }

    fn fold(self, left: Nat, right: Nat) -> Option<Nat> {
        match self {
            Bitwise::And => left.checked_bitand(right),
            Bitwise::Or => left.checked_bitor(right),
            Bitwise::Xor => left.checked_bitxor(right),
        }
    }

    fn rebuild(self, left: Term, right: Term) -> Intrinsic {
        match self {
            Bitwise::And => Intrinsic::NatAnd(left, right),
            Bitwise::Or => Intrinsic::NatOr(left, right),
            Bitwise::Xor => Intrinsic::NatXor(left, right),
        }
    }

    /// The operation over the low bits `left` and `right`, each `0` or `1`, as arithmetic: their product is both set, and their sum less it, or less it twice, is either or exactly one.
    fn low(self, left: Term, right: Term) -> Term {
        let both = Term::intrinsic(Intrinsic::nat_mul(left.clone(), right.clone()));
        let either = Term::intrinsic(Intrinsic::nat_add(left, right));
        match self {
            Bitwise::And => both,
            Bitwise::Or => Term::intrinsic(Intrinsic::nat_sub(either, both)),
            Bitwise::Xor => Term::intrinsic(Intrinsic::nat_sub(
                either,
                Term::intrinsic(Intrinsic::nat_mul(nat_two(), both)),
            )),
        }
    }
}

/// `Nat/and`, `Nat/or` and `Nat/xor` by their defining equation, a case on the first operand being zero, then on the second, then on the two halves: against a zero the operation is zero or the other operand, as its table reads a clear bit against a set one, and between two operands that are no zero it is twice the operation of their halves, `shr(x, 1)` and `shr(y, 1)`, and the operation of their low bits, each `x - 2 · shr(x, 1)`.
///
/// **Each test is put to reduction**, the first operand's before the second's, so the operation steps exactly where a definition by those matches would ([`nat_answered`]): `and(x, 0)` at an open `x` is stuck on the first test, and its being zero is a lemma of `/std/Nat/and`. A step halves both operands, so it is taken again only while both halves are decided no zero, which a literal's width bounds.
pub fn reduce_nat_bitwise(
    reducer: &mut impl Reducer,
    bitwise: Bitwise,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let combined = reduce_nat_binary(
        reducer,
        left,
        right,
        |left, right| bitwise.fold(left, right).map(Intrinsic::Nat),
        |left, right| bitwise.rebuild(left, right),
    )?;
    let (Subterm::Intrinsic(Intrinsic::NatAnd(left, right))
    | Subterm::Intrinsic(Intrinsic::NatOr(left, right))
    | Subterm::Intrinsic(Intrinsic::NatXor(left, right))) = &combined
    else {
        return Ok(combined);
    };

    let zero = || Term::intrinsic(Intrinsic::Nat(Nat::Zero));
    let against_zero = |kept: bool, other: &Term| match kept {
        true => Term::unwrap_or_clone(other.clone()),
        false => Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)),
    };
    match nat_answered(reducer, Intrinsic::nat_eql(left.clone(), zero()))? {
        Some(true) => return Ok(against_zero(bitwise.bit(false, true), right)),
        Some(false) => {}
        None => return Ok(combined),
    }
    match nat_answered(reducer, Intrinsic::nat_eql(right.clone(), zero()))? {
        Some(true) => return Ok(against_zero(bitwise.bit(true, false), left)),
        Some(false) => {}
        None => return Ok(combined),
    }

    reducer.spend(Cost::STEP)?;
    let half = |operand: &Term| {
        Term::intrinsic(Intrinsic::NatShr(
            operand.clone(),
            Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
        ))
    };
    let low = |operand: &Term| {
        Term::intrinsic(Intrinsic::nat_sub(
            operand.clone(),
            Term::intrinsic(Intrinsic::nat_mul(nat_two(), half(operand))),
        ))
    };
    let halves = Term::intrinsic(bitwise.rebuild(half(left), half(right)));
    let stepped = Intrinsic::nat_add(
        Term::intrinsic(Intrinsic::nat_mul(nat_two(), halves)),
        bitwise.low(low(left), low(right)),
    );
    Ok(Term::unwrap_or_clone(
        reducer.reduce_forced(Term::intrinsic(stepped))?,
    ))
}

fn nat_two() -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(2usize)))
}

/// Reduce the operand of a `Nat` unary intrinsic, then either `fold` the literal or `rebuild` the neutral term from the reduced operand.
pub fn reduce_nat_unary(
    reducer: &mut impl Reducer,
    inner: &Term,
    fold: impl FnOnce(Nat) -> Option<Intrinsic>,
    rebuild: impl FnOnce(Term) -> Intrinsic,
) -> Result<Subterm, ReduceError> {
    let inner = reducer.reduce_forced(inner.clone())?;

    Ok(Subterm::Intrinsic(match inner.as_nat().and_then(fold) {
        Some(intrinsic) => intrinsic,
        None => rebuild(inner),
    }))
}
