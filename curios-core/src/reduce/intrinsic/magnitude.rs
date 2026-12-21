//! The fold of `Int`'s `abs`, and what leaves it.
//!
//! **An operand is read through what no substitution undoes.** A literal factor of every coefficient and the sign of the one that leads (`curios-algebra`'s `Scale`), and a power of a literal base at least two that every monomial holds, each leave an absolute value as a factor of it: `abs(8 * n)` is `8 * abs(n)`, `abs(+0 - n)` is `abs(n)`, `abs(shl(n, k))` is `shl(abs(n), k)`. What is left shares no literal factor, leads with a coefficient above zero and holds no power in every monomial, so it is read once and reading it again changes nothing.
//!
//! **A combination is read from one end.** Its monomials are put in one order, by their factors' ranks as a product orders its factors, and the first of them leads: so `i - j` and `j - i` leave one operand under opposite signs, and `abs` of either is one term. Two spellings of one factor rank apart, so two magnitudes over them may lead apart; conversion takes this fold again over the classes it reads a pair in (`curios-analysis`'s `classify`), and leads both alike.
//!
//! **What is left is a natural outright, or stands.** `abs` of a non-negative combination of widened naturals is its preimage, and anything else is the stuck node over what is left, whatever an arm says of its sign: no term of `Nat` holds what it is there.
//!
//! **Widened back it is a case on its operand's sign test**, `x` where `+0 <= x` reduces to `true` and `+0 - x` where it reduces to `false`, in an arm of a match on that test too, as every operation defined by a case on a comparison computes. It is what says that an integer not at least zero is the negation of a natural, which no other equation of `Int` does, the carrier having no eliminator: `/std/Int/view` rests on it.
//!
//! The operand is normalized before it is read, a product of sums distributed by name, so one value has one reading.

use {
    super::image_bound,
    crate::{
        Build, Cost, Intrinsic, Nat, ReduceError, Reducer, Subterm, Term, int_footprint,
        int_from_linear, int_has_stuck_product, int_linear, int_negate, int_normalize,
        int_preimage, int_terms,
    },
    curios_algebra::{Scale, signed_cofactor},
    curios_num::Integer,
};

/// A reduced `Int` as `abs` reads it.
struct Reading {
    /// The literal factor every coefficient shares, and whether the leading one is below zero.
    scale: Scale,
    /// The powers every monomial holds, each as the `Nat` it widens: a power is at least one, so it is a factor of the absolute value.
    powers: Vec<Term>,
    /// The operand over its scale and its powers.
    rest: Term,
}

impl Reading {
    /// Whether the operand's magnitude is what is left of it, nothing standing outside: a negation leaves the magnitude as it is, so a unit factor leading below zero leaves no product for a reducer to fold. A fold taken over operands no reducer reduces again, as a classing takes one, builds its own normal form.
    fn is_plain_magnitude(&self) -> bool {
        self.scale.factor().is_one() && self.powers.is_empty()
    }
}

/// The `Nat` a factor widens, where the factor is a widened power of a literal base at least two: at least one whatever its exponent, and a product of such powers and a literal whatever is put for its exponent, which a power of a symbolic base is not.
fn power(factor: &Term) -> Option<&Term> {
    let Subterm::Intrinsic(Intrinsic::NatToInt(natural)) = &**factor else {
        return None;
    };
    let Subterm::Intrinsic(Intrinsic::NatPow(base, _)) = &**natural else {
        return None;
    };
    (base.as_nat().and_then(|value| value.to_natural()))
        .is_some_and(|value| !value.is_zero() && !value.is_one())
        .then_some(natural)
}

/// `operand` read: `None` where it is zero, which has no scale. The walk over its monomials is charged before it is made.
fn read(reducer: &mut impl Reducer, operand: &Term) -> Result<Option<Reading>, ReduceError> {
    let (constant, summands) = int_terms(operand);
    reducer.spend(Cost::collection(summands.len() as u64 + 1))?;
    // One order for a combination's monomials, whichever end it was written from: by each factor's rank, as a product orders its factors, two monomials of one rank keeping the order they came in. The first leads, and the constant leads a combination that has none.
    let mut monomials = int_linear(summands);
    monomials.sort_by_cached_key(|(_, factors)| {
        factors
            .iter()
            .map(|factor| factor.rank())
            .collect::<Vec<_>>()
    });

    let coefficients = monomials
        .iter()
        .map(|(coefficient, _)| coefficient.clone())
        .chain((!constant.is_zero()).then(|| constant.clone()))
        .collect::<Vec<_>>();
    let Some(scale) = Scale::of(&coefficients) else {
        return Ok(None);
    };

    // A power leaves only where every monomial holds it and no constant stands beside them: the powers the first monomial holds, less each one another does not.
    let mut powers: Vec<Term> = match (constant.is_zero(), monomials.first()) {
        (true, Some((_, factors))) => factors.iter().filter_map(power).cloned().collect(),
        _ => Vec::new(),
    };
    for (_, factors) in monomials.iter().skip(1) {
        let mut held: Vec<&Term> = factors.iter().filter_map(power).collect();
        powers.retain(
            |shared| match held.iter().position(|other| *other == shared) {
                Some(at) => {
                    held.swap_remove(at);
                    true
                }
                None => false,
            },
        );
    }

    let divisor = scale.divisor();
    let divided = |coefficient: &Integer| {
        signed_cofactor(coefficient, &divisor).expect("the scale divides every coefficient")
    };
    let rest = monomials
        .into_iter()
        .map(|(coefficient, mut factors)| {
            for shared in &powers {
                let at = factors
                    .iter()
                    .position(|factor| power(factor) == Some(shared))
                    .expect("every monomial holds a shared power");
                factors.remove(at);
            }
            (divided(&coefficient), factors)
        })
        .collect();
    Ok(Some(Reading {
        scale,
        powers,
        rest: int_from_linear(divided(&constant), rest),
    }))
}

/// `operand` reduced and normalized, as both folds read it.
fn operand_of(reducer: &mut impl Reducer, operand: &Term) -> Result<Term, ReduceError> {
    let operand = reducer.reduce_forced(operand.clone())?;
    match int_has_stuck_product(&operand) {
        true => int_normalize(reducer, operand),
        false => Ok(operand),
    }
}

/// Reduce `Int/abs`: a literal's magnitude; otherwise the operand's literal factor times its powers times the magnitude of what is left, which is its preimage where it is a non-negative combination of widened naturals and the stuck node over it otherwise.
pub fn reduce_int_abs(reducer: &mut impl Reducer, operand: &Term) -> Result<Subterm, ReduceError> {
    let operand = operand_of(reducer, operand)?;
    if let Some(value) = operand.as_int() {
        return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(
            value.magnitude(),
        ))));
    }
    let Some(reading) = read(reducer, &operand)? else {
        return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)));
    };

    let plain = reading.is_plain_magnitude();
    // What is left is written back as its preimage where it has one, a monomial for each of its own.
    reducer.spend(image_bound(&int_footprint(&reading.rest)))?;
    let left = match int_preimage(&reading.rest) {
        Some(natural) => natural,
        None if plain => return Ok(Subterm::Intrinsic(Intrinsic::IntAbs(reading.rest))),
        None => Term::intrinsic(Intrinsic::IntAbs(reading.rest)),
    };
    if plain {
        return Ok(Term::unwrap_or_clone(left));
    }

    // The factor, what is left and each power, as one `Nat` product in its normal form: charged as the nodes it is, and reduced, which folds a literal and merges like powers.
    reducer.spend(Cost::term(2).saturating_mul(reading.powers.len() as u64 + 1))?;
    let scaled = Term::intrinsic(Intrinsic::nat_mul(
        Term::intrinsic(Intrinsic::Nat(Nat::new(reading.scale.factor().clone()))),
        left,
    ));
    let product = reading.powers.into_iter().fold(scaled, |product, power| {
        Term::intrinsic(Intrinsic::nat_mul(product, power))
    });
    Ok(Term::unwrap_or_clone(reducer.reduce_forced(product)?))
}

/// A stuck magnitude widened back, where its operand's sign test reduces: `to_int(abs(x))` is `x` where `+0 <= x` is `true` and `+0 - x` where it is `false`. `None` for any other operand of the widening, and where the test is stuck.
pub fn widened_magnitude(
    reducer: &mut impl Reducer,
    natural: &Term,
) -> Result<Option<Term>, ReduceError> {
    let Subterm::Intrinsic(Intrinsic::IntAbs(operand)) = &**natural else {
        return Ok(None);
    };
    let zero = Term::intrinsic(Intrinsic::Int(Integer::from(0i32)));
    let test = Term::intrinsic(Intrinsic::IntLe(zero, operand.clone()));
    Ok(match &*reducer.reduce_forced(test)? {
        Subterm::Intrinsic(Intrinsic::Bool(true)) => Some(operand.clone()),
        Subterm::Intrinsic(Intrinsic::Bool(false)) => Some(int_negate(operand)),
        _ => None,
    })
}
