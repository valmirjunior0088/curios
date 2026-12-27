//! `Nat`'s operations, each stepped by its defining equations: the sum, the product, the difference, the quotient and the remainder, the power, the shifts and the bitwise operations.
//!
//! **An operation computes and states no law.** Two literals fold on the arbitrary-precision library, a successor or a nought the equations match on takes their step, and an operation over anything else is the neutral term it is, its operands where they were written. That `a + b` is `b + a`, that a product distributes, that `n - n` is nought: each is a lemma of the operation's subject in `/std`, proved by induction, which a proof cites and the certifier checks.

use {
    super::{operand_bound, shift_bound},
    crate::{Build, Cost, Intrinsic, Nat, ReduceError, Reducer, Subterm, Term},
    curios_num::Natural,
};

/// Which half of a Euclidean division is asked for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Half {
    Quotient,
    Remainder,
}

/// The value of a reduced natural that is a literal.
fn literal(term: &Term) -> Option<Natural> {
    term.as_nat().and_then(|value| value.to_natural())
}

/// What the floors of two reduced naturals cost to add or take one off the other: charged where both are closed literals or each holds a floor, and nothing where one side holds none and the other's stands.
fn floors_bound(left: &Term, right: &Term) -> Cost {
    let (left_floor, left) = Nat::decompose(left);
    let (right_floor, right) = Nat::decompose(right);
    let closed = Nat::is_zero(&left) && Nat::is_zero(&right);
    match closed || !(left_floor.is_zero() || right_floor.is_zero()) {
        true => operand_bound(left_floor.bits(), right_floor.bits()),
        false => Cost::NOTHING,
    }
}

/// `Nat/add`, by the constructors of either operand: nought on either side leaves the other, and a successor on either comes out, so `(n + 1) + k` and `n + (k + 1)` are each `(n + k) + 1`. The four equations meet wherever two of them apply, so the order they are taken in shows nowhere, and every successor both sides have comes out at once. What is left on both sides is the sum it is, its operands as they were written.
///
/// It is the "parallel plus" of rewrite rules ([The Rewster](https://drops.dagstuhl.de/storage/00lipics/lipics-vol309-itp2024/LIPIcs.ITP.2024.26/LIPIcs.ITP.2024.26.pdf)): a recursion on one operand has two of the four, and an index that adds what its other operand counts would need a cast to compute.
pub fn reduce_nat_sum(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    reducer.spend(floors_bound(&left, &right))?;
    let (left_floor, left) = Nat::decompose(&left);
    let (right_floor, right) = Nat::decompose(&right);
    let inner = match (Nat::is_zero(&left), Nat::is_zero(&right)) {
        (true, _) => right,
        (_, true) => left,
        (false, false) => Term::intrinsic(Intrinsic::nat_add(left, right)),
    };

    Ok(Term::unwrap_or_clone(Nat::rebuild(
        left_floor + right_floor,
        inner,
    )))
}

/// `Nat/sub`, by its defining equations: the successors both sides have come off both, `n - 0` is `n`, and `0 - (k + 1)` is `0`. What else a truncated difference is, `n - n` among it, is a lemma of `/std/Nat/sub`.
pub fn reduce_nat_difference(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    reducer.spend(floors_bound(&left, &right))?;
    let (left_floor, left) = Nat::decompose(&left);
    let (right_floor, right) = Nat::decompose(&right);
    let shared = (&left_floor).min(&right_floor).clone();
    let left = Nat::rebuild(left_floor - &shared, left);
    let right_floor = right_floor - &shared;
    let subtracts_nothing = right_floor.is_zero() && Nat::is_zero(&right);
    let from_nothing = Nat::is_zero(&left) && !right_floor.is_zero();

    Ok(match subtracts_nothing || from_nothing {
        true => Term::unwrap_or_clone(left),
        false => Subterm::Intrinsic(Intrinsic::nat_sub(left, Nat::rebuild(right_floor, right))),
    })
}

/// `Nat/mul`, by its defining equations, a case on its first operand: `0 * n` is `0` and `(k + 1) * n` is `n + k * n`; and `n * 0` is `0`, which the two give at every numeral. Two literals fold.
///
/// **A step is taken where it lays a constructor bare.** Over a second operand with no successor, `(k + 1) * n` steps to `n + k * n`, a sum with none either, so the product stands as it is, one node however large `k` is, and conversion takes the step where it meets the product against a sum ([`nat_product_step`]). Over `n + f`, `f` above nought, each of the first operand's successors gives `f` of the result's, which come out at once: the count's multiple of `f` over the sum of `n` that many times, itself folded as the count by `n` where nothing is left of the first operand.
///
/// A count past what a machine holds, over an open remainder, leaves the product standing, as a power leaves one.
pub fn reduce_nat_product(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    if let (Some(left), Some(right)) = (literal(&left), literal(&right)) {
        reducer.spend(operand_bound(left.bits(), right.bits()))?;
        return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::new(left * right))));
    }
    if Nat::is_zero(&left) || Nat::is_zero(&right) {
        return Ok(Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)));
    }
    let (count, rest) = Nat::decompose(&left);
    let closed = Nat::is_zero(&rest);
    if closed && count.is_one() {
        return Ok(Term::unwrap_or_clone(right));
    }
    let (floor, inner) = Nat::decompose(&right);
    if count.is_zero() || floor.is_zero() {
        return Ok(Subterm::Intrinsic(Intrinsic::nat_mul(left, right)));
    }

    reducer.spend(operand_bound(floor.bits(), count.bits()))?;
    let whole = floor * count.clone();
    let summed = if closed {
        Term::intrinsic(Intrinsic::nat_mul(left, inner))
    } else {
        let after = Term::intrinsic(Intrinsic::nat_mul(rest, right.clone()));
        match Nat::is_zero(&inner) {
            true => after,
            false => {
                let Ok(copies) = u64::try_from(&count) else {
                    return Ok(Subterm::Intrinsic(Intrinsic::nat_mul(left, right)));
                };
                reducer.spend(Cost::term(2).saturating_mul(copies))?;
                (0..copies).fold(after, |sum, _| {
                    Term::intrinsic(Intrinsic::nat_add(inner.clone(), sum))
                })
            }
        }
    };
    Ok(Term::unwrap_or_clone(Nat::rebuild(whole, summed)))
}

/// The two summands a product of a successor steps to, `right` and `(left - 1) * right`: what conversion compares the product by where it meets a sum. `None` where no successor is read off `left`.
pub fn nat_product_step(left: &Term, right: &Term) -> Option<[Term; 2]> {
    let rest = Nat::peel_succ(left)?;
    let after = match literal(&rest).is_some_and(|rest| rest.is_one()) {
        true => right.clone(),
        false => Term::intrinsic(Intrinsic::nat_mul(rest, right.clone())),
    };
    Some([right.clone(), after])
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

/// Reduce both operands of a `Nat` binary intrinsic, then either `fold` the two literals or `rebuild` the neutral term from the reduced operands.
///
/// The fold is charged [`operand_bound`] before it runs, so every operation reaching here must have a result bounded by its operands' widths: a right shift and the bitwise operations do.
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

/// `Nat/shl` by its definition: `shl(x, k)` is `pow(2, k) * x`, the power first since a product steps on its first operand, so a shift by nought is `x`. Two literals fold, charged by the width the count gives before the value exists, since a count is a value and `shl(1, 400000000)` three lines of a program. Any other shift is the product, its power by a literal count built under the same charge and any other the power's own to step, so a shift states nothing of its own. A count past what can be built leaves the shift standing.
pub fn reduce_nat_shl(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    if let (Some(value), Some(count)) = (literal(&left), literal(&right)) {
        reducer.spend(shift_bound(value.bits(), u64::try_from(&count).ok()))?;
        return Ok(Subterm::Intrinsic(
            match value.shl_within(&count, u64::MAX) {
                Some(shifted) => Intrinsic::Nat(Nat::new(shifted)),
                None => Intrinsic::NatShl(left, right),
            },
        ));
    }
    let Some(power) = power_of_two_to(reducer, &right)? else {
        return Ok(Subterm::Intrinsic(Intrinsic::NatShl(left, right)));
    };

    reducer
        .reduce_forced(Term::intrinsic(Intrinsic::nat_mul(power, left)))
        .map(Term::unwrap_or_clone)
}

/// `Nat/pow` by its defining equations, a case on its exponent: `pow(x, 0)` is one and `pow(x, n + 1)` is `x * pow(x, n)`. Two literals fold, charged by the bits the power holds before it is built. An exponent's literal floor is otherwise so many steps of the second, `x * (x * … pow(x, a))`, taken together and charged a factor each; an exponent no successor is read off leaves the power the atom it is, and so does a floor past what a machine counts.
///
/// **Nothing else of a power is read.** A power of a sum, of a product and of a power, a base of one over an exponent nothing is known of, and a power's being at least one are lemmas of `/std/Nat/pow`, each by induction on the exponent: no finite set of identities is complete for exponentiation over the naturals, and none is held here.
pub fn reduce_nat_pow(
    reducer: &mut impl Reducer,
    base: &Term,
    exponent: &Term,
) -> Result<Subterm, ReduceError> {
    let base = reducer.reduce_forced(base.clone())?;
    let exponent = reducer.reduce_forced(exponent.clone())?;
    let stuck = |base: Term, exponent: Term| Subterm::Intrinsic(Intrinsic::NatPow(base, exponent));
    if let (Some(value), Some(power)) = (literal(&base), literal(&exponent)) {
        // A power of nought or of one is no wider than one, however large its exponent.
        let bits = match value.is_zero() || value.is_one() {
            true => 1,
            false => match u64::try_from(&power) {
                Ok(power) => value.bits().saturating_mul(power),
                Err(_) => return Ok(stuck(base, exponent)),
            },
        };
        reducer.spend(Cost::big_number(bits))?;
        return Ok(match value.pow_within(&power, u64::MAX) {
            Some(value) => Subterm::Intrinsic(Intrinsic::Nat(Nat::new(value))),
            None => stuck(base, exponent),
        });
    }

    let (steps, inner) = Nat::decompose(&exponent);
    if steps.is_zero() {
        return Ok(match Nat::is_zero(&inner) {
            true => Subterm::Intrinsic(Intrinsic::Nat(Nat::new(1usize))),
            false => stuck(base, exponent),
        });
    }
    let Ok(steps) = u64::try_from(&steps) else {
        return Ok(stuck(base, exponent));
    };
    reducer.spend(Cost::term(2).saturating_mul(steps))?;
    let product = (0..steps).fold(
        Term::intrinsic(Intrinsic::NatPow(base.clone(), inner)),
        |power, _| Term::intrinsic(Intrinsic::nat_mul(base.clone(), power)),
    );

    reducer.reduce_forced(product).map(Term::unwrap_or_clone)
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
    let (floor, inner) = Nat::decompose(count);
    if floor.is_zero() {
        return Ok(match Nat::is_zero(&inner) {
            true => Term::unwrap_or_clone(value.clone()),
            false => shifted,
        });
    }
    let Some(divisor) = power_of_two_to(reducer, count)? else {
        return Ok(shifted);
    };
    nat_division_steps(reducer, Half::Quotient, value, &divisor, |rest| {
        Intrinsic::NatShr(rest, count.clone())
    })
}

/// `pow(2, count)`, what a shift by a reduced `count` multiplies or divides by: a literal count's built under the shift's own charge, before it exists, and any other's the power its own equations step. `None` where a literal count is past what can be built.
pub fn power_of_two_to(
    reducer: &mut impl Reducer,
    count: &Term,
) -> Result<Option<Term>, ReduceError> {
    let Some(exponent) = literal(count) else {
        return reducer
            .reduce_forced(Term::intrinsic(Intrinsic::NatPow(nat_two(), count.clone())))
            .map(Some);
    };
    let Ok(amount) = u64::try_from(&exponent) else {
        return Ok(None);
    };
    reducer.spend(shift_bound(1, Some(amount)))?;
    Ok(Natural::one()
        .shl_within(&exponent, u64::MAX)
        .map(|power| Term::intrinsic(Intrinsic::Nat(Nat::new(power)))))
}

/// A quotient or a remainder by its defining equation, a case on whether the divisor fits: where `divisor <= dividend` reduces to `true`, `dividend / divisor` is `(dividend - divisor) / divisor + 1` and `dividend % divisor` is `(dividend - divisor) % divisor`; where it reduces to `false`, the quotient is `0` and the remainder the dividend; and where the test stays stuck so does the division, left written by `stuck` over what is left of the dividend. Both operands are reduced, and the divisor is no literal zero.
///
/// **The test is put to reduction**, so it is decided wherever a match on it would be, an arm's equation in force included ([`nat_answered`]).
///
/// **A literal divisor takes at once the steps the dividend's floor covers.** `(i + f) / n` is `f / n` steps from `(i + f % n) / n` whatever `i` is, each the equation's own, so a floor costs one division and no step for each divisor it holds.
///
/// **Any other divisor takes a step for each test that is decided**, which past the first is one an arm in force assumes: how often a divisor known by no literal fits is read of no summand and no bound, and is a lemma of `/std`'s to say.
///
/// **A divisor that fits nought is nought**, which only an arm no value reaches assumes of it: the division stays stuck there, as over a literal zero, where a step would take nothing off the dividend and be taken again until the budget ran out.
///
/// **Nothing else is read.** No summand is taken out as a multiple, no bound closes a remainder, and a dividend that is its divisor is no case of its own: where the test is undecided the division is the atom it is.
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
        if floor >= by {
            (steps, rest) = (&floor / &by, Nat::rebuild(&floor % &by, inner));
        }
    }
    let decided = loop {
        let test = Intrinsic::nat_le(divisor.clone(), rest.clone());
        match nat_answered(reducer, test)? {
            Some(true) if !Nat::is_zero(&rest) => {
                reducer.spend(Cost::STEP)?;
                let left = Intrinsic::nat_sub(rest, divisor.clone());
                rest = reducer.reduce_forced(Term::intrinsic(left))?;
                steps += &Natural::one();
            }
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

    /// The operation over two naturals.
    pub fn of_naturals(self, left: Term, right: Term) -> Intrinsic {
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
        |left, right| bitwise.of_naturals(left, right),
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
    let halves = Term::intrinsic(bitwise.of_naturals(half(left), half(right)));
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
