//! `Int`'s operations, each a case on the form of its operands over `Nat`'s own.
//!
//! **An integer is `of_nat(n)` or `-1 - of_nat(n)`** ([`IntCase`]), a literal being one of the two, and an operation of forms is `Nat`'s of the naturals they hold, by the equations each states below. An operand no form is read off, as a variable's sign is written nowhere, leaves the operation the neutral term it is, its operands where they were written: that `i + j` is `j + i`, that `i * +1` is `i`, that `i - i` is `+0` are lemmas of `/std/Int`, each by the view of an integer as its two forms.
//!
//! **`-1 - i` takes each form to the other, and two rules say so of an integer that is neither**: `-1 - (-1 - i)` is `i` ([`reduce_int_difference`]), and `+0 <= -1 - i` is decided against `+0 <= i` where that is decided ([`reduce_int_compare`]). They are what `/std/Int/view` stands on, which reads an integer's sign and hands over the natural of the form it has.

use {
    super::{Bitwise, Half, Relation, operand_bound, power_of_two_to, shift_bound},
    crate::{Build, Intrinsic, Nat, ReduceError, Reducer, Subterm, Term},
    curios_num::{Integer, Natural},
};

/// Which of its two forms a reduced integer is written in, and the natural that form holds.
enum IntCase {
    /// `of_nat(n)`.
    Natural(Term),
    /// `-1 - of_nat(n)`.
    Negative(Term),
}

impl IntCase {
    /// `term`'s form, `None` where it is written in neither.
    fn of(term: &Term) -> Option<Self> {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return None;
        };
        match intrinsic {
            Intrinsic::Int(value) => Some(match Natural::try_from(value) {
                Ok(natural) => IntCase::Natural(natural_literal(natural)),
                // Below nought, `-1 - v` is the magnitude less one.
                Err(_) => IntCase::Negative(natural_literal(
                    (literal_of(-1) - value.clone()).magnitude(),
                )),
            }),
            Intrinsic::NatToInt(natural) => Some(IntCase::Natural(natural.clone())),
            Intrinsic::IntSub(..) => match &**complemented(term)? {
                Subterm::Intrinsic(Intrinsic::NatToInt(natural)) => {
                    Some(IntCase::Negative(natural.clone()))
                }
                _ => None,
            },
            _ => None,
        }
    }

    /// The natural an integer's magnitude is.
    fn magnitude(self) -> Term {
        match self {
            IntCase::Natural(natural) => natural,
            IntCase::Negative(natural) => successor(natural),
        }
    }
}

/// `i` of `-1 - i`.
fn complemented(term: &Term) -> Option<&Term> {
    match &**term {
        Subterm::Intrinsic(Intrinsic::IntSub(minuend, subtrahend))
            if minuend.as_int() == Some(literal_of(-1)) =>
        {
            Some(subtrahend)
        }
        _ => None,
    }
}

fn literal_of(value: i32) -> Integer {
    Integer::from(value)
}

fn literal(value: i32) -> Term {
    Term::intrinsic(Intrinsic::Int(literal_of(value)))
}

fn natural_literal(value: Natural) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

/// `of_nat(natural)`.
fn widened(natural: Term) -> Term {
    Term::intrinsic(Intrinsic::NatToInt(natural))
}

/// `-1 - term`, which takes each form to the other.
fn complement(term: Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(literal(-1), term))
}

/// `natural + 1`.
fn successor(natural: Term) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::Succ(Natural::one(), natural)))
}

/// `of_nat(minuend) - of_nat(subtrahend)`.
fn difference(minuend: Term, subtrahend: Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(widened(minuend), widened(subtrahend)))
}

/// What reduction makes of `stepped`, a defining equation's right side.
fn step(reducer: &mut impl Reducer, stepped: Term) -> Result<Subterm, ReduceError> {
    reducer.reduce_forced(stepped).map(Term::unwrap_or_clone)
}

/// `left` and `right` reduced.
fn both(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<(Term, Term), ReduceError> {
    Ok((
        reducer.reduce_forced(left.clone())?,
        reducer.reduce_forced(right.clone())?,
    ))
}

/// What `fold` makes of two literals, paid for by their widths before it runs, and `None` where either operand is none.
fn folded(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
    fold: impl FnOnce(Integer, Integer) -> Integer,
) -> Result<Option<Subterm>, ReduceError> {
    let (Some(left), Some(right)) = (left.as_int(), right.as_int()) else {
        return Ok(None);
    };
    reducer.spend(operand_bound(left.bits(), right.bits()))?;
    Ok(Some(Subterm::Intrinsic(Intrinsic::Int(fold(left, right)))))
}

/// `Int/add` by four equations, a case on the form of each side: two widened naturals are the widened sum, one of each form is the difference of what the natural holds and one more than what the negative does, and two negatives are the negative that holds one more than their sum.
pub fn reduce_int_sum(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (left, right) = both(reducer, left, right)?;
    if let Some(sum) = folded(reducer, &left, &right, |left, right| left + right)? {
        return Ok(sum);
    }
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_add(left, right));
    let stepped = match (IntCase::of(&left), IntCase::of(&right)) {
        (Some(IntCase::Natural(a)), Some(IntCase::Natural(b))) => widened(sum(a, b)),
        (Some(IntCase::Natural(a)), Some(IntCase::Negative(b)))
        | (Some(IntCase::Negative(b)), Some(IntCase::Natural(a))) => difference(a, successor(b)),
        (Some(IntCase::Negative(a)), Some(IntCase::Negative(b))) => {
            complement(widened(successor(sum(a, b))))
        }
        (None, _) | (_, None) => return Ok(Subterm::Intrinsic(Intrinsic::IntAdd(left, right))),
    };

    step(reducer, stepped)
}

/// `Int/sub` by four equations, a case on the form of each side. Two widened naturals take off the successors both have, and are the widened minuend where nothing is left to take off, or the negative form where nothing is left to take it from: `of_nat(0) - of_nat(k + 1)` is `-1 - of_nat(k)`. The other three are sums, and a difference of two negatives is that of their naturals the other way about.
///
/// **`-1 - (-1 - i)` is `i`**, of an integer whose form is written nowhere as of the two forms, so the map between the forms is its own inverse by computation. And `-1 - of_nat(n)` is a form, so it stands.
pub fn reduce_int_difference(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (left, right) = both(reducer, left, right)?;
    if let Some(difference) = folded(reducer, &left, &right, |left, right| left - right)? {
        return Ok(difference);
    }
    let stands = |left, right| Ok(Subterm::Intrinsic(Intrinsic::IntSub(left, right)));
    if left.as_int() == Some(literal_of(-1)) {
        return match complemented(&right) {
            Some(under) => Ok(Term::unwrap_or_clone(under.clone())),
            None => stands(left, right),
        };
    }
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_add(left, right));
    let stepped = match (IntCase::of(&left), IntCase::of(&right)) {
        (Some(IntCase::Natural(a)), Some(IntCase::Natural(b))) => {
            let (a_floor, a) = Nat::decompose(&a);
            let (b_floor, b) = Nat::decompose(&b);
            let shared = (&a_floor).min(&b_floor).clone();
            let a = Nat::rebuild(a_floor - &shared, a);
            let b = Nat::rebuild(b_floor - &shared, b);
            match Nat::peel_succ(&b) {
                _ if Nat::is_zero(&b) => widened(a),
                Some(below) if Nat::is_zero(&a) => complement(widened(below)),
                _ if shared.is_zero() => return stands(left, right),
                _ => difference(a, b),
            }
        }
        (Some(IntCase::Natural(a)), Some(IntCase::Negative(b))) => widened(sum(a, successor(b))),
        (Some(IntCase::Negative(a)), Some(IntCase::Natural(b))) => complement(widened(sum(b, a))),
        (Some(IntCase::Negative(a)), Some(IntCase::Negative(b))) => difference(b, a),
        (None, _) | (_, None) => return stands(left, right),
    };

    step(reducer, stepped)
}

/// `Int/mul` by four equations, a case on the form of each side: the product of the magnitudes, widened where the forms are one and taken from nought where they are two.
pub fn reduce_int_product(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (left, right) = both(reducer, left, right)?;
    if let Some(product) = folded(reducer, &left, &right, |left, right| left * right)? {
        return Ok(product);
    }
    let (Some(of), Some(by)) = (IntCase::of(&left), IntCase::of(&right)) else {
        return Ok(Subterm::Intrinsic(Intrinsic::IntMul(left, right)));
    };
    let alike = matches!(
        (&of, &by),
        (IntCase::Natural(_), IntCase::Natural(_)) | (IntCase::Negative(_), IntCase::Negative(_))
    );
    let product = Term::intrinsic(Intrinsic::nat_mul(of.magnitude(), by.magnitude()));
    let stepped = match alike {
        true => widened(product),
        false => difference(natural_literal(Natural::zero()), product),
    };

    step(reducer, stepped)
}

/// `Int/and`, `Int/or` and `Int/xor` by their equations, a case on the form of each side over `Nat`'s own: a negative form holds its natural's bits each the other way, the infinite two's complement, so each operation is `Nat`'s of the naturals, one of them less the bits it shares where the forms are two, and the result is negative where the operation of the two signs is.
pub fn reduce_int_bitwise(
    reducer: &mut impl Reducer,
    bitwise: Bitwise,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (left, right) = both(reducer, left, right)?;
    let combined = folded(reducer, &left, &right, |left, right| match bitwise {
        Bitwise::And => left & right,
        Bitwise::Or => left | right,
        Bitwise::Xor => left ^ right,
    })?;
    if let Some(combined) = combined {
        return Ok(combined);
    }
    let (Some(of), Some(by)) = (IntCase::of(&left), IntCase::of(&right)) else {
        return Ok(Subterm::Intrinsic(match bitwise {
            Bitwise::And => Intrinsic::IntAnd(left, right),
            Bitwise::Or => Intrinsic::IntOr(left, right),
            Bitwise::Xor => Intrinsic::IntXor(left, right),
        }));
    };
    let over = |bitwise: Bitwise, a: Term, b: Term| Term::intrinsic(bitwise.of_naturals(a, b));
    // The bits `a` has and `b` has not.
    let without = |a: Term, b: Term| over(Bitwise::Xor, a.clone(), over(Bitwise::And, a, b));
    let (bits, negative) = match (bitwise, of, by) {
        (_, IntCase::Natural(a), IntCase::Natural(b)) => (over(bitwise, a, b), false),
        (Bitwise::And, IntCase::Natural(a), IntCase::Negative(b))
        | (Bitwise::And, IntCase::Negative(b), IntCase::Natural(a)) => (without(a, b), false),
        (Bitwise::And, IntCase::Negative(a), IntCase::Negative(b)) => {
            (over(Bitwise::Or, a, b), true)
        }
        (Bitwise::Or, IntCase::Natural(a), IntCase::Negative(b))
        | (Bitwise::Or, IntCase::Negative(b), IntCase::Natural(a)) => (without(b, a), true),
        (Bitwise::Or, IntCase::Negative(a), IntCase::Negative(b)) => {
            (over(Bitwise::And, a, b), true)
        }
        (Bitwise::Xor, IntCase::Negative(a), IntCase::Negative(b)) => {
            (over(Bitwise::Xor, a, b), false)
        }
        (Bitwise::Xor, IntCase::Natural(a), IntCase::Negative(b))
        | (Bitwise::Xor, IntCase::Negative(a), IntCase::Natural(b)) => {
            (over(Bitwise::Xor, a, b), true)
        }
    };
    let stepped = match negative {
        true => complement(widened(bits)),
        false => widened(bits),
    };

    step(reducer, stepped)
}

/// `Int/abs`, a case on its operand's form: the natural a widened one holds, and one more than the natural a negative one does. An operand no form is read off leaves it the atom it is, and what a scope knows of its sign is a bound's to read (`/std/Int/abs`).
pub fn reduce_int_abs(reducer: &mut impl Reducer, operand: &Term) -> Result<Subterm, ReduceError> {
    let operand = reducer.reduce_forced(operand.clone())?;
    match IntCase::of(&operand) {
        Some(form) => step(reducer, form.magnitude()),
        None => Ok(Subterm::Intrinsic(Intrinsic::IntAbs(operand))),
    }
}

/// `Int/shl` by its definition: `shl(i, k)` is `of_nat(pow(2, k)) * i`, as `Nat`'s is. Two literals fold, charged by the width the count gives before the value exists. A count past what can be built leaves the shift standing.
pub fn reduce_int_shl(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (value, count) = both(reducer, left, right)?;
    let amount = count.as_nat().and_then(|count| count.to_natural());
    if let (Some(value), Some(amount)) = (value.as_int(), &amount) {
        reducer.spend(shift_bound(value.bits(), u64::try_from(amount).ok()))?;
        if let Some(shifted) = value.shl_within(amount, u64::MAX) {
            return Ok(Subterm::Intrinsic(Intrinsic::Int(shifted)));
        }
    }
    let Some(power) = power_of_two_to(reducer, &count)? else {
        return Ok(Subterm::Intrinsic(Intrinsic::IntShl(value, count)));
    };

    step(
        reducer,
        Term::intrinsic(Intrinsic::IntMul(widened(power), value)),
    )
}

/// `Int/shr` by its defining equations, a case on its count and then on the value's form over `Nat`'s own: a shift by no bits is the value, `of_nat(n)` shifted is `of_nat(shr(n, k))`, and `-1 - of_nat(n)` is `-1 - of_nat(shr(n, k))`, the floor of a quotient by a power of two being so below nought. A value no form is read off leaves the shift the atom it is. A shift carries no proof, so the reduct owes none.
pub fn reduce_int_shr(
    reducer: &mut impl Reducer,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (value, count) = both(reducer, left, right)?;
    if Nat::is_zero(&count) {
        return Ok(Term::unwrap_or_clone(value));
    }
    let amount = count.as_nat().and_then(|count| count.to_natural());
    if let (Some(value), Some(amount)) = (value.as_int(), amount) {
        reducer.spend(operand_bound(value.bits(), amount.bits()))?;
        return Ok(Subterm::Intrinsic(Intrinsic::Int(&value >> &amount)));
    }
    let shifted =
        |natural: Term| widened(Term::intrinsic(Intrinsic::NatShr(natural, count.clone())));
    let stepped = match IntCase::of(&value) {
        Some(IntCase::Natural(natural)) => shifted(natural),
        Some(IntCase::Negative(natural)) => complement(shifted(natural)),
        None => return Ok(Subterm::Intrinsic(Intrinsic::IntShr(value, count))),
    };

    step(reducer, stepped)
}

/// `Int/of_nat`: a literal is the integer it widens to, and any other natural widened is a form, which stands. `Int/of_nat` of a narrowing is the integer narrowed, whatever proof it was handed, so a bound established at `Int` survives the trip.
pub fn reduce_nat_to_int(
    reducer: &mut impl Reducer,
    natural: &Term,
) -> Result<Subterm, ReduceError> {
    let natural = reducer.reduce_forced(natural.clone())?;
    if let Some(int) = Intrinsic::NatToInt(natural.clone()).undone(&natural) {
        return reducer.reduce(int.clone()).map(Term::unwrap_or_clone);
    }

    Ok(Subterm::Intrinsic(
        match natural.as_nat().and_then(|value| value.to_natural()) {
            Some(value) => Intrinsic::Int(Integer::from(value)),
            None => Intrinsic::NatToInt(natural),
        },
    ))
}

/// `Int/to_nat`: the natural its operand's form holds, whatever proof the narrowing was handed. Of a negative it is a value no natural holds, left stuck like a zero divisor and never wrapped: the bound the operation states is false there, so only a hypothesis stating the impossible reaches it. An operand no form is read off leaves the narrowing standing, with the proof it was handed.
pub fn reduce_int_to_nat(
    reducer: &mut impl Reducer,
    int: &Term,
    non_neg: &Term,
) -> Result<Subterm, ReduceError> {
    let int = reducer.reduce_forced(int.clone())?;
    match IntCase::of(&int) {
        Some(IntCase::Natural(natural)) => step(reducer, natural),
        Some(IntCase::Negative(_)) | None => Ok(Subterm::Intrinsic(Intrinsic::IntToNat {
            int,
            non_neg: non_neg.clone(),
        })),
    }
}

/// `Int/div` and `Int/rem` by their defining equations, a case on the form of each operand over `Nat`'s own: two literals fold, two forms step to `Nat`'s division by the divisor's magnitude, and an operand no form is read off leaves the division the atom it is. What else holds of the two, Euclid's identity and a remainder's being below its divisor's magnitude among it, is a lemma of `/std/Int/DivMod`.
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
    let (dividend, divisor) = both(reducer, dividend, divisor)?;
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
        _ => IntCase::of(&dividend).zip(IntCase::of(&divisor)),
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

    let below = matches!(by, IntCase::Negative(_));
    let by = by.magnitude();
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
    let signed = |term: Term| match below {
        true => Term::intrinsic(Intrinsic::IntSub(literal(0), term)),
        false => term,
    };
    let stepped = match (half, of) {
        (Half::Remainder, IntCase::Natural(of)) => halved(of, by),
        (Half::Remainder, IntCase::Negative(of)) => {
            let reached = successor(halved(of, by.clone()));
            Term::intrinsic(Intrinsic::nat_sub(by, reached))
        }
        (Half::Quotient, IntCase::Natural(of)) => signed(widened(halved(of, by))),
        (Half::Quotient, IntCase::Negative(of)) => signed(complement(widened(halved(of, by)))),
    };

    step(reducer, stepped)
}

/// `left <= right` or `left == right` at `Int`, by four defining equations, a case on the form of each side: two widened naturals compare as their naturals, two negatives as theirs, the other way about for `<=`, and of one of each the negative is below and the two are apart. Two literals fold, and a side no form is read off leaves the comparison stuck, as a match on it would be.
///
/// **`+0 <= -1 - i` is decided where `+0 <= i` is, the other way**, of an integer whose form is written nowhere: it holds of both forms, and is what an arm on `+0 <= i` knows of the form the integer has there. The test is put to reduction, so an arm's equation answers it.
///
/// **A step is put to reduction as the comparison of naturals it is**, so an arm's equation about those naturals answers it.
pub fn reduce_int_compare(
    reducer: &mut impl Reducer,
    relation: Relation,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let (left, right) = both(reducer, left, right)?;
    let decided = |holds: bool| Ok(Subterm::Intrinsic(Intrinsic::Bool(holds)));
    if let (Some(left), Some(right)) = (left.as_int(), right.as_int()) {
        return decided(match relation {
            Relation::AtMost => left <= right,
            Relation::Equal => left == right,
        });
    }

    let stepped = match (IntCase::of(&left), IntCase::of(&right)) {
        (Some(IntCase::Natural(left)), Some(IntCase::Natural(right))) => {
            relation.of_naturals(left, right)
        }
        (Some(IntCase::Negative(left)), Some(IntCase::Negative(right))) => match relation {
            Relation::AtMost => relation.of_naturals(right, left),
            Relation::Equal => relation.of_naturals(left, right),
        },
        (Some(IntCase::Natural(_)), Some(IntCase::Negative(_))) => return decided(false),
        (Some(IntCase::Negative(_)), Some(IntCase::Natural(_))) => {
            return decided(relation == Relation::AtMost);
        }
        (None, _) | (_, None) => {
            if relation == Relation::AtMost
                && left.as_int().is_some_and(|value| value.is_zero())
                && let Some(under) = complemented(&right)
            {
                let sign = Term::intrinsic(Intrinsic::IntLe(left.clone(), under.clone()));
                if let Subterm::Intrinsic(Intrinsic::Bool(holds)) = &*reducer.reduce(sign)? {
                    return decided(!holds);
                }
            }
            return Ok(Subterm::Intrinsic(relation.of_integers(left, right)));
        }
    };

    reducer
        .reduce(Term::intrinsic(stepped))
        .map(Term::unwrap_or_clone)
}
