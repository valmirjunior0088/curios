//! A division read through every spelling it has: at `Nat` and at `Int` a quotient or a remainder beside the proof that its divisor is nonzero, and at `Int` a right shift by `k`, the quotient by `2ᵏ`, and a mask of the `k` low bits, `and(x, 2ᵏ - 1)`, the remainder by `2ᵏ` — whose divisor is positive at every count and needs no proof.
//!
//! Every reader of a division — the folds, Euclid's recombination, the elaborator's procedure — takes a spelling through this view, so at `Int` a law of the quotient is a law of the shift, and one of the remainder a law of the mask, by being read here and through no rule of their own: `Int` divides as Euclid does below zero too, an arithmetic shift flooring and a mask of a two's-complement value being its residue. At `Nat` a shift and a mask are read as no division: each steps by its own defining equation, and what ties it to a quotient or a remainder is a lemma of `/std`.

use {
    super::Intrinsic,
    crate::{Build, Nat, Term},
    curios_algebra::{Carrier, Half},
    curios_num::{Integer, Natural},
};

/// One half of a division, in the spelling an intrinsic writes it in, at the carrier of its dividend.
#[derive(Clone)]
pub enum Division {
    /// `x / d` or `x % d`, beside the proof that `d` is nonzero.
    Proved {
        carrier: Carrier,
        dividend: Term,
        divisor: Term,
        non_zero: Term,
        half: Half,
    },
    /// `Int/shr(x, k)`, the quotient of `x` by `2ᵏ`.
    Shifted { value: Term, count: Term },
    /// `Int/and(x, 2ᵏ - 1)`, the remainder of `x` by `2ᵏ`, `k` at least one, read off the literal mask: `width` is `k`, `divisor` is `2ᵏ`, and `mask_first` is whether the mask is the left operand.
    Masked {
        value: Term,
        width: u64,
        divisor: Natural,
        mask_first: bool,
    },
}

impl Division {
    pub fn carrier(&self) -> Carrier {
        match self {
            Division::Proved { carrier, .. } => *carrier,
            Division::Shifted { .. } | Division::Masked { .. } => Carrier::Integer,
        }
    }

    pub fn dividend(&self) -> &Term {
        match self {
            Division::Proved { dividend, .. } => dividend,
            Division::Shifted { value, .. } | Division::Masked { value, .. } => value,
        }
    }

    pub fn half(&self) -> Half {
        match self {
            Division::Proved { half, .. } => *half,
            Division::Shifted { .. } => Half::Quotient,
            Division::Masked { .. } => Half::Remainder,
        }
    }

    /// Whether the remainder this spelling answers is an integer, a natural widened: a mask, where `Int/rem` answers the natural itself.
    pub fn widened(&self) -> bool {
        matches!(self, Division::Masked { .. })
    }

    /// The count the divisor is two to, where it is written as one: a shift's as written, a mask's its literal width.
    pub fn count(&self) -> Option<Term> {
        match self {
            Division::Proved { .. } => None,
            Division::Shifted { count, .. } => Some(count.clone()),
            Division::Masked { width, .. } => Some(nat_literal(Natural::from(*width))),
        }
    }

    /// The divisor, as a term of the dividend's carrier: a proved one as written, a shift's as `pow(2, k)` widened, and a mask's as the literal `2ᵏ`.
    pub fn divisor(&self) -> Term {
        match self {
            Division::Proved { divisor, .. } => divisor.clone(),
            Division::Shifted { count, .. } => {
                Term::intrinsic(Intrinsic::NatToInt(Term::intrinsic(Intrinsic::NatPow(
                    nat_literal(Natural::from(2u32)),
                    count.clone(),
                ))))
            }
            Division::Masked { divisor, .. } => int_literal(divisor.clone()),
        }
    }

    /// The quotient of this division, in the spelling it pairs with: the term `/` writes beside `%`, and the shift by `k` beside a mask of `k` bits; a quotient is its own.
    pub fn quotient(&self) -> Term {
        match self {
            Division::Proved {
                carrier,
                dividend,
                divisor,
                non_zero,
                ..
            } => Term::intrinsic(divided(
                *carrier,
                Half::Quotient,
                dividend.clone(),
                divisor.clone(),
                non_zero.clone(),
            )),
            Division::Shifted { value, count } => {
                Term::intrinsic(Intrinsic::IntShr(value.clone(), count.clone()))
            }
            Division::Masked { value, width, .. } => Term::intrinsic(Intrinsic::IntShr(
                value.clone(),
                nat_literal(Natural::from(*width)),
            )),
        }
    }

    /// The same half of the same division of `dividend`, spelled as this one is.
    pub fn of(&self, dividend: Term) -> Intrinsic {
        match self {
            Division::Proved {
                carrier,
                divisor,
                non_zero,
                half,
                ..
            } => divided(*carrier, *half, dividend, divisor.clone(), non_zero.clone()),
            Division::Shifted { count, .. } => Intrinsic::IntShr(dividend, count.clone()),
            Division::Masked {
                divisor,
                mask_first,
                ..
            } => {
                let mask = int_literal(divisor.clone() - Natural::one());
                match mask_first {
                    true => Intrinsic::IntAnd(mask, dividend),
                    false => Intrinsic::IntAnd(dividend, mask),
                }
            }
        }
    }
}

impl Intrinsic {
    /// The half of a division this intrinsic is, at `Nat` or at `Int`, in whichever spelling it is written; `None` for any other intrinsic.
    pub fn division(&self) -> Option<Division> {
        let proved =
            |carrier, dividend: &Term, divisor: &Term, non_zero: &Term, half| Division::Proved {
                carrier,
                dividend: dividend.clone(),
                divisor: divisor.clone(),
                non_zero: non_zero.clone(),
                half,
            };
        let masked = |left: &Term, right: &Term| {
            let (value, (width, divisor), mask_first) = match (mask_width(right), mask_width(left))
            {
                (Some(read), _) => (left, read, false),
                (None, Some(read)) => (right, read, true),
                (None, None) => return None,
            };
            Some(Division::Masked {
                value: value.clone(),
                width,
                divisor,
                mask_first,
            })
        };
        match self {
            Intrinsic::NatDiv {
                dividend,
                divisor,
                non_zero,
            } => Some(proved(
                Carrier::Natural,
                dividend,
                divisor,
                non_zero,
                Half::Quotient,
            )),
            Intrinsic::NatRem {
                dividend,
                divisor,
                non_zero,
            } => Some(proved(
                Carrier::Natural,
                dividend,
                divisor,
                non_zero,
                Half::Remainder,
            )),
            Intrinsic::IntDiv {
                dividend,
                divisor,
                non_zero,
            } => Some(proved(
                Carrier::Integer,
                dividend,
                divisor,
                non_zero,
                Half::Quotient,
            )),
            Intrinsic::IntRem {
                dividend,
                divisor,
                non_zero,
            } => Some(proved(
                Carrier::Integer,
                dividend,
                divisor,
                non_zero,
                Half::Remainder,
            )),
            Intrinsic::IntShr(value, count) => Some(Division::Shifted {
                value: value.clone(),
                count: count.clone(),
            }),
            Intrinsic::IntAnd(left, right) => masked(left, right),
            _ => None,
        }
    }

    /// [`Intrinsic::division`] at `Nat`.
    pub fn nat_division(&self) -> Option<Division> {
        self.division()
            .filter(|division| division.carrier() == Carrier::Natural)
    }

    /// [`Intrinsic::division`] at `Int`.
    pub fn int_division(&self) -> Option<Division> {
        self.division()
            .filter(|division| division.carrier() == Carrier::Integer)
    }
}

/// A half of a division with its proof, at `carrier`.
fn divided(
    carrier: Carrier,
    half: Half,
    dividend: Term,
    divisor: Term,
    non_zero: Term,
) -> Intrinsic {
    match (carrier, half) {
        (Carrier::Integer, Half::Quotient) => Intrinsic::IntDiv {
            dividend,
            divisor,
            non_zero,
        },
        (Carrier::Integer, Half::Remainder) => Intrinsic::IntRem {
            dividend,
            divisor,
            non_zero,
        },
        (_, Half::Quotient) => Intrinsic::NatDiv {
            dividend,
            divisor,
            non_zero,
        },
        (_, Half::Remainder) => Intrinsic::NatRem {
            dividend,
            divisor,
            non_zero,
        },
    }
}

fn nat_literal(value: Natural) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

/// A non-negative literal at `Int`.
fn int_literal(value: Natural) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

/// The `k` a literal mask `2ᵏ - 1` keeps the low bits of, `k` at least one, with `2ᵏ`: a mask of none is zero, which `and`'s own identities answer. A mask is a non-negative integer, `-1`, every bit set, being `and`'s unit and no mask.
fn mask_width(mask: &Term) -> Option<(u64, Natural)> {
    let mask = mask.as_int()?;
    let mask = (mask.sign() != Integer::from(-1i32)).then(|| mask.magnitude())?;
    let divisor = mask + Natural::one();
    let width = divisor
        .power_of_two_exponent()
        .filter(|width| *width >= 1)?;
    Some((width, divisor))
}
