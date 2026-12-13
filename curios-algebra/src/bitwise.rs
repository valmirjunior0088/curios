//! The identities of `and`, `or` and `xor` on ℤ, and of its shifts, that read no value: a zero operand, an operand with every bit set, or the same operand twice. On ℕ the operations and the shifts hold no identity here: each is its defining equations', which a reducer steps.

use {crate::Operation, curios_num::Natural};

/// What an operation's two operands were observed to be, as its identities read them.
#[derive(Clone, Copy, Debug, Default)]
pub struct Pair {
    pub left_zero: bool,
    pub right_zero: bool,
    /// The left operand is `-1`, every bit of the two's-complement expansion set.
    pub left_ones: bool,
    pub right_ones: bool,
    /// The two operands are one term.
    pub same: bool,
}

/// What an operation is by an identity: one of its operands, zero, or `-1`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Reduct {
    Left,
    Right,
    Zero,
    Ones,
}

impl Operation {
    /// The bitwise lattice, on ℤ's two's-complement expansion: `and` has `0` absorbing and `-1` as unit; `or` has `0` as unit and `-1` absorbing; `xor` has `0` as unit; `and` and `or` are idempotent and `xor` self-cancels. `None` where no identity applies, or for any other operation.
    pub fn bitwise_identity(self, pair: Pair) -> Option<Reduct> {
        match self {
            Operation::And => match pair {
                Pair {
                    left_zero: true, ..
                }
                | Pair {
                    right_zero: true, ..
                } => Some(Reduct::Zero),
                Pair {
                    left_ones: true, ..
                } => Some(Reduct::Right),
                Pair {
                    right_ones: true, ..
                }
                | Pair { same: true, .. } => Some(Reduct::Left),
                _ => None,
            },
            Operation::Or => match pair {
                Pair {
                    left_ones: true, ..
                }
                | Pair {
                    right_ones: true, ..
                } => Some(Reduct::Ones),
                Pair {
                    left_zero: true, ..
                } => Some(Reduct::Right),
                Pair {
                    right_zero: true, ..
                }
                | Pair { same: true, .. } => Some(Reduct::Left),
                _ => None,
            },
            Operation::Xor => match pair {
                Pair {
                    left_zero: true, ..
                } => Some(Reduct::Right),
                Pair {
                    right_zero: true, ..
                } => Some(Reduct::Left),
                Pair { same: true, .. } => Some(Reduct::Zero),
                _ => None,
            },
            _ => None,
        }
    }

    /// A shift by `0` is the value, on ℤ, and so is a left shift of `0`: the shift identities that build nothing. A right shift of `0` is the natural's, which no count but a literal decides. `None` for any other pair, or any other operation.
    pub fn shift_identity(self, pair: Pair) -> Option<Reduct> {
        match self {
            Operation::ShiftLeft if pair.left_zero => Some(Reduct::Left),
            Operation::ShiftLeft | Operation::ShiftRight if pair.right_zero => Some(Reduct::Left),
            _ => None,
        }
    }
}

/// `2ᵏ`, the coefficient a left shift by `k` is — `shl(x, k) = 2ᵏ · x` on the unbounded carriers, below zero too — and what a right shift by `k` divides by. `None` past what can be built, which a caller has already priced by `k`.
pub fn power_of_two(exponent: &Natural) -> Option<Natural> {
    Natural::one().shl_within(exponent, u64::MAX)
}

#[cfg(test)]
mod tests;
