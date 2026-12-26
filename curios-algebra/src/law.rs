//! Law families: what a kind of operation satisfies, and the table of which operation at which carrier implements which family.
//!
//! A [`Family`] is a kind of law and the constants and companion operations its instances need. [`TABLE`] names, for each operation at each carrier, exactly the families conversion decides for it — `And` at `Bool` has the unit `true` and the absorber `false` on the left alone, its definition matching on its first operand, and `And` at ℕ the absorber `0` on the left alone and no unit, for the same reason — so a family is stated wherever it holds and nowhere it does not. The equations each states are the suites' (`test_support`), which spell every one as a program and hold it against the procedure that decides it and against the carrier's semantics at closed values.
//!
//! **The table is a claim about the implementation, not about mathematics.** A law true of a carrier and not decided — the associativity of `and` at ℕ, the commutation of a floating-point sum — has no row here: declaring it would state a law conversion refuses. The families a checker decides by rules reading `Intrinsic::algebra`'s declarations and those it decides by rules of its own sit in one table, since what the table records is what holds, whichever rule makes it hold.

use crate::{Carrier, Integral, Operation};

/// A constant a family is stated with, read at the carrier its operand has.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Constant {
    Zero,
    One,
    /// `-1`, every bit of ℤ's two's-complement expansion set: no natural.
    MinusOne,
    True,
    False,
    /// The empty word.
    Empty,
}

/// The operand position a one-sided law is stated at.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Position {
    Left,
    Right,
    Both,
}

/// One kind of law, with the constants and companion operations its instances need.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Family {
    /// `x ⋆ u = x` at the right, `u ⋆ x = x` at the left.
    Unit(Position, Constant),
    /// `x ⋆ a = a` at the right, `a ⋆ x = a` at the left.
    Absorber(Position, Constant),
    /// `x ⋆ x = x`.
    Idempotence,
    /// `x ⋆ x = c`.
    SelfCancellation(Constant),
    /// `x ⋆ y = y ⋆ x`.
    Commutativity,
    /// `(x ⋆ y) ⋆ z = x ⋆ (y ⋆ z)`.
    Associativity,
    /// `x ⋆ (y ⊕ z) = (x ⋆ y) ⊕ (x ⋆ z)` and its mirror, over the operation named.
    Distribution(Operation),
    /// `¬(x ⋈ y)` is the comparison named: `¬(x == y)` is `x != y`.
    Negation(Operation),
    /// `x + 1 ⋈ y` is the comparison named: `x + 1 <= y` is `x < y`.
    SuccessorSeam(Operation),
    /// `(x ⋆ y) ⊖ y = x` and `(x ⋆ y) ⊖ x = y`, the difference named taking off what the operation added.
    Cancellation(Operation),
    /// A conversion undoes the conversion back: `this(back(x)) = x`.
    InversePair,
    /// An exponent onto the operation named, by the two equations a recursion on it has: `x ⋆ 0` is that operation's unit and `x ⋆ (y + 1) = (x ⋆ y) ⊗ x`.
    Exponent(Operation),
}

/// The families one operation at one carrier implements.
#[derive(Clone, Copy, Debug)]
pub struct Declared {
    pub carrier: Carrier,
    pub operation: Operation,
    pub families: &'static [Family],
}

/// Which families each operation at each carrier implements — the whole of what the law grid states, and nothing it does not.
pub const TABLE: &[Declared] = &[
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Sum,
        families: &[
            Family::Unit(Position::Both, Constant::Zero),
            Family::Commutativity,
            Family::Associativity,
            Family::Cancellation(Operation::Difference),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Product,
        families: &[
            Family::Unit(Position::Both, Constant::One),
            Family::Absorber(Position::Both, Constant::Zero),
            Family::Commutativity,
            Family::Associativity,
            Family::Distribution(Operation::Sum),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Difference,
        families: &[
            Family::Unit(Position::Right, Constant::Zero),
            Family::Absorber(Position::Left, Constant::Zero),
            Family::SelfCancellation(Constant::Zero),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::And,
        families: &[Family::Absorber(Position::Left, Constant::Zero)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Or,
        families: &[Family::Unit(Position::Left, Constant::Zero)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Xor,
        families: &[Family::Unit(Position::Left, Constant::Zero)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::ShiftLeft,
        families: &[
            Family::Unit(Position::Right, Constant::Zero),
            Family::Absorber(Position::Left, Constant::Zero),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::ShiftRight,
        families: &[Family::Unit(Position::Right, Constant::Zero)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Power,
        families: &[
            Family::Unit(Position::Right, Constant::One),
            Family::Exponent(Operation::Product),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Equal,
        families: &[Family::Commutativity, Family::Negation(Operation::Unequal)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Unequal,
        families: &[Family::Commutativity],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::AtMost,
        families: &[Family::SuccessorSeam(Operation::Less)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Conversion {
            from: Carrier::Integral(Integral::Integer),
        },
        families: &[Family::InversePair],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Sum,
        families: &[
            Family::Unit(Position::Both, Constant::Zero),
            Family::Commutativity,
            Family::Associativity,
            Family::Cancellation(Operation::Difference),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Product,
        families: &[
            Family::Unit(Position::Both, Constant::One),
            Family::Absorber(Position::Both, Constant::Zero),
            Family::Commutativity,
            Family::Associativity,
            Family::Distribution(Operation::Sum),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Difference,
        families: &[
            Family::Unit(Position::Right, Constant::Zero),
            Family::SelfCancellation(Constant::Zero),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::And,
        families: &[
            Family::Unit(Position::Both, Constant::MinusOne),
            Family::Absorber(Position::Both, Constant::Zero),
            Family::Idempotence,
            Family::Commutativity,
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Or,
        families: &[
            Family::Unit(Position::Both, Constant::Zero),
            Family::Absorber(Position::Both, Constant::MinusOne),
            Family::Idempotence,
            Family::Commutativity,
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Xor,
        families: &[
            Family::Unit(Position::Both, Constant::Zero),
            Family::SelfCancellation(Constant::Zero),
            Family::Commutativity,
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::ShiftLeft,
        families: &[
            Family::Unit(Position::Right, Constant::Zero),
            Family::Absorber(Position::Left, Constant::Zero),
        ],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::ShiftRight,
        families: &[Family::Unit(Position::Right, Constant::Zero)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Equal,
        families: &[Family::Commutativity, Family::Negation(Operation::Unequal)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Unequal,
        families: &[Family::Commutativity],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::AtMost,
        families: &[Family::SuccessorSeam(Operation::Less)],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Integer),
        operation: Operation::Conversion {
            from: Carrier::Integral(Integral::Natural),
        },
        families: &[Family::InversePair],
    },
    Declared {
        carrier: Carrier::Boolean,
        operation: Operation::And,
        families: &[
            Family::Unit(Position::Left, Constant::True),
            Family::Absorber(Position::Left, Constant::False),
        ],
    },
    Declared {
        carrier: Carrier::Boolean,
        operation: Operation::Or,
        families: &[
            Family::Unit(Position::Left, Constant::False),
            Family::Absorber(Position::Left, Constant::True),
        ],
    },
    Declared {
        carrier: Carrier::Boolean,
        operation: Operation::Xor,
        families: &[Family::Unit(Position::Left, Constant::False)],
    },
    Declared {
        carrier: Carrier::Boolean,
        operation: Operation::Equal,
        families: &[Family::Unit(Position::Left, Constant::True)],
    },
    Declared {
        carrier: Carrier::Byte,
        operation: Operation::Conversion {
            from: Carrier::Integral(Integral::Natural),
        },
        families: &[Family::InversePair],
    },
    Declared {
        carrier: Carrier::Integral(Integral::Natural),
        operation: Operation::Conversion {
            from: Carrier::Byte,
        },
        families: &[Family::InversePair],
    },
    Declared {
        carrier: Carrier::Float,
        operation: Operation::Conversion {
            from: Carrier::Bytes,
        },
        families: &[Family::InversePair],
    },
    Declared {
        carrier: Carrier::Bytes,
        operation: Operation::Conversion {
            from: Carrier::Float,
        },
        families: &[Family::InversePair],
    },
    Declared {
        carrier: Carrier::Bytes,
        operation: Operation::Concat,
        families: &[Family::Unit(Position::Left, Constant::Empty)],
    },
    Declared {
        carrier: Carrier::List,
        operation: Operation::Concat,
        families: &[Family::Unit(Position::Left, Constant::Empty)],
    },
];

/// Whether [`TABLE`] declares `family` of `operation` at `carrier`.
pub fn declares(carrier: Carrier, operation: Operation, family: Family) -> bool {
    TABLE.iter().any(|declared| {
        declared.carrier == carrier
            && declared.operation == operation
            && declared.families.contains(&family)
    })
}

#[cfg(test)]
mod tests;
