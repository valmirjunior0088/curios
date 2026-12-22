//! What an operation is, algebraically: the kinds of operation this crate gives a meaning to, and what that meaning says about each one's operands.
//!
//! A caller maps each of its concrete operations to an [`Operation`] over a [`Carrier`] — or to nothing, which is opaque — and reads what it needs from the mapping: whether they stand in either order, which comparison negates which, which conversion undoes which. The mapping is the caller's; what each kind means is this module's, stated once for every operation of that kind.

/// The carrier an operation is over. Ordered as declared, as an operation is.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Carrier {
    /// The whole numbers, ℕ or ℤ.
    Integral(Integral),
    /// The two-element Boolean algebra.
    Boolean,
    /// The 256 values of a byte.
    Byte,
    /// binary64.
    Float,
    /// A packed sequence of bytes.
    Bytes,
    /// A sequence of elements.
    List,
}

impl Carrier {
    /// Whether a value of this carrier can hold a type: a list's elements are of any type, a type among them, where a number, a truth value, a byte, a float and a packed sequence of bytes hold none. So a universe level can be part of a list's value, and of no other carrier's.
    pub fn holds_types(self) -> bool {
        matches!(self, Carrier::List)
    }
}

/// The two carriers of whole numbers, whose sums and products this crate cancels. Ordered as declared, as a carrier is.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Integral {
    /// ℕ, with truncated subtraction.
    Natural,
    /// ℤ.
    Integer,
}

/// An operation this crate's reasoning gives a meaning to. Ordered as declared, for a tie between two views that states one before another.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Operation {
    Sum,
    /// Truncated at `Nat`, the group's at `Int`.
    Difference,
    Product,
    /// Euclid's, over a nonzero divisor: the quotient whose remainder lies in `[0, |d|)`, a floor at `Nat`.
    Quotient,
    Remainder,
    And,
    Or,
    Xor,
    ShiftLeft,
    /// The quotient by two to its count.
    ShiftRight,
    /// A base raised to an exponent, both naturals.
    Power,
    Equal,
    Unequal,
    Less,
    AtMost,
    /// Two sequences juxtaposed, which their definition computes on the first.
    Concat,
    /// A value of `from` as a value of the carrier the operation is declared at — a byte's value as a natural; a natural as an integer, ℕ → ℤ; a float as its eight bytes. Which conversions undo which is [`Operation::undoes`].
    Conversion {
        from: Carrier,
    },
    /// A natural under a literal added to it, the floor its sum normal form keeps apart: the one operand is what stands under the floor.
    Successor,
    /// An integer's magnitude, a natural: declared at the naturals, over the integer it is the magnitude of.
    Absolute,
    /// An integer's remainder by Euclid's division, a natural: declared at the naturals, over the integer dividend and divisor.
    Residue,
}

impl Operation {
    /// Whether this operation, declared at `carrier`, denotes one value with its operands in either order, as far as the reasoning that reads it goes: the equalities and inequalities, and at ℤ the bitwise `and`, `or` and `xor`. The exact sum and product commute too, and their cancellation already reads them as combinations, so they are not listed here. Nothing at `Bool` does, and no bitwise operation at ℕ: each is defined by a match on its first operand, so that it commutes is no step of either checker's.
    pub fn commutes(self, carrier: Carrier) -> bool {
        match self {
            Operation::Equal | Operation::Unequal => carrier != Carrier::Boolean,
            Operation::And | Operation::Or | Operation::Xor => {
                carrier == Carrier::Integral(Integral::Integer)
            }
            _ => false,
        }
    }

    /// Whether this operation's fold reads its operand from one end, the order of its atoms deciding which end leads: an absolute value holds an operand and its negation one by orienting it, a choice no reader makes again, so a reading over atoms spelled anew takes the fold again.
    pub fn oriented(self) -> bool {
        matches!(self, Operation::Absolute)
    }

    /// Whether this operation, declared at `carrier`, applied to the result of `inner`, declared at `inner_carrier`, is `inner`'s operand: a conversion undoing the conversion it is applied to. That holds where the two convert between one pair of carriers in opposite directions and the round trip through `inner` is the identity on its source — `round_trip`'s table.
    ///
    /// A carrier pair names one conversion in each direction, which is what lets a round trip be read off the carriers alone.
    pub fn undoes(self, carrier: Carrier, inner: Operation, inner_carrier: Carrier) -> bool {
        match (self, inner) {
            (Operation::Conversion { from }, Operation::Conversion { from: source }) => {
                from == inner_carrier && carrier == source && round_trip(source, inner_carrier)
            }
            _ => false,
        }
    }
}

/// Whether converting a value of `source` into `target` and back gives the value again, as far as the rule reading it takes it.
///
/// - **`Nat` and `Byte`, both ways.** A byte's value is a natural below 256, and the narrowing states `n < 256` of the natural it is handed, so each direction is the other's inverse on what it accepts.
/// - **`Nat` and `Int`, both ways.** ℕ embeds in ℤ, and the narrowing states `0 <= i`.
/// - **`Flt` and its eight little-endian bytes, both ways.** Every one of the 2⁶⁴ bit patterns is a distinct float and no NaN is canonicalized, so decoding what encoding wrote is the float it was given, NaNs and both zeros included, and encoding what decoding read is the run it was handed, the decoding stating its eight bytes.
pub fn round_trip(source: Carrier, target: Carrier) -> bool {
    matches!(
        (source, target),
        (Carrier::Integral(Integral::Natural), Carrier::Byte)
            | (Carrier::Byte, Carrier::Integral(Integral::Natural))
            | (
                Carrier::Integral(Integral::Natural),
                Carrier::Integral(Integral::Integer)
            )
            | (
                Carrier::Integral(Integral::Integer),
                Carrier::Integral(Integral::Natural)
            )
            | (Carrier::Float, Carrier::Bytes)
            | (Carrier::Bytes, Carrier::Float)
    )
}
