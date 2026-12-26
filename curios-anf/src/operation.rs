//! The scalar operation alphabet.
//!
//! One variant per intrinsic operation over the scalar shapes — `Bool`, `Nat` (unbounded), `Byte`, `Int` (unbounded), `Flt` (bit-preserving binary64), and `Handle` — transcribed one-to-one from Core's intrinsic vocabulary, with the rounding to a whole number saying which, by its [`Whole`], as Core's does. Every shape stays distinct: there are no carrier choices here (`Bool`→`Nat`, `Byte`→`Nat`, `Handle`→`Bytes` belong exclusively to explication), and no 31-bit fact appears anywhere in this alphabet. Sequence operations live in their own family ([`super::SequenceOp`]).

use curios_num::Whole;

/// A scalar intrinsic operation. [`arity`](Operation::arity) is the single authoritative operand count; the verifier and every later consumer delegate to it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Operation {
    BoolAnd,
    BoolOr,
    BoolXor,
    BoolEql,
    NatEql,
    NatAdd,
    NatSub,
    NatMul,
    NatLt,
    NatDiv,
    NatRem,
    NatLe,
    NatAnd,
    NatOr,
    NatXor,
    NatShl,
    NatPow,
    NatShr,
    ByteToNat,
    NatToByte,
    IntEql,
    IntAdd,
    IntSub,
    IntMul,
    IntDiv,
    IntRem,
    IntLe,
    IntAnd,
    IntOr,
    IntXor,
    IntAbs,
    IntShl,
    IntShr,
    FltAdd,
    FltSub,
    FltMul,
    FltDiv,
    FltRem,
    FltEql,
    FltLt,
    FltLe,
    FltMin,
    FltMax,
    FltCopysign,
    FltNeg,
    FltAbs,
    FltSqrt,
    FltRoundIntegral(Whole),
    NatToInt,
    NatToFlt,
    IntToNat,
    IntToFlt,
    FltToNat,
    FltToInt,
    FltToLeBytes,
    FltOfLeBytes,
}

impl Operation {
    /// The exact operand count of this operation.
    pub fn arity(self) -> usize {
        match self {
            Self::ByteToNat
            | Self::NatToByte
            | Self::FltNeg
            | Self::FltAbs
            | Self::FltSqrt
            | Self::FltRoundIntegral(_)
            | Self::NatToInt
            | Self::IntAbs
            | Self::NatToFlt
            | Self::IntToNat
            | Self::IntToFlt
            | Self::FltToNat
            | Self::FltToInt
            | Self::FltToLeBytes
            | Self::FltOfLeBytes => 1,
            Self::BoolAnd
            | Self::BoolOr
            | Self::BoolXor
            | Self::BoolEql
            | Self::NatEql
            | Self::NatAdd
            | Self::NatSub
            | Self::NatMul
            | Self::NatLt
            | Self::NatDiv
            | Self::NatRem
            | Self::NatLe
            | Self::NatAnd
            | Self::NatOr
            | Self::NatXor
            | Self::NatShl
            | Self::NatPow
            | Self::NatShr
            | Self::IntEql
            | Self::IntAdd
            | Self::IntSub
            | Self::IntMul
            | Self::IntDiv
            | Self::IntRem
            | Self::IntLe
            | Self::IntAnd
            | Self::IntOr
            | Self::IntXor
            | Self::IntShl
            | Self::IntShr
            | Self::FltAdd
            | Self::FltSub
            | Self::FltMul
            | Self::FltDiv
            | Self::FltRem
            | Self::FltEql
            | Self::FltLt
            | Self::FltLe
            | Self::FltMin
            | Self::FltMax
            | Self::FltCopysign => 2,
        }
    }
}
