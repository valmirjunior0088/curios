//! What each operation does with the rows, tuples and lists among its operands. One `match` names every [`Intrinsic`], so an operation added to the language is classified before the crate builds.

use crate::Intrinsic;

/// What an operation does with the rows, tuples and lists it is handed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Handling {
    /// Answers what its first operand holds in one slot, field or element, and keeps nothing.
    Part,
    /// Reads its operands and keeps none: what it answers is a number, bytes or a test.
    Use,
    /// Answers its first operand, a list, with its third at the index its second says.
    Set,
    /// Answers its first operand, a list, with its second past its last element.
    Append,
    /// Answers a list over the elements of the lists it is handed, which it may share storage with.
    Lists,
}

impl Handling {
    pub fn of(op: Intrinsic) -> Self {
        match op {
            Intrinsic::RowGet(..) | Intrinsic::TupleGet(_) | Intrinsic::ListGet => Handling::Part,
            Intrinsic::ListSet | Intrinsic::ListOverwrite => Handling::Set,
            Intrinsic::ListAppend => Handling::Append,
            Intrinsic::ListSettle
            | Intrinsic::ListSlice
            | Intrinsic::ListRest
            | Intrinsic::ListConcat(_)
            | Intrinsic::ListFlat(_) => Handling::Lists,
            Intrinsic::ListLen
            | Intrinsic::IsRow(_)
            | Intrinsic::IsImmediate
            | Intrinsic::ImmediateGet
            | Intrinsic::BoolAnd
            | Intrinsic::BoolOr
            | Intrinsic::NatEql
            | Intrinsic::NatNeq
            | Intrinsic::NatAdd
            | Intrinsic::NatSub
            | Intrinsic::NatMul
            | Intrinsic::NatLt
            | Intrinsic::NatDiv
            | Intrinsic::NatRem
            | Intrinsic::NatLe
            | Intrinsic::NatAnd
            | Intrinsic::NatOr
            | Intrinsic::NatXor
            | Intrinsic::NatShl
            | Intrinsic::NatPow
            | Intrinsic::NatShr
            | Intrinsic::NatEqz
            | Intrinsic::NatToInt
            | Intrinsic::NatToFlt(_)
            | Intrinsic::IntEql
            | Intrinsic::IntNeq
            | Intrinsic::IntAdd
            | Intrinsic::IntSub
            | Intrinsic::IntMul
            | Intrinsic::IntDiv
            | Intrinsic::IntRem
            | Intrinsic::IntLt
            | Intrinsic::IntLe
            | Intrinsic::IntAnd
            | Intrinsic::IntOr
            | Intrinsic::IntXor
            | Intrinsic::IntAbs
            | Intrinsic::IntShl
            | Intrinsic::IntShr
            | Intrinsic::IntEqz
            | Intrinsic::IntToNat
            | Intrinsic::IntToFlt(_)
            | Intrinsic::FltAdd(_)
            | Intrinsic::FltSub(_)
            | Intrinsic::FltMul(_)
            | Intrinsic::FltDiv(_)
            | Intrinsic::FltFma(_)
            | Intrinsic::FltRem
            | Intrinsic::FltEql
            | Intrinsic::FltNeq
            | Intrinsic::FltLt
            | Intrinsic::FltLe
            | Intrinsic::FltMin
            | Intrinsic::FltMax
            | Intrinsic::FltNeg
            | Intrinsic::FltAbs
            | Intrinsic::FltSqrt(_)
            | Intrinsic::FltRoundIntegral(_)
            | Intrinsic::FltCopysign
            | Intrinsic::FltToNat
            | Intrinsic::FltToLeBytes
            | Intrinsic::FltOfLeBytes
            | Intrinsic::FltToInt
            | Intrinsic::FltMantissa
            | Intrinsic::FltExponent
            | Intrinsic::BytesLen
            | Intrinsic::BytesEql
            | Intrinsic::BytesGet
            | Intrinsic::BytesSlice
            | Intrinsic::BytesRest
            | Intrinsic::BytesAppend
            | Intrinsic::BytesConcat(_)
            | Intrinsic::BytesReplicate
            | Intrinsic::BytesAnd
            | Intrinsic::BytesOr
            | Intrinsic::BytesXor
            | Intrinsic::BytesChunk(_)
            | Intrinsic::WindowExtent => Handling::Use,
        }
    }
}
