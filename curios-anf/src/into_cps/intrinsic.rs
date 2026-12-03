//! The CPS operation each erased operation names.
//!
//! A total table, one arm per [`Operation`], plus the three small families the sequence operations fan out into by grain. Nothing here reduces or decides: the erased roster and the CPS roster are two spellings of the same set, and this is the translation between them, kept apart from the lowering so that adding an operation is an edit to a table rather than to a walk.

use super::{BoxOperation, CellOperation, Operation, SequenceGrain, SequenceOp};

/// How a scalar [`Operation`] is lowered: the intrinsic of its name over its operands, or one of the `Byte` conversions, which a `Byte` held as a `Nat` below 256 makes no call of their own.
pub enum ScalarLowering {
    Intrinsic(curios_cps::Intrinsic),
    /// The operand stands for the result: a `Byte` is already the `Nat` it converts to.
    Operand,
    /// The operand's low eight bits: a `Nat` taken to the `Byte` it wraps to.
    LowByte,
}

/// How a [`SequenceOp`] is lowered: an intrinsic over its operands, or a list value holding them.
pub enum SequenceLowering {
    Intrinsic(curios_cps::Intrinsic),
    List,
}

/// How a scalar [`Operation`] is lowered, the CPS intrinsic of its name where it has one. `Bool` operations run on the `0`/`1` `Nat` carrier, the conjunction and the disjunction under operations of their own, which a first operand can decide (`curios_cps::Intrinsic::decided_by_first`), and `Byte` comparisons on the `Nat` carrier.
pub fn operation_lowering(operation: Operation) -> ScalarLowering {
    match operation {
        Operation::BoolAnd => ScalarLowering::Intrinsic(curios_cps::Intrinsic::BoolAnd),
        Operation::BoolOr => ScalarLowering::Intrinsic(curios_cps::Intrinsic::BoolOr),
        Operation::BoolXor => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatXor),
        Operation::BoolEql => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatEql),
        Operation::NatEql => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatEql),
        Operation::NatNeq => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatNeq),
        Operation::NatAdd => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatAdd),
        Operation::NatSub => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatSub),
        Operation::NatMul => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatMul),
        Operation::NatLt => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatLt),
        Operation::NatDiv => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatDiv),
        Operation::NatRem => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatRem),
        Operation::NatLe => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatLe),
        Operation::NatAnd => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatAnd),
        Operation::NatOr => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatOr),
        Operation::NatXor => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatXor),
        Operation::NatMin => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatMin),
        Operation::NatMax => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatMax),
        Operation::NatShl => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatShl),
        Operation::NatPow => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatPow),
        Operation::NatShr => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatShr),
        Operation::IntEql => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntEql),
        Operation::IntNeq => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntNeq),
        Operation::IntAdd => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntAdd),
        Operation::IntSub => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntSub),
        Operation::IntMul => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntMul),
        Operation::IntDiv => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntDiv),
        Operation::IntRem => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntRem),
        Operation::IntLt => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntLt),
        Operation::IntLe => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntLe),
        Operation::IntAnd => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntAnd),
        Operation::IntOr => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntOr),
        Operation::IntXor => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntXor),
        Operation::IntMin => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntMin),
        Operation::IntMax => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntMax),
        Operation::IntShl => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntShl),
        Operation::IntShr => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntShr),
        Operation::FltAdd(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltAdd(rounding))
        }
        Operation::FltSub(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltSub(rounding))
        }
        Operation::FltMul(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltMul(rounding))
        }
        Operation::FltDiv(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltDiv(rounding))
        }
        Operation::FltFma(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltFma(rounding))
        }
        Operation::FltRem => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltRem),
        Operation::FltEql => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltEql),
        Operation::FltLt => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltLt),
        Operation::FltLe => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltLe),
        Operation::FltMin => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltMin),
        Operation::FltMax => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltMax),
        Operation::FltCopysign => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltCopysign),
        Operation::FltNeg => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltNeg),
        Operation::FltAbs => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltAbs),
        Operation::FltSqrt(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltSqrt(rounding))
        }
        Operation::FltRoundIntegral(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltRoundIntegral(rounding))
        }
        Operation::NatToInt => ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatToInt),
        Operation::IntAbs => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntAbs),
        Operation::IntSign => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntSign),
        Operation::NatToFlt(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::NatToFlt(rounding))
        }
        Operation::IntToNat => ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntToNat),
        Operation::IntToFlt(rounding) => {
            ScalarLowering::Intrinsic(curios_cps::Intrinsic::IntToFlt(rounding))
        }
        Operation::FltToNat => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltToNat),
        Operation::FltToInt => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltToInt),
        Operation::FltMantissa => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltMantissa),
        Operation::FltExponent => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltExponent),
        Operation::FltToLeBytes => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltToLeBytes),
        Operation::FltOfLeBytes => ScalarLowering::Intrinsic(curios_cps::Intrinsic::FltOfLeBytes),
        Operation::ByteToNat => ScalarLowering::Operand,
        Operation::NatToByte => ScalarLowering::LowByte,
    }
}

/// How a [`SequenceOp`] is lowered, threading the operand count into the variadic concatenations.
pub fn sequence_lowering(operation: SequenceOp, arity: usize) -> SequenceLowering {
    match operation {
        SequenceOp::BytesLen => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesLen),
        SequenceOp::BytesEql => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesEql),
        SequenceOp::BytesGet => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesGet),
        SequenceOp::BytesSlice => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesSlice),
        SequenceOp::BytesAppend => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesAppend),
        SequenceOp::BytesConcat => {
            SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesConcat(arity))
        }
        SequenceOp::BytesReplicate => {
            SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesReplicate)
        }
        SequenceOp::BytesAnd => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesAnd),
        SequenceOp::BytesOr => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesOr),
        SequenceOp::BytesXor => SequenceLowering::Intrinsic(curios_cps::Intrinsic::BytesXor),
        SequenceOp::ListLen => SequenceLowering::Intrinsic(curios_cps::Intrinsic::ListLen),
        SequenceOp::ListGet => SequenceLowering::Intrinsic(curios_cps::Intrinsic::ListGet),
        SequenceOp::ListSlice => SequenceLowering::Intrinsic(curios_cps::Intrinsic::ListSlice),
        SequenceOp::ListSet => SequenceLowering::Intrinsic(curios_cps::Intrinsic::ListSet),
        SequenceOp::ListAppend => SequenceLowering::Intrinsic(curios_cps::Intrinsic::ListAppend),
        SequenceOp::ListConcat => {
            SequenceLowering::Intrinsic(curios_cps::Intrinsic::ListConcat(arity))
        }
        SequenceOp::ListBuild => SequenceLowering::List,
    }
}

pub fn cell_op(operation: CellOperation) -> curios_cps::CellOp {
    match operation {
        CellOperation::New => curios_cps::CellOp::Reserve,
        CellOperation::Poll { .. } => curios_cps::CellOp::Poll,
        CellOperation::Fill => curios_cps::CellOp::Fill,
    }
}

pub fn box_op(operation: BoxOperation) -> curios_cps::BoxOp {
    match operation {
        BoxOperation::New => curios_cps::BoxOp::New,
        BoxOperation::Get => curios_cps::BoxOp::Get,
        BoxOperation::Set => curios_cps::BoxOp::Set,
    }
}

pub fn sequence_len_op(grain: SequenceGrain) -> curios_cps::Intrinsic {
    match grain {
        SequenceGrain::List => curios_cps::Intrinsic::ListLen,
        SequenceGrain::Bytes => curios_cps::Intrinsic::BytesLen,
    }
}

pub fn sequence_get_op(grain: SequenceGrain) -> curios_cps::Intrinsic {
    match grain {
        SequenceGrain::List => curios_cps::Intrinsic::ListGet,
        SequenceGrain::Bytes => curios_cps::Intrinsic::BytesGet,
    }
}

pub fn sequence_rest_op(grain: SequenceGrain) -> curios_cps::Intrinsic {
    match grain {
        SequenceGrain::List => curios_cps::Intrinsic::ListRest,
        SequenceGrain::Bytes => curios_cps::Intrinsic::BytesRest,
    }
}
