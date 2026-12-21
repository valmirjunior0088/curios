//! The CPS operation each erased operation names.
//!
//! A total table, one arm per [`curios_anf::Operation`], plus the three small families the sequence operations fan out into by grain. Nothing here reduces or decides: this is what each erased operation is below, kept apart from the explicator so that adding an operation is an edit to a table rather than to a walk.

/// How a scalar [`curios_anf::Operation`] is explicated: the intrinsic of its name over its operands, or one of the `Byte` conversions, which a `Byte` held as a `Nat` below 256 makes no call of their own.
pub enum ScalarExplication {
    Intrinsic(curios_cps::Intrinsic),
    /// The operand stands for the result: a `Byte` is already the `Nat` it converts to.
    Operand,
    /// The operand's low eight bits: a `Nat` taken to the `Byte` it wraps to.
    LowByte,
}

/// How a [`curios_anf::SequenceOp`] is explicated: an intrinsic over its operands, or a list value holding them.
pub enum SequenceExplication {
    Intrinsic(curios_cps::Intrinsic),
    List,
}

/// How a scalar [`curios_anf::Operation`] is explicated, the CPS intrinsic of its name where it has one. `Bool` operations run on the `0`/`1` `Nat` carrier, the conjunction and the disjunction under operations of their own, which a first operand can decide (`curios_cps::Intrinsic::decided_by_first`).
pub fn operation_explication(operation: curios_anf::Operation) -> ScalarExplication {
    match operation {
        curios_anf::Operation::BoolAnd => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::BoolAnd)
        }
        curios_anf::Operation::BoolOr => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::BoolOr)
        }
        curios_anf::Operation::BoolXor => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatXor)
        }
        curios_anf::Operation::BoolEql => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatEql)
        }
        curios_anf::Operation::NatEql => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatEql)
        }
        curios_anf::Operation::NatAdd => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatAdd)
        }
        curios_anf::Operation::NatSub => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatSub)
        }
        curios_anf::Operation::NatMul => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatMul)
        }
        curios_anf::Operation::NatLt => ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatLt),
        curios_anf::Operation::NatDiv => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatDiv)
        }
        curios_anf::Operation::NatRem => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatRem)
        }
        curios_anf::Operation::NatLe => ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatLe),
        curios_anf::Operation::NatAnd => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatAnd)
        }
        curios_anf::Operation::NatOr => ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatOr),
        curios_anf::Operation::NatXor => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatXor)
        }
        curios_anf::Operation::NatShl => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatShl)
        }
        curios_anf::Operation::NatPow => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatPow)
        }
        curios_anf::Operation::NatShr => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatShr)
        }
        curios_anf::Operation::IntEql => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntEql)
        }
        curios_anf::Operation::IntAdd => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntAdd)
        }
        curios_anf::Operation::IntSub => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntSub)
        }
        curios_anf::Operation::IntMul => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntMul)
        }
        curios_anf::Operation::IntDiv => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntDiv)
        }
        curios_anf::Operation::IntRem => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntRem)
        }
        curios_anf::Operation::IntLe => ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntLe),
        curios_anf::Operation::IntAnd => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntAnd)
        }
        curios_anf::Operation::IntOr => ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntOr),
        curios_anf::Operation::IntXor => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntXor)
        }
        curios_anf::Operation::IntShl => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntShl)
        }
        curios_anf::Operation::IntShr => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntShr)
        }
        curios_anf::Operation::FltAdd(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltAdd(rounding))
        }
        curios_anf::Operation::FltSub(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltSub(rounding))
        }
        curios_anf::Operation::FltMul(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltMul(rounding))
        }
        curios_anf::Operation::FltDiv(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltDiv(rounding))
        }
        curios_anf::Operation::FltFma(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltFma(rounding))
        }
        curios_anf::Operation::FltRem => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltRem)
        }
        curios_anf::Operation::FltEql => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltEql)
        }
        curios_anf::Operation::FltLt => ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltLt),
        curios_anf::Operation::FltLe => ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltLe),
        curios_anf::Operation::FltMin => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltMin)
        }
        curios_anf::Operation::FltMax => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltMax)
        }
        curios_anf::Operation::FltCopysign => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltCopysign)
        }
        curios_anf::Operation::FltNeg => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltNeg)
        }
        curios_anf::Operation::FltAbs => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltAbs)
        }
        curios_anf::Operation::FltSqrt(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltSqrt(rounding))
        }
        curios_anf::Operation::FltRoundIntegral(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltRoundIntegral(rounding))
        }
        curios_anf::Operation::NatToInt => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatToInt)
        }
        curios_anf::Operation::IntAbs => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntAbs)
        }
        curios_anf::Operation::NatToFlt(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::NatToFlt(rounding))
        }
        curios_anf::Operation::IntToNat => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntToNat)
        }
        curios_anf::Operation::IntToFlt(rounding) => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::IntToFlt(rounding))
        }
        curios_anf::Operation::FltToNat => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltToNat)
        }
        curios_anf::Operation::FltToInt => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltToInt)
        }
        curios_anf::Operation::FltMantissa => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltMantissa)
        }
        curios_anf::Operation::FltExponent => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltExponent)
        }
        curios_anf::Operation::FltToLeBytes => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltToLeBytes)
        }
        curios_anf::Operation::FltOfLeBytes => {
            ScalarExplication::Intrinsic(curios_cps::Intrinsic::FltOfLeBytes)
        }
        curios_anf::Operation::ByteToNat => ScalarExplication::Operand,
        curios_anf::Operation::NatToByte => ScalarExplication::LowByte,
    }
}

/// How a [`curios_anf::SequenceOp`] is explicated, threading the operand count into the variadic concatenations.
pub fn sequence_explication(
    operation: curios_anf::SequenceOp,
    arity: usize,
) -> SequenceExplication {
    match operation {
        curios_anf::SequenceOp::BytesLen => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesLen)
        }
        curios_anf::SequenceOp::BytesEql => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesEql)
        }
        curios_anf::SequenceOp::BytesGet => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesGet)
        }
        curios_anf::SequenceOp::BytesSlice => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesSlice)
        }
        curios_anf::SequenceOp::BytesAppend => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesAppend)
        }
        curios_anf::SequenceOp::BytesConcat => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesConcat(arity))
        }
        curios_anf::SequenceOp::BytesReplicate => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesReplicate)
        }
        curios_anf::SequenceOp::BytesAnd => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesAnd)
        }
        curios_anf::SequenceOp::BytesOr => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesOr)
        }
        curios_anf::SequenceOp::BytesXor => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::BytesXor)
        }
        curios_anf::SequenceOp::ListLen => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::ListLen)
        }
        curios_anf::SequenceOp::ListGet => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::ListGet)
        }
        curios_anf::SequenceOp::ListSlice => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::ListSlice)
        }
        curios_anf::SequenceOp::ListSet => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::ListSet)
        }
        curios_anf::SequenceOp::ListAppend => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::ListAppend)
        }
        curios_anf::SequenceOp::ListConcat => {
            SequenceExplication::Intrinsic(curios_cps::Intrinsic::ListConcat(arity))
        }
        curios_anf::SequenceOp::ListBuild => SequenceExplication::List,
    }
}

pub fn cell_op(operation: curios_anf::CellOperation) -> curios_cps::CellOp {
    match operation {
        curios_anf::CellOperation::New => curios_cps::CellOp::Reserve,
        curios_anf::CellOperation::Poll { .. } => curios_cps::CellOp::Poll,
        curios_anf::CellOperation::Fill => curios_cps::CellOp::Fill,
    }
}

pub fn box_op(operation: curios_anf::BoxOperation) -> curios_cps::BoxOp {
    match operation {
        curios_anf::BoxOperation::New => curios_cps::BoxOp::New,
        curios_anf::BoxOperation::Get => curios_cps::BoxOp::Get,
        curios_anf::BoxOperation::Set => curios_cps::BoxOp::Set,
    }
}

pub fn sequence_len_op(grain: curios_anf::SequenceGrain) -> curios_cps::Intrinsic {
    match grain {
        curios_anf::SequenceGrain::List => curios_cps::Intrinsic::ListLen,
        curios_anf::SequenceGrain::Bytes => curios_cps::Intrinsic::BytesLen,
    }
}

pub fn sequence_get_op(grain: curios_anf::SequenceGrain) -> curios_cps::Intrinsic {
    match grain {
        curios_anf::SequenceGrain::List => curios_cps::Intrinsic::ListGet,
        curios_anf::SequenceGrain::Bytes => curios_cps::Intrinsic::BytesGet,
    }
}

pub fn sequence_rest_op(grain: curios_anf::SequenceGrain) -> curios_cps::Intrinsic {
    match grain {
        curios_anf::SequenceGrain::List => curios_cps::Intrinsic::ListRest,
        curios_anf::SequenceGrain::Bytes => curios_cps::Intrinsic::BytesRest,
    }
}
