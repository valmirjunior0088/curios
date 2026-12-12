//! What a fold holds of a stuck `Flt` operation: the byte round trip, held to `curios_num::Floating` over bit patterns, and of every other operation the node it was written as.

use {
    crate::reduce::intrinsic::test_support::*,
    crate::*,
    curios_num::{Floating, Rounding},
};

/// Both zeros, both infinities, a subnormal, three ordinary values with fractions, the greatest finite value, and a quiet and a signaling NaN with a payload of each sign.
const PATTERNS: [u64; 12] = [
    0x0000_0000_0000_0000,
    0x8000_0000_0000_0000,
    0x7FF0_0000_0000_0000,
    0xFFF0_0000_0000_0000,
    0x0000_0000_0000_0001,
    0x3FE0_0000_0000_0000,
    0xBFF8_0000_0000_0000,
    0x4004_0000_0000_0000,
    0x7FEF_FFFF_FFFF_FFFF,
    0x7FF8_0000_0000_0001,
    0xFFF8_0000_0000_0123,
    0xFFF4_0000_0000_0000,
];

fn flt(bits: u64) -> Term {
    Term::intrinsic(Intrinsic::Flt(Floating::from_bits(bits)))
}

// Encoding what a decoding read is the run it was handed, as decoding what an encoding wrote is the float: every pattern is a value and no NaN is canonicalized, so the two conversions undo each other from both sides, on a symbol as on every pattern.
#[test]
fn the_byte_round_trip_reduces_from_both_sides() {
    let (run, float) = (sym(0, "b"), sym(1, "f"));
    let decoded = |bytes: Term| {
        Term::intrinsic(Intrinsic::FltOfLeBytes {
            bytes,
            eight_bytes: qed(),
        })
    };
    let encoded = |float: Term| Term::intrinsic(Intrinsic::FltToLeBytes(float));

    assert_eq!(fold(encoded(decoded(run.clone()))), run);
    assert_eq!(fold(decoded(encoded(float.clone()))), float);
    for bits in PATTERNS {
        let bytes = run_bytes(&bits.to_le_bytes());
        assert_eq!(fold(encoded(decoded(bytes.clone()))), bytes);
        assert_eq!(fold(decoded(encoded(flt(bits)))), flt(bits));
    }
}

// A stuck operation is the node it was written as, whatever the model fixes of it at every pattern: a difference is no sum of a negation, a rounding of a rounding to an integral value keeps both, and a composition of sign operations keeps each, a literal operand among them. The model computes over patterns and states no equation a fold could take a step by.
#[test]
fn a_stuck_operation_stands_as_it_was_written() {
    let (a, b) = (sym(0, "a"), sym(1, "b"));
    let neg = |operand: Term| Term::intrinsic(Intrinsic::FltNeg(operand));
    let abs = |operand: Term| Term::intrinsic(Intrinsic::FltAbs(operand));
    let copysign =
        |magnitude: Term, sign: Term| Term::intrinsic(Intrinsic::FltCopysign(magnitude, sign));
    let rounded = |rounding: Rounding, operand: Term| {
        Term::intrinsic(Intrinsic::FltRoundIntegral(rounding, operand))
    };
    let one = flt(0x3FF0_0000_0000_0000);

    for stuck in [
        Term::intrinsic(Intrinsic::FltSub(
            Rounding::TiesToEven,
            a.clone(),
            b.clone(),
        )),
        rounded(
            Rounding::TowardZero,
            rounded(Rounding::TowardPositive, a.clone()),
        ),
        neg(neg(a.clone())),
        abs(neg(a.clone())),
        neg(copysign(a.clone(), b.clone())),
        copysign(copysign(a.clone(), b.clone()), a.clone()),
        copysign(a.clone(), a.clone()),
        copysign(a.clone(), one),
    ] {
        assert_eq!(fold(stuck.clone()), stuck);
    }
}
