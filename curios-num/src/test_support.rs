//! Scaffolding for tests of the float model: a value from the `f64` a test writes, the checks that hold the model to the host's `f64`, an operation at a time, the mantissa corners a sweep pairs with every exponent, and the exhaustive low-mantissa sweep, which the bench takes as a measurement (`low_mantissa_sweep`), being minutes on every core.
//!
//! Compiled for this crate's tests and behind the `test-support` feature, so no build that ships holds it.

use {
    crate::{
        Floating, Natural, Rounding,
        floating::{INFINITE_FIELD, MANTISSA_BITS, MANTISSA_MASK, SIGN_MASK, round},
    },
    std::{collections::BTreeSet, num::NonZero, thread},
};

/// The value an `f64`'s bit pattern is, every NaN the pattern it is: how a test hands the model a value it writes as the host does.
pub fn floating(value: f64) -> Floating {
    Floating::from_bits(value.to_bits())
}

/// Agreement is bit-for-bit on a non-NaN result and by NaN-ness on a NaN one: which NaN is the model's rule, not the host's, and the float tests' `a_nan_result_is_the_greatest_quieted_nan_operand_or_the_default` holds it.
///
/// `case` is a thunk rather than a `String` because the low-mantissa sweep calls this tens of billions of times: rendering the operands eagerly costs an allocation per comparison and dominates the arithmetic under test. An `assert!` format argument is evaluated only on failure, so the thunk is called only where it is read.
pub fn agrees(label: &str, case: impl Fn() -> String, expected: f64, actual: Floating) {
    match expected.is_nan() {
        true => assert!(
            actual.is_nan(),
            "{label} on {}: host answered a NaN, model answered {:#018x}",
            case(),
            actual.to_bits(),
        ),
        false => assert_eq!(
            actual.to_bits(),
            expected.to_bits(),
            "{label} on {}: host answered {expected:e}, model answered {:#018x}",
            case(),
            actual.to_bits(),
        ),
    }
}

/// Agreement bit for bit, NaNs included: for the operations IEEE makes bit operations, which the host performs the same way.
pub fn agrees_bitwise(label: &str, case: impl Fn() -> String, expected: f64, actual: Floating) {
    assert_eq!(
        actual.to_bits(),
        expected.to_bits(),
        "{label} on {}: host answered {:#018x}, model answered {:#018x}",
        case(),
        expected.to_bits(),
        actual.to_bits(),
    );
}

/// Every unary operation of the model at `value`, held to the host's.
pub fn check_unary(value: f64) {
    let case = || format!("{:#018x}", value.to_bits());
    let subject = floating(value);

    agrees_bitwise("neg", case, -value, -subject);
    agrees_bitwise("abs", case, value.abs(), subject.abs());
    agrees(
        "sqrt",
        case,
        value.sqrt(),
        subject.sqrt(Rounding::TiesToEven),
    );
    agrees(
        "floor",
        case,
        value.floor(),
        subject.round_integral(Rounding::TowardNegative),
    );
    agrees(
        "ceil",
        case,
        value.ceil(),
        subject.round_integral(Rounding::TowardPositive),
    );
    agrees(
        "trunc",
        case,
        value.trunc(),
        subject.round_integral(Rounding::TowardZero),
    );
    agrees(
        "nearest",
        case,
        value.round_ties_even(),
        subject.round_integral(Rounding::TiesToEven),
    );
    agrees(
        "round",
        case,
        value.round(),
        subject.round_integral(Rounding::TiesToAway),
    );
}

/// The mantissa patterns the corner sweeps pair with every exponent: the ends, the low bits rounding reads, the carry boundary, and two alternating fills.
pub const MANTISSA_CORNERS: [u64; 14] = [
    0,
    1,
    2,
    3,
    0x5555_5555_5555 & MANTISSA_MASK,
    0xaaaa_aaaa_aaaa & MANTISSA_MASK,
    1 << 26,
    (1 << 26) - 1,
    1 << 51,
    (1 << 51) - 1,
    MANTISSA_MASK - 2,
    MANTISSA_MASK - 1,
    MANTISSA_MASK,
    0x000f_0f0f_0f0f_0f0f,
];

/// Every unary operation at every exponent field, over all 2¹⁶ low mantissa bits at each, under each high part [`MANTISSA_CORNERS`] holds, of either sign, split across the machine's threads: how many values the model was held to the host's at. A value the two answer apart panics, naming it.
///
/// The low bits are where rounding is decided — the guard, the sticky residue and the tie — so taking them whole at every exponent is the strongest completeness claim available once 2⁶⁴ is off the table.
pub fn sweep_low_mantissas() -> u64 {
    let threads = thread::available_parallelism().map_or(1, NonZero::get);
    let fields = INFINITE_FIELD as u64 + 1;
    let span = fields.div_ceil(threads as u64);
    // Corners apart in their low bits alone share a high part, which is swept once.
    let highs = MANTISSA_CORNERS
        .into_iter()
        .map(|corner| corner & !0xffff)
        .collect::<BTreeSet<_>>();
    let highs = &highs;

    thread::scope(|scope| {
        for thread in 0..threads as u64 {
            let start = thread * span;
            let end = (start + span).min(fields);

            scope.spawn(move || {
                for field in start..end {
                    for high in highs {
                        for low in 0..=0xffffu64 {
                            let bits = (field << MANTISSA_BITS) | high | low;

                            check_unary(f64::from_bits(bits));
                            check_unary(f64::from_bits(bits | SIGN_MASK));
                        }
                    }
                }
            });
        }
    });

    fields * highs.len() as u64 * (1 << 16) * 2
}

/// `magnitude · 2^exponent`, negated when `negative`, rounded once under `rounding`: the model's own rounding, over a value given exactly rather than as operands. `/std/Flt/exact/round` is its Curios twin at ties to even. An exact zero keeps the sign it is given.
pub fn of_dyadic(
    negative: bool,
    magnitude: &Natural,
    exponent: i32,
    rounding: Rounding,
) -> Floating {
    round(negative, magnitude, exponent, false, rounding)
}
