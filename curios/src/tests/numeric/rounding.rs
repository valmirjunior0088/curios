//! Every operation that rounds, executed against the model: Wasm's own instructions, the emitted conversion of a large number and `/std`'s own rounding, held to `curios_num::Floating` bit for bit.
//!
//! And the operations put to both checkers over a smaller grid, each answer the model's by every way it is come to.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_num::{Floating, Integer, Natural, Whole, test_support::*},
};

/// The operand grid: both zeros and both infinities, the subnormal ends, the normal ends and the top power of two, odd and even significands and a value a step below one, halfway integers for the ties, a thirds and a tenth whose products and quotients are inexact, extremes whose products overflow and underflow, and two quiet NaNs with payloads of either sign.
const OPERANDS: [u64; 27] = [
    0x0000_0000_0000_0000,
    0x8000_0000_0000_0000,
    0x3ff0_0000_0000_0000,
    0xbff0_0000_0000_0000,
    0x3fb9_9999_9999_999a,
    0xbfb9_9999_9999_999a,
    0x4008_0000_0000_0000,
    0x3fd5_5555_5555_5555,
    0x0000_0000_0000_0001,
    0x8000_0000_0000_0001,
    0x0010_0000_0000_0000,
    0x000f_ffff_ffff_ffff,
    0x7fef_ffff_ffff_ffff,
    0xffef_ffff_ffff_ffff,
    0x7fe0_0000_0000_0000,
    0x4340_0000_0000_0000,
    0x3ff0_0000_0000_0001,
    0x3fef_ffff_ffff_ffff,
    0x3ff8_0000_0000_0000,
    0x4004_0000_0000_0000,
    0x401c_0000_0000_0000,
    0x7e37_e43c_8800_759c,
    0x01a5_6e1f_c2f8_f359,
    0x7ff0_0000_0000_0000,
    0xfff0_0000_0000_0000,
    0x7ff8_0000_0000_0001,
    0xfff8_0000_0000_0012,
];

/// Naturals whose conversion rounds: past `2^53` at a tie and either side of one, past 64 bits where the conversion runs through a boxed magnitude, past the largest finite float within 32 limbs, and at 33 and 34 limbs, whose bits the conversion does not count.
const NATURALS: [&str; 9] = [
    "9007199254740993",
    "9007199254740995",
    "18446744073709551617",
    "36893488147419103231",
    "340282366920938463463374607431768211457",
    "12345678901234567890123456789",
    "179769313486231580793728971405303415079934132710037826936173778980444968292764750946649017977587207096330286416692887910946555547851940402630657488671505820681908902000708383676273854845817711531764475730270069855571366959622842914819860834936475292719074168444365510704342711559699508093042880177904174497792",
    "179769313486231590772930519078902473361797697894230657273430081157732675805500963132708477322407536021120113879871393357658789768814416622492847430639474124377767893424865485276302219601246094119453082952085005768838150682342462881473913110540827237163350510684586298239947245938479716304835356329624224137216",
    "772103322247736428651791941524190166662432288223808740069966728315087660095197093551484618001698015194652854401843307157096133183997320086925557708514169730840749451738610692460887556999562135090788908685580234789131193097780962748024381086918485856402626253175196722230275782071039209488625822100242638638716536487937",
];

/// `a` rounded to the whole number nearest it, a tie away from zero: the host's `round`, and a quiet NaN as it is. `/std` defines it over `trunc`, so the model has no operation to hold it to.
fn rounded_away(a: Floating) -> Floating {
    match a.is_nan() {
        true => a,
        false => floating(f64::from(a).round()),
    }
}

fn expected() -> Vec<u8> {
    let operands = OPERANDS.map(Floating::from_bits);
    let mut out = Vec::new();
    let mut push = |f: Floating| out.extend_from_slice(&f.to_bits().to_le_bytes());

    for &a in &operands {
        for &b in &operands {
            push(a + b);
            push(a - b);
            push(a * b);
            push(a / b);
        }
    }
    for &a in &operands {
        push(a.sqrt());
        push(a.round_integral(Whole::Nearest));
        push(a.round_integral(Whole::Floor));
        push(a.round_integral(Whole::Ceil));
        push(a.round_integral(Whole::Trunc));
        push(rounded_away(a));
    }
    for n in NATURALS {
        let natural = Natural::parse_bytes(n.as_bytes(), 10).expect("a numeral");
        push(Floating::of_natural(&natural));
        push(Floating::of_integer(&-Integer::from(natural)));
    }

    out
}

/// Every operation that rounds, over runtime operands, against the model. The operands are scaled by a runtime `1.0`, which is exact and keeps a quiet NaN, so the whole grid runs in the emitted code rather than folding; the conversions add a runtime zero for the same reason, one of them through the boxed magnitude.
#[test]
fn every_operation_that_rounds_executes_as_the_model_rounds() {
    let spell = |bits: u64| {
        let bytes = bits
            .to_le_bytes()
            .iter()
            .map(|byte| format!("0x{byte:02X}"))
            .collect::<Vec<_>>()
            .join(", ");
        format!("Flt/of_le_bytes(0x[{bytes}])")
    };
    let operands = OPERANDS.map(spell).join(",\n            ");
    let naturals = NATURALS.join(",\n            ");
    let source = fill!(
        r#"
        use /std/{Nat, Int, Flt, Bytes, List, Io, Proc}
        def entry() -> /std/Io({}) =>
            let one = Flt/of_nat(List/length(Proc/args()!) + 3) / +3.0;
            let zero = List/length(Proc/args()!);
            let operands = List/map([
                ${operands},
            ], (v) => v * one);
            let naturals: List(Nat) = List/map([
                ${naturals},
            ], (n) => n + zero);
            let pairs = List/concat_map(operands, (a) => List/concat_map(operands, (b) => [
                Flt/add(a, b),
                Flt/sub(a, b),
                Flt/mul(a, b),
                Flt/div(a, b),
            ]));
            let unary = List/concat_map(operands, (a) => [
                Flt/sqrt(a),
                Flt/nearest(a),
                Flt/floor(a),
                Flt/ceil(a),
                Flt/trunc(a),
                Flt/round(a),
            ]);
            let conversions = List/concat_map(naturals, (n) => [
                Flt/of_nat(n),
                Flt/of_int(Int/sub(+0, Int/of_nat(n))),
            ]);
            let results = [..pairs, ..unary, ..conversions];
            let _ = Io/Try/run(Io/write(Proc/stdout, Bytes/join(List/map(results, Flt/to_le_bytes), 0x[])))!;
            Io/pure(());
        entry()
        "#,
        operands,
        naturals
    );

    let actual = run(&source);
    let expected = expected();
    let values = |bytes: &[u8]| {
        bytes
            .chunks(8)
            .map(|chunk| u64::from_le_bytes(chunk.try_into().expect("eight bytes")))
            .collect::<Vec<_>>()
    };
    let (actual, expected) = (values(&actual), values(&expected));

    assert_eq!(actual.len(), expected.len(), "one result per case");
    let mismatches = actual
        .iter()
        .zip(&expected)
        .enumerate()
        .filter(|(_, (a, e))| a != e)
        .map(|(index, (a, e))| format!("case {index}: executed {a:#018x}, model {e:#018x}"))
        .collect::<Vec<_>>();
    assert!(
        mismatches.is_empty(),
        "{} mismatches:\n{}",
        mismatches.len(),
        mismatches
            .iter()
            .take(40)
            .cloned()
            .collect::<Vec<_>>()
            .join("\n")
    );
}

/// Magnitudes for the exact rounding: small and odd, either side of the significand's width, a tie at it, and one past 64 bits.
const MAGNITUDES: [&str; 7] = [
    "1",
    "3",
    "9007199254740991",
    "9007199254740993",
    "18014398509481987",
    "36893488147419103233",
    "0",
];

/// Exponents from below the subnormal floor through the grid and the normal range to past the overflow threshold.
const EXPONENTS: [i32; 11] = [
    -1200, -1127, -1075, -1074, -1023, -60, 0, 60, 969, 971, 1000,
];

/// The Curios rounding every `/std` operation in the exact layer goes through, reached from a program as `Flt/try_of_hex_str` reads an exact value written in hex, executed against the model's single rounding, both signs, over the grid above. Each case's text gains a suffix the program reads at run time, so the reading and the rounding run in the emitted program rather than folding.
#[test]
fn the_exact_rounding_executes_as_the_model_rounds() {
    // In the model's order: magnitude, exponent, sign.
    let cases = MAGNITUDES
        .iter()
        .flat_map(|m| {
            let magnitude = m.parse::<u128>().expect("a magnitude within 128 bits");
            EXPONENTS.iter().flat_map(move |e| {
                [false, true].map(|negative| {
                    let sign = if negative { "-" } else { "" };
                    format!("\"{sign}0x{magnitude:X}p{e:+}\"")
                })
            })
        })
        .collect::<Vec<_>>()
        .join(", ");
    let source = fill!(
        r#"
        use /std/{Flt, Str, Bytes, List, Io, Option, Proc}
        def entry() -> /std/Io({}) =>
            let unread = Str/repeat("0", List/length(Proc/args()!));
            let cases: List(Str) = List/map([${cases}], (s) => Str/concat(s, unread));
            let results = List/map(cases, (s) => Option/unwrap_or(Flt/try_of_hex_str(s), +nan.0));
            let _ = Io/Try/run(Io/write(Proc/stdout, Bytes/join(List/map(results, Flt/to_le_bytes), 0x[])))!;
            Io/pure(());
        entry()
        "#,
        cases
    );

    let mut expected = Vec::new();
    for m in MAGNITUDES {
        let magnitude = Natural::parse_bytes(m.as_bytes(), 10).expect("a numeral");
        for e in EXPONENTS {
            for negative in [false, true] {
                let value = of_dyadic(negative, &magnitude, e);
                expected.push(value.to_bits());
            }
        }
    }

    let actual = run(&source)
        .chunks(8)
        .map(|chunk| u64::from_le_bytes(chunk.try_into().expect("eight bytes")))
        .collect::<Vec<_>>();

    assert_eq!(actual.len(), expected.len(), "one result per case");
    for (index, (a, e)) in actual.iter().zip(&expected).enumerate() {
        assert_eq!(a, e, "case {index}: executed {a:#018x}, model {e:#018x}");
    }
}

/// Every operation that rounds answers one way however its answer is come to, the checkers' evaluation among them, over fewer operands than the grid above runs: both zeros, a tenth and three, whose results are inexact, the least subnormal and the least normal number, a step above one, the largest number of either sign, an infinity and a signaling NaN; and for an operation of one float, the halves either side of nought, the largest number below a half, and the last halves a float holds.
#[test]
fn every_operation_that_rounds_answers_alike_evaluated_and_run() {
    fn pattern(f: Floating) -> Integer {
        Integer::from(f.to_bits())
    }
    let pairs = [
        0x0000_0000_0000_0000,
        0x8000_0000_0000_0000,
        0x3fb9_9999_9999_999a,
        0xc008_0000_0000_0000,
        0x0000_0000_0000_0001,
        0x0010_0000_0000_0000,
        0x3ff0_0000_0000_0001,
        0x7fef_ffff_ffff_ffff,
        0xffef_ffff_ffff_ffff,
        0x7ff0_0000_0000_0000,
        0x7ff0_0000_0000_0001,
    ]
    .map(Floating::from_bits);
    let halves = [
        0.5,
        -0.5,
        1.5,
        -1.5,
        2.5,
        -2.5,
        0.5f64.next_down(),
        -0.0,
        -1.0,
        2f64.powi(51) + 0.5,
        2f64.powi(51) + 1.5,
        2f64.powi(52) + 1.0,
        f64::MAX,
        f64::from_bits(1),
        f64::NEG_INFINITY,
        f64::NAN,
    ]
    .map(floating);

    // An operation of one float reads nothing of the second operand, which is one nought.
    answer_alike(&[
        grid(
            "flt_rounded",
            &pairs,
            &pairs,
            &[
                (
                    |x, y| format!("Int/of_nat(bits(Flt/add({x}, {y})))"),
                    |x, y| pattern(*x + *y),
                ),
                (
                    |x, y| format!("Int/of_nat(bits(Flt/sub({x}, {y})))"),
                    |x, y| pattern(*x - *y),
                ),
                (
                    |x, y| format!("Int/of_nat(bits(Flt/mul({x}, {y})))"),
                    |x, y| pattern(*x * *y),
                ),
                (
                    |x, y| format!("Int/of_nat(bits(Flt/div({x}, {y})))"),
                    |x, y| pattern(*x / *y),
                ),
            ],
        ),
        grid(
            "flt_whole",
            &halves,
            &[Natural::zero()],
            &[
                (
                    |x, _| format!("Int/of_nat(bits(Flt/sqrt({x})))"),
                    |x, _| pattern(x.sqrt()),
                ),
                (
                    |x, _| format!("Int/of_nat(bits(Flt/nearest({x})))"),
                    |x, _| pattern(x.round_integral(Whole::Nearest)),
                ),
                (
                    |x, _| format!("Int/of_nat(bits(Flt/floor({x})))"),
                    |x, _| pattern(x.round_integral(Whole::Floor)),
                ),
                (
                    |x, _| format!("Int/of_nat(bits(Flt/ceil({x})))"),
                    |x, _| pattern(x.round_integral(Whole::Ceil)),
                ),
                (
                    |x, _| format!("Int/of_nat(bits(Flt/trunc({x})))"),
                    |x, _| pattern(x.round_integral(Whole::Trunc)),
                ),
                (
                    |x, _| format!("Int/of_nat(bits(Flt/round({x})))"),
                    |x, _| pattern(rounded_away(*x)),
                ),
            ],
        ),
    ]);
}
