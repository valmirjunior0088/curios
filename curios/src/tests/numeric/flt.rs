//! The `Flt` codec against Rust's own encoding: the little-endian round trip byte-for-byte, and the decimal round trip over runtime-tainted values so the pair runs in emitted Wasm rather than folding; and the literals of the values no decimal spells. The narrowings that answer partiality with an `Option` are `/std/Flt`'s own tests'.
//!
//! And the operations [`rounding`](super::rounding) does not hold: the remainder, the least and the greatest, the sign operations, the comparisons and the truncations to a number.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_num::{Floating, Integer, Natural, test_support::*},
};

/// The codec round-trips at runtime: `to_str` prints the shortest decimal that reads back as its input, and `try_of_str` reads it back exactly. Every value is scaled by a runtime-tainted `1.0` so the whole pair runs in emitted Wasm rather than folding at compile time; a closed program would only exercise the partial evaluator.
#[test]
fn codec_round_trips_on_runtime_values() {
    let source = r#"
        use /std/{Str, Nat, Flt, Bytes, Option, List, Bool, Io}
        def entry() -> /std/Io({}) =>
            let one = Flt/of_nat(List/length(/std/Proc/args()!) + 3) / +3.0;
            let check(x : Flt) -> Str =>
                let back = Option/unwrap_or(Flt/try_of_str(Flt/to_str(x)), +nan.0);
                match Bytes/eql(Flt/to_le_bytes(back), Flt/to_le_bytes(x))
                | true => "ok"
                | false => Str/concat(Flt/to_str(x), Str/concat(" -> ", Flt/to_str(back)))
                end;
            let values = [
                +1.7976931348623157e308, +2.2250738585072014e-308, +5.0e-324, +1.0e-320, +0.1,
                +123456.789012345, +1.2345678901234567e-5, +9.999999999999998e9,
                +9007199254740992.0, +0.30000000000000004, +7.1551326123456785e37,
                +7.141006123456789e-33, +7.734096123456789e-28, +1.7387574123456789e-25,
                +2.718281828459045, -0.0, +0.0, -1.5e-310,
            ];
            /std/print(Str/join(List/map(values, (x) => check(x * one)), "|"));
        entry()
        "#;
    let expected = std::iter::repeat_n("ok", 18).collect::<Vec<_>>().join("|");
    assert_eq!(run(source), expected.into_bytes());
}

#[test]
fn flt_to_le_bytes_prints_raw_bytes() {
    let source = r#"
        def entry() -> /std/Io({}) =>
            let _ = /std/Io/Try/run(/std/Io/write(/std/Proc/stdout, /std/Flt/to_le_bytes(+1.5)))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), 1.5f64.to_le_bytes());
}

#[test]
fn flt_of_le_bytes_roundtrips_raw_bytes() {
    // Full-pipeline inverse of `to_le_bytes`: assemble the float back from its eight little-endian bytes, then re-serialize. The program is closed, so this also exercises the type-level and optimizer folds of `of_le_bytes`.
    let source = r#"
        def entry() -> /std/Io({}) =>
            let _ = /std/Io/Try/run(/std/Io/write(/std/Proc/stdout, /std/Flt/to_le_bytes(/std/Flt/of_le_bytes(/std/Flt/to_le_bytes(+1.5)))))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), 1.5f64.to_le_bytes());
}

/// Each non-finite literal is the value `Flt`'s arithmetic computes for it: `Eq/refl()` proves each equation by conversion alone — the default NaN is what an invalid operation with no NaN operand answers, and `-nan.0` is it with its sign flipped, the bit that keeps the two apart. And a NaN literal is a NaN at run time: it equals nothing, itself included.
#[test]
fn the_non_finite_literals_are_the_values_flt_computes() {
    let source = r#"
        use /std/{Flt, Eq}
        def _inf: Eq()(+inf.0, Flt/div(+1.0, +0.0)) = Eq/refl();
        def _neg_inf: Eq()(-inf.0, Flt/div(-1.0, +0.0)) = Eq/refl();
        def _nan: Eq()(+nan.0, Flt/div(+0.0, +0.0)) = Eq/refl();
        def _neg_nan: Eq()(-nan.0, Flt/neg(+nan.0)) = Eq/refl();
        /std/print(match Flt/eql(+nan.0, +nan.0) | true => "equal" | false => "unequal" end)
        "#;

    assert_eq!(run(source), b"unequal");
}

/// `Flt`'s six operators are IEEE's comparisons: a NaN is unequal to everything and ordered at nothing, on either side and against itself, and the two zeros are `==` and neither is below the other. That is no equality and no order, so a struct holding a float derives its `==` and not its laws, for want of `Eql/Lawful(Flt)`, and a sort of floats, or a comparison of two lists of them, is refused for want of `Ord(Flt)`.
#[test]
fn floats_compare_as_ieee_with_no_laws_and_no_order() {
    let program = |last: &str| {
        fill!(
            r#"
            use /std/{Flt, Bool, Str, List, print}
            use /std/ops/{Eql}
            struct Reading: pub Type { at: Flt }
            satisfy Eql(Reading) { .. }
            def all(a: Flt, b: Flt) -> Str =>
                Str/join([
                    Bool/to_str(a == b),
                    Bool/to_str(a != b),
                    Bool/to_str(a < b),
                    Bool/to_str(a <= b),
                    Bool/to_str(a > b),
                    Bool/to_str(a >= b),
                ], " ");
            ${last}
            "#,
            last
        )
    };

    assert_eq!(
        run(&program(
            r#"print(Str/join([
                all(+nan.0, 1.0),
                all(1.0, +nan.0),
                all(+nan.0, +nan.0),
                all(+0.0, -0.0),
                all(1.0, 2.0),
                Bool/to_str(Reading { at = -0.0 } == Reading { at = +0.0 }),
                Bool/to_str(Reading { at = +nan.0 } == Reading { at = +nan.0 }),
            ], ", "))"#
        )),
        b"false true false false false false, false true false false false false, false true false false false false, true false false true false true, false true true true false false, true, false"
    );
    for (last, wanted) in [
        (
            "satisfy Eql/Lawful(Reading) { .. }\nprint(\"\")",
            "wanted: `Eql/Lawful(Flt)`",
        ),
        (
            "print(Str/join(List/map(List/sort([2.0, 1.0]), Flt/to_str), \" \"))",
            "wanted: `/std/ops/Ord(Flt)`",
        ),
        (
            "print(Bool/to_str([1.0] < [2.0]))",
            "wanted: `/std/ops/Ord(Flt)`",
        ),
    ] {
        let report = error(&program(last));
        assert!(report.contains(wanted), "{last}\n{report}");
    }
}

/// The remainder, the least, the greatest, a sign copied and the comparisons answer one way however their answer is come to, a float being its pattern. The operands are both zeros and both infinities, a subnormal at either end, the least normal number, the two largest powers a remainder doubles its divisor toward, and a NaN of each kind at either sign.
#[test]
fn every_operation_of_two_floats_that_rounds_nothing_answers_alike_evaluated_and_run() {
    fn pattern(f: Floating) -> Integer {
        Integer::from(f.to_bits())
    }
    fn bit(holds: bool) -> Integer {
        Integer::from(u32::from(holds))
    }
    let operands = [
        0x0000_0000_0000_0000,
        0x8000_0000_0000_0000,
        0x3ff0_0000_0000_0000,
        0xc008_0000_0000_0000,
        0x3fb9_9999_9999_999a,
        0x0000_0000_0000_0001,
        0x800f_ffff_ffff_ffff,
        0x0010_0000_0000_0000,
        0x7fef_ffff_ffff_ffff,
        0x7fe0_0000_0000_0000,
        0x7ff0_0000_0000_0000,
        0xfff0_0000_0000_0000,
        0x7ff0_0000_0000_0001,
        0xfff8_0000_0000_0012,
    ]
    .map(Floating::from_bits);

    answer_alike(&[grid(
        "flt",
        &operands,
        &operands,
        &[
            (
                |x, y| format!("Int/of_nat(bits(Flt/rem({x}, {y})))"),
                |x, y| pattern(*x % *y),
            ),
            (
                |x, y| format!("Int/of_nat(bits(Flt/min({x}, {y})))"),
                |x, y| pattern(Floating::min(*x, *y)),
            ),
            (
                |x, y| format!("Int/of_nat(bits(Flt/max({x}, {y})))"),
                |x, y| pattern(Floating::max(*x, *y)),
            ),
            (
                |x, y| format!("Int/of_nat(bits(Flt/copysign({x}, {y})))"),
                |x, y| pattern(x.copysign(*y)),
            ),
            (
                |x, y| format!("bit(Flt/eql({x}, {y}))"),
                |x, y| bit(x.eql(*y)),
            ),
            (
                |x, y| format!("bit(Flt/lt({x}, {y}))"),
                |x, y| bit(Floating::lt(*x, *y)),
            ),
            (
                |x, y| format!("bit(Flt/le({x}, {y}))"),
                |x, y| bit(Floating::le(*x, *y)),
            ),
            (
                |x, y| format!("bit(Flt/gt({x}, {y}))"),
                |x, y| bit(Floating::lt(*y, *x)),
            ),
            (
                |x, y| format!("bit(Flt/ge({x}, {y}))"),
                |x, y| bit(Floating::le(*y, *x)),
            ),
        ],
    )]);
}

/// A float truncated to a number answers one way however its answer is come to, its negation and its magnitude beside it: at a half either side of nought, each side of the i31 with the part a truncation drops, and at each power of two a word ends at, with the float before it.
#[test]
fn a_float_truncated_at_a_power_of_two_answers_alike_evaluated_and_run() {
    /// What stands for a float that is no such number, which no operand here truncates to.
    const NO_NUMBER: u32 = 7777;
    let power = |bits: i32| 2f64.powi(bits);
    let operands = [
        0.5,
        -0.5,
        -0.0,
        1f64.next_down(),
        power(30) - 1.0,
        power(30) - 0.5,
        power(30),
        -power(30),
        -power(30) - 0.5,
        -power(30) - 1.0,
        -power(30) - 1.5,
        power(31),
        power(32) - 0.5,
        power(32),
        power(63).next_down(),
        power(63),
        -power(63),
        -power(63).next_up(),
        power(64).next_down(),
        power(64),
        1e22,
        f64::MAX,
        f64::from_bits(1),
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NAN,
    ]
    .map(floating);

    // An operation of one float reads nothing of the second operand, which is one nought.
    answer_alike(&[grid(
        "flt_truncated",
        &operands,
        &[Natural::zero()],
        &[
            (
                |x, _| format!("Option/unwrap_or(Flt/try_to_int({x}), +{NO_NUMBER})"),
                |x, _| x.to_integer().unwrap_or(Integer::from(NO_NUMBER)),
            ),
            (
                |x, _| format!("Int/of_nat(Option/unwrap_or(Flt/try_to_nat({x}), {NO_NUMBER}))"),
                |x, _| {
                    x.to_natural()
                        .map_or(Integer::from(NO_NUMBER), Integer::from)
                },
            ),
            (
                |x, _| format!("Int/of_nat(bits(Flt/neg({x})))"),
                |x, _| Integer::from((-*x).to_bits()),
            ),
            (
                |x, _| format!("Int/of_nat(bits(Flt/abs({x})))"),
                |x, _| Integer::from(x.abs().to_bits()),
            ),
        ],
    )]);
}
