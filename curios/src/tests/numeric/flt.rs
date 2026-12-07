//! The `Flt` codec against Rust's own encoding: the little-endian round trip byte-for-byte, and the decimal round trip over runtime-tainted values so the pair runs in emitted Wasm rather than folding; and the literals of the values no decimal spells. The narrowings that answer partiality with an `Option` are `/std/Flt`'s own tests'.

use {crate::test_support::*, curios_common::fill};

/// The codec round-trips at runtime: `to_str` prints the shortest decimal that reads back as its input, and `try_of_str` reads it back exactly. Every value is scaled by a runtime-tainted `1.0` so the whole pair runs in emitted Wasm rather than folding at compile time; a closed program would only exercise the partial evaluator.
#[test]
fn codec_round_trips_on_runtime_values() {
    let source = r#"
        use /std/{Str, Nat, Flt, Bytes, Option, List, Bool, Io}
        let entry() -> /std/Io({}) =>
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
        let entry() -> /std/Io({}) =>
            let _ = /std/Try/run(std/Io/write(std/Proc/stdout, std/Flt/to_le_bytes(+1.5)))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), 1.5f64.to_le_bytes());
}

#[test]
fn flt_of_le_bytes_roundtrips_raw_bytes() {
    // Full-pipeline inverse of `to_le_bytes`: assemble the float back from its eight little-endian bytes, then re-serialize. The program is closed, so this also exercises the type-level and optimizer folds of `of_le_bytes`.
    let source = r#"
        let entry() -> /std/Io({}) =>
            let _ = /std/Try/run(std/Io/write(std/Proc/stdout, std/Flt/to_le_bytes(std/Flt/of_le_bytes(std/Flt/to_le_bytes(+1.5)))))!;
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
        let _inf: Eq()(+inf.0, Flt/div(+1.0, +0.0)) = Eq/refl();
        let _neg_inf: Eq()(-inf.0, Flt/div(-1.0, +0.0)) = Eq/refl();
        let _nan: Eq()(+nan.0, Flt/div(+0.0, +0.0)) = Eq/refl();
        let _neg_nan: Eq()(-nan.0, Flt/neg(+nan.0)) = Eq/refl();
        /std/print(match Flt/eql(+nan.0, +nan.0) | true => "equal" | false => "unequal" end)
        "#;

    assert_eq!(run(source), b"unequal");
}

/// `Flt`'s six operators are IEEE's comparisons: a NaN is unequal to everything and ordered at nothing, on either side and against itself, and the two zeros are `==` and neither is below the other. That is no equality and no order, so a struct holding a float derives its `==` and not its laws, for want of `Eql/Lawful(Flt)`, and a sort of floats, or a comparison of two lists of them, is refused for want of `Ord(Flt)`.
///
/// Mutation-checked: with `Cmp(Flt)`'s `lt` and `le` swapped, or `Eql(Flt)`'s `eql` the bit pattern's, the answers are others.
#[test]
fn floats_compare_as_ieee_with_no_laws_and_no_order() {
    let program = |last: &str| {
        fill!(
            r#"
            use /std/{Flt, Bool, Str, List, print}
            use /std/ops/{Eql}
            struct Reading: pub Type { at: Flt }
            satisfy Eql(Reading) { .. }
            let all(a: Flt, b: Flt) -> Str =>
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
