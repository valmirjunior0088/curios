//! Character literals as numerals: realization at each carrier with `Char` as the shape default, and dispatch as `Nat` pattern literals.

use {crate::test_support::*, curios_common::fill};

#[test]
fn a_character_realizes_at_the_expected_carrier() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Int, Byte, Bool, Char, Str, Io, Show, print}
        let line(s: Str) -> Io({}) => print(Str/concat(s, "\n"));
        let n: Nat = 'a';
        let b: Byte = 'a';
        let i: Int = 'a';
        let entry() -> /std/Io({}) =>
            let c = 'a';
            let _ = line(Nat/to_str(n))!;
            let _ = line(Show/show(b))!;
            let _ = line(Int/to_str(i))!;
            let _ = line(Show/show(c))!;
            line(Nat/to_str('\n'));
        entry()
        "#),
        b"97\n97\n+97\na\n10\n"
    );
}

#[test]
fn an_operator_pins_a_character_operand_from_context() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, Io}
        let n: Nat = 'a' + 1;
        /std/print(Str/concat(Nat/to_str(n), "\n"))
        "#),
        b"98\n"
    );
}

// Two characters under an operator are decided at `Char`, as a character nothing pins realizes: a comparison goes through `Char`'s own witness, and an operation `Char` has no witness is refused, where reading both as code points would add them.
#[test]
fn an_operator_between_characters_is_decided_at_char() {
    assert_eq!(
        run(r#"
        use /std/{Bool, Char, Str, print}
        print(Str/concat(Bool/to_str('a' == 'b'), Bool/to_str('a' < 'b')))
        "#),
        b"falsetrue"
    );

    let report = error(
        r#"
        use /std/{Char, Nat}
        let sum = 'a' + 'b';
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("wanted: `/std/ops/Add(Char)`"),
        "unexpected report:\n{report}"
    );
}

#[test]
fn a_packed_literal_takes_character_atoms() {
    assert_eq!(
        run(r#"
        use /std/{Bytes, Str, Result, Io}
        /std/print(Result/unwrap_or(Str/try_of_bytes(0x['H', 'i', '\n']), ""))
        "#),
        b"Hi\n"
    );
}

#[test]
fn a_character_does_not_realize_at_flt_or_bool() {
    let report = error(
        r#"
        use /std/{Flt, Io}
        let f: Flt = 'a';
        /std/print("")
        "#,
    );
    assert!(report.contains("mismatch"), "{report}");

    let report = error(
        r#"
        use /std/{Bool, Io}
        let z: Bool = 'a';
        /std/print("")
        "#,
    );
    assert!(report.contains("mismatch"), "{report}");
}

#[test]
fn a_character_past_the_byte_range_is_refused() {
    let report = error(
        r#"
        use /std/{Byte, Io}
        let b: Byte = '€';
        /std/print("")
        "#,
    );
    assert!(report.contains("literal out of range"), "{report}");
}

#[test]
fn a_character_dispatches_as_a_nat_literal() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Char, Str, Io}
        let name(c: Char) -> Str =>
            match Char/to_nat(c)
            | '\n' => "newline"
            | '\\' => "backslash"
            | 'a' => "letter a"
            | 0 => "nul"
            | _ => "other"
            end;
        let entry() -> /std/Io({}) =>
            let _ = /std/print(Str/concat(name('\n'), "\n"))!;
            let _ = /std/print(Str/concat(name('\\'), "\n"))!;
            let _ = /std/print(Str/concat(name('a'), "\n"))!;
            let _ = /std/print(Str/concat(name('b'), "\n"))!;
            /std/Io/pure(());
        entry()
        "#),
        b"newline\nbackslash\nletter a\nother\n"
    );
}

#[test]
fn a_character_pattern_nests_inside_a_constructor() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Option, Str, Io}
        let m: Option(Nat) = Option/some(120);
        match m
        | some('x') => /std/print("the letter x\n")
        | some('y') => /std/print("the letter y\n")
        | _ => /std/print("something else\n")
        end
        "#),
        b"the letter x\n"
    );
}

// A character is a literal of its code point, so beside a successor it is an exception written before it, and the binder after both takes the one value they leave.
#[test]
fn a_character_case_joins_successor_peeling() {
    let source = r#"
        use /std/{List, Nat, Str}
        let f(n: Nat) -> Nat =>
            match n
            | 'a' => 0
            | p + 1 => p
            | _ => 1
            end;
        /std/print(Str/join(List/map([f(97), f(0), f(5)], Nat/to_str), " "))
        "#;

    assert_eq!(run(source), b"0 1 4");
}

#[test]
fn a_character_dispatch_requires_a_default() {
    let report = error(
        r#"
        use /std/{Nat, Io}
        let f(n: Nat) -> Nat => match n | 'a' => 0 end;
        /std/print("")
        "#,
    );
    assert!(report.contains("missing arm"), "{report}");
}

// A character literal takes its type from where it stands, and a `Char` once made is no number: a value of it is refused where a `Nat` or a `Byte` is due, and so is a number compared with one, rather than silently reading the code point. Control: the literal itself is taken at either.
#[test]
fn a_char_is_taken_for_no_number() {
    for carrier in ["Nat", "Byte"] {
        let program = |value: &str| {
            fill!(
                "use /std/{Char, ${carrier}}\nlet c: Char = 'a';\nlet n: ${carrier} = ${value};\n/std/print(\"\")",
                carrier,
                value
            )
        };
        assert_eq!(typecheck(&program("'a'")), Ok(()), "{carrier}");
        let report = error(&program("c"));
        assert!(report.contains("type mismatch"), "{carrier}: {report}");
    }

    let report = error(
        r#"
        use /std/{Bool, Char}
        let c: Char = 'a';
        /std/print(Bool/to_str(c == 97))
        "#,
    );
    assert!(report.contains("type mismatch"), "{report}");
}
