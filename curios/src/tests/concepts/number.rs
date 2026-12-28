//! Polymorphic numerals: an unsigned numeral at a type that is none of the literal's own is a call of `/std/ops/Number`'s method, where the type has a witness of it.

use crate::test_support::*;

// A function over `A` writes its numerals at `A` under the premise, in any radix and on either side of an operator, and each is the natural it spells at the carrier the function is called at.
#[test]
fn a_numeral_at_a_type_parameter_is_the_natural_it_spells_at_each_carrier() {
    let source = r#"
        use /std/{Nat, Int, Str, print}
        use /std/ops/{Add, Mul, Number}
        def bump(@A: Type, use Add(A), use Number(A), a: A) -> A => a + 1;
        def scaled(@A: Type, use Mul(A), use Number(A), a: A) -> A => 0x10 * a;
        def zero(@A: Type, use Number(A)) -> A => 0;
        let natural = Nat/to_str(bump(scaled(2)));
        let integer = Int/to_str(bump(scaled(-3) + zero()));
        print(Str/concat(natural, Str/concat(" ", integer)))
        "#;

    assert_eq!(run(source), b"33 -47");
}

// Where the type has no witness the numeral is refused against it, as a numeral at any type that takes none is; and a written sign is an integer's, which no witness takes.
#[test]
fn a_numeral_is_refused_at_a_type_with_no_witness_and_under_a_sign() {
    for (source, inferred, expected) in [
        (
            "use /std/{Str, print}\ndef s: Str = 5;\nprint(s)\n",
            "/std/Nat",
            "Str",
        ),
        (
            "use /std/{print}\ndef zero(@A: Type) -> A => 0;\nprint(\"no\")\n",
            "/std/Nat",
            "A",
        ),
        (
            "use /std/{print}\nuse /std/ops/{Number}\ndef below(@A: Type, use Number(A)) -> A => -1;\nprint(\"no\")\n",
            "/std/Int",
            "A",
        ),
    ] {
        let report = error(source);
        assert!(
            report.contains(&format!("inferred: `{inferred}`"))
                && report.contains(&format!("expected: `{expected}`")),
            "expected a mismatch of `{inferred}` against `{expected}`:\n{report}"
        );
    }
}

// The concept is sealed, so a numeral is the number it spells at every type it is written at: a program gives it no meaning at a type of its own.
#[test]
fn a_program_declares_no_witness_of_number() {
    let source = r#"
        use /std/{Nat, print}
        use /std/ops/{Number}
        pub struct Meters: pub Type {
            Nat,
        }
        satisfy Number(Meters) {
            number(n) => Meters { n },
        }
        print("no")
        "#;

    assert!(
        error(source).contains("only the module of `Number` and those below may see inside it")
    );
}

// A report writes the call back as the numeral its reader wrote.
#[test]
fn a_report_writes_a_numeral_at_a_type_parameter_as_the_numeral() {
    let source = r#"
        use /std/{Eq, print}
        use /std/ops/{Add, Number}
        def stuck(@A: Type, use Add(A), use Number(A), a: A, p: Eq()(a + 1, a)) -> A => ?;
        print("no")
        "#;
    let report = error(source);

    assert!(report.contains("Eq()(a + 1, a)"), "{report}");
}
