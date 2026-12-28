//! Sequencing inside type expressions follows ordinary monadic typing; purity and totality remain the checkers' obligations.

use {crate::test_support::*, curios_common::fill};

#[test]
fn a_function_computing_a_type_may_be_written_inside_its_annotation() {
    for body in [
        "let chosen() -> Option(Type) => let T = Option/some(Nat)!; Option/some(T); Option/unwrap_or(chosen(), Nat)",
        "let chosen: () -> Option(Type) = () => let T = Option/some(Nat)!; Option/some(T); Option/unwrap_or(chosen(), Nat)",
        "let chosen() -> Option(Type) => Monad/bind(Option/some(Nat), (T) => Option/some(T)); Option/unwrap_or(chosen(), Nat)",
    ] {
        let source = fill!(
            "use /std/{Nat, Option}\nuse /std/ops/{Monad}\ndef x: (() => ${body})() = 7;\n/std/print(Nat/to_str(x))",
            body
        );
        assert_eq!(run(&source), b"7", "{body}");
    }
}

#[test]
fn a_bang_in_an_annotation_keeps_the_annotations_expected_type() {
    let error = typecheck(
        "use /std/{Nat, Io, Option}\ndef main() -> Io({}) => let x: Option/some(Nat)! = 7; Io/pure(()); main()",
    )
    .expect_err("an annotation keeps its type expectation");
    assert!(
        error.contains("the monad of this region was never determined"),
        "{error}"
    );
    assert!(error.contains("Option/some(Nat)!"), "{error}");
}

#[test]
fn an_io_description_of_a_type_is_no_type() {
    let error = typecheck(
        r#"
        use /std/{Nat, Io}
        def x: (() =>
            let chosen() -> Io(Type) =>
                let T = Io/pure(Nat)!;
                Io/pure(T);
            chosen()
        )() = 7;
        /std/print(Nat/to_str(x))
        "#,
    )
    .expect_err("Io has no eliminator that could extract the type");
    assert!(
        error.contains("inferred: `Io(Type)`") && error.contains("expected: `Type`"),
        "{error}"
    );
}

// A type computed through a monadic loop stays folded: `chosen` does not descend, so `dependent`'s parameter type stands as `Option/unwrap_or(chosen(n), Nat)` and its declaration forms, and the call that hands it a `Nat` is refused, naming `chosen`. No arm is said to know what `chosen(0)` is: it names no local, so an arm on it records nothing.
#[test]
fn a_monadic_type_computation_that_does_not_descend_stays_folded() {
    let error = typecheck(
        r#"
        use /std/{Nat, Option}
        def chosen(n: Nat) -> Option(Type) =>
            let T = Option/some(Nat)!;
            chosen(n);
        def dependent(n: Nat, x: Option/unwrap_or(chosen(n), Nat)) -> Nat => 0;
        /std/print(Nat/to_str(dependent(0, 5)))
        "#,
    )
    .expect_err("a type over a loop does not reduce");
    assert!(
        error.contains("type mismatch")
            && error.contains("`chosen` is not shown to end")
            && !error.contains("so `match` on"),
        "{error}"
    );
}

// A refusal that reads a type for a shape names the definition nothing unfolds that the type stops at, whatever asked for the shape. The control, a type that merely has another shape, stops at none.
#[test]
fn a_type_read_for_a_shape_names_what_nothing_unfolds() {
    for (declaration, refusal, other) in [
        (
            "def read(x: ${at}) -> Nat => match x | 0 => 1 | _ => 2 end;",
            "no literal pattern",
            "Str",
        ),
        (
            "def read(x: ${at}) -> Nat => match x | (_, _) => 1 end;",
            "pattern mismatch",
            "Str",
        ),
        (
            "def moved(x: ${at}) -> Pair => Pair { ..x, fst = 1 };",
            "base of a `Pair` literal",
            "Str",
        ),
        (
            "def sequenced() -> ${at} => let a = Option/some(1)!; a;",
            "not a monad",
            "Str",
        ),
        (
            "satisfy ${at} { }",
            "this witness witnesses no concept",
            "Str",
        ),
        (
            "def asked(use ${at}) -> Nat => 1;",
            "the type of a `use` parameter",
            "Str",
        ),
        (
            "concept Over: pub Type { use ${at}, over: Nat }",
            "is no concept application",
            "Str",
        ),
        (
            "satisfy Show(${at}) { show(_x) => \"\" }",
            "unkeyed witness",
            "(Nat) -> Nat",
        ),
    ] {
        for (at, folded) in [("Option/unwrap_or(chosen(0), Nat)", true), (other, false)] {
            let declaration = fill!(declaration, at);
            let report = error(&fill!(
                r#"
                use /std/{Nat, Option, Show, Str}
                def chosen(n: Nat) -> Option(Type) =>
                    let T = Option/some(Nat)!;
                    chosen(n);
                struct Pair: pub Type { fst: Nat, snd: Nat }
                ${declaration}
                /std/print("")
                "#,
                declaration
            ));
            assert!(report.contains(refusal), "{declaration}\n{report}");
            assert_eq!(
                report.contains("`chosen` is not shown to end"),
                folded,
                "{declaration}\n{report}"
            );
        }
    }
}
