//! The bound `Option/get` carries, and the report naming it when nothing fills it. The `Option` and `Result` surface itself is `/std`'s own `tests/option_result`.

use crate::test_support::*;

// An opaque option's bound reduces to nothing, and the report names the binder that was not filled rather than guessing.
#[test]
fn get_on_an_opaque_option_names_the_unfilled_bound() {
    let source = r#"
        use /std/{Option, Nat, Str}
        def first(o: Option(Nat)) -> Nat => Option/get(o);
        /std/print(Nat/to_str(first(Option/some(3))))
        "#;

    assert!(
        error(source).contains("the bound `ok` of `Option/get` was not discharged"),
        "the refusal names the bound's binder"
    );
}

#[test]
fn reexported_option_serves_repeated_occurrences_and_higher_universes() {
    let source = r#"
        use /std/{Option, Nat, Str, Spell, Io}
        use /std/Option/{some, none}
        def pair(@A: Type, a: A) -> {Option(A), Option(A)} => (some(a), none());
        def small: {Option(Nat), Option(Nat)} = pair(7);
        def large: {Option(Type), Option(Type)} = pair(Nat);
        def carried: Type = match large.0 | some(t) => t | none() => Nat end;
        def nested: Option(Option(Nat)) = some(small.0);
        /std/print(Spell/spell(nested))
    "#;
    assert_eq!(run(source), b"Option/some(Option/some(7))");
}

#[test]
fn reexported_result_serves_repeated_occurrences_and_higher_universes() {
    let source = r#"
        use /std/{Result, Nat, Str, Spell, Io}
        use /std/Result/{success, failure}
        def pair(@E: Type, @A: Type, a: A, e: E) -> {Result(E, A), Result(E, A)} =>
            (success(a), failure(e));
        def small: {Result(Str, Nat), Result(Str, Nat)} = pair(7, "no");
        def large: {Result(Type, Type), Result(Type, Type)} = pair(Nat, Str);
        def carried: Type = match large.0 | success(t) => t | failure(t) => t end;
        def nested: Result(Str, Result(Str, Nat)) = success(small.0);
        /std/print(Spell/spell(nested))
    "#;
    assert_eq!(run(source), b"Result/success(Result/success(7))");
}
