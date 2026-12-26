//! Two calls of one head met as the two sides of a pair are unfolded: what their arguments agree on is what the implicit is, where the types an argument states and its parameter states spell one call at some step.
//!
//! What a step gives is one answer among several, taken where the call has read its arguments and by the comparison any pair is asked by, so each program that compiles is run: the certifier has then judged what the elaborator admitted, and the text printed is the answer taken.

use {crate::test_support::*, curios_common::fill};

/// `body` over the names these programs share, its last line the text printed.
fn program(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, List, Eq, print}
        use /std/Bool/{Holds, True}
        ${body}
        "#,
        body
    )
}

// `x < 64` is a call of `Nat`'s method, and its rule takes a successor off both sides: `x <= 63`, against `x + 1 <= ?b`, says nothing of `?b`. The two calls of the method do.
#[test]
fn an_implicit_is_what_two_calls_of_a_method_give_it_before_a_rule_rewrites_them() {
    let source = program(
        r#"
        let bound(a: Nat, @b: Nat, p: Holds(a < b)) -> Nat => b;
        let used(x: Nat, p: Holds(x < 64)) -> Nat => bound(x, p);
        print(Nat/to_str(used(3, True/qed())))
        "#,
    );

    assert_eq!(run(&source), b"64");
}

/// `gate`, whose body is a match that waits, so that nothing below its call says what its arguments are, and `pick`, whose call becomes `gate`'s one step down though its own body names no definition. `call` is what the program prints.
fn brought_in(call: &str) -> String {
    program(&fill!(
        r#"
        let gate(n: Nat, m: Nat, c: Bool) -> Bool => match c | true => n < m | false => false end;
        let pick(f: (Nat, Nat, Bool) -> Bool, n: Nat, m: Nat, c: Bool) -> Bool => f(n, m, c);
        let least(@a: Nat, @b: Nat, @c: Bool, p: Holds(gate(a, b, c))) -> Nat => b;
        let given(x: Nat, c: Bool, p: Holds(pick(gate, x, 64, c))) -> Nat => ${call};
        print(Nat/to_str(given(3, true, True/qed())))
        "#,
        call
    ))
}

// The head the two calls share is one an argument brings in, so no reading of which definition names which would stop at it.
#[test]
fn a_head_an_argument_brings_in_is_met_like_any_other() {
    assert_eq!(run(&brought_in("least(p)")), b"64");
    assert_eq!(run(&brought_in("least(@x, @64, @c, p)")), b"64");
}

// Two calls agree on what a lambda's parameter is open in, and are asked before the lambda is read: `e` proves `true` is `false`, which its empty match has to know.
#[test]
fn what_two_calls_agree_on_is_taken_before_a_lambda_reads_it() {
    let source = program(
        r#"
        let both(x: Bool, y: Bool) -> Bool => match y | true => x | false => false end;
        let lemma(@a: Bool, @b: Bool, prefix: Holds(both(a, b)), piece: (Eq()(a, false)) -> Holds(b)) -> Bool => a;
        let used(y: Bool, p: Holds(both(true, y))) -> Bool => lemma(p, (e) => match e end);
        print(Bool/to_str(used(true, True/qed())))
        "#,
    );

    assert_eq!(run(&source), b"true");
}

// A pair one part of which agrees while another waits gives what agreed: `poly`'s call says what `a` is, the lambda is read at a type that decides, and its body gives the part that waited.
#[test]
fn a_part_that_agrees_is_taken_while_another_waits() {
    let source = program(
        r#"
        let poly(n: Nat) -> Nat => n * n + n;
        let Read(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => {Nat, Bool} end;
        struct Two(n: Nat, m: Nat): Type { size: Nat }
        let Both(n: Nat, m: Nat) -> Type => Two(poly(n), m);
        let both(@a: Nat, @b: Nat, @d: Nat, p: Both(a, b + 1 + d), k: (Read(a)) -> List/Sized(Nat, b)) -> Nat => b;
        let used(x: Nat, y: Nat, z: Nat, p: Both(x + 1, y + z + 1), k: (Nat) -> List/Sized(Nat, y)) -> Nat =>
            both(p, (v) => k(v.0));
        print(Nat/to_str(used(1, 0, 5, Two { size = 1 }, (_) => List/Sized/nil())))
        "#,
    );

    assert_eq!(run(&source), b"0");
}

// Steps end at a recursive member's call: `run(3, 0)` passes through `run(1, 2)`, a state of the run nobody wrote, and `?n` is not `1`.
#[test]
fn a_recursions_run_gives_no_implicit_a_state_it_passes_through() {
    let used = |call: &str| {
        program(&fill!(
            r#"
            let run(n: Nat, acc: Nat) -> Nat => match n | 0 => acc | p + 1 => run(p, acc + 1) end;
            let at(@n: Nat, e: Eq()(run(n, 2), run(n, 2))) -> Nat => n;
            let used(e: Eq()(run(3, 0), run(3, 0))) -> Nat => ${call};
            print(Nat/to_str(used(Eq/refl())))
            "#,
            call
        ))
    };

    error(&used("at(e)"));
    assert_eq!(run(&used("at(@1, e)")), b"1");
}

/// A function whose implicits `x` and `y` stand under `pattern`, handed a list of `actual` elements where `a` and `b` are declared as `declared` declares them. What it answers is read once the call has completed, as a list of `size` elements.
fn under(pattern: &str, actual: &str, declared: &str, size: &str) -> String {
    program(&fill!(
        r#"
        let area(n: Nat, m: Nat) -> Nat => n * m;
        let used(${declared}, g: (@x: Nat, @y: Nat, v: List/Sized(Nat, ${pattern})) -> List/Sized(Nat, x), w: List/Sized(Nat, ${actual})) -> List/Sized(Nat, ${size}) =>
            let r = g(w);
            r;
        print("ok")
        "#,
        pattern,
        actual,
        declared,
        size
    ))
}

// A call is read as it is written, whatever its operation commutes: `*` and `+` are calls of a method, and give what a definition of the program's own gives, under either order of declaration.
#[test]
fn a_call_of_a_commutative_operation_gives_its_arguments_as_they_are_written() {
    for (pattern, actual) in [
        ("x * y", "a * b"),
        ("x + y", "a + b"),
        ("area(x, y)", "area(a, b)"),
    ] {
        for declared in ["a: Nat, b: Nat", "b: Nat, a: Nat"] {
            assert_eq!(run(&under(pattern, actual, declared, "a")), b"ok");
            error(&under(pattern, actual, declared, "b"));
        }
    }
}
