//! A head is read at the type the checkers accepted it at. Erasure reads a callee's type off the finished term and needs its head, and a type's head may show only where reduction puts a question to conversion: whether a stuck form is an arm's scrutinee under another spelling. Both checkers ask it, and erasure reads through the certifier that accepted the term, so its reading asks it too.
//!
//! Each program types its callee `g` at a `Pick` of a decision an arm assumed `true` of a term conversion holds the same, and no reduction takes one to the other.

use crate::test_support::*;

// The arm's equation is recorded under `f(n)` and the callee's type names `f(same(n))`: a stuck form met at the equation's reduced spelling, which is conversion's to say is the scrutinee.
#[test]
fn a_callee_is_typed_through_an_arms_equation_met_at_another_spelling() {
    let source = r#"
        use /std/{Nat, Bool}

        def Pick(c: Bool) -> Type =>
            match c
            | true => (Nat) -> Nat
            | false => Nat
            end;

        def same(n: Nat) -> Nat => n;

        def guarded(f: (Nat) -> Bool, n: Nat, g: Pick(f(same(n)))) -> Nat =>
            match f(n)
            | true => g(3)
            | false => 0
            end;

        /std/print(Nat/to_str(guarded((m) => m == 2, 2, (m) => m + 40)))
        "#;

    assert_eq!(run(source), b"43");
}

// Two calls differing in a proof of one bound are one term to conversion and two to reduction.
#[test]
fn a_callee_is_typed_through_an_arms_equation_met_under_another_proof() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def Pick(c: Bool) -> Type =>
            match c
            | true => (Nat) -> Nat
            | false => Nat
            end;

        def weighed(
            n: Nat,
            p: Holds(0 < n),
            q: Holds(0 < n),
            k: (Holds(0 < n)) -> Bool,
            g: Pick(k(p)),
        ) -> Nat =>
            match k(q)
            | true => g(3)
            | false => 0
            end;

        /std/print(Nat/to_str(weighed(1, True/qed(), True/qed(), (_) => true, (m) => m + 40)))
        "#;

    assert_eq!(run(source), b"43");
}

// A function and its expansion over one binder are one term to conversion and two to reduction.
#[test]
fn a_callee_is_typed_through_an_arms_equation_met_at_an_expansion() {
    let source = r#"
        use /std/{Nat, Bool}

        def Pick(c: Bool) -> Type =>
            match c
            | true => (Nat) -> Nat
            | false => Nat
            end;

        def through(
            h: ((Nat) -> Nat) -> Bool,
            f: (Nat) -> Nat,
            g: Pick(h((x) => f(x))),
        ) -> Nat =>
            match h(f)
            | true => g(3)
            | false => 0
            end;

        /std/print(Nat/to_str(through((f) => f(1) == 2, (m) => m + 1, (m) => m + 40)))
        "#;

    assert_eq!(run(source), b"43");
}
