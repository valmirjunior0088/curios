//! What a runtime diagnostic names: source binder names, shortened globals, and infix index arithmetic.

use {crate::test_support::*, curios_common::fill};

#[test]
fn uses_source_binder_names() {
    let source = r#"
        use /std/{Nat}
        let f(n : Nat) -> Nat => n;
        let bad : Nat = f;
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("inferred: `(n: Nat) -> Nat`"),
        "binder lost its source name: {error}"
    );
    assert!(!error.contains('#'), "fresh-name suffix leaked: {error}");
}

// Two binders sharing a source name (shadowing) stay distinct in the message via a minimal numeric suffix — `n` and `n2` — instead of both reading `n` (axis (a) collision handling).
#[test]
fn disambiguates_shadowed_binders() {
    let source = r#"
        use /std/{Nat}
        let f(n : Nat) -> ((n : Nat) -> Nat) => (k : Nat) => n;
        let bad : Nat = f;
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("inferred: `(n: Nat) -> (n2: Nat) -> Nat`"),
        "shadowed binders not disambiguated: {error}"
    );
    assert!(!error.contains('#'), "fresh-name suffix leaked: {error}");
}

// Globals print under their shortest in-scope spelling, not their fully qualified canonical path (axis (b)): `List/Sized` and `Nat`, never `std/List/Sized/Sized` or `sys/Nat`.
#[test]
fn shortens_global_names() {
    let source = r#"
        use /std/{Nat, List}
        let bad(n : Nat, v : List/Sized(Nat, n)) -> Nat => v;
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("inferred: `List/Sized(Nat, n)`"),
        "globals not shortened: {error}"
    );
    assert!(
        !error.contains("std/List"),
        "qualified inductive path leaked: {error}"
    );
    assert!(
        !error.contains("sys/"),
        "qualified intrinsic path leaked: {error}"
    );
}

// A mismatch report shows an index as it is held: the arithmetic in it is elaborated as concept-method dispatch (`+` ≙ `Add/add`), which, once resolution picks the intrinsic `Nat` witness, would otherwise surface as the compiler-internal `(sys/witness~N).0(0, 1)`. The report writes it as the operator its reader writes, leaving no witness machinery in the message.
#[test]
fn writes_witness_dispatch_in_index_as_its_operator() {
    let source = r#"
        use /std/{Nat, List}
        let bad(@n : Nat) -> List/Sized(Nat, n) => List/Sized/cons(0, List/Sized/nil());
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("inferred: `List/Sized(Nat, 0 + 1)`")
            && error.contains("`1` and `n` differ"),
        "witness dispatch not written as its operator: {error}"
    );
    assert!(
        !error.contains("witness"),
        "internal witness name leaked: {error}"
    );
}

// The symbolic arithmetic an index holds is spelled in surface infix form, not the internal `Nat.add`/`Nat.succ` intrinsic spelling: the `n + m` and `n + 1` the source would have written.
#[test]
fn spells_index_arithmetic_infix() {
    let source = r#"
        use /std/{Nat, List}
        let bad(@n : Nat, @m : Nat, v : List/Sized(Nat, n), w : List/Sized(Nat, m)) -> List/Sized(Nat, n) =>
            List/Sized/cons(0, List/Sized/append(v, w));
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("inferred: `List/Sized(Nat, n + m + 1)`"),
        "index arithmetic not spelled infix: {error}"
    );
}

// A sum stands as an operand with its parentheses: spelled bare, `n - (k + 1)` would read `n - k + 1`, a different term. A successor reduction stores, which prints infix without being an operator, takes them as well (`curios-surface`'s `a_symbolic_successor_is_parenthesized_as_an_operand`).
#[test]
fn parenthesizes_a_sum_operand() {
    let source = r#"
        use /std/{Nat, Eq}
        let claim(n: Nat, k: Nat) -> Eq()(n - (k + 1), 0) => Eq/refl();
        claim
        "#;

    let error = error(source);
    assert!(
        error.contains("expected: `Eq(@Nat)(n - (k + 1), 0)`"),
        "sum operand not parenthesized: {error}"
    );
    assert!(
        !error.contains("n - k + 1"),
        "sum operand printed bare: {error}"
    );
}

// A name whose unfolding stalls keeps its name where a report evaluates a term, as it does the proposition an undischarged bound comes to. `double` is a `rec`, so unfolding `double(n + 0)` on a variable reaches the folded call's neutral, which the printer can only spell as the whole recursive group, with the author's `n` renamed against the binders the body brought in. The head stays as written and only the arguments normalize.
#[test]
fn keeps_the_name_of_a_stalled_unfolding() {
    let source = r#"
        use /std/{Nat}
        induct Missing: (Nat) -> pub Prop end
        let double(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => double(p) + 2 end;
        let Doubled(n: Nat) -> Prop => Missing(double(n + 0));
        let doubled(n: Nat, @_: Doubled(n)) -> Nat => n;
        let bad(n: Nat) -> Nat => doubled(n);
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("which reduces to `Missing(double(n))`"),
        "stalled unfolding not kept by name: {error}"
    );
}

// A method's call keeps its path the same way: resolution puts `Ord(Nat)`'s witness under `Ord/ord(a, b)`, whose unfolding stalls at `Nat`'s comparison, a `match` on `a < b` the reader never wrote, so the call stays as the reader wrote it.
#[test]
fn keeps_the_call_of_a_method_whose_unfolding_stalls() {
    let source = r#"
        use /std/{Nat, Ordering} use /std/ops/{Ord}
        induct Unordered: (Ordering) -> pub Prop end
        let Ordered(a: Nat, b: Nat) -> Prop => Unordered(Ord/ord(a, b));
        let ordered(a: Nat, b: Nat, @_: Ordered(a, b)) -> Nat => a;
        let bad(a: Nat, b: Nat) -> Nat => ordered(a, b);
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("which reduces to `Unordered(Ord/ord(a, b))`"),
        "a method's stalled call not kept by its path: {error}"
    );
    assert!(
        !error.contains("a < b"),
        "the method's body leaked into the report: {error}"
    );
}

// The witness dispatch an index holds collapses to its value where a report evaluates a term, as it does the proposition an undischarged bound comes to: `0 + 1` is `1`.
#[test]
fn collapses_witness_dispatch_in_an_evaluated_index() {
    let source = r#"
        use /std/{Nat, List}
        induct Unsized: (Type) -> pub Prop end
        let Sized() -> Prop => Unsized(List/Sized(Nat, 0 + 1));
        let sized(n: Nat, @_: Sized()) -> Nat => n;
        let bad(n: Nat) -> Nat => sized(n);
        bad
        "#;

    let error = error(source);
    assert!(
        error.contains("which reduces to `Unsized(List/Sized(Nat, 1))`"),
        "witness dispatch not collapsed to its value: {error}"
    );
    assert!(
        !error.contains("witness"),
        "internal witness name leaked: {error}"
    );
}

// The same name where a report is raised on a type's reduct with no second side to put in display form beside it: a member that is no type, a projection off what is no tuple and an elimination of what is not its carrier each reduce a type to learn it is the wrong one, and the reduct spells a family under its parameters alone as the group it unfolds to. Each names the family.
#[test]
fn names_a_family_in_a_report_raised_on_a_reduct() {
    let report = |declaration: &str| {
        error(&fill!(
            r#"
            use /std/{Nat}
            induct Sized(T: Type): (length: Nat) -> pub Type
            | empty(): (0)
            end
            induct Holder(F: (Nat) -> Type): pub Type
            | hold(x: F(0))
            end
            let Wrap(F: (Nat) -> Type) -> Type => (F(0)) -> Nat;
            pub let held: Holder(Sized(Nat)) = Holder/hold(Sized/empty());
            pub let wrapped: Wrap(Sized(Nat)) = (_s) => 0;
            ${declaration}
            /std/print("unreachable")
            "#,
            declaration
        ))
    };

    for (declaration, said) in [
        (
            "pub let member: Type = { held };",
            "inferred: `Holder(Sized(Nat))`",
        ),
        (
            "pub let field: Nat = held.0;",
            "projected from: a term of type `Holder(Sized(Nat))`",
        ),
        (
            "pub let field: Nat = wrapped.0;",
            "projected from: a term of type `Wrap(Sized(Nat))`, which reduces to `(Sized(Nat)(0)) -> Nat`",
        ),
        (
            "pub let arm: Nat = match wrapped | x() => 0 end;",
            "scrutinee: `Wrap(Sized(Nat))`, which reduces to `(Sized(Nat)(0)) -> Nat`",
        ),
        (
            "pub let count: Nat = match held | 0 => 0 | _ + 1 => 1 end;",
            "Holder(Sized(Nat))",
        ),
    ] {
        let error = report(declaration);
        assert!(error.contains(said), "{declaration}\n{error}");
        assert!(
            !error.contains("rec "),
            "a group leaked into the report of {declaration}\n{error}"
        );
    }
}
