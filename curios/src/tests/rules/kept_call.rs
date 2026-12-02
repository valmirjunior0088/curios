//! A call that takes its arms and sticks is the call they reach, so a witness's method converts with the call of its own it answers.
//!
//! The rule is *A folded call is a recursive member's, or a definition's that reduction kept* (`documentation/design/soundness/conversion-recurrence.md`). An equation of two calls is accepted where the arms of one lead to the other and refused where they do not, each refusal the accepted program with its right side alone edited. What the certifier says of such an equation, with its proof of `False`, is `curios-cert`'s `recheck::kept_call_tests`.

use {super::test_support::*, curios_common::fill};

/// The claim that `left` is `right` over `binders`, by reflexivity.
fn claimed(binders: &str, left: &str, right: &str) -> String {
    fill!(
        "let claim(${binders}) -> Eq()(${left}, ${right}) => Eq/refl();",
        binders,
        left,
        right,
    )
}

/// Over `declared`, `left` is `right` for every one of `binders` and none of `apart`.
fn steps_to(declared: &str, binders: &str, left: &str, right: &str, apart: &[&str]) {
    let claim = claimed(binders, left, right);
    let accepted = control(
        &fill!(
            "use /std/{Nat, Bool, Eq};\nuse /std/ops/{Cmp, Eql, Ord};\n${declared}\n${claim}\n/std/print(\"ok\")\n",
            declared,
            claim,
        ),
        b"ok",
    );
    for other in apart {
        accepted
            .refused(&[(claim.as_str(), claimed(binders, left, other).as_str())])
            .by_elaborator_in("/claim", |error| {
                matches!(error, curios_elab::Error::TypeMismatch { .. })
            });
    }
}

/// A syntax tree with a constructor of one payload, which a derived comparison answers by its own call.
const EXPR: &str = r#"
induct Expr: pub Type
| lit(Nat)
| neg(Expr)
| add(Expr, Expr)
end
satisfy Eql(Expr) { .. }
satisfy Eql/Lawful(Expr) { .. }
satisfy Cmp(Expr) { .. }
and Ord(Expr) { .. }
"#;

/// A chain, whose every constructor but the first holds one chain, and a function of another group that answers its second argument.
const CHAIN: &str = r#"
induct Chain: pub Type
| stop()
| next(Chain)
end
concept Rank(A: Type): Type { rank(A, A) -> Bool }
concept Walk(A: Type): Type { walk(A, Nat) -> Nat }
let pick(n: Nat, value: Bool) -> Bool =>
    match n | 0 => value | p + 1 => pick(p, value) end;
"#;

// A derived comparison at a constructor of one payload is the comparison of the payloads, however many constructors deep: its body answers its witness's own method there. Swapped, or taken on one side alone, the comparisons compute apart.
#[test]
fn a_derived_comparison_steps_past_a_constructor_of_one_payload() {
    let binders = "x: Expr, y: Expr";
    steps_to(
        EXPR,
        binders,
        "Expr/neg(x) == Expr/neg(y)",
        "x == y",
        &["y == x", "Expr/neg(x) == y", "x == x"],
    );
    steps_to(
        EXPR,
        binders,
        "Expr/neg(Expr/neg(x)) == Expr/neg(Expr/neg(y))",
        "x == y",
        &["y == x"],
    );
    steps_to(
        EXPR,
        binders,
        "Ord/ord(Expr/neg(x), Expr/neg(y))",
        "Ord/ord(x, y)",
        &["Ord/ord(y, x)", "Ord/ord(x, x)"],
    );
}

// A method that carries an accumulator is kept with the accumulator its arms wrote.
#[test]
fn a_method_is_kept_with_the_accumulator_its_arms_wrote() {
    let declared = fill!(
        "${CHAIN}\nsatisfy Walk(Chain) { walk(c, acc) => match c | stop() => acc | next(r) => Walk/walk(r, acc + 1) end }",
        CHAIN,
    );
    steps_to(
        &declared,
        "r: Chain, n: Nat",
        "Walk/walk(Chain/next(Chain/next(r)), n)",
        "Walk/walk(r, n + 2)",
        &["Walk/walk(r, n)", "Walk/walk(r, n + 1)"],
    );
}

// A method that hands its match to another recursive function sticks in that function's answer and not on its own call, and is kept at its own last call all the same.
#[test]
fn a_method_steps_past_the_recursive_function_it_hands_its_match_to() {
    let declared = fill!(
        r#"${CHAIN}
satisfy Rank(Chain) {
    rank(a, b) =>
        pick(
            0,
            match a
            | stop() => true
            | next(r) => match b | stop() => false | next(s) => Rank/rank(r, s) end
            end),
}"#,
        CHAIN,
    );
    let binders = "r: Chain, s: Chain";
    steps_to(
        &declared,
        binders,
        "Rank/rank(Chain/next(r), Chain/next(s))",
        "Rank/rank(r, s)",
        &["Rank/rank(s, r)", "Rank/rank(Chain/next(r), s)"],
    );
    steps_to(
        &declared,
        binders,
        "Rank/rank(Chain/next(Chain/next(r)), Chain/next(Chain/next(s)))",
        "Rank/rank(r, s)",
        &["Rank/rank(s, r)"],
    );
}

// The laws of an operation stand in a witness of their own over a constructor of one payload: a proof at the constructor is one at the payloads, where the law is the witness's own again. Read at other payloads, it proves nothing.
#[test]
fn laws_stand_in_a_witness_of_their_own_over_a_constructor_of_one_payload() {
    let own = "neg(y) => Eq/cong(Expr/neg, Lawful/eq(x, y, h))";
    let source = fill!(
        r#"
use /std/{Nat, Bool, Eq};
use /std/ops/{Eql};
use /std/Bool/{Holds};

induct Expr: pub Type
| lit(Nat)
| neg(Expr)
end

concept Same(A: Type): Type { same(A, A) -> Bool }
concept Lawful(A: Type, use Same(A)): Prop {
    eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b),
}

satisfy Same(Expr) {
    same(a, b) =>
        match a
        | lit(n) => match b | lit(m) => n == m | neg(_) => false end
        | neg(x) => match b | lit(_) => false | neg(y) => Same/same(x, y) end
        end,
}

satisfy Lawful(Expr) {
    eq(a, b, h) =>
        match a
        | lit(n) =>
            match b | lit(m) => Eq/cong(Expr/lit, Eql/Lawful/eq(n, m, h)) | neg(_) => match h end end
        | neg(x) => match b | lit(_) => match h end | ${own} end
        end,
}

let moved(F: (Expr) -> Type, a: Expr, b: Expr, h: Holds(Same/same(a, b)), x: F(a)) -> F(b) =>
    Eq/subst(F, Lawful/eq(a, b, h), x);

let one: Expr = Expr/neg(Expr/lit(1));
/std/print(Nat/to_str(moved((_) => Nat, one, one, /std/Bool/True/qed(), 7)))
"#,
        own,
    );
    let accepted = control(&source, b"7");
    for other in [
        "neg(y) => Eq/cong(Expr/neg, Lawful/eq(y, x, h))",
        "neg(y) => Eq/cong(Expr/neg, Lawful/eq(x, Expr/neg(y), h))",
    ] {
        accepted
            .refused(&[(own, other)])
            .by_elaborator_in("/witness~/Lawful(/Expr)", |error| {
                matches!(error, curios_elab::Error::TypeMismatch { .. })
            });
    }
}
