//! Derived laws: a witness of `Eql/Lawful` written of the `Eql` its key resolves, whoever wrote that one, with each payload's laws read through its own, and what it is refused for.

use {crate::test_support::*, curios_common::fill};

/// The names these programs use.
const NAMES: &str = r#"
use /std/{Nat, Bool, Str, List, Eq, print};
use /std/Bool/{Holds};
use /std/ops/{Eql};
"#;

// --- `Eql/Lawful`: the laws of an equality, in a witness of their own. ---

/// Laws derive for a structure, a constructor of one payload, a family nested through a container, a family under a premise on its payload's type, a hidden proof and a mutual group, each read by a function that takes the dictionary and its laws.
///
/// `neg`'s law is asked of `neg(x) == neg(y)`, which is `x == y` only where forcing keeps the call its arms reach.
#[test]
fn laws_derive_wherever_an_equality_does() {
    let source = fill!(
        r#"${NAMES}
        struct Point: pub Type { x: Nat, name: Str }
        induct Expr: pub Type | lit(Nat) | neg(Expr) | add(Expr, Expr) end
        induct Doc: pub Type | num(Nat) | arr(List(Doc)) | obj(List({Str, Doc})) end
        induct Rose(A: Type): pub Type | rose(A, List(Rose(A))) end
        struct Small: pub Type { n: Nat, @below: Holds(n < 10) }
        induct Tree: pub Type | leaf(Nat) | node(Forest)
        and Forest: pub Type | nil() | cons(Tree, Forest)
        end

        satisfy Eql(Point) { .. }
        satisfy Eql(Expr) { .. }
        satisfy Eql(Doc) { .. }
        satisfy (@A: Type, use Eql(A)) -> Eql(Rose(A)) { .. }
        satisfy Eql(Small) { .. }
        satisfy Eql(Tree) { .. }
        and Eql(Forest) { .. }

        satisfy Eql/Lawful(Point) { .. }
        satisfy Eql/Lawful(Expr) { .. }
        satisfy Eql/Lawful(Doc) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Rose(A)) { .. }
        satisfy Eql/Lawful(Small) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        and Eql/Lawful(Forest) { .. }

        let one(@A: Type, use Eql(A), use Eql/Lawful(A), a: A, b: A, h: Holds(a == b)) -> Eq()(a, b) =>
            Eql/Lawful/eq(a, b, h);
        let itself(@A: Type, use Eql(A), use Eql/Lawful(A), a: A) -> Holds(a == a) =>
            Eql/Lawful/refl(a);

        let _points(a: Point, b: Point, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _exprs(a: Expr, b: Expr, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _docs(a: Doc, b: Doc, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _roses(a: Rose(Doc), b: Rose(Doc), h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _small(a: Small, b: Small, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _trees(a: Tree, b: Tree, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);

        let _an_expr(a: Expr) -> Holds(a == a) => itself(a);
        let _a_rose(a: Rose(Doc)) -> Holds(a == a) => itself(a);
        let _a_forest(a: Forest) -> Holds(a == a) => itself(a);

        print("ok")
        "#,
        NAMES,
    );

    assert_eq!(run(&source), b"ok");
}

/// A pair compared field by field as a derivation compares it, or with the two comparisons swapped under `&&`, which is the same function: a law is of what `eql` computes and not of how it was declared, so both derive their laws.
#[test]
fn laws_derive_beside_a_written_equality_that_computes_what_a_derivation_writes() {
    let program = |first: &str, second: &str, one: &str, other: &str| {
        fill!(
            r#"${NAMES}
            struct Pair: pub Type { one: Nat, other: Nat }
            satisfy Eql(Pair) {
                eql(a, b) => a.${first} == b.${first} && a.${second} == b.${second},
                eq(a, b, h) =>
                    let refl() = Eql/eq(a.one, b.one, Bool/and/${one}(a.${first} == b.${first}, a.${second} == b.${second}, h));
                    let refl() = Eql/eq(a.other, b.other, Bool/and/${other}(a.${first} == b.${first}, a.${second} == b.${second}, h));
                    Eq/refl(),
                refl(a) =>
                    Bool/and/both(
                        a.${first} == a.${first},
                        a.${second} == a.${second},
                        Eql/refl(a.${first}),
                        Eql/refl(a.${second})),
            }
            satisfy Eql/Lawful(Pair) { .. }
            print("ok")
            "#,
            NAMES,
            first,
            second,
            one,
            other,
        )
    };

    assert_eq!(run(&program("one", "other", "first", "second")), b"ok");
    assert_eq!(run(&program("other", "one", "second", "first")), b"ok");
}

/// An equality decided by another computation, here of two constructors' codes, has laws, and none a derivation proves of it: the derivation is refused naming `Eql`, and the same laws written are accepted.
///
/// Mutation-checked: with the two operations not compared, no refusal names `Eql`.
#[test]
fn laws_beside_a_written_equality_that_computes_otherwise_are_refused_naming_it() {
    let program = |laws: &str| {
        fill!(
            r#"${NAMES}
            induct Hue: pub Type | red() | blue() end
            let code(h: Hue) -> Nat => match h | red() => 0 | blue() => 1 end;
            satisfy Eql(Hue) {
                eql(a, b) => code(a) == code(b),
                eq(a, b, h) =>
                    match a
                    | red() => match b | red() => Eq/refl() | blue() => match h end end
                    | blue() => match b | red() => match h end | blue() => Eq/refl() end
                    end,
                refl(a) => Eql/refl(code(a)),
            }
            satisfy Eql/Lawful(Hue) { ${laws} }
            print("ok")
            "#,
            NAMES,
            laws,
        )
    };

    assert_eq!(
        run(&program(
            "eq(a, b, h) => Eql/eq(a, b, h), refl(a) => Eql/refl(a)"
        )),
        b"ok"
    );
    let report = error(&program(".."));
    assert!(
        report.contains("`Eql/Lawful` cannot be derived for Hue")
            && report.contains("its `Eql` is not the one a derivation writes")
            && report.contains("derive its `Eql` with `{ .. }`, or write the body"),
        "{report}"
    );
}

/// A payload's laws are asked of its own type, beside the dictionary they are of, which is found as `use _` finds one: where the type has an `Eql` and no laws the refusal names the laws at that payload, and where it is a variable of the telescope, the premise to add.
///
/// Mutation-checked: with the goal in the slot past the concept's implicit parameters alone, it stands for the dictionary, and the laws are resolved as a slot left out is, so ones that are missing are not reported against the payload.
#[test]
fn a_payload_without_laws_is_reported_against_the_payload() {
    let program = |payload: &str, laws: &str| {
        fill!(
            r#"${NAMES}
            induct Inner: pub Type | inner(Nat) end
            satisfy Eql(Inner) { .. }
            ${payload}
            induct Held(A: Type): pub Type | held(A, Inner) end
            satisfy (@A: Type, use Eql(A)) -> Eql(Held(A)) { .. }
            satisfy (@A: Type, use Eql(A)${laws}) -> Eql/Lawful(Held(A)) { .. }
            print("ok")
            "#,
            NAMES,
            payload,
            laws,
        )
    };
    let lawful = "satisfy Eql/Lawful(Inner) { .. }";
    let premise = ", use Eql/Lawful(A)";

    assert_eq!(run(&program(lawful, premise)), b"ok");
    let report = error(&program("", premise));
    assert!(
        report.contains("wanted: `Eql/Lawful(Inner)`")
            && report.contains("needed by `Held/held` for payload #2"),
        "{report}"
    );
    let report = error(&program(lawful, ""));
    assert!(
        report.contains("wanted: `Eql/Lawful(A)`")
            && report.contains(
                "needed by `Held/held` for payload #1 — add `use Eql/Lawful(A)` to the telescope"
            ),
        "{report}"
    );
}

/// A payload whose type reads an earlier one has two types where two values each bring their own, so derived laws, which compare two values as the operation they are of does, refuse it by name, ahead of what their proofs would ask.
///
/// Mutation-checked: with `comparable` taken out of `eql_lawful_body` (`curios-elab/src/derive.rs`), the laws are refused as a type mismatch instead.
#[test]
fn laws_over_a_payload_two_values_read_at_two_types_are_refused_by_name() {
    let report = error(&fill!(
        r#"${NAMES}
        use /std/{Vec};
        struct Sized: pub Type { len: Nat, data: Vec(Nat, len) }
        satisfy Eql(Sized) { eql(a, b) => a.len == b.len }
        satisfy Eql/Lawful(Sized) { .. }
        print("unreachable")
        "#,
        NAMES,
    ));
    assert!(
        report.contains("`Eql/Lawful` cannot be derived for Sized")
            && report.contains(
                "field `data` of `Sized` has a type that reads field `len`, which two values need not share"
            ),
        "{report}"
    );
}
