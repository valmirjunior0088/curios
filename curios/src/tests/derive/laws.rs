//! Derived laws: a witness of `Eql/Lawful` or `Ord/Lawful` written of the `Eql` or the `Ord` its key resolves, whoever wrote that one, with each payload's laws read through its own, and what it is refused for.

use {crate::test_support::*, curios_common::fill};

/// The names these programs use.
const NAMES: &str = r#"
use /std/{Nat, Bool, Str, List, Eq, print};
use /std/Bool/{Holds, True};
use /std/ops/{Eql};
"#;

// --- `Eql/Lawful`: the laws of an equality, in a witness of their own. ---

/// Laws derive for a structure, a constructor of one payload, a family nested through a container, a family under a premise on its payload's type, a constructor holding a proof, a hidden proof, a mutual group, and a struct of several fields, alone and twice beneath one constructor, where the second one's proof names what the first's arm solved. Each is read by a function that takes the dictionary and its laws, at variables, where only the proof answers, and one at two closed values, where the comparison reduces.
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
        induct Certified: pub Type | cert(n: Nat, proof: Eq()(n, n)) end
        struct Style: pub Type { name: Str, width: Nat, bold: Bool }
        induct Tile: pub Type | tile(Style, Style) | gap() end
        induct Tree: pub Type | leaf(Nat) | node(Forest)
        and Forest: pub Type | nil() | cons(Tree, Forest)
        end

        satisfy Eql(Point) { .. }
        satisfy Eql(Expr) { .. }
        satisfy Eql(Doc) { .. }
        satisfy (@A: Type, use Eql(A)) -> Eql(Rose(A)) { .. }
        satisfy Eql(Small) { .. }
        satisfy Eql(Certified) { .. }
        satisfy Eql(Style) { .. }
        satisfy Eql(Tile) { .. }
        satisfy Eql(Tree) { .. }
        and Eql(Forest) { .. }

        satisfy Eql/Lawful(Point) { .. }
        satisfy Eql/Lawful(Expr) { .. }
        satisfy Eql/Lawful(Doc) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Rose(A)) { .. }
        satisfy Eql/Lawful(Small) { .. }
        satisfy Eql/Lawful(Certified) { .. }
        satisfy Eql/Lawful(Style) { .. }
        satisfy Eql/Lawful(Tile) { .. }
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
        let _certified(a: Certified, b: Certified, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _styles(a: Style, b: Style, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _tiles(a: Tile, b: Tile, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        let _trees(a: Tree, b: Tree, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);

        let _an_expr(a: Expr) -> Holds(a == a) => itself(a);
        let _a_rose(a: Rose(Doc)) -> Holds(a == a) => itself(a);
        let _a_forest(a: Forest) -> Holds(a == a) => itself(a);
        let _a_small(a: Small) -> Holds(a == a) => itself(a);

        let _closed: Eq()(Doc/obj([("a", Doc/arr([Doc/num(1)]))]), Doc/obj([("a", Doc/arr([Doc/num(1)]))])) =
            Eql/Lawful/eq(
                Doc/obj([("a", Doc/arr([Doc/num(1)]))]),
                Doc/obj([("a", Doc/arr([Doc/num(1)]))]),
                True/qed());

        print("ok")
        "#,
        NAMES,
    );

    assert_eq!(run(&source), b"ok");
}

/// A pair compared field by field as a derivation compares it, or with the two comparisons swapped under `&&`, which is the same function: a law is of what `eql` computes and not of how it was declared, so both derive their laws.
#[test]
fn laws_derive_beside_a_written_equality_that_computes_what_a_derivation_writes() {
    let program = |first: &str, second: &str| {
        fill!(
            r#"${NAMES}
            struct Pair: pub Type { one: Nat, other: Nat }
            satisfy Eql(Pair) {
                eql(a, b) => a.${first} == b.${first} && a.${second} == b.${second},
            }
            satisfy Eql/Lawful(Pair) { .. }
            print("ok")
            "#,
            NAMES,
            first,
            second,
        )
    };

    assert_eq!(run(&program("one", "other")), b"ok");
    assert_eq!(run(&program("other", "one")), b"ok");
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
            satisfy Eql(Hue) { eql(a, b) => code(a) == code(b) }
            satisfy Eql/Lawful(Hue) { ${laws} }
            print("ok")
            "#,
            NAMES,
            laws,
        )
    };

    assert_eq!(
        run(&program(
            r#"
                eq(a, b, h) =>
                    match a
                    | red() => match b | red() => Eq/refl() | blue() => match h end end
                    | blue() => match b | red() => match h end | blue() => Eq/refl() end
                    end,
                refl(a) => Eql/Lawful/refl(code(a))
            "#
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
/// Mutation-checked: with `comparable` taken out of `eql_lawful_body` or `ord_lawful_body` (`curios-elab/src/derive.rs`), the laws are refused as a type mismatch instead.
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

    let report = error(&fill!(
        r#"${NAMES}
        use /std/{Vec, Ordering};
        use /std/ops/{Cmp, Ord};
        struct Sized: pub Type { len: Nat, data: Vec(Nat, len) }
        satisfy Eql(Sized) { eql(a, b) => a.len == b.len }
        satisfy Cmp(Sized) { lt(a, b) => a.len < b.len, le(a, b) => a.len <= b.len }
        satisfy Ord(Sized) { ord(a, b) => Nat/ord(a.len, b.len) }
        satisfy Ord/Lawful(Sized) { .. }
        print("unreachable")
        "#,
        NAMES,
    ));
    assert!(
        report.contains("`Ord/Lawful` cannot be derived for Sized")
            && report.contains(
                "field `data` of `Sized` has a type that reads field `len`, which two values need not share"
            ),
        "{report}"
    );
}

/// Laws are held to the equality they are of where they are declared: one that holds two constructors equal has no proof that they are one, and one that holds a value apart from itself has no proof that it is not. The equality alone is asked for no law, whatever it computes.
#[test]
fn laws_an_equality_breaks_are_refused_where_they_are_declared() {
    let program = |eql: &str, laws: &str| {
        fill!(
            r#"${NAMES}
            induct Side: Type | left() | right() end
            satisfy Eql(Side) { eql(a, b) => ${eql} }
            ${laws}
            print(Bool/to_str(Side/left() == Side/right()))
            "#,
            NAMES,
            eql,
            laws,
        )
    };
    let decided = r#"
        match a
        | left() => match b | left() => true | right() => false end
        | right() => match b | left() => false | right() => true end
        end"#;
    let lawful = r#"
        satisfy Eql/Lawful(Side) {
            eq(a, b, h) =>
                match a
                | left() => match b | left() => Eq/refl() | right() => match h end end
                | right() => match b | left() => match h end | right() => Eq/refl() end
                end,
            refl(a) => match a | left() => True/qed() | right() => True/qed() end,
        }"#;
    let conflating = "satisfy Eql/Lawful(Side) { eq(a, b, h) => Eq/refl(), refl(a) => True/qed() }";
    let parting = "satisfy Eql/Lawful(Side) { eq(a, b, h) => match h end, refl(a) => True/qed() }";

    assert_eq!(run(&program(decided, lawful)), b"false");
    assert_eq!(run(&program("true", "")), b"true");
    assert_eq!(run(&program("false", "")), b"false");

    let report = error(&program("true", conflating));
    assert!(
        report.contains("type mismatch") && report.contains("expected: `Eq(@Side)(a, b)`"),
        "{report}"
    );
    let report = error(&program("false", parting));
    assert!(
        report.contains("type mismatch") && report.contains("inferred: `True`"),
        "{report}"
    );
}

// --- `Ord/Lawful`: the laws of an order, in a witness of their own. ---

/// The names the programs over an order use, and functions that read each law of one at variables, where only the proof answers.
const ORDERED: &str = r#"
use /std/{Nat, Bool, Str, List, Eq, Ordering, print};
use /std/Bool/{Holds, True};
use /std/ops/{Cmp, Eql, Ord};
let flipped(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A) -> Eq()(Ord/ord(b, a), Ordering/flip(Ord/ord(a, b))) =>
    Ord/Lawful/flips(a, b);
let across(
    @A: Type,
    use Ord(A),
    use Ord/Lawful(A),
    a: A,
    b: A,
    c: A,
    p: Holds(Ordering/is_le(Ord/ord(a, b))),
    q: Holds(Ordering/is_le(Ord/ord(b, c))),
) -> Holds(Ordering/is_le(Ord/ord(a, c))) =>
    Ord/Lawful/trans(a, b, c, p, q);
let tied(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) =>
    Ord/Lawful/eq(a, b, h);
let below(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A) -> Eq()(a < b, Ordering/is_lt(Ord/ord(a, b))) =>
    Ord/Lawful/is_lt(a, b);
let at_most(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A) -> Eq()(a <= b, Ordering/is_le(Ord/ord(a, b))) =>
    Ord/Lawful/is_le(a, b);
"#;

/// Laws derive beside a derived order for a structure, a constructor of one payload, a type nested through a container, a family under a premise on its payload's type, and a mutual group, each law read by the functions above at one of them, and one at two closed values, where the order reduces.
///
/// `neg`'s laws are asked of `neg(x)` against `neg(y)`, which is `x` against `y` only where forcing keeps the call its arms reach.
#[test]
fn order_laws_derive_wherever_an_order_does() {
    let source = fill!(
        r#"${ORDERED}
        struct Point: pub Type { x: Nat, name: Str }
        induct Expr: pub Type | lit(Nat) | neg(Expr) | add(Expr, Expr) end
        induct Doc: pub Type | num(Nat) | arr(List(Doc)) end
        induct Tagged(A: Type): pub Type | tagged(A, List(A)) end
        induct Tree: pub Type | leaf(Nat) | node(Forest)
        and Forest: pub Type | nil() | cons(Tree, Forest)
        end

        satisfy Eql(Point) { .. }
        satisfy Eql(Expr) { .. }
        satisfy Eql(Doc) { .. }
        satisfy (@A: Type, use Eql(A)) -> Eql(Tagged(A)) { .. }
        satisfy Eql(Tree) { .. }
        and Eql(Forest) { .. }

        satisfy Eql/Lawful(Point) { .. }
        satisfy Eql/Lawful(Expr) { .. }
        satisfy Eql/Lawful(Doc) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Tagged(A)) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        and Eql/Lawful(Forest) { .. }

        satisfy Cmp(Point) { .. }
        and Ord(Point) { .. }
        satisfy Cmp(Expr) { .. }
        and Ord(Expr) { .. }
        satisfy Cmp(Doc) { .. }
        and Ord(Doc) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Tagged(A)) { .. }
        and (@A: Type, use Ord(A)) -> Ord(Tagged(A)) { .. }
        satisfy Cmp(Tree) { .. }
        and Cmp(Forest) { .. }
        and Ord(Tree) { .. }
        and Ord(Forest) { .. }

        satisfy Ord/Lawful(Point) { .. }
        satisfy Ord/Lawful(Expr) { .. }
        satisfy Ord/Lawful(Doc) { .. }
        satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(Tagged(A)) { .. }
        satisfy Ord/Lawful(Tree) { .. }
        and Ord/Lawful(Forest) { .. }

        let _points(a: Point, b: Point) -> Eq()(Ord/ord(b, a), Ordering/flip(Ord/ord(a, b))) => flipped(a, b);
        let _exprs(a: Expr, b: Expr, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);
        let _docs(
            a: Doc,
            b: Doc,
            c: Doc,
            p: Holds(Ordering/is_le(Ord/ord(a, b))),
            q: Holds(Ordering/is_le(Ord/ord(b, c))),
        ) -> Holds(Ordering/is_le(Ord/ord(a, c))) =>
            across(a, b, c, p, q);
        let _tagged(a: Tagged(Str), b: Tagged(Str)) -> Eq()(a < b, Ordering/is_lt(Ord/ord(a, b))) => below(a, b);
        let _forests(a: Forest, b: Forest) -> Eq()(a <= b, Ordering/is_le(Ord/ord(a, b))) => at_most(a, b);
        let _trees(a: Tree, b: Tree, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);
        let _closed: Eq()(Expr/neg(Expr/lit(1)), Expr/neg(Expr/lit(1))) =
            Ord/Lawful/eq(Expr/neg(Expr/lit(1)), Expr/neg(Expr/lit(1)), Eq/refl());

        print("ok")
        "#,
        ORDERED,
    );

    assert_eq!(run(&source), b"ok");
}

/// An order decided by another computation, here the declaration's reversed, has laws, and none a derivation proves of it: the derivation is refused naming `Ord`, and the same laws written are accepted.
#[test]
fn order_laws_beside_a_written_order_that_computes_otherwise_are_refused_naming_it() {
    let program = |laws: &str| {
        fill!(
            r#"${ORDERED}
            induct Two: pub Type | low() | high() end
            satisfy Eql(Two) { .. }
            satisfy Eql/Lawful(Two) { .. }
            let reversed(x: Two, y: Two) -> Ordering =>
                match x
                | low() => match y | low() => Ordering/eq() | high() => Ordering/gt() end
                | high() => match y | low() => Ordering/lt() | high() => Ordering/eq() end
                end;
            satisfy Cmp(Two) { .. }
            and Ord(Two) {
                ord = reversed,
                flips(x, y) =>
                    match x
                    | low() => match y | low() => Eq/refl() | high() => Eq/refl() end
                    | high() => match y | low() => Eq/refl() | high() => Eq/refl() end
                    end,
                trans(x, y, z, p, q) =>
                    match x
                    | high() => match z | low() => True/qed() | high() => True/qed() end
                    | low() =>
                        match z
                        | low() => True/qed()
                        | high() => match y | low() => match q end | high() => match p end end
                        end
                    end,
                eq(x, y, h) =>
                    match x
                    | low() => match y | low() => Eq/refl() | high() => match h end end
                    | high() => match y | low() => match h end | high() => Eq/refl() end
                    end,
                is_lt(_, _) => Eq/refl(),
                is_le(_, _) => Eq/refl(),
            }
            satisfy Ord/Lawful(Two) { ${laws} }
            print("ok")
            "#,
            ORDERED,
            laws,
        )
    };

    assert_eq!(
        run(&program(
            r#"
                flips(a, b) => Ord/flips(a, b),
                trans(a, b, c, p, q) => Ord/trans(a, b, c, p, q),
                eq(a, b, h) => Ord/eq(a, b, h),
                is_lt(a, b) => Ord/is_lt(a, b),
                is_le(a, b) => Ord/is_le(a, b),
            "#
        )),
        b"ok"
    );
    let report = error(&program(".."));
    assert!(
        report.contains("`Ord/Lawful` cannot be derived for Two")
            && report.contains("its `Ord` is not the one a derivation writes")
            && report.contains("derive its `Ord` with `{ .. }`, or write the body"),
        "{report}"
    );
}

/// The laws of an order are of one dictionary, so they prove nothing of another at its type: the registered laws of `Nat` are no laws of its reversed order, whether a call leaves them out or asks for them by `use _`, and laws written of that order are.
#[test]
fn the_laws_of_one_order_prove_nothing_of_another() {
    let program = |declared: &str| {
        fill!(
            r#"${ORDERED}
            let compared: Cmp(Nat) = Cmp { lt(a, b) => b < a, le(a, b) => b <= a };
            let reverse: Ord(Nat) =
                Ord {
                    use _,
                    use _,
                    use compared,
                    ord(a, b) => Ord/ord(b, a),
                    flips(a, b) => Ord/flips(b, a),
                    trans(a, b, c, p, q) => Ord/trans(c, b, a, q, p),
                    eq(a, b, h) => Eq/sym(Ord/eq(b, a, h)),
                    is_lt(a, b) => Ord/is_lt(b, a),
                    is_le(a, b) => Ord/is_le(b, a) };
            ${declared}
            print("ok")
            "#,
            ORDERED,
            declared,
        )
    };
    let flipped =
        "Eq()(Ord/ord(@Nat, use reverse, b, a), Ordering/flip(Ord/ord(@Nat, use reverse, a, b)))";
    let own = fill!(
        r#"
        let laws: Ord/Lawful(Nat, use reverse) =
            Ord/Lawful {
                flips(a, b) => Ord/flips(@Nat, use reverse, a, b),
                trans(a, b, c, p, q) => Ord/trans(@Nat, use reverse, a, b, c, p, q),
                eq(a, b, h) => Ord/eq(@Nat, use reverse, a, b, h),
                is_lt(a, b) => Ord/is_lt(@Nat, use reverse, a, b),
                is_le(a, b) => Ord/is_le(@Nat, use reverse, a, b) };
        let _f(a: Nat, b: Nat) -> ${flipped} => flipped(@Nat, use reverse, use laws, a, b);
        "#,
        flipped,
    );

    assert_eq!(run(&program(&own)), b"ok");
    for call in [
        "flipped(@Nat, use reverse, a, b)",
        "flipped(@Nat, use reverse, use _, a, b)",
    ] {
        let report = error(&program(&fill!(
            "let _f(a: Nat, b: Nat) -> ${flipped} => ${call};",
            flipped,
            call,
        )));
        assert!(
            report.contains("wanted: `Ord/Lawful(Nat, use Ord {")
                && report.contains("needed by `flipped` for its 2nd `use` premise"),
            "{call}\n{report}"
        );
    }
}

/// A payload's order laws are asked of its own type, beside the order they are of: where the type has an order and no laws the refusal names the laws at that payload, and where it is a variable of the telescope, the premise to add.
#[test]
fn a_payload_without_order_laws_is_reported_against_the_payload() {
    let program = |payload: &str, laws: &str| {
        fill!(
            r#"${ORDERED}
            induct Inner: pub Type | inner(Nat) end
            satisfy Eql(Inner) { .. }
            satisfy Eql/Lawful(Inner) { .. }
            satisfy Cmp(Inner) { .. }
            and Ord(Inner) { .. }
            ${payload}
            induct Held(A: Type): pub Type | held(A, Inner) end
            satisfy (@A: Type, use Eql(A)) -> Eql(Held(A)) { .. }
            satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Held(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Cmp(Held(A)) { .. }
            and (@A: Type, use Ord(A)) -> Ord(Held(A)) { .. }
            satisfy (@A: Type, use Ord(A)${laws}) -> Ord/Lawful(Held(A)) { .. }
            print("ok")
            "#,
            ORDERED,
            payload,
            laws,
        )
    };
    let lawful = "satisfy Ord/Lawful(Inner) { .. }";
    let premise = ", use Ord/Lawful(A)";

    assert_eq!(run(&program(lawful, premise)), b"ok");
    let report = error(&program("", premise));
    assert!(
        report.contains("wanted: `Ord/Lawful(Inner)`")
            && report.contains("needed by `Held/held` for payload #2"),
        "{report}"
    );
    let report = error(&program(lawful, ""));
    assert!(
        report.contains("wanted: `Ord/Lawful(A)`")
            && report.contains(
                "needed by `Held/held` for payload #1 — add `use Ord/Lawful(A)` to the telescope"
            ),
        "{report}"
    );
}
