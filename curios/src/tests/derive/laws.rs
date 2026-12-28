//! Derived laws: a witness of `Eql/Lawful` or `Ord/Lawful` written of the `Eql` or the `Ord` its key resolves, whoever wrote that one, with each payload's laws read through its own, and what it is refused for.

use {crate::test_support::*, curios_common::fill};

/// The names these programs use.
const NAMES: &str = r#"
use /std/{Nat, Bool, Str, List, Eq, print}
use /std/Bool/{Holds, True}
use /std/ops/{Eql}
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
        induct Tree: pub Type | leaf(Nat) | node(Forest) end
        induct Forest: pub Type | nil() | cons(Tree, Forest)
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
        satisfy Eql(Forest) { .. }

        satisfy Eql/Lawful(Point) { .. }
        satisfy Eql/Lawful(Expr) { .. }
        satisfy Eql/Lawful(Doc) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Rose(A)) { .. }
        satisfy Eql/Lawful(Small) { .. }
        satisfy Eql/Lawful(Certified) { .. }
        satisfy Eql/Lawful(Style) { .. }
        satisfy Eql/Lawful(Tile) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Eql/Lawful(Forest) { .. }

        def one(@A: Type, use Eql(A), use Eql/Lawful(A), a: A, b: A, h: Holds(a == b)) -> Eq()(a, b) =>
            Eql/Lawful/eq(a, b, h);
        def itself(@A: Type, use Eql(A), use Eql/Lawful(A), a: A) -> Holds(a == a) =>
            Eql/Lawful/refl(a);

        def _points(a: Point, b: Point, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _exprs(a: Expr, b: Expr, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _docs(a: Doc, b: Doc, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _roses(a: Rose(Doc), b: Rose(Doc), h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _small(a: Small, b: Small, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _certified(a: Certified, b: Certified, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _styles(a: Style, b: Style, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _tiles(a: Tile, b: Tile, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _trees(a: Tree, b: Tree, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);

        def _an_expr(a: Expr) -> Holds(a == a) => itself(a);
        def _a_rose(a: Rose(Doc)) -> Holds(a == a) => itself(a);
        def _a_forest(a: Forest) -> Holds(a == a) => itself(a);
        def _a_small(a: Small) -> Holds(a == a) => itself(a);

        def _closed: Eq()(Doc/obj([("a", Doc/arr([Doc/num(1)]))]), Doc/obj([("a", Doc/arr([Doc/num(1)]))])) =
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

/// Laws derive beside an equality written another way than a derivation writes it, wherever it computes equality: the comparisons in another order, one more conjunct that says nothing, an early exit in place of the operator, an enumeration compared by its codes, and the constructors read after the payloads.
#[test]
fn laws_derive_beside_a_written_equality_that_computes_equality() {
    let pair = |eql: &str| {
        fill!(
            "struct Pair: pub Type { one: Nat, other: Nat }\nsatisfy Eql(Pair) { eql(a, b) => ${eql} }\nsatisfy Eql/Lawful(Pair) { .. }",
            eql,
        )
    };
    let hues = |eql: &str| {
        fill!(
            "induct Hue: pub Type | red() | green() | blue() end\ndef code(h: Hue) -> Nat => match h | red() => 0 | green() => 1 | blue() => 2 end;\nsatisfy Eql(Hue) { eql(a, b) => ${eql} }\nsatisfy Eql/Lawful(Hue) { .. }",
            eql,
        )
    };

    for items in [
        pair("a.one == b.one && a.other == b.other"),
        pair("a.other == b.other && a.one == b.one"),
        pair("a.one == b.one && a.other == b.other && true"),
        pair("match a.one == b.one | true => a.other == b.other | false => false end"),
        hues("code(a) == code(b)"),
        hues("match code(a) == code(b) | true => true | false => false end"),
    ] {
        let source = fill!("${NAMES}\n${items}\nprint(\"ok\")", NAMES, items);
        assert_eq!(run(&source), b"ok", "{items}");
    }
}

/// An equality that leaves a field out holds two values equal that are not one, and one that codes two constructors alike holds those two equal: the derivation is refused by that field, by those two, or by the value held apart from itself, in words of its own.
#[test]
fn laws_beside_a_written_equality_that_computes_another_are_refused_by_what_does_not_follow() {
    let triple = |eql: &str| {
        fill!(
            "struct Triple: pub Type { one: Nat, other: Nat, last: Nat }\nsatisfy Eql(Triple) { eql(a, b) => ${eql} }\nsatisfy Eql/Lawful(Triple) { .. }",
            eql,
        )
    };
    let hues = |code: &str| {
        fill!(
            "induct Hue: pub Type | red() | green() | blue() end\ndef code(h: Hue) -> Nat => match h ${code} end;\nsatisfy Eql(Hue) { eql(a, b) => code(a) == code(b) }\nsatisfy Eql/Lawful(Hue) { .. }",
            code,
        )
    };

    for (items, key, refused) in [
        (
            triple("a.other == b.other && a.last == b.last"),
            "Triple",
            "nothing proves that two values its `Eql` holds equal have one field `one` of `Triple`",
        ),
        (
            triple("a.one == b.one && a.last == b.last"),
            "Triple",
            "nothing proves that two values its `Eql` holds equal have one field `other` of `Triple`",
        ),
        (
            triple("a.one == b.one && a.other == b.other"),
            "Triple",
            "nothing proves that two values its `Eql` holds equal have one field `last` of `Triple`",
        ),
        (
            triple("a.one == b.one && a.other == b.other && a.last == b.last && false"),
            "Triple",
            "nothing proves that its `Eql` holds a value of `Triple` equal to itself",
        ),
        (
            hues("| red() => 0 | green() => 1 | blue() => 1"),
            "Hue",
            "nothing proves that its `Eql` holds `Hue/green` and `Hue/blue` apart",
        ),
    ] {
        let report = error(&fill!(
            "${NAMES}\n${items}\nprint(\"unreachable\")",
            NAMES,
            items
        ));
        assert!(
            report.contains(&format!("`Eql/Lawful` cannot be derived for {key}"))
                && report.contains(refused)
                && report.contains("derive its `Eql` with `{ .. }`, or write the body"),
            "{items}: {report}"
        );
        assert!(
            !report.contains("prove(")
                && !report.contains("missing arm")
                && !report.contains("undischarged"),
            "{items}: {report}"
        );
    }
}

/// A payload's laws are asked of its own type, beside the dictionary they are of, which is found as `use _` finds one: where the type has an `Eql` and no laws the refusal names the laws at that payload, and where it is a variable of the telescope, the premise to add.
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
            && report.contains("needed by `Held/held` for the 2nd payload"),
        "{report}"
    );
    let report = error(&program(lawful, ""));
    assert!(
        report.contains("wanted: `Eql/Lawful(A)`")
            && report.contains(
                "needed by `Held/held` for the 1st payload — add `use Eql/Lawful(A)` to the telescope"
            ),
        "{report}"
    );
}

/// A payload whose type reads an earlier one derives laws where two values read it at one type: an index fixes what it reads, as the payload itself and beneath a successor beside a payload nothing reads, or its type is one by conversion. Each payload's equation is stated ahead of the first match, so none waits for an earlier one to be solved. Where the two need not share what the type reads, the laws are refused (`laws_over_a_payload_two_values_read_at_two_types_are_refused_by_name`).
#[test]
fn laws_over_a_payload_two_values_read_at_one_type_derive() {
    let source = fill!(
        r#"${ORDERED}
        induct Fixed: (size: Nat) -> pub Type
        | fixed(n: Nat, data: List/Sized(Nat, n)): (n)
        end
        induct Beside: (size: Nat) -> pub Type
        | beside(@n: Nat, label: Nat, data: List/Sized(Nat, n)): (n + 1)
        end
        def ignoring(_: Nat) -> Type => Nat;
        struct Named: pub Type { len: Nat, count: ignoring(len) }

        satisfy (@n: Nat) -> Eql(Fixed(n)) { .. }
        satisfy (@n: Nat) -> Eql(Beside(n)) { .. }
        satisfy Eql(Named) { .. }
        satisfy Cmp(Named) { .. }
        satisfy Ord(Named) { .. }

        satisfy (@n: Nat) -> Eql/Lawful(Fixed(n)) { .. }
        satisfy (@n: Nat) -> Eql/Lawful(Beside(n)) { .. }
        satisfy Eql/Lawful(Named) { .. }
        satisfy Ord/Lawful(Named) { .. }

        def _fixed(@n: Nat, a: Fixed(n), b: Fixed(n), h: Holds(a == b)) -> Eq()(a, b) => Eql/Lawful/eq(a, b, h);
        def _beside(@n: Nat, a: Beside(n), b: Beside(n), h: Holds(a == b)) -> Eq()(a, b) => Eql/Lawful/eq(a, b, h);
        def _named(a: Named, b: Named, h: Holds(a == b)) -> Eq()(a, b) => Eql/Lawful/eq(a, b, h);
        def _tied(a: Named, b: Named, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);

        print("ok")
        "#,
        ORDERED,
    );

    assert_eq!(run(&source), b"ok");
}

/// Laws derive for a structure whatever its fields are: a type parameter's under its premise, a hidden proof between two values, a proof beside nothing else, one field, and none.
#[test]
fn laws_derive_for_a_structure_whatever_its_fields_are() {
    let source = fill!(
        r#"${ORDERED}
        struct Pair(A: Type, B: Type): pub Type { left: A, right: B }
        struct Between: pub Type { low: Nat, @above: Holds(low < 10), high: Nat }
        struct Shown: pub Type { @shown: Holds(1 < 2) }
        struct One: pub Type { n: Nat }
        struct Empty: pub Type { }

        satisfy (@A: Type, @B: Type, use Eql(A), use Eql(B)) -> Eql(Pair(A, B)) { .. }
        satisfy Eql(Between) { .. }
        satisfy Eql(Shown) { .. }
        satisfy Eql(One) { .. }
        satisfy Eql(Empty) { .. }
        satisfy Cmp(Between) { .. }
        satisfy Ord(Between) { .. }

        satisfy (@A: Type, @B: Type, use Eql(A), use Eql(B), use Eql/Lawful(A), use Eql/Lawful(B)) -> Eql/Lawful(Pair(A, B)) { .. }
        satisfy Eql/Lawful(Between) { .. }
        satisfy Eql/Lawful(Shown) { .. }
        satisfy Eql/Lawful(One) { .. }
        satisfy Eql/Lawful(Empty) { .. }
        satisfy Ord/Lawful(Between) { .. }

        def one(@A: Type, use Eql(A), use Eql/Lawful(A), a: A, b: A, h: Holds(a == b)) -> Eq()(a, b) =>
            Eql/Lawful/eq(a, b, h);
        def _pairs(a: Pair(Str, One), b: Pair(Str, One), h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _between(a: Between, b: Between, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _shown(a: Shown, b: Shown, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _one(a: One, b: One, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _empty(a: Empty, b: Empty, h: Holds(a == b)) -> Eq()(a, b) => one(a, b, h);
        def _tied(a: Between, b: Between, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);

        print("ok")
        "#,
        ORDERED,
    );

    assert_eq!(run(&source), b"ok");
}

/// A payload whose type reads an earlier one has two types where two values each bring their own, so derived laws, which compare two values as the operation they are of does, refuse it by name, ahead of what their proofs would ask.
#[test]
fn laws_over_a_payload_two_values_read_at_two_types_are_refused_by_name() {
    let report = error(&fill!(
        r#"${NAMES}
        struct Sized: pub Type { len: Nat, data: List/Sized(Nat, len) }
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
        use /std/{Ordering}
        use /std/ops/{Cmp, Ord}
        struct Sized: pub Type { len: Nat, data: List/Sized(Nat, len) }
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
use /std/{Nat, Bool, Str, List, Eq, Ordering, print}
use /std/Bool/{Holds, True}
use /std/ops/{Cmp, Eql, Ord}
def flipped(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A) -> Eq()(Ord/ord(b, a), Ordering/flip(Ord/ord(a, b))) =>
    Ord/Lawful/flips(a, b);
def across(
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
def tied(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) =>
    Ord/Lawful/eq(a, b, h);
def below(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A) -> Eq()(a < b, Ordering/is_lt(Ord/ord(a, b))) =>
    Ord/Lawful/is_lt(a, b);
def at_most(@A: Type, use Ord(A), use Ord/Lawful(A), a: A, b: A) -> Eq()(a <= b, Ordering/is_le(Ord/ord(a, b))) =>
    Ord/Lawful/is_le(a, b);
"#;

/// Laws derive beside a derived order for a structure of several fields, a constructor of one payload, a type nested through a container and through a pair inside it, a family under a premise on its payload's type, a mutual group, a constructor whose payload is a proof, a family of constructors that hold nothing and a struct with a hidden proof field, each law read by the functions above at one of them, and at two closed values, where the order reduces.
///
/// `neg`'s laws are asked of `neg(x)` against `neg(y)`, which is `x` against `y` only where forcing keeps the call its arms reach.
#[test]
fn order_laws_derive_wherever_an_order_does() {
    let source = fill!(
        r#"${ORDERED}
        struct Span: pub Type { from: Nat, to: Nat, tag: Str }
        induct Expr: pub Type | lit(Nat) | neg(Expr) | add(Expr, Expr) end
        induct Doc: pub Type | num(Nat) | arr(List(Doc)) | obj(List({Str, Doc})) end
        induct Tagged(A: Type): pub Type | tagged(A, List(A)) end
        induct Tree: pub Type | leaf(Nat) | node(Forest) end
        induct Forest: pub Type | nil() | cons(Tree, Forest)
        end
        induct Certified: pub Type | cert(n: Nat, proof: Eq()(n, n)) end
        induct Day: pub Type | mon() | tue() | wed() | thu() end
        struct Small: pub Type { n: Nat, @below: Holds(n < 10) }

        satisfy Eql(Span) { .. }
        satisfy Eql(Expr) { .. }
        satisfy Eql(Doc) { .. }
        satisfy (@A: Type, use Eql(A)) -> Eql(Tagged(A)) { .. }
        satisfy Eql(Tree) { .. }
        satisfy Eql(Forest) { .. }
        satisfy Eql(Certified) { .. }
        satisfy Eql(Day) { .. }
        satisfy Eql(Small) { .. }

        satisfy Eql/Lawful(Span) { .. }
        satisfy Eql/Lawful(Expr) { .. }
        satisfy Eql/Lawful(Doc) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Tagged(A)) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Eql/Lawful(Forest) { .. }
        satisfy Eql/Lawful(Certified) { .. }
        satisfy Eql/Lawful(Day) { .. }
        satisfy Eql/Lawful(Small) { .. }

        satisfy Cmp(Span) { .. }
        satisfy Ord(Span) { .. }
        satisfy Cmp(Expr) { .. }
        satisfy Ord(Expr) { .. }
        satisfy Cmp(Doc) { .. }
        satisfy Ord(Doc) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Tagged(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(Tagged(A)) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Cmp(Forest) { .. }
        satisfy Ord(Tree) { .. }
        satisfy Ord(Forest) { .. }
        satisfy Cmp(Certified) { .. }
        satisfy Ord(Certified) { .. }
        satisfy Cmp(Day) { .. }
        satisfy Ord(Day) { .. }
        satisfy Cmp(Small) { .. }
        satisfy Ord(Small) { .. }

        satisfy Ord/Lawful(Span) { .. }
        satisfy Ord/Lawful(Expr) { .. }
        satisfy Ord/Lawful(Doc) { .. }
        satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(Tagged(A)) { .. }
        satisfy Ord/Lawful(Tree) { .. }
        satisfy Ord/Lawful(Forest) { .. }
        satisfy Ord/Lawful(Certified) { .. }
        satisfy Ord/Lawful(Day) { .. }
        satisfy Ord/Lawful(Small) { .. }

        def _spans(a: Span, b: Span) -> Eq()(Ord/ord(b, a), Ordering/flip(Ord/ord(a, b))) => flipped(a, b);
        def _days(a: Day, b: Day) -> Eq()(Ord/ord(b, a), Ordering/flip(Ord/ord(a, b))) => flipped(a, b);
        def _docs(
            a: Doc,
            b: Doc,
            c: Doc,
            p: Holds(Ordering/is_le(Ord/ord(a, b))),
            q: Holds(Ordering/is_le(Ord/ord(b, c))),
        ) -> Holds(Ordering/is_le(Ord/ord(a, c))) =>
            across(a, b, c, p, q);
        def _small(
            a: Small,
            b: Small,
            c: Small,
            p: Holds(Ordering/is_le(Ord/ord(a, b))),
            q: Holds(Ordering/is_le(Ord/ord(b, c))),
        ) -> Holds(Ordering/is_le(Ord/ord(a, c))) =>
            across(a, b, c, p, q);
        def _exprs(a: Expr, b: Expr, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);
        def _trees(a: Tree, b: Tree, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);
        def _certified(a: Certified, b: Certified, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) =>
            tied(a, b, h);
        def _one_small(a: Small, b: Small, h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) => tied(a, b, h);
        def _tagged(a: Tagged(Str), b: Tagged(Str)) -> Eq()(a < b, Ordering/is_lt(Ord/ord(a, b))) => below(a, b);
        def _forests(a: Forest, b: Forest) -> Eq()(a <= b, Ordering/is_le(Ord/ord(a, b))) => at_most(a, b);
        def _closed: Eq()(Expr/neg(Expr/lit(1)), Expr/neg(Expr/lit(1))) =
            Ord/Lawful/eq(Expr/neg(Expr/lit(1)), Expr/neg(Expr/lit(1)), Eq/refl());
        def _below: Holds(Expr/lit(9) < Expr/neg(Expr/lit(0))) = True/qed();

        print("ok")
        "#,
        ORDERED,
    );

    assert_eq!(run(&source), b"ok");
}

/// Laws derive for a family under a premise nested through `List`'s witness of them, which takes the family's own laws for its elements and so recurses through the family's entry: the laws of `Rose(Doc)` are read at two variables.
#[test]
fn order_laws_derive_through_a_container_under_a_premise() {
    let source = fill!(
        r#"${ORDERED}
        induct Doc: pub Type | num(Nat) | arr(List(Doc)) end
        induct Rose(A: Type): pub Type | rose(A, List(Rose(A))) end
        satisfy Eql(Doc) { .. }
        satisfy (@A: Type, use Eql(A)) -> Eql(Rose(A)) { .. }
        satisfy Eql/Lawful(Doc) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Rose(A)) { .. }
        satisfy Cmp(Doc) { .. }
        satisfy Ord(Doc) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Rose(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(Rose(A)) { .. }
        satisfy Ord/Lawful(Doc) { .. }
        satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(Rose(A)) { .. }
        def _roses(a: Rose(Doc), b: Rose(Doc)) -> Eq()(Ord/ord(b, a), Ordering/flip(Ord/ord(a, b))) => flipped(a, b);
        def _one_rose(a: Rose(Doc), b: Rose(Doc), h: Eq()(Ord/ord(a, b), Ordering/eq())) -> Eq()(a, b) =>
            tied(a, b, h);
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
            def reversed(x: Two, y: Two) -> Ordering =>
                match x
                | low() => match y | low() => Ordering/eq() | high() => Ordering/gt() end
                | high() => match y | low() => Ordering/lt() | high() => Ordering/eq() end
                end;
            satisfy Cmp(Two) { .. }
            satisfy Ord(Two) { ord = reversed }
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

/// The laws of an order tie `<` and `<=` to its `ord`, and are proved of what a derived `Cmp` computes. A written one that computes the same is accepted beside derived laws, though it is another function, and one whose `lt` alone or whose `le` alone computes otherwise is refused at the laws, naming `Cmp`. The order beside it states no law, and is accepted either way.
#[test]
fn order_laws_beside_a_written_comparison_that_computes_otherwise_are_refused_naming_it() {
    let program = |lt: &str, le: &str, laws: &str| {
        fill!(
            r#"${ORDERED}
            induct Two: pub Type | low() | high() end
            satisfy Eql(Two) { .. }
            satisfy Eql/Lawful(Two) { .. }
            def rank(x: Two) -> Nat => match x | low() => 0 | high() => 1 end;
            def written(x: Two, y: Two) -> Ordering =>
                Ordering/then(Nat/ord(rank(x), rank(y)), Ordering/eq());
            satisfy Cmp(Two) {
                lt(x, y) => ${lt},
                le(x, y) => ${le},
            }
            satisfy Ord(Two) { .. }
            ${laws}
            print(Bool/to_str(Two/low() < Two/high()))
            "#,
            ORDERED,
            lt,
            le,
            laws,
        )
    };
    let (lt, le) = (
        "Ordering/is_lt(written(x, y))",
        "Ordering/is_le(written(x, y))",
    );
    let laws = "satisfy Ord/Lawful(Two) { .. }";

    assert_eq!(run(&program(lt, le, laws)), b"true");
    for (lt, le, printed) in [("false", le, "false"), (lt, "true", "true")] {
        assert_eq!(run(&program(lt, le, "")), printed.as_bytes());
        let report = error(&program(lt, le, laws));
        assert!(
            report.contains("`Ord/Lawful` cannot be derived for Two")
                && report.contains("its `Cmp` is not the one a derivation writes")
                && report.contains("derive its `Cmp` with `{ .. }`, or write the body"),
            "{report}"
        );
    }
}

/// The laws of an order are of one dictionary, so they prove nothing of another at its type: the registered laws of `Nat` are no laws of its reversed order, whether a call leaves them out or asks for them by `use _`, and laws written of that order are.
#[test]
fn the_laws_of_one_order_prove_nothing_of_another() {
    let program = |declared: &str| {
        fill!(
            r#"${ORDERED}
            def compared: Cmp(Nat) = Cmp { lt(a, b) => b < a, le(a, b) => b <= a };
            def reverse: Ord(Nat) = Ord { use _, use compared, ord(a, b) => Ord/ord(b, a) };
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
        def laws: Ord/Lawful(Nat, use reverse) =
            Ord/Lawful {
                flips(a, b) => Ord/Lawful/flips(b, a),
                trans(a, b, c, p, q) => Ord/Lawful/trans(c, b, a, q, p),
                eq(a, b, h) => Eq/sym(Ord/Lawful/eq(b, a, h)),
                is_lt(a, b) => Ord/Lawful/is_lt(b, a),
                is_le(a, b) => Ord/Lawful/is_le(b, a) };
        def _f(a: Nat, b: Nat) -> ${flipped} => flipped(@Nat, use reverse, use laws, a, b);
        "#,
        flipped,
    );

    assert_eq!(run(&program(&own)), b"ok");
    for call in [
        "flipped(@Nat, use reverse, a, b)",
        "flipped(@Nat, use reverse, use _, a, b)",
    ] {
        let report = error(&program(&fill!(
            "def _f(a: Nat, b: Nat) -> ${flipped} => ${call};",
            flipped,
            call,
        )));
        assert!(
            report.contains("wanted: `Ord/Lawful(Nat, use reverse)`")
                && report.contains("needed by `flipped` for its 2nd `use` premise"),
            "{call}\n{report}"
        );
    }
}

/// A payload's order laws are asked of its own type, beside the order they are of: where the type has an order and no laws the refusal names the laws at that payload, and where it is a variable of the telescope, the premise to add. There the telescope holds the laws of `A`'s equality, which the laws of `Held(A)`'s order hold beneath them, so the one missing is the order's.
#[test]
fn a_payload_without_order_laws_is_reported_against_the_payload() {
    let program = |payload: &str, laws: &str| {
        fill!(
            r#"${ORDERED}
            induct Inner: pub Type | inner(Nat) end
            satisfy Eql(Inner) { .. }
            satisfy Eql/Lawful(Inner) { .. }
            satisfy Cmp(Inner) { .. }
            satisfy Ord(Inner) { .. }
            ${payload}
            induct Held(A: Type): pub Type | held(A, Inner) end
            satisfy (@A: Type, use Eql(A)) -> Eql(Held(A)) { .. }
            satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Held(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Cmp(Held(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Ord(Held(A)) { .. }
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
            && report.contains("needed by `Held/held` for the 2nd payload"),
        "{report}"
    );
    let report = error(&program(lawful, ", use Eql/Lawful(A)"));
    assert!(
        report.contains("wanted: `Ord/Lawful(A)`")
            && report.contains(
                "needed by `Held/held` for the 1st payload — add `use Ord/Lawful(A)` to the telescope"
            ),
        "{report}"
    );
}

/// Laws are held to the order they are of where they are declared: an `ord` that answers `lt` both ways round has no proof that it flips, and one that ties two constructors has no proof that they are one. Each refused program breaks the one law and proves the others. The order alone is asked for no law, and laws that write some of theirs are refused for the ones they leave out.
#[test]
fn laws_an_order_breaks_are_refused_where_they_are_declared() {
    let program = |ord: &str, flips: &str, carries: &str, tied: &str| {
        fill!(
            r#"
            use /std/{Bool, Eq, print}
            use /std/{Ordering}
            use /std/Bool/{True}
            use /std/ops/{Cmp, Eql, Ord}
            induct Side: Type | left() | right() end
            satisfy Eql(Side) { .. }
            satisfy Eql/Lawful(Side) { .. }
            def ord(a: Side, b: Side) -> Ordering =>
                ${ord};
            satisfy Cmp(Side) {
                lt(a, b) => Ordering/is_lt(ord(a, b)),
                le(a, b) => Ordering/is_le(ord(a, b)),
            }
            satisfy Ord(Side) {
                ord = ord,
            }
            satisfy Ord/Lawful(Side) {
                flips(a, b) =>
                    ${flips},
                trans(a, b, c, p, q) =>
                    ${carries},
                eq(a, b, h) =>
                    ${tied},
                is_lt(_, _) => Eq/refl(),
                is_le(_, _) => Eq/refl(),
            }
            print("ok")
            "#,
            ord,
            flips,
            carries,
            tied
        )
    };
    let by_cases = |left_right: &str, right_left: &str| {
        fill!(
            r#"match a
                | left() => match b | left() => Ordering/eq() | right() => Ordering/${left_right}() end
                | right() => match b | left() => Ordering/${right_left}() | right() => Ordering/eq() end
                end"#,
            left_right,
            right_left
        )
    };
    let every_case = r#"match a
                    | left() => match b | left() => Eq/refl() | right() => Eq/refl() end
                    | right() => match b | left() => Eq/refl() | right() => Eq/refl() end
                    end"#;
    let across = r#"match a
                    | left() => match c | left() => True/qed() | right() => True/qed() end
                    | right() =>
                        match b
                        | left() => match p end
                        | right() => match c | left() => match q end | right() => True/qed() end
                        end
                    end"#;
    let apart = r#"match a
                    | left() => match b | left() => Eq/refl() | right() => match h end end
                    | right() => match b | left() => match h end | right() => Eq/refl() end
                    end"#;

    let lawful = program(&by_cases("lt", "gt"), every_case, across, apart);
    assert_eq!(run(&lawful), b"ok");

    // `lt` both ways round: it carries across any middle side and ties no two, and the case of `flips` at two different sides asks that `lt` be `gt`.
    let unflipped = program(
        &by_cases("lt", "lt"),
        every_case,
        r#"match a
                    | left() => match c | left() => True/qed() | right() => True/qed() end
                    | right() => match c | left() => True/qed() | right() => True/qed() end
                    end"#,
        apart,
    );
    let report = error(&unflipped);
    assert!(
        report.contains("type mismatch")
            && report.contains("expected: `Eq(@Ordering)(Ord/ord(@Side, Side/right(), Side/left()), Ordering/flip(Ord/ord(@Side, Side/left(), Side/right())))`")
            && report.contains("`Ordering/lt()` and `Ordering/gt()` differ, with `Ordering/flip` unfolded"),
        "{report}"
    );

    // `eq` at every pair: it flips and carries across, and two different sides are tied and are not one.
    let conflating = program("Ordering/eq()", "Eq/refl()", "True/qed()", every_case);
    let report = error(&conflating);
    assert!(
        report.contains("type mismatch")
            && report.contains("expected: `Eq(@Side)(Side/left(), Side/right())`"),
        "{report}"
    );

    let lawless = |laws: &str| {
        fill!(
            r#"
            use /std/{Bool, Eq, print}
            use /std/{Ordering}
            use /std/ops/{Cmp, Eql, Ord}
            induct Side: Type | left() | right() end
            satisfy Eql(Side) { .. }
            satisfy Eql/Lawful(Side) { .. }
            satisfy Cmp(Side) { lt(_, _) => false, le(_, _) => true }
            satisfy Ord(Side) { ord(_, _) => Ordering/eq() }
            ${laws}
            print("ok")
            "#,
            laws
        )
    };
    assert_eq!(run(&lawless("")), b"ok");
    let report = error(&lawless(
        "satisfy Ord/Lawful(Side) { flips(_, _) => Eq/refl() }",
    ));
    assert!(
        report.contains("method count mismatch")
            && report.contains("missing: `trans`, `eq`, `is_lt`, `is_le`"),
        "{report}"
    );
}
