//! Derived `Hash/Key`: a key's law proved of the derived order and the derived encoding, a struct's, an inductive's and a key's under a premise, a payload's own key, a family's that holds itself, a mutual group's, and the refusal of a key whose order or encoding is not the one a derivation writes.

use {crate::test_support::*, curios_common::fill};

// --- What a derived key proves: that the derived order of two values is the order of their derived encodings. ---

/// A struct of a text and a number keys a map with no written proof, and the map walks its keys in their order: by the text, a text that begins a longer one first, and then by the number.
#[test]
fn a_struct_derives_its_key_and_a_map_walks_its_keys_in_their_order() {
    let source = r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        struct Pair: pub Type { s: Str, n: Nat }
        satisfy Eql(Pair) { .. }
        satisfy Eql/Lawful(Pair) { .. }
        satisfy Cmp(Pair) { .. }
        satisfy Ord(Pair) { .. }
        satisfy Ord/Lawful(Pair) { .. }
        satisfy Hash(Pair) { .. }
        satisfy Hash/Key(Pair) { .. }
        let m = Map/of_list([
            (Pair { s = "b", n = 1 }, "4"),
            (Pair { s = "ab", n = 1 }, "3"),
            (Pair { s = "a", n = 2 }, "2"),
            (Pair { s = "a", n = 1 }, "1")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2 3 4");
}

/// An inductive's key orders its constructors by their declaration and then their payloads, an enumeration's case among them, so a map of its values walks them that way.
#[test]
fn an_inductive_derives_its_key_its_constructors_first_and_then_their_payloads() {
    let source = r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Shape: pub Type | dot() | line(Nat) | square(Nat, Nat) end
        satisfy Eql(Shape) { .. }
        satisfy Eql/Lawful(Shape) { .. }
        satisfy Cmp(Shape) { .. }
        satisfy Ord(Shape) { .. }
        satisfy Ord/Lawful(Shape) { .. }
        satisfy Hash(Shape) { .. }
        satisfy Hash/Key(Shape) { .. }
        let m = Map/of_list([
            (Shape/square(1, 1), "5"),
            (Shape/line(2), "3"),
            (Shape/dot(), "1"),
            (Shape/line(1), "2"),
            (Shape/square(0, 9), "4")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2 3 4 5");
}

/// An enumeration's key orders its cases by their declaration, past the sixteenth as before it, where a position's encoding takes a second byte.
#[test]
fn an_enumeration_derives_its_key_and_a_map_walks_its_cases_in_their_order() {
    let cases = (0..20)
        .map(|case| fill!("k${case}()", case))
        .collect::<Vec<_>>();
    let entries = [19, 3, 16, 0, 15, 17]
        .map(|case| fill!("(Case/k${case}(), \"${case}\")", case))
        .join(", ");
    let source = fill!(
        r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Case: pub Type | ${cases} end
        satisfy Eql(Case) { .. }
        satisfy Eql/Lawful(Case) { .. }
        satisfy Cmp(Case) { .. }
        satisfy Ord(Case) { .. }
        satisfy Ord/Lawful(Case) { .. }
        satisfy Hash(Case) { .. }
        satisfy Hash/Key(Case) { .. }
        print(Str/join(Map/values(Map/of_list([${entries}])), " "))
        "#,
        cases = cases.join(" | "),
        entries
    );

    assert_eq!(run(&source), b"0 3 15 16 17 19");
}

/// A key under a premise asks its payload's key of the telescope, and its order and encoding resolve through that premise's edges.
#[test]
fn a_key_derives_under_a_premise_on_its_payloads_type() {
    let source = r#"
        use /std/{Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Box(A: Type): pub Type | wrap(A) end
        satisfy (@A: Type, use Eql(A)) -> Eql(Box(A)) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(Box(A)) { .. }
        satisfy (@A: Type, use Hash(A)) -> Hash(Box(A)) { .. }
        satisfy (@A: Type, use Hash/Key(A)) -> Hash/Key(Box(A)) { .. }
        let m = Map/of_list([(Box/wrap("b"), "2"), (Box/wrap("a"), "1")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2");
}

/// A family that holds itself derives its key: a recursive payload's part is the key's own law, read through the witness's own entry, whose superclasses read there as the registered order and encoding.
#[test]
fn an_inductive_that_holds_itself_derives_its_key() {
    let source = r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Tree: pub Type | leaf(Nat) | node(Tree, Tree) end
        satisfy Eql(Tree) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Ord(Tree) { .. }
        satisfy Ord/Lawful(Tree) { .. }
        satisfy Hash(Tree) { .. }
        satisfy Hash/Key(Tree) { .. }
        let m = Map/of_list([
            (Tree/node(Tree/leaf(1), Tree/leaf(0)), "3"),
            (Tree/node(Tree/leaf(0), Tree/leaf(9)), "2"),
            (Tree/leaf(5), "1")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2 3");
}

/// And so does one that holds itself through another key's type: the payload's part is `Box`'s key at the family, its premise the witness's own entry.
#[test]
fn a_family_holding_itself_through_another_keys_type_derives_its_key() {
    let source = r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Box(A: Type): pub Type | wrap(A) end
        satisfy (@A: Type, use Eql(A)) -> Eql(Box(A)) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(Box(A)) { .. }
        satisfy (@A: Type, use Hash(A)) -> Hash(Box(A)) { .. }
        satisfy (@A: Type, use Hash/Key(A)) -> Hash/Key(Box(A)) { .. }
        induct Tree: pub Type | leaf(Nat) | node(Box(Tree)) end
        satisfy Eql(Tree) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Ord(Tree) { .. }
        satisfy Ord/Lawful(Tree) { .. }
        satisfy Hash(Tree) { .. }
        satisfy Hash/Key(Tree) { .. }
        let m = Map/of_list([
            (Tree/node(Box/wrap(Tree/leaf(1))), "3"),
            (Tree/node(Box/wrap(Tree/leaf(0))), "2"),
            (Tree/leaf(5), "1")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2 3");
}

/// And so do the two families of a mutual group: a payload of the other family is the other's key, whose order one member's reads through its sibling, a call conversion opens as it opens two functions' calls.
#[test]
fn the_families_of_a_mutual_group_derive_their_keys() {
    let source = r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Tree: pub Type | leaf(Nat) | node(Forest) end
        induct Forest: pub Type | nil() | cons(Tree, Forest) end
        satisfy Eql(Tree) { .. }
        satisfy Eql(Forest) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Eql/Lawful(Forest) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Cmp(Forest) { .. }
        satisfy Ord(Tree) { .. }
        satisfy Ord(Forest) { .. }
        satisfy Ord/Lawful(Tree) { .. }
        satisfy Ord/Lawful(Forest) { .. }
        satisfy Hash(Tree) { .. }
        satisfy Hash(Forest) { .. }
        satisfy Hash/Key(Tree) { .. }
        satisfy Hash/Key(Forest) { .. }
        let m = Map/of_list([
            (Tree/node(Forest/cons(Tree/leaf(1), Forest/nil())), "4"),
            (Tree/node(Forest/cons(Tree/leaf(0), Forest/cons(Tree/leaf(9), Forest/nil()))), "3"),
            (Tree/node(Forest/nil()), "2"),
            (Tree/leaf(5), "1")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2 3 4");
}

// --- Refusals. ---

/// A payload's part is its own key's law, so a payload whose type orders and encodes but keys nothing is reported against that payload.
#[test]
fn a_payload_with_no_key_is_reported_against_the_payload() {
    let source = r#"
        use /std/{Nat, Hash}
        use /std/ops/{Cmp, Eql, Ord}
        struct Inner: pub Type { n: Nat }
        satisfy Eql(Inner) { .. }
        satisfy Eql/Lawful(Inner) { .. }
        satisfy Cmp(Inner) { .. }
        satisfy Ord(Inner) { .. }
        satisfy Ord/Lawful(Inner) { .. }
        satisfy Hash(Inner) { .. }
        struct Held: pub Type { kept: Inner }
        satisfy Eql(Held) { .. }
        satisfy Eql/Lawful(Held) { .. }
        satisfy Cmp(Held) { .. }
        satisfy Ord(Held) { .. }
        satisfy Ord/Lawful(Held) { .. }
        satisfy Hash(Held) { .. }
        satisfy Hash/Key(Held) { .. }
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains("Hash/Key") && report.contains("kept"),
        "{report}"
    );
}

/// A derived key reads the order and the encoding its key resolves before it writes its law, and each is a superclass of `Hash/Key`: a type with neither is told the one it lacks as a written key's superclass is, and never as an argument of a call the reader wrote.
#[test]
fn a_key_lacking_a_superclass_is_told_it_as_a_written_key_s_is() {
    let program = |witnesses: &str| {
        fill!(
            r#"
            use /std/{Nat, Hash}
            use /std/ops/{Cmp, Eql, Ord}
            induct Colour: pub Type | red() | green() end
            satisfy Eql(Colour) { .. }
            ${witnesses}
            satisfy Hash/Key(Colour) { .. }
            /std/print("")
            "#,
            witnesses
        )
    };

    let unordered = error(&program(""));
    assert!(
        unordered
            .contains("wanted: `Ord(Colour)`\n│  needed by `Hash/Key` for its `Ord` superclass"),
        "{unordered}"
    );

    let unencoded = error(&program(
        "satisfy Cmp(Colour) { .. } satisfy Ord(Colour) { .. }",
    ));
    assert!(
        unencoded
            .contains("wanted: `Hash(Colour)`\n│  needed by `Hash/Key` for its `Hash` superclass"),
        "{unencoded}"
    );
}

/// A derived key's law is proved of the order a derivation writes, so a key over a written order that compares otherwise, here the declaration's reversed, is refused at its `satisfy`, naming the order.
#[test]
fn a_key_over_a_written_order_is_refused_naming_the_order() {
    let source = r#"
        use /std/{Hash, Ordering, Eq}
        use /std/ops/{Cmp, Eql, Ord}
        induct Two: pub Type | low() | high() end
        satisfy Eql(Two) { .. }
        satisfy Eql/Lawful(Two) { .. }
        def reversed(x: Two, y: Two) -> Ordering =>
            match x
            | low() => match y | low() => Ordering/eq() | high() => Ordering/gt() end
            | high() => match y | low() => Ordering/lt() | high() => Ordering/eq() end
            end;
        satisfy Cmp(Two) {
            lt(x, y) => Ordering/is_lt(reversed(x, y)),
            le(x, y) => Ordering/is_le(reversed(x, y)),
        }
        satisfy Ord(Two) {
            ord = reversed,
        }
        satisfy Ord/Lawful(Two) {
            flips(x, y) =>
                match x
                | low() => match y | low() => Eq/refl() | high() => Eq/refl() end
                | high() => match y | low() => Eq/refl() | high() => Eq/refl() end
                end,
            trans(x, y, z, p, q) =>
                match x
                | high() => match z | low() => /std/Bool/True/qed() | high() => /std/Bool/True/qed() end
                | low() =>
                    match z
                    | low() => /std/Bool/True/qed()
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
        satisfy Hash(Two) { .. }
        satisfy Hash/Key(Two) { .. }
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains("`Hash/Key` cannot be derived for Two")
            && report.contains("its `Ord` is not the one a derivation writes")
            && report.contains("derive its `Ord` with `{ .. }`, or write the body"),
        "{report}"
    );
}

/// And so is a key over a written encoding that writes otherwise, naming the encoding.
#[test]
fn a_key_over_a_written_encoding_is_refused_naming_the_encoding() {
    let source = r#"
        use /std/{Hash}
        use /std/ops/{Cmp, Eql, Ord}
        induct Two: pub Type | low() | high() end
        satisfy Eql(Two) { .. }
        satisfy Eql/Lawful(Two) { .. }
        satisfy Cmp(Two) { .. }
        satisfy Ord(Two) { .. }
        satisfy Ord/Lawful(Two) { .. }
        satisfy Hash(Two) {
            hash(t) => match t | low() => 0x[0x2] | high() => 0x[0x1] end,
        }
        satisfy Hash/Key(Two) { .. }
        /std/print("")
        "#;

    let report = error(source);
    assert!(
        report.contains("its `Hash` is not the one a derivation writes")
            && report.contains("derive its `Hash` with `{ .. }`, or write the body"),
        "{report}"
    );
}

/// A family that holds itself under a premise derives its key, directly or through a list, an option or a tuple, and a map walks its values in their order. There the order the key resolves and the order its derivation writes name one witness at two instances, whose levels nothing has fixed, so the two are one order only with those levels joined.
#[test]
fn a_family_that_holds_itself_under_a_premise_derives_its_key() {
    let program = |declared: &str, tail: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, List, Option, Hash, Map, print}
            use /std/ops/{Cmp, Eql, Ord}
            induct T(A: Type): pub Type ${declared} end
            satisfy (@A: Type, use Eql(A)) -> Eql(T(A)) { .. }
            satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(T(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Cmp(T(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Ord(T(A)) { .. }
            satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(T(A)) { .. }
            satisfy (@A: Type, use Hash(A)) -> Hash(T(A)) { .. }
            satisfy (@A: Type, use Hash/Key(A)) -> Hash/Key(T(A)) { .. }
            ${tail}
            "#,
            declared,
            tail,
        )
    };

    let walked = program(
        "| stop(A) | next(T(A))",
        r#"
        let m = Map/of_list([(T/next(T/stop(0)), "2"), (T/stop(5), "1")]);
        print(Str/join(Map/values(m), " "))
        "#,
    );
    assert_eq!(run(&walked), b"1 2");

    for declared in [
        "| rose(A, List(T(A)))",
        "| link(A, Option(T(A)))",
        "| last() | pair({A, T(A)})",
    ] {
        typecheck(&program(declared, "print(\"ok\")"))
            .unwrap_or_else(|report| panic!("{declared}: {report}"));
    }
}

/// Joining the levels of two operations holds no other two one: over a family that holds itself under a premise, an encoding written otherwise is refused, naming the encoding, beside the one a derivation writes, whose key is accepted.
#[test]
fn a_key_over_another_encoding_of_a_family_that_holds_itself_is_refused_naming_it() {
    let program = |stop: &str, next: &str| {
        fill!(
            r#"
            use /std/{Nat, Hash, print}
            use /std/ops/{Cmp, Eql, Ord}
            induct T(A: Type): pub Type | stop(A) | next(T(A)) end
            satisfy (@A: Type, use Eql(A)) -> Eql(T(A)) { .. }
            satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(T(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Cmp(T(A)) { .. }
            satisfy (@A: Type, use Ord(A)) -> Ord(T(A)) { .. }
            satisfy (@A: Type, use Ord(A), use Ord/Lawful(A)) -> Ord/Lawful(T(A)) { .. }
            satisfy (@A: Type, use Hash(A)) -> Hash(T(A)) {
                hash(x) =>
                    match x
                    | stop(a) => 0x[..Nat/hash(${stop}), ..Hash/hash(a)]
                    | next(r) => 0x[..Nat/hash(${next}), ..Hash/hash(r)]
                    end,
            }
            satisfy (@A: Type, use Hash/Key(A)) -> Hash/Key(T(A)) { .. }
            print("ok")
            "#,
            stop,
            next,
        )
    };

    assert_eq!(run(&program("0", "1")), b"ok");
    let report = error(&program("1", "0"));
    assert!(
        report.contains("`Hash/Key` cannot be derived for T(A)")
            && report.contains("its `Hash` is not the one a derivation writes"),
        "{report}"
    );
}

/// What a derived key reads of its superclasses is what each computes, not whether it was derived: a written encoding that writes what a derivation writes keys a derived key.
#[test]
fn a_written_encoding_that_writes_the_derived_one_keys_a_derived_key() {
    let source = r#"
        use /std/{Nat, Str, Hash, Map, print}
        use /std/ops/{Cmp, Eql, Ord}
        struct Point: pub Type { x: Nat, y: Nat }
        satisfy Eql(Point) { .. }
        satisfy Eql/Lawful(Point) { .. }
        satisfy Cmp(Point) { .. }
        satisfy Ord(Point) { .. }
        satisfy Ord/Lawful(Point) { .. }
        satisfy Hash(Point) {
            hash(p) => 0x[..Hash/delimited(Hash/hash(p.x)), ..Hash/hash(p.y)],
        }
        satisfy Hash/Key(Point) { .. }
        let m = Map/of_list([(Point { x = 1, y = 0 }, "2"), (Point { x = 0, y = 7 }, "1")]);
        print(Str/join(Map/values(m), " "))
        "#;

    assert_eq!(run(source), b"1 2");
}
