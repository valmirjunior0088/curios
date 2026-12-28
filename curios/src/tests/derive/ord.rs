//! Derived `Ord`: constructors ranked then payloads, fieldwise, a proof taking no part, and the equality its concept requires.

use crate::test_support::*;

// --- The `Ord` derivation: constructors in declaration order, then payloads lexicographically through each one's own witness. ---

#[test]
fn derived_order_ranks_constructors_then_payloads() {
    let source = r#"
        use /std/{Nat, Str, Show, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Tree: pub Type | leaf(Nat) | node(Tree, Tree) end
        satisfy Eql(Tree) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Ord(Tree) { .. }
        def show(t: Tree, u: Tree) -> Str => Str/concat(Show/show(Ord/ord(t, u)), " ");
        def entry() -> /std/Io({}) =>
            let _ = print(show(Tree/leaf(1), Tree/node(Tree/leaf(1), Tree/leaf(1))))!;
            let _ = print(show(Tree/node(Tree/leaf(1), Tree/leaf(1)), Tree/leaf(9)))!;
            let _ = print(show(Tree/leaf(1), Tree/leaf(2)))!;
            let _ = print(show(Tree/leaf(2), Tree/leaf(1)))!;
            let _ = print(show(Tree/leaf(2), Tree/leaf(2)))!;
            let _ = print(show(Tree/node(Tree/leaf(1), Tree/leaf(2)), Tree/node(Tree/leaf(1), Tree/leaf(3))))!;
            print(show(Tree/node(Tree/leaf(1), Tree/leaf(9)), Tree/node(Tree/leaf(2), Tree/leaf(0))));
        entry()
        "#;

    // A constructor outranks its declaration predecessors whatever the payloads say — `leaf(9)` is below `node(leaf(1), leaf(1))` — and within one constructor the first payload that differs decides.
    assert_eq!(run(source), b"lt gt lt gt eq lt lt ");
}

// An answer past the first difference is not computed. The second payload is a tower whose every level holds the one below it twice: built in a step a level, and compared with its equal by following each path, which at 64 levels never ends. So a comparison its first payload decides ends only where it computes no other, over a struct's fields and a constructor's payloads. The depth is read as the program runs, so the comparison is the program's and not the compiler's.
#[test]
fn an_answer_past_the_first_difference_is_not_computed() {
    let source = r#"
        use /std/{Nat, List, Io, Proc, Show, Str, print}
        use /std/ops/{Cmp, Eql, Ord}

        induct Tree: Type | leaf() | node(Tree, Tree) end
        satisfy Eql(Tree) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Ord(Tree) { .. }

        struct Fields: Type { first: Nat, second: Tree }
        satisfy Eql(Fields) { .. }
        satisfy Eql/Lawful(Fields) { .. }
        satisfy Cmp(Fields) { .. }
        satisfy Ord(Fields) { .. }

        induct Payloads: Type | both(Nat, Tree) | neither() end
        satisfy Eql(Payloads) { .. }
        satisfy Eql/Lawful(Payloads) { .. }
        satisfy Cmp(Payloads) { .. }
        satisfy Ord(Payloads) { .. }

        def tower(n: Nat) -> Tree =>
            match n | 0 => Tree/leaf() | k + 1 => let below = tower(k); Tree/node(below, below) end;

        def entry() -> Io({}) =>
            let arguments = Proc/args()!;
            let tall = tower(64 + (List/length(arguments) - List/length(arguments)));
            let fields =
                Ord/ord(Fields { first = 0, second = tall }, Fields { first = 1, second = tall });
            let payloads = Ord/ord(Payloads/both(1, tall), Payloads/both(0, tall));
            print(Str/flatten([Show/show(fields), " ", Show/show(payloads)]));

        entry()
        "#;

    assert_eq!(run(source), b"lt gt");
}

// The comparison operators dispatch through `Cmp`'s `lt` and `le`, which every `Ord` holds, so a type that derives its order compares with them, as `/std`'s derived `Month` and `Ordering` and its written tuples and unit do: a derived `lt` is strict, and `>` and `>=` read `lt` and `le` over the operands swapped. A `>` read unswapped breaks the bounds `/std` states over `>` and `>=` before any test runs, so the swap is held here by the fixture alone.
#[test]
fn every_order_answers_the_comparison_operators() {
    let source = r#"
        use /std/{Nat, Bool, Str, Ordering, print}
        use /std/time/{Month}
        use /std/ops/{Cmp, Eql, Ord}
        induct Tree: pub Type | leaf(Nat) | node(Tree, Tree) end
        satisfy Eql(Tree) { .. }
        satisfy Eql/Lawful(Tree) { .. }
        satisfy Cmp(Tree) { .. }
        satisfy Ord(Tree) { .. }
        def show(b: Bool) -> Str => Str/concat(Bool/to_str(b), " ");
        def pair: {Nat, Nat} = (1, 2);
        def entry() -> /std/Io({}) =>
            let _ = print(show(Tree/leaf(2) < Tree/leaf(2)))!;
            let _ = print(show(Month/march() <= Month/february()))!;
            let _ = print(show(Ordering/gt() > Ordering/eq()))!;
            let _ = print(show(pair >= (1, 3)))!;
            print(show(() <= ()));
        entry()
        "#;

    assert_eq!(run(source), b"false false true false true ");
}

#[test]
fn a_struct_and_a_parameterized_family_order_fieldwise() {
    let source = r#"
        use /std/{Nat, Str, Show, print}
        use /std/ops/{Cmp, Eql, Ord}
        struct Point: pub Type { x: Nat, y: Nat }
        induct Box(A: Type): pub Type | boxed(A) end
        satisfy Eql(Point) { .. }
        satisfy Eql/Lawful(Point) { .. }
        satisfy Cmp(Point) { .. }
        satisfy Ord(Point) { .. }
        satisfy (@A: Type, use Eql(A)) -> Eql(Box(A)) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(Box(A)) { .. }
        def show(@A: Type, use Ord(A), a: A, b: A) -> Str => Str/concat(Show/show(Ord/ord(a, b)), " ");
        def entry() -> /std/Io({}) =>
            let _ = print(show(Point { x = 1, y = 2 }, Point { x = 1, y = 3 }))!;
            let _ = print(show(Point { x = 2, y = 0 }, Point { x = 1, y = 9 }))!;
            let _ = print(show(Point { x = 1, y = 2 }, Point { x = 1, y = 2 }))!;
            print(show(Box/boxed(Point { x = 1, y = 1 }), Box/boxed(Point { x = 1, y = 2 })));
        entry()
        "#;

    assert_eq!(run(source), b"lt gt eq lt ");
}

// A family with a parameter and a constructor of no fields derives its order: the derived laws match one value under another's arm, and a scrutinee an outer arm solved to `T/a(A)` is its own case, which records no equation, rather than an identity that answered itself until the certifier's budget ran out.
#[test]
fn a_parameterized_family_with_a_constructor_of_no_fields_derives_its_order() {
    let source = r#"
        use /std/{Nat, Str, Show, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct T(A: Type): pub Type | a() | b(A) end
        satisfy (@A: Type, use Eql(A)) -> Eql(T(A)) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(T(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(T(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(T(A)) { .. }
        def show(a: T(Nat), b: T(Nat)) -> Str => Str/concat(Show/show(Ord/ord(a, b)), " ");
        def entry() -> /std/Io({}) =>
            let _ = print(show(T/a(), T/b(1)))!;
            let _ = print(show(T/b(2), T/b(1)))!;
            print(show(T/a(), T/a()));
        entry()
        "#;

    assert_eq!(run(source), b"lt gt eq ");
}

// A family nested through a witness over `use Ord(A)` alone derives its order: `Box`'s witness builds its superclass from the `Eql` inside its premise and publishes how it applies that premise, so `Forest`'s, comparing its children through `Box`'s, descends.
#[test]
fn a_family_nested_through_a_witness_over_its_order_alone_derives_its_order() {
    let source = r#"
        use /std/{Str, Show, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Box(A: Type): pub Type | boxed(A) end
        induct Forest: pub Type | none() | some(Box(Forest)) end
        satisfy (@A: Type, use Eql(A)) -> Eql(Box(A)) { .. }
        satisfy (@A: Type, use Eql(A), use Eql/Lawful(A)) -> Eql/Lawful(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Cmp(Box(A)) { .. }
        satisfy (@A: Type, use Ord(A)) -> Ord(Box(A)) { .. }
        satisfy Eql(Forest) { .. }
        satisfy Eql/Lawful(Forest) { .. }
        satisfy Cmp(Forest) { .. }
        satisfy Ord(Forest) { .. }
        def show(a: Forest, b: Forest) -> Str => Str/concat(Show/show(Ord/ord(a, b)), " ");
        def entry() -> /std/Io({}) =>
            let _ = print(show(Forest/none(), Forest/some(Box/boxed(Forest/none()))))!;
            print(show(Forest/some(Box/boxed(Forest/none())), Forest/some(Box/boxed(Forest/none()))));
        entry()
        "#;

    assert_eq!(run(source), b"lt eq ");
}

#[test]
fn proofs_and_implicit_payloads_take_no_part_in_ordering() {
    // A proof contributes no piece, which under a first-difference-wins fold is exactly what answering `eq` would be; an implicit index is fixed by the payloads it indexes and is never named.
    let source = r#"
        use /std/{Nat, Str, Eq, Show, print}
        use /std/ops/{Cmp, Eql, Ord}
        induct Certified: pub Type | cert(n: Nat, proof: Eq()(n, n)) end
        satisfy Eql(Certified) { .. }
        satisfy Eql/Lawful(Certified) { .. }
        satisfy Cmp(Certified) { .. }
        satisfy Ord(Certified) { .. }
        def show(a: Certified, b: Certified) -> Str => Str/concat(Show/show(Ord/ord(a, b)), " ");
        def entry() -> /std/Io({}) =>
            let _ = print(show(Certified/cert(1, Eq/refl()), Certified/cert(2, Eq/refl())))!;
            print(show(Certified/cert(2, Eq/refl()), Certified/cert(2, Eq/refl())));
        entry()
        "#;

    assert_eq!(run(source), b"lt eq ");
}

#[test]
fn an_order_derivation_needs_the_equality_its_concept_requires() {
    // `Ord`'s superclass slot is left unfilled by the derived record, so resolution asks for it exactly as it would for a written literal that omitted it — and reports at the declaration when it is missing, the superclass spelled as its reader reaches it: `Eql` is in scope here by its path alone.
    let source = r#"
        use /std/{Nat, print} use /std/ops/{Ord}
        induct Colour: pub Type | red() | green(Nat) end
        satisfy Ord(Colour) { .. }
        print("")
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "wanted: `/std/ops/Eql(Colour)`\n│  needed by `Ord` for its `/std/ops/Eql` superclass"
        ),
        "{report}"
    );
    assert!(report.contains("satisfy Ord(Colour) { .. }"), "{report}");
}

#[test]
fn the_standard_library_derives_order_for_ordering() {
    // `/std/Ordering` carries the one derived `Ord` witness in the prelude, which is what exercises the derivation's scheduler edges: they matter only within a unit, and a program compiled against `/std` is a unit of its own.
    let source = r#"
        use /std/{Str, Ordering, Show, print} use /std/ops/{Ord}
        def show(a: Ordering, b: Ordering) -> Str => Str/concat(Show/show(Ord/ord(a, b)), " ");
        def entry() -> /std/Io({}) =>
            let _ = print(show(Ordering/lt(), Ordering/eq()))!;
            let _ = print(show(Ordering/gt(), Ordering/eq()))!;
            print(show(Ordering/eq(), Ordering/eq()));
        entry()
        "#;

    assert_eq!(run(source), b"lt gt eq ");
}
