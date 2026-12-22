//! Filling a concept's fields explicitly: `use` entries, superclass slots, and literal spreads.

use crate::test_support::*;

// An explicit `use <term>` fill in a concept literal overrides table resolution for that field: the flipped equality rides inside the `Ord2` value, while the registered witness is untouched. The superclass field is anonymous, so the override is observed by resolution — with `o` in instance scope, the omitted `Eq2(Nat)` goal projects its superclass (the flipped equality), taking precedence over the global table.
#[test]
fn use_entry_fills_a_concept_field_explicitly() {
    let source = r#"
        use /std/{Nat, Bool, Str, Ordering}
        pub concept Eq2(A : Type) : pub Type {
            eq2(A, A) -> Bool
        }
        pub concept Ord2(A : Type) : pub Type {
            use Eq2(A),
            cmp2(A, A) -> Ordering
        }
        satisfy Eq2(Nat) {
            eq2(a, b) => a == b
        }
        let flipped : Eq2(Nat) = Eq2 { eq2(a, b) => false };
        let o : Ord2(Nat) = Ord2 { use flipped, cmp2(a, b) => Ordering/lt() };
        pub let observe(use Ord2(Nat)) -> Bool => Eq2/eq2(1, 1);
        /std/print(Bool/to_str(observe(use o)))
        "#;

    assert_eq!(run(source), b"false");
}

// A witness body is not a concept literal in this one respect: it never writes a superclass slot. Written, the registered `Ord(Mine)` would carry an `Eql(Mine)` other than the registered one, and `==` on one type would be one dictionary through the table and another through the witness's own projection — two implicit resolutions of one goal, which is what global coherence exists to rule out, and a law read through one would say nothing of the other. The refusal names the rule, so a fixture broken some other way cannot pass for it.
#[test]
fn a_witness_never_writes_its_superclass_slot() {
    let source = r#"
        use /std/{print, Str, Bool, Ordering}
        use /std/ops/{Eql, Ord}
        induct Mine: pub Type | a() | b() end
        satisfy Eql(Mine) { .. }
        satisfy Eql/Lawful(Mine) { .. }
        let other: Eql(Mine) =
            Eql { eql(x, y) => x == y };
        satisfy Ord(Mine) {
            use other,
            ord(x, y) => Ordering/eq(),
        }
        print("no")
        "#;

    let message = error(source);
    assert!(
        message.contains("a witness never writes a superclass slot"),
        "got: {message}"
    );
}

// The control, differing in the omitted slot alone: resolution fills it with the registered `Eql(Mine)`, so the table and the superclass projection of a local `Ord(A)` are one witness and answer alike.
#[test]
fn a_superclass_reads_alike_through_the_table_and_through_a_witness() {
    let source = r#"
        use /std/{print, Str, Bool, Ordering}
        use /std/ops/{Cmp, Eql, Ord}
        induct Mine: pub Type | a() | b() end
        satisfy Eql(Mine) { .. }
        satisfy Eql/Lawful(Mine) { .. }
        satisfy Cmp(Mine) { .. }
        and Ord(Mine) { .. }
        let via_table(x: Mine, y: Mine) -> Bool => x == y;
        let via_super(@A: Type, use Ord(A), x: A, y: A) -> Bool => x == y;
        print(Str/concat(
            Bool/to_str(via_table(Mine/a(), Mine/b())),
            Bool/to_str(via_super(Mine/a(), Mine/b()))))
        "#;

    assert_eq!(run(source), b"falsefalse");
}

// A superclass field is anonymous, so its concept's former field name is not a label: assigning it is a plain unknown-method error, a concept's entries being its methods, with no special `use`-field diagnostic (`Equal`'s superclass is reached by resolution, never by name).
#[test]
fn labeled_fill_of_a_former_superclass_is_unknown() {
    let source = r#"
        use /std/{Nat, Bool, Str, Ordering}
        pub concept Eq4(A : Type) : pub Type {
            eq4(A, A) -> Bool
        }
        pub concept Ord4(A : Type) : pub Type {
            use Eq4(A),
            cmp4(A, A) -> Ordering
        }
        satisfy Eq4(Nat) {
            eq4(a, b) => a == b
        }
        let bad : Ord4(Nat) = Ord4 { eq4 = Eq4 { eq4(a, b) => a == b } };
        /std/print("no")
        "#;

    let message = error(source);
    assert!(message.contains("`eq4`"), "got: {message}");
    assert!(message.contains("has no method `eq4`"), "got: {message}");
}

// `use` entries are rejected outside concept literals, and one written past the concept's last edge has no slot.
#[test]
fn misplaced_use_entries_are_errors() {
    let non_concept = r#"
        use /std/{Nat, Str}
        pub struct Pair : pub Type { fst : Nat, snd : Nat }
        let p = Pair { use 1, snd = 2 };
        /std/print("no")
        "#;
    assert!(error(non_concept).contains("not a concept"));

    let surplus = r#"
        use /std/{Nat, Bool, Str, Ordering}
        pub concept Eq5(A : Type) : pub Type {
            eq5(A, A) -> Bool
        }
        pub concept Ord5(A : Type) : pub Type {
            use Eq5(A),
            cmp5(A, A) -> Ordering
        }
        satisfy Eq5(Nat) {
            eq5(a, b) => a == b
        }
        let twice : Ord5(Nat) = Ord5 {
            use Eq5 { eq5(a, b) => a == b },
            use Eq5 { eq5(a, b) => a == b },
            cmp5(a, b) => Ordering/lt()
        };
        /std/print("no")
        "#;
    assert!(error(surplus).contains("this `use` member has no slot"));
}

// An omitted superclass field inside a *premised* witness resolves through the local `use` premise (resolution's local step), not the table: the element equality is the premise's, threaded structurally.
#[test]
fn omitted_superclass_resolves_from_a_premise() {
    let source = r#"
        use /std/{Nat, Bool, Str, Ordering, List}
        pub concept Eq6(A : Type) : pub Type {
            eq6(A, A) -> Bool
        }
        pub concept Ord6(A : Type) : pub Type {
            use Eq6(A),
            cmp6(A, A) -> Ordering
        }
        satisfy Eq6(Nat) {
            eq6(a, b) => a == b
        }
        satisfy (@A : Type, use Eq6(A)) -> Eq6(List(A)) {
            eq6(a, b) => List/length(a) == List/length(b)
        }
        satisfy (@A : Type, use Ord6(A)) -> Ord6(List(A)) {
            cmp6(a, b) => Ordering/lt()
        }
        satisfy Ord6(Nat) {
            cmp6(a, b) => Ordering/lt()
        }
        pub let same(@A : Type, use Ord6(A), x : A, y : A) -> Bool => Eq6/eq6(x, y);
        let l : List(Nat) = [1, 2];
        /std/print(Bool/to_str(same(l, l)))
        "#;

    assert_eq!(run(source), b"true");
}

// A spread in a concept literal *copies* the anonymous superclass field from the base rather than re-resolving it: `o` carries the flipped (always false) equality, and the update must preserve it — table resolution would find the registered `Eq2(Nat)` and answer true.
#[test]
fn concept_literal_spread_copies_superclass() {
    let source = r#"
        use /std/{Nat, Bool, Str, Ordering}
        pub concept Eq2(A : Type) : pub Type {
            eq2(A, A) -> Bool
        }
        pub concept Ord2(A : Type) : pub Type {
            use Eq2(A),
            cmp2(A, A) -> Ordering
        }
        satisfy Eq2(Nat) {
            eq2(a, b) => a == b
        }
        let flipped : Eq2(Nat) = Eq2 { eq2(a, b) => false };
        let o : Ord2(Nat) = Ord2 { use flipped, cmp2(a, b) => Ordering/lt() };
        let o2 : Ord2(Nat) = Ord2 { ..o, cmp2(a, b) => Ordering/gt() };
        pub let observe(use Ord2(Nat)) -> Bool => Eq2/eq2(1, 1);
        /std/print(Bool/to_str(observe(use o2)))
        "#;

    assert_eq!(run(source), b"false");
}

// An explicit `use <term>` entry after the spread still overrides the superclass, while the plain fields copy across.
#[test]
fn concept_literal_spread_use_override() {
    let source = r#"
        use /std/{Nat, Bool, Str, Ordering}
        pub concept Eq2(A : Type) : pub Type {
            eq2(A, A) -> Bool
        }
        pub concept Ord2(A : Type) : pub Type {
            use Eq2(A),
            cmp2(A, A) -> Ordering
        }
        let flipped : Eq2(Nat) = Eq2 { eq2(a, b) => false };
        let straight : Eq2(Nat) = Eq2 { eq2(a, b) => true };
        let o : Ord2(Nat) = Ord2 { use flipped, cmp2(a, b) => Ordering/lt() };
        let o2 : Ord2(Nat) = Ord2 { ..o, use straight };
        pub let observe(use Ord2(Nat)) -> Bool => Eq2/eq2(1, 1);
        /std/print(Bool/to_str(observe(use o2)))
        "#;

    assert_eq!(run(source), b"true");
}

// A `use` entry after a spread is still only legal in concept literals.
#[test]
fn concept_literal_spread_use_on_non_concept_rejected() {
    let source = r#"
        use /std/{Nat}
        pub struct Pair(A : Type, B : Type) : pub Type { fst : A, snd : B }
        let p : Pair(Nat, Nat) = Pair { fst = 1, snd = 2 };
        let bad = Pair { ..p, use 1 };
        /std/print("no")
        "#;

    assert!(error(source).contains("not a concept"));
}

// Concepts whose method types name one another's dictionaries are declared as one group, exactly as structures are: their formers lower to one recursive item. The dictionaries sit in result positions, each held through a family, as a structure group's are — a dictionary left of an arrow is a negative occurrence, and positivity refuses it as it would for an inductive, and one in a bare result reaches its own concept through what eta applies and projects, which the refusal beside the control is. `a` is a recursive value: `back` closes over it under a lambda, which is a knot forced by need, and `Later` has a case that holds nothing, so its type has a value without the knot.
#[test]
fn a_concept_group_may_name_one_anothers_dictionaries() {
    let source = r#"
        use /std/{Nat}
        induct Later(X : Type) : pub Type | later(X) | gone() end
        concept A(T : Type) : pub Type { fa(T) -> Later(B(T)) }
        and B(T : Type) : pub Type { fb(T) -> Nat, back(T) -> Later(A(T)) }
        let a : A(Nat) = A { fa(x) => Later/later(B { fb(y) => x + y, back(y) => Later/later(a) }) };
        let total : Nat =
            match A/fa(@_, use a, 1)
            | later(b) =>
                match B/back(@_, use b, 0)
                | later(back) =>
                    match A/fa(@_, use back, 10)
                    | later(again) => B/fb(@_, use b, 2) + B/fb(@_, use again, 5)
                    | gone() => 0
                    end
                | gone() => 0
                end
            | gone() => 0
            end;
        /std/print(Nat/to_str(total))
        "#;
    let bare = source
        .replacen("fa(T) -> Later(B(T))", "fa(T) -> B(T)", 1)
        .replacen("back(T) -> Later(A(T))", "back(T) -> A(T)", 1);

    assert_eq!(run(source), b"18");
    assert!(error(&bare).contains("holds itself"));
}

// A hidden member takes no position where a value is read. Over a concept value `.0` is the first method and a positional pattern field binds it, in a `let`, an arm and a parameter alike: the edge ahead of it is no part of the count, as it is none of a literal's.
#[test]
fn a_concept_value_is_read_past_its_edges() {
    let source = r#"
        use /std/{Nat, Str, print}
        concept Base(A : Type) : pub Type { base(A) -> Str }
        concept Over(A : Type) : pub Type { use Base(A), over(A) -> Str }
        satisfy Base(Nat) { base(n) => "base" }
        let by_position(dict : Over(Nat), n : Nat) -> Str => dict.0(n);
        let by_pattern(dict : Over(Nat), n : Nat) -> Str =>
            let Over { over } = dict;
            over(n);
        let by_match(dict : Over(Nat), n : Nat) -> Str => match dict | Over { over } => over(n) end;
        let by_lambda : (Over(Nat), Nat) -> Str = (Over { over }, n) => over(n);
        let by_label(dict : Over(Nat), n : Nat) -> Str => dict.over(n);
        let dict : Over(Nat) = Over { over(n) => "over" };
        print(Str/concat(
            Str/concat(by_position(dict, 1), by_pattern(dict, 1)),
            Str/concat(by_match(dict, 1), Str/concat(by_lambda(dict, 1), by_label(dict, 1)))))
        "#;

    assert_eq!(run(source), b"overoveroveroverover");
}

// The count a refusal names is the reader's: a concept value of one method has one position, whatever edges stand ahead of it.
#[test]
fn a_position_past_a_concept_values_methods_is_out_of_bounds() {
    let source = r#"
        use /std/{Nat, Str, print}
        concept Base(A : Type) : pub Type { base(A) -> Str }
        concept Over(A : Type) : pub Type { use Base(A), over(A) -> Str }
        satisfy Base(Nat) { base(n) => "base" }
        let second(dict : Over(Nat), n : Nat) -> Str => dict.1(n);
        print("unreachable")
        "#;

    let report = error(source);
    assert!(report.contains("index: 1\n│  fields: 1"), "{report}");
}

// A concept value in normal form holds its edges and reads as the literal written in full, so one standing in a type is a metavariable's solution as any value is. Read as a literal of plain entries, its edge was a field too many and the solution was refused.
#[test]
fn a_concept_value_with_an_edge_is_a_metavariables_solution() {
    let source = r#"
        use /std/{Nat, Str, print}
        concept Base(A : Type) : pub Type { base(A) -> Str }
        concept Over(A : Type) : pub Type { use Base(A), over(A) -> Str }
        satisfy Base(Nat) { base(n) => "base" }
        induct Tagged : (d : Over(Nat)) -> pub Type
        | tag() : (Over { over(n) => "over" })
        end
        let read(@d : Over(Nat), t : Tagged(d)) -> Str => d.over(1);
        print(read(Tagged/tag()))
        "#;

    assert_eq!(run(source), b"over");
}

// A concept of edges alone is witnessed by a body with no entries, which is the literal that leaves every edge to resolution rather than a value short of its slots.
#[test]
fn a_concept_of_edges_alone_is_witnessed_by_an_empty_body() {
    let source = r#"
        use /std/{Nat, Str, print}
        concept Left(A : Type) : pub Type { left(A) -> Str }
        concept Right(A : Type) : pub Type { right(A) -> Str }
        concept Both(A : Type) : pub Type { use Left(A), use Right(A) }
        satisfy Left(Nat) { left(n) => "left" }
        satisfy Right(Nat) { right(n) => "right" }
        satisfy Both(Nat) {}
        let through(use Both(Nat), n : Nat) -> Str => Str/concat(Left/left(n), Right/right(n));
        print(through(1))
        "#;

    assert_eq!(run(source), b"leftright");
}

// A superclass edge is read off its field's elaborated type, so an alias of a concept application is an edge, as it is a premise, and what the alias names is reached through it.
#[test]
fn an_alias_of_a_concept_application_is_a_superclass_edge() {
    let source = r#"
        use /std/{Nat, Str}
        concept Base(A : Type) : pub Type { base(A) -> Str }
        satisfy Base(Nat) { base(n) => "base" }
        let BaseNat : Type = Base(Nat);
        concept Over(A : Type) : pub Type { use BaseNat, over(A) -> Str }
        satisfy Over(Nat) { over(n) => "over" }
        let through(use Over(Nat), n : Nat) -> Str => Base/base(n);
        /std/print(through(1))
        "#;

    assert_eq!(run(source), b"base");
}

// A `use` field whose type reduces to no concept application reaches nothing resolution could answer with, and is refused where the concept is declared, by the type as written.
#[test]
fn a_use_field_that_is_no_concept_application_is_refused() {
    let source = r#"
        use /std/{Nat, Str}
        concept Over(A : Type) : pub Type { use Nat, over(A) -> Str }
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("names `Nat` as a superclass\n│  `Nat` is no concept application"),
        "got: {report}"
    );

    // As written, an equality by its operator and not by the witness that decides it.
    let report = error(
        r#"
        use /std/{Str}
        use /std/Bool/{Holds}
        concept Over(A : Type) : pub Type { use Holds("a" == "a"), over(A) -> Str }
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("names `Holds(\"a\" == \"a\")` as a superclass"),
        "got: {report}"
    );
}

// A superclass cycle is a resolution loop, so it is refused whether or not the two concepts are declared together.
#[test]
fn a_superclass_cycle_is_refused_inside_a_group() {
    let source = r#"
        use /std/{Nat}
        concept A(T : Type) : pub Type { use B(T), fa(T) -> Nat }
        and B(T : Type) : pub Type { use A(T), fb(T) -> Nat }
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("superclass"),
        "expected the cycle refused as a superclass cycle:\n{report}"
    );
}

// Apart, the two concepts are a cycle of declarations, which no concept can be elaborated first in, so whether it runs through their `use` fields is never found: the report offers the group and says that a cycle of `use` fields is refused in one too.
#[test]
fn a_superclass_cycle_apart_is_told_no_group_admits_it() {
    let source = r#"
        use /std/{Nat}
        concept A(T : Type) : pub Type { use B(T), fa(T) -> Nat }
        concept B(T : Type) : pub Type { use A(T), fb(T) -> Nat }
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("`A` and `B` need one another")
            && report.contains("`concept ... and ...`")
            && report.contains("a concept's `use` fields form no cycle, grouped or not"),
        "{report}"
    );
}
