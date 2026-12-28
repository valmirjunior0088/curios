//! A structure is written by its field names: what a bare word between braces stands for, in a literal, an update and a pattern, and the one structure whose field has no name.

use {crate::test_support::*, curios_common::fill};

// What `term`, over a structure of two fields of one type, evaluates to.
fn answered(term: &str) -> Vec<u8> {
    run(&fill!(
        "use /std/{Nat, print}
        struct Point: Type { x: Nat, y: Nat }
        def p: Point = Point { x = 2, y = 5 };
        def program(x: Nat, y: Nat, a: Nat) -> Nat => ${term};
        print(Nat/to_str(program(3, 7, 9)))",
        term,
    ))
}

// What `term` is refused with in its place.
fn refused(term: &str) -> String {
    error(&fill!(
        "use /std/{Nat, print}
        struct Point: Type { x: Nat, y: Nat }
        def p: Point = Point { x = 2, y = 5 };
        def program(x: Nat, y: Nat, a: Nat) -> Nat => ${term};
        print(Nat/to_str(program(3, 7, 9)))",
        term,
    ))
}

// The two fields have one type, so nothing but the name tells which one a pattern meant: `y` alone is the field `y`, in an arm, a `let` and a lambda's parameter alike, and never the first field under another name.
#[test]
fn a_bare_name_in_a_pattern_is_the_field_it_spells() {
    for term in [
        "match p | Point { y } => y end",
        "let Point { y } = p; y",
        "let read: (Point) -> Nat = (Point { y }) => y; read(p)",
    ] {
        assert_eq!(answered(term), b"5", "{term}");
    }
}

// The literal reads a bare name as its pattern does, so the value of a name in scope never reaches a field called something else.
#[test]
fn a_bare_name_in_a_literal_is_the_field_it_spells() {
    assert_eq!(answered("Point { x, y }.x * 10 + Point { x, y }.y"), b"37");
    assert_eq!(
        answered("Point { ..p, y }.x * 10 + Point { ..p, y }.y"),
        b"27"
    );
}

// Two bare names in the other order are the two fields in the other order, which is refused as any two entries are, and by no swap of the values.
#[test]
fn two_bare_names_in_the_other_order_are_refused() {
    for term in [
        "Point { y, x }.x",
        "Point { ..p, y, x }.x",
        "match p | Point { y, x } => x end",
    ] {
        let report = refused(term);
        assert!(
            report
                .contains("field out of order\n│  `x` is written after a field declared after it"),
            "{term}: {report}"
        );
    }
}

// A bare word that is no field is refused by that word, and the report says what it stands for, since its writer may have meant a value or a binder.
#[test]
fn a_bare_name_that_is_no_field_is_refused_by_that_name() {
    for term in [
        "Point { a, y }.x",
        "Point { ..p, a }.x",
        "match p | Point { a } => a end",
    ] {
        let report = refused(term);
        assert!(
            report.contains("`Point` has no field `a`\n│  `a` alone is written for `a = a`\n│  fields in order: `x`, `y`"),
            "{term}: {report}"
        );
    }
}

// What is no name names no field, whichever field is left to write.
#[test]
fn an_entry_with_no_name_is_refused() {
    for term in [
        "Point { 1, 2 }.x",
        "Point { x = 1, 2 }.x",
        "Point { ..p, 5 }.x",
        "match p | Point { _ } => 1 end",
        "match p | Point { 2 } => 1 | Point {} => 0 end",
    ] {
        let report = refused(term);
        assert!(
            report.contains("unnamed field\n│  a field of `Point` is written by its name, `label = ...`\n│  fields in order: `x`, `y`"),
            "{term}: {report}"
        );
    }
}

// The one structure written with no name is the one whose field has none: a bare word there is a value or a binder, and a label is no field's.
#[test]
fn a_structures_one_field_with_no_name_is_written_alone() {
    let source = |term: &str| {
        fill!(
            "use /std/{Nat, print}
            use /std/Bool/{Holds}
            struct Meters: Type { Nat }
            struct Even: Type { Nat, @small: Holds(0 < 9) }
            struct Tagged: Type { @k: Nat, Nat }
            def program(n: Nat) -> Nat => ${term};
            print(Nat/to_str(program(4)))",
            term,
        )
    };

    for (term, answer) in [
        ("Meters { 3 }.0", "3"),
        ("Meters { n }.0", "4"),
        ("Meters { ..Meters { 3 }, n }.0", "4"),
        ("let Meters { m } = Meters { n }; m", "4"),
        (
            "match Meters { n } | Meters { 4 } => 1 | Meters { m } => m end",
            "1",
        ),
        ("let Even { m } = Even { n }; m", "4"),
        ("Tagged { @k = 1, n }.0", "4"),
    ] {
        assert_eq!(run(&source(term)), answer.as_bytes(), "{term}");
    }

    let labelled = error(&source("Meters { n = n }.0"));
    assert!(
        labelled.contains(
            "`Meters` has no field `n`\n│  its one plain field has no name, and is written alone"
        ),
        "{labelled}"
    );
    let late = error(&source("Tagged { n, @k = 1 }.0"));
    assert!(late.contains("field out of order"), "{late}");
    let twice = error(&source("Meters { 1, 2 }.0"));
    assert!(
        twice.contains("repeated field\n│  the field with no name is written twice"),
        "{twice}"
    );
}

// A concept's methods are its fields and are named as they are, while a superclass has no name and is written by `use` in its place.
#[test]
fn a_concepts_value_names_its_methods() {
    let source = |entries: &str| {
        fill!(
            "use /std/{Nat, print}
            concept Base(A: Type): Type { base: A }
            concept Both(A: Type): Type { use Base(A), both: A }
            def nine: Base(Nat) = Base { base = 9 };
            def program(both: Nat) -> Both(Nat) => Both { ${entries} };
            print(Nat/to_str(Both/both(@_, use program(4))))",
            entries,
        )
    };

    assert_eq!(run(&source("use nine, both")), b"4");
    let unnamed = error(&source("use nine, 0"));
    assert!(
        unnamed.contains(
            "unnamed method\n│  a method of `Both` is written by its name, `label = ...`"
        ),
        "{unnamed}"
    );
}
