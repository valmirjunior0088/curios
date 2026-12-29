//! Keying a witness on an anonymous type — a tuple's shape: what registers, what resolves, and the surprise the key's identity holds. A function type is not keyable, and the refusal that says so closes the file.

use {crate::test_support::*, curios_common::fill};

// The base case: a tuple type has no name to be headed by, so its shape — the label at each position — is the head. `Tag/tag(z)` reduces the parameter to `{Nat, Bool}`, keys it as `{_, _}`, and finds the entry; the field types were never in the key and are checked by unification after the lookup.
#[test]
fn a_concept_resolves_on_a_tuple_value() {
    let source = r#"
        use /std/{Nat, Bool, Str}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        satisfy Tag({Nat, Bool}) {
            tag(t) => "pair",
        }
        def z: {Nat, Bool} = (1, true);
        /std/print(Tag/tag(z))
        "#;

    assert_eq!(run(source), b"pair");
}

// Labels are part of a tuple type's identity, so a positional witness does not cover a labeled goal of the same arity. That is the one surprise this key has, so the miss carries the rule rather than leaving the reader to infer it.
#[test]
fn a_labeled_goal_does_not_reach_the_positional_witness() {
    let source = r#"
        use /std/{Nat, Bool, Str}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        satisfy Tag({Nat, Bool}) {
            tag(t) => "pair",
        }
        def z: {x: Nat, y: Bool} = (x = 1, y = true);
        /std/print(Tag/tag(z))
        "#;

    assert!(error(source).contains(
        "wanted: `Tag({x: Nat, y: Bool})`\n│  labels are part of the type\n│  the witness for `{_, _}` does not cover `{x: _, y: _}`\n│  name a struct for the labeled product\n│  or declare the witness for this shape"
    ));
}

// The orphan rule takes a witness at a tuple shape only where the concept is declared, so where another package declares it the report asks for a struct alone.
#[test]
fn a_labeled_goal_of_another_packages_concept_is_told_to_name_a_struct() {
    let report = error(
        r#"
        use /std/{Nat, Bool, print}
        def z: {x: Nat, y: Nat} = (x = 1, y = 2);
        print(Bool/to_str(z == z))
        "#,
    );

    assert!(
        report.contains("│  name a struct for the labeled product\n")
            && !report.contains("declare the witness"),
        "{report}"
    );
}

/// Where a witness stands at the labels wanted and another part is what does not fit, the labels are no reason, and nobody is told to declare a second one there. With the positional witness alone they are.
#[test]
fn a_labeled_goal_whose_witness_stands_is_not_told_of_its_labels() {
    let told = |labeled: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, Bool, Str}
            pub concept Tag(A: Type): pub Type { tag(A) -> Str }
            satisfy Tag({Nat, Bool}) { tag(t) => "pair" }
            ${labeled}
            def z: {x: Nat, y: Str} = (x = 1, y = "a");
            /std/print(Tag/tag(z))
            "#,
            labeled
        ))
    };

    let stands = told(r#"satisfy Tag({x: Nat, y: Bool}) { tag(t) => "named" }"#);
    assert!(
        stands.contains("one is declared in the entry module:")
            && !stands.contains("labels are part of the type")
            && !stands.contains("declare the witness for this shape"),
        "{stands}"
    );
    let alone = told("");
    assert!(
        alone.contains("labels are part of the type")
            && alone.contains("or declare the witness for this shape"),
        "{alone}"
    );
}

// A keyed goal is asked of every witness the unit declares, so a witness declared later in the module serves an earlier use — the standing a nominal goal has: the shape is read off the witness's signature as it is written, before it elaborates.
#[test]
fn a_later_declared_tuple_witness_serves_an_earlier_use() {
    let source = r#"
        use /std/{Nat, Bool, Str}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        def z: {Nat, Bool} = (1, true);
        def named: Str = Tag/tag(z);
        satisfy Tag({Nat, Bool}) {
            tag(t) => "pair",
        }
        /std/print(named)
        "#;

    assert_eq!(run(source), b"pair");
}

#[test]
fn the_unit_type_is_a_key() {
    let source = r#"
        use /std/{Str}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        satisfy Tag({}) {
            tag(t) => "unit",
        }
        /std/print(Tag/tag(()))
        "#;

    assert_eq!(run(source), b"unit");
}

// The higher-kinded position keys on the constructor's body, so a constructor whose body is a tuple type keys on that body's shape — where a nominal one keys on its name. Symmetry with `Monad(Option)`, and the reason the refusal needs no sentence carving the case out.
#[test]
fn a_constructor_whose_body_is_a_tuple_type_is_keyed() {
    let source = r#"
        use /std/{Nat, Str}
        def Pair(A: Type) -> Type => {Nat, A};
        pub concept Fun(M: (Type) -> Type): pub Type {
            name() -> Str,
        }
        satisfy Fun(Pair) {
            name() => "Pair",
        }
        /std/print(Fun/name(@Pair))
        "#;

    assert_eq!(run(source), b"Pair");
}

// A goal missed at a labeled shape is told of the labels whatever names the constructor: its name, an alias of it, or a function that applies it.
#[test]
fn a_labeled_constructor_is_told_of_its_labels_through_an_alias() {
    for named in ["Named", "Also", "(A: Type) => Named(A)"] {
        let report = error(&fill!(
            r#"
            use /std/{Nat}
            concept Tag(F: (Type) -> Type): pub Type { tag: Nat }
            def Bare(A: Type) -> Type => {Nat, A};
            def Named(A: Type) -> Type => {x: Nat, y: A};
            def Also(A: Type) -> Type => Named(A);
            satisfy Tag(Bare) { tag = 1 }
            def read(@F: (Type) -> Type, use Tag(F)) -> Nat => 1;
            def _read: Nat = read(@${named});
            ()
            "#,
            named
        ));

        assert!(
            report.contains("no witness")
                && report.contains(
                    "labels are part of the type\n│  the witness for `{_, _}` does not cover `{x: _, y: _}`"
                ),
            "{named}: {report}"
        );
    }
}

// A head that is none of the keyable kinds is refused: a witness over a bare variable has nothing rigid to key on.
#[test]
fn a_variable_head_is_still_not_a_key() {
    let source = r#"
        use /std/{Str}
        pub concept Tag(A: Type): pub Type {
            tag(A) -> Str,
        }
        satisfy (@A: Type) -> Tag(A) {
            tag(t) => "any",
        }
        /std/print("x")
        "#;

    assert!(
        error(source).contains("the head has to be an `induct`, a `struct` or an intrinsic type")
    );
}

/// A function type is not a key. Its useful key space is nearly one point — `(_) -> _` above all — so a concept's owner claiming a shape would claim it program-wide and forever, and the standard library has no consumer for it. Tuple shapes are unaffected: their space is large and ownership partitions naturally.
#[test]
fn a_witness_keyed_on_a_function_type_cannot_be_keyed() {
    let error = error(
        r#"
        use /std/{Nat, Str}
        concept Tag(A: Type): Type {
            name() -> Str,
        }
        satisfy Tag((Nat) -> Nat) {
            name() => "a function",
        }
        /std/print("hi\n")
        "#,
    );
    assert!(
        error.contains("unkeyed witness") && !error.contains("or a function type"),
        "unexpected error: {error}"
    );
}
