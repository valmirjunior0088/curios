//! Labels as part of a tuple's identity, projection by label, and named construction against them.

use super::test_support::*;

#[test]
fn let_bound_tuple_with_an_effectful_field_compiles() {
    // A `let` bound to a tuple one of whose fields is an opaque foreign call: the field cannot be explicated in a pure-name position, so the binding must take the CPS join-block path in explication; a purity classification reading the head alone would explicate the whole `let` as pure and panic the compiler on the field's host intrinsic. The field stays the call itself — a description the projection then forces — so the effectful term is still what the tuple carries.
    let source = r#"
        foreign frobnicate(Nat) -> Nat;
        def entry() -> /std/Io({}) =>
            let t = (frobnicate(5), 2);
            let n = t.0!;
            /std/print(/std/Nat/to_str(n));
        entry()
    "#;

    assert!(compile(source).is_ok());
}

// --- Named tuple fields --------------------------------------------------

#[test]
fn proj_by_label_resolves_to_its_position() {
    // `.label` is elaboration-time sugar for the positional projection, so both spellings typecheck identically.
    let source = r#"
        use /std/{Nat, Bytes}
        def r : { status : Nat, payload : Bytes } = (0, /std/Str/to_bytes("ok"));
        def by_label : Bytes = r.payload;
        def by_index : Bytes = r.1;
        /std/Io/pure(())
    "#;

    assert!(typecheck(source).is_ok());
}

#[test]
fn proj_unknown_label_names_the_available_fields() {
    let source = r#"
        use /std/{Nat, Bytes}
        def r : { status : Nat, payload : Bytes } = (0, /std/Str/to_bytes("ok"));
        def subject : /std/Bytes = r.body;
        /std/Io/pure(())
    "#;

    let error = typecheck(source).unwrap_err();
    assert!(
        error.contains("no field is named `body`") && error.contains("status"),
        "unexpected error: {error}"
    );
}

#[test]
fn duplicate_tuple_label_is_rejected() {
    let source = r#"
        use /std/{Nat}
        def r : { x : Nat, x : Nat } = (0, 1);
        def subject : /std/Nat = r.x;
        /std/Io/pure(())
    "#;

    let error = typecheck(source).unwrap_err();
    assert!(
        error.contains("`x` labels two fields"),
        "unexpected error: {error}"
    );
}

#[test]
fn labels_are_part_of_type_identity() {
    // Same positional types, different label order: not convertible — this is what makes `.label` re-indexing impossible.
    let reordered = r#"
        use /std/{Nat}
        def p : { width : Nat, height : Nat } = (640, 480);
        def q : { height : Nat, width : Nat } = p;
        def subject : /std/Nat = q.width;
        /std/Io/pure(())
    "#;
    let error = typecheck(reordered).unwrap_err();
    assert!(
        error.contains("expected: `{height: Nat, width: Nat}`"),
        "unexpected error: {error}"
    );

    // Labeled and unlabeled spellings are distinct types too.
    let unlabeled = r#"
        use /std/{Nat}
        def p : { width : Nat, height : Nat } = (640, 480);
        def q : { Nat, Nat } = p;
        def subject : /std/Nat = q.0;
        /std/Io/pure(())
    "#;
    let error = typecheck(unlabeled).unwrap_err();
    assert!(
        error.contains("expected: `{Nat, Nat}`"),
        "unexpected error: {error}"
    );
}

#[test]
fn named_construction_checks_against_the_labels() {
    // Written names must match the expected type's labels positionally; bare fields are always accepted.
    let source = r#"
        use /std/{Nat, Bytes}
        def r : { status : Nat, payload : Bytes } = (status = 0, payload = /std/Str/to_bytes("ok"));
        def mixed : { status : Nat, payload : Bytes } = (status = 0, /std/Str/to_bytes("ok"));
        def subject : /std/Nat = r.status;
        /std/Io/pure(())
    "#;
    assert!(typecheck(source).is_ok());

    let wrong_name = r#"
        use /std/{Nat, Bytes}
        def r : { status : Nat, payload : Bytes } = (code = 0, payload = /std/Str/to_bytes("ok"));
        def subject : /std/Nat = r.status;
        /std/Io/pure(())
    "#;
    let error = typecheck(wrong_name).unwrap_err();
    assert!(
        error.contains("`code`") && error.contains("`status`"),
        "unexpected error: {error}"
    );

    let unlabeled_type = r#"
        use /std/{Nat, Bytes}
        def r : { Nat, Bytes } = (status = 0, /std/Str/to_bytes("ok"));
        def subject : /std/Nat = r.0;
        /std/Io/pure(())
    "#;
    let error = typecheck(unlabeled_type).unwrap_err();
    assert!(
        error.contains("the expected type has no label there"),
        "unexpected error: {error}"
    );
}

#[test]
fn dependent_record_projects_by_label() {
    // Labels bind dependently: a later field's type mentions an earlier label, and label projection re-types through the dependency.
    let source = r#"
        def p : { T : Type, x : T } = (T = /std/Nat, x = 3);
        def v : p.T = p.x;
        /std/print(/std/Nat/to_str(v))
    "#;

    assert!(typecheck(source).is_ok());
}

/// A literal no type is expected of makes its own type of the labels it writes, and one that waits for its type does so later, so a label written twice is refused in the literal: read back, the second would name the first's field.
#[test]
fn a_literal_that_labels_two_fields_alike_is_rejected() {
    for literal in [
        "let z = (x = 0, x = 1); /std/Nat/to_str(z.x)",
        "let (x = a, x = b) = (x = 0, x = 1); /std/Nat/to_str(a + b)",
        "match (x = 0, x = 1) | (x = a, x = b) => /std/Nat/to_str(a + b) end",
        "let id(@A: Type, a: A) -> A => a; /std/Nat/to_str(id((x = 0, x = 1)).x)",
        "let z: {x: /std/Nat, y: /std/Nat} = (x = 0, x = 1); /std/Nat/to_str(z.x)",
    ] {
        let source = |literal: &str| format!("def subject: /std/Str = {literal}; /std/Io/pure(())");

        let error = typecheck(&source(literal)).unwrap_err();
        assert!(
            error.contains("`x` labels two fields of this tuple"),
            "{literal}: {error}"
        );
        let distinct = literal.replace("x = 1", "y = 1").replace("x = b", "y = b");
        typecheck(&source(&distinct)).unwrap_or_else(|error| panic!("{distinct}: {error}"));
    }
}
