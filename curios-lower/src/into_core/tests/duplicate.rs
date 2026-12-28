//! What a module may not hold twice — a declaration, a constructor, a method, a field — where each is reported, and a re-export cycle with no target.

use crate::into_core::test_support::*;

// A re-exports x from B; B re-exports x from A; nobody declares x. Following the chain returns to the start without a concrete target → cyclic, not missing.
#[test]
fn rejects_cyclic_re_export_with_no_concrete_target() {
    assert!(
        run_err(
            r#"
        pub mod A {
            pub use /B/{x}
        }
        pub mod B {
            pub use /A/{x}
        }
        Type
    "#
        )
        .contains("re-export cycle")
    );
}

// Two declarations of the same label in the same namespace conflict at discovery, before any elaboration. The refusal is about the name occupying a slot, so it holds whatever the two wrote for visibility and says nothing about it — and it points at the one that arrived second, which is the one the reader deletes.
#[test]
fn rejects_a_duplicate_declaration() {
    let report = run_err_report(
        r#"
        pub def x : Type = Type;
        pub def x : Type = Type;
        Type
    "#,
    );
    assert!(
        report.contains("`x` is already declared in this module") && report.contains("3 │"),
        "reported {report}"
    );
}

// A constructor and a concept method are reached as path segments, so both are declaring positions: a repeat is refused at the one that arrived second, and the caret is on it, read off the span its label carries.
#[test]
fn locates_a_duplicate_constructor_and_a_duplicate_concept_method() {
    let cases = run_err_report(
        r#"
        induct Color : Type
        | red()
        | green()
        | red()
        end
        Type
    "#,
    );
    assert!(
        cases.contains("`red` is already declared in this module") && cases.contains("5 │"),
        "reported {cases}"
    );

    let fields = run_err_report(
        r#"
        concept Tag(A : Type) : Type {
            tag(x : A) -> Type,
            name(x : A) -> Type,
            tag(x : A) -> Type,
        }
        Type
    "#,
    );
    assert!(
        fields.contains("`tag` is already declared in this module") && fields.contains("5 │"),
        "reported {fields}"
    );
}

// A superclass field is an anonymous positional slot, so two of them share the empty label and must not collide as a duplicate.
#[test]
fn accepts_two_superclass_fields() {
    lowered_declarations(
        r#"
        concept One(A : Type) : Type { one(x : A) -> Type }
        concept Two(A : Type) : Type { two(x : A) -> Type }
        concept Both(A : Type) : Type { use One(A), use Two(A), tag(x : A) -> Type }
        Type
    "#,
    );
}

// A structure's fields are not module declarations, so nothing above catches a repeated one: the telescope would keep both, a literal set both, and every `.n` read the first. Refused here at the label that arrived second, like every other duplicate in this stage — including through the signature sugar, which is the same field written another way.
#[test]
fn rejects_a_duplicate_struct_field() {
    for source in [
        r#"
        struct S : Type { n : Type, m : Type, n : Type }
        Type
    "#,
        r#"
        struct S : Type { tag(x : Type) -> Type, tag(x : Type) -> Type }
        Type
    "#,
    ] {
        let report = run_err_report(source);
        assert!(
            report.contains("is already a field of this structure") && report.contains("2 │"),
            "reported {report}"
        );
    }
}

// One field with no name is the value the structure wraps. Beside another plain field it has no name a literal could write, so it is refused where it is declared.
#[test]
fn a_field_with_no_name_stands_alone() {
    lowered_declarations(
        r#"
        struct P : Type { Type }
        Type
    "#,
    );
    for source in [
        r#"
        struct P : Type { Type, Type }
        Type
    "#,
        r#"
        struct P : Type { x : Type, Type }
        Type
    "#,
    ] {
        let report = run_err_report(source);
        assert!(report.contains("unnamed field"), "reported {report}");
    }
}

#[test]
fn rejects_a_duplicate_private_declaration_without_calling_it_public() {
    let report = run_err_report(
        r#"
        def x : Type = Type;
        def x : Type = Type;
        Type
    "#,
    );
    assert!(
        report.contains("`x` is already declared in this module") && !report.contains("public"),
        "reported {report}"
    );
}
