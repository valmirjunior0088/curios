//! The representation-exposure audit: what a public representation or signature may name, what a dependency exposed apart admits, and what a private module's name is told.

use {crate::into_core::test_support::*, curios_common::fill};

#[test]
fn unexposed_public_representation_may_use_private_helpers() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open : pub Type { Hidden }
        }
        Type
    "#);
}

#[test]
fn audit_accepts_a_separately_exposed_dependency() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            pub def PublicHidden : Type = Hidden;
            struct Open : pub Type { Hidden }
            pub def PublicOpen : Type = Open;
        }
        Type
    "#);
}

#[test]
fn direct_representation_exposure_accepts_a_separately_exposed_dependency() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            pub def PublicHidden : Type = Hidden;
            pub struct Open : pub Type { Hidden }
        }
        Type
    "#);
}

// **The hint names the declaration written without `pub`.** `T` is `pub` where it stands, and what keeps it from the readers of `g` is the module it stands in: a reader told to mark `T` has nothing to change.

#[test]
fn a_public_name_in_a_private_module_is_told_of_the_module() {
    let error = run_err(
        r#"
        pub mod M {
            mod Inner {
                pub struct T : pub Type { Type }
            }
            use Inner/{T}
            pub def g(t : T) -> T => t;
        }
        Type
    "#,
    );

    assert!(
        error.contains(
            "the public `g` names `T` in its signature\n  `T` is in the private module `/M/Inner`\n  mark `/M/Inner` `pub`, re-export `T` beside `g`, or make `g` private"
        ),
        "unexpected error: {error}"
    );
}

// The module named is the one under the widest subtree the name reaches. Exported out of `Inner` into `Outer`, `T` reaches all of `M`: `pub` on `Inner` would change nothing, and `Outer` is what stops it there.

#[test]
fn a_name_exported_into_a_private_module_is_told_of_that_one() {
    let error = run_err(
        r#"
        pub mod M {
            mod Outer {
                mod Inner {
                    pub struct T : pub Type { Type }
                }
                pub use Inner/{T}
            }
            use Outer/{T}
            pub def g(t : T) -> T => t;
        }
        Type
    "#,
    );

    assert!(
        error.contains("`T` is in the private module `/M/Outer`")
            && error.contains("mark `/M/Outer` `pub`"),
        "unexpected error: {error}"
    );
}

// A constructor stands in a namespace nobody writes `pub` on: what keeps it is its family's representation.

#[test]
fn a_constructor_of_a_kept_family_is_told_of_its_representation() {
    let source = |representation: &str| {
        fill!(
            r#"
        pub mod M {
            pub induct T : ${representation} | make() end
            pub induct Is(t : T) : pub Type | is() end
            pub def g(p : Is(T/make())) -> Type => Type;
        }
        Type
    "#,
            representation
        )
    };
    let error = run_err(&source("Type"));

    assert!(
        error.contains(
            "the public `g` names `T/make` in its signature\n  the representation of `T` is private to its declaring module and its descendants\n  build the value in a function that is seen where `g` is, make `g` private, or mark the representation of `T` public"
        ),
        "unexpected error: {error}"
    );
    run(&source("pub Type"));
}

// A name written without `pub` is the declaration to mark, whatever its module is written with.

#[test]
fn a_private_name_in_a_private_module_is_told_to_mark_the_name() {
    let error = run_err(
        r#"
        pub mod M {
            mod Inner {
                struct T : Type { Type }
                pub def make(t : T) -> T => t;
            }
        }
        Type
    "#,
    );

    assert!(
        error.contains(
            "the public `make` names the private `T` in its signature\n  mark `T` `pub`, or make `make` private"
        ),
        "unexpected error: {error}"
    );
}
