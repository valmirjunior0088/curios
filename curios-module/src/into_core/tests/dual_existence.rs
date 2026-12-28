//! A module and a binding under one name: what a `use` of the name registers, from inside and outside, and what each side's visibility lets through.

use crate::into_core::test_support::*;

#[test]
fn use_of_dual_existence_registers_both() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def y : Type = Type;
            }
            pub use X/{y}
        }
        pub mod Bar {
            use /Foo/{y}
            pub def direct : Type = y;
            pub def via_path : Type = y;
        }
        Type
    "#);
}

#[test]
fn dual_use_lets_bare_name_resolve_to_binding() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def y : Type = Type;
            }
            pub use X/{y}
        }
        use /Foo/{y}
        y
    "#);
}

#[test]
fn dual_use_lets_path_resolve_through_module() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def y : Type = Type;
                pub def q : Type = Type;
            }
            pub use X/{y}
        }
        Foo/y
    "#);
}

#[test]
fn public_child_with_private_binding_imports_only_module() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def z : Type = Type;
            }
            use X/{z}
            def X : Type = z;
        }
        use /Foo/{X}
        X/z
    "#);
}

#[test]
fn private_child_with_public_binding_imports_only_binding() {
    run(r#"
        pub mod Foo {
            mod X {
                pub def z : Type = Type;
            }
            use X/{z}
            pub def X : Type = z;
        }
        use /Foo/{X}
        X
    "#);
}

#[test]
fn use_of_dual_existence_from_outside_module() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def X : Type = Type;
            }
            pub use X/{X}
        }
        use /Foo/{X}
        X
    "#);
}

#[test]
fn use_of_dual_existence_from_outside_qualifier_path() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def X : Type = Type;
                pub def q : Type = Type;
            }
            pub use X/{X}
        }
        use /Foo/{X}
        X/q
    "#);
}

#[test]
fn rejects_use_when_both_sides_private() {
    assert!(
        run_err(
            r#"
        pub mod Foo {
            mod X {
                pub def z : Type = Type;
            }
            use X/{z}
            def X : Type = z;
        }
        use /Foo/{X}
        Type
    "#
        )
        .contains("`X` is private to `/Foo`")
    );
}

#[test]
fn glob_on_dual_existence_imports_once() {
    run(r#"
        pub mod Foo {
            pub mod X {
                pub def X : Type = Type;
                pub def q : Type = Type;
            }
            pub use X/{X}
        }
        use /Foo/*
        X/q
    "#);
}
