//! `unused-import`: a selector or glob nothing resolved through, what counts as resolving through one, and the order lints are read in.

use {crate::into_core::test_support::*, curios_common::fill};

#[test]
fn a_selector_nothing_resolved_through_is_reported_at_its_word() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def x : Type = Type;
            pub def y : Type = Type;
        }
        use /Foo/{x, y}
        x
    "#
        ),
        ["unused-import: unused import\n  `y` is never used\n  delete it"]
    );
}

#[test]
fn a_glob_nothing_resolved_through_is_reported_as_its_path() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def x : Type = Type;
        }
        use /Foo/*
        Type
    "#
        ),
        ["unused-import: unused import\n  `/Foo/*` is never used\n  delete it"]
    );
}

#[test]
fn a_glob_one_reference_resolved_through_is_used() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def x : Type = Type;
            pub def y : Type = Type;
        }
        use /Foo/*
        x
    "#
        ),
        Vec::<String>::new()
    );
}

/// A local binder shadows the import, so nothing resolves through it — exactly the case in which the import is dead.
#[test]
fn an_import_a_local_shadows_before_any_use_is_unused() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def x : Type = Type;
        }
        use /Foo/{x}
        let x = Type;
        x
    "#
        ),
        ["unused-import: unused import\n  `x` is never used\n  delete it"]
    );
}

#[test]
fn a_re_export_is_its_own_use() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def x : Type = Type;
        }
        pub use /Foo/{x}
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

/// An import goes with what it selects: where everything it names is told unused, so is it, whether a dead declaration reads it or a `pub use` hands it to nobody. Left out, deleting what is told would leave it naming nothing.
#[test]
fn an_import_of_nothing_but_what_is_dead_is_reported_beside_it() {
    let inner =
        "unused-declaration: unused module\n  `Inner` is never used\n  delete it or make it `pub`";
    let spare = "unused-declaration: unused declaration\n  `spare` is never used\n  delete it, make it `pub`, or name it `_spare` to keep it unused";

    for (reads, told) in [
        (
            "use /Inner/{x} def spare : Type = x;",
            vec![
                "unused-import: unused import\n  `x` is never used\n  delete it",
                spare,
            ],
        ),
        (
            "use /Inner/{x, y} def spare : Type = x;",
            vec![
                "unused-import: unused imports\n  `x` and `y` are never used\n  delete them",
                spare,
            ],
        ),
        (
            "use /Inner/* def spare : Type = x;",
            vec![
                "unused-import: unused import\n  `/Inner/*` is never used\n  delete it",
                spare,
            ],
        ),
        (
            "mod Face { pub use /Inner/{x} }",
            vec!["unused-import: unused import\n  `x` is never used\n  delete it"],
        ),
    ] {
        assert_eq!(
            lints(&fill!(
                r#"
        mod Inner {
            pub def x : Type = Type;
            pub def y : Type = Type;
        }
        ${reads}
        Type
    "#,
                reads
            )),
            [vec![inner], told].concat(),
            "{reads}"
        );
    }
}

/// A selector that names a module read beside a value that is dead still names the module once the value is deleted.
#[test]
fn an_import_that_names_something_live_beside_what_is_dead_is_used() {
    assert_eq!(
        lints(
            r#"
        mod Outer {
            pub def Same : Type = Type;
            pub mod Same {
                pub def z : Type = Type;
            }
        }
        use /Outer/{Same}
        Same/z
    "#
        ),
        [
            "unused-declaration: unused declaration\n  `Same` is never used\n  delete it, or name it `_Same` to keep it unused"
        ]
    );
}

#[test]
fn a_module_selector_a_qualified_path_walks_through_is_used() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub mod Bar {
                pub def z : Type = Type;
            }
        }
        use /Foo/{Bar}
        Bar/z
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_module_selector_a_later_use_walks_through_is_used() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub mod Bar {
                pub def z : Type = Type;
            }
        }
        use /Foo/{Bar}
        use Bar/{z}
        z
    "#
        ),
        Vec::<String>::new()
    );
}

/// A `use` binds from its position to the end of the body it is written in; a nested module body starts empty, so a use in the parent that only the child would have wanted is dead in the parent.
#[test]
fn an_import_used_only_in_a_type_annotation_is_used() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def T : Type = Type;
        }
        use /Foo/{T}
        def f(x : T) -> Type => x;
        f
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn lints_read_in_source_order() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def a : Type = Type;
            pub def b : Type = Type;
        }
        use /Foo/{b}
        use /Foo/{a}
        Type
    "#
        ),
        [
            "unused-import: unused import\n  `b` is never used\n  delete it",
            "unused-import: unused import\n  `a` is never used\n  delete it",
        ]
    );
}

/// One `use` declaration's unused selectors are one lint, naming each: a lint for each would repeat the declaration beneath every one.
#[test]
fn one_declarations_unused_selectors_are_one_lint() {
    assert_eq!(
        lints(
            r#"
        pub mod Foo {
            pub def a : Type = Type;
            pub def b : Type = Type;
            pub def c : Type = Type;
        }
        use /Foo/{a, b, c}
        b
    "#
        ),
        ["unused-import: unused imports\n  `a` and `c` are never used\n  delete them"]
    );
}

/// What an item the parser could not read names is not known, so no import of the body it stands in is told. An import is read by its own body alone, so another body's is told still.
#[test]
fn an_import_beside_an_item_that_was_not_read_is_not_told() {
    assert_eq!(
        lints_beside(
            1,
            r#"
        pub mod Foo {
            pub def x : Type = Type;
        }
        pub mod Bar {
            pub def z : Type = Type;
        }
        pub mod Holed {
            use /Foo/{x}
            use /Bar/*
            pub def y : Type = x x;
        }
        pub mod Whole {
            use /Foo/{x}
        }
        Type
    "#
        ),
        ["unused-import: unused import\n  `x` is never used\n  delete it"]
    );
}

/// What a glob brings in of a module holding an item whose name was not read is not known, nor through a re-export of all it holds, so nobody can say that nothing reads it.
#[test]
fn a_glob_of_a_module_that_may_hold_a_name_nothing_says_is_not_told() {
    for module in ["/Foo", "/Bar"] {
        assert_eq!(
            lints_beside(
                1,
                &fill!(
                    r#"
        pub mod Foo {
            pub def : Type = Type;
            pub def x : Type = Type;
        }
        pub mod Bar {
            pub use /Foo/*
        }
        use ${module}/*
        Type
    "#,
                    module
                )
            ),
            Vec::<String>::new()
        );
    }
}
