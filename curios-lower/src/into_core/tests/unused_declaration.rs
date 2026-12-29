//! `unused-declaration`: a private definition or module nothing reaches, the roots that reach one, and what a kept declaration reads.

use {
    crate::into_core::{test_support::*, *},
    curios_common::fill,
    std::collections::BTreeSet,
};

#[test]
fn a_private_definition_nothing_reaches_is_reported_at_its_name() {
    assert_eq!(
        lints(
            r#"
        def helper : Type = Type;
        Type
    "#
        ),
        [
            "unused-declaration: unused declaration\n  `helper` is never used\n  delete it, make it `pub`, or name it `_helper` to keep it unused"
        ]
    );
}

#[test]
fn a_definition_the_entry_tail_reaches_is_used() {
    assert_eq!(
        lints(
            r#"
        def helper : Type = Type;
        helper
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_definition_a_public_one_reaches_is_used_and_the_public_one_is_a_root() {
    assert_eq!(
        lints(
            r#"
        def helper : Type = Type;
        pub def api : Type = helper;
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_definition_only_a_test_reaches_is_used() {
    assert_eq!(
        lints(
            r#"
        def helper : Type = Type;
        test it => helper;
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_definition_only_a_witness_reaches_is_used() {
    assert_eq!(
        lints(
            r#"
        pub concept Show(A : Type) : pub Type { show : A }
        struct Foo : Type { }
        satisfy Show(Foo) { show = Foo { } }
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_type_only_its_constructor_reaches_is_used() {
    assert_eq!(
        lints(
            r#"
        induct Foo : Type
        | mk()
        end
        Foo/mk()
    "#
        ),
        Vec::<String>::new()
    );
}

/// A literal names its structure in its head, which is no variable: the entry tail that builds one reaches the declaration as a definition that builds one does.
#[test]
fn a_structure_only_the_entry_tails_literal_builds_is_used() {
    assert_eq!(
        lints(
            r#"
        struct Point : Type { x : Type }
        let origin = Point { x = Type };
        origin
    "#
        ),
        Vec::<String>::new()
    );
}

/// A struct pattern names its structure in its head as a literal does.
#[test]
fn a_structure_only_a_pattern_takes_apart_is_used() {
    assert_eq!(
        lints(
            r#"
        struct Point : Type { x : Type }
        match Type | Point { x } => x end
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn a_definition_used_only_by_itself_is_dead() {
    assert_eq!(
        lints(
            r#"
        def go : Type = go;
        Type
    "#
        ),
        [
            "unused-declaration: unused declaration\n  `go` is never used\n  delete it, make it `pub`, or name it `_go` to keep it unused"
        ]
    );
}

#[test]
fn two_dead_definitions_reaching_each_other_are_both_dead() {
    assert_eq!(
        lints(
            r#"
        def a : Type = b;
        def b : Type = a;
        Type
    "#
        ),
        [
            "unused-declaration: unused declaration\n  `a` is never used\n  delete it, make it `pub`, or name it `_a` to keep it unused",
            "unused-declaration: unused declaration\n  `b` is never used\n  delete it, make it `pub`, or name it `_b` to keep it unused",
        ]
    );
}

#[test]
fn a_private_module_nothing_reaches_is_reported_once_at_the_mod() {
    assert_eq!(
        lints(
            r#"
        mod Internal {
            pub def a : Type = Type;
            def b : Type = a;
            mod Deeper {
                pub def c : Type = Type;
            }
        }
        Type
    "#
        ),
        [
            "unused-declaration: unused module\n  `Internal` is never used\n  delete it or make it `pub`"
        ]
    );
}

#[test]
fn a_private_module_one_declaration_of_which_is_reached_reports_the_others() {
    assert_eq!(
        lints(
            r#"
        mod Internal {
            pub def a : Type = Type;
            pub def b : Type = Type;
        }
        Internal/a
    "#
        ),
        [
            "unused-declaration: unused declaration\n  `b` is never used\n  delete it, or name it `_b` to keep it unused"
        ]
    );
}

/// A module that hands on a declaration beside it is read through by whatever imports it there, whether or not the declaration bears the module's name: what it holds unused is told, and the module is not.
#[test]
fn a_module_that_hands_on_the_declaration_of_its_name_is_not_told_whole() {
    for beside in ["Internal", "Other"] {
        assert_eq!(
            lints(&fill!(
                r#"
                pub def ${beside} : Type = Type;
                mod Internal {
                    pub use /{def ${beside}}
                    def unused : Type = Type;
                }
                mod Reader {
                    use /Internal/{def ${beside}}
                    pub def read : Type = ${beside};
                }
                Reader/read
                "#,
                beside
            )),
            [
                "unused-declaration: unused declaration\n  `unused` is never used\n  delete it, or name it `_unused` to keep it unused"
            ],
            "{beside}"
        );
    }
}

/// A declaration beside a module of its name is none of the module's: it neither keeps the module from being folded nor counts as unused in it, and is reported by itself.
#[test]
fn a_declaration_beside_a_module_of_its_name_is_none_of_the_modules() {
    let under = |beside: &str, tail: &str| {
        lints(&fill!(
            r#"
            mod Internal {
                pub def used : Type = Type;
                pub def unused : Type = Type;
            }
            def ${beside} : Type = Type;
            ${tail}
            "#,
            beside,
            tail
        ))
        .iter()
        .map(|lint| lint.lines().take(2).collect::<Vec<_>>().join("\n"))
        .collect::<BTreeSet<_>>()
    };
    let declaration =
        |name: &str| format!("unused-declaration: unused declaration\n  `{name}` is never used");
    let module = "unused-declaration: unused module\n  `Internal` is never used".to_string();

    for beside in ["Internal", "Other"] {
        assert_eq!(
            under(beside, "Internal/used"),
            BTreeSet::from([declaration("unused"), declaration(beside)])
        );
        assert_eq!(
            under(beside, "Type"),
            BTreeSet::from([module.clone(), declaration(beside)])
        );
        assert_eq!(under(beside, beside), BTreeSet::from([module.clone()]));
    }
}

#[test]
fn a_facade_re_export_keeps_the_private_module_it_reaches_into() {
    assert_eq!(
        lints(
            r#"
        pub mod Api {
            pub use /Impl/{f}
        }
        mod Impl {
            pub def f : Type = Type;
        }
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

#[test]
fn an_underscore_prefixed_declaration_and_a_public_one_are_kept() {
    assert_eq!(
        lints(
            r#"
        def _scratch : Type = Type;
        pub def api : Type = Type;
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

/// A declaration a `_` keeps unused is a root: what it reads is used, as what a `test` reads is.
#[test]
fn what_a_declaration_kept_unused_reads_is_used() {
    assert_eq!(
        lints(
            r#"
        def helper : Type = Type;
        def _scratch : Type = helper;
        Type
    "#
        ),
        Vec::<String>::new()
    );
}

/// A `_` prefix marks a declaration, not a module: a private module none of whose declarations is reached is reported whatever its name begins with.
#[test]
fn an_underscore_prefixed_module_keeps_nothing() {
    assert_eq!(
        lints(
            r#"
        mod _Later {
            pub def x : Type = Type;
        }
        Type
    "#
        ),
        [
            "unused-declaration: unused module\n  `_Later` is never used\n  delete it or make it `pub`"
        ]
    );
}

/// A declaration the procedure that proves a bound may write into a proof is used, wherever it stands and whatever its visibility: elaboration writes the proof after the lint is decided, and no declaration names it. The fixture registry places the theorem a certificate is checked by in a private module; a declaration beside it is reported still.
#[test]
fn a_declaration_the_prover_writes_into_a_proof_is_used() {
    assert_eq!(
        unused(
            r#"
        pub mod std {
            pub mod Int {
                mod linear {
                    def whole : Type = Type;
                    def beside : Type = Type;
                }
            }
        }
        Type
    "#
        ),
        [
            "unused-declaration: unused declaration\n  `beside` is never used\n  delete it, or name it `_beside` to keep it unused"
        ]
    );
}

/// What an item the parser could not read names is not known, so no declaration of its unit is told, in whatever module either stands. The same declarations are told where the item was read and names neither.
#[test]
fn a_declaration_of_a_unit_holding_an_item_that_was_not_read_is_not_told() {
    let unit = |holed: &str| {
        fill!(
            r#"
        def helper : Type = Type;
        mod Inner {
            pub def member : Type = Type;
        }
        pub mod Holed {
            pub def api : Type = ${holed};
        }
        Type
    "#,
            holed
        )
    };

    assert_eq!(
        lints_beside(1, &unit("/helper /helper")),
        Vec::<String>::new()
    );
    assert_eq!(
        lints(&unit("Type")),
        [
            "unused-declaration: unused declaration\n  `helper` is never used\n  delete it, make it `pub`, or name it `_helper` to keep it unused",
            "unused-declaration: unused module\n  `Inner` is never used\n  delete it or make it `pub`"
        ]
    );
}

/// The declarations the lints of `src` report unused.
fn unused(src: &str) -> Vec<String> {
    lints(src)
        .into_iter()
        .filter(|lint| lint.starts_with("unused-declaration"))
        .collect()
}

/// A unit declaring the `Spell` vocabulary of the fixture registry, its renderers private, around `rows`.
fn spelling(rows: &str) -> String {
    fill!(
        r#"
        pub induct Colour : pub Type | red() end
        ${rows}
        pub mod std {
            pub mod Spell {
                pub concept Spell(A : Type) : pub Type {
                    spell(A) -> Type,
                }
                def call : Type = Type;
                def record : Type = Type;
            }
            pub mod Str {
                pub def Str : Type = Type;
            }
            pub mod Bool {
                pub mod True {
                    pub def qed : Type = Type;
                }
            }
        }
        Type
        "#,
        rows
    )
}

/// A derived witness lowers to a `Derive` transient, which carries no `Var`, so nothing in its body names the renderers the written body will apply: `derived_vocabulary` supplies them as references, and a renderer only a derived witness applies is used.
///
/// The names come from the fixture registry rather than from `/std`, so this is what makes those spellings load-bearing: a row whose concept does not match what the source declares yields no reference at all, and the control below is what says so.
#[test]
fn a_derived_witness_uses_the_vocabulary_its_body_will_name() {
    assert_eq!(
        unused(&spelling("satisfy /std/Spell/Spell(Colour) { .. }")),
        Vec::<String>::new(),
    );
    assert_eq!(
        unused(&spelling("")),
        [
            "unused-declaration: unused declaration\n  `call` is never used\n  delete it, make it `pub`, or name it `_call` to keep it unused",
            "unused-declaration: unused declaration\n  `record` is never used\n  delete it, make it `pub`, or name it `_record` to keep it unused",
        ],
        "the control stopped holding: with no derived witness, nothing names the renderers",
    );
}

/// Where each of `src`'s lowering lints stands, beside its kind: the byte its span starts at and the text it lies on.
fn places(src: &str) -> Vec<(&'static str, usize, String)> {
    let entrypoint = src.parse::<Entrypoint>().unwrap();
    let unit = into_core_unit(
        &UnitSource::entry(&entrypoint, &fixture_loader()),
        &[],
        syntax(),
        None,
    )
    .unwrap();

    unit.lints()
        .iter()
        .map(|lint| {
            let at = lint.at.expect("an unused declaration's lint has a place");
            let span = Anchors::resolved(&[unit.anchors()], &at).expect("its place resolves");

            (
                lint.kind.name(),
                span.start,
                span.source.text()[span.start..span.end].to_string(),
            )
        })
        .collect()
}

#[test]
fn an_unused_declaration_and_an_unused_module_stand_at_what_was_written() {
    let src = r#"
        mod Internal {
            pub def a : Type = Type;
        }
        def helper : Type = Type;
        Type
    "#;

    assert_eq!(
        places(src),
        [
            (
                "unused-declaration",
                src.find("Internal").unwrap(),
                "Internal".to_string()
            ),
            (
                "unused-declaration",
                src.find("helper").unwrap(),
                "helper".to_string()
            ),
        ]
    );
}
