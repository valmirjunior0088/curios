//! A unit lowered over a baseline as a version of it: the unit a whole lowering of the same text gives, with its items where the baseline holds them.

use {
    super::super::{test_support::*, *},
    curios_common::{RootKind, fill, test_support::*},
    std::{fs, path::Path},
};

/// `a.crs`, holding `text`, as the one module of the unit `/lib`, under a directory of its own.
fn written(name: &str, text: &str) -> Temporary {
    let root = Temporary::new("revision", name);
    fs::create_dir_all(&*root).unwrap();
    fs::write(root.join("lib.crs"), "pub mod a\n").unwrap();
    fs::write(root.join("a.crs"), text).unwrap();

    root
}

/// The unit `/lib` as the files under `root` hold it now.
fn library(root: &Path) -> RootSource {
    RootSource::mounted("lib", RootKind::Ordinary, root.join("lib.crs"), root)
}

/// `a.crs` written as `text`, the unit lowered over `baseline`, and lowered whole. The baseline's paths are made first, as a report over it makes them, so the unit lowered over it revises them.
fn edited(root: &Path, text: &str, baseline: &PreparedText) -> (PreparedText, PreparedText) {
    fs::write(root.join("a.crs"), text).unwrap();
    let source = library(root);
    baseline.paths();
    let over = into_core_unit(
        &UnitSource::mounted(&source),
        &[],
        syntax(),
        Some((baseline, true)),
    )
    .unwrap();
    let whole = into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None).unwrap();

    (over, whole)
}

/// The names a unit lowered over a baseline lowered anew, spelled.
fn anew(unit: &PreparedText) -> Vec<String> {
    unit.lowered_anew()
        .expect("lowered over a baseline")
        .iter()
        .map(|name| name.faithful().to_string())
        .collect()
}

/// A declaration lowered again at every edit is the one a whole lowering gives, and stands between the same two items each time, so a version keeps finding room for it.
#[test]
fn a_declaration_lowered_again_stands_where_it_stood() {
    let root = written(
        "again",
        "pub def x: Type = Type;\n\npub def y: Type = Type;\n\npub def z: Type = Type;\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (first, whole) = edited(
        &root,
        "pub def x: Type = Type;\n\npub def y: Type = x;\n\npub def z: Type = Type;\n",
        &baseline,
    );
    assert_eq!(first.core(), whole.core());
    assert_eq!(anew(&first), ["/lib/a/y"]);

    let (second, whole) = edited(
        &root,
        "pub def x: Type = Type;\n\npub def y: Type = z;\n\npub def z: Type = Type;\n",
        &first,
    );
    assert_eq!(second.core(), whole.core());
    assert_eq!(anew(&second), ["/lib/a/y"]);
    assert!(
        second.core().items.places().eq(first.core().items.places()),
        "the declaration lowered again stands at the place it stood"
    );
}

/// A declaration whose text moved ahead of another's is kept, and moved where a whole lowering writes it.
#[test]
fn a_declaration_moved_ahead_of_another_is_kept_where_it_is_written() {
    let root = written(
        "moved",
        "pub def x: Type = Type;\n\npub def y: Type = Type;\n\npub def z: Type = Type;\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(
        &root,
        "pub def z: Type = Type;\n\npub def x: Type = Type;\n\npub def y: Type = Type;\n",
        &baseline,
    );

    assert_eq!(over.core(), whole.core());
    assert!(
        anew(&over).is_empty(),
        "every declaration is the baseline's"
    );
}

/// Declarations added and taken away at once leave the unit a whole lowering gives, the ones neither touches kept.
#[test]
fn declarations_added_and_taken_away_leave_the_unit_a_whole_lowering_gives() {
    let root = written(
        "added",
        "pub def x: Type = Type;\n\npub def y: Type = Type;\n\npub def z: Type = Type;\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(
        &root,
        "pub def w: Type = Type;\n\npub def x: Type = Type;\n\npub def v: Type = x;\n\npub def u: Type = v;\n\npub def z: Type = Type;\n",
        &baseline,
    );

    assert_eq!(over.core(), whole.core());
    assert_eq!(anew(&over), ["/lib/a/u", "/lib/a/v", "/lib/a/w"]);
    assert_eq!(
        over.dropped()
            .expect("lowered over a baseline")
            .iter()
            .map(|name| name.faithful().to_string())
            .collect::<Vec<_>>(),
        ["/lib/a/y"],
    );
}

/// `files` written under a directory of their own, `lib.crs` the header of the unit `/lib`.
fn files(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("revision", name);
    fs::create_dir_all(&*root).unwrap();
    for (path, text) in files {
        fs::write(root.join(path), text).unwrap();
    }

    root
}

/// The file `path` under `root` written as `text`, the unit lowered over `baseline` and lowered whole, each with the tables a lowering over it reads. The baseline's paths are made first, as [`edited`] makes them.
fn rewritten(
    root: &Path,
    path: &str,
    text: &str,
    baseline: &PreparedText,
) -> (PreparedText, PreparedText) {
    fs::write(root.join(path), text).unwrap();
    let source = library(root);
    baseline.paths();
    let over = into_core_unit(
        &UnitSource::mounted(&source),
        &[],
        syntax(),
        Some((baseline, true)),
    )
    .unwrap();
    let whole = into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None).unwrap();

    (over, whole)
}

/// The direct interfaces, the export views, the items and what the declarations minted of a unit lowered over a baseline are the ones a whole lowering gives.
fn same_unit(over: &PreparedText, whole: &PreparedText) {
    assert!(over.table == whole.table, "the direct interfaces differ");
    assert!(over.public == whole.public, "the export views differ");
    assert_eq!(over.core(), whole.core());
    assert!(
        over.minted() == whole.minted(),
        "what the declarations minted differs"
    );
    assert!(
        over.imports() == whole.imports(),
        "what each declaration has in scope differs"
    );
    assert_eq!(
        over.paths(),
        whole.paths(),
        "the paths each name is written at, and who may write each, differ"
    );
    let read = |unit: &PreparedText| {
        let lexicon = unit.lexicon();
        let spelling = curios_surface::Spelling::new(syntax()).with_lexicons(&lexicon, &[]);
        whole
            .core()
            .symbols()
            .into_iter()
            .map(|name| {
                (
                    spelling.symbol(&name),
                    spelling.structure_fields(&name).map(<[_]>::to_vec),
                )
            })
            .collect::<Vec<_>>()
    };
    assert_eq!(read(over), read(whole), "the unit's lexicon differs");
    let named = |unit: &PreparedText| {
        unit.anchors()
            .labels()
            .map(|(name, at)| (name.faithful().to_string(), *at))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        named(over),
        named(whole),
        "where each name is written differs"
    );
}

/// A name a declaration states beside its own goes with it where the next text states it no more, a concept's method and a family's constructor alike.
#[test]
fn a_member_renamed_leaves_nothing_of_where_it_was_written() {
    let declared = |member: &str| {
        fill!(
            "pub concept Shown(A: Type): pub Type { one: A, ${member}: A }\n\npub induct Side: pub Type | left() | ${member}() end\n",
            member
        )
    };
    let root = written("member-renamed", &declared("first"));
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(&root, &declared("second"), &baseline);

    same_unit(&over, &whole);
}

/// A binding added to a module another re-exports by a glob is exported by both, the module that re-exports it resolved again for what its `pub use` read.
#[test]
fn a_binding_added_reaches_the_modules_that_re_export_it() {
    let root = files(
        "glob",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
            ("b.crs", "pub use /lib/a/*\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(
        &root,
        "a.crs",
        "pub def x: Type = Type;\n\npub def y: Type = Type;\n",
        &baseline,
    );

    same_unit(&over, &whole);
}

/// A struct's representation made public is an edit to the struct's own text, so a unit lowered over a baseline audits a re-export of it again, as a whole lowering does, in a file the edit left as it was: the struct reaches the public through that re-export alone, its module being private, and the type of a field it now exposes, which the re-export leaves behind, is refused both ways. With that type re-exported beside it, the unit is the one a whole lowering gives.
#[test]
fn a_representation_made_public_is_audited_again_through_its_re_export() {
    let closed =
        "pub struct Hidden : Type { Type }\n\npub struct Open : Type { hidden : Hidden }\n";
    let exposing =
        "pub struct Hidden : Type { Type }\n\npub struct Open : pub Type { hidden : Hidden }\n";
    let root = files(
        "representation",
        &[
            ("lib.crs", "mod a\npub mod b\n"),
            ("a.crs", closed),
            ("b.crs", "pub use /lib/a/{Open}\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    fs::write(root.join("a.crs"), exposing).unwrap();
    let source = library(&root);
    baseline.paths();
    for (lowering, lowered) in [
        (
            "over the baseline",
            into_core_unit(
                &UnitSource::mounted(&source),
                &[],
                syntax(),
                Some((&baseline, true)),
            ),
        ),
        (
            "whole",
            into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None),
        ),
    ] {
        let Err(unlowered) = lowered else {
            panic!("a field's type the re-export leaves behind is refused, lowered {lowering}");
        };
        let error = unlowered.error.to_string();
        assert!(
            error.contains("the public `/lib/b/Open` names `/lib/a/Hidden`"),
            "lowered {lowering}: {error}"
        );
    }

    let (over, whole) = rewritten(&root, "b.crs", "pub use /lib/a/{Open, Hidden}\n", &baseline);
    same_unit(&over, &whole);
}

/// A module the unit no longer declares leaves its tables, with every module under it.
#[test]
fn a_module_taken_away_leaves_the_tables() {
    let root = files(
        "taken",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
            ("b.crs", "pub mod inner {\n    pub def w: Type = Type;\n}\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(&root, "lib.crs", "pub mod a\n", &baseline);

    same_unit(&over, &whole);
}

/// The namespace an inductive makes leaves the tables with the inductive.
#[test]
fn a_family_taken_away_takes_its_namespace() {
    let root = files(
        "family",
        &[
            ("lib.crs", "pub mod a\n"),
            (
                "a.crs",
                "pub induct Colour : pub Type | red() | green() end\n\npub def x: Type = Type;\n",
            ),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(&root, "a.crs", "pub def x: Type = Type;\n", &baseline);

    same_unit(&over, &whole);
}

/// A concept made an inductive of its name, with a constructor named as its method, and back: each module reading the namespace — through a `use`, through a re-export and by its absolute path — lowers as a whole lowering gives it, a method where the namespace is a concept's and a declaration where it is not.
#[test]
fn a_namespace_that_stops_or_starts_being_a_concepts_is_read_again_by_its_readers() {
    let concept = "pub concept C(A: Type): pub Type {\n    meth: A,\n}\n";
    let family = "pub induct C(A: Type): pub Type\n| meth()\nend\n";
    for (name, first, then) in [("concept", concept, family), ("family", family, concept)] {
        let root = files(
            name,
            &[
                (
                    "lib.crs",
                    "pub mod m\npub mod n\npub mod p\npub mod q\npub mod r\n",
                ),
                ("m.crs", first),
                (
                    "n.crs",
                    "use /lib/m/{C}\n\npub def through_use : Type = C/meth(@Type);\n",
                ),
                ("p.crs", "pub use /lib/m/{C}\n"),
                (
                    "q.crs",
                    "use /lib/p/{C}\n\npub def through_reexport : Type = C/meth(@Type);\n",
                ),
                ("r.crs", "pub def absolute : Type = /lib/m/C/meth(@Type);\n"),
            ],
        );
        let baseline =
            into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

        let (over, whole) = rewritten(&root, "m.crs", then, &baseline);

        same_unit(&over, &whole);
    }
}

/// A definition of a module made a constructor of a family of the module's name, and back: the unit is the one a whole lowering gives, and holds no scope of what the name was.
#[test]
fn a_definition_made_a_constructor_of_its_name_leaves_no_scope_behind() {
    let module = "pub mod C {\n    pub def meth: Type = Type;\n}\n";
    let family = "pub induct C: pub Type\n| meth()\nend\n";
    for (name, first, then) in [
        ("def-to-constructor", module, family),
        ("constructor-to-def", family, module),
    ] {
        let root = files(name, &[("lib.crs", "pub mod m\n"), ("m.crs", first)]);
        let baseline =
            into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

        let (over, whole) = rewritten(&root, "m.crs", then, &baseline);

        same_unit(&over, &whole);
    }
}

/// The unit `/dep`, declaring `x`, under a directory of its own.
fn dependency(name: &str) -> (Temporary, PreparedText) {
    let root = files(name, &[("lib.crs", "pub def x : Type = Type;\n")]);
    let source = RootSource::mounted("dep", RootKind::Ordinary, root.join("lib.crs"), &*root);
    let unit = into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None).unwrap();

    (root, unit)
}

/// A unit lowered over a baseline whose writable mounts are not its own asks every declaration: one writing `/dep` lowers as the whole lowering does, to the name that resolved to nothing, where the unit may no longer write `/dep` while it is still mounted and where it is no longer mounted at all.
#[test]
fn a_baseline_lowered_under_another_reach_is_asked_whole() {
    let (_dependency, dep) = dependency("reach-dep");
    let root = files(
        "reach",
        &[
            ("lib.crs", "pub mod a\n"),
            ("a.crs", "pub def y : Type = /dep/x;\n"),
        ],
    );
    let source = library(&root);
    let baseline = into_core_unit(
        &UnitSource::mounted(&source).seeing(vec![Qualifier::from(["dep"])]),
        &[&dep],
        syntax(),
        None,
    )
    .unwrap();

    for predecessors in [&[&dep][..], &[]] {
        baseline.paths();
        let unit = UnitSource::mounted(&source).seeing(Vec::new());
        let over = into_core_unit(&unit, predecessors, syntax(), Some((&baseline, true))).unwrap();
        let whole = into_core_unit(&unit, predecessors, syntax(), None).unwrap();

        same_unit(&over, &whole);
    }
}

/// A binding made private is seen by its module alone, and a binding added is seen as a whole lowering decides.
#[test]
fn a_binding_made_private_is_seen_by_its_module_alone() {
    let root = files(
        "private",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub def x: Type = Type;\n\npub def y: Type = x;\n"),
            ("b.crs", "pub use /lib/a/{y}\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(
        &root,
        "a.crs",
        "def x: Type = Type;\n\npub def y: Type = Type;\n\npub def z: Type = y;\n",
        &baseline,
    );

    same_unit(&over, &whole);
}

/// A name a module comes to re-export is one a glob over that module exports, and a glob over that one, over a baseline as whole: no text of theirs moved, and the module showed no less than before.
#[test]
fn a_re_export_an_edit_adds_is_exported_on_by_the_globs_over_it() {
    let root = files(
        "re-export-added",
        &[
            ("lib.crs", "pub mod a\npub mod b\npub mod c\npub mod d\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
            ("b.crs", "pub use /lib/a/*\n"),
            ("c.crs", "pub use /lib/b/*\n"),
            ("d.crs", "pub def z: Type = Type;\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(
        &root,
        "a.crs",
        "pub use /lib/d/{z}\n\npub def x: Type = Type;\n",
        &baseline,
    );

    same_unit(&over, &whole);
}

/// Two modules that come to re-export each other's name are refused over a baseline as whole, though each held an entry for it in the earlier text: the one the edit left alone is resolved again with the one it touched, so neither entry stands on the other. The name was a third module's, which still declares it, or the touched module's own, which declares it no more; and with the re-export left where it was, the unit lowers both ways.
#[test]
fn a_re_export_cycle_an_edit_closes_is_refused_as_a_whole_lowering_refuses_it() {
    for (name, header, declared, a, closed) in [
        (
            "cycle-third",
            "pub mod a\npub mod b\npub mod d\n",
            "pub def x: Type = Type;\n",
            "pub use /lib/d/{x}\n",
            true,
        ),
        (
            "cycle-own",
            "pub mod a\npub mod b\n",
            "",
            "pub def x: Type = Type;\n",
            true,
        ),
        (
            "cycle-none",
            "pub mod a\npub mod b\npub mod d\n",
            "pub def x: Type = Type;\n",
            "pub use /lib/d/{x}\n",
            false,
        ),
    ] {
        let root = files(
            name,
            &[
                ("lib.crs", header),
                ("d.crs", declared),
                ("a.crs", a),
                ("b.crs", "pub use /lib/a/{x}\n"),
            ],
        );
        let baseline =
            into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();
        let edit = match closed {
            true => "pub use /lib/b/{x}\n".to_string(),
            false => format!("{a}\npub def y: Type = Type;\n"),
        };

        let (over, whole) = outcomes(&root, "a.crs", &edit, &baseline);

        assert_eq!(over, whole, "{name}");
        assert_eq!(whole.contains("re-export cycle"), closed, "{name}: {whole}");
    }
}

/// Two modules that come to re-export each other by a glob export nothing, over a baseline as whole: the name one of them declared in the earlier text is in neither view.
#[test]
fn globs_that_come_to_read_each_other_keep_no_name_of_the_earlier_text() {
    let root = files(
        "cycle-glob",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
            ("b.crs", "pub use /lib/a/*\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(&root, "a.crs", "pub use /lib/b/*\n", &baseline);

    same_unit(&over, &whole);
}

/// The refusal of the file `path` under `root` written as `text`, lowered over `baseline` and lowered whole, each as a report prints it.
fn refusals(root: &Path, path: &str, text: &str, baseline: &PreparedText) -> (String, String) {
    fs::write(root.join(path), text).unwrap();
    let source = library(root);
    let over = into_core_unit(
        &UnitSource::mounted(&source),
        &[],
        syntax(),
        Some((baseline, true)),
    )
    .err()
    .expect("the edit is refused over the baseline");
    let whole = into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None)
        .err()
        .expect("the edit is refused whole");

    (over.error.to_string(), whole.error.to_string())
}

/// A declaration lowered now whose signature names what its readers cannot see is refused as a whole lowering refuses it.
#[test]
fn a_declaration_lowered_now_exposing_a_private_name_is_refused() {
    let root = written(
        "exposing",
        "def hidden: Type = Type;\n\npub def shown: Type = Type;\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = refusals(
        &root,
        "a.crs",
        "def hidden: Type = Type;\n\npub def shown(x: hidden) -> Type => Type;\n",
        &baseline,
    );

    assert_eq!(over, whole);
}

/// A name made private is refused where a kept declaration exposes it, as a whole lowering refuses it: what a name is seen by moved, so every signature is audited again.
#[test]
fn a_name_made_private_refuses_what_exposes_it() {
    let root = written(
        "hidden",
        "pub def hidden: Type = Type;\n\npub def shown(x: hidden) -> Type => Type;\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = refusals(
        &root,
        "a.crs",
        "def hidden: Type = Type;\n\npub def shown(x: hidden) -> Type => Type;\n",
        &baseline,
    );

    assert_eq!(over, whole);
}

/// A private definition of no type made a type under its name refuses a public type that writes it, as a whole lowering refuses it, though the public type is not lowered again: it states a type now, and named a value.
#[test]
fn a_private_value_made_a_type_refuses_the_public_type_that_writes_it() {
    let root = written(
        "formed",
        "pub struct Other: Type { }\n\ndef hidden: Other = Type;\n\npub def shown: Type = {hidden, Other};\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = refusals(
        &root,
        "a.crs",
        "pub struct Other: Type { }\n\nstruct hidden: Type { }\n\npub def shown: Type = {hidden, Other};\n",
        &baseline,
    );

    assert_eq!(over, whole);
}

/// A concept, two records and `rest` after them.
fn witnessed(rest: &str) -> String {
    [
        "pub concept Show(A: Type): pub Type { show: A }\n\n",
        "pub struct Foo: pub Type { }\n\n",
        "pub struct Bar: pub Type { }\n\n",
        rest,
    ]
    .concat()
}

/// A witness an edit elsewhere does not reach keeps its name, and nothing of it is lowered again.
#[test]
fn a_witness_no_edit_reaches_keeps_its_name() {
    let root = written(
        "witness-kept",
        &witnessed("satisfy Show(Foo) { show = Foo { } }\n\npub def x: Type = Type;\n"),
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(
        &root,
        &witnessed("satisfy Show(Foo) { show = Foo { } }\n\npub def x: Type = Foo;\n"),
        &baseline,
    );

    same_unit(&over, &whole);
    assert_eq!(anew(&over), ["/lib/a/x"]);
}

/// A witness whose key reads a declaration lowered again is named by what its key reads now.
#[test]
fn a_witness_whose_key_read_moved_is_named_again() {
    let root = written(
        "witness-rekeyed",
        &witnessed("pub def Shown: Type = Foo;\n\nsatisfy Show(Shown) { show = Foo { } }\n"),
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(
        &root,
        &witnessed("pub def Shown: Type = Bar;\n\nsatisfy Show(Shown) { show = Foo { } }\n"),
        &baseline,
    );

    same_unit(&over, &whole);
}

/// A witness whose key reads a declaration that spells no type any more takes back the name it is lowered under, its place among its module's. The one before it keeps its name.
#[test]
fn a_witness_whose_key_is_spelled_no_longer_takes_back_the_name_it_is_lowered_under() {
    let shown = |shown: &str| {
        witnessed(&fill!(
            "pub def Shown: Type = ${shown};\n\nsatisfy Show(Bar) { show = Bar { } }\n\nsatisfy Show(Shown) { show = Foo { } }\n",
            shown
        ))
    };
    let root = written("witness-unspelled", &shown("Foo"));
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(&root, &shown("(Foo, Bar).0"), &baseline);

    same_unit(&over, &whole);
}

/// Two witnesses that exchange names, and one that takes the name another gives up, each keep what its own text minted: in the module the edit touches, and in one passed unentered.
#[test]
fn witnesses_that_take_each_others_names_keep_what_each_minted() {
    let declared = |first: &str, second: &str| {
        fill!(
            "pub concept Show(A: Type): pub Type { show: A }\n\npub struct Foo: pub Type { }\n\npub struct Bar: pub Type { }\n\npub struct Baz: pub Type { }\n\npub def First: Type = ${first};\n\npub def Second: Type = ${second};\n\n",
            first,
            second
        )
    };
    let witnesses = "satisfy /lib/a/Show(/lib/a/First) { show = (x) => /lib/a/Foo { } }\n\nsatisfy /lib/a/Show(/lib/a/Second) { show = (y, z) => /lib/a/Foo { } }\n";
    for (name, beside, apart) in [
        ("witness-exchange-walked", witnesses, ""),
        ("witness-exchange-passed", "", witnesses),
    ] {
        let text = |first: &str, second: &str| [declared(first, second).as_str(), beside].concat();
        let root = files(
            name,
            &[
                ("lib.crs", "pub mod a\npub mod b\n"),
                ("a.crs", &text("Foo", "Bar")),
                ("b.crs", apart),
            ],
        );
        let baseline =
            into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

        for (first, second) in [("Bar", "Foo"), ("Bar", "Baz")] {
            let (over, whole) = rewritten(&root, "a.crs", &text(first, second), &baseline);

            same_unit(&over, &whole);
            assert_eq!(
                zeros_of(&over),
                zeros_of(&whole),
                "{name}: {first}, {second}"
            );
        }
    }
}

/// A witness written ahead of a kept one at the same concept and key takes the kept one's place among its module's, and the kept one the next.
#[test]
fn a_witness_written_ahead_of_one_alike_takes_its_place() {
    let root = written(
        "witness-alike",
        &witnessed("satisfy Show(Foo) { show = Foo { } }\n"),
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = edited(
        &root,
        &witnessed(
            "satisfy Show(Foo) { show = Foo { } }\n\nsatisfy Show(Foo) { show = Foo { } }\n",
        ),
        &baseline,
    );

    same_unit(&over, &whole);
}

/// The lints and the unread sites of a unit, each as what it is about and the span it stands at, sorted: a lowering over a baseline and a whole one gather them in orders of their own, and a unit puts its lints in reading order.
fn zeros_of(unit: &PreparedText) -> Vec<String> {
    let placed = |at: Option<curios_core::Extent>| {
        at.and_then(|at| Anchors::resolved(&[unit.anchors()], &at))
    };
    let lints = unit.lints().iter().map(|lint| {
        format!(
            "{} {} at {:?}",
            lint.kind.name(),
            lint.report(&[]).message(),
            placed(lint.at)
        )
    });
    let minted = unit.minted();
    let unread = minted
        .each()
        .flat_map(|(_, mints)| &mints.unread)
        .chain(&minted.entry.unread)
        .map(|site| {
            let (what, at) = match site {
                curios_core::Unread::Binder {
                    name,
                    at,
                    binder,
                    field,
                } => (format!("binder {name} {binder:?} {field}"), at),
                curios_core::Unread::Wildcard {
                    at,
                    binder,
                    alternative,
                    in_type,
                } => (format!("wildcard {binder:?} {alternative} {in_type}"), at),
                curios_core::Unread::Let {
                    name,
                    at,
                    pattern,
                    value,
                    binders,
                    bare,
                    cases,
                } => (
                    format!(
                        "let {name:?} {bare} {binders:?} {:?} {:?} {:?}",
                        placed(*pattern),
                        placed(*value),
                        cases.iter().map(|at| placed(*at)).collect::<Vec<_>>()
                    ),
                    at,
                ),
            };
            format!("{what} at {:?}", placed(*at))
        });
    let mut found = lints.chain(unread).collect::<Vec<_>>();
    found.sort();
    found
}

/// `a.crs` lowered whole, then written as each of `edits` in turn over the last lowering: at each, the zeros of the unit lowered over the last and of a whole lowering are one.
fn same_zeros(name: &str, first: &str, edits: &[&str]) {
    let root = written(name, first);
    let mut baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();
    for edit in edits {
        let (over, whole) = edited(&root, edit, &baseline);
        assert_eq!(zeros_of(&over), zeros_of(&whole), "after writing {edit:?}");
        baseline = over;
    }
}

/// An import a kept declaration reads nothing through, one of its binders hiding it, is unused over a baseline as whole: where the declaration is asked again, its own file written, and where it is kept unasked, another file written. One that reads the import uses it both ways.
#[test]
fn an_import_only_a_binder_hides_is_unused_where_its_declaration_is_kept() {
    let exporting = "pub def x: Type = Type;\n";
    for (name, declared, unused) in [
        ("lint-hidden", "pub def f(x: Type) -> Type => x;\n", true),
        ("lint-read", "pub def f: Type = x;\n", false),
    ] {
        let importing = format!("use /lib/a/{{x}}\n\n{declared}");
        for (edited, text) in [
            ("b.crs", format!("{importing}\npub def g: Type = Type;\n")),
            ("a.crs", format!("{exporting}\npub def g: Type = Type;\n")),
        ] {
            let root = files(
                &format!("{name}-{}", &edited[..1]),
                &[
                    ("lib.crs", "pub mod a\npub mod b\n"),
                    ("a.crs", exporting),
                    ("b.crs", &importing),
                ],
            );
            let baseline =
                into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

            let (over, whole) = rewritten(&root, edited, &text, &baseline);

            let zeros = zeros_of(&whole);
            assert_eq!(zeros_of(&over), zeros, "{name}, {edited} written");
            assert_eq!(
                zeros.iter().any(|zero| zero.contains("unused-import")),
                unused,
                "{name}, {edited} written: {zeros:?}"
            );
        }
    }
}

/// A name a module's scope gains under a kept declaration's binder is hidden by it, over a baseline as whole: the scope bound nothing there when the declaration was lowered, which is an answer the edit moves. An import of any other name hides nothing.
#[test]
fn a_name_gained_under_a_binder_is_hidden_by_it() {
    let declared = "pub def f(x: Type) -> Type => x;\n";
    for (name, imported, hides) in [("gained-hidden", "x", 1), ("gained-apart", "y", 0)] {
        let root = files(
            name,
            &[
                ("lib.crs", "pub mod a\npub mod b\n"),
                (
                    "a.crs",
                    "pub def x: Type = Type;\n\npub def y: Type = Type;\n",
                ),
                ("b.crs", declared),
            ],
        );
        let baseline =
            into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

        let (over, whole) = rewritten(
            &root,
            "b.crs",
            &format!("use /lib/a/{{{imported}}}\n\n{declared}"),
            &baseline,
        );

        let hidden = |unit: &PreparedText| {
            unit.minted()
                .each()
                .flat_map(|(_, mints)| mints.hides.clone())
                .collect::<Vec<_>>()
        };
        assert_eq!(hidden(&over), hidden(&whole), "{name}");
        assert_eq!(hidden(&whole).len(), hides, "{name}");
    }
}

/// A private declaration whose one reader stops reading it becomes unused, and one a reader starts to read becomes used again.
#[test]
fn a_declaration_its_reader_drops_becomes_unused() {
    same_zeros(
        "lint-dropped",
        "def helper: Type = Type;\n\npub def x: Type = helper;\n",
        &[
            "def helper: Type = Type;\n\npub def x: Type = Type;\n",
            "def helper: Type = Type;\n\npub def x: Type = helper;\n",
        ],
    );
}

/// Private declarations that read one another and nothing reaches are unused, a cycle among them included, and a root that reaches one of them reaches the rest.
#[test]
fn a_cycle_nothing_reaches_is_unused() {
    same_zeros(
        "lint-cycle",
        "def even(n: Type) -> Type => odd(n);\n\ndef odd(n: Type) -> Type => even(n);\n\npub def x: Type = even(Type);\n",
        &[
            "def even(n: Type) -> Type => odd(n);\n\ndef odd(n: Type) -> Type => even(n);\n\npub def x: Type = Type;\n",
            "def even(n: Type) -> Type => odd(n);\n\ndef odd(n: Type) -> Type => even(n);\n\npub def x: Type = odd(Type);\n",
        ],
    );
}

/// What a declaration kept unused by a `_` reads is used, goes unused with its reader once the reader's `_` is dropped, and is used again once it is back.
#[test]
fn what_a_declaration_kept_unused_reads_follows_its_prefix() {
    same_zeros(
        "lint-kept",
        "def helper: Type = Type;\n\ndef _scratch: Type = helper;\n\npub def x: Type = Type;\n",
        &[
            "def helper: Type = Type;\n\ndef scratch: Type = helper;\n\npub def x: Type = Type;\n",
            "def helper: Type = Type;\n\ndef _scratch: Type = helper;\n\npub def x: Type = Type;\n",
        ],
    );
}

/// A declaration the procedure that proves a bound may write into a proof is used over a baseline as in a whole lowering, wherever it stands and with nothing naming it: the fixture registry places the theorem a certificate is checked by in a private module of `/std`, which the edit leaves as it was, so only what the baseline's lowering kept decides it.
#[test]
fn a_declaration_the_prover_writes_into_a_proof_is_used_over_a_baseline() {
    let root = files(
        "lint-prover",
        &[("lib.crs", "pub mod Int\n"), ("Int.crs", "mod linear\n")],
    );
    let dir: &Path = &root;
    fs::create_dir_all(dir.join("Int")).unwrap();
    fs::write(dir.join("Int/linear.crs"), "def whole: Type = Type;\n").unwrap();
    let source = || RootSource::mounted("std", RootKind::Ordinary, dir.join("lib.crs"), dir);
    let baseline = into_core_unit(&UnitSource::mounted(&source()), &[], syntax(), None).unwrap();
    assert_eq!(zeros_of(&baseline), Vec::<String>::new());

    fs::write(
        dir.join("Int.crs"),
        "mod linear\n\ndef beside: Type = Type;\n",
    )
    .unwrap();
    baseline.paths();
    let source = source();
    let over = into_core_unit(
        &UnitSource::mounted(&source),
        &[],
        syntax(),
        Some((&baseline, true)),
    )
    .unwrap();
    let whole = into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None).unwrap();

    assert_eq!(zeros_of(&whole).len(), 1, "{:?}", zeros_of(&whole));
    assert_eq!(zeros_of(&over), zeros_of(&whole));
}

/// A private module every declaration of which goes unused is reported once, at the module, and a declaration added that reads one of them lifts the fold.
#[test]
fn a_private_module_whose_declarations_go_unused_is_folded() {
    same_zeros(
        "lint-module",
        "mod inner {\n    pub def w: Type = Type;\n}\n\npub def x: Type = inner/w;\n",
        &[
            "mod inner {\n    pub def w: Type = Type;\n}\n\npub def x: Type = Type;\n",
            "mod inner {\n    pub def w: Type = Type;\n}\n\npub def x: Type = Type;\n\npub def y: Type = inner/w;\n",
        ],
    );
}

/// A declaration beside a module of its name is counted in the module that declares it, so an edit leaves a module with a used declaration unfolded, folds it once the declaration beside it alone is used, and reports that one by itself where nothing is.
#[test]
fn a_declaration_beside_a_module_of_its_name_is_counted_where_it_is_declared() {
    let module = "mod inner {\n    pub def w: Type = Type;\n\n    pub def v: Type = Type;\n}\n\n";
    let [neither, used, beside] = ["Type", "inner/v", "inner"]
        .map(|read| format!("{module}def inner: Type = Type;\n\npub def x: Type = {read};\n"));

    same_zeros(
        "lint-named-alike",
        &neither,
        &[&used, &beside, &neither, &used],
    );
}

/// `a.crs` written as each of `texts` in turn, each lowered over the last: at each, an import is told where the text's flag says so and nowhere else, and the zeros are a whole lowering's.
#[track_caller]
fn tells_an_import(name: &str, texts: &[(&str, bool)]) {
    let root = written(name, "");
    let mut baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();
    for (text, told) in texts {
        let (over, whole) = edited(&root, text, &baseline);
        let zeros = zeros_of(&over);
        assert_eq!(zeros, zeros_of(&whole), "after writing {text:?}");
        assert_eq!(
            zeros.iter().any(|zero| zero.contains("unused-import")),
            *told,
            "after writing {text:?}: {zeros:?}"
        );
        baseline = over;
    }
}

/// An import in a body an edit leaves unread is told once what it selects is dead, and not once it is read again.
#[test]
fn an_import_is_told_where_an_edit_elsewhere_leaves_what_it_selects_dead() {
    let modules = "mod inner {\n    pub def x: Type = Type;\n}\n\nmod reads {\n    use /lib/a/inner/{x}\n\n    pub def z: Type = x;\n\n    pub def kept: Type = Type;\n}\n\npub def w: Type = reads/kept;\n\n";
    let [read, unread] = ["reads/z", "Type"].map(|y| format!("{modules}pub def y: Type = {y};\n"));

    tells_an_import(
        "lint-dead-import",
        &[
            (read.as_str(), false),
            (unread.as_str(), true),
            (read.as_str(), false),
            (unread.as_str(), true),
        ],
    );
}

/// An import of what a private module declares is told while nothing live reads it, and not once the module is made public: what it declares is then handed out, though no reader of it moved.
#[test]
fn an_import_is_no_longer_told_where_its_module_is_made_public() {
    let modules = "mod inner {\n    pub def x: Type = Type;\n}\n\nmod reads {\n    use /lib/a/inner/{x}\n\n    def z: Type = x;\n\n    pub def kept: Type = Type;\n}\n\npub def w: Type = reads/kept;\n";
    let [closed, open] = ["", "pub "].map(|shown| format!("{shown}{modules}"));

    tells_an_import(
        "lint-dead-import-opened",
        &[
            (closed.as_str(), true),
            (open.as_str(), false),
            (closed.as_str(), true),
        ],
    );
}

/// An import told in a module an edit takes away is told no longer, though what it selected is dead still, and is told again where the module is written back.
#[test]
fn an_import_is_no_longer_told_where_the_module_that_holds_it_is_taken_away() {
    let inner = "mod inner {\n    pub def x: Type = Type;\n}\n\n";
    let reads = "mod reads {\n    use /lib/a/inner/{x}\n\n    def z: Type = x;\n\n    pub def kept: Type = Type;\n}\n\n";
    let held = [inner, reads, "pub def w: Type = reads/kept;\n"].concat();
    let taken = [inner, "pub def w: Type = Type;\n"].concat();

    tells_an_import(
        "lint-dead-import-taken",
        &[
            (held.as_str(), true),
            (taken.as_str(), false),
            (held.as_str(), true),
        ],
    );
}

/// A declaration made private is reported where nothing reads it, and made public again is not.
#[test]
fn a_declaration_made_private_is_reported_where_nothing_reads_it() {
    same_zeros(
        "lint-private",
        "pub def w: Type = Type;\n\npub def x: Type = Type;\n",
        &[
            "def w: Type = Type;\n\npub def x: Type = Type;\n",
            "pub def w: Type = Type;\n\npub def x: Type = Type;\n",
        ],
    );
}

/// The outcome of the file `path` under `root` written as `text`, lowered over `baseline` and lowered whole: the refusal each prints, or that each lowered.
fn outcomes(root: &Path, path: &str, text: &str, baseline: &PreparedText) -> (String, String) {
    fs::write(root.join(path), text).unwrap();
    let source = library(root);
    let outcome = |lowered: Result<PreparedText, crate::Unlowered>| match lowered {
        Ok(_) => "lowered".to_string(),
        Err(unlowered) => unlowered.error.to_string(),
    };

    (
        outcome(into_core_unit(
            &UnitSource::mounted(&source),
            &[],
            syntax(),
            Some((baseline, true)),
        )),
        outcome(into_core_unit(
            &UnitSource::mounted(&source),
            &[],
            syntax(),
            None,
        )),
    )
}

/// An alias lowered again has the unit audited whole, every definition and re-export of the unit made read where the walk did not lower it, and the unit lowers or is refused as a whole lowering is.
#[test]
fn an_alias_lowered_again_is_audited_with_the_whole_unit() {
    let root = written(
        "alias",
        "struct Hidden: Type { }\n\npub struct Shown: pub Type { }\n\npub def Alias: Type = Shown;\n\npub def used(x: Alias) -> Type => Type;\n",
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    for text in [
        "struct Hidden: Type { }\n\npub struct Shown: pub Type { }\n\npub def Alias: Type = Hidden;\n\npub def used(x: Alias) -> Type => Type;\n",
        "struct Hidden: Type { }\n\npub struct Shown: pub Type { }\n\npub def Alias: Type = Shown;\n\npub def used(x: Alias) -> Type => Type;\n\npub def more(x: Alias) -> Type => Type;\n",
    ] {
        let (over, whole) = outcomes(&root, "a.crs", text, &baseline);
        assert_eq!(over, whole, "after writing {text:?}");
    }
}

/// A witness of a file no edit touched whose key read a declaration of another file lowered again is named by what its key reads now, its module passed unentered.
#[test]
fn a_witness_of_a_standing_file_whose_key_read_moved_is_named_again() {
    let declared = |shown: &str| {
        [
            "pub concept Show(A: Type): pub Type { show: A }\n\n",
            "pub struct Foo: pub Type { }\n\n",
            "pub struct Bar: pub Type { }\n\n",
            "pub def Shown: Type = ",
            shown,
            ";\n",
        ]
        .concat()
    };
    let root = files(
        "witness-file",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", &declared("Foo")),
            (
                "b.crs",
                "satisfy /lib/a/Show(/lib/a/Shown) { show = /lib/a/Foo { } }\n",
            ),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(&root, "a.crs", &declared("Bar"), &baseline);

    same_unit(&over, &whole);
}

/// The `foreign` declarations of modules no edit reaches are the ones a whole lowering makes, with one lowered again between them, the modules passed unentered.
#[test]
fn a_foreign_no_edit_reaches_is_kept_beside_one_lowered_again() {
    let root = files(
        "foreign",
        &[
            ("lib.crs", "pub mod a\npub mod b\npub mod c\n"),
            ("a.crs", "foreign first_row(Nat) -> Nat;\n"),
            ("b.crs", "foreign middle_row(Nat) -> Nat;\n"),
            ("c.crs", "foreign last_row(Nat) -> Nat;\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (over, whole) = rewritten(
        &root,
        "b.crs",
        "foreign middle_row(Bytes) -> Nat;\n",
        &baseline,
    );

    same_unit(&over, &whole);
    assert_eq!(anew(&over), ["/lib/b/middle_row"]);
}

/// A binding made private is spelled by its own module alone, and a binding a module starts to re-export is spelled at the new path too: the baseline's paths revised where the audiences were read again are the ones a whole lowering makes.
#[test]
fn the_paths_a_report_spells_by_are_revised_where_audiences_moved() {
    let root = files(
        "paths",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub def x: Type = Type;\n\npub def y: Type = x;\n"),
            ("b.crs", "pub def z: Type = Type;\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let (private, whole) = rewritten(
        &root,
        "a.crs",
        "def x: Type = Type;\n\npub def y: Type = x;\n",
        &baseline,
    );
    same_unit(&private, &whole);
    assert_ne!(private.paths(), baseline.paths());

    let (reexported, whole) = rewritten(
        &root,
        "b.crs",
        "pub use /lib/a/{y}\n\npub def z: Type = Type;\n",
        &private,
    );
    same_unit(&reexported, &whole);
    assert_ne!(reexported.paths(), private.paths());
}

/// `path` under `root` written as `text`, and the unit lowered over `baseline`, its baseline's paths made by nothing, and lowered whole.
fn lowered_over(
    root: &Path,
    path: &str,
    text: &str,
    baseline: &PreparedText,
) -> (PreparedText, PreparedText) {
    fs::write(root.join(path), text).unwrap();
    let source = library(root);
    let over = into_core_unit(
        &UnitSource::mounted(&source),
        &[],
        syntax(),
        Some((baseline, true)),
    )
    .unwrap();
    let whole = into_core_unit(&UnitSource::mounted(&source), &[], syntax(), None).unwrap();

    (over, whole)
}

/// A unit lowered over a baseline no report spelled by makes the baseline's paths once, where a report over the unit first asks, and revises them, as does every unit lowered over that baseline after it; a unit lowered over one that made no paths revises the paths of the one before that, with the names both read again.
#[test]
fn paths_no_report_asked_for_are_made_once_and_revised_after() {
    let root = files(
        "paths-deferred",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
            ("b.crs", "pub def z: Type = Type;\n"),
        ],
    );
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();
    let made = |unit: &PreparedText| {
        unit.paths
            .get()
            .is_some_and(|cell| cell.made.get().is_some())
    };

    let (first, whole) = lowered_over(&root, "a.crs", "def x: Type = Type;\n", &baseline);
    assert!(!made(&baseline), "nothing asked for the baseline's paths");
    assert_eq!(first.paths(), whole.paths());
    assert!(
        made(&baseline),
        "a report over the unit made the baseline's paths"
    );

    let (second, whole) = lowered_over(
        &root,
        "a.crs",
        "pub def x: Type = Type;\n\npub def w: Type = Type;\n",
        &baseline,
    );
    let (third, third_whole) = lowered_over(
        &root,
        "b.crs",
        "pub use /lib/a/{w}\n\npub def z: Type = Type;\n",
        &second,
    );
    assert!(!made(&second), "nothing asked for the second unit's paths");
    assert_eq!(third.paths(), third_whole.paths());
    assert_eq!(second.paths(), whole.paths());
}
