//! What a unit keeps of each of its files: a later lowering that reads a file as the text a baseline read takes what the baseline read of it, and parses the file only where a declaration of it is lowered again.

use {
    crate::into_core::{Head, Headed, Loaded, Scan, UnitSource, into_core_unit, test_support::*},
    curios_common::{Filed, Qualifier, RootKind, Source, Span, test_support::*},
    curios_surface::{RootSource, tree_of},
    std::{collections::BTreeMap, fs, path::Path, rc::Rc, slice, sync::Arc},
};

/// `files` written under a directory of their own, `lib.crs` the header of the unit `/lib`.
fn written(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("scan", name);
    fs::create_dir_all(&*root).unwrap();
    for (path, text) in files {
        fs::write(root.join(path), text).unwrap();
    }

    root
}

/// The unit `/lib` as the files under `root` hold it now.
fn library(root: &Path) -> RootSource {
    RootSource::mounted("lib", RootKind::Ordinary, root.join("lib.crs"), root)
}

/// One item of every kind a module holds, and one the parser cannot read.
const EVERY_KIND: &str = "use /lib/b/{z}

pub mod inner {
    pub def w: Type = Type;
}

pub def x: Type = Type;

pub induct Colour : pub Type | red() | green() end

pub struct Box: pub Type {
    held: Type,
}

pub concept Shown(A: Type): pub Type {
    shown(A) -> Type,
}

test nothing => x;

pub def unread: Type = ;
";

#[test]
fn a_file_read_as_the_text_a_baseline_read_is_not_parsed() {
    let root = written(
        "standing",
        &[
            ("lib.crs", "pub mod a\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
        ],
    );
    let module = Qualifier::from(["lib", "a"]);
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    let source = library(&root);
    let loaded = Loaded::of(
        &UnitSource::mounted(&source),
        Some(baseline.scans()),
        &module,
    )
    .unwrap();

    assert!(
        loaded.tree.get().is_none(),
        "a file whose text stands was parsed"
    );
    assert!(
        Rc::ptr_eq(&loaded.heads, &baseline.scans()[&module].heads),
        "a text this thread already holds is the source its scan lies in, and nothing is placed again"
    );
    assert_eq!(
        source.reads().len(),
        1,
        "a file read for its text is a file the unit read"
    );
}

#[test]
fn a_file_whose_text_changed_is_parsed() {
    let root = written(
        "changed",
        &[
            ("lib.crs", "pub mod a\n"),
            ("a.crs", "pub def x: Type = Type;\n"),
        ],
    );
    let module = Qualifier::from(["lib", "a"]);
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    fs::write(
        root.join("a.crs"),
        "pub def x: Type = Type;\n\npub def y: Type = x;\n",
    )
    .unwrap();
    let source = library(&root);
    let loaded = Loaded::of(
        &UnitSource::mounted(&source),
        Some(baseline.scans()),
        &module,
    )
    .unwrap();

    assert!(loaded.tree.get().is_some());
    assert_eq!(
        loaded.heads.len(),
        2,
        "what a changed file declares is read off its own text"
    );
}

/// A unit restored from a cabinet holds each scan in a source of its own, and one built elsewhere under another path: what the scan kept is the heads a parse of the file as read gives, every position in the file that was read.
#[test]
fn what_a_scan_kept_is_placed_in_the_file_as_it_is_read() {
    let root = written(
        "placed",
        &[("lib.crs", "pub mod a\n"), ("a.crs", EVERY_KIND)],
    );
    let module = Qualifier::from(["lib", "a"]);
    let elsewhere = Source::held("elsewhere/a.crs", EVERY_KIND);
    let scans = BTreeMap::from([(
        module,
        Rc::new(Filed::new(Scan {
            source: Arc::clone(&elsewhere),
            heads: Rc::new(Headed::of(&tree_of(&elsewhere).unwrap())),
        })),
    )]);

    let source = library(&root);
    let loaded = Loaded::of(&UnitSource::mounted(&source), Some(&scans), &module).unwrap();

    assert!(
        loaded.tree.get().is_none(),
        "a file whose text stands was parsed"
    );
    let (_, read) = source.reads().pop().expect("the file was read");
    assert_eq!(
        format!("{:?}", loaded.heads),
        format!("{:?}", Headed::of(&tree_of(&read).unwrap())),
    );
}

/// Placing a scan's heads copies them, writes the copy's places and frees them, each a walk of its own: on a test thread none that keeps a hundred bytes a level gets through this nest without room to recurse.
#[test]
fn heads_nested_twenty_thousand_deep_are_copied_placed_and_freed() {
    const DEPTH: usize = 20_000;
    let kept = Source::held("elsewhere/a.crs", "");
    let read = Source::held("a.crs", "");
    let innermost = Headed {
        head: Head::Witness,
        own: None,
    };
    let outermost = (0..DEPTH).fold(innermost, |below, _| Headed {
        head: Head::Mod {
            label: "m".into(),
            vis_pub: false,
            span: None,
            inline: Some(vec![below].into()),
        },
        own: Some(Span::new(Arc::clone(&kept), 0, 0)),
    });

    let placed = outermost.rebased(&read);

    let mut depth = 0;
    let mut heads = slice::from_ref(&placed);
    while let [
        Headed {
            head: Head::Mod {
                inline: Some(inner),
                ..
            },
            own: Some(own),
        },
    ] = heads
    {
        assert!(Arc::ptr_eq(&own.source, &read));
        depth += 1;
        heads = inner;
    }
    assert_eq!(depth, DEPTH);
}

/// A declaration of a standing file is lowered from its tree where a name it wrote resolves elsewhere, which is what parses the file: the unit is the one lowering the whole of it gives.
#[test]
fn a_standing_file_is_parsed_where_a_declaration_of_it_is_lowered_again() {
    let files = [
        ("lib.crs", "pub mod a\npub mod b\npub mod c\npub mod d\n"),
        (
            "a.crs",
            "pub def y: Type = /lib/b/x;\n\npub def z: Type = Type;\n",
        ),
        ("b.crs", "pub use /lib/c/{x}\n"),
        ("c.crs", "pub def x: Type = Type;\n"),
        ("d.crs", "pub def x: Type = Type;\n"),
    ];
    let root = written("lowered-again", &files);
    let baseline =
        into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    fs::write(root.join("b.crs"), "pub use /lib/d/{x}\n").unwrap();
    let over = crate::into_core::into_core_unit(
        &UnitSource::mounted(&library(&root)),
        &[],
        syntax(),
        Some((&baseline, true)),
    )
    .unwrap();
    let whole = into_core_unit(&UnitSource::mounted(&library(&root)), &[], syntax(), None).unwrap();

    assert_eq!(over.core(), whole.core());
    assert_eq!(
        over.lowered_anew()
            .expect("lowered over a baseline")
            .iter()
            .map(|name| name.faithful().to_string())
            .collect::<Vec<_>>(),
        ["/lib/a/y"],
        "every declaration but the one whose name moved is the baseline's"
    );
}

/// The header of a module checked on its own is one of its files: a later lowering that reads the same text does not parse it, and one whose text moved does.
#[test]
fn a_root_modules_header_read_as_a_baseline_read_it_is_not_parsed() {
    let root = written("root-header", &[("alone.crs", "pub def x: Type = Type;\n")]);
    let file = root.join("alone.crs");
    let baseline = into_core_unit(
        &UnitSource::mounted(&RootSource::root(&file)),
        &[],
        syntax(),
        None,
    )
    .unwrap();
    let parsed_again = || {
        let source = RootSource::root(&file);
        let loaded = Loaded::of(
            &UnitSource::mounted(&source),
            Some(baseline.scans()),
            &Qualifier::empty(),
        )
        .unwrap();

        loaded.tree.get().is_some()
    };

    assert!(!parsed_again(), "a header whose text stands was parsed");
    fs::write(&file, "pub def y: Type = Type;\n").unwrap();
    assert!(parsed_again(), "a header whose text moved was not");
}
