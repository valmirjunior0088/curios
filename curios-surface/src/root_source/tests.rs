//! Whether a `mod` chain reaches a module, and when a file is parsed again.

use {
    super::*,
    crate::*,
    curios_common::{Qualifier, RootKind, Source, SourceName, test_support::*},
    std::{fs, os::unix, path::Path, sync::Arc},
};

/// An entry's header is the one file a loader never reads, so its `mod` chain is walked from the items the entry was parsed into: a module reached through a file module below it counts, and one nothing declares does not.
#[test]
fn an_entry_declares_what_its_mod_chain_reaches() {
    let root = tree(
        "entry-declares",
        &[
            ("serve.crs", "mod helper\n/std/print(\"\")\n"),
            ("helper.crs", "mod deep\n"),
            ("helper/deep.crs", ""),
            ("stray.crs", ""),
        ],
    );
    let (entrypoint, loader, _) =
        open_entrypoint(&root.join("serve.crs"), None).expect("the entry parses");
    let declares = |qualifier: Qualifier| {
        loader
            .entry_declares(&entrypoint.module.items, &qualifier)
            .expect("every header on the chain reads")
    };

    assert!(declares(Qualifier::from(["helper"])));
    assert!(declares(Qualifier::from(["helper", "deep"])));
    assert!(!declares(Qualifier::from(["stray"])));
}

/// The files a unit is written in are its header and every file module a `mod` chain reaches from it, in declaration order — a file beside them that nothing declares is none of them — and an entry's are the modules its own `mod` chain reaches.
#[test]
fn the_declared_files_are_what_the_mod_chains_reach() {
    let root = tree(
        "declared-files",
        &[
            ("lib.crs", "pub mod parse\n"),
            ("parse.crs", "pub mod lexer\n"),
            ("parse/lexer.crs", ""),
            ("stray.crs", ""),
            ("serve.crs", "mod helper\n/std/print(\"\")\n"),
            ("helper.crs", ""),
        ],
    );

    let library = RootSource::mounted(
        "json",
        RootKind::Ordinary,
        root.join("lib.crs"),
        root.to_path_buf(),
    );
    assert_eq!(
        library.declared_files().expect("every header reads"),
        vec![
            root.join("lib.crs"),
            root.join("parse.crs"),
            root.join("parse/lexer.crs"),
        ]
    );

    let (entrypoint, loader, _) =
        open_entrypoint(&root.join("serve.crs"), None).expect("the entry parses");
    assert_eq!(
        loader
            .entry_declared_files(&entrypoint.module.items)
            .expect("every header reads"),
        vec![root.join("helper.crs")]
    );
}

/// Text written as a module is supplied as a unit of its own at the prefix given, its header held rather than read.
#[test]
fn text_written_as_a_module_is_supplied_at_the_prefix_given() {
    let unit = RootSource::supplied_module(
        "stdin",
        &Source::named(SourceName::stdin(), "pub def one : /std/Nat = 1;\n"),
    )
    .expect("items alone are a module");

    assert_eq!(
        unit.mounts()
            .into_iter()
            .map(|mount| mount.prefix)
            .collect::<Vec<_>>(),
        vec![Qualifier::from(["stdin"])]
    );
    assert!(matches!(
        unit.load(&Qualifier::from(["stdin"])),
        Ok(module) if module.items.len() == 1
    ));
}

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("root-source", name);

    for (path, source) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// A module is declared when a `mod` chain from the header reaches it — through a file module, through an inline body, or as the header itself — and a file the chain never names is not, wherever it sits.
#[test]
fn a_module_is_declared_when_a_mod_chain_from_the_header_reaches_it() {
    let root = tree(
        "declares-module",
        &[
            (
                "lib.crs",
                "pub mod parse\n\npub mod inline {\n    pub mod deep\n}\n",
            ),
            ("parse.crs", "pub mod lexer\n"),
            ("parse/lexer.crs", ""),
            ("inline/deep.crs", ""),
            ("stray.crs", ""),
            ("parse/stray.crs", ""),
        ],
    );
    let source = RootSource::mounted(
        "json",
        RootKind::Ordinary,
        root.join("lib.crs"),
        root.to_path_buf(),
    );

    for (module, declared) in [
        ("/json", true),
        ("/json/parse", true),
        ("/json/parse/lexer", true),
        ("/json/inline/deep", true),
        ("/json/stray", false),
        ("/json/parse/stray", false),
        ("/other", false),
    ] {
        let qualifier = Qualifier::from(module.split('/').filter(|s| !s.is_empty()));
        assert_eq!(
            source.declares_module(&qualifier).unwrap(),
            declared,
            "{module}"
        );
    }
}

/// A header that declares no such module may have declared it in a line the parser could not read, so the chain could not be read there: whether the file is the unit's is not known. A module a line that was read declares is the unit's all the same, and an item that could be no `mod` line says nothing of one.
#[test]
fn a_header_whose_mod_line_was_not_read_answers_that_it_could_not_be() {
    let root = tree(
        "declares-unread",
        &[
            ("lib.crs", "pub mod = area\npub mod parse\npub mod whole\n"),
            ("parse.crs", "pub mod {\n"),
            ("whole.crs", "pub def : /std/Nat = 1;\npub mod inner\n"),
        ],
    );
    let source = json(&root);
    let declares = |path: &str| source.declares_module(&Qualifier::from(path.split('/')));

    for read in ["json/parse", "json/whole", "json/whole/inner"] {
        assert!(declares(read).unwrap(), "{read}");
    }
    assert!(!declares("json/whole/area").unwrap());
    for unread in ["json/area", "json/area/deep", "json/parse/lexer"] {
        let error = declares(unread).expect_err(unread);
        assert!(
            error.report().message().contains("syntax error"),
            "{unread}"
        );
    }
}

/// The walk reads through the overlay as discovery does, so a `mod` an editor has written and not saved already declares its module.
#[test]
fn an_unsaved_mod_declares_its_module_through_the_overlay() {
    let root = tree("declares-overlay", &[("lib.crs", ""), ("fresh.crs", "")]);
    let overlay = Overlay::of([(root.join("lib.crs"), "pub mod fresh\n".to_string())]);
    let source = RootSource::mounted(
        "json",
        RootKind::Ordinary,
        root.join("lib.crs"),
        root.to_path_buf(),
    )
    .with_overlay(overlay);

    assert!(
        source
            .declares_module(&Qualifier::from(["json", "fresh"]))
            .unwrap()
    );
}

/// A source over the tree at `root`, mounted as `/json` with `lib.crs` as its header.
fn json(root: &Path) -> RootSource {
    RootSource::mounted("json", RootKind::Ordinary, root.join("lib.crs"), root)
}

/// The one source `source` has read, after loading `/json`'s header alone.
fn header_read(source: &RootSource) -> Arc<Source> {
    let mut reads = source.reads();
    assert_eq!(reads.len(), 1, "the header alone was read");

    reads.pop().expect("one read").1
}

/// The memo is keyed by the file's one spelling and validated by its text, so a second source over an unchanged file is handed the parse the first one took — the same `Arc<Source>`, which nothing but the memo could produce twice.
#[test]
fn an_unchanged_file_is_parsed_once_per_thread() {
    let root = tree(
        "memo-unchanged",
        &[("lib.crs", "pub mod parse\n"), ("parse.crs", "")],
    );
    let qualifier = Qualifier::from(["json"]);

    let first = json(&root);
    first.load(&qualifier).unwrap();
    let second = json(&root);
    second.load(&qualifier).unwrap();

    assert!(
        Arc::ptr_eq(&header_read(&first), &header_read(&second)),
        "the second load was handed the first's parse"
    );
}

#[test]
fn a_changed_file_is_parsed_again() {
    let root = tree(
        "memo-changed",
        &[("lib.crs", "pub mod parse\n"), ("parse.crs", "")],
    );
    let qualifier = Qualifier::from(["json"]);

    let before = json(&root);
    before.load(&qualifier).unwrap();

    fs::write(root.join("lib.crs"), "pub mod parse\npub mod more\n").unwrap();
    let after = json(&root);
    let module = after.load(&qualifier).unwrap();

    assert!(!Arc::ptr_eq(&header_read(&before), &header_read(&after)));
    assert_eq!(header_read(&after).text(), "pub mod parse\npub mod more\n");
    assert_eq!(module.items.len(), 2, "and the new text is what was parsed");
}

/// A source answers for a file by the text it read there first, by either door, so what it lists as read is what everything was made from: a file saved while its unit is compiled is the next source's to read. An overlay is another text for it, so a source given one reads again.
#[test]
fn a_source_reads_each_file_once() {
    let text = "pub mod parse\n";
    let root = tree("memo-once", &[("lib.crs", text), ("parse.crs", "")]);
    let qualifier = Qualifier::from(["json"]);

    for by_text in [true, false] {
        fs::write(root.join("lib.crs"), text).unwrap();
        let source = json(&root);
        if by_text {
            source.read(&qualifier).unwrap();
        } else {
            source.load(&qualifier).unwrap();
        }
        let first = header_read(&source);

        let saved = "pub mod parse\npub mod more\n";
        fs::write(root.join("lib.crs"), saved).unwrap();
        let read = source.read(&qualifier).unwrap().expect("a file's text");
        assert!(Arc::ptr_eq(&read, &first), "read by its text: {by_text}");
        assert_eq!(source.load(&qualifier).unwrap().items.len(), 1);
        assert!(Arc::ptr_eq(&header_read(&source), &first));

        let next = json(&root);
        assert_eq!(next.load(&qualifier).unwrap().items.len(), 2);
        assert_eq!(header_read(&next).text(), saved);

        let held = source.with_overlay(Overlay::of([(root.join("lib.crs"), String::new())]));
        assert_eq!(held.load(&qualifier).unwrap().items.len(), 0);
    }
}

/// An entry program's own text is listed as read however the source it is opened with is made ready: an overlay laid over it, one that holds the entry or one that does not, takes back what the source read and never that, since the program is compiled from it and an edit of it is told by nothing else.
#[test]
fn an_overlay_leaves_the_entrys_own_text_listed() {
    let root = tree(
        "memo-entry",
        &[
            ("app.crs", "mod util\n/std/print(\"\")\n"),
            ("util.crs", ""),
        ],
    );
    let entry = root.join("app.crs");

    for overlay in [
        Overlay::default(),
        Overlay::of([(entry.clone(), fs::read_to_string(&entry).unwrap())]),
    ] {
        let (_, loader, parsed) = open_entrypoint(&entry, None).expect("the entry parses");
        loader.load(&Qualifier::from(["util"])).unwrap();
        assert_eq!(loader.reads().len(), 2);

        let held = loader.with_overlay(overlay).reads();
        let [(path, source)] = held.as_slice() else {
            panic!("what the source read itself is read again: {held:?}");
        };
        assert_eq!(path, &entry);
        assert!(Arc::ptr_eq(source, &parsed));
    }
}

/// An overlay holding exactly the disk's text is the same text at the same path, so it is the same parse.
#[test]
fn an_overlay_holding_the_disks_text_shares_the_disks_parse() {
    let root = tree(
        "memo-overlay",
        &[("lib.crs", "pub mod parse\n"), ("parse.crs", "")],
    );
    let qualifier = Qualifier::from(["json"]);

    let disk = json(&root);
    disk.load(&qualifier).unwrap();

    let overlay = Overlay::of([(root.join("lib.crs"), "pub mod parse\n".to_string())]);
    let held = json(&root).with_overlay(overlay);
    held.load(&qualifier).unwrap();

    assert!(Arc::ptr_eq(&header_read(&disk), &header_read(&held)));
}

/// A parse failure is reported and records nothing, and it evicts nothing: the file's last good parse answers the next read of that text.
#[test]
fn a_parse_failure_is_reported_and_leaves_the_last_good_parse_in_place() {
    let root = tree(
        "memo-failure",
        &[("lib.crs", "pub mod parse\n"), ("parse.crs", "")],
    );
    let qualifier = Qualifier::from(["json"]);

    let good = json(&root);
    good.load(&qualifier).unwrap();

    fs::write(root.join("lib.crs"), "--x\npub mod parse\n").unwrap();
    let broken = json(&root);
    assert!(matches!(
        broken.load(&qualifier),
        Err(ModuleError::NotLoaded { .. })
    ));
    assert!(
        broken.reads().is_empty(),
        "nothing is recorded for a read that did not parse"
    );

    fs::write(root.join("lib.crs"), "pub mod parse\n").unwrap();
    let restored = json(&root);
    restored.load(&qualifier).unwrap();

    assert!(
        Arc::ptr_eq(&header_read(&good), &header_read(&restored)),
        "the failure evicted nothing"
    );
}

/// A source read for a package names each file it reads by the package and the file's path below the package's directory, its header among them.
#[test]
fn a_package_names_each_file_it_reads_by_its_path_below_its_root() {
    let root = tree(
        "names-library",
        &[("lib.crs", "pub mod parse\n"), ("parse.crs", "")],
    );
    let source = json(&root).reading_for(PackageRoot::new("json", root.to_path_buf()));
    source.load(&Qualifier::from(["json"])).unwrap();
    source.load(&Qualifier::from(["json", "parse"])).unwrap();

    let mut names = source
        .reads()
        .into_iter()
        .map(|(_, read)| read.name().map(|name| name.to_string()))
        .collect::<Vec<_>>();
    names.sort();
    assert_eq!(
        names,
        [Some("/json/lib.crs".into()), Some("/json/parse.crs".into())]
    );
}

/// Two modules that are one file through a link are two reads, each under the name its package gives it: a record that held the file once would go on believing a unit after the link became a file of its own.
#[test]
fn two_modules_that_are_one_file_through_a_link_are_each_read() {
    let root = tree(
        "names-linked",
        &[("lib.crs", "pub mod a\npub mod b\n"), ("b.crs", "")],
    );
    unix::fs::symlink("b.crs", root.join("a.crs")).unwrap();
    let source = json(&root).reading_for(PackageRoot::new("json", root.to_path_buf()));
    source.load(&Qualifier::from(["json"])).unwrap();
    source.load(&Qualifier::from(["json", "a"])).unwrap();
    source.load(&Qualifier::from(["json", "b"])).unwrap();

    let mut names = source
        .reads()
        .into_iter()
        .map(|(_, read)| read.name().map(|name| name.to_string()))
        .collect::<Vec<_>>();
    names.sort();
    assert_eq!(
        names,
        [
            Some("/json/a.crs".into()),
            Some("/json/b.crs".into()),
            Some("/json/lib.crs".into())
        ]
    );
}

/// Two modules whose directories are links to one are refused where the second reads from it, whichever that is, by both their names. The control gives each a directory of its own.
#[test]
fn two_modules_that_keep_their_modules_in_one_directory_are_refused() {
    let root = tree(
        "shared-directory",
        &[
            ("lib.crs", "pub mod a\npub mod b\n"),
            ("a.crs", "pub mod x\n"),
            ("b.crs", "pub mod x\n"),
            ("kept/x.crs", ""),
        ],
    );
    for name in ["a", "b"] {
        unix::fs::symlink("kept", root.join(name)).unwrap();
    }
    let files = ["a/x.crs", "b/x.crs"].map(|file| root.join(file));
    let apart = || kept_apart(files.iter().map(PathBuf::as_path));
    assert!(!apart());

    for (first, second) in [("a", "b"), ("b", "a")] {
        let source = json(&root);
        source
            .load(&Qualifier::from(["json", first, "x"]))
            .expect("a directory linked once is followed");
        let refused = source
            .load(&Qualifier::from(["json", second, "x"]))
            .expect_err("the directory is another's")
            .format();
        let said = format!("`/json/{first}` and `/json/{second}` keep their modules in");
        assert!(refused.contains(&said), "{refused}");
    }

    fs::remove_file(root.join("b")).unwrap();
    fs::create_dir(root.join("b")).unwrap();
    fs::write(root.join("b/x.crs"), "").unwrap();
    assert!(apart());
    assert_eq!(json(&root).reached_files().len(), 5);
}

/// A module whose directory is a link to the one it is declared in keeps its modules where its parent does, so it is refused at its first and a walk of files that declare each other ends. Followed, two such links would be a tree that doubles until the system stops counting links.
#[test]
fn a_directory_linked_to_the_one_above_it_ends_the_walk() {
    let both = "pub mod a\npub mod b\n";
    let root = tree(
        "directory-above",
        &[("lib.crs", both), ("a.crs", both), ("b.crs", both)],
    );
    for name in ["a", "b"] {
        unix::fs::symlink(".", root.join(name)).unwrap();
    }
    let source = json(&root);

    // The header, and beneath each of its two modules the two files that module declares, neither read.
    assert_eq!(source.reached_files().len(), 7);
    assert!(matches!(
        source.declared_files(),
        Err(ModuleError::SharedDirectory { .. })
    ));
}

/// An entry opened for the package that declares it is named below the package's directory, and so is every file its loader reads, a directory below the manifest included.
#[test]
fn an_entry_opened_for_its_package_is_named_with_what_it_reads() {
    let root = tree(
        "names-entry",
        &[
            ("src/main.crs", "mod util\n/std/print(\"\")\n"),
            ("src/util.crs", ""),
        ],
    );
    let package = PackageRoot::new("app", root.to_path_buf());
    let (_, loader, source) =
        open_entrypoint(&root.join("src/main.crs"), Some(&package)).expect("the entry parses");
    loader.load(&Qualifier::from(["util"])).unwrap();

    assert_eq!(
        source.name().map(|name| name.as_str()),
        Some("/app/src/main.crs")
    );
    let util = loader
        .reads()
        .into_iter()
        .find(|(file, _)| file.ends_with("util.crs"))
        .expect("the module was read")
        .1;
    assert_eq!(
        util.name().map(|name| name.as_str()),
        Some("/app/src/util.crs")
    );
}

/// A file read for no package and then for one is two sources, so a unit read for a package never holds a source its package did not name.
#[test]
fn a_file_read_loose_and_then_for_a_package_is_a_source_of_its_own() {
    let root = tree("names-memo", &[("lib.crs", "")]);
    let qualifier = Qualifier::from(["json"]);

    let loose = json(&root);
    loose.load(&qualifier).unwrap();
    let named = json(&root).reading_for(PackageRoot::new("json", root.to_path_buf()));
    named.load(&qualifier).unwrap();

    assert!(!Arc::ptr_eq(&header_read(&loose), &header_read(&named)));
    assert_eq!(header_read(&loose).name(), None);
    assert_eq!(
        header_read(&named).name().map(|name| name.as_str()),
        Some("/json/lib.crs")
    );
}

/// A file read for its text and parsed afterwards is one source, so a position taken from what was read and one taken from the tree lie in the same file; and a read alone evicts no parse, as a failure does not.
#[test]
fn a_text_read_is_the_source_its_parse_lies_in() {
    let root = tree(
        "memo-read",
        &[("lib.crs", "pub mod parse\n"), ("parse.crs", "")],
    );
    let qualifier = Qualifier::from(["json"]);

    let first = json(&root);
    let read = first
        .read(&qualifier)
        .unwrap()
        .expect("a module read from a file has a text");
    first.load(&qualifier).unwrap();
    assert!(Arc::ptr_eq(&read, &header_read(&first)));

    fs::write(root.join("lib.crs"), "pub mod parse\n\n").unwrap();
    json(&root).read(&qualifier).unwrap();

    fs::write(root.join("lib.crs"), "pub mod parse\n").unwrap();
    let restored = json(&root);
    restored.load(&qualifier).unwrap();
    assert!(
        Arc::ptr_eq(&read, &header_read(&restored)),
        "a text read and never parsed evicted the parse before it"
    );
}

/// A module whose file is not there is refused by the file it is read from: the `mod` line names the module, and where its file is looked for is the layout rule's to say.
#[test]
fn a_module_with_no_file_names_the_file_it_is_read_from() {
    let root = tree("missing-file", &[("lib.crs", "mod utils\n")]);
    let Err(error) = json(&root).load(&Qualifier::from(["json", "utils"])) else {
        panic!("no file is there to read");
    };
    let said = error.to_string();
    assert!(
        said.contains(&format!(
            "no such file or directory\n  `/json/utils` is read from {}",
            root.join("utils.crs").display()
        )),
        "{said}"
    );
}
