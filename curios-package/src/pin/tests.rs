//! Writing a row into a manifest: what changes, what does not, and what is refused before anything is written.

use {
    super::*,
    crate::manifest::test_support::*,
    curios_common::{fill, test_support::*},
    std::{collections::BTreeMap, fs, os::unix, process::Command},
};

/// A manifest named at a path with nothing over it is refused as any manifest that cannot be read is, in the system's words: the read comes before its directory is taken.
#[test]
fn a_named_manifest_with_nothing_over_it_is_refused_as_unreadable() {
    let refusal = Pinning::found(Some(Path::new("/")), Path::new("/"), None, |_| Ok(()))
        .err()
        .expect("the root is no manifest")
        .render();
    assert!(refusal.contains("unreadable file"), "{refusal}");
}

/// A package whose manifest holds `manifest`, and where a pin standing in it writes.
///
/// `name` is the test's own, because `Temporary` separates fixtures by process and millisecond and these run in parallel in one process — two sharing a name would share a directory.
fn governed(name: &str, manifest: &str) -> (Temporary, Pinning) {
    let root = Temporary::new("pin", name);
    fs::create_dir_all(&root).expect("create the package directory");
    fs::write(root.join(MANIFEST), manifest).expect("write the manifest");

    let pinning =
        Pinning::found(None, &root, None, |_| Ok(())).expect("the package's own manifest");

    (root, pinning)
}

/// A module the package carries, so nothing here reaches the network.
fn carried(root: &Temporary, path: &str, bytes: &[u8]) -> FileHash {
    let at = root.join(path);
    if let Some(parent) = at.parent() {
        fs::create_dir_all(parent).expect("create the module's directory");
    }
    fs::write(&at, bytes).expect("write the module");

    FileHash::of_bytes(bytes)
}

#[test]
fn a_carried_module_is_pinned_to_the_hash_of_its_bytes() {
    let (root, governing) = governed(
        "carried",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    let hash = carried(&root, "foreign/probe.wasm", b"\0asm\x01\0\0\0");

    let pinned = pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("foreign/probe.wasm".into()),
        false,
        |_| {},
    )
    .expect("the module is carried");

    assert!(pinned.wrote);
    assert!(pinned.change.new);

    let written = fs::read_to_string(&governing.manifest).expect("read it back");
    assert!(written.contains(&hash.to_string()), "{written}");
    // The provider and the table above it are implicit, so only the table holding keys gets a header, as one written by hand reads.
    assert!(written.contains("[foreign.probe.native]\n"), "{written}");
    assert!(
        !written.contains("[foreign]") && !written.contains("[foreign.probe]"),
        "{written}"
    );

    let crate::Manifest::Package(package) = written.parse().expect("what was written reads back")
    else {
        panic!("a package");
    };
    assert_eq!(
        package.foreign["probe"]
            .native
            .as_ref()
            .map(|native| &native.module),
        Some(&crate::Module::Filed("foreign/probe.wasm".into()))
    );
}

/// A manifest nested nearly as deep as TOML is read is edited on a test thread's stack: the row is set, and what the pin would leave is refused for the key no manifest takes, with nothing written.
#[test]
fn a_row_pinned_into_a_manifest_nested_nearly_as_deep_as_toml_is_read_is_refused_and_not_overflowed()
 {
    let manifest = [
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
        nested().as_str(),
    ]
    .concat();
    let (root, governing) = governed("nested", &manifest);
    carried(&root, "foreign/probe.wasm", b"\0asm\x01\0\0\0");

    let refusal = pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("foreign/probe.wasm".into()),
        false,
        |_| {},
    )
    .expect_err("no manifest takes the key")
    .render();

    assert!(refusal.contains("unknown field"), "{refusal}");
    assert_eq!(
        fs::read_to_string(&governing.manifest).expect("read it back"),
        manifest
    );
}

/// A manifest reached by a symbolic link is written where the link points, and the link stays one.
#[test]
fn a_manifest_behind_a_link_stays_behind_it() {
    let root = Temporary::new("pin", "linked");
    fs::create_dir_all(root.join("kept")).expect("create the package directory");
    fs::write(
        root.join("kept").join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    )
    .expect("write the manifest");
    unix::fs::symlink(Path::new("kept").join(MANIFEST), root.join(MANIFEST)).expect("the link");
    let governing =
        Pinning::found(None, &root, None, |_| Ok(())).expect("the package's own manifest");
    let hash = carried(&root, "foreign/probe.wasm", b"\0asm\x01\0\0\0");

    let pinned = pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("foreign/probe.wasm".into()),
        false,
        |_| {},
    )
    .expect("the module is carried");

    assert!(pinned.wrote);
    assert!(
        fs::symlink_metadata(root.join(MANIFEST))
            .expect("the link")
            .file_type()
            .is_symlink()
    );
    let written = fs::read_to_string(root.join("kept").join(MANIFEST)).expect("read it back");
    assert!(written.contains(&hash.to_string()), "{written}");
}

/// A manifest a link leads out of the project is written where `--manifest` names it and not where it is found, while `--check` answers for it either way.
#[test]
fn a_manifest_outside_the_project_is_written_only_where_it_is_named() {
    let root = Temporary::new("pin", "outside");
    for directory in ["project", "outside"] {
        carried(
            &root,
            &format!("{directory}/foreign/probe.wasm"),
            b"\0asm\x01\0\0\0",
        );
    }
    let manifest = concat!(
        "compiler = \"",
        env!("CARGO_PKG_VERSION"),
        "\"\nname = \"app\"\n"
    );
    let outside = root.join("outside").join(MANIFEST);
    fs::write(&outside, manifest).expect("write the manifest");
    let link = root.join("project").join(MANIFEST);
    unix::fs::symlink(Path::new("../outside").join(MANIFEST), &link).expect("the link");
    let pinned = |named: Option<&Path>, check| {
        let pinning =
            Pinning::found(named, &root.join("project"), None, |_| Ok(())).expect("a manifest");

        pin(
            &pinning,
            Subject::Foreign(Target::Native),
            "probe",
            &Repoint::Carried("foreign/probe.wasm".into()),
            check,
            |_| {},
        )
    };
    let held = || fs::read_to_string(&outside).expect("read it back");

    let refusal = pinned(None, false).expect_err("it leads out").render();
    assert!(
        refusal.contains("symbolic link") && refusal.contains("`--manifest` writes"),
        "{refusal}"
    );
    assert!(pinned(None, true).is_ok_and(|pinned| pinned.would_write()));
    assert_eq!(held(), manifest);

    assert!(pinned(Some(&link), false).is_ok_and(|pinned| pinned.wrote));
    assert_ne!(held(), manifest);
}

/// A gateway is pinned into the provider's `browser` table, beside whatever its native table says, and described as the JavaScript it is rather than as a module to compile.
#[test]
fn a_gateway_is_pinned_into_the_browser_table() {
    let (root, governing) = governed(
        "gateway",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[foreign.dom]\nnative = { path = \"dom.wasm\", hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\" }\n"
        ),
    );
    let hash = carried(&root, "web/dom.js", b"export const setText = () => {};\n");

    let mut described = Vec::new();
    pin(
        &governing,
        Subject::Foreign(Target::Browser),
        "dom",
        &Repoint::Carried("web/dom.js".into()),
        false,
        |delivering| {
            if let Delivering::Described(probe) = delivering {
                described.push(probe.clone());
            }
        },
    )
    .expect("the gateway is carried");

    let [probe] = &described[..] else {
        panic!("a delivery is described once: {described:?}");
    };
    assert!(probe.kind.contains("JavaScript gateway"), "{}", probe.kind);
    assert!(
        !probe.magic,
        "a gateway's exports are read where the page loads it"
    );

    let written = fs::read_to_string(&governing.manifest).expect("read it back");
    assert!(written.contains("[foreign.dom.browser]"), "{written}");
    assert!(
        written.contains("native = { path = \"dom.wasm\""),
        "{written}"
    );

    let crate::Manifest::Package(package) = written.parse().expect("what was written reads back")
    else {
        panic!("a package");
    };
    let gateway = package.foreign["dom"]
        .browser
        .as_ref()
        .expect("a browser delivery");
    assert_eq!(
        gateway.delivery.module,
        crate::Module::Filed("web/dom.js".into())
    );
    assert_eq!(gateway.delivery.hash, hash);
    assert!(
        package.foreign["dom"].native.is_some(),
        "the native table is left as it was"
    );
}

/// A delivery its author wrote inline, `native = { … }`, is re-pinned inline, as a dependency row is, rather than gaining a table beside it.
#[test]
fn an_inline_delivery_is_re_pinned_inline() {
    let (root, governing) = governed(
        "inline",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[foreign.probe]\nnative = { path = \"old.wasm\", hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\" }\n"
        ),
    );
    let hash = carried(&root, "probe.wasm", b"\0asm\x01\0\0\0");

    pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("probe.wasm".into()),
        false,
        |_| {},
    )
    .expect("the row is re-pinned");

    let written = fs::read_to_string(&governing.manifest).expect("read it back");
    assert!(
        written.contains(&format!(
            "native = {{ path = \"probe.wasm\", hash = \"{hash}\" }}"
        )),
        "{written}"
    );
    assert!(!written.contains("[foreign.probe.native]"), "{written}");
}

#[test]
fn pinning_a_row_to_what_it_already_says_writes_nothing() {
    let (root, governing) = governed(
        "idempotent",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    carried(&root, "probe.wasm", b"\0asm\x01\0\0\0");

    let repoint = Repoint::Carried("probe.wasm".into());
    pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &repoint,
        false,
        |_| {},
    )
    .expect("the first pin writes");
    let after_first = fs::read_to_string(&governing.manifest).expect("read it back");

    let again = pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &repoint,
        false,
        |_| {},
    )
    .expect("the second pin runs");

    assert!(!again.wrote);
    assert!(!again.would_write());
    assert_eq!(
        after_first,
        fs::read_to_string(&governing.manifest).expect("read it back"),
        "the manifest was rewritten for a row that already said this"
    );
}

/// `--check` is the same question without the answer being written down, which is what makes it usable in CI.
#[test]
fn a_checked_pin_reports_what_it_would_write_and_writes_nothing() {
    let (root, governing) = governed(
        "checked",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    carried(&root, "probe.wasm", b"\0asm\x01\0\0\0");

    let before = fs::read_to_string(&governing.manifest).expect("read it back");
    let checked = pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("probe.wasm".into()),
        true,
        |_| {},
    )
    .expect("the check runs");

    assert!(checked.would_write());
    assert!(!checked.wrote);
    assert_eq!(
        before,
        fs::read_to_string(&governing.manifest).expect("read it back")
    );
}

/// A key the pin would remove is a change as much as one it would set, so `--check` says it would write, and the pin removes it and says so: a row stating a leftover `url` beside the `path` it keeps, and one stating `member = true` beside it, a value of another kind.
#[test]
fn a_key_a_pin_would_remove_is_a_change() {
    let (root, governing) = governed(
        "leftover",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    let hash = carried(&root, "m.wasm", b"\0asm\x01\0\0\0");
    fs::write(
        &governing.manifest,
        fill!(
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n\n[foreign.m.native]\npath = \"m.wasm\"\nurl = \"https://e.com/m.wasm\"\nhash = \"${hash}\"\n"
            ),
            hash
        ),
    )
    .expect("write the manifest");
    let refresh = |check| {
        pin(
            &governing,
            Subject::Foreign(Target::Native),
            "m",
            &Repoint::Refresh,
            check,
            |_| {},
        )
        .expect("the row's own module is carried")
    };

    let checked = refresh(true);
    assert!(checked.change.set.is_empty(), "{:?}", checked.change);
    assert_eq!(
        checked.change.cleared,
        [("url".to_string(), "https://e.com/m.wasm".to_string())]
    );
    assert!(checked.would_write());
    assert!(!checked.wrote);

    let pinned = refresh(false);
    assert!(pinned.wrote);
    let written = fs::read_to_string(&governing.manifest).expect("read it back");
    assert!(!written.contains("url"), "{written}");
    assert!(!refresh(true).would_write());

    let dep = root.join("dep");
    fs::create_dir_all(&dep).expect("create the sibling");
    fs::write(
        dep.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n"
        ),
    )
    .expect("write its manifest");
    fs::write(
        &governing.manifest,
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\ndep = { path = \"dep\", member = true }\n"
        ),
    )
    .expect("write the manifest");

    let checked = pin(
        &governing,
        Subject::Dependency,
        "dep",
        &Repoint::Carried("dep".into()),
        true,
        |_| {},
    )
    .expect("the sibling is on disk");
    assert_eq!(
        checked.change.cleared,
        [("member".to_string(), "true".to_string())]
    );
}

/// Everything the manifest already said is still there, byte for byte, including what TOML gives no structure to.
#[test]
fn a_written_row_disturbs_nothing_beside_it() {
    let manifest = concat!(
        "# the package\ncompiler = \"",
        env!("CARGO_PKG_VERSION"),
        "\"\nname = \"app\"\n\n[executables]\nserve = { path = \"serve.crs\" }\n"
    );
    let (root, governing) = governed("undisturbed", manifest);
    carried(&root, "probe.wasm", b"\0asm\x01\0\0\0");

    pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("probe.wasm".into()),
        false,
        |_| {},
    )
    .expect("the module is carried");

    let written = fs::read_to_string(&governing.manifest).expect("read it back");
    assert!(written.contains("# the package"), "{written}");
    assert!(
        written.contains("[executables]\nserve = { path = \"serve.crs\" }\n"),
        "{written}"
    );
    assert!(
        written.contains(concat!("compiler = \"", env!("CARGO_PKG_VERSION"), "\"")),
        "{written}"
    );
}

/// Repointing from one delivery to the other has to remove the key it is leaving behind, or the row states two and is refused where it is read.
#[test]
fn repointing_a_module_to_a_url_clears_the_path_it_carried() {
    let (root, governing) = governed(
        "repointed",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    carried(&root, "probe.wasm", b"\0asm\x01\0\0\0");

    pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("probe.wasm".into()),
        false,
        |_| {},
    )
    .expect("the module is carried");

    assert!(
        fs::read_to_string(&governing.manifest)
            .expect("read it back")
            .contains("path ="),
        "the carried row states its path"
    );
}

#[test]
fn a_row_that_is_not_there_cannot_be_refreshed() {
    let (_root, governing) = governed(
        "absent",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );

    let refusal = pin(
        &governing,
        Subject::Foreign(Target::Native),
        "absent",
        &Repoint::Refresh,
        false,
        |_| {},
    )
    .expect_err("there is no row to re-pin")
    .render();

    assert!(
        refusal.contains("there is no foreign module `absent`"),
        "{refusal}"
    );
    assert!(
        refusal.contains("curios pin foreign absent --target native --url <URL>"),
        "{refusal}"
    );

    let refusal = pin(
        &governing,
        Subject::Dependency,
        "absent",
        &Repoint::Refresh,
        false,
        |_| {},
    )
    .expect_err("there is no row to re-pin")
    .render();
    assert!(
        refusal.contains("curios pin dependency absent --git <URL> --rev <REV>"),
        "{refusal}"
    );
}

/// A module is named from the manifest by the one spelling of its path, so a pin refuses every other before it fetches or writes anything: one outside the package, and one a second spelling would name.
#[test]
fn a_module_spelled_as_no_plain_relative_path_is_refused() {
    let (root, governing) = governed(
        "outside",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    let before = fs::read_to_string(&governing.manifest).expect("read the manifest");
    carried(&root, "foreign/probe.wasm", b"\0asm\x01\0\0\0");

    for (spelled, expected) in [
        ("../elsewhere.wasm", "its `..` is no plain relative path"),
        ("foreign//probe.wasm", "it has an empty segment"),
        ("foreign/./probe.wasm", "its `.` is no plain relative path"),
        ("foreign/probe.wasm/", "it has an empty segment"),
        ("", "it is empty"),
    ] {
        let refusal = pin(
            &governing,
            Subject::Foreign(Target::Native),
            "probe",
            &Repoint::Carried(spelled.into()),
            false,
            |_| {},
        )
        .expect_err("a module is named from the manifest")
        .render();

        assert!(refusal.contains(expected), "{spelled:?}: {refusal}");
    }
    assert_eq!(
        fs::read_to_string(&governing.manifest).expect("read it back"),
        before
    );
}

/// A path is pinned as it was given, since it is the file's own name: a `\\` is a character of it, and written as a `/` it would name another file.
#[test]
fn a_module_is_pinned_at_the_path_as_it_was_given() {
    let (root, governing) = governed(
        "backslash",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    carried(&root, "a\\b.wasm", b"\0asm\x01\0\0\0");

    pin(
        &governing,
        Subject::Foreign(Target::Native),
        "probe",
        &Repoint::Carried("a\\b.wasm".into()),
        false,
        |_| {},
    )
    .expect("the module is carried");

    let written = fs::read_to_string(&governing.manifest).expect("read it back");
    let document: DocumentMut = written.parse().expect("the manifest is TOML");
    assert_eq!(
        document["foreign"]["probe"]["native"]["path"].as_str(),
        Some("a\\b.wasm"),
        "{written}"
    );
}

/// A sibling's path is pinned as it was given, since it is the directory's own name: a `\\` is a character of it, and written as a `/` it would name another directory.
#[test]
fn a_sibling_is_pinned_at_the_path_as_it_was_given() {
    let root = Temporary::new("pin", "sibling-backslash");
    let app = root.join("app");
    let dep = root.join("de\\p");
    fs::create_dir_all(&app).expect("create the package");
    fs::create_dir_all(&dep).expect("create the dependency");
    fs::write(
        app.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(
        dep.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n"
        ),
    )
    .expect("write the dependency's manifest");
    let pinning = Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");

    pin(
        &pinning,
        Subject::Dependency,
        "dep",
        &Repoint::Carried("../de\\p".into()),
        false,
        |_| {},
    )
    .expect("the sibling is on disk");

    let written = fs::read_to_string(&pinning.manifest).expect("read it back");
    let document: DocumentMut = written.parse().expect("the manifest is TOML");
    assert_eq!(
        document["dependencies"]["dep"]["path"].as_str(),
        Some("../de\\p"),
        "{written}"
    );
}

/// A dependency's key is the package's own name, so a positional that disagrees is refused before a row is written rather than by the resolver once one has been.
#[test]
fn a_dependency_named_otherwise_than_it_declares_itself_is_refused() {
    let root = Temporary::new("pin", "workspace");
    let app = root.join("app");
    let dep = root.join("dep");
    fs::create_dir_all(&app).expect("create the package");
    fs::create_dir_all(&dep).expect("create the dependency");
    fs::write(
        app.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(
        dep.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n"
        ),
    )
    .expect("write the dependency's manifest");

    let governing =
        Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");
    let refusal = pin(
        &governing,
        Subject::Dependency,
        "wrongname",
        &Repoint::Carried("../dep".into()),
        false,
        |_| {},
    )
    .expect_err("a package is referred to by the name it declares")
    .render();

    assert!(refusal.contains("declares itself `dep`"), "{refusal}");
}

/// The refusal of a row that states no `hash` names `--refresh` as what writes one, so `--refresh` must be able to: a pin reads only the row it writes, and holds the manifest it leaves to the manifest's rules.
#[test]
fn a_row_with_no_hash_is_given_one_by_a_refresh() {
    let (root, pinning) = governed(
        "unhashed",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[foreign.dom.browser]\npath = \"web/dom.js\"\n\n[foreign.dom.answers]\nclick = \"click\"\n"
        ),
    );
    let hash = carried(&root, "web/dom.js", b"export const click = () => {};\n");
    crate::Manifest::from_path(&pinning.manifest).expect_err("a row with no hash is refused");

    let pinned = pin(
        &pinning,
        Subject::Foreign(Target::Browser),
        "dom",
        &Repoint::Refresh,
        false,
        |_| {},
    )
    .expect("the refresh writes the hash the refusal asked for");

    assert!(pinned.wrote);
    let written = fs::read_to_string(&pinning.manifest).expect("read it back");
    assert!(written.contains(&hash.to_string()), "{written}");
    crate::Manifest::from_path(&pinning.manifest).expect("the manifest reads once pinned");
}

/// A row written by hand with no table yet is one the manifest refuses, and pinning its delivery is what gives it one.
#[test]
fn a_row_naming_no_file_is_given_its_table_by_a_pin() {
    let (root, pinning) = governed(
        "tableless",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[foreign.dom.answers]\nclick = \"click\"\n"
        ),
    );
    carried(&root, "web/dom.js", b"export const click = () => {};\n");

    pin(
        &pinning,
        Subject::Foreign(Target::Browser),
        "dom",
        &Repoint::Carried("web/dom.js".into()),
        false,
        |_| {},
    )
    .expect("the pin writes the table the row lacks");

    let written = fs::read_to_string(&pinning.manifest).expect("read it back");
    assert!(written.contains("[foreign.dom.browser]"), "{written}");
    crate::Manifest::from_path(&pinning.manifest).expect("the manifest reads once pinned");
}

/// A pin writes no manifest a command could not read: a refusal elsewhere in it is stated, and the file is left as it was.
#[test]
fn a_pin_that_would_leave_the_manifest_unreadable_writes_nothing() {
    let manifest = concat!(
        "compiler = \"",
        env!("CARGO_PKG_VERSION"),
        "\"\nname = \"app\"\n\n[dependencies]\njson = { git = \"https://example.invalid/json\", rev = \"abc\" }\n"
    );
    let (root, pinning) = governed("unreadable", manifest);
    carried(&root, "web/dom.js", b"export const click = () => {};\n");

    let refusal = pin(
        &pinning,
        Subject::Foreign(Target::Browser),
        "dom",
        &Repoint::Carried("web/dom.js".into()),
        false,
        |_| {},
    )
    .expect_err("the dependency row still lacks its hash")
    .render();

    assert!(
        refusal.contains("as the pin would leave it") && refusal.contains("requires `hash`"),
        "{refusal}"
    );
    assert_eq!(
        fs::read_to_string(&pinning.manifest).expect("read it back"),
        manifest
    );
}

/// A pin reads only its row, so a value on the way to it that is not the table or the array the manifest states there is refused where it stands, in the words and at the place the manifest's reader refuses it, and nothing is written.
#[test]
fn a_value_of_another_kind_on_the_way_to_the_row_is_refused_as_the_reader_refuses_it() {
    for (case, rows, subject, repoint) in [
        (
            "foreign-rows",
            "[[foreign]]\nname = \"probe\"\n",
            Subject::Foreign(Target::Native),
            "probe.wasm",
        ),
        (
            "delivery-string",
            "[foreign.probe]\nnative = \"probe.wasm\"\n",
            Subject::Foreign(Target::Native),
            "probe.wasm",
        ),
        (
            "dependencies-number",
            "dependencies = 3\n",
            Subject::Dependency,
            "../probe",
        ),
        (
            "dependency-string",
            "[dependencies]\nprobe = \"1.0\"\n",
            Subject::Dependency,
            "../probe",
        ),
    ] {
        let manifest = format!(
            "compiler = \"{}\"\nname = \"app\"\n\n{rows}",
            env!("CARGO_PKG_VERSION")
        );
        let (root, pinning) = governed(case, &manifest);
        carried(&root, "probe.wasm", b"\0asm\x01\0\0\0");

        let refused = pin(
            &pinning,
            subject,
            "probe",
            &Repoint::Carried(repoint.into()),
            false,
            |_| {},
        )
        .expect_err(case)
        .render();
        let read = crate::Manifest::from_path(&pinning.manifest)
            .expect_err(case)
            .render();

        assert_eq!(refused, read, "{case}");
        assert_eq!(
            fs::read_to_string(&pinning.manifest).expect("read it back"),
            manifest,
            "{case}"
        );
    }
}

/// A `dependencies` table written inline is a table the manifest's reader reads, so a pin writes its row into it inline, beside the rows already there.
#[test]
fn a_dependency_is_pinned_into_a_dependencies_table_written_inline() {
    let root = Temporary::new("pin", "inline-dependencies");
    let app = root.join("app");
    let shape = root.join("shape");
    fs::create_dir_all(&app).expect("create the package");
    fs::create_dir_all(&shape).expect("create the dependency");
    fs::write(
        app.join(MANIFEST),
        fill!(
            "compiler = \"${version}\"\nname = \"app\"\ndependencies = { base = { path = \"../base\" } }\n",
            version = env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("write the manifest");
    fs::write(
        shape.join(MANIFEST),
        fill!(
            "compiler = \"${version}\"\nname = \"shape\"\n",
            version = env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("write the dependency's manifest");

    let pinning = Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");
    pin(
        &pinning,
        Subject::Dependency,
        "shape",
        &Repoint::Carried("../shape".into()),
        false,
        |_| {},
    )
    .expect("the row is written into the inline table");

    let written = fs::read_to_string(&pinning.manifest).expect("read it back");
    assert!(!written.contains("[dependencies]"), "{written}");
    let crate::Manifest::Package(package) =
        crate::Manifest::from_path(&pinning.manifest).expect("the manifest reads once pinned")
    else {
        panic!("a package");
    };
    assert_eq!(
        package.dependencies,
        BTreeMap::from([
            (
                "base".to_string(),
                crate::Dependency::Path {
                    path: "../base".into()
                }
            ),
            (
                "shape".to_string(),
                crate::Dependency::Path {
                    path: "../shape".into()
                }
            ),
        ])
    );
}

/// A row is written stating one source, so a pin clears every other source's key the row stated: a member row pinned to a sibling on disk states `path` alone, where it would otherwise state two and be refused for it.
#[test]
fn a_pin_clears_every_other_source_of_the_row() {
    let root = Temporary::new("pin", "one-source");
    let app = root.join("app");
    let shape = root.join("shape");
    fs::create_dir_all(&app).expect("create the package");
    fs::create_dir_all(&shape).expect("create the dependency");
    fs::write(
        app.join(MANIFEST),
        fill!(
            "compiler = \"${version}\"\nname = \"app\"\n\n[dependencies]\nshape = { member = true }\n",
            version = env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("write the manifest");
    fs::write(
        shape.join(MANIFEST),
        fill!(
            "compiler = \"${version}\"\nname = \"shape\"\n",
            version = env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("write the dependency's manifest");

    let pinning = Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");
    pin(
        &pinning,
        Subject::Dependency,
        "shape",
        &Repoint::Carried("../shape".into()),
        false,
        |_| {},
    )
    .expect("the row is repointed");

    let written = fs::read_to_string(&pinning.manifest).expect("read it back");
    assert!(!written.contains("member"), "{written}");
    let crate::Manifest::Package(package) =
        crate::Manifest::from_path(&pinning.manifest).expect("the manifest reads once pinned")
    else {
        panic!("a package");
    };
    assert_eq!(
        package.dependencies["shape"],
        crate::Dependency::Path {
            path: "../shape".into()
        }
    );
}

/// A repository on this machine with one commit of the package `dep`, stating `rows` after its name, served as a `file://` URL, so a pin that fetches needs no network.
fn served(root: &Temporary, rows: &str) -> String {
    let origin = root.join("origin");
    fs::create_dir_all(&origin).expect("create the repository");
    fs::write(
        origin.join(MANIFEST),
        fill!(
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"dep\"\n${rows}"
            ),
            rows
        ),
    )
    .expect("write its manifest");
    for arguments in [
        &["init", "--quiet"][..],
        &["add", "."],
        &[
            "-c",
            "user.name=probe",
            "-c",
            "user.email=probe@example",
            "commit",
            "--quiet",
            "-m",
            "one",
        ],
    ] {
        let status = Command::new("git")
            .current_dir(&origin)
            .args(arguments)
            .status()
            .expect("run git");
        assert!(status.success(), "git {arguments:?}");
    }

    format!("file://{}", origin.display())
}

/// An address with no protocol is refused before anything is asked for it, a repository's and a module's alike, and the same place under one is asked for.
#[test]
fn a_pin_asks_for_no_address_without_its_protocol() {
    let app = Temporary::new("pin", "protocol");
    fs::create_dir_all(&app).expect("create the package");
    fs::write(
        app.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    )
    .expect("write the manifest");
    let pinning = Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");
    let asked = |subject: Subject, url: &str| {
        let mut asked = false;
        let repoint = Repoint::Fetched {
            url: url.to_string(),
            rev: Some("HEAD".to_string()),
        };
        let refusal = pin(&pinning, subject, "dep", &repoint, true, |_| asked = true)
            .expect_err("nothing is there")
            .render();

        (asked, refusal)
    };

    for (subject, bare, whole) in [
        (Subject::Dependency, "../dep", "file:///nowhere/dep"),
        (
            Subject::Dependency,
            "reader:s3cret@127.0.0.1:1/dep",
            "https://reader:s3cret@127.0.0.1:1/dep",
        ),
        (
            Subject::Foreign(Target::Native),
            "nowhere/m.wasm",
            "file:///nowhere/m.wasm",
        ),
    ] {
        let (sent, refusal) = asked(subject, bare);
        assert!(
            refusal.starts_with("address with no protocol\n"),
            "{refusal}"
        );
        assert!(!sent, "{bare} was asked for");
        assert!(!refusal.contains("s3cret"), "{refusal}");

        let (sent, refusal) = asked(subject, whole);
        assert!(refusal.starts_with("fetch failed\n"), "{refusal}");
        assert!(sent, "{whole} was not asked for");
        assert!(!refusal.contains("s3cret"), "{refusal}");
    }
}

/// A pin hands what a row or the command line says to `git` as what it is, whatever it begins with: a `rev` that would read as `git`'s option, or a `git`, which then names no protocol, and run a command it names, runs nothing — under `--refresh`, under `--refresh --check`, and given on the command line — and nothing is written.
#[test]
fn a_url_or_a_rev_that_reads_as_an_option_runs_nothing() {
    let root = Temporary::new("pin", "options");
    fs::create_dir_all(&root).expect("create the fixture");
    let url = served(&root, "");
    let marker = root.join("ran");
    let hostile = format!("--upload-pack=touch {}; git-upload-pack", marker.display());
    let app = root.join("app");
    fs::create_dir_all(&app).expect("create the package");
    fs::write(
        app.join(MANIFEST),
        fill!(
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n\n[dependencies]\ndep = { git = \"${url}\", rev = \"${hostile}\", hash = \"c1:${digest}\" }\n"
            ),
            url,
            hostile,
            digest = "0".repeat(64)
        ),
    )
    .expect("write the manifest");
    let pinning = Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");
    let before = fs::read_to_string(&pinning.manifest).expect("read the manifest");

    for (repoint, check) in [
        (Repoint::Refresh, false),
        (Repoint::Refresh, true),
        (
            Repoint::Fetched {
                url: url.clone(),
                rev: Some(hostile.clone()),
            },
            false,
        ),
        (
            Repoint::Fetched {
                url: hostile.clone(),
                rev: Some("HEAD".to_string()),
            },
            false,
        ),
    ] {
        let refusal = pin(
            &pinning,
            Subject::Dependency,
            "dep",
            &repoint,
            check,
            |_| {},
        )
        .expect_err("no delivery is named")
        .render();

        assert!(!marker.exists(), "{repoint:?} ran what it named: {refusal}");
    }
    assert_eq!(
        fs::read_to_string(&pinning.manifest).expect("read it back"),
        before
    );
}

/// A package whose rows its hash does not cover is refused before its pin is written, at the row the pin would write, naming the package and its row; one vendoring a package inside its tree is pinned.
#[test]
fn a_package_is_pinned_only_to_what_its_hash_covers() {
    for (rows, covered) in [
        ("\n[dependencies]\nbase = { path = \"../base\" }\n", false),
        ("\n[dependencies]\nbase = { member = true }\n", false),
        (
            "\n[dependencies]\nbase = { path = \"vendor/base\" }\n",
            true,
        ),
    ] {
        let root = Temporary::new("pin", "uncovered");
        fs::create_dir_all(&root).expect("create the fixture");
        let url = served(&root, rows);
        let app = root.join("app");
        fs::create_dir_all(&app).expect("create the package");
        fs::write(
            app.join(MANIFEST),
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        )
        .expect("write the manifest");
        let pinning =
            Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");
        let before = fs::read_to_string(&pinning.manifest).expect("read the manifest");

        let pinned = pin(
            &pinning,
            Subject::Dependency,
            "dep",
            &Repoint::Fetched {
                url,
                rev: Some("HEAD".to_string()),
            },
            false,
            |_| {},
        );

        match (pinned, covered) {
            (Ok(pinned), true) => assert!(pinned.wrote),
            (Err(refusal), false) => {
                let refusal = refusal.render();
                assert!(refusal.starts_with("uncovered dependency\n"), "{refusal}");
                assert!(
                    refusal.contains("`dep` was delivered, and its row `base` states"),
                    "{refusal}"
                );
                assert_eq!(
                    fs::read_to_string(&pinning.manifest).expect("read it back"),
                    before,
                    "nothing is written"
                );
            }
            (outcome, _) => panic!("{rows}: {:?}", outcome.map_err(|refusal| refusal.render())),
        }
    }
}

/// A pin reads the package it fetched from what it fetched, and pins it again where another command took it away before the row was written.
#[test]
fn a_tree_taken_away_as_it_is_pinned_is_fetched_again() {
    let root = Temporary::new("pin", "taken");
    let url = served(&root, "");
    let app = root.join("app");
    fs::create_dir_all(&app).expect("create the package");
    fs::write(
        app.join(MANIFEST),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    )
    .expect("write the manifest");
    let pinning = Pinning::found(None, &app, None, |_| Ok(())).expect("the package's own manifest");

    let mut filed = 0;
    let pinned = pin(
        &pinning,
        Subject::Dependency,
        "dep",
        &Repoint::Fetched {
            url,
            rev: Some("HEAD".to_string()),
        },
        false,
        |delivering| {
            if matches!(delivering, Delivering::Filed) {
                filed += 1;
                if filed == 1 {
                    fs::remove_dir_all(pinning.cabinet.families().sources)
                        .expect("the tree is taken away");
                }
            }
        },
    )
    .map_err(|refusal| refusal.render())
    .expect("a package at its address");

    assert!(pinned.wrote);
    assert_eq!(filed, 2);
    let (_, _, hash) = pinned
        .change
        .set
        .iter()
        .find(|(key, ..)| key == "hash")
        .expect("the row's hash is new");
    let hash = TreePin::parse(hash).expect("a tree's pin");
    assert!(hash.held_to("HEAD").is_ok(), "{hash}");
    assert!(pinning.cabinet.tree(hash.tree()).is_ok());
}

/// A manifest saved while a pin works is left as it was saved, and the pin refused. The control saves nothing.
#[test]
fn a_manifest_saved_while_a_pin_works_is_left_as_it_was_saved() {
    let manifest = concat!(
        "compiler = \"",
        env!("CARGO_PKG_VERSION"),
        "\"\nname = \"app\"\n"
    );
    let (root, governing) = governed("saved", manifest);
    let hash = carried(&root, "foreign/probe.wasm", b"\0asm\x01\0\0\0");
    let saved = format!("{manifest}description = \"saved meanwhile\"\n");
    let pinned = |saving: bool| {
        pin(
            &governing,
            Subject::Foreign(Target::Native),
            "probe",
            &Repoint::Carried("foreign/probe.wasm".into()),
            false,
            |_| {
                if saving {
                    fs::write(&governing.manifest, &saved).expect("the editor's save");
                }
            },
        )
    };
    let held = || fs::read_to_string(&governing.manifest).expect("the manifest");

    let refusal = pinned(true).expect_err("a save in between").render();
    assert!(
        refusal.contains("changed after this command read it"),
        "{refusal}"
    );
    assert_eq!(held(), saved);

    assert!(pinned(false).expect("nothing saved in between").wrote);
    assert!(held().contains("saved meanwhile") && held().contains(&hash.to_string()));
}
