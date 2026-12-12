//! The key, over a workspace of four crates the fixtures write, and the images, over ones they make up.

use {super::*, curios_common::test_support::Temporary, std::fs};

const ROOT: &str = r#"[workspace]
members = ["p", "a", "b", "c"]

[workspace.dependencies]
a = { path = "a" }
"#;

const P: &str = r#"[package]
name = "p"

[build-dependencies]
a = { workspace = true }
"#;

const A: &str = r#"[package]
name = "a"

[dependencies]
b = { path = "../b" }
"#;

/// A workspace whose prelude, `p`, build-depends on `a`, which depends on `b`, while `c` stands beside them, linked by none.
fn workspace(name: &str) -> Temporary {
    let root = Temporary::new("prelude-images", name);
    written(&root, "Cargo.toml", ROOT);
    written(&root, "Cargo.lock", "");
    written(&root, "rust-toolchain.toml", "");
    written(&root, "p/Cargo.toml", P);
    written(&root, "p/build.rs", "fn main() {}\n");
    written(&root, "p/std/lib.crs", "");
    written(&root, "a/Cargo.toml", A);
    written(&root, "a/src/lib.rs", "");
    for name in ["b", "c"] {
        written(
            &root,
            &format!("{name}/Cargo.toml"),
            &format!("[package]\nname = \"{name}\"\n"),
        );
        written(&root, &format!("{name}/src/lib.rs"), "");
    }

    root
}

/// Write `text` at `path` under `root`, its directories made.
fn written(root: &Path, path: &str, text: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().expect("a fixture's file sits in a directory")).unwrap();
    fs::write(path, text).unwrap();
}

/// One way the script was built, which the fixtures' keys are read under.
const BUILT: Built<'static> = Built {
    rustc: "rustc 1.99.1",
    flags: "",
    unicode: "tables",
};

/// The key of the workspace at `root`, whose prelude is `p`.
fn key_of(root: &Path) -> String {
    key(root, &root.join("p"), &BUILT)
}

#[test]
fn an_edit_to_a_crate_the_script_links_moves_the_key() {
    let root = workspace("linked");
    let before = key_of(&root);
    written(&root, "b/src/lib.rs", "pub fn edited() {}\n");

    assert_ne!(key_of(&root), before);
}

#[test]
fn an_edit_to_a_crate_the_script_does_not_link_leaves_the_key() {
    let root = workspace("unlinked");
    let before = key_of(&root);
    written(&root, "c/src/lib.rs", "pub fn edited() {}\n");

    assert_eq!(key_of(&root), before);
}

#[test]
fn a_file_under_an_entry_whose_name_begins_with_a_dot_leaves_the_key() {
    let root = workspace("hidden");
    let before = key_of(&root);
    written(&root, "a/.artifacts/tables.rs", "");
    written(&root, "p/.artifacts/lock", "");
    written(&root, "p/std/.curios/memo", "");

    assert_eq!(key_of(&root), before);
}

/// A file no build the script links compiles leaves the key: a Rust file at each of a test's places, and a crate's `README.md`.
#[test]
fn a_rust_file_at_a_tests_place_or_a_readme_leaves_the_key() {
    let root = workspace("tests-place");
    let before = key_of(&root);
    for path in [
        "b/src/tests.rs",
        "b/src/walk_tests.rs",
        "b/src/test_support.rs",
        "b/src/walk/tests/case.rs",
        "b/src/test_support/fixture.rs",
        "b/tests/end_to_end.rs",
        "b/README.md",
    ] {
        written(&root, path, "// edited\n");
    }

    assert_eq!(key_of(&root), before);
}

/// Beside them, a production module and a `.crs` under a `tests` directory, which is `/std`'s source, each move it.
#[test]
fn a_production_module_or_a_library_test_module_moves_the_key() {
    for (at, path) in ["b/src/walk.rs", "p/std/Walk/tests/case.crs"]
        .into_iter()
        .enumerate()
    {
        let root = workspace(&format!("moved-{at}"));
        let before = key_of(&root);
        written(&root, path, "// edited\n");

        assert_ne!(key_of(&root), before, "{path}");
    }
}

/// What the place leaves out holds what no link compiles: every Rust file at a test's place under the `src` of a crate the prelude's script links is declared beneath a `#[cfg(test)]` or `test-support` gate, or beneath a module that is itself at a test's place, so it reaches a build of the script only where a build of the suites turns `test-support` on, as a module the script names nothing of.
#[test]
fn every_rust_file_at_a_tests_place_is_reached_only_through_a_test_gate() {
    let workspace = canonical(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("the crate sits in the workspace"),
    );
    let prelude = workspace.join("curios-prelude");
    let mut ungated = Vec::new();
    for crate_root in linked(&workspace, &prelude) {
        let source = crate_root.join("src");
        for file in rust_files(&source) {
            if tests_place(&crate_root, &file) && !gated(&crate_root, &source, &file) {
                ungated.push(file);
            }
        }
    }

    assert!(
        ungated.is_empty(),
        "at a test's place and declared under no test gate: {ungated:?}"
    );
}

/// Every Rust file under `directory`, its own subdirectories' among them.
fn rust_files(directory: &Path) -> Vec<PathBuf> {
    let Ok(entries) = fs::read_dir(directory) else {
        return Vec::new();
    };
    let mut found = Vec::new();
    for entry in entries {
        let path = entry.unwrap().path();
        if path.is_dir() {
            found.extend(rust_files(&path));
        } else if path.extension().is_some_and(|extension| extension == "rs") {
            found.push(path);
        }
    }

    found
}

/// Whether `file`, under the crate's `source`, is declared beneath a test gate in the module above it, or that module is itself at a test's place; a file no module declares is compiled by nothing.
fn gated(crate_root: &Path, source: &Path, file: &Path) -> bool {
    let directory = file.parent().expect("a file sits in a directory");
    let parent = match directory == source {
        true => ["lib.rs", "main.rs"]
            .iter()
            .map(|root| source.join(root))
            .find(|root| root.exists())
            .expect("a crate holds a root module"),
        false => directory.with_extension("rs"),
    };
    if tests_place(crate_root, &parent) {
        return true;
    }
    let name = file.file_stem().and_then(|stem| stem.to_str()).unwrap();
    let text = fs::read_to_string(&parent).unwrap_or_default();
    let lines = text.lines().collect::<Vec<_>>();
    let Some(at) = lines.iter().position(|line| {
        let line = line.trim();
        line == format!("mod {name};") || line == format!("pub mod {name};")
    }) else {
        return true;
    };

    lines[..at]
        .iter()
        .rev()
        .take_while(|line| line.trim_start().starts_with("#["))
        .any(|line| line.contains("cfg(test)") || line.contains("test-support"))
}

#[test]
fn a_build_dependency_a_target_table_adds_takes_its_crate_into_the_key() {
    let root = workspace("target");
    let edge = "\n[target.'cfg(unix)'.build-dependencies]\nc = { path = \"../c\" }\n";
    written(&root, "a/Cargo.toml", &[A, edge].concat());
    let before = key_of(&root);
    written(&root, "c/src/lib.rs", "pub fn edited() {}\n");

    assert_ne!(key_of(&root), before);
}

/// Each part of how the script was built moves the key: another compiler, another flag and other Unicode tables. Two parts moved are no key one part moved gives.
///
/// Mutation-checked: with any one part left out of what `key` feeds, that part's key is the one it began with.
#[test]
fn each_part_of_how_the_script_was_built_moves_the_key() {
    let root = workspace("built");
    let moved = [
        Built {
            rustc: "rustc 1.99.2",
            ..BUILT
        },
        Built {
            flags: "-Coverflow-checks=off",
            ..BUILT
        },
        Built {
            unicode: "other tables",
            ..BUILT
        },
    ];
    let mut keys = moved
        .iter()
        .map(|built| key(&root, &root.join("p"), built))
        .collect::<Vec<_>>();
    keys.push(key_of(&root));
    let distinct = keys.iter().collect::<BTreeSet<_>>();

    assert_eq!(distinct.len(), moved.len() + 1);
}

#[test]
fn the_key_is_the_same_wherever_the_workspace_stands() {
    assert_eq!(key_of(&workspace("here")), key_of(&workspace("there")));
}

/// The names of the images [`filled`] makes up.
const MADE: [&str; 2] = ["sys.rkyv", "std.rkyv"];

/// Images under `root` filed for the key `state`, two made up, with the directory they were made in.
fn filled(root: &Path) -> (Images, PathBuf) {
    written(root, "out/sys.rkyv", "sys");
    written(root, "out/std.rkyv", "std");
    let out = root.join("out");
    let images = Images::open(root.join("images"));
    images.fill(
        "state",
        &out,
        &MADE.map(String::from),
        &[PathBuf::from("lib.crs")],
    );

    (images, out)
}

/// A directory under `root` for a run to copy the images into.
fn taken(root: &Path) -> PathBuf {
    let taken = root.join("taken");
    fs::create_dir_all(&taken).unwrap();

    taken
}

#[test]
fn an_entry_is_reused_for_its_key_alone() {
    let root = Temporary::new("prelude-images", "reused");
    let (images, _) = filled(&root);
    let taken = taken(&root);

    assert_eq!(images.reuse("another", &taken), None);
    assert_eq!(
        images.reuse("state", &taken),
        Some(vec![PathBuf::from("lib.crs")])
    );
    assert_eq!(fs::read(taken.join("std.rkyv")).unwrap(), b"std");
}

/// A build before this one may have left a file in the directory under a name no run writes now, which is no image of this state.
#[test]
fn a_file_beside_the_images_a_run_made_is_not_filed() {
    let root = Temporary::new("prelude-images", "left");
    written(&root, "out/left.rkyv", "left");
    let (images, _) = filled(&root);
    let taken = taken(&root);

    assert_eq!(
        images.reuse("state", &taken),
        Some(vec![PathBuf::from("lib.crs")])
    );
    assert!(!root.join("images/left.rkyv").exists());
    assert!(!taken.join("left.rkyv").exists());
}

#[test]
fn an_image_other_than_the_one_its_lock_names_is_not_reused() {
    let root = Temporary::new("prelude-images", "altered");
    let (images, _) = filled(&root);
    written(&root, "images/std.rkyv", "altered");

    assert_eq!(images.reuse("state", &taken(&root)), None);
}

#[test]
fn images_made_while_a_source_moved_are_not_filed() {
    let root = Temporary::new("prelude-images", "moved");
    let (images, out) = filled(&root);
    written(&root, "out/std.rkyv", "otherwise");

    assert_eq!(
        images.settle("state", "moved", &out, &MADE.map(String::from), &[]),
        Settled::Moved
    );
    let taken = taken(&root);
    images.reuse("state", &taken);
    assert_eq!(fs::read(taken.join("std.rkyv")).unwrap(), b"std");
}

#[test]
fn an_empty_lock_is_no_hit() {
    let root = Temporary::new("prelude-images", "empty");
    let images = Images::open(root.join("images"));

    assert_eq!(images.reuse("", &taken(&root)), None);
}

#[test]
fn a_lock_with_no_last_line_is_no_hit() {
    let root = Temporary::new("prelude-images", "cut-short");
    let (images, _) = filled(&root);
    let text = fs::read_to_string(root.join("images/lock")).unwrap();
    let cut = text.strip_suffix("end\n").expect("a fill ends its lock");
    written(&root, "images/lock", cut);

    assert_eq!(images.reuse("state", &taken(&root)), None);
}

/// A fill writes over the lock it holds, so nothing of a longer one before it is left past its end.
#[test]
fn a_fill_leaves_nothing_of_the_lock_before_it() {
    let root = Temporary::new("prelude-images", "refilled");
    let (images, out) = filled(&root);
    images.fill("s", &out, &MADE.map(String::from), &[]);

    assert_eq!(images.reuse("state", &taken(&root)), None);
    assert_eq!(images.reuse("s", &taken(&root)), Some(Vec::new()));
}
