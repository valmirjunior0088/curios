use {
    super::*,
    crate::*,
    curios_common::test_support::*,
    std::{cell::Cell, os::unix},
};

/// A path nothing has created yet, inside a directory of its own that goes away with the test, whose last segment is `name`.
///
/// The segment is `name` rather than the guard's own directory, because a scaffolded package is named after its directory and the guard spells its own with dashes no package name may hold — so `name` has to be a legal one, underscores and all.
fn fresh(name: &str) -> (Temporary, PathBuf) {
    let temporary = Temporary::new("new", name);
    let root = temporary.join(name);

    (temporary, root)
}

/// What `new` writes, the rest of this crate accepts — which is the only claim scaffolding can honestly make.
///
/// Both halves, in one package: the library header resolves and the declared executable exists, so neither part of a package is something a beginner has to discover a flag to get.
#[test]
fn a_scaffolded_package_is_one_this_crate_reads() {
    let (_temporary, root) = fresh("scaffold");
    scaffold(&root, |_| Ok(())).expect("a fresh directory");

    let (package, source) = package_at(&root).expect("what was written parses and resolves");
    assert_eq!(package.compiler, Some(CompilerVersion::current()));

    assert_eq!(package.executables.len(), 1);
    let executable = &package.executables[&*root.file_name().unwrap().to_string_lossy()];
    assert!(root.join(&executable.path).is_file());

    assert!(source.is_some(), "the library header resolves");
    assert!(root.join(LIBRARY).is_file());
}

/// Where the disk cannot keep one of the files, each is taken away again, those it kept among them, so asking once more is refused for the disk alone and not for what stands there.
#[test]
fn files_the_disk_could_not_all_keep_are_taken_away() {
    thread_local! {
        static KEPT: Cell<usize> = const { Cell::new(0) };
    }
    let (_temporary, root) = fresh("unkept");

    let refused = scaffold(&root, |_| match KEPT.replace(KEPT.get() + 1) {
        0 => Ok(()),
        _ => Err(std::io::Error::other("no room")),
    })
    .expect_err("the disk keeps one file");

    let refused = refused.render();
    assert!(refused.contains("unwritable file"), "{refused}");
    assert_eq!(fs::read_dir(&root).expect("the directory").count(), 0);
    scaffold(&root, |_| Ok(())).expect("nothing stands there");
}

#[test]
fn a_scaffolded_member_inherits_instead_of_declaring_a_local_minimum() {
    let (temporary, root) = fresh("member");
    fs::create_dir_all(&temporary).unwrap();
    fs::write(
        temporary.join(MANIFEST),
        format!(
            "compiler = \"{}\"\nmembers = [\"member\"]\n",
            CompilerVersion::current()
        ),
    )
    .unwrap();
    scaffold(&root, |_| Ok(())).expect("a fresh enumerated member");
    let (package, _) = package_at(&root).expect("the member inherits its umbrella's minimum");
    assert!(package.compiler.is_none());
}

/// The name is checked before anything is written, so a refusal leaves nothing behind to clean up.
#[test]
fn a_name_no_path_could_spell_is_refused_before_writing() {
    let (_temporary, parent) = fresh("scaffold_bad_name");
    let root = parent.join("not-a-name");

    let refusal = scaffold(&root, |_| Ok(()))
        .expect_err("a dash is no identifier")
        .render();
    assert!(refusal.contains("no name a path could spell"), "{refusal}");
    assert!(!root.exists(), "nothing is left behind");

    let root = parent.join("sys");
    let refusal = scaffold(&root, |_| Ok(()))
        .expect_err("a root of the compiler's is no package's")
        .render();
    assert!(refusal.contains("the compiler's own root"), "{refusal}");
    assert!(!root.exists(), "nothing is left behind");
}

/// A member is found under its umbrella however the path to it is spelled: the directory is resolved before anything is looked for above it, so one reached through a link beside the umbrella, whose spelled ancestors hold no manifest, inherits as one spelled from the umbrella does.
#[test]
fn a_member_reached_by_a_path_that_spells_no_umbrella_still_inherits() {
    let (temporary, root) = fresh("member");
    let umbrella = temporary.join("umbrella");
    fs::create_dir_all(umbrella.join("member")).unwrap();
    fs::write(
        umbrella.join(MANIFEST),
        format!(
            "compiler = \"{}\"\nmembers = [\"member\"]\n",
            CompilerVersion::current()
        ),
    )
    .unwrap();
    unix::fs::symlink("umbrella/member", &root).unwrap();

    scaffold(&root, |_| Ok(())).expect("a fresh enumerated member");
    let (package, _) = package_at(&root).expect("the member inherits its umbrella's minimum");
    assert!(package.compiler.is_none());
}

/// A link that leads nowhere stands where a file would be written, and is the user's as a file is: the directory is in use, and nothing is written through it.
#[test]
fn a_link_that_leads_nowhere_is_not_written_through() {
    let (temporary, root) = fresh("scaffold_linked");
    fs::create_dir_all(&root).unwrap();
    unix::fs::symlink("../outside.toml", root.join(MANIFEST)).unwrap();

    let refusal = scaffold(&root, |_| Ok(()))
        .expect_err("a directory whose manifest is a link")
        .render();
    assert!(
        refusal.contains("this directory already holds a `curios.toml`"),
        "{refusal}"
    );
    assert!(
        !temporary.join("outside.toml").exists(),
        "nothing was written through the link"
    );
}

/// `new` starts a package rather than adopting one, so it will not write over a manifest that is already there.
#[test]
fn an_existing_package_is_not_overwritten() {
    let (_temporary, root) = fresh("scaffold_occupied");
    scaffold(&root, |_| Ok(())).expect("a fresh directory");
    let written = fs::read_to_string(root.join(MANIFEST)).unwrap();

    let refusal = scaffold(&root, |_| Ok(()))
        .expect_err("a directory that already holds a package")
        .render();
    assert!(
        refusal.contains("this directory already holds a `curios.toml`"),
        "{refusal}"
    );
    assert_eq!(
        fs::read_to_string(root.join(MANIFEST)).unwrap(),
        written,
        "and the one that was there is untouched"
    );
}

/// The manifest it writes is in package mode, which is the mode every other rule in this crate is about.
#[test]
fn a_scaffolded_manifest_declares_a_package() {
    let (_temporary, root) = fresh("scaffold_mode");
    scaffold(&root, |_| Ok(())).expect("a fresh directory");

    let manifest = fs::read_to_string(root.join(MANIFEST)).unwrap();
    assert!(
        matches!(manifest.parse::<Manifest>(), Ok(Manifest::Package(_))),
        "{manifest}"
    );
}

/// `.curios/` is the one directory the toolchain generates, and a fresh package starts out ignoring it.
#[test]
fn a_scaffolded_package_ignores_what_the_toolchain_generates() {
    let (_temporary, root) = fresh("scaffold_ignore");
    let written = scaffold(&root, |_| Ok(())).expect("a fresh directory");

    let ignore = root.join(IGNORE);
    assert!(written.contains(&ignore), "and it is reported as written");
    assert_eq!(
        fs::read_to_string(&ignore).unwrap(),
        format!("/{PRODUCTS}/\n"),
        "`.curios/` and nothing else"
    );
}

/// A file that is already there is the user's, so `new` refuses before writing anything rather than replacing it — for every file it would write, not only the manifest.
#[test]
fn an_existing_file_is_not_overwritten() {
    for name in [LIBRARY, EXECUTABLE, IGNORE] {
        let (_temporary, root) = fresh("scaffold_occupied_file");
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join(name), "theirs\n").unwrap();

        let refusal = scaffold(&root, |_| Ok(()))
            .expect_err("a directory that already holds the file")
            .render();
        assert!(
            refusal.contains(&format!("this directory already holds a `{name}`")),
            "{refusal}"
        );
        assert_eq!(fs::read_to_string(root.join(name)).unwrap(), "theirs\n");
        assert!(!root.join(MANIFEST).exists(), "nothing else was written");
    }
}
