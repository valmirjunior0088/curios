use {
    super::*,
    curios_common::test_support::*,
    std::{fs::File, time::Duration},
};

/// A workspace of one crate, with the program Cargo built of it listing `listed` as what it was compiled from.
fn built(name: &str, listed: &[&str]) -> (Temporary, PathBuf) {
    let root = Temporary::new("prelude-sources", name);
    for file in ["one/Cargo.toml", "one/src/lib.rs", "one/data/a table.txt"] {
        let path = root.join(file);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, file).unwrap();
    }
    let program = root.join("target/debug/curios-prelude-build");
    fs::create_dir_all(program.parent().unwrap()).unwrap();
    let listed = listed
        .iter()
        .map(|file| format!(" {}", root.join(file.replace(' ', "\\ ")).display()))
        .collect::<String>();
    fs::write(
        program.with_extension("d"),
        format!("{}:{listed}\n", program.display()),
    )
    .unwrap();

    (root, program)
}

/// What Cargo lists, with the manifests, which it does not, and a path that holds a space whole; without what a build script wrote, which is made of files that are listed.
#[test]
fn a_program_is_of_the_files_cargo_lists_and_their_manifests() {
    let (root, program) = built(
        "listed",
        &[
            "one/data/a table.txt",
            "one/src/lib.rs",
            "target/debug/build/one-0123/out/tables.rs",
        ],
    );

    let expected = [
        "Cargo.lock",
        "Cargo.toml",
        "one/Cargo.toml",
        "one/data/a table.txt",
        "one/src/lib.rs",
        "rust-toolchain.toml",
    ]
    .map(|file| root.join(file));
    assert_eq!(sources(&root, &program).unwrap(), expected);
}

/// A source written after the program was built is told, and a manifest is not: Cargo holds one by the time it was written and the other by what it says. Nor is a source whose time is ahead of the clock: no build made now would be newer.
#[test]
fn a_source_written_since_the_program_was_built_is_told() {
    let (root, program) = built("since", &["one/src/lib.rs"]);
    fs::write(&program, "program").unwrap();
    let now = SystemTime::now();
    let hours = |count: u64| Duration::from_secs(3600 * count);
    let write = |file: &Path, at| {
        let file = File::options().write(true).open(root.join(file)).unwrap();
        file.set_modified(at).unwrap();
    };
    let source = root.join("one/src/lib.rs");

    write(&program, now - hours(2));
    write(&source, now - hours(3));
    write(Path::new("one/Cargo.toml"), now - hours(1));
    assert_eq!(written_since(&program).unwrap(), None);

    write(&source, now - hours(1));
    assert_eq!(written_since(&program).unwrap(), Some(source.clone()));

    write(&source, now + hours(1));
    assert_eq!(written_since(&program).unwrap(), None);
}

#[test]
fn a_program_with_no_listing_beside_it_is_refused() {
    let (root, program) = built("unlisted", &[]);
    fs::remove_file(program.with_extension("d")).unwrap();

    assert!(sources(&root, &program).is_err());
}
