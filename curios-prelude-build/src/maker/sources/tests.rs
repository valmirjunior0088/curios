use {super::*, curios_common::test_support::*, std::time::Duration};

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

#[test]
fn a_program_with_no_listing_beside_it_is_refused() {
    let (root, program) = built("unlisted", &[]);
    fs::remove_file(program.with_extension("d")).unwrap();

    assert!(sources(&root, &program).is_err());
}

/// A file written while the program was being built may not be the text it was built from, so it is named; one written before is what Cargo read.
#[test]
fn a_source_written_since_the_build_was_asked_for_is_named() {
    let root = Temporary::new("prelude-sources", "since");
    fs::create_dir_all(&root).unwrap();
    let sources = ["before.rs", "after.rs"].map(|name| (root.join(name), String::new()));
    for (source, _) in &sources {
        fs::write(source, "").unwrap();
    }
    let started = SystemTime::now();
    let written = |source: &Path, at: SystemTime| {
        fs::File::options()
            .write(true)
            .open(source)
            .and_then(|file| file.set_modified(at))
            .unwrap();
    };
    let second = Duration::from_secs(1);
    written(&sources[0].0, started - second);
    written(&sources[1].0, started - second);
    assert_eq!(changed_since(&sources, started), Ok(None));

    written(&sources[1].0, started + second);
    assert_eq!(
        changed_since(&sources, started),
        Ok(Some(sources[1].0.as_path()))
    );

    fs::remove_file(&sources[0].0).unwrap();
    assert!(changed_since(&sources, started).is_err());
}
