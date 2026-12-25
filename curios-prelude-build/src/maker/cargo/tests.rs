use {super::*, curios_common::test_support::*};

/// A workspace of one crate, with the program Cargo built of it listing `listed` as what it was compiled from.
fn built(name: &str, listed: &[&str]) -> (Temporary, PathBuf) {
    let root = Temporary::new("prelude-sources", name);
    for file in ["one/Cargo.toml", "one/src/lib.rs", "one/data/a table.txt"] {
        let path = root.join(file);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, file).unwrap();
    }
    let program = root.join("target/debug/prelude");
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

/// Any crate Cargo did not take as it stood means the program was of another text, and it is named.
#[test]
fn a_crate_cargo_built_again_is_named() {
    let message = |package: &str, fresh: bool| {
        format!(r#"{{"reason":"compiler-artifact","package_id":"{package}","fresh":{fresh}}}"#)
    };
    let finished = r#"{"reason":"build-finished","success":true}"#.to_owned();

    let fresh = [message("one", true), message("two", true), finished.clone()].join("\n");
    assert_eq!(rebuilt(&fresh), Ok(None));
    let built = [message("one", true), message("two", false), finished].join("\n");
    assert_eq!(rebuilt(&built), Ok(Some("two".to_owned())));
}
