//! What the one-shot transport does around the engine: a file subject the disk does not hold is refused before it is placed.

use {
    crate::*, curios_common::test_support::*, curios_pipeline::Judging, curios_surface::Overlay,
    std::fs,
};

/// A file subject the disk does not hold could not be asked about: the one-shot transport refuses it before membership places it, in `run`'s words, rather than placing it, under a package, as a module of the library and answering about the library.
#[test]
fn a_file_subject_the_disk_does_not_hold_is_refused_before_it_is_placed() {
    // Asked of a file inside a directory nothing has created yet, and then of that directory once it exists.
    let root = Temporary::new("wonder", "unheld");

    let missing = root.join("nothing.crs");
    let refusal = file_subject(missing.clone()).unwrap_err().render();
    assert!(
        refusal.ends_with(&format!("└─ [error] {}", missing.display())),
        "{refusal}"
    );

    fs::create_dir_all(&root).unwrap();
    let refusal = file_subject(root.to_path_buf()).unwrap_err().render();
    assert!(
        refusal.ends_with(&format!("└─ [error] {}", root.display())),
        "{refusal}"
    );
}

/// A loose file is checked as the text that said what it is: a module selected while it held a wrong declaration is refused for it, though its file is empty by the time it is checked, which read again would pass.
#[test]
fn a_loose_file_is_checked_as_the_text_it_was_selected_by() {
    let root = Temporary::new("wonder", "read-once");
    let file = root.join("bad.crs");
    fs::create_dir_all(&root).unwrap();
    fs::write(&file, "def x: /std/Nat = \"a\";\n").unwrap();
    let nothing = Overlay::default();
    let subject = crate::test_support::file_subject(&file, &root, &nothing);
    fs::write(&file, "").unwrap();

    let told = diagnostics(&Judging::default(), subject, &nothing, None, &mut |_| {});

    assert!(
        told.diagnostics
            .iter()
            .any(|diagnostic| diagnostic.severity == Severity::Error)
    );
}

/// A place is written as a report closes on one, read from the right so a file's path may hold a colon, and anything else is refused in words that show the form.
#[test]
fn a_place_is_a_file_a_line_and_a_column_each_from_one() {
    let place = |file: &str, line, column| Place {
        file: file.to_string(),
        line,
        column,
    };

    assert_eq!("app.crs:12:5".parse(), Ok(place("app.crs", 12, 5)));
    assert_eq!("a/b.crs:3:20".parse(), Ok(place("a/b.crs", 3, 20)));
    assert_eq!("C:/a.crs:1:2".parse(), Ok(place("C:/a.crs", 1, 2)));
    assert_eq!(
        "<stdin>:5:18"
            .parse::<Place>()
            .map(|place| place.subject().to_string()),
        Ok("-".to_string())
    );

    for written in [
        "12",
        "12:5",
        ":12:5",
        "app.crs:0:1",
        "app.crs:1:0",
        "app.crs:a:b",
        "",
    ] {
        let refusal = written
            .parse::<Place>()
            .expect_err("no file, line and column, each from one");
        assert!(
            refusal.contains("a line and a column: `app.crs:12:5`"),
            "{refusal}"
        );
    }
}
