//! What a filing leaves at an object's two names.

use {super::*, curios_common::test_support::*};

/// The files `directory` holds, by name and in order.
fn holding(directory: &Path) -> Vec<String> {
    let mut names = fs::read_dir(directory)
        .expect("an object's directory")
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .collect::<Vec<_>>();
    names.sort();

    names
}

/// The record of the file at `path`.
fn record(path: &Path) -> Option<Vec<u8>> {
    opened(path).map(|opened| opened.record().to_vec())
}

/// Two names left on one file, as a filer that linked them and stopped leaves them, hold up no filing after it, however many one process makes.
#[test]
fn a_file_under_both_its_names_is_replaced_all_the_same() {
    let directory = Temporary::new("file", "linked");
    let (path, aside) = (directory.join("unit"), directory.join("replaced"));
    replace(&path, b"first", b"").expect("a file is filed");
    fs::hard_link(&path, &aside).expect("a second name");

    for (filed, before) in [(b"second", &b"first"[..]), (b"third!", b"second")] {
        set_aside(&path, &aside).expect("the old file is set aside");
        replace(&path, filed, b"").expect("a file is filed over it");
        assert_eq!(record(&path).as_deref(), Some(&filed[..]));
        assert_eq!(record(&aside).as_deref(), Some(before));
        assert_eq!(holding(&directory), ["replaced", "unit"]);
    }
}

/// A filer that stopped between its two renames left the old file under `aside` alone, and the next filing keeps it there.
#[test]
fn a_file_set_aside_with_none_in_its_place_is_kept() {
    let directory = Temporary::new("file", "between");
    let (path, aside) = (directory.join("unit"), directory.join("replaced"));
    replace(&aside, b"old", b"").expect("a file set aside");

    set_aside(&path, &aside).expect("nothing is set aside");
    replace(&path, b"new", b"").expect("a file is filed over it");
    assert_eq!(record(&path).as_deref(), Some(&b"new"[..]));
    assert_eq!(record(&aside).as_deref(), Some(&b"old"[..]));
}
