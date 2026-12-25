use {super::*, curios_common::test_support::*, std::cell::Cell};

/// A walk that reads `library.crs` and makes one image of it.
fn walk(root: &Path, directory: &Path) -> Made {
    let library = root.join("library.crs");
    let read = fs::read(&library).unwrap();
    fs::write(directory.join("std.rkyv"), &read).unwrap();

    Made {
        read: vec![(library, digest(&read))],
        made: vec!["std.rkyv".to_owned()],
    }
}

/// A workspace whose images are made of `maker.rs` and `library.crs`.
fn made(name: &str) -> Temporary {
    let root = Temporary::new("prelude-images", name);
    fs::create_dir_all(&root).unwrap();
    fs::write(root.join("maker.rs"), "maker").unwrap();
    fs::write(root.join("library.crs"), "library").unwrap();
    make(&root);

    root
}

/// Make the images of `root`, answering whether the walk ran.
fn make(root: &Path) -> bool {
    let ran = Cell::new(false);
    Images::at(root, "")
        .make(
            digested(vec![root.join("maker.rs")]).unwrap(),
            |directory| {
                ran.set(true);
                walk(root, directory)
            },
        )
        .unwrap();

    ran.get()
}

#[test]
fn images_are_current_until_a_file_on_their_list_changes() {
    let root = made("changed");
    let images = Images::at(&root, "");
    let image = images.directory.join("std.rkyv");
    assert!(images.current());

    for file in [&root.join("maker.rs"), &root.join("library.crs"), &image] {
        let held = fs::read(file).unwrap();
        fs::write(file, "otherwise").unwrap();
        assert!(!images.current(), "{}", file.display());
        fs::remove_file(file).unwrap();
        assert!(!images.current(), "{}", file.display());
        fs::write(file, held).unwrap();
        assert!(images.current(), "{}", file.display());
    }
}

/// Of two makers started at once, the second waits for the first and takes what it made.
#[test]
fn images_another_maker_made_meanwhile_are_not_made_again() {
    let root = made("meanwhile");
    assert!(!make(&root));

    fs::write(root.join("library.crs"), "edited").unwrap();
    assert!(make(&root) && Images::at(&root, "").current());
}

#[test]
fn each_set_of_flags_keeps_its_images() {
    let root = made("flags");

    assert!(!Images::at(&root, "--cfg\u{1f}other").current());
    assert!(Images::at(&root, "").current());
}

/// The list names a file under the workspace, so images copied into another checkout are current where its files are the same.
#[test]
fn images_copied_beside_the_same_files_are_current_there() {
    let (one, other) = (made("copied"), made("into"));
    let [from, to] = [&one, &other].map(|root| Images::at(root, "").directory);
    fs::remove_dir_all(&to).unwrap();
    fs::create_dir_all(&to).unwrap();
    assert!(!Images::at(&other, "").current());

    for file in ["std.rkyv", LIST] {
        fs::copy(from.join(file), to.join(file)).unwrap();
    }
    assert!(Images::at(&other, "").current());

    fs::write(other.join("library.crs"), "its own").unwrap();
    assert!(!Images::at(&other, "").current());
}

/// A list is whole or it is none: cut short anywhere, down to nothing, it says nothing of what the images were made from.
#[test]
fn a_list_cut_short_is_of_nothing() {
    let root = made("damaged");
    let images = Images::at(&root, "");
    let list = images.directory.join(LIST);
    let whole = fs::read(&list).unwrap();
    assert!(images.current());

    for length in 0..whole.len() {
        fs::write(&list, &whole[..length]).unwrap();
        assert!(!images.current(), "its first {length} bytes");
    }

    fs::write(&list, "no list\nend\n").unwrap();
    assert!(!images.current());
}
