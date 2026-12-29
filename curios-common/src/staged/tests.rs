use {
    super::*,
    crate::test_support::*,
    std::{
        os::{unix, unix::fs::PermissionsExt},
        process::Command,
    },
};

/// A directory of its own holding `source`, a file of `mode` whose bytes are `old`.
fn holding(name: &str, mode: u32) -> (Temporary, PathBuf) {
    let directory = Temporary::new("staged", name);
    fs::create_dir_all(directory.join("kept")).expect("a scratch directory");
    let source = directory.join("kept").join("source");
    fs::write(&source, b"old").expect("the source");
    fs::set_permissions(&source, fs::Permissions::from_mode(mode)).expect("its permissions");

    (directory, source)
}

/// A file written over through a symbolic link takes its bytes where the link points, and the link stays one, with no staging file left beside either.
#[test]
fn a_file_written_over_through_a_link_leaves_the_link() {
    let (directory, source) = holding("link", 0o644);
    let link = directory.join("link");
    unix::fs::symlink("kept/source", &link).expect("the link");

    let written = rewrite_whole(&link, b"old", b"new", |_| Ok(()));

    assert!(written.is_ok(), "{written:?}");
    assert!(
        fs::symlink_metadata(&link)
            .expect("the link")
            .file_type()
            .is_symlink()
    );
    assert_eq!(fs::read(&source).expect("the file"), b"new");
    assert_eq!(fs::read_dir(&*directory).expect("the directory").count(), 2);
    assert_eq!(
        fs::read_dir(directory.join("kept"))
            .expect("the directory")
            .count(),
        1
    );
}

/// What the disk could not keep leaves the file as it was, with nothing staged beside it.
#[test]
fn a_file_the_disk_could_not_keep_leaves_the_old_one_whole() {
    let (directory, source) = holding("flush", 0o644);

    let written = rewrite_whole(&source, b"old", b"new", |_| {
        Err(io::Error::other("no room"))
    });

    assert!(written.is_err(), "{written:?}");
    assert_eq!(fs::read(&source).expect("the file"), b"old");
    assert_eq!(
        fs::read_dir(directory.join("kept"))
            .expect("the directory")
            .count(),
        1
    );
}

/// A save made while the disk is asked for the new bytes is seen before they take its place, and stands.
#[test]
fn a_file_saved_while_the_disk_is_asked_is_left_as_it_is() {
    let (directory, source) = holding("saved", 0o644);

    let written = rewrite_whole(&source, b"old", b"new", |_| fs::write(&source, b"saved"));

    assert!(written.is_err(), "{written:?}");
    assert_eq!(fs::read(&source).expect("the file"), b"saved");
    assert_eq!(
        fs::read_dir(directory.join("kept"))
            .expect("the directory")
            .count(),
        1
    );
}

/// A file written over keeps who may read it.
#[test]
fn a_file_written_over_keeps_its_permissions() {
    let (_directory, source) = holding("mode", 0o640);

    let written = rewrite_whole(&source, b"old", b"new", |_| Ok(()));

    assert!(written.is_ok(), "{written:?}");
    assert_eq!(fs::read(&source).expect("the file"), b"new");
    assert_eq!(
        fs::metadata(&source)
            .expect("the file")
            .permissions()
            .mode()
            & 0o777,
        0o640
    );
}

/// A file its permissions close to writing is refused, though the directory would let a rename replace it, and keeps its bytes.
#[test]
fn a_file_closed_to_writing_is_refused_and_keeps_its_bytes() {
    let (_directory, source) = holding("closed", 0o444);

    let written = rewrite_whole(&source, b"old", b"new", |_| Ok(()));

    assert_eq!(
        written.map_err(|error| error.kind()),
        Err(io::ErrorKind::PermissionDenied)
    );
    assert_eq!(fs::read(&source).expect("the file"), b"old");
}

/// A file that no longer holds the text its new bytes were made from is refused and keeps what it holds, with no staging file left. The control is the text it does hold.
#[test]
fn a_file_changed_since_it_was_read_is_left_as_it_is() {
    let (directory, source) = holding("changed", 0o644);

    assert!(rewrite_whole(&source, b"read", b"new", |_| Ok(())).is_err());
    assert_eq!(fs::read(&source).expect("the file"), b"old");
    assert_eq!(
        fs::read_dir(directory.join("kept"))
            .expect("the directory")
            .count(),
        1
    );

    // One that already holds the new bytes lost nobody's save.
    assert!(rewrite_whole(&source, b"read", b"old", |_| Ok(())).is_ok());
    assert!(rewrite_whole(&source, b"old", b"new", |_| Ok(())).is_ok());
    assert_eq!(fs::read(&source).expect("the file"), b"new");
}

/// An executable written again while it runs takes its new bytes, where a write in place is refused as a busy text file, and leaves no staging file behind.
#[test]
fn an_executable_running_is_written_again_whole() {
    let directory = std::env::temp_dir().join(format!("curios-staged-{}", std::process::id()));
    fs::create_dir_all(&directory).expect("a scratch directory");
    let program = directory.join("sleep");
    let sleep = fs::read("/bin/sleep").expect("the system's sleep");
    write_whole_prepared(
        &program,
        &sleep,
        |staged| {
            let mut permissions = fs::metadata(staged)?.permissions();
            permissions.set_mode(0o755);
            fs::set_permissions(staged, permissions)
        },
        |_| Ok(()),
    )
    .expect("the first write");
    // A spawn returns once the child has begun executing, so the file is a running executable from here on.
    let mut running = Command::new(&program)
        .arg("5")
        .spawn()
        .expect("the program runs");

    let written = write_whole(&program, b"replaced");
    let _ = running.kill();
    let _ = running.wait();

    assert!(written.is_ok(), "{written:?}");
    assert_eq!(fs::read(&program).expect("the file"), b"replaced");
    assert_eq!(
        fs::read_dir(&directory).expect("the directory").count(),
        1,
        "no staging file is left"
    );
    let _ = fs::remove_dir_all(&directory);
}

/// A link that stands under a file's staging name goes, and what it leads to keeps its bytes.
#[test]
fn a_link_under_the_staging_name_is_not_written_through() {
    let (directory, source) = holding("staging", 0o644);
    let path = directory.join("written");
    unix::fs::symlink("kept/source", staging(&path)).expect("the link");

    write_whole(&path, b"new").expect("a file staged where nothing stands");

    assert_eq!(fs::read(&path).expect("the file"), b"new");
    assert_eq!(fs::read(&source).expect("what the link led to"), b"old");
}

/// Files written beneath a directory go through no link there, and none is written where one stands in the way of any.
#[test]
fn files_written_beneath_a_directory_go_through_no_link() {
    let (directory, source) = holding("beneath", 0o644);
    let site = directory.join("site");
    fs::create_dir(&site).expect("the directory named");
    unix::fs::symlink("../kept", site.join("static")).expect("the link");

    let stopped = write_beneath(
        &site,
        &[("index.html", b"new"), ("static/source", b"new")],
        |_| Ok(()),
    );

    assert!(
        matches!(&stopped, Err(Unwritten::Linked(at)) if *at == site.join("static")),
        "{stopped:?}"
    );
    assert_eq!(fs::read(&source).expect("the file"), b"old");
    assert_eq!(fs::read_dir(&site).expect("the directory").count(), 1);
}

/// The directory named is followed through a link, a link on the way to no file is left as it is, and one in a file's own place is replaced, what it led to untouched.
#[test]
fn a_link_on_the_way_to_no_file_holds_nothing_up() {
    let (directory, source) = holding("beside", 0o644);
    let site = directory.join("site");
    fs::create_dir(&site).expect("the directory");
    unix::fs::symlink("site", directory.join("named")).expect("the link to it");
    unix::fs::symlink("../kept", site.join("beside")).expect("the link beside the files");
    unix::fs::symlink("../kept/source", site.join("index.html")).expect("the link in one's place");

    let written = write_beneath(
        &directory.join("named"),
        &[("index.html", b"new"), ("static/style", b"new")],
        |_| Ok(()),
    );

    assert!(written.is_ok(), "{written:?}");
    assert_eq!(fs::read(&source).expect("the file"), b"old");
    let linked = |path: &str| {
        fs::symlink_metadata(site.join(path))
            .expect("what stands there")
            .file_type()
            .is_symlink()
    };
    assert!(linked("beside") && !linked("index.html"));
    for path in ["index.html", "static/style"] {
        assert_eq!(
            fs::read(site.join(path)).expect("the file"),
            b"new",
            "{path}"
        );
    }
}
