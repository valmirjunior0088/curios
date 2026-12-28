//! What is asked of the disk ahead of a child's start.

use {
    super::*,
    curios_common::test_support::*,
    std::{process::Command, thread, time::Duration},
};

/// A name with a slash is one file, from the child's directory where it is no path from the root; one without is looked for along the search path in its order, a directory of it with no name, or that is no path from the root, being from the child's; and nowhere where there is no search path.
#[test]
fn a_program_is_looked_for_where_its_start_looks() {
    let search = || Some(OsString::from("/bin::tools:/usr/bin"));
    let at = Path::new("/work");

    assert_eq!(tried(b"/bin/cat", at, search()), [Path::new("/bin/cat")]);
    assert_eq!(tried(b"./run", at, search()), [Path::new("/work/./run")]);
    assert_eq!(
        tried(b"cat", at, search()),
        [
            Path::new("/bin/cat"),
            Path::new("/work/cat"),
            Path::new("/work/tools/cat"),
            Path::new("/usr/bin/cat"),
        ]
    );
    assert_eq!(
        tried(b"cat", Path::new(""), Some(OsString::from(":tools"))),
        [Path::new("cat"), Path::new("tools/cat")]
    );
    assert!(tried(b"cat", at, None).is_empty());
}

/// A FIFO is no program, and is not opened to learn it: with nobody at its other end, an open of it would never answer.
#[test]
fn a_look_at_a_fifo_waits_for_nobody() {
    let dir = Temporary::new("os-child", "fifo");
    fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("fifo");
    let made = Command::new("mkfifo")
        .args(["-m", "755"])
        .arg(&path)
        .status()
        .expect("mkfifo runs");
    assert!(made.success(), "mkfifo made {}", path.display());

    let (tell, told) = mpsc::channel();
    let argv = [Box::from(path.as_os_str().as_bytes())];
    thread::spawn(move || {
        look(&argv, None, &[]);
        tell.send(())
    });
    told.recv_timeout(Duration::from_secs(10))
        .expect("the look ends");
}
