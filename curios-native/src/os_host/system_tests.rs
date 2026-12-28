//! What the system answers: randomness, an environment variable, a path that holds a NUL, the clock, a file's modification time, an open that creates, what a private file or directory may be read by, and a symbolic link read as itself.

use {
    super::{test_support::*, *},
    curios_common::test_support::*,
    std::os::unix::{self, fs::PermissionsExt},
};

/// Randomness answers a word, and another word the next time: two draws agree with a chance of one in 2⁶⁴.
#[test]
fn randomness_answers_a_word_and_another_the_next_time() {
    let host = OsHost::with_args(vec![]);

    assert_ne!(host.rand_word().unwrap(), host.rand_word().unwrap());
}

/// The first of the byte strings a host is built with is the program's name and the rest its arguments, an empty one among them; a host built with none has no name to answer, and refuses the row rather than make one up.
#[test]
fn the_arguments_follow_the_programs_name_and_a_host_with_no_name_refuses() {
    let host = OsHost::with_args(vec![b"serve".to_vec(), b"--port".to_vec(), Vec::new()]);

    assert_eq!(
        host.proc_args(),
        Ok(CommandLine {
            program: Box::from(*b"serve"),
            arguments: vec![Box::from(*b"--port"), Box::default()],
        })
    );
    assert_eq!(
        OsHost::with_args(vec![b"serve".to_vec()]).proc_args(),
        Ok(CommandLine {
            program: Box::from(*b"serve"),
            arguments: Vec::new(),
        })
    );
    assert!(OsHost::with_args(vec![]).proc_args().is_err());
}

/// A name that is empty or holds `=` or NUL names no variable, so it is absent without the environment being asked how the platform reads such a name.
#[test]
fn a_name_no_variable_can_have_is_absent() {
    let host = OsHost::with_args(vec![]);

    for name in [&b""[..], b"PATH=", b"PA\0TH"] {
        assert_eq!(host.proc_env(name.to_vec().into()), None);
    }
    assert!(host.proc_env(Box::from(*b"PATH")).is_some());
}

/// A path that holds a NUL fits in no C string, so every row that takes a path refuses it as `ZeroByte` before the system is asked, as a child's argument is refused.
#[test]
fn a_path_that_holds_a_nul_is_refused_by_every_row_that_takes_one() {
    let host = OsHost::with_args(vec![]);
    let nul = || Box::from(*b"a\0b");
    let refused = Err(Failure::ZeroByte);

    for mode in [Mode::Read, Mode::Write] {
        assert_eq!(host.file_open(nul(), mode).come(&host).map(drop), refused);
    }
    assert_eq!(host.file_stat(nul()).come(&host).map(drop), refused);
    assert_eq!(host.file_link_stat(nul()).come(&host).map(drop), refused);
    assert_eq!(host.file_remove(nul()).come(&host), refused);
    assert_eq!(
        host.file_rename(nul(), Box::from(*b"b")).come(&host),
        refused
    );
    assert_eq!(
        host.file_rename(Box::from(*b"b"), nul()).come(&host),
        refused
    );
    for whole in [false, true] {
        let refused = Err(Failure::ZeroByte.into());
        assert_eq!(host.dir_list(nul(), whole).come(&host).map(drop), refused);
        assert_eq!(host.dir_remove(nul(), whole).come(&host), refused);
    }
    assert_eq!(host.dir_create(nul(), false).come(&host), refused);
    assert_eq!(
        host.serial_open(nul(), 9600, 8, SerialParity::None, 1, SerialFlow::None)
            .come(&host)
            .map(drop),
        refused
    );
}

/// Both clocks answer whole seconds beside the nanoseconds within one.
#[test]
fn a_clock_answers_the_nanoseconds_within_a_second() {
    let host = OsHost::with_args(vec![]);

    assert!(host.clock_wall().unwrap().nanos < 1_000_000_000);
    assert!(host.clock_mono().unwrap().nanos < 1_000_000_000);
}

/// A file dated before 1970 crosses as itself: its seconds below zero and its nanoseconds counting forward, never as the epoch.
#[test]
fn a_modification_time_before_the_epoch_crosses_as_itself() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-stat", "before-the-epoch");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("old");
    let file = std::fs::File::create(&path).expect("a fresh file");
    let before = std::time::UNIX_EPOCH - std::time::Duration::from_millis(1_500);
    file.set_modified(before)
        .expect("a modification time before 1970");

    let stat = host
        .file_stat(path.into_os_string().into_vec().into())
        .come(&host)
        .unwrap();

    assert_eq!((stat.mtime_secs, stat.mtime_nanos), (-2, 500_000_000));
}

/// An open to create takes a path nothing is at, and a second open at it is `AlreadyExists`, the operating system answering both: `O_CREAT | O_EXCL`.
#[test]
fn an_open_to_create_is_refused_where_the_file_exists() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "create");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("lock").into_os_string().into_vec();

    assert!(
        host.file_open(path.clone().into(), Mode::Create)
            .come(&host)
            .is_ok()
    );
    assert!(matches!(
        host.file_open(path.into(), Mode::Create).come(&host),
        Err(Failure::AlreadyExists)
    ));
}

/// A private create and a private directory are their owner's alone, whatever the umask lets the others have, where a plain create and a plain directory keep what the umask leaves of every bit; the umask is set to `0` for the test, so what is created is what was asked.
#[test]
fn a_private_file_and_directory_are_their_owners_alone() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-open", "private");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let bytes = |name: &str| dir.join(name).into_os_string().into_vec();
    let permissions = |name: &str| {
        std::fs::metadata(dir.join(name))
            .expect("what the host created")
            .permissions()
            .mode()
            & 0o777
    };

    let was = rustix::process::umask(rustix::fs::Mode::empty());
    let created = (
        host.file_open(bytes("private").into(), Mode::CreatePrivate)
            .come(&host)
            .is_ok(),
        host.file_open(bytes("plain").into(), Mode::Create)
            .come(&host)
            .is_ok(),
        host.dir_create(bytes("held").into(), true).come(&host),
        host.dir_create(bytes("shared").into(), false).come(&host),
    );
    // A process whose mask takes its own write away keeps it from what is made, and not from a mode set once it is there.
    rustix::process::umask(rustix::fs::Mode::WUSR);
    let masked = (
        host.file_open(bytes("masked").into(), Mode::CreatePrivate)
            .come(&host)
            .is_ok(),
        host.dir_create(bytes("masked-held").into(), true)
            .come(&host),
    );
    rustix::process::umask(was);

    assert_eq!(masked, (true, Ok(())));
    assert_eq!(
        [permissions("masked"), permissions("masked-held")],
        [0o400, 0o500],
        "each is its owner's alone as it is made, and never open for a moment"
    );
    assert_eq!(created, (true, true, Ok(()), Ok(())));
    assert_eq!(
        [
            permissions("private"),
            permissions("plain"),
            permissions("held"),
            permissions("shared")
        ],
        [0o600, 0o666, 0o700, 0o777]
    );
}

/// A link that leads to nothing is there, whether the name it holds is missing or leads through a file, and what stands beneath a file is not.
#[test]
fn a_link_that_leads_to_nothing_is_a_link() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-stat", "dangling");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    std::fs::write(dir.join("file"), b"").expect("a file");
    unix::fs::symlink(dir.join("missing"), dir.join("dangling")).expect("a link");
    unix::fs::symlink(dir.join("file/x"), dir.join("through")).expect("a link");
    let kind = |name: &str| {
        host.file_stat(dir.join(name).into_os_string().into_vec().into())
            .come(&host)
            .map(|stat| stat.kind)
    };

    assert_eq!(kind("dangling"), Ok(FileKind::Symlink));
    assert_eq!(kind("through"), Ok(FileKind::Symlink));
    assert_eq!(kind("missing"), Err(Failure::NotFound));
    assert_eq!(kind("file/x"), Err(Failure::NotDirectory));
}

/// A name no disk takes and a link that leads back to itself are each refused as what they are, whichever number this system has for them.
#[test]
fn a_name_too_long_and_links_in_a_circle_are_named() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-stat", "named");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    unix::fs::symlink(dir.join("circle"), dir.join("circle")).expect("a link");
    let stat = |name: &str| {
        host.file_stat(dir.join(name).into_os_string().into_vec().into())
            .come(&host)
            .map(|stat| stat.kind)
    };

    assert_eq!(stat("circle"), Err(Failure::LinksInACircle));
    assert_eq!(stat(&"a".repeat(300)), Err(Failure::NameTooLong));
}

/// `file_link_stat` reads a symbolic link as itself, where `file_stat` reads what it names: a link to a directory is a directory to one and a link to the other, and the directory itself is a directory to both.
#[test]
fn a_link_is_read_as_itself_where_stat_follows_it() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-stat", "link");
    std::fs::create_dir_all(dir.join("target")).expect("a fresh temporary directory");
    unix::fs::symlink(dir.join("target"), dir.join("link")).expect("a link");
    let bytes = |name: &str| dir.join(name).into_os_string().into_vec();
    let kind = |stat: Result<FileStat, Failure>| stat.map(|stat| stat.kind);

    assert_eq!(
        kind(host.file_stat(bytes("link").into()).come(&host)),
        Ok(FileKind::Directory)
    );
    assert_eq!(
        kind(host.file_link_stat(bytes("link").into()).come(&host)),
        Ok(FileKind::Symlink)
    );
    assert_eq!(
        kind(host.file_link_stat(bytes("target").into()).come(&host)),
        Ok(FileKind::Directory)
    );
}

/// A removal and a walk of a tree told that their call was cut go no further: what they had not come to is where it was, and they answer nothing.
#[test]
fn a_walk_and_a_removal_stop_where_their_call_is_cut() {
    let root = curios_common::test_support::Temporary::new("host", "cut-tree");
    std::fs::create_dir_all(root.join("a/b")).expect("a tree of its own");
    std::fs::write(root.join("a/f"), b"x").expect("a file in it");
    let told = Told::default();
    let cut = Awaited::new(Later::<()>::told(told.clone(), future::pending()).erased())
        .ended(true, &mut Context::from_waker(Waker::noop()));
    assert!(cut.is_err());

    assert_eq!(tree_names(root.as_os_str(), &told), Ok(None));
    assert_eq!(remove_tree(root.as_os_str().as_bytes(), &told), Ok(None));
    assert!(root.join("a/b").is_dir());
    assert!(root.join("a/f").is_file());
}
