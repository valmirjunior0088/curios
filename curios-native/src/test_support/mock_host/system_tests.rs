//! The rest of the scripted host: a handle missed loudly after close and held until it, the file system's root and directories, replies and children, and the timeline a wait and a deadline share.

use {
    super::{test_support::*, *},
    crate::*,
    curios_abi::HostOps,
    std::{
        num::NonZeroU32,
        sync::{Arc, mpsc},
    },
};

#[test]
fn use_after_close_on_a_handle_is_a_loud_miss_not_an_alias() {
    let (host, _io) = MockHost::builder().build();

    // Open a write-mode file, write to it, then close it.
    let handle = host
        .file_open(Box::from(*b"f"), Mode::Write)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.handle_write(handle.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );
    host.handle_close(handle.clone());

    // Write after close is a loud `Closed`, never a silent success...
    assert_eq!(
        host.handle_write(handle.clone(), Box::from(*b"y"))
            .come(&host),
        Err(Failure::Closed)
    );
    // ...read after close is the same loud miss, never a quiet end-of-stream drain...
    assert_eq!(
        host.handle_read(handle.clone(), 8).come(&host),
        Err(Failure::Closed)
    );
    // ...and a double close is a no-op, not a panic.
    host.handle_close(handle.clone());

    // A second open never answers the closed handle, and the stale handle keeps missing rather than aliasing the freshly opened file.
    let fresh = host
        .file_open(Box::from(*b"g"), Mode::Write)
        .come(&host)
        .unwrap();
    assert_ne!(handle, fresh);
    assert_eq!(
        host.handle_write(handle, Box::from(*b"z")).come(&host),
        Err(Failure::Closed)
    );
    assert_eq!(
        host.handle_write(fresh, Box::from(*b"ok")).come(&host),
        Ok(())
    );
}

/// What a test reads of a run's leaks: each handle the host answered is held, by its kind and in the order it was made, from its open to its close, and a standard stream is none of them.
#[test]
fn a_handle_is_held_from_its_open_to_its_close() {
    let (host, io) = MockHost::builder().build();
    assert!(io.held().is_empty());

    let file = host
        .file_open(Box::from(*b"f"), Mode::Write)
        .come(&host)
        .unwrap();
    let deadline = host.clock_deadline(9, 0);
    assert_eq!(io.held(), ["file", "deadline"]);

    host.handle_close(Handle::Stdout);
    host.handle_close(file);
    assert_eq!(io.held(), ["deadline"]);

    host.handle_close(deadline);
    assert!(io.held().is_empty());
}

/// A writing `file_open` under a directory that is not there answers `NotFound`, as the OS does, rather than filing a file whose parent `file_stat` would then deny; once the directory is made, the same open succeeds and the parent stats as a directory.
#[test]
fn a_writing_open_under_a_missing_directory_is_refused_until_the_directory_exists() {
    let (host, _io) = MockHost::builder().build();

    for mode in [Mode::Write, Mode::Append] {
        assert!(matches!(
            host.file_open(Box::from(*b"a/b.txt"), mode).come(&host),
            Err(Failure::NotFound)
        ));
    }
    assert_eq!(
        host.file_stat(Box::from(*b"a")).come(&host),
        Err(Failure::NotFound)
    );

    assert_eq!(host.dir_create(Box::from(*b"a"), false).come(&host), Ok(()));
    let handle = host
        .file_open(Box::from(*b"a/b.txt"), Mode::Write)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.handle_write(handle.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );
    host.handle_close(handle);
    assert!(matches!(
        host.file_stat(Box::from(*b"a")).come(&host),
        Ok(FileStat {
            kind: FileKind::Directory,
            ..
        })
    ));
    assert!(
        host.file_open(Box::from(*b"a/b.txt"), Mode::Append)
            .come(&host)
            .is_ok()
    );
}

/// A path that holds a NUL fits in no C string, so every row that takes a path refuses it as `ZeroByte`, as the native host does, before anything is looked for.
#[test]
fn a_path_that_holds_a_nul_is_refused_by_every_row_that_takes_one() {
    let (host, _io) = MockHost::builder().build();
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
    assert_eq!(host.dir_list(None, nul()).come(&host).map(drop), refused);
    for whole in [false, true] {
        let refused = Err(Failure::ZeroByte.into());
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

/// The names in the directory at `path`, by its path.
fn names(host: &MockHost, path: &[u8]) -> Result<Vec<Box<[u8]>>, Failure> {
    host.dir_list(None, Box::from(path))
        .come(host)
        .map(|listing| listing.names)
}

/// The root exists without being seeded: a directory is made and a file written under `/`, the root stats and lists as a directory holding them, remaking it is `AlreadyExists`, and removing it is refused whatever it holds, since `/` is no directory's own name.
#[test]
fn the_root_directory_exists_holds_absolute_paths_and_cannot_be_removed() {
    let (host, _io) = MockHost::builder().build();

    assert_eq!(
        host.dir_create(Box::from(*b"/x"), false).come(&host),
        Ok(())
    );
    let handle = host
        .file_open(Box::from(*b"/x/f"), Mode::Write)
        .come(&host)
        .unwrap();
    host.handle_close(handle);

    assert!(matches!(
        host.file_stat(Box::from(*b"/")).come(&host),
        Ok(FileStat {
            kind: FileKind::Directory,
            ..
        })
    ));
    assert_eq!(names(&host, b"/"), Ok(vec![Box::from(*b"x")]));
    assert_eq!(names(&host, b"/x"), Ok(vec![Box::from(*b"f")]));
    assert_eq!(
        host.dir_create(Box::from(*b"/"), false).come(&host),
        Err(Failure::AlreadyExists)
    );
    assert_eq!(
        host.file_remove(Box::from(*b"/")).come(&host),
        Err(Failure::IsDirectory)
    );
    for whole in [false, true] {
        assert_eq!(
            host.dir_remove(Box::from(*b"/"), whole).come(&host),
            Err(Failure::UnnamedDirectory.into())
        );
    }

    assert_eq!(host.file_remove(Box::from(*b"/x/f")).come(&host), Ok(()));
    assert_eq!(
        host.dir_remove(Box::from(*b"/x"), false).come(&host),
        Ok(())
    );
}

/// A directory removed whole goes with everything beneath it and nothing beside it, a file as itself, and what is not there is told as not there.
#[test]
fn a_directory_removed_whole_takes_what_is_beneath_it_and_nothing_beside() {
    let (host, _io) = MockHost::builder()
        .files([("x/f", "f"), ("x/y/g", "g"), ("xx/h", "h")])
        .build();

    assert_eq!(
        host.dir_remove(Box::from(*b"x/f"), true).come(&host),
        Ok(())
    );
    assert_eq!(
        host.file_stat(Box::from(*b"x/f")).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.dir_remove(Box::from(*b"z"), true).come(&host),
        Err(Failure::NotFound.into())
    );
    assert_eq!(host.dir_remove(Box::from(*b"x"), true).come(&host), Ok(()));
    assert_eq!(
        host.file_stat(Box::from(*b"x")).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.file_stat(Box::from(*b"x/y/g")).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(names(&host, b"xx"), Ok(vec![Box::from(*b"h")]));
}

// A reply the script gives later is pending for one look and there on the next, so a call answered later suspends once, as a native one that takes its time does; the token is read back once and names nothing after.
#[test]
fn a_scripted_reply_comes_on_its_second_look() {
    let (host, _io) = MockHost::builder().build();
    let reply = Looked::later(7u64);
    let token = host
        .later(reply.erased())
        .expect_err("the first look finds it pending");

    assert_eq!(host.handle_ready(vec![token.clone()]), [0]);
    assert_eq!(read::<u64>(&host, &token), 7);
    assert!(host.settled(token, false).is_err());
}

// A reply that comes from work run elsewhere wakes a wait that holds out for it alone, which sleeps until it does rather than refusing the run.
#[test]
fn a_wait_on_a_reply_to_come_sleeps_until_it_wakes() {
    let (host, _io) = MockHost::builder().build();
    let (signal, signalled) = mpsc::channel::<()>();
    let work = worked(move || {
        signalled.recv().unwrap();

        3u64
    });

    let token = host
        .later(work.erased())
        .expect_err("the work waits for its signal");
    signal.send(()).unwrap();
    host.wait(vec![token.clone()]).unwrap();

    assert_eq!(read::<Result<u64, Failure>>(&host, &token).unwrap(), 3);
}

/// A running child is not ready and cannot be waited for until a kill ends it by `SIGKILL`, which is recorded; a child that has ended is not signaled again, and nothing is recorded — the mirror of a native host that never signals a pid it has reaped.
#[test]
fn a_running_child_ends_by_its_kill_and_an_ended_one_is_not_signaled() {
    let (host, io) = MockHost::builder()
        .running_children(["sleepy"])
        .children([("done", "", "", ChildExit::Code(0))])
        .build();

    let sleepy = spawned(&host, b"sleepy").child;
    assert_eq!(host.proc_wait(sleepy.clone()), Err(Failure::WouldBlock));
    assert!(!watched(&host, &sleepy, true, false));

    assert_eq!(host.proc_kill(sleepy.clone()), Ok(()));
    assert!(watched(&host, &sleepy, true, false));
    assert_eq!(
        host.proc_wait(sleepy.clone()),
        Ok(ChildExit::Signal(NonZeroU32::new(9).unwrap()))
    );
    assert_eq!(host.proc_wait(sleepy), Err(Failure::Closed));

    let done = spawned(&host, b"done").child;
    assert_eq!(host.proc_kill(done.clone()), Ok(()));
    assert_eq!(host.proc_wait(done), Ok(ChildExit::Code(0)));
    assert_eq!(io.kills(), [b"sleepy".to_vec()]);
}

/// Waiting consumes only a child: a handle of any other kind answers `not_found` and stays filed.
#[test]
fn waiting_on_what_is_not_a_child_leaves_it_filed() {
    let (host, _io) = MockHost::builder().build();
    let file = host
        .file_open(Box::from(*b"f"), Mode::Write)
        .come(&host)
        .unwrap();

    assert_eq!(host.proc_wait(file.clone()), Err(Failure::NotFound));
    assert_eq!(
        host.handle_write(file, Box::from(*b"x")).come(&host),
        Ok(())
    );
}

/// A spawn answers the parent's end of each stream it piped and nothing for the rest, and a piped output reads back what the script wrote.
#[test]
fn a_spawn_answers_exactly_the_streams_it_piped() {
    let (host, _io) = MockHost::builder()
        .children([("greet", "hello", "", ChildExit::Code(0))])
        .build();
    let spawned = spawned(&host, b"greet");

    assert_eq!((&spawned.stdin, &spawned.stderr), (&None, &None));
    assert_eq!(
        host.handle_read(spawned.stdout.expect("stdout was piped"), 8)
            .come(&host),
        Ok(Some(Box::from(*b"hello")))
    );
}

/// A spawn that is cut while it waits is over a look later, as on the native host, and has started nothing: no child is there to be let go of.
#[test]
fn a_spawn_that_is_cut_starts_nothing() {
    let (host, io) = MockHost::builder().running_children(["sleepy"]).build();
    let spawning = host.proc_spawn(
        vec![Box::from(*b"sleepy")],
        None,
        vec![],
        StdioMode::Pipe,
        StdioMode::Pipe,
        StdioMode::Pipe,
    );
    let token = host
        .later(spawning.erased())
        .expect_err("the reply is still to come");

    assert!(matches!(host.settled(token.clone(), true), Ok(None)));
    assert!(matches!(host.settled(token, true), Ok(Some(Ended::Cut))));
    assert_eq!(io.held(), Vec::<&str>::new());
}

/// A spawn given an empty path for its directory fails as the native host's does, the system finding no directory there, and starts nothing; given none, or any other, the scripted child starts.
#[test]
fn a_spawn_in_an_empty_directory_fails_as_the_system_fails_it() {
    let (host, _io) = MockHost::builder()
        .children([("greet", "hello", "", ChildExit::Code(0))])
        .build();
    let spawn = |cwd: Option<&[u8]>| {
        host.proc_spawn(
            vec![Box::from(*b"greet")],
            cwd.map(Box::from),
            vec![],
            StdioMode::Null,
            StdioMode::Null,
            StdioMode::Null,
        )
        .come(&host)
    };

    assert_eq!(spawn(Some(&b""[..])).err(), Some(Failure::NotFound));
    assert!(spawn(Some(&b"/srv"[..])).is_ok());
    assert!(spawn(None).is_ok());
}

/// A wait that readies nothing sleeps until its soonest deadline, after which that deadline is ready and a later one is not; a wait on watches alone that readies nothing is refused, since nothing would end it.
#[test]
fn a_wait_sleeps_to_its_soonest_deadline_and_one_nothing_can_end_is_refused() {
    let (host, _io) = MockHost::builder().inbound_open([vec!["ping"]]).build();
    let listener = host.socket_listen(Box::from(*b"0.0.0.0:8080")).unwrap();
    let conn = host.socket_accept(listener).unwrap();
    assert_eq!(
        host.handle_read(conn.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ping")))
    );

    let watch = host.handle_watch(conn, true, false);
    let (soon, late) = (host.clock_deadline(1, 0), host.clock_deadline(2, 0));
    assert!(
        host.handle_ready(vec![soon.clone(), late.clone()])
            .is_empty()
    );
    assert!(
        host.wait(vec![watch.clone(), late.clone(), soon.clone()])
            .is_ok()
    );
    assert_eq!(host.handle_ready(vec![late.clone(), soon, late]), [1]);
    assert!(host.wait(vec![watch]).is_err());
}

/// The scripted host refuses what the native host refuses before asking anything: a lookup of a host that is not UTF-8 or holds a NUL, or of a port past sixteen bits, and a variable whose name no variable can have.
#[test]
fn a_lookup_and_a_variable_are_refused_as_the_native_host_refuses_them() {
    let (host, _io) = MockHost::builder().env([("A", "1")]).build();

    assert_eq!(
        come(&host, host.dns_lookup(Box::from(*b"\xff"), 80)),
        Err(Failure::NotFound)
    );
    assert_eq!(
        come(&host, host.dns_lookup(Box::from(*b"local\0host"), 80)),
        Err(Failure::ZeroByte)
    );
    assert_eq!(
        come(&host, host.dns_lookup(Box::from(*b"example.com"), 65_536)),
        Err(Failure::Other(22))
    );
    assert!(come(&host, host.dns_lookup(Box::from(*b"example.com"), 80)).is_ok());

    assert_eq!(host.proc_env(Box::from(*b"A")), Some(Box::from(*b"1")));
    assert_eq!(host.proc_env(Box::from(*b"A=")), None);
    assert_eq!(host.proc_env(Box::default()), None);
}

/// A scripted host that is told nothing runs its program under a name with no arguments; one told its arguments answers the first as the name and the rest after it; and one told an empty list has no name, and refuses the row as the native host does.
#[test]
fn the_arguments_follow_the_programs_name_and_a_host_with_no_name_refuses() {
    let (untold, _io) = MockHost::builder().build();
    let (told, _io) = MockHost::builder().args(["serve", "--port", ""]).build();
    let (nameless, _io) = MockHost::builder().args(Vec::<&str>::new()).build();

    assert_eq!(
        untold.proc_args(),
        Ok(CommandLine {
            program: Box::from(*b"program"),
            arguments: Vec::new(),
        })
    );
    assert_eq!(
        told.proc_args(),
        Ok(CommandLine {
            program: Box::from(*b"serve"),
            arguments: vec![Box::from(*b"--port"), Box::default()],
        })
    );
    assert!(nameless.proc_args().is_err());
}

/// Randomness answers a word and then another, and the same words in every run, so a program's draws under the scripted host repeat.
#[test]
fn randomness_answers_the_same_words_in_every_run() {
    let draws = || {
        let (host, _io) = MockHost::builder().build();

        [host.rand_word().unwrap(), host.rand_word().unwrap()]
    };

    let [first, second] = draws();
    assert_ne!(first, second);
    assert_eq!(draws(), [first, second]);
}

/// Both clocks answer whole seconds beside the nanoseconds within one.
#[test]
fn a_clock_answers_the_nanoseconds_within_a_second() {
    let (host, _io) = MockHost::builder().build();

    assert!(host.clock_wall().unwrap().nanos < 1_000_000_000);
    assert!(host.clock_mono().unwrap().nanos < 1_000_000_000);
}

/// The mock keeps one timeline: a scripted reading moves it forward, a deadline it has passed is ready at once, and a reading after a wait is never before the deadline the wait slept to.
#[test]
fn a_reading_and_a_deadline_share_one_timeline() {
    let (host, _io) = MockHost::builder().mono([(5, 0), (1, 0)]).build();

    assert_eq!(host.clock_mono().unwrap().secs, 5);
    let passed = host.clock_deadline(3, 0);
    assert_eq!(host.handle_ready(vec![passed]), [0]);

    let ahead = host.clock_deadline(9, 0);
    assert!(host.wait(vec![ahead]).is_ok());
    assert_eq!(host.clock_mono().unwrap().secs, 9);
}

/// A wait's list may hold a watch twice, two watches of one handle, and the handle beside them, before and after, a TLS stream's as any other's: each is looked at and let go of before the next, as the native host looks at them, so the list is reported on, and a wait on it ends.
#[test]
fn a_wait_ends_on_a_watch_listed_twice_and_beside_its_target() {
    for tls in [false, true] {
        let (host, _io) = MockHost::builder().inbound_open([vec!["ping"]]).build();
        let host = Arc::new(host);
        let listener = host.socket_listen(Box::from(*b"0.0.0.0:8080")).unwrap();
        let conn = host.socket_accept(listener).unwrap();
        if tls {
            let config = host
                .tls_server_config(Box::default(), Box::default())
                .unwrap();
            assert_eq!(host.tls_start_server(conn.clone(), config), Ok(()));
        }
        assert_eq!(
            host.handle_read(conn.clone(), 8).come(&host),
            Ok(Some(Box::from(*b"ping")))
        );
        let watch = host.handle_watch(conn.clone(), true, false);
        let other = host.handle_watch(conn.clone(), true, false);

        let listed = vec![
            conn.clone(),
            watch.clone(),
            watch.clone(),
            other.clone(),
            conn,
        ];
        assert_eq!(
            in_time(&host, move |host| host.handle_ready(listed)),
            [0, 4],
            "over TLS: {tls}"
        );

        // A deadline to end the wait by, listed twice as well.
        let deadline = host.clock_deadline(1, 0);
        let listed = vec![watch.clone(), watch, other, deadline.clone(), deadline];
        assert!(in_time(&host, move |host| host.wait(listed)).is_ok());
    }
}

/// A reply to come is one handle however often a wait lists it, as on the native host.
#[test]
fn a_wait_ends_on_a_reply_to_come_listed_twice() {
    let (host, _io) = MockHost::builder().build();
    let host = Arc::new(host);
    let (signal, signalled) = mpsc::channel::<()>();
    let work = worked(move || {
        signalled.recv().unwrap();

        3u64
    });
    let Err(token) = host.later(work.erased()) else {
        panic!("the work waits for its signal");
    };

    let listed = vec![token.clone(), token.clone()];
    assert!(in_time(&host, move |host| host.handle_ready(listed)).is_empty());

    signal.send(()).unwrap();
    let listed = vec![token.clone(), token.clone()];
    assert!(in_time(&host, move |host| host.wait(listed)).is_ok());
    assert_eq!(read::<Result<u64, Failure>>(&host, &token).unwrap(), 3);
}

/// A directory is no file: it opens to be read and has nothing to read, and every other mode is refused, as the native host refuses it. A path beneath a file is beneath no directory.
#[test]
fn a_directory_is_opened_to_be_read_alone() {
    let (host, _io) = MockHost::builder().dirs(["d"]).files([("f", "x")]).build();
    let open = |path: &[u8], mode| host.file_open(Box::from(path), mode).come(&host);

    let held = open(b"d", Mode::Read).expect("a directory opens to be read");
    assert_eq!(
        host.handle_read(held, 8).come(&host),
        Err(Failure::IsDirectory)
    );
    for mode in [Mode::Write, Mode::Append, Mode::ReadWrite] {
        assert_eq!(open(b"d", mode), Err(Failure::IsDirectory), "{mode:?}");
    }
    for mode in [Mode::Create, Mode::CreatePrivate] {
        assert_eq!(open(b"d", mode), Err(Failure::AlreadyExists), "{mode:?}");
    }
    assert_eq!(open(b"f/x", Mode::Write), Err(Failure::NotDirectory));
    assert_eq!(
        host.dir_create(Box::from(*b"f/x/y"), false).come(&host),
        Err(Failure::NotDirectory)
    );
}

/// A rename refuses what `rename(2)` refuses and leaves what it would have moved where it was; over a file, and over a directory that holds nothing, it replaces.
#[test]
fn a_rename_refuses_what_the_system_refuses() {
    let (host, _io) = MockHost::builder()
        .dirs(["a/c", "b", "e"])
        .files([("f", "x"), ("g", "y"), ("b/h", "z")])
        .build();
    let rename =
        |from: &[u8], to: &[u8]| host.file_rename(Box::from(from), Box::from(to)).come(&host);

    for (from, to, refusal) in [
        ("no", "x", Failure::NotFound),
        ("f", "no/x", Failure::NotFound),
        ("f", "g/x", Failure::NotDirectory),
        ("f", "a", Failure::IsDirectory),
        ("a", "f", Failure::NotDirectory),
        ("a", "b", Failure::NotEmpty),
        ("a", "a/c/x", Failure::Other(ErrnoCodes::EINVAL)),
        ("/", "x", Failure::InUse),
        ("f", "/", Failure::InUse),
    ] {
        assert_eq!(
            rename(from.as_bytes(), to.as_bytes()),
            Err(refusal),
            "{from} to {to}"
        );
    }

    for (from, to) in [("a", "a"), ("f", "f"), ("f", "g"), ("a", "e")] {
        assert_eq!(
            rename(from.as_bytes(), to.as_bytes()),
            Ok(()),
            "{from} to {to}"
        );
    }
    assert_eq!(
        names(&host, b"e"),
        Ok(vec![Box::from(*b"c")]),
        "what stood beneath the directory moved with it"
    );
}

/// A spawn that names no program, or hands one what no system takes, is refused before any script is looked for, as the native host refuses it.
#[test]
fn a_spawn_no_system_takes_is_refused_as_the_native_host_refuses_it() {
    let (host, _io) = MockHost::builder()
        .children([("greet", "hello", "", ChildExit::Code(0))])
        .build();
    let spawn = |argv: &[&[u8]], env: &[&[u8]]| {
        host.proc_spawn(
            argv.iter().map(|&arg| Box::from(arg)).collect(),
            None,
            env.iter().map(|&entry| Box::from(entry)).collect(),
            StdioMode::Null,
            StdioMode::Null,
            StdioMode::Null,
        )
        .come(&host)
        .err()
    };

    assert_eq!(spawn(&[], &[]), Some(Failure::Other(ErrnoCodes::EINVAL)));
    assert_eq!(spawn(&[b"greet", b"a\0b"], &[]), Some(Failure::ZeroByte));
    assert_eq!(spawn(&[b"greet"], &[b"=x"]), Some(Failure::UnnamedVariable));
    assert_eq!(spawn(&[b"greet"], &[b""]), Some(Failure::UnnamedVariable));
    assert_eq!(spawn(&[b"greet", b"a"], &[b"NAME=x"]), None);
}

/// A directory is listed by its path or from the one it stands in, by the handle a listing answers: its names in byte order and the places of the directories among them, a file by either road refused as no directory, a name that can be no entry's finding nothing, and nothing listed from a handle let go of.
#[test]
fn a_directory_is_listed_from_the_one_it_was_found_in() {
    let host = MockHost::builder()
        .files([
            ("data/b.txt", "b"),
            ("data/a/z.txt", "z"),
            ("data/a/y/x.txt", "x"),
            ("other/o.txt", "o"),
        ])
        .build()
        .0;
    let listed = |from: Option<&Handle>, name: &[u8]| {
        host.dir_list(from.cloned(), Box::from(name)).come(&host)
    };

    let data = listed(None, b"data").expect("a seeded directory is listed");
    assert_eq!(data.names, [Box::from(&b"a"[..]), Box::from(&b"b.txt"[..])]);
    assert_eq!(data.directories, [0]);
    let a = listed(data.handle.as_ref(), b"a").expect("a directory in it is listed");
    assert_eq!(a.names, [Box::from(&b"y"[..]), Box::from(&b"z.txt"[..])]);
    assert_eq!(a.directories, [0]);
    let y = listed(a.handle.as_ref(), b"y").expect("a directory in that one is listed");
    assert_eq!(y.handle, None);

    assert_eq!(
        listed(data.handle.as_ref(), b"b.txt"),
        Err(Failure::NotDirectory)
    );
    for name in ["", ".", "..", "a/", "a/y"] {
        assert_eq!(
            listed(data.handle.as_ref(), name.as_bytes()),
            Err(Failure::NotFound),
            "{name:?}"
        );
    }
    assert_eq!(listed(None, b"data/b.txt"), Err(Failure::NotDirectory));
    assert_eq!(listed(None, b"nowhere"), Err(Failure::NotFound));

    host.handle_close(
        data.handle
            .clone()
            .expect("a directory with another in it is answered open"),
    );
    assert_eq!(listed(data.handle.as_ref(), b"a"), Err(Failure::Closed));
}

/// A path that leads through a file leads nowhere, and every row that looks for something there says so, as the system does, where a path nothing is at is `NotFound`.
#[test]
fn a_path_that_leads_through_a_file_is_told_so_by_every_row() {
    let (host, _io) = MockHost::builder().files([("f", "x")]).build();
    let path = |name: &str| Box::<[u8]>::from(name.as_bytes());

    for (name, why) in [
        ("f/x", Failure::NotDirectory),
        ("f/x/y", Failure::NotDirectory),
        ("no", Failure::NotFound),
    ] {
        assert_eq!(
            host.file_open(path(name), Mode::Read).come(&host),
            Err(why),
            "{name}"
        );
        assert_eq!(host.file_stat(path(name)).come(&host), Err(why), "{name}");
        assert_eq!(
            host.file_link_stat(path(name)).come(&host),
            Err(why),
            "{name}"
        );
        assert_eq!(host.file_remove(path(name)).come(&host), Err(why), "{name}");
        assert_eq!(
            host.file_rename(path(name), path("to")).come(&host),
            Err(why),
            "{name}"
        );
        assert_eq!(
            host.dir_list(None, path(name)).come(&host),
            Err(why),
            "{name}"
        );
        for whole in [false, true] {
            assert_eq!(
                host.dir_remove(path(name), whole).come(&host),
                Err(why.into()),
                "{name}"
            );
        }
    }
}

/// A file is written where its handle stands, which its reads move too, and at its end where it was opened to append.
#[test]
fn a_file_is_written_where_its_handle_stands() {
    let (host, io) = MockHost::builder().files([("f", "abcd")]).build();
    let open = |mode| {
        host.file_open(Box::from(*b"f"), mode)
            .come(&host)
            .expect("a seeded file opens")
    };

    let both = open(Mode::ReadWrite);
    assert_eq!(
        host.handle_read(both.clone(), 2).come(&host),
        Ok(Some(Box::from(*b"ab")))
    );
    assert_eq!(
        host.handle_write(both.clone(), Box::from(*b"X"))
            .come(&host),
        Ok(())
    );
    assert_eq!(
        host.handle_read(both, 8).come(&host),
        Ok(Some(Box::from(*b"d")))
    );
    assert_eq!(
        host.handle_write(open(Mode::Append), Box::from(*b"e"))
            .come(&host),
        Ok(())
    );

    assert_eq!(io.file(b"f"), Some(b"abXde".to_vec()));
}

/// An empty path names nothing, so nothing is made at it, as the system makes nothing there.
#[test]
fn nothing_is_made_at_an_empty_path() {
    let (host, _io) = MockHost::builder().files([("f", "x")]).build();

    for mode in [Mode::Write, Mode::Append, Mode::Create] {
        assert_eq!(
            host.file_open(Box::default(), mode).come(&host),
            Err(Failure::NotFound),
            "{mode:?}"
        );
    }
    assert_eq!(
        host.dir_create(Box::default(), false).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.file_rename(Box::from(*b"f"), Box::default())
            .come(&host),
        Err(Failure::NotFound)
    );
}
