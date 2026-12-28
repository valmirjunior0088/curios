//! Children: spawned or refused, their piped streams filed non-blocking, reaped through their handle, and killed.

use {
    super::test_support::*,
    super::*,
    curios_common::test_support::*,
    std::{
        num::NonZeroU32,
        thread,
        time::{Duration, Instant},
    },
};

/// A piped child stream is filed non-blocking by `proc_spawn`: before the child writes, a read answers `WouldBlock` instead of blocking the caller; bytes it echoes come back through `handle_read` once a watch of it is ready; closing its stdin ends it, its stdout reads to its end, and `proc_wait` reaps it. These streams are what let a drain suspend instead of blocking the run.
#[test]
fn a_piped_child_stream_is_filed_non_blocking() {
    let host = OsHost::with_args(vec![]);
    let ChildHandles {
        child,
        stdin: Some(stdin),
        stdout: Some(stdout),
        stderr: None,
    } = host
        .proc_spawn(
            vec![Box::from(*b"/bin/cat")],
            None,
            vec![],
            StdioMode::Pipe,
            StdioMode::Pipe,
            StdioMode::Null,
        )
        .come(&host)
        .unwrap()
    else {
        panic!("the piped streams, and only they, are answered");
    };

    assert_eq!(
        host.handle_read(stdout.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(
        host.handle_write(stdin.clone(), Box::from(*b"abc"))
            .come(&host),
        Ok(())
    );
    assert!(awaited(&host, &stdout, true, false));
    assert_eq!(
        host.handle_read(stdout.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"abc")))
    );

    // `cat` ends only once it has read the end of its own input, so the end of its output may arrive a few reads late as `WouldBlock`.
    host.handle_close(stdin);
    let mut outcome = host.handle_read(stdout.clone(), 8).come(&host);
    for _ in 0..100 {
        if outcome != Err(Failure::WouldBlock) {
            break;
        }
        thread::sleep(Duration::from_millis(10));
        outcome = host.handle_read(stdout.clone(), 8).come(&host);
    }
    assert_eq!(outcome, Ok(None));

    assert!(awaited(&host, &child, true, false));
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(0)));

    host.handle_close(stdout);
}

/// A write takes the whole of its message and holds what the pipe has no room for, answering `WouldBlock` for what it still holds, which each flush hands on as the reader makes room: `cat` echoes the message whole, and a flush answers `WouldBlock` until nothing is held. A mebibyte is past what the two pipes and `cat` hold between them.
#[test]
fn a_write_holds_what_its_pipe_has_no_room_for_until_flushes_hand_it_on() {
    let host = OsHost::with_args(vec![]);
    let ChildHandles {
        child,
        stdin: Some(stdin),
        stdout: Some(stdout),
        stderr: None,
    } = host
        .proc_spawn(
            vec![Box::from(*b"/bin/cat")],
            None,
            vec![],
            StdioMode::Pipe,
            StdioMode::Pipe,
            StdioMode::Null,
        )
        .come(&host)
        .unwrap()
    else {
        panic!("the piped streams, and only they, are answered");
    };
    let message: Vec<u8> = (0..1 << 20).map(|i: u32| (i % 251) as u8).collect();

    assert_eq!(
        host.handle_write(stdin.clone(), message.clone().into())
            .come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(host.handle_flush(stdin.clone()), Err(Failure::WouldBlock));

    let given_up = Instant::now() + Duration::from_secs(10);
    let mut echoed = Vec::new();
    while echoed.len() < message.len() {
        assert!(
            Instant::now() < given_up,
            "the echo stalled at {}",
            echoed.len()
        );
        let _ = host.handle_flush(stdin.clone());
        match host.handle_read(stdout.clone(), 65536).come(&host) {
            Ok(Some(bytes)) => echoed.extend(bytes),
            Err(Failure::WouldBlock) => thread::sleep(Duration::from_millis(1)),
            other => panic!("the echo ended early: {other:?}"),
        }
    }
    assert!(
        echoed == message,
        "the message is echoed whole and in order"
    );
    assert_eq!(host.handle_flush(stdin.clone()), Ok(()));

    host.handle_close(stdin);
    assert!(awaited(&host, &child, true, false));
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(0)));
    host.handle_close(stdout);
}

/// A flush that meets a reader gone answers the broken pipe once and drops what was held, so the flush after it answers that nothing is held.
#[test]
fn a_drain_that_fails_is_answered_once_and_drops_what_was_held() {
    let host = OsHost::with_args(vec![]);
    let ChildHandles {
        child,
        stdin: Some(stdin),
        stdout: None,
        stderr: None,
    } = host
        .proc_spawn(
            vec![Box::from(*b"/bin/sleep"), Box::from(*b"0.2")],
            None,
            vec![],
            StdioMode::Pipe,
            StdioMode::Null,
            StdioMode::Null,
        )
        .come(&host)
        .unwrap()
    else {
        panic!("the piped stream, and only it, is answered");
    };

    assert_eq!(
        host.handle_write(stdin.clone(), vec![b'x'; 1 << 20].into())
            .come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(host.handle_flush(stdin.clone()), Err(Failure::WouldBlock));
    assert!(awaited(&host, &child, true, false));
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(0)));

    assert_eq!(host.handle_flush(stdin.clone()), Err(Failure::BrokenPipe));
    assert_eq!(host.handle_flush(stdin.clone()), Ok(()));

    host.handle_close(stdin);
}

/// A real child end to end: `echo` is spawned with its output piped, its handle becomes readable once the reaper has recorded the exit, `proc_wait` reports a clean zero, and the piped output is what it wrote. The inherited stdin and the null stderr have no handle.
#[test]
fn a_child_is_reaped_through_its_handle_and_its_piped_output_read() {
    let host = OsHost::with_args(vec![]);
    let ChildHandles {
        child,
        stdin: None,
        stdout: Some(stdout),
        stderr: None,
    } = host
        .proc_spawn(
            vec![Box::from(*b"/bin/echo"), Box::from(*b"hi")],
            None,
            vec![],
            StdioMode::Inherit,
            StdioMode::Pipe,
            StdioMode::Null,
        )
        .come(&host)
        .unwrap()
    else {
        panic!("the piped stream, and only it, is answered");
    };

    assert!(awaited(&host, &child, true, false));
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(0)));
    assert_eq!(
        host.handle_read(stdout.clone(), 64).come(&host),
        Ok(Some(Box::from(*b"hi\n")))
    );

    host.handle_close(stdout);
}

/// A child inherits the standard streams its host was handed, and none of the process's: what it writes reaches the host's, and the null device once the program has finished that stream, whose reader then reads the end.
#[test]
fn a_child_inherits_the_streams_its_host_was_handed() {
    let null = || OwnedFd::from(std::fs::File::open("/dev/null").expect("the null device"));
    let (mut output, written) = std::io::pipe().expect("a pipe");
    let host = OsHost::with_streams(vec![], [null(), written.into(), null()]);
    let echoed = |text: &[u8]| {
        let child = host
            .proc_spawn(
                vec![Box::from(*b"/bin/echo"), Box::from(text)],
                None,
                vec![],
                StdioMode::Null,
                StdioMode::Inherit,
                StdioMode::Null,
            )
            .come(&host)
            .unwrap()
            .child;
        ended(&host, &child);

        host.proc_wait(child)
    };

    assert_eq!(echoed(b"before"), Ok(ChildExit::Code(0)));
    assert_eq!(host.handle_finish(Handle::Stdout).come(&host), Ok(()));
    assert_eq!(echoed(b"after"), Ok(ChildExit::Code(0)));

    let mut read = String::new();
    output.read_to_string(&mut read).expect("the output ends");
    assert_eq!(read, "before\n");
}

/// Spawn `argv` with every stream on the null device, and the child's handle.
fn quiet(host: &OsHost, argv: &[&[u8]]) -> Result<Handle, Failure> {
    host.proc_spawn(
        argv.iter().map(|&arg| Box::from(arg)).collect(),
        None,
        vec![],
        StdioMode::Null,
        StdioMode::Null,
        StdioMode::Null,
    )
    .come(host)
    .map(|spawned| spawned.child)
}

/// Wait up to five seconds for `child`'s handle to report that its end is recorded.
fn ended(host: &OsHost, child: &Handle) {
    assert!(awaited(host, child, true, false), "the child ended");
}

/// Once the reaper has recorded an exit it has also reaped the pid, which the OS may hand to another process, so a kill answers `ok` without signaling anything — and the exit still reads back. A kill that signaled the freed pid would answer `ESRCH` here, or end whatever process had inherited it.
#[test]
fn killing_a_child_that_has_ended_signals_nothing() {
    let host = OsHost::with_args(vec![]);
    let child = quiet(&host, &[b"/bin/sh", b"-c", b"exit 0"]).unwrap();

    ended(&host, &child);
    assert_eq!(host.proc_kill(child.clone()), Ok(()));
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(0)));
}

/// A child's end is signalled by its reaper leaving the pipe a watch waits on, nothing written to it: a read of that pipe, which waits for the reaper, answers the pipe's end. Against a byte written as the signal the read answers the byte, and the reaper holds its end of the pipe past the moment a watch wakes, a descriptor more of a child that has ended.
#[test]
fn a_child_s_end_is_signalled_by_its_reaper_leaving_the_pipe() {
    let argv = [&b"/bin/sh"[..], b"-c", b"exit 0"].map(Box::from);
    let Spawned { child, .. } = os_child::spawn(
        &argv,
        None,
        &[],
        [
            os_child::Wiring::Null,
            os_child::Wiring::Null,
            os_child::Wiring::Null,
        ],
    )
    .unwrap();
    let mut signalled = [0; 1];

    assert_eq!(rustix::io::read(&child, &mut signalled), Ok(0));
}

#[test]
fn killing_a_running_child_ends_it_by_its_signal() {
    let host = OsHost::with_args(vec![]);
    let child = quiet(&host, &[b"/bin/sleep", b"60"]).unwrap();

    assert_eq!(host.proc_wait(child.clone()), Err(Failure::WouldBlock));
    assert_eq!(host.proc_kill(child.clone()), Ok(()));
    ended(&host, &child);
    assert_eq!(
        host.proc_wait(child),
        Ok(ChildExit::Signal(NonZeroU32::new(9).unwrap()))
    );
}

/// An empty `argv` names no program, a NUL fits in no C string, and an environment entry needs a name before its `=`: each is refused by its own name, the first as `execve` refuses it, and none starts anything.
#[test]
fn spawning_refuses_what_no_program_can_be() {
    const EINVAL: u32 = 22;

    let host = OsHost::with_args(vec![]);
    let spawn = |argv: Vec<Box<[u8]>>, cwd: Option<Box<[u8]>>, env: Vec<Box<[u8]>>| {
        host.proc_spawn(
            argv,
            cwd,
            env,
            StdioMode::Null,
            StdioMode::Null,
            StdioMode::Null,
        )
        .come(&host)
    };

    assert_eq!(spawn(vec![], None, vec![]), Err(Failure::Other(EINVAL)));
    assert_eq!(
        spawn(vec![Box::from(*b"/bin/e\0cho")], None, vec![]),
        Err(Failure::ZeroByte)
    );
    assert_eq!(
        spawn(
            vec![Box::from(*b"/bin/echo")],
            Some(Box::from(*b"/t\0mp")),
            vec![]
        ),
        Err(Failure::ZeroByte)
    );
    assert_eq!(
        spawn(
            vec![Box::from(*b"/bin/echo")],
            None,
            vec![Box::from(*b"=x")]
        ),
        Err(Failure::UnnamedVariable)
    );
    assert_eq!(
        spawn(vec![Box::from(*b"/bin/echo")], None, vec![Box::default()]),
        Err(Failure::UnnamedVariable)
    );
}

/// A child starts in the directory it is given and in the parent's where it is given none, and a directory the system cannot enter fails the spawn as the system fails it: an empty path names no directory, and is `NotFound` as a path nothing is at is, never the parent's.
#[test]
fn a_child_starts_in_its_directory_or_fails_as_the_system_fails_it() {
    let host = OsHost::with_args(vec![]);
    let spawn = |cwd: Option<&[u8]>| {
        host.proc_spawn(
            vec![Box::from(*b"/bin/pwd"), Box::from(*b"-P")],
            cwd.map(Box::from),
            vec![],
            StdioMode::Null,
            StdioMode::Pipe,
            StdioMode::Null,
        )
        .come(&host)
    };
    let written = |spawned: ChildHandles| {
        let stdout = spawned.stdout.expect("stdout was piped");

        ended(&host, &spawned.child);
        assert_eq!(host.proc_wait(spawned.child), Ok(ChildExit::Code(0)));
        let line = host.handle_read(stdout.clone(), 4096).come(&host);
        host.handle_close(stdout);

        line
    };

    assert_eq!(
        written(spawn(Some(&b"/"[..])).unwrap()),
        Ok(Some(Box::from(*b"/\n")))
    );
    let parent = [&host.proc_cwd().unwrap()[..], &b"\n"[..]].concat();
    assert_eq!(
        written(spawn(None).unwrap()),
        Ok(Some(parent.into_boxed_slice()))
    );

    assert_eq!(spawn(Some(&b""[..])).err(), Some(Failure::NotFound));
    assert_eq!(
        spawn(Some(&b"/no/such/directory"[..])).err(),
        Some(Failure::NotFound)
    );
}

/// `spawning` looked at, `cut` or not, until its call is over; and what is done once its reply has come and nobody has read it, where the call is not cut.
fn over(
    spawning: Later<Result<ChildHandles, Failure>>,
    cut: bool,
    come: impl FnOnce(),
) -> Option<Result<ChildHandles, Failure>> {
    let given_up = Instant::now() + Duration::from_secs(10);
    let mut context = Context::from_waker(Waker::noop());
    let mut reply = Awaited::new(spawning.erased());
    while !cut && !reply.look(&mut context) {
        assert!(Instant::now() < given_up, "the look ends");
        thread::sleep(Duration::from_millis(1));
    }
    come();

    loop {
        match reply.ended(cut, &mut context) {
            Ok(Ended::Settled(settled)) => {
                return Some(*settled.downcast().expect("a reply settles as itself"));
            }
            Ok(Ended::Cut) => return None,
            Err(still) => reply = still,
        }
        assert!(Instant::now() < given_up, "the call is over");
        thread::sleep(Duration::from_millis(1));
    }
}

/// What the look ahead of a start finds decides nothing: a directory that was not there as the disk was asked, and is as the child starts, is the one it starts in.
#[test]
fn a_start_answers_for_itself_whatever_the_look_ahead_of_it_met() {
    let host = OsHost::with_args(vec![]);
    let directory = Temporary::new("os-host", "made-between");
    let spawning = host.proc_spawn(
        vec![
            Box::from(*b"/bin/sh"),
            Box::from(*b"-c"),
            Box::from(*b"exit 3"),
        ],
        Some(Box::from(directory.as_os_str().as_bytes())),
        vec![],
        StdioMode::Null,
        StdioMode::Null,
        StdioMode::Null,
    );

    let child = over(spawning, false, || {
        std::fs::create_dir(&directory).expect("a fresh temporary directory");
    })
    .expect("nobody cut it")
    .expect("the child starts")
    .child;
    ended(&host, &child);
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(3)));
}

/// A start that is cut while the disk is asked is never made: the child that would write a file writes none, where one started after it has written its own.
#[test]
fn a_start_that_is_cut_is_never_made() {
    let host = OsHost::with_args(vec![]);
    let root = Temporary::new("os-host", "start-cut");
    std::fs::create_dir(&root).expect("a fresh temporary directory");
    let writing = |name: &str| {
        host.proc_spawn(
            vec![
                Box::from(*b"/bin/sh"),
                Box::from(*b"-c"),
                Box::from(*b": > \"$0\""),
                Box::from(root.join(name).as_os_str().as_bytes()),
            ],
            None,
            vec![],
            StdioMode::Null,
            StdioMode::Null,
            StdioMode::Null,
        )
    };

    assert!(over(writing("cut"), true, || ()).is_none());

    // Cut once the look is over, with its reply there and nobody having read it.
    let mut context = Context::from_waker(Waker::noop());
    let mut come = Awaited::new(writing("come").erased());
    let given_up = Instant::now() + Duration::from_secs(10);
    while !come.look(&mut context) {
        assert!(Instant::now() < given_up, "the look ends");
        thread::sleep(Duration::from_millis(1));
    }
    assert!(matches!(come.ended(true, &mut context), Ok(Ended::Cut)));
    let child = writing("made").come(&host).unwrap().child;
    ended(&host, &child);
    assert_eq!(host.proc_wait(child), Ok(ChildExit::Code(0)));

    assert!(root.join("made").exists());
    assert!(!root.join("cut").exists());
    assert!(!root.join("come").exists());
}
