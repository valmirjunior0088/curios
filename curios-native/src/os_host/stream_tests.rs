//! Streams and their readiness: pipes, FIFOs, the null device and the standard streams, a read and a write within what was asked, and a reply to come.

use {
    super::test_support::*,
    super::*,
    crate::*,
    curios_abi::ErrnoCodes,
    curios_common::test_support::*,
    rustix::process::{Resource, Rlimit, getrlimit, setrlimit},
};

/// The stdin gate, exercised on a pipe of its own: an empty pipe is not readable, a written byte makes it readable, and so does the writer's close, since a read then answers the end of the stream at once.
#[test]
fn readable_now_follows_a_pipe_end_as_its_writer_fills_and_closes_it() {
    let (mut reader, mut writer) = std::io::pipe().expect("a pipe");

    assert!(!readable_now(reader.as_fd(), true));
    writer.write_all(b"x").expect("the pipe takes a byte");
    assert!(readable_now(reader.as_fd(), true));

    let mut byte = [0u8; 1];
    reader.read_exact(&mut byte).expect("the byte is there");
    assert!(!readable_now(reader.as_fd(), true));

    drop(writer);
    assert!(readable_now(reader.as_fd(), true));
}

/// What the command writes into a descriptor somebody made non-blocking is written whole, however late its reader comes; the control, a write of `std`'s own, stops at what fits.
#[test]
fn a_text_is_written_whole_into_what_somebody_made_non_blocking() {
    let text = vec![b'x'; 1 << 22];
    let pair = || {
        let (near, far) = std::os::unix::net::UnixStream::pair().expect("a pair of sockets");
        near.set_nonblocking(true).expect("one never waits");

        (near, far)
    };

    let (mut near, _far) = pair();
    let refused = near.write_all(&text).expect_err("nobody reads");
    assert_eq!(refused.kind(), std::io::ErrorKind::WouldBlock);

    let (near, mut far) = pair();
    let reading = std::thread::spawn(move || {
        std::thread::sleep(std::time::Duration::from_millis(50));
        let mut read = Vec::new();
        far.read_to_end(&mut read).expect("the text ends");

        read
    });
    written_whole(near.as_fd(), &text).expect("all of it is taken");
    drop(near);
    assert!(reading.join().expect("the reader ends") == text);
}

/// The gates tell a descriptor of every kind ready as it is, the null device included, which macOS's poll cannot watch, so its gates wait on it with `select`: the null device reads its end and takes a write at once, so it is ready both ways.
#[test]
fn the_null_device_is_ready_to_read_and_to_write() {
    let reader = std::fs::File::open("/dev/null").expect("the null device opens to read");
    let writer = std::fs::OpenOptions::new()
        .write(true)
        .open("/dev/null")
        .expect("the null device opens to write");

    assert!(readable_now(reader.as_fd(), false));
    assert!(writable_now(writer.as_fd(), false));
}

/// A wait made with `select` finds what one made with a poll finds, so the descriptors a poll cannot watch are waited on alike: a pipe's write end is ready to write, and its read end ready to read once a byte is there and not before.
#[test]
fn a_select_finds_a_pipe_ready_as_a_poll_does() {
    let (reader, writer) = std::io::pipe().expect("a pipe");
    let watched = [
        Watched {
            fd: reader.as_fd(),
            asked: PollFlags::IN,
            fifo: true,
        },
        Watched {
            fd: writer.as_fd(),
            asked: PollFlags::OUT,
            fifo: true,
        },
    ];
    let now = || Some(std::time::Instant::now());

    assert_eq!(selected(&watched, now()), Ok(vec![1]));
    assert_eq!(ready(&watched, now()), Ok(vec![1]));

    rustix::io::write(&writer, b"x").expect("the pipe takes a byte");
    assert_eq!(selected(&watched, now()), Ok(vec![0, 1]));
    assert_eq!(ready(&watched, now()), Ok(vec![0, 1]));
}

/// The standard output gate, exercised on a pipe of its own: a pipe with room takes a write, one its writer has filled does not until its reader drains it, and a pipe's writes are bounded where a device's are not.
#[test]
fn writable_now_follows_a_pipe_end_as_its_reader_drains_it() {
    let (mut reader, writer) = std::io::pipe().expect("a pipe");

    assert!(writable_now(writer.as_fd(), true));
    assert!(pipe_or_socket(kind(writer.as_fd())));
    let device = std::fs::File::open("/dev/null").expect("the null device");
    assert!(!pipe_or_socket(kind(device.as_fd())));

    // Filled through a write end switched non-blocking, so the fill stops where the pipe is full instead of waiting there.
    rustix::fs::fcntl_setfl(&writer, rustix::fs::OFlags::NONBLOCK).expect("the write end switched");
    let chunk = [0u8; 4096];
    while rustix::io::write(&writer, &chunk).is_ok() {}
    assert!(!writable_now(writer.as_fd(), true));

    let mut drained = vec![0u8; 1 << 20];
    let read = reader.read(&mut drained).expect("the pipe drains");
    assert!(read > 0);
    assert!(writable_now(writer.as_fd(), true));
}

/// A reply filed for later is waited on as any handle is: it is not ready while the work it waits for runs elsewhere, the wait sleeps until that work wakes it, and it is read back once, naming nothing after.
#[test]
fn a_reply_to_come_wakes_the_wait_once_it_has_come() {
    let host = OsHost::with_args(vec![]);
    let (signal, signalled) = std::sync::mpsc::channel::<()>();
    let work = worked(move || {
        signalled.recv().unwrap();

        7u64
    });

    let token = host
        .later(work.erased())
        .expect_err("the work waits for its signal");
    assert!(host.handle_ready(vec![token.clone()]).is_empty());
    assert!(host.settled(token.clone(), false).unwrap().is_none());

    signal.send(()).unwrap();
    host.wait(vec![token.clone()]).unwrap();
    assert_eq!(host.handle_ready(vec![token.clone()]), [0]);

    assert_eq!(read::<Result<u64, Failure>>(&host, &token).unwrap(), 7);
    assert!(host.settled(token, false).is_err());
}

/// A reply asked for while the process may open nothing more wakes its wait all the same, and so does each after it: the pipe that wakes them is the host's from its start, so nothing the program holds by then can have it refused.
#[test]
fn a_reply_to_come_wakes_its_wait_in_a_process_that_can_open_nothing_more() {
    let host = OsHost::with_args(vec![]);
    let waited_for = || {
        let (signal, signalled) = std::sync::mpsc::channel::<()>();
        let work = worked(move || {
            signalled.recv().unwrap();

            7u64
        });
        let token = host
            .later(work.erased())
            .expect_err("the work waits for its signal");
        signal.send(()).unwrap();
        host.wait(vec![token.clone()]).expect("the wait ends");

        read::<Result<u64, Failure>>(&host, &token).unwrap()
    };
    let room = getrlimit(Resource::Nofile);
    // Every number past the three standard ones is refused.
    let full = Rlimit {
        current: Some(3),
        maximum: room.maximum,
    };

    setrlimit(Resource::Nofile, full).expect("the limit is lowered");
    assert_eq!(waited_for(), 7);
    setrlimit(Resource::Nofile, room).expect("the limit is raised again");
    assert_eq!(waited_for(), 7);
}

/// A cut of a call that only waits drops the future it waited on and is over at once, and a cut of what is over already finds nothing left to end.
#[test]
fn a_cut_of_what_only_waits_drops_its_future_and_is_over() {
    struct Held(Arc<AtomicBool>);

    impl Drop for Held {
        fn drop(&mut self) {
            self.0.store(true, Ordering::Release);
        }
    }

    let host = OsHost::with_args(vec![]);
    let dropped = Arc::new(AtomicBool::new(false));
    let held = Held(Arc::clone(&dropped));

    let token = host
        .later(
            Later::new(async move {
                let _held = held;

                future::pending::<()>().await
            })
            .erased(),
        )
        .expect_err("a reply that never comes is filed");
    assert!(!dropped.load(Ordering::Acquire));

    assert!(matches!(
        host.settled(token.clone(), true),
        Ok(Some(Ended::Cut))
    ));
    assert!(dropped.load(Ordering::Acquire));
    assert!(matches!(host.settled(token, true), Ok(Some(Ended::Cut))));
}

/// A cut of a call whose work runs on elsewhere is over once that work has ended: the call's handle is ready then and not before, and what the work came to is nobody's.
#[test]
fn a_cut_of_work_is_over_once_the_work_has_ended() {
    let host = OsHost::with_args(vec![]);
    let (signal, signalled) = std::sync::mpsc::channel::<()>();
    let work = worked(move || {
        signalled.recv().unwrap();

        7u64
    });

    let token = host
        .later(work.erased())
        .expect_err("the work waits for its signal");
    assert!(host.settled(token.clone(), true).unwrap().is_none());
    assert!(host.handle_ready(vec![token.clone()]).is_empty());

    signal.send(()).unwrap();
    host.wait(vec![token.clone()]).unwrap();
    assert_eq!(host.handle_ready(vec![token.clone()]), [0]);
    assert!(matches!(host.settled(token, false), Ok(Some(Ended::Cut))));
}

/// The standard streams are open one way each, and using one the other way is `EBADF` — the operating system's own, which is the one the hosts without one answer in its place — as it is for any descriptor opened one way: never an invented end of stream, and never a write into a terminal the program only reads.
#[test]
fn a_standard_stream_is_open_one_way() {
    let host = OsHost::with_args(vec![]);

    assert_eq!(
        host.handle_read(Handle::Stdout, 8).come(&host),
        Err(Failure::Other(ErrnoCodes::EBADF))
    );
    assert_eq!(
        host.handle_read(Handle::Stderr, 0).come(&host),
        Err(Failure::Other(ErrnoCodes::EBADF))
    );
    assert_eq!(
        host.handle_write(Handle::Stdin, Box::from(*b"x"))
            .come(&host),
        Err(Failure::Other(ErrnoCodes::EBADF))
    );
    assert_eq!(
        host.handle_write(Handle::Stdin, Box::default()).come(&host),
        Err(Failure::Other(ErrnoCodes::EBADF))
    );
}

/// A request for nothing moves nothing: a read of zero bytes answers empty bytes, never the end of a stream it did not look at, and an empty write is a success — each only after checking the handle is a stream at all.
#[test]
fn a_request_for_nothing_checks_the_handle_and_moves_nothing() {
    let host = OsHost::with_args(vec![]);
    let null = host
        .file_open(Box::from(*b"/dev/null"), Mode::Read)
        .come(&host)
        .unwrap();
    let unknown = Handle::Held(Arc::new(()));

    assert_eq!(
        host.handle_read(null.clone(), 0).come(&host),
        Ok(Some(Box::default()))
    );
    assert_eq!(host.handle_read(null.clone(), 8).come(&host), Ok(None));
    assert_eq!(
        host.handle_read(unknown.clone(), 0).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.handle_write(Handle::Stdout, Box::default())
            .come(&host),
        Ok(())
    );
    assert_eq!(
        host.handle_write(unknown, Box::default()).come(&host),
        Err(Failure::NotFound)
    );

    host.handle_close(null);
}

/// A stream opened one way answers a request of nothing the other way as it answers one of a byte, `EBADF`: a file on the disk and a device alike.
#[test]
fn a_request_for_nothing_is_held_to_the_streams_direction() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-nothing", "direction");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("held").into_os_string().into_vec();
    std::fs::write(std::ffi::OsStr::from_bytes(&path), b"x").expect("a file to open");

    for path in [path, b"/dev/null".to_vec()] {
        let reading = host
            .file_open(path.clone().into(), Mode::Read)
            .come(&host)
            .expect("the file is there");
        for bytes in [&b""[..], b"x"] {
            assert_eq!(
                host.handle_write(reading.clone(), Box::from(bytes))
                    .come(&host),
                Err(Failure::Other(ErrnoCodes::EBADF)),
                "{bytes:?}"
            );
        }
        let writing = host
            .file_open(path.into(), Mode::Write)
            .come(&host)
            .expect("the file is there");
        for count in [0, 1] {
            assert_eq!(
                host.handle_read(writing.clone(), count).come(&host),
                Err(Failure::Other(ErrnoCodes::EBADF)),
                "{count}"
            );
        }
        assert_eq!(
            host.handle_read(reading.clone(), 0).come(&host),
            Ok(Some(Box::default()))
        );
        assert_eq!(
            host.handle_write(writing.clone(), Box::default())
                .come(&host),
            Ok(())
        );
        host.handle_close(reading);
        host.handle_close(writing);
    }
}

/// One read allocates for at most its cap, however much it is asked for, and answers the prefix that fits — which the row allows, since a read may answer fewer bytes than requested.
#[test]
fn a_read_takes_at_most_its_cap() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-read", "cap");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("large");
    std::fs::write(&path, vec![b'x'; 100 * 1024]).expect("a file past the cap");

    let file = host
        .file_open(path.into_os_string().into_vec().into(), Mode::Read)
        .come(&host)
        .unwrap();
    let read = host
        .handle_read(file.clone(), u64::MAX)
        .come(&host)
        .unwrap()
        .unwrap();

    assert_eq!(read.len() as u64, READ_MAX);
    host.handle_close(file);
}

/// A watch is ready for what it asks and no other: a socket with a byte to read is ready to read and to write, and its peer, sent nothing, is ready to write and not to read.
#[test]
fn a_watch_is_ready_for_what_it_asks() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );

    // The byte is waited for first, since it may not have crossed the loopback yet.
    assert!(awaited(&host, &server, true, false));
    assert!(watched(&host, &server, false, true));
    assert!(
        !watched(&host, &client, true, false),
        "nothing was sent to the client"
    );
    assert!(watched(&host, &client, false, true));

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// A host whose run stopped where it was, with nothing cut, ends once the writes that have begun have, so a file is whole after it.
#[test]
fn a_host_ends_once_the_writes_that_have_begun_have() {
    let dir = Temporary::new("os-host", "begun-write");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("f");
    let length = 64 << 20;

    let host = OsHost::with_args(vec![]);
    let file = host
        .file_open(path.clone().into_os_string().into_vec().into(), Mode::Write)
        .come(&host)
        .expect("the file opens");
    let Answered::Later(write) = host.handle_write(file, vec![b'x'; length].into()) else {
        panic!("a write of a file is answered later");
    };
    let _under_way = host.later(write.erased());
    drop(host);

    assert_eq!(std::fs::metadata(&path).unwrap().len(), length as u64);
}

/// A socket whose close waits, for up to a minute, until its peer, the first of the two, has read what was written to it: what a test holds a file's close by, since a disk that keeps one waiting is not to be had. The peer has room for less than is written, whenever it arrives: a system that hands a connection to itself on by a thread, as macOS does, calls the writer full before the peer has been given any, and one that gives the peer more room as more comes would have all of it there, with nothing for the close to wait for.
fn lingering() -> (std::net::TcpStream, OwnedFd) {
    let listener = std::net::TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, 0)).expect("a port");
    socket2::SockRef::from(&listener)
        .set_recv_buffer_size(1 << 16)
        .expect("what it accepts has this room and no more");
    let address = listener.local_addr().expect("its address");
    let mut near = std::net::TcpStream::connect(address).expect("the peer connects");
    let (peer, _) = listener.accept().expect("its connection");

    socket2::SockRef::from(&near)
        .set_send_buffer_size(1 << 20)
        .expect("the writer has more");
    near.set_nonblocking(true).expect("its writes do not wait");
    while near.write(&[0; 1 << 16]).is_ok() {}
    near.set_nonblocking(false).expect("its close waits");
    socket2::SockRef::from(&near)
        .set_linger(Some(std::time::Duration::from_secs(60)))
        .expect("it lingers");

    (peer, near.into())
}

/// A file let go of with no close asked, as by a run a panic stopped, is closed on another thread than the one that lets go of it, and waited for with the last writes.
#[test]
fn a_file_nobody_closed_is_closed_off_the_thread_that_lets_go_of_it() {
    let long = std::time::Duration::from_secs(10);
    let (mut peer, file) = lingering();
    let host = OsHost::with_args(vec![]);
    let last_writes = host.last_writes();
    let file = mint(OsResource::File(Arc::new(DiskFile::new(
        std::fs::File::from(file),
        last_writes.counted(),
    ))));

    let (over, told) = std::sync::mpsc::channel();
    let host_over = over.clone();
    std::thread::spawn(move || {
        drop(file);
        drop(host);
        host_over.send(())
    });
    assert_eq!(told.recv_timeout(long), Ok(()), "nothing waits for a close");

    std::thread::spawn(move || {
        drop(last_writes);
        over.send(())
    });
    assert_eq!(
        told.recv_timeout(std::time::Duration::from_millis(50)),
        Err(std::sync::mpsc::RecvTimeoutError::Timeout),
        "the file is being closed"
    );
    peer.read_to_end(&mut Vec::new()).expect("the peer reads");
    assert_eq!(told.recv_timeout(long), Ok(()), "the file is closed");
}

/// A close answers once the file is closed, and not as it is handed to the thread that closes it.
#[test]
fn a_close_answers_once_the_file_is_closed() {
    let (mut peer, file) = lingering();
    let host = OsHost::with_args(vec![]);
    let file = mint(OsResource::File(Arc::new(DiskFile::new(
        std::fs::File::from(file),
        host.last_writes().counted(),
    ))));

    let Answered::Later(close) = host.handle_close(file) else {
        panic!("a close of a file is answered later");
    };
    let token = host
        .later(close.erased())
        .expect_err("the peer has read nothing");
    std::thread::sleep(std::time::Duration::from_millis(50));
    assert!(host.handle_ready(vec![token.clone()]).is_empty());

    std::thread::spawn(move || peer.read_to_end(&mut Vec::new()));
    host.wait(vec![token.clone()]).expect("the wait ends");
    read::<()>(&host, &token);
}

/// Have a scope of `host` tell of a release while the process can open nothing more, so that the thread that meets signals is refused.
fn refused_at_a_release(host: &OsHost) {
    let room = getrlimit(Resource::Nofile);
    // Every number past the three standard ones is refused.
    let full = Rlimit {
        current: Some(3),
        maximum: room.maximum,
    };

    setrlimit(Resource::Nofile, full).expect("the limit is lowered");
    assert!(std::io::pipe().is_err());
    host.releases_pending(true);
    setrlimit(Resource::Nofile, room).expect("the limit is raised again");
}

/// Hold `host`'s run to end by a signal the process sends itself.
fn asked_to_end(host: &OsHost) {
    rustix::process::kill_process(rustix::process::getpid(), rustix::process::Signal::TERM)
        .expect("the process signals itself");
    assert_eq!(host.wait(vec![]), Ok(Waited::Ending(143)));
}

/// The thread that meets signals is asked for again where the system refused it: a run whose first scope had a release while the process could open nothing more is asked to end by a signal once a later one has.
#[test]
fn a_thread_refused_at_one_release_is_had_at_a_later_one() {
    let host = OsHost::with_args(vec![]);
    refused_at_a_release(&host);

    host.releases_pending(true);
    asked_to_end(&host);
}

/// A wait asks for it again too, where a program's one scope has told of its release already.
#[test]
fn a_thread_refused_at_a_release_is_had_at_a_later_wait() {
    let host = OsHost::with_args(vec![]);
    refused_at_a_release(&host);

    // Still to come as the wait looks, since one already past ends it before it asks.
    let now = host.clock_mono().expect("the monotonic clock");
    let soon = host.clock_deadline(now.secs + 1, now.nanos);
    assert_eq!(host.wait(vec![soon]), Ok(Waited::Ready));
    asked_to_end(&host);
}

/// No reply is given to a run asked to end, though it is there already: the call is left to wait, which is where the run is told, and has its reply after.
#[test]
fn a_run_asked_to_end_waits_for_a_reply_that_is_there() {
    let host = OsHost::with_args(vec![]);
    let there = || Later::new(future::ready(7u64)).erased();
    assert!(host.later(there()).is_ok());

    let _ = host.proc_exit(0);
    let token = host.later(there()).expect_err("the call has to wait");
    host.wait(vec![token.clone()]).expect("the wait ends");
    assert_eq!(read::<u64>(&host, &token), 7);
    assert!(host.later(there()).is_ok());
}

/// A wait interrupted, or that the system had nothing to give for, is asked again until it is answered, past its deadline too, and a refusal of any other kind is the wait's own.
#[test]
fn a_wait_the_system_could_not_make_at_that_moment_is_asked_again() {
    use rustix::io::Errno;

    for deadline in [None, Some(std::time::Instant::now())] {
        let asked = |answers: &[Result<(), Errno>]| {
            let mut left = answers.iter().copied();
            let outcome = retried(deadline, |_| left.next().expect("it is answered by then"));

            (outcome, left.count())
        };

        assert_eq!(
            asked(&[
                Err(Errno::AGAIN),
                Err(Errno::INTR),
                Err(Errno::AGAIN),
                Ok(())
            ]),
            (Ok(()), 0)
        );
        assert_eq!(
            asked(&[Err(Errno::AGAIN), Err(Errno::INVAL), Ok(())]),
            (Err(Errno::INVAL), 1)
        );
    }
}

/// A write takes the whole of its message, and a file, which the disk answers, has it all once the write answers.
#[test]
fn a_write_takes_the_whole_of_its_message() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-write", "accepted");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("out");

    let file = host
        .file_open(path.clone().into_os_string().into_vec().into(), Mode::Write)
        .come(&host)
        .unwrap();

    assert_eq!(
        host.handle_write(file.clone(), vec![b'x'; 4096].into())
            .come(&host),
        Ok(())
    );
    assert_eq!(std::fs::read(&path).expect("the file written").len(), 4096);
    host.handle_close(file);
}

/// A look answers the position of each ready handle, in their order: a deadline at the clock's origin is ready and one an hour on, listed first, is not, and a handle that is neither a watch nor a deadline, which nothing would hold, is ready at once.
#[test]
fn a_look_answers_the_position_of_each_ready_handle_in_order() {
    let host = OsHost::with_args(vec![]);
    let now = host.clock_mono().unwrap();
    let (passed, later) = (
        host.clock_deadline(0, 0),
        host.clock_deadline(now.secs + 3_600, 0),
    );

    assert_eq!(
        host.handle_ready(vec![later.clone(), passed.clone(), Handle::Stderr]),
        [1, 2]
    );

    host.handle_close(passed);
    host.handle_close(later);
}

/// A deadline is one instant, the sum of its seconds and its nanoseconds: ready at once before the clock's origin and at it, and not past what the clock reads, whichever of the two carries it there.
#[test]
fn a_deadline_is_the_sum_of_its_seconds_and_its_nanoseconds() {
    const HOUR: u64 = 3_600_000_000_000;

    let host = OsHost::with_args(vec![]);

    for (secs, nanos, ready) in [
        (0, 0, true),
        (-1, 0, true),
        (-1, 999_999_999, true),
        (-1, 1_000_000_000, true),
        (i64::MIN, u64::MAX, true),
        (0, HOUR, false),
        (-1, HOUR, false),
        (i64::MAX, u64::MAX, false),
    ] {
        let deadline = host.clock_deadline(secs, nanos);

        assert_eq!(
            !host.handle_ready(vec![deadline.clone()]).is_empty(),
            ready,
            "{secs} seconds and {nanos} nanoseconds"
        );
        host.handle_close(deadline);
    }
}

/// A FIFO at a fresh path under `dir`, made by the system's own tool, which every platform the host runs on has.
fn fifo(dir: &std::path::Path) -> Vec<u8> {
    let path = dir.join("fifo");
    let made = std::process::Command::new("mkfifo")
        .arg(&path)
        .status()
        .expect("mkfifo runs");
    assert!(made.success(), "mkfifo made {}", path.display());

    path.into_os_string().into_vec()
}

/// A FIFO opened to read opens with no writer, and reads nothing, rather than its end, until a writer has opened it: a watch of it is ready once the writer's bytes are there, and its end is read once the writer has closed.
#[test]
fn a_fifo_opened_to_read_waits_for_a_writer() {
    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-fifo", "read");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = fifo(&dir);

    let reader = host
        .file_open(path.clone().into(), Mode::Read)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.handle_read(reader.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(!watched(&host, &reader, true, false));

    let mut writer = std::fs::OpenOptions::new()
        .write(true)
        .open(std::ffi::OsStr::from_bytes(&path))
        .expect("the reader holds the FIFO open");
    writer.write_all(b"ok").expect("the FIFO takes two bytes");
    assert!(awaited(&host, &reader, true, false));
    assert_eq!(
        host.handle_read(reader.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ok")))
    );

    drop(writer);
    assert!(awaited(&host, &reader, true, false));
    assert_eq!(host.handle_read(reader.clone(), 8).come(&host), Ok(None));

    host.handle_close(reader);
}

/// A FIFO opened to write with no reader is refused at once with the system's `ENXIO`, rather than waiting for a reader to open it.
#[test]
fn a_fifo_opened_to_write_with_no_reader_is_refused() {
    const ENXIO: u32 = 6;

    let host = OsHost::with_args(vec![]);
    let dir = Temporary::new("runtime-fifo", "write");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");

    assert_eq!(
        host.file_open(fifo(&dir).into(), Mode::Write).come(&host),
        Err(Failure::Other(ENXIO))
    );
}

/// A device opened by path is served as a stream: the null device reads its end at once and takes every write whole.
#[test]
fn the_null_device_reads_its_end_and_takes_every_write() {
    let host = OsHost::with_args(vec![]);
    let reader = host
        .file_open(Box::from(*b"/dev/null"), Mode::Read)
        .come(&host)
        .unwrap();
    let writer = host
        .file_open(Box::from(*b"/dev/null"), Mode::Write)
        .come(&host)
        .unwrap();

    assert_eq!(host.handle_read(reader.clone(), 8).come(&host), Ok(None));
    assert_eq!(
        host.handle_write(writer.clone(), Box::from(*b"gone"))
            .come(&host),
        Ok(())
    );

    host.handle_close(reader);
    host.handle_close(writer);
}

/// A standard stream the program closed names nothing, as a closed handle does: a read or a write answers `Closed`, and a watch of it is ready at once, with no descriptor left for a poll to watch. The streams are pipes the test hands the host, so closing output and error closes none of the test runner's own.
#[test]
fn a_closed_standard_stream_names_nothing() {
    let (input, _feed) = std::io::pipe().expect("a pipe");
    let (_output, written) = std::io::pipe().expect("a pipe");
    let (_error, errored) = std::io::pipe().expect("a pipe");
    let host = OsHost::with_streams(vec![], [input.into(), written.into(), errored.into()]);

    for stream in [Handle::Stdin, Handle::Stdout, Handle::Stderr] {
        host.handle_close(stream.clone());

        let watch = host.handle_watch(stream, true, false);
        assert_eq!(host.handle_ready(vec![watch]), [0]);
    }
    assert_eq!(
        host.handle_read(Handle::Stdin, 8).come(&host),
        Err(Failure::Closed)
    );
    for stream in [Handle::Stdout, Handle::Stderr] {
        assert_eq!(
            host.handle_write(stream, Box::from(*b"x")).come(&host),
            Err(Failure::Closed)
        );
    }
}

/// A host handed its standard streams reads and writes through them and through none of the process's own, and lets go of one the program closes or finishes: the far end of each reads what was written there, then the end, while the host still runs, and the process's descriptors 0 to 2 are the files they were.
#[test]
fn a_host_handed_its_standard_streams_moves_bytes_through_them_alone() {
    let identity = |fd| {
        rustix::fs::fstat(fd)
            .map(|stat| (stat.st_dev, stat.st_ino))
            .expect("the process's descriptor is open")
    };
    let before = [stdin(), stdout(), stderr()].map(identity);
    let (input, mut feed) = std::io::pipe().expect("a pipe");
    let (mut output, written) = std::io::pipe().expect("a pipe");
    let (mut error, errored) = std::io::pipe().expect("a pipe");
    let host = OsHost::with_streams(vec![], [input.into(), written.into(), errored.into()]);

    feed.write_all(b"in").expect("the pipe takes the input");
    assert_eq!(
        host.handle_read(Handle::Stdin, 8).come(&host),
        Ok(Some(Box::from(*b"in")))
    );
    assert_eq!(
        host.handle_write(Handle::Stdout, Box::from(*b"out"))
            .come(&host),
        Ok(())
    );
    assert_eq!(
        host.handle_write(Handle::Stderr, Box::from(*b"err"))
            .come(&host),
        Ok(())
    );
    host.handle_close(Handle::Stdout);

    let mut out = Vec::new();
    output.read_to_end(&mut out).expect("the output ends");
    assert_eq!(out, b"out");
    assert_eq!(host.handle_finish(Handle::Stderr).come(&host), Ok(()));
    let mut err = Vec::new();
    error.read_to_end(&mut err).expect("the error ends");
    assert_eq!(err, b"err");
    assert_eq!([stdin(), stdout(), stderr()].map(identity), before);
    drop(host);
}

/// Standard input that is a regular file is an open file to the host, whose reads wait for its disk off the thread, and is read at the place it shares with whoever handed it over, who goes on where the program stopped. A pipe is none.
#[test]
fn a_standard_input_that_is_a_file_is_read_at_the_place_it_shares() {
    let dir = Temporary::new("os-host", "file-input");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    std::fs::write(dir.join("f"), "some text").expect("a file to read");
    let mut handed = std::fs::File::open(dir.join("f")).expect("the file opens");
    let over = |input: OwnedFd| {
        let null = || OwnedFd::from(std::fs::File::open("/dev/null").expect("the null device"));

        OsHost::with_streams(vec![], [input, null(), null()])
    };

    let host = over(handed.try_clone().expect("a descriptor of it").into());
    assert!(host.standard_file(0).unwrap().is_some());
    assert_eq!(
        host.handle_read(Handle::Stdin, 4).come(&host),
        Ok(Some(Box::from(*b"some")))
    );
    let mut rest = String::new();
    handed.read_to_string(&mut rest).expect("the rest is read");
    assert_eq!(rest, " text");
    assert_eq!(host.handle_read(Handle::Stdin, 4).come(&host), Ok(None));
    host.handle_close(Handle::Stdin);
    assert_eq!(
        host.handle_read(Handle::Stdin, 4).come(&host),
        Err(Failure::Closed)
    );

    let (input, _feed) = std::io::pipe().expect("a pipe");
    assert!(over(input.into()).standard_file(0).unwrap().is_none());
}

/// A file at a fresh path of the test called `name`, and a host whose standard output and standard error are both it, as `program > file 2>&1` hands them.
fn printing_to_a_file(name: &str) -> (Temporary, std::path::PathBuf, OsHost) {
    let dir = Temporary::new("os-host", name);
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("f");
    let file = std::fs::File::create(&path).expect("the file is made");
    let null = std::fs::File::open("/dev/null").expect("the null device");
    let errors = file.try_clone().expect("a descriptor of it");

    (
        dir,
        path,
        OsHost::with_streams(vec![], [null.into(), file.into(), errors.into()]),
    )
}

/// What is printed to a file is written off the thread, in the order it was asked, whichever of the two streams it was printed on and whichever reply is waited for first. A finish stands behind it, and closes the one stream alone.
#[test]
fn an_output_that_is_a_file_is_written_off_the_thread_in_the_order_asked() {
    let (_dir, path, host) = printing_to_a_file("file-output");
    let long = "x".repeat(16 << 20);
    let asked = [
        (Handle::Stdout, long.as_str()),
        (Handle::Stderr, "two "),
        (Handle::Stdout, "three"),
    ]
    .map(|(stream, text)| host.handle_write(stream, Box::from(text.as_bytes())));
    assert!(
        asked
            .iter()
            .all(|reply| matches!(reply, Answered::Later(_)))
    );
    let finished = host.handle_finish(Handle::Stdout);

    assert_eq!(finished.come(&host), Ok(()));
    for reply in asked.into_iter().rev() {
        assert_eq!(reply.come(&host), Ok(()));
    }
    let write = |stream| host.handle_write(stream, Box::from(*b"!")).come(&host);
    assert_eq!(write(Handle::Stdout), Err(Failure::Closed));
    assert_eq!(write(Handle::Stderr), Ok(()));
    assert!(std::fs::read(&path).unwrap() == [long.as_bytes(), b"two three!"].concat());
}

/// What was printed to a file as a run stopped is there once its host has ended, though nobody read a reply.
#[test]
fn a_host_ends_once_what_was_printed_to_a_file_is_there() {
    let (_dir, path, host) = printing_to_a_file("file-output-left");
    let long = vec![b'x'; 16 << 20];

    drop(host.handle_write(Handle::Stdout, long.clone().into()));
    drop(host.handle_write(Handle::Stderr, Box::from(*b"why")));
    drop(host);

    assert!(std::fs::read(&path).unwrap() == [long.as_slice(), b"why"].concat());
}

/// What is said of a run on standard error, where that is a file, is said behind all that the run printed to it.
#[test]
fn what_is_said_of_a_run_stands_behind_what_it_printed() {
    const LENGTH: usize = 16 << 20;
    let (_dir, path, host) = printing_to_a_file("file-output-said");
    let last_writes = host.last_writes();

    drop(host.handle_write(Handle::Stdout, vec![b'x'; LENGTH].into()));
    drop(host);
    last_writes.errors_written();

    assert_eq!(std::fs::metadata(&path).unwrap().len(), LENGTH as u64);
}

/// A print a file will not take is told at the print, by the system's own word.
#[test]
fn a_print_a_file_refuses_is_told_at_the_print() {
    let (_dir, path, host) = printing_to_a_file("file-output-refused");
    drop(host);
    let read = || OwnedFd::from(std::fs::File::open(&path).expect("the file opens to be read"));
    let host = OsHost::with_streams(vec![], [read(), read(), read()]);

    assert_eq!(
        host.handle_write(Handle::Stdout, Box::from(*b"lost"))
            .come(&host),
        Err(bad_descriptor())
    );
}

/// This test's own binary run again, for the half of the test called `name` that `half` names, which must be the process's alone.
fn again(name: &str, half: &str, value: &std::ffi::OsStr) -> std::process::Command {
    let mut command = std::process::Command::new(env::current_exe().unwrap());
    command
        .args([
            "--exact",
            &format!("os_host::stream_tests::{name}"),
            "--nocapture",
        ])
        .env(half, value)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null());

    command
}

/// What the child half of [`a_standard_error_that_is_a_file_is_finished_as_any_other`] runs under.
const FINISHED_FILE: &str = "CURIOS_TEST_FINISHED_FILE";

/// The process's own standard error, where it is a file, is finished with the null device in its place, so nothing opened after is written through its number.
#[test]
fn a_standard_error_that_is_a_file_is_finished_as_any_other() {
    if env::var_os(FINISHED_FILE).is_some() {
        let host = OsHost::with_args(vec![]);
        let write = || {
            host.handle_write(Handle::Stderr, Box::from(*b"one"))
                .come(&host)
        };
        assert_eq!(write(), Ok(()));
        assert_eq!(kind(stderr()), Some(rustix::fs::FileType::RegularFile));
        assert_eq!(host.handle_finish(Handle::Stderr).come(&host), Ok(()));
        assert_eq!(kind(stderr()), Some(rustix::fs::FileType::CharacterDevice));
        assert_eq!(write(), Err(Failure::Closed));

        return;
    }

    let dir = Temporary::new("os-host", "finished-file");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("f");
    let status = again(
        "a_standard_error_that_is_a_file_is_finished_as_any_other",
        FINISHED_FILE,
        "1".as_ref(),
    )
    .stderr(std::fs::File::create(&path).expect("the file is made"))
    .status()
    .expect("the test runs again as a child");

    assert_eq!(std::fs::read_to_string(&path).unwrap(), "one");
    assert!(status.success());
}

/// What the child half of [`a_signal_that_ends_a_run_waits_for_what_it_printed_to_a_file`] runs under, holding the file's path.
const ENDED_PRINTING: &str = "CURIOS_TEST_ENDED_PRINTING";

/// A signal that asked a run to end, and ends the process as the run's last release has run, stops no print to a file that is under way or stands behind one.
#[test]
fn a_signal_that_ends_a_run_waits_for_what_it_printed_to_a_file() {
    const LENGTH: usize = 32 << 20;
    if let Some(path) = env::var_os(ENDED_PRINTING) {
        let null = || OwnedFd::from(std::fs::File::open("/dev/null").expect("the null device"));
        let output = std::fs::File::create(path).expect("the file is made");
        let host = OsHost::with_streams(vec![], [null(), output.into(), null()]);
        host.releases_pending(true);
        rustix::process::kill_process(rustix::process::getpid(), rustix::process::Signal::TERM)
            .expect("the process signals itself");
        while !host.releases.ending() {
            std::thread::yield_now();
        }

        for _ in 0..2 {
            drop(host.handle_write(Handle::Stdout, vec![b'x'; LENGTH].into()));
        }
        host.releases_pending(false);
        panic!("the signal ends the process");
    }

    let dir = Temporary::new("os-host", "ended-printing");
    std::fs::create_dir(&dir).expect("a fresh temporary directory");
    let path = dir.join("f");
    let status = again(
        "a_signal_that_ends_a_run_waits_for_what_it_printed_to_a_file",
        ENDED_PRINTING,
        path.as_os_str(),
    )
    .status()
    .expect("the test runs again as a child");

    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&status),
        Some(SIGTERM)
    );
    assert_eq!(std::fs::metadata(&path).unwrap().len(), 2 * LENGTH as u64);
}

/// What the child half of [`a_standard_output_the_system_will_not_let_go_of_is_not_finished`] runs under, named by the variable its parent sets.
const FINISHED_OUTPUT: &str = "CURIOS_TEST_FINISHED_OUTPUT";

/// A finish of a standard output in a process that can open nothing more answers why, and the stream is as it was: written again, and finished once the process can open again, its reader then reading the end while the process still runs. A finish ends the process's own stream, and the limit is the process's, so the child is this test's own binary run again, and it ends when its input does.
#[test]
fn a_standard_output_the_system_will_not_let_go_of_is_not_finished() {
    if env::var_os(FINISHED_OUTPUT).is_some() {
        let host = OsHost::with_args(vec![]);
        let write = |text: &[u8]| {
            host.handle_write(Handle::Stderr, Box::from(text))
                .come(&host)
        };
        let room = getrlimit(Resource::Nofile);
        // Every number past the three standard ones is refused.
        let full = Rlimit {
            current: Some(3),
            maximum: room.maximum,
        };
        assert_eq!(write(b"one"), Ok(()));

        setrlimit(Resource::Nofile, full).expect("the limit is lowered");
        assert_eq!(
            host.handle_finish(Handle::Stderr).come(&host),
            Err(Failure::TooManyFiles)
        );
        assert_eq!(write(b"two"), Ok(()));

        setrlimit(Resource::Nofile, room).expect("the limit is raised again");
        assert_eq!(host.handle_finish(Handle::Stderr).come(&host), Ok(()));
        assert_eq!(write(b"lost"), Err(Failure::Closed));
        assert_eq!(
            host.handle_finish(Handle::Stderr).come(&host),
            Err(Failure::Closed)
        );
        std::io::stdin()
            .read_to_end(&mut Vec::new())
            .expect("the input ends");

        return;
    }

    let mut child = std::process::Command::new(env::current_exe().unwrap())
        .args([
            "--exact",
            "os_host::stream_tests::a_standard_output_the_system_will_not_let_go_of_is_not_finished",
            "--nocapture",
        ])
        .env(FINISHED_OUTPUT, "1")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("the test runs again as a child");
    let mut output = child.stderr.take().expect("the child's error is piped");
    let (told, heard) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut written = Vec::new();
        output.read_to_end(&mut written).expect("the output ends");
        told.send(written)
    });
    let written = heard.recv_timeout(std::time::Duration::from_secs(10));
    drop(child.stdin.take());
    let status = child.wait().expect("the child is waited on");

    let written = written.expect("the output ends before the process does");
    assert_eq!(String::from_utf8_lossy(&written), "onetwo");
    assert!(status.success());
}

/// A closed handle is the same reference with nothing behind it: every row that would reach its resource answers `Closed`, a watch of it is ready at once, so its waiter learns why, and closing it again is nothing.
#[test]
fn a_closed_handle_names_nothing() {
    let host = OsHost::with_args(vec![]);
    let null = host
        .file_open(Box::from(*b"/dev/null"), Mode::ReadWrite)
        .come(&host)
        .unwrap();
    assert_eq!(
        host.handle_write(null.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );

    for _ in 0..2 {
        host.handle_close(null.clone());

        assert_eq!(
            host.handle_read(null.clone(), 8).come(&host),
            Err(Failure::Closed)
        );
        assert_eq!(
            host.handle_write(null.clone(), Box::from(*b"x"))
                .come(&host),
            Err(Failure::Closed)
        );
        assert_eq!(host.handle_flush(null.clone()), Err(Failure::Closed));
        assert!(watched(&host, &null, true, false));
    }
}

/// Two watches of one descriptor, polled as one entry, are each ready for what it asked alone: a socket with room to write and nothing to read is ready to write and not to read, in either order.
#[test]
fn each_watch_of_one_descriptor_is_ready_for_what_it_asked() {
    let (near, _far) = std::os::unix::net::UnixStream::pair().expect("a pair of sockets");
    let watch = |asked| Watched {
        fd: near.as_fd(),
        asked,
        fifo: false,
    };
    let now = Some(std::time::Instant::now());

    assert_eq!(
        ready(&[watch(PollFlags::IN), watch(PollFlags::OUT)], now),
        Ok(vec![1])
    );
    assert_eq!(
        ready(
            &[
                watch(PollFlags::OUT),
                watch(PollFlags::IN),
                watch(PollFlags::OUT)
            ],
            now
        ),
        Ok(vec![0, 2])
    );
}

/// One descriptor asked of alone is as ready as it is in a list of one, by `poll` and by `select`, to read and to write, empty, filled and hung up, on either side of what a set holds without a list.
#[test]
fn a_descriptor_is_ready_alone_as_it_is_in_a_list() {
    // Room for a descriptor past the sets on the stack, whatever the process was given.
    let mut limit = rustix::process::getrlimit(rustix::process::Resource::Nofile);
    limit.current = Some(limit.maximum.map_or(4096, |maximum| maximum.min(4096)));
    rustix::process::setrlimit(rustix::process::Resource::Nofile, limit)
        .expect("a process may raise its own limit");

    for least in [3, 2048] {
        let (reader, writer) = std::io::pipe().expect("a pipe");
        let (near, mut far) = std::os::unix::net::UnixStream::pair().expect("a pair of sockets");
        let null = std::fs::File::open("/dev/null").expect("the null device");
        let raised = |fd: BorrowedFd<'_>| {
            rustix::io::fcntl_dupfd_cloexec(fd, least).expect("a descriptor from there up")
        };
        let descriptors = [
            (raised(reader.as_fd()), true),
            (raised(writer.as_fd()), true),
            (raised(near.as_fd()), false),
            (raised(null.as_fd()), false),
        ];
        let agree = |expected: [[Option<bool>; 2]; 4], when: &str| {
            for ((fd, fifo), expected) in descriptors.iter().zip(expected) {
                assert!(fd.as_raw_fd() >= least);
                for (asked, expected) in [PollFlags::IN, PollFlags::OUT].into_iter().zip(expected) {
                    let watched = [Watched {
                        fd: fd.as_fd(),
                        asked,
                        fifo: *fifo,
                    }];
                    let now = Some(std::time::Instant::now());
                    let said = format!("{when}, {asked:?} of {}", fd.as_raw_fd());

                    let alone = ready_alone(&watched[0]);
                    assert_eq!(
                        ready(&watched, now).map(|at| !at.is_empty()),
                        alone,
                        "{said}"
                    );
                    assert_eq!(
                        selected(&watched, now).map(|at| !at.is_empty()),
                        alone,
                        "{said}"
                    );
                    if let Some(expected) = expected {
                        assert_eq!(alone, Ok(expected), "{said}");
                    }
                }
            }
        };

        // The pipe's reader, its writer, a socket and the null device, each asked to read and to write. Whether a pipe's reader is ready to write is the system's to say: Linux's no, and macOS's `select` asks it of the pipe's other end.
        agree(
            [
                [Some(false), None],
                [Some(false), Some(true)],
                [Some(false), Some(true)],
                [Some(true), Some(true)],
            ],
            "empty",
        );
        (&writer).write_all(b"x").expect("the pipe takes a byte");
        far.write_all(b"x").expect("the socket takes a byte");
        agree(
            [
                [Some(true), None],
                [Some(false), Some(true)],
                [Some(true), Some(true)],
                [Some(true), Some(true)],
            ],
            "filled",
        );
    }
}

/// A descriptor that takes nothing of a nonempty write and reports nothing is `WroteNothing`, and what it was handed stays held: never a success its writer would offer the same bytes again after.
#[test]
fn a_write_the_descriptor_takes_nothing_of_is_wrote_nothing() {
    let mut held = VecDeque::from(b"x".to_vec());
    assert_eq!(drained(&mut held, |_| Ok(0)), Err(Failure::WroteNothing));
    assert_eq!(held, [b'x']);

    let mut held = VecDeque::from(b"x".to_vec());
    assert_eq!(drained(&mut held, |front| Ok(front.len())), Ok(()));
    assert!(held.is_empty());
}
