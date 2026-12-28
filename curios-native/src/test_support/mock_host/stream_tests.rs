//! Scripted streams: a chunked endpoint and standard input handing the wait back between chunks, a peer's end, and a read and a write within what was asked.

use {
    super::{test_support::*, *},
    curios_abi::HostOps,
};

#[test]
fn a_chunked_endpoint_serves_one_chunk_then_would_blocks_until_watched() {
    let (host, _io) = MockHost::builder()
        .net_chunks([("example.com:80", vec!["ab", "cd"])])
        .build();

    let handle = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(handle.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );

    // The first chunk is due from the start; spending it disarms the stream.
    assert_eq!(
        host.handle_read(handle.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ab")))
    );
    assert_eq!(
        host.handle_read(handle.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );

    // A look at a watch arms the next chunk and finds the handle readable, and only then does the read serve it.
    assert!(watched(&host, &handle, true, false));
    assert_eq!(
        host.handle_read(handle.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"cd")))
    );

    // Past the last chunk the stream is at its end, which a watch still finds readable.
    assert_eq!(host.handle_read(handle.clone(), 8).come(&host), Ok(None));
    assert!(watched(&host, &handle, true, false));
}

/// `reply`, of a file, filed with `host` as a call that waits for it files it.
fn under_way<R: Send + 'static>(host: &MockHost, reply: Answered<R>) -> Handle {
    let Answered::Later(reply) = reply else {
        panic!("a file answers later");
    };

    host.later(reply.erased())
        .expect_err("the reply is still to come")
}

/// What is asked of one open file is done in the order it is asked, as the native host does it: a write behind a read is made where the read left the file, the read behind that write goes on past it, and a close behind them all leaves each its reply.
#[test]
fn what_is_asked_of_one_file_is_done_in_the_order_it_is_asked() {
    let (host, io) = MockHost::builder().files([("f", "some text")]).build();
    let file = host
        .file_open(Box::from(*b"f"), Mode::ReadWrite)
        .come(&host)
        .unwrap();

    let first = under_way(&host, host.handle_read(file.clone(), 4));
    let write = under_way(&host, host.handle_write(file.clone(), Box::from(*b"XX")));
    let rest = under_way(&host, host.handle_read(file.clone(), 8));
    let close = under_way(&host, host.handle_close(file));
    assert_eq!(io.file(b"f").as_deref(), Some(b"some text".as_slice()));

    let read_whole = |token: Handle| {
        host.wait(vec![token.clone()]).expect("the wait ends");
        read::<Result<Option<Box<[u8]>>, Failure>>(&host, &token)
    };
    assert_eq!(read_whole(first), Ok(Some(Box::from(*b"some"))));
    host.wait(vec![write.clone()]).expect("the wait ends");
    assert_eq!(read::<Result<(), Failure>>(&host, &write), Ok(()));
    assert_eq!(read_whole(rest), Ok(Some(Box::from(*b"ext"))));
    host.wait(vec![close.clone()]).expect("the wait ends");
    read::<()>(&host, &close);
    assert_eq!(io.file(b"f").as_deref(), Some(b"someXXext".as_slice()));
}

/// A write is over with its file once it is written, and one the file is not open for once it is refused, in its turn: what was asked behind it goes on though nobody has read its reply, as on the native host.
#[test]
fn a_write_whose_reply_nobody_has_read_holds_up_nothing_behind_it() {
    let (host, io) = MockHost::builder().files([("f", "some text")]).build();
    for (mode, wrote, left, held) in [
        (Mode::ReadWrite, Ok(()), b"me text".as_slice(), b"XXme text"),
        (
            Mode::Read,
            Err(Failure::Other(ErrnoCodes::EBADF)),
            b"XXme tex".as_slice(),
            b"XXme text",
        ),
    ] {
        let file = host.file_open(Box::from(*b"f"), mode).come(&host).unwrap();
        let write = under_way(&host, host.handle_write(file.clone(), Box::from(*b"XX")));
        let behind = under_way(&host, host.handle_read(file, 8));

        host.wait(vec![behind.clone()]).expect("the wait ends");
        assert_eq!(
            read::<Result<Option<Box<[u8]>>, Failure>>(&host, &behind),
            Ok(Some(Box::from(left)))
        );
        assert_eq!(read::<Result<(), Failure>>(&host, &write), wrote);
        assert_eq!(io.file(b"f").as_deref(), Some(held.as_slice()));
    }
}

/// A cut of a read under way is over once the read is, a look later, and one of a read still behind it at once, as on the native host; and neither took anything.
#[test]
fn a_cut_of_a_read_waits_for_it_only_where_it_is_under_way() {
    let (host, _io) = MockHost::builder().files([("f", "some text")]).build();
    let file = host
        .file_open(Box::from(*b"f"), Mode::Read)
        .come(&host)
        .unwrap();
    let [first, behind] = [(), ()].map(|()| under_way(&host, host.handle_read(file.clone(), 4)));

    assert!(matches!(host.settled(behind, true), Ok(Some(Ended::Cut))));
    assert!(matches!(host.settled(first.clone(), true), Ok(None)));
    assert!(matches!(host.settled(first, true), Ok(Some(Ended::Cut))));
    assert_eq!(
        host.handle_read(file, 4).come(&host),
        Ok(Some(Box::from(*b"some")))
    );
}

#[test]
fn a_pending_connect_settles_through_a_watch_and_finish_connect() {
    let (host, _io) = MockHost::builder()
        .net([("example.com:80", "pong")])
        .connect_pending()
        .build();

    // A scripted endpoint: pending, then writable, then connected and serving.
    let handle = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(handle.clone(), Box::from(*b"example.com:80")),
        Err(Failure::WouldBlock)
    );
    assert_eq!(
        host.socket_finish_connect(handle.clone()),
        Err(Failure::WouldBlock)
    );
    assert!(watched(&host, &handle, false, true));
    assert_eq!(host.socket_finish_connect(handle.clone()), Ok(()));
    assert_eq!(
        host.handle_read(handle, 8).come(&host),
        Ok(Some(Box::from(*b"pong")))
    );

    // An unscripted endpoint: the refusal is deferred to the settle, and the handle is gone afterwards.
    let stray = host.socket_open(Box::from(*b"nowhere:1")).unwrap();
    assert_eq!(
        host.socket_connect(stray.clone(), Box::from(*b"nowhere:1")),
        Err(Failure::WouldBlock)
    );
    assert!(watched(&host, &stray, false, true));
    assert_eq!(
        host.socket_finish_connect(stray.clone()),
        Err(Failure::ConnectionRefused)
    );
    assert_eq!(host.handle_read(stray, 8).come(&host), Err(Failure::Closed));
}

#[test]
fn a_chunked_endpoint_ends_readable() {
    let (host, _io) = MockHost::builder().net([("example.com:80", "")]).build();
    let handle = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(handle.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );

    // A stream at its end reads as its end, and a watch still finds it readable, as an OS reports a closed peer.
    assert_eq!(host.handle_read(handle.clone(), 8).come(&host), Ok(None));
    assert!(watched(&host, &handle, true, false));
}

#[test]
fn scripted_stdin_serves_one_chunk_then_would_blocks_until_watched() {
    let (host, _io) = MockHost::builder()
        .stdin_chunks(vec![b"\x1b[A".as_slice(), b"q".as_slice()])
        .build();

    // The first chunk is due from the start, and it is the bytes the script wrote — no terminator was added to a key.
    assert_eq!(
        host.handle_read(Handle::Stdin, 8).come(&host),
        Ok(Some(Box::from(*b"\x1b[A")))
    );
    assert_eq!(
        host.handle_read(Handle::Stdin, 8).come(&host),
        Err(Failure::WouldBlock)
    );

    // A look at a watch arms the next chunk and finds standard input readable, and only then does the read serve it: the wait-and-resume path a keystroke arriving later takes.
    assert!(watched(&host, &Handle::Stdin, true, false));
    assert_eq!(
        host.handle_read(Handle::Stdin, 8).come(&host),
        Ok(Some(Box::from(*b"q")))
    );

    // Past the last chunk the script is spent, which is end-of-input.
    assert_eq!(host.handle_read(Handle::Stdin, 8).come(&host), Ok(None));
}

/// What a pause held back has come once a wait has ended it, whatever the wait was on: a read is served with no watch before it, as a terminal serves what was typed while its program slept. Behind a second pause it has not come yet.
#[test]
fn what_a_pause_held_back_is_there_after_a_wait_on_a_deadline_alone() {
    for (pauses, read) in [
        (1, Ok(Some(Box::from(*b"q")))),
        (2, Err(Failure::WouldBlock)),
    ] {
        let mut builder = MockHost::builder().stdin_chunks(vec![b"a".as_slice()]);
        for _ in 0..pauses {
            builder = builder.stdin_pause();
        }
        let (host, _io) = builder.stdin_chunks(vec![b"q".as_slice()]).build();
        assert_eq!(
            host.handle_read(Handle::Stdin, 8).come(&host),
            Ok(Some(Box::from(*b"a")))
        );

        // A watch meets the pause, and the deadline that passes in it ends nothing by itself.
        assert!(!watched(&host, &Handle::Stdin, true, false));
        let passed = host.clock_deadline(1, 0);
        assert_eq!(host.wait(vec![passed]), Ok(Waited::Ready));
        assert_eq!(
            host.handle_read(Handle::Stdin, 8).come(&host),
            Err(Failure::WouldBlock)
        );

        // The wait after it does, though it watches for no input.
        let ahead = host.clock_deadline(2, 0);
        assert_eq!(host.wait(vec![ahead]), Ok(Waited::Ready));
        assert_eq!(host.handle_read(Handle::Stdin, 8).come(&host), read);
    }
}

#[test]
fn scripted_stdin_lines_are_one_chunk_that_never_waits() {
    let (host, _io) = MockHost::builder().stdin_lines(["one", "two"]).build();

    // Lines are one armed chunk, so a reader crosses from one to the next without a wait between them.
    assert_eq!(
        host.handle_read(Handle::Stdin, 4).come(&host),
        Ok(Some(Box::from(*b"one\n")))
    );
    assert_eq!(
        host.handle_read(Handle::Stdin, 4).come(&host),
        Ok(Some(Box::from(*b"two\n")))
    );
    assert_eq!(host.handle_read(Handle::Stdin, 4).come(&host), Ok(None));
}

#[test]
fn stderr_is_readable_apart_from_the_concatenation_of_both_streams() {
    let (host, io) = MockHost::builder().build();

    for (stream, bytes) in [
        (Handle::Stdout, b"out ".as_slice()),
        (Handle::Stderr, b"err "),
        (Handle::Stdout, b"more"),
    ] {
        assert!(
            host.handle_write(stream, bytes.to_vec().into())
                .come(&host)
                .is_ok()
        );
    }

    assert_eq!(io.output(), b"out err more");
    assert_eq!(io.errors(), b"err ");
}

/// A stream used in the direction it is not open for is `EBADF`, as the native host answers: a standard stream, a file opened the other way, a child's pipe read from its writing end. Anything that is not a stream is `NotFound`.
#[test]
fn a_stream_is_open_the_ways_its_host_opened_it() {
    const EBADF: Result<(), Failure> = Err(Failure::Other(9));

    let (host, _io) = MockHost::builder().files([("r", "text")]).build();
    let reading = host
        .file_open(Box::from(*b"r"), Mode::Read)
        .come(&host)
        .unwrap();
    let writing = host
        .file_open(Box::from(*b"w"), Mode::Write)
        .come(&host)
        .unwrap();

    assert_eq!(
        host.handle_read(Handle::Stdout, 8).come(&host).map(|_| ()),
        EBADF
    );
    assert_eq!(
        host.handle_write(Handle::Stdin, Box::from(*b"x"))
            .come(&host)
            .map(|_| ()),
        EBADF
    );
    assert_eq!(
        host.handle_write(reading.clone(), Box::from(*b"x"))
            .come(&host)
            .map(|_| ()),
        EBADF
    );
    assert_eq!(
        host.handle_read(writing.clone(), 8).come(&host).map(|_| ()),
        EBADF
    );
    assert_eq!(
        host.handle_read(reading, 2).come(&host),
        Ok(Some(Box::from(*b"te")))
    );
    assert_eq!(
        host.handle_write(writing, Box::from(*b"x")).come(&host),
        Ok(())
    );
}

/// A request for nothing checks the handle and moves nothing: a zero read of a spent stream is empty bytes rather than its end, and an empty write is a success.
#[test]
fn a_request_for_nothing_moves_nothing() {
    let (host, _io) = MockHost::builder().build();

    assert_eq!(
        host.handle_read(Handle::Stdin, 0).come(&host),
        Ok(Some(Box::default()))
    );
    assert_eq!(host.handle_read(Handle::Stdin, 8).come(&host), Ok(None));
    assert_eq!(
        host.handle_write(Handle::Stdout, Box::default())
            .come(&host),
        Ok(())
    );
    assert_eq!(
        host.handle_read(Handle::Held(Arc::new(())), 0).come(&host),
        Err(Failure::NotFound)
    );
}

/// A scripted flush waits as a TLS stream's does while its records wait for the socket, then drains, and a write says which it met: `WouldBlock` while a flush still waits, having taken its bytes, and `Ok` once none does. The standard streams hold nothing, and an unknown handle is `NotFound`.
#[test]
fn a_scripted_flush_waits_then_drains() {
    let (host, _io) = MockHost::builder()
        .net([("example.com:80", "")])
        .pending_flushes(2)
        .build();
    let socket = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(socket.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );

    assert_eq!(host.handle_flush(Handle::Stdout), Ok(()));
    assert_eq!(
        host.handle_write(socket.clone(), Box::from(*b"held"))
            .come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(host.handle_flush(socket.clone()), Err(Failure::WouldBlock));
    assert_eq!(host.handle_flush(socket.clone()), Err(Failure::WouldBlock));
    assert_eq!(host.handle_flush(socket.clone()), Ok(()));
    assert_eq!(
        host.handle_write(socket, Box::from(*b"taken")).come(&host),
        Ok(())
    );
    assert_eq!(
        host.handle_flush(Handle::Held(Arc::new(()))),
        Err(Failure::NotFound)
    );
}

/// A scripted finish waits as a TLS stream's does while its closure alert waits for the socket, then ends the sending half, which is recorded; standard input and an unknown handle have none to end.
#[test]
fn a_scripted_finish_waits_then_ends_the_sending_half() {
    let (host, io) = MockHost::builder()
        .net([("example.com:80", "")])
        .pending_finishes(1)
        .build();
    let socket = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(socket.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );

    assert_eq!(
        host.handle_finish(Handle::Stdin).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.handle_finish(Handle::Held(Arc::new(()))).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.handle_finish(socket.clone()).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(io.socket_events().is_empty());
    assert_eq!(host.handle_finish(socket.clone()).come(&host), Ok(()));
    host.handle_close(socket);
    assert_eq!(
        io.socket_events(),
        [SocketEvent::Finished, SocketEvent::Closed]
    );
}

/// A peer scripted to wait keeps its sending half open past its chunks: a read answers `WouldBlock`, a watch finds nothing to read, and a wait on it is refused, where a native one would sleep without end. Once this side finishes, the peer has closed, and the events say in what order it all happened.
#[test]
fn a_waiting_peer_closes_once_this_side_has_finished() {
    let (host, io) = MockHost::builder().inbound_waiting([vec!["ping"]]).build();
    let listener = host.socket_listen(Box::from(*b"0.0.0.0:8080")).unwrap();
    let conn = host.socket_accept(listener).unwrap();
    let reading = || watched(&host, &conn, true, false);

    assert_eq!(
        host.handle_read(conn.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ping")))
    );
    assert_eq!(
        host.handle_read(conn.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(!reading());
    let watch = host.handle_watch(conn.clone(), true, false);
    assert!(host.wait(vec![watch.clone()]).is_err());
    host.handle_close(watch);

    assert_eq!(
        host.handle_write(conn.clone(), Box::from(*b"pong"))
            .come(&host),
        Ok(())
    );
    assert_eq!(host.handle_finish(conn.clone()).come(&host), Ok(()));
    assert!(reading());
    assert_eq!(host.handle_read(conn.clone(), 8).come(&host), Ok(None));
    host.handle_close(conn);

    assert_eq!(
        io.socket_events(),
        [
            SocketEvent::Wrote(4),
            SocketEvent::Finished,
            SocketEvent::Ended,
            SocketEvent::Closed,
        ]
    );
}

/// A peer scripted to stay open keeps its sending half open whatever this side does: once this side has finished, a read still answers `WouldBlock` and a watch still finds nothing to read.
#[test]
fn an_open_peer_stays_open_once_this_side_has_finished() {
    let (host, io) = MockHost::builder().inbound_open([vec!["ping"]]).build();
    let listener = host.socket_listen(Box::from(*b"0.0.0.0:8080")).unwrap();
    let conn = host.socket_accept(listener).unwrap();

    assert_eq!(
        host.handle_read(conn.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ping")))
    );
    assert_eq!(host.handle_finish(conn.clone()).come(&host), Ok(()));
    assert_eq!(
        host.handle_read(conn.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(!watched(&host, &conn, true, false));
    host.handle_close(conn);

    assert_eq!(
        io.socket_events(),
        [SocketEvent::Finished, SocketEvent::Closed]
    );
}

/// A peer scripted to reset answers `ConnectionReset` to the read after its chunks, where one that closed answers the end of the stream.
#[test]
fn a_resetting_peer_answers_a_reset_after_its_chunks() {
    let (host, _io) = MockHost::builder()
        .net_reset([("example.com:80", vec!["par"])])
        .build();
    let socket = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(socket.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );

    assert_eq!(
        host.handle_read(socket.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"par")))
    );
    assert_eq!(
        host.handle_read(socket, 8).come(&host),
        Err(Failure::ConnectionReset)
    );
}

/// A peer scripted to have stopped reading refuses every write with a broken pipe, and what it sent before is still read to its end.
#[test]
fn a_deaf_peer_refuses_a_write_and_is_still_read() {
    let (host, _io) = MockHost::builder()
        .net_deaf([("example.com:80", vec!["early"])])
        .build();
    let socket = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(socket.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );

    assert_eq!(
        host.handle_write(socket.clone(), Box::from(*b"request"))
            .come(&host),
        Err(Failure::BrokenPipe)
    );
    assert_eq!(
        host.handle_read(socket.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"early")))
    );
    assert_eq!(host.handle_read(socket, 8).come(&host), Ok(None));
}

/// A read answers no more than it was asked for, and leaves the rest for the next.
#[test]
fn a_read_answers_no_more_than_it_was_asked() {
    let (host, _io) = MockHost::builder().stdin_lines(["hello"]).build();

    assert_eq!(
        host.handle_read(Handle::Stdin, 2).come(&host),
        Ok(Some(Box::from(*b"he")))
    );
    assert!(
        host.handle_read(Handle::Stdin, 8)
            .come(&host)
            .unwrap()
            .is_some_and(|rest| rest.starts_with(b"llo"))
    );
}

/// A write takes the whole of its message, which the scripted stream hands on as it takes it.
#[test]
fn a_write_takes_the_whole_of_its_message() {
    let (host, io) = MockHost::builder().build();

    assert_eq!(
        host.handle_write(Handle::Stdout, Box::from(*b"hello"))
            .come(&host),
        Ok(())
    );
    assert_eq!(io.output(), b"hello");
}

/// A watch is ready for what it asks and no other: a stream with a chunk to read is ready to read and to write, and a child that still runs, which a watch waits on for its end, for neither. A look at several answers the positions of the ready ones.
#[test]
fn a_watch_is_ready_for_what_it_asks() {
    let (host, _io) = MockHost::builder()
        .net([("example.com:80", "pong")])
        .running_children(["sleepy"])
        .build();

    let stream = host.socket_open(Box::from(*b"example.com:80")).unwrap();
    assert_eq!(
        host.socket_connect(stream.clone(), Box::from(*b"example.com:80")),
        Ok(())
    );
    let child = spawned(&host, b"sleepy").child;

    assert!(watched(&host, &stream, true, false), "a chunk is due");
    assert!(watched(&host, &stream, false, true));
    assert!(!watched(&host, &child, true, false), "the child still runs");
    assert!(
        !watched(&host, &child, false, true),
        "a child is never written"
    );

    let watches = vec![
        host.handle_watch(child, true, true),
        host.handle_watch(stream, true, true),
    ];
    assert_eq!(host.handle_ready(watches), [1]);
}

/// A standard stream the program closed names nothing, as a closed handle does: a read, a write and a flush answer `Closed`, a watch of it is ready so a waiter wakes into the call that says why, and the streams left open answer as before. An output is finished by being closed.
#[test]
fn a_closed_standard_stream_names_nothing() {
    let (host, io) = MockHost::builder().stdin_lines(["unread"]).build();

    host.handle_close(Handle::Stdin);
    host.handle_close(Handle::Stdout);

    assert_eq!(
        host.handle_read(Handle::Stdin, 8).come(&host),
        Err(Failure::Closed)
    );
    assert_eq!(
        host.handle_write(Handle::Stdout, Box::from(*b"lost"))
            .come(&host),
        Err(Failure::Closed)
    );
    assert_eq!(host.handle_flush(Handle::Stdout), Err(Failure::Closed));
    let watch = host.handle_watch(Handle::Stdin, true, false);
    assert_eq!(host.handle_ready(vec![watch]), [0]);

    assert_eq!(
        host.handle_write(Handle::Stderr, Box::from(*b"kept"))
            .come(&host),
        Ok(())
    );
    assert_eq!(host.handle_finish(Handle::Stderr).come(&host), Ok(()));
    assert_eq!(
        host.handle_write(Handle::Stderr, Box::from(*b"lost"))
            .come(&host),
        Err(Failure::Closed)
    );
    assert_eq!(
        host.handle_finish(Handle::Stderr).come(&host),
        Err(Failure::Closed)
    );
    assert_eq!(io.output(), b"kept");
}

/// A connect scripted to take a while is answered at its instant, which a wait sleeps until; one that nothing answers readies no watch, so a wait on it alone is refused.
#[test]
fn a_connect_is_answered_at_its_instant_or_never() {
    let (host, _io) = MockHost::builder()
        .net([("slow.example:80", "pong")])
        .connect_after([("slow.example:80", Some(300)), ("silent.example:80", None)])
        .build();
    let connecting = |address: &[u8]| {
        let handle = host.socket_open(Box::from(address)).unwrap();
        assert_eq!(
            host.socket_connect(handle.clone(), Box::from(address)),
            Err(Failure::WouldBlock)
        );

        handle
    };

    let slow = connecting(b"slow.example:80");
    assert!(!watched(&host, &slow, false, true));
    let watch = host.handle_watch(slow.clone(), false, true);
    assert_eq!(host.wait(vec![watch]), Ok(Waited::Ready));
    assert_eq!(
        host.clock_mono(),
        Ok(ClockReading {
            secs: 0,
            nanos: 300_000_000
        })
    );
    assert!(watched(&host, &slow, false, true));
    assert_eq!(host.socket_finish_connect(slow), Ok(()));

    let silent = connecting(b"silent.example:80");
    let watch = host.handle_watch(silent.clone(), false, true);
    assert!(host.wait(vec![watch]).is_err());
    assert_eq!(host.socket_finish_connect(silent), Err(Failure::WouldBlock));
}

/// A connection whose sending half this side has ended takes no write, as a socket shut down for writing takes none, and is still read.
#[test]
fn a_finished_connection_takes_no_write() {
    let (host, _io) = MockHost::builder().inbound(["ping"]).build();
    let listener = host.socket_listen(Box::from(*b"0.0.0.0:8080")).unwrap();
    let conn = host.socket_accept(listener).unwrap();

    assert_eq!(
        host.handle_write(conn.clone(), Box::from(*b"pong"))
            .come(&host),
        Ok(())
    );
    assert_eq!(host.handle_finish(conn.clone()).come(&host), Ok(()));
    assert_eq!(
        host.handle_write(conn.clone(), Box::from(*b"late"))
            .come(&host),
        Err(Failure::BrokenPipe)
    );
    assert_eq!(
        host.handle_read(conn, 8).come(&host),
        Ok(Some(Box::from(*b"ping")))
    );
}
