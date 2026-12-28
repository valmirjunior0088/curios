//! What a test's host writes of what the test writes, and what it tells the frame of it.

use {
    super::*,
    curios_native::{OsHost, test_support::*},
    std::{
        fs::File,
        io::{self, PipeReader, Read},
        thread,
    },
};

/// A host in front of a mock, the frame it tells, and what the mock was handed: the frame of a tree the transcript was told nothing of, which it frames as a tree's node.
fn fronted() -> (TestHost<MockHost>, Arc<Frame>, MockIo) {
    let frame = Arc::new(Frame::of(Opened::minted()));
    let (host, io) = MockHost::builder().build();

    (TestHost::new(host, Arc::clone(&frame)), frame, io)
}

/// Write `bytes` on `stream`, as a test does.
fn write(host: &TestHost<MockHost>, stream: Handle, bytes: Box<[u8]>) {
    HostOps::handle_write(host, stream, bytes)
        .now()
        .expect("a standard stream's write is answered at once")
        .expect("the scripted host takes it");
}

#[test]
fn a_write_on_a_standard_stream_is_framed_a_line_at_a_time() {
    let (host, frame, io) = fronted();
    assert_eq!(frame.wrote(), Wrote::Nothing);

    // An empty write writes nothing, so it is no write.
    write(&host, Handle::Stdout, Box::default());
    assert_eq!(frame.wrote(), Wrote::Nothing);

    write(&host, Handle::Stdout, Box::from(*b"drawn\n"));
    assert_eq!(frame.wrote(), Wrote::Lines);
    write(&host, Handle::Stderr, Box::from(*b"half"));
    assert_eq!(frame.wrote(), Wrote::Open);
    write(&host, Handle::Stdout, Box::from(*b" a line\n"));
    assert_eq!(frame.wrote(), Wrote::Lines);

    // Each line reached the host behind its frame, the one the two streams share written once.
    assert_eq!(
        String::from_utf8(io.output()).unwrap(),
        "│  > drawn\n│  > half a line\n"
    );
}

#[test]
fn a_child_that_inherits_an_output_is_a_write_and_one_that_inherits_none_is_not() {
    let spawned = |stdout, stderr| {
        let (host, frame, _) = fronted();
        // Whether the mock starts anything is beside the point: the frame is told before the row is answered.
        let _ = HostOps::proc_spawn(
            &host,
            vec![Box::from(*b"child")],
            None,
            Vec::new(),
            StdioMode::Inherit,
            stdout,
            stderr,
        );

        frame.wrote()
    };

    assert_eq!(spawned(StdioMode::Pipe, StdioMode::Null), Wrote::Nothing);
    assert_eq!(spawned(StdioMode::Inherit, StdioMode::Null), Wrote::Lines);
    assert_eq!(spawned(StdioMode::Pipe, StdioMode::Inherit), Wrote::Lines);
}

/// A line with nothing on it stands behind the frame alone, a carriage return leaves its line to be written over from the frame, and a line's end after one is that line's end.
#[test]
fn an_empty_line_and_a_line_written_over_keep_the_frame() {
    let (host, frame, io) = fronted();

    write(&host, Handle::Stdout, Box::from(*b"one\n\ntwo"));
    assert_eq!(frame.wrote(), Wrote::Open);
    write(&host, Handle::Stdout, Box::from(*b"\r2\r\n"));
    assert_eq!(frame.wrote(), Wrote::Lines);

    assert_eq!(
        String::from_utf8(io.output()).unwrap(),
        "│  > one\n│  >\n│  > two\r│  > 2\r\n"
    );
}

/// A test's line on a stream that is a file is framed alike, and answered later as the file is.
#[test]
fn a_line_on_a_stream_that_is_a_file_is_framed_and_answered_later() {
    let frame = Arc::new(Frame::of(Opened::minted()));
    let (host, io) = MockHost::builder().output_is_a_file().build();
    let host = TestHost::new(host, Arc::clone(&frame));

    let reply = HostOps::handle_write(&host, Handle::Stdout, Box::from(*b"one\ntwo\n"));
    assert!(matches!(reply, Answered::Later(_)));
    assert_eq!(frame.wrote(), Wrote::Lines);
    assert_eq!(io.output(), "│  > one\n│  > two\n".as_bytes());
}

/// A host in front of the system's, whose standard output is a pipe, and the pipe's far end.
fn piped() -> (TestHost<OsHost>, PipeReader) {
    let null = || File::open("/dev/null").expect("the null device opens");
    let (reader, writer) = io::pipe().expect("a pipe");
    let host = OsHost::with_streams(vec![], [null().into(), writer.into(), null().into()]);

    (
        TestHost::new(host, Arc::new(Frame::of(Opened::minted()))),
        reader,
    )
}

/// All that reached `reader` once `host`'s run is over, whose end hands on what is still held.
fn read_once_over(host: TestHost<OsHost>, mut reader: PipeReader) -> String {
    let read = thread::spawn(move || {
        let mut read = String::new();

        reader.read_to_string(&mut read).map(|_| read)
    });
    drop(host);

    read.join().expect("the reader ends").expect("it is text")
}

/// A test that prints more than its reader takes at once is told that some of it is held, and every line of it reaches the reader behind its frame.
#[test]
fn what_a_pipe_has_no_room_for_is_held_whole() {
    const LINES: usize = 20_000;
    let (host, reader) = piped();

    let text = "a line\n".repeat(LINES);
    let wrote = HostOps::handle_write(&host, Handle::Stdout, text.into_bytes().into());
    assert_eq!(wrote.now(), Some(Err(Failure::WouldBlock)));

    let read = read_once_over(host, reader);
    assert!(
        read == "│  > a line\n".repeat(LINES),
        "{} lines were read",
        read.lines().count()
    );
}

/// What a test prints as its run is asked to end is answered as held, whatever its stream takes, and is written with its line.
#[test]
fn what_is_printed_as_a_run_is_left_has_its_line() {
    let (host, reader) = piped();

    let _ = HostOps::proc_exit(&host, 0);
    let wrote = HostOps::handle_write(&host, Handle::Stdout, Box::from(*b"late\n"));
    assert_eq!(wrote.now(), Some(Err(Failure::WouldBlock)));

    assert_eq!(read_once_over(host, reader), "│  > late\n");
}

/// A stream the test closed takes nothing written on it, and the next line, on the other stream, is framed as though nothing had been.
#[test]
fn what_a_closed_stream_refuses_leaves_the_line_where_it_was() {
    let (host, _, io) = fronted();
    let _ = HostOps::handle_close(&host, Handle::Stdout);

    let refused = HostOps::handle_write(&host, Handle::Stdout, Box::from(*b"lost"));
    assert_eq!(refused.now(), Some(Err(Failure::Closed)));
    write(&host, Handle::Stderr, Box::from(*b"told\n"));

    assert_eq!(String::from_utf8(io.output()).unwrap(), "│  > told\n");
}

/// A print its host holds keeps no status away once its stream is finished, which hands it on, or closed, which drops it.
#[test]
fn a_held_print_is_ended_with_its_stream() {
    for finishes in [true, false] {
        let (host, mut reader) = piped();
        let text = "a line\n".repeat(20_000);
        let wrote = HostOps::handle_write(&host, Handle::Stdout, text.into_bytes().into());
        assert_eq!(wrote.now(), Some(Err(Failure::WouldBlock)));
        assert!(host.frame.relayed().is_amid());

        // As bytes, since a close drops the rest wherever it stands.
        let read = thread::spawn(move || reader.read_to_end(&mut Vec::new()));
        if finishes {
            while HostOps::handle_finish(&host, Handle::Stdout).now()
                == Some(Err(Failure::WouldBlock))
            {
                thread::yield_now();
            }
        } else {
            let _ = HostOps::handle_close(&host, Handle::Stdout);
        }
        assert!(!host.frame.relayed().is_amid(), "finishes: {finishes}");

        drop(host);
        read.join().expect("the reader ends").expect("it reads");
    }
}

/// A print its host holds keeps the status away until a flush has handed on all of it.
#[test]
fn a_held_print_is_ended_by_the_flush_that_hands_it_on() {
    let (host, reader) = piped();
    let text = "a line\n".repeat(20_000);
    let wrote = HostOps::handle_write(&host, Handle::Stdout, text.into_bytes().into());
    assert_eq!(wrote.now(), Some(Err(Failure::WouldBlock)));
    assert!(host.frame.relayed().is_amid());

    let read = thread::spawn(move || io::read_to_string(reader));
    while HostOps::handle_flush(&host, Handle::Stdout) == Err(Failure::WouldBlock) {
        thread::yield_now();
    }
    assert!(!host.frame.relayed().is_amid());

    drop(host);
    read.join().expect("the reader ends").expect("it is text");
}
