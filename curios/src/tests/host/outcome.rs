//! How a row's outcome reaches a program: `/std` reads the status before any payload, and hands the failure on as the error it names. Every fallible row is made to fail in turn, and the program ends with the code its failure maps to; the two failures `/std` absorbs by design are absorbed; and the payload shapes no other suite reaches arrive whole. Each failure is answered at its row's type by a front over the mock host, which answers every row before it as a host would, and reaches the program through the adapter every host answers by.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_abi::{
        Answered, ChildExit, Failure, Handle, HostFront, HostOp, HostOps, Later, Listing,
        TreeFailure,
    },
    curios_common::fill,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    std::{
        future,
        sync::atomic::{AtomicBool, AtomicUsize, Ordering},
        task::{Context, Poll, Waker},
    },
};

/// The code a program ends with for `permission_denied`, the failure each case's row answers; `0` is a success, `2` a `not_found` and `1` any other failure.
const DENIED: u8 = 3;

/// What every fixture begins with: the imports, and `verdict`, which turns an outcome into the code the program exits with.
const PRELUDE: &str = "
use /std/{Byte, Io, Result, File, Path, fs, Tty, Serial, Proc, tcp}
use /std/ops/{Monad}
def code(e: Io/Error) -> Byte => match e.why | permission_denied() => 3 | not_found() => 2 | _ => 1 end;
def verdict(@A: Type, r: Result(Io/Error, A)) -> Byte => match r | success(_) => 0 | failure(e) => code(e) end;
";

/// Run `subject`, a `Try` with no value inside a scope `s`, against `host`, and the code it exits with.
fn exit_code(subject: &str, host: impl HostOps + Send + Sync + 'static) -> u8 {
    let tail = "
def subject() -> Io/Try(Io/Error, {}) =>
    Io/Try/scope((s) => SUBJECT);
def main() -> Io({}) =>
    let r = Io/Try/run(subject())!;
    Proc/exit(@{}, verdict(r));
main()
";
    let source = format!("{PRELUDE}{}", tail.replace("SUBJECT", subject));
    let compiled = compile(&source).expect("the fixture compiles");
    compiled
        .run(host, ForeignBindings::empty())
        .unwrap_or_else(|error| panic!("the fixture runs to its exit: {error}"))
}

/// A mock host scripted with nothing.
fn bare() -> MockHost {
    MockHost::builder().build().0
}

/// `host`, every call of `row` answered `permission_denied`.
fn denying(host: MockHost, row: HostOp) -> Failing {
    Failing {
        behind: host,
        row,
        failure: Failure::PermissionDenied,
    }
}

/// A host whose terminal is open: what a terminal row's failure is reached through.
fn with_terminal() -> MockHost {
    MockHost::builder().tty_size(80, 24).build().0
}

/// A host with a serial port at `/dev/x`.
fn with_port() -> MockHost {
    MockHost::builder()
        .serial([("/dev/x", Vec::<&[u8]>::new())])
        .build()
        .0
}

/// A host serving `h:80`, with `pending` making a connect answer `WouldBlock` before its finish.
fn with_peer(pending: bool) -> MockHost {
    let builder = MockHost::builder().net([("h:80", "")]);
    match pending {
        true => builder.connect_pending().build().0,
        false => builder.build().0,
    }
}

/// A host that can start `x`, a child exiting `0` at once, or one running until it is killed.
fn with_child(running: bool) -> MockHost {
    let builder = MockHost::builder();
    match running {
        true => builder.running_children(["x"]).build().0,
        false => {
            builder
                .children([("x", "", "", ChildExit::Code(0))])
                .build()
                .0
        }
    }
}

/// Each case's row fails, and the program exits with the code its failure maps to.
fn each_fails(cases: Vec<(&str, Failing)>) {
    for (subject, host) in cases {
        assert_eq!(exit_code(subject, host), DENIED, "{subject}");
    }
}

#[test]
fn a_stream_row_s_failure_is_the_error_it_names() {
    each_fails(vec![
        (
            "let _ = Io/read(/std/Proc/stdin, 8)!;
                 Io/Try/pure(())",
            denying(bare(), HostOp::HandleRead),
        ),
        (
            "Io/write(/std/Proc/stdout, 0x[1])",
            denying(bare(), HostOp::HandleWrite),
        ),
        (
            "Io/flush(/std/Proc/stdout)",
            denying(bare(), HostOp::HandleFlush),
        ),
        (
            "Io/finish(/std/Proc/stdout)",
            denying(bare(), HostOp::HandleFinish),
        ),
    ]);
}

#[test]
fn a_filesystem_row_s_failure_is_the_error_it_names() {
    each_fails(vec![
        (
            r#"let _ = File/open(s, Path/of_str("a"), File/Mode/read())!; Io/Try/pure(())"#,
            denying(bare(), HostOp::FileOpen),
        ),
        (
            r#"let _ = fs/stat(Path/of_str("a"))!; Io/Try/pure(())"#,
            denying(bare(), HostOp::FileStat),
        ),
        (
            r#"fs/remove_file(Path/of_str("a"))"#,
            denying(bare(), HostOp::FileRemove),
        ),
        (
            r#"fs/rename(Path/of_str("a"), Path/of_str("b"))"#,
            denying(bare(), HostOp::FileRename),
        ),
        (
            r#"let _ = fs/list(Path/of_str("a"))!; Io/Try/pure(())"#,
            denying(bare(), HostOp::DirList),
        ),
        (
            r#"fs/create_dir(Path/of_str("a"))"#,
            denying(bare(), HostOp::DirCreate),
        ),
        (
            r#"fs/remove_dir(Path/of_str("a"))"#,
            denying(bare(), HostOp::DirRemove),
        ),
        (
            "let _ = Proc/cwd()!; Io/Try/pure(())",
            denying(bare(), HostOp::ProcCwd),
        ),
    ]);
}

/// A tree is removed by the host, from the directories it opens: the program lists nothing of it, so the removal goes through where every listing is refused, and a name exchanged for a link between a listing and a removal is no way out of the tree.
#[test]
fn a_tree_is_removed_with_none_of_it_listed() {
    let seeded = MockHost::builder()
        .files([("data/a.txt", "aaa"), ("data/sub/b.txt", "b")])
        .build()
        .0;

    assert_eq!(
        exit_code(
            r#"fs/remove_all(Path/of_str("data"))"#,
            denying(seeded, HostOp::DirList),
        ),
        0
    );
}

/// A walk asks about no name of a tree: which of its names are directories a listing says, and each is opened from the one it was found in. So the walk answers where every question about a name is refused, and a name exchanged for a link between the two is no window to list what is outside the tree.
#[test]
fn a_tree_is_walked_with_no_name_of_it_asked_about() {
    let seeded = MockHost::builder()
        .files([("data/a.txt", "aaa"), ("data/sub/b.txt", "b")])
        .build()
        .0;

    assert_eq!(
        exit_code(
            r#"let _ = fs/walk(Path/of_str("data"), (_) => Io/Try/pure(true))!; Io/Try/pure(())"#,
            denying(seeded, HostOp::FileStat),
        ),
        0
    );
}

/// A host that opens no directory named `shut` for a listing, and whose removal of a tree stops at `entry` of it, or at the tree itself where that is none, every other row answered as `behind` does.
struct Stopping {
    behind: MockHost,
    shut: &'static str,
    entry: Option<&'static str>,
}

impl HostFront for Stopping {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn dir_list(&self, from: Option<Handle>, name: Box<[u8]>) -> Later<Result<Listing, Failure>> {
        match *name == *self.shut.as_bytes() {
            true => Later::new(future::ready(Err(Failure::PermissionDenied))),
            false => self.behind.dir_list(from, name),
        }
    }

    fn dir_remove(&self, _path: Box<[u8]>, _whole: bool) -> Later<Result<(), TreeFailure>> {
        Later::new(future::ready(Err(TreeFailure {
            failure: Failure::PermissionDenied,
            entry: self.entry.map(|entry| Box::from(entry.as_bytes())),
        })))
    }
}

/// A walk and a removal stopped beneath the directory they were handed say so of what stopped them there, joined onto that directory, and of the directory where it is what stopped them. A directory a walk is told to leave out is never opened, so one that would stop it does not.
#[test]
fn what_stops_a_walk_or_a_removal_is_named() {
    let walk = |enters: &str| {
        fill!(
            r#"let _ = fs/walk(Path/of_str("data"), (_) => Io/Try/pure(${enters}))!; Io/Try/pure(())"#,
            enters
        )
    };
    let removal = || r#"fs/remove_all(Path/of_str("data"))"#.to_string();

    for (asked, shut, entry, told) in [
        (walk("true"), "sub", None, "data/sub: permission denied"),
        (walk("false"), "sub", None, "done"),
        (walk("false"), "data", None, "data: permission denied"),
        (
            removal(),
            "",
            Some("sub/b.txt"),
            "data/sub/b.txt: permission denied",
        ),
        (removal(), "", None, "data: permission denied"),
    ] {
        let (behind, io) = MockHost::builder().files([("data/sub/b.txt", "b")]).build();
        let source = fill!(
            r#"
                use /std/{Io, Path, Show, fs, print}
                def asked() -> Io/Try(Io/Error, {}) => ${asked};
                def main() -> Io({}) =>
                    let r = Io/Try/run(asked())!;
                    match r | success(_) => print("done") | failure(e) => print(Show/show(e)) end;
                main()
                "#,
            asked
        );
        let compiled = compile(&source).expect("the fixture compiles");

        assert_eq!(
            compiled.run(
                Stopping {
                    behind,
                    shut,
                    entry
                },
                ForeignBindings::empty()
            ),
            Ok(0)
        );
        assert_eq!(io.output(), told.as_bytes(), "{asked}");
        assert_eq!(io.held(), Vec::<&str>::new(), "{asked}");
    }
}

#[test]
fn a_device_row_s_failure_is_the_error_it_names() {
    let open = r#"Serial/open(s, Path/of_str("/dev/x"), Serial/config(Serial/Baud/of(9600)))"#;

    each_fails(vec![
        (
            "let t = Tty/open(s)!; Tty/raw(s, t, 0x[])",
            denying(with_terminal(), HostOp::TtyTake),
        ),
        (
            "let t = Tty/open(s)!; let _ = Tty/size(t)!; Io/Try/pure(())",
            denying(with_terminal(), HostOp::TtySize),
        ),
        (
            &format!("let _ = {open}!; Io/Try/pure(())"),
            denying(bare(), HostOp::SerialOpen),
        ),
        (
            "let _ = Serial/list()!; Io/Try/pure(())",
            denying(bare(), HostOp::SerialList),
        ),
        (
            &format!("let port = {open}!; Serial/set_dtr(port, true)"),
            denying(with_port(), HostOp::SerialControl),
        ),
    ]);
}

#[test]
fn a_serial_ports_flush_answers_the_failure_of_its_drain() {
    each_fails(vec![(
        r#"let port = Serial/open(s, Path/of_str("/dev/x"), Serial/config(Serial/Baud/of(9600)))!; Io/flush(port)"#,
        // A flush hands on what the host holds of the port's writes before the device's wait, which the port answers.
        denying(with_port(), HostOp::SerialDrain),
    )]);
}

#[test]
fn a_network_row_s_failure_is_the_error_it_names() {
    let connect = r#"let _ = tcp/Socket/connect(s, "h", tcp/Port/of(80), /std/time/Duration/zero)!; Io/Try/pure(())"#;

    each_fails(vec![
        (connect, denying(bare(), HostOp::DnsLookup)),
        (connect, denying(bare(), HostOp::SocketOpen)),
        (connect, denying(bare(), HostOp::SocketConnect)),
        (
            connect,
            denying(with_peer(true), HostOp::SocketFinishConnect),
        ),
        (
            r#"let _ = tcp/Socket/connect_tls(s, "h", tcp/Port/of(80), /std/time/Duration/zero)!; Io/Try/pure(())"#,
            denying(with_peer(false), HostOp::TlsStart),
        ),
        (
            r#"let _ = tcp/Listener/listen(s, "h", tcp/Port/of(80))!; Io/Try/pure(())"#,
            denying(bare(), HostOp::SocketListen),
        ),
        (
            r#"let l = tcp/Listener/listen(s, "h", tcp/Port/of(80))!;
                   let _ = tcp/Listener/accept(s, l)!;
                   Io/Try/pure(())"#,
            denying(bare(), HostOp::SocketAccept),
        ),
        (
            r#"Io/Try/raise(tcp/Listener/serve_tls("h", tcp/Port/of(80), 0x[], 0x[], 8, (_) => Monad/pure(()))!)"#,
            denying(bare(), HostOp::TlsServerConfig),
        ),
        (
            r#"let c = tcp/Socket/connect(s, "h", tcp/Port/of(80), /std/time/Duration/zero)!; Io/finish(c)"#,
            denying(with_peer(false), HostOp::HandleFinish),
        ),
    ]);
}

/// A server that ends names its address where it could not listen or accept there, and only why where its certificate is refused, which happens ahead of any address.
#[test]
fn a_server_names_its_address_but_where_its_certificate_is_refused() {
    let source = r#"
        use /std/{Io, Show, print, tcp}
        def main() -> Io({}) =>
            let ended = tcp/Listener/serve_tls("h", tcp/Port/of(80), 0x[], 0x[], 8, (_) => Io/pure(()))!;
            print(Show/show(ended));
        main()"#;

    for (row, line) in [
        (HostOp::TlsServerConfig, "permission denied"),
        (HostOp::SocketListen, "h:80: permission denied"),
        (HostOp::SocketAccept, "h:80: permission denied"),
    ] {
        let (host, io) = MockHost::builder().build();
        run_text(source, denying(host, row)).unwrap_or_else(|error| panic!("{row:?}: {error}"));

        assert_eq!(
            String::from_utf8(io.output()).expect("the line is text"),
            line,
            "{row:?}"
        );
    }
}

/// A host whose every lookup resolves to no address, every other row answered as `behind` does.
struct Unresolved {
    behind: MockHost,
}

impl HostFront for Unresolved {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn dns_lookup(&self, _host: Box<[u8]>, _port: u64) -> Later<Result<Vec<Box<[u8]>>, Failure>> {
        Later::new(future::ready(Ok(Vec::new())))
    }
}

/// A name that resolves to no address names nothing a socket can reach: the resolution is an answer, and `/std` reads it as `not_found`, as it reads a name that resolves to nothing at all.
#[test]
fn a_name_resolving_to_no_address_is_not_found() {
    assert_eq!(
        exit_code(
            r#"let _ = tcp/Socket/connect(s, "h", tcp/Port/of(80), /std/time/Duration/zero)!; Io/Try/pure(())"#,
            Unresolved { behind: bare() },
        ),
        2
    );
}

#[test]
fn a_process_row_s_failure_is_the_error_it_names() {
    each_fails(vec![(
        r#"let _ = Proc/Child/spawn(s, Proc/of("x", []))!; Io/Try/pure(())"#,
        denying(bare(), HostOp::ProcSpawn),
    )]);
    each_fails(vec![(
        r#"let c = Proc/Child/spawn(s, Proc/of("x", []))!;
               let _ = Proc/Child/wait(c)!;
               Io/Try/pure(())"#,
        denying(with_child(false), HostOp::ProcWait),
    )]);
    each_fails(vec![(
        r#"let c = Proc/Child/spawn(s, Proc { ..Proc/of("x", []), stdout = Proc/Stdio/piped() })!;
               let killed = Io/Try/run(Proc/Child/kill(c))!;
               let _ = Io/read(Proc/Child/stdout(c), 100)!;
               match killed | failure(e) => Io/Try/raise(e) | success(()) => Io/Try/pure(()) end"#,
        denying(
            MockHost::builder()
                .children([("x", "hello", "", ChildExit::Code(0))])
                .build()
                .0,
            HostOp::ProcKill,
        ),
    )]);
}

/// A host whose second read fails, every other answered as `behind` does.
struct FailingOnce {
    behind: MockHost,
    reads: AtomicUsize,
}

impl HostFront for FailingOnce {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn handle_read(&self, io: Handle, count: u64) -> Answered<Result<Option<Box<[u8]>>, Failure>> {
        match self.reads.fetch_add(1, Ordering::Relaxed) {
            1 => Answered::Now(Err(Failure::PermissionDenied)),
            _ => self.behind.handle_read(io, count),
        }
    }
}

/// A failure the wait for a child meets in its output is the program's to hear: it follows the bytes taken before it, and the wait itself answers how the child ended.
#[test]
fn a_failure_a_wait_meets_in_a_pipe_is_answered_by_the_read_that_reaches_it() {
    let host = FailingOnce {
        behind: MockHost::builder()
            .children([("x", "hello", "", ChildExit::Code(0))])
            .build()
            .0,
        reads: AtomicUsize::new(0),
    };

    assert_eq!(
        exit_code(
            r#"let c = Proc/Child/spawn(s, Proc { ..Proc/of("x", []), stdout = Proc/Stdio/piped() })!;
               let _ = Proc/Child/wait(c)!;
               let first = Io/read(Proc/Child/stdout(c), 100)!;
               match first
               | bytes(_) => let _ = Io/read(Proc/Child/stdout(c), 100)!; Io/Try/pure(())
               | ended() => Io/Try/raise(Io/Error/of(Io/Error/closed()))
               end"#,
            host,
        ),
        DENIED
    );
}

/// A host whose child still runs when it is first asked how it ended, and whose flushes fail; every other row is answered as `behind` does.
struct Unflushed {
    behind: MockHost,
    asked: AtomicBool,
}

impl HostFront for Unflushed {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn handle_flush(&self, _io: Handle) -> Result<(), Failure> {
        Err(Failure::PermissionDenied)
    }

    fn proc_wait(&self, child: Handle) -> Result<ChildExit, Failure> {
        match self.asked.swap(true, Ordering::Relaxed) {
            false => Err(Failure::WouldBlock),
            true => self.behind.proc_wait(child),
        }
    }
}

/// A failure to hand on a child's input that is no broken pipe is the wait's to answer, once the child has ended.
#[test]
fn a_failure_to_hand_on_a_child_s_input_is_answered_by_the_wait() {
    assert_eq!(
        exit_code(
            r#"let c = Proc/Child/spawn(s, Proc { ..Proc/of("x", []), stdin = Proc/Stdio/piped() })!;
               let _ = Proc/Child/wait(c)!;
               Io/Try/pure(())"#,
            Unflushed {
                behind: with_child(false),
                asked: AtomicBool::new(false),
            },
        ),
        DENIED
    );
}

/// A host whose child still runs the first ten times it is asked how it ended, and whose first flush fails; every other row is answered as `behind` does.
struct UnflushedOnce {
    behind: MockHost,
    asked: AtomicUsize,
    flushed: AtomicBool,
}

impl HostFront for UnflushedOnce {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn handle_flush(&self, io: Handle) -> Result<(), Failure> {
        match self.flushed.swap(true, Ordering::Relaxed) {
            false => Err(Failure::PermissionDenied),
            true => self.behind.handle_flush(io),
        }
    }

    fn proc_wait(&self, child: Handle) -> Result<ChildExit, Failure> {
        match self.asked.fetch_add(1, Ordering::Relaxed) {
            0..10 => Err(Failure::WouldBlock),
            _ => self.behind.proc_wait(child),
        }
    }
}

/// A failure to hand on a child's input outlives the wait that met it: where that wait is cut, the next one answers it.
#[test]
fn a_failure_to_hand_on_outlives_the_wait_that_met_it() {
    assert_eq!(
        exit_code(
            r#"let c = Proc/Child/spawn(s, Proc { ..Proc/of("x", []), stdin = Proc/Stdio/piped() })!;
               let cut() -> Io({}) =>
                   let _ = Io/Try/run(Proc/Child/wait(c))!;
                   Monad/pure(());
               let after() -> Io({}) =>
                   let () = Monad/lift(Io/yield())!;
                   let () = Monad/lift(Io/yield())!;
                   let () = Monad/lift(Io/yield())!;
                   let () = Monad/lift(Io/yield())!;
                   Monad/lift(Io/yield());
               let () = Io/select([cut(), after()])!;
               let _ = Proc/Child/wait(c)!;
               Io/Try/pure(())"#,
            UnflushedOnce {
                behind: with_child(false),
                asked: AtomicUsize::new(0),
                flushed: AtomicBool::new(false),
            },
        ),
        DENIED
    );
}

/// `/std` absorbs two failures by design: a scope's end has nobody to tell that a child could not be killed, which `Child/kill` answers to a body that asks, and an exchange ends its request with the reply in hand, to a peer that may already be gone.
#[test]
fn the_failures_std_absorbs_by_design_are_absorbed() {
    assert_eq!(
        exit_code(
            r#"let answered = Io/Try/run(/std/http/perform(/std/http/Request/get(/std/http/Url/of_str("http://h/"))))!;
               match answered | success(_) => Io/Try/pure(()) | failure(_) => Io/Try/raise(Io/Error/of(Io/Error/closed())) end"#,
            denying(
                MockHost::builder()
                    .net([("h:80", "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n")])
                    .build()
                    .0,
                HostOp::HandleFinish
            ),
        ),
        0
    );
    assert_eq!(
        exit_code(
            r#"let _ = Proc/Child/spawn(s, Proc/of("x", []))!;
               Io/Try/pure(())"#,
            denying(with_child(true), HostOp::ProcKill),
        ),
        0
    );
}

/// A lookup answers a value or its absence, and an empty value is a value: a variable set to nothing is not a variable that is unset.
#[test]
fn an_empty_variable_is_set_and_an_absent_one_is_not() {
    let (host, io) = MockHost::builder().env([("EMPTY", "")]).build();
    let compiled = compile(
        r#"
        use /std/{Option, Bytes, Str, print}
        def said(v: Option(Bytes)) -> Str =>
            match v
            | some(b) => match Bytes/is_empty(b) | true => "empty" | false => "set" end
            | none() => "unset"
            end;
        def main() -> /std/Io({}) =>
        let a = /std/Proc/env("EMPTY")!;
        let b = /std/Proc/env("NOPE")!;
        print(Str/flatten([said(a), " ", said(b)]));
        main()
        "#,
    )
    .expect("the program compiles");

    compiled
        .run(host, ForeignBindings::empty())
        .expect("the program runs");

    assert_eq!(io.output(), b"empty unset");
}

/// The working directory is the one `Bytes` payload no other suite reads back.
#[test]
fn a_bytes_payload_arrives_whole() {
    let (host, io) = MockHost::builder().cwd("/work").build();
    let compiled = compile(
        r#"
        use /std/{Io, Path, Proc}
        def main() -> Io({}) =>
        let r = Io/Try/run(Proc/cwd())!;
        match r | success(p) => Io/bind(Io/Try/run(Io/write(Proc/stdout, Path/to_bytes(p))), (_) => Io/pure(())) | failure(_) => Io/pure(()) end;
        main()
        "#,
    )
    .expect("the program compiles");

    compiled
        .run(host, ForeignBindings::empty())
        .expect("the program runs");

    assert_eq!(io.output(), b"/work");
}

/// What `program` ends with and says on standard error where the call to `row` after its first `honest` fails with `failure`.
fn ended(program: &Compiled, row: HostOp, honest: usize, failure: Failure) -> (u8, String) {
    let (host, io) = MockHost::builder().build();
    let lying = match row {
        HostOp::HandleWrite => Lying::after(
            host,
            row,
            honest,
            Answered::Now(Err::<(), Failure>(failure)),
        ),
        _ => Lying::after(host, row, honest, Err::<(), Failure>(failure)),
    };
    let code = program
        .run(lying, ForeignBindings::empty())
        .expect("the program runs to its end");

    (code, String::from_utf8_lossy(&io.errors()).into_owned())
}

/// A program whose entry is `body`.
fn entered(body: &str) -> Compiled {
    compile(&format!("def entry() -> /std/Io({{}}) => {body};\nentry()"))
        .expect("the program compiles")
}

/// A program that returns with its last output lost ends as a `print` that met the same failure: 141 and nothing said where the reader has gone, and otherwise 1 and a line saying which stream and why.
#[test]
fn a_last_output_lost_ends_a_returning_program_as_a_failing_print_does() {
    let printing = entered(r#"/std/print("x")"#);
    let returning = entered("/std/Io/pure(())");

    for (failure, code, said) in [
        (Failure::BrokenPipe, 141, ""),
        (
            Failure::PermissionDenied,
            1,
            "standard output could not be written: permission denied\n",
        ),
        (
            Failure::DiskFull,
            1,
            "standard output could not be written: the disk is full\n",
        ),
    ] {
        let expected = (code, said.to_string());
        assert_eq!(ended(&printing, HostOp::HandleWrite, 0, failure), expected);
        assert_eq!(ended(&returning, HostOp::HandleFlush, 0, failure), expected);
    }
    assert_eq!(
        ended(&returning, HostOp::HandleFlush, 1, Failure::DiskFull),
        (
            1,
            "standard error could not be written: the disk is full\n".to_string()
        )
    );
}

/// A stream the program closed, or that its host does not have, holds nothing to lose.
#[test]
fn a_stream_that_is_not_there_loses_no_output() {
    let returning = entered("/std/Io/pure(())");

    for failure in [Failure::Closed, Failure::NotFound] {
        assert_eq!(
            ended(&returning, HostOp::HandleFlush, 0, failure),
            (0, String::new())
        );
    }
}

/// A code the program chose stands over a last output lost, `0` as any other.
#[test]
fn a_code_a_program_chose_stands_over_a_last_output_lost() {
    for code in [0, 3] {
        let exiting = entered(&format!("/std/Proc/exit(@{{}}, {code})"));

        assert_eq!(
            ended(&exiting, HostOp::HandleFlush, 0, Failure::DiskFull),
            (code, String::new())
        );
    }
}

/// A host with one of everything a scope can be handed: a file, a terminal, a serial port, a peer, a child and a connection to accept.
fn furnished() -> (MockHost, MockIo) {
    MockHost::builder()
        .files([("a", "x")])
        .tty_size(80, 24)
        .serial([("/dev/x", Vec::<&[u8]>::new())])
        .net([("h:80", "")])
        .children([("x", "", "", ChildExit::Code(0))])
        .inbound(["ping"])
        .build()
}

/// What `program`, a `Try` with no value, came to over [`furnished`].
fn told(program: &str) -> String {
    let source = fill!(
        r#"use /std/{File, Io, Path, Proc, Serial, Show, Tty, print, tcp}
        def program() -> Io/Try(Io/Error, {}) =>
            ${program};
        Io/bind(Io/Try/run(program()), (ended) =>
            print(match ended | success(()) => "answered" | failure(why) => Show/show(why) end))"#,
        program
    );
    let (host, io) = furnished();
    run_text(&source, host).unwrap_or_else(|error| panic!("{program}: {error}"));

    String::from_utf8(io.output()).expect("the outcome is text")
}

/// A resource is a value, so a program may keep one past the scope it was opened into, which closed it: an operation on it is then `closed`, whichever resource it is, where the same operation in the scope answers.
#[test]
fn a_resource_used_past_its_scope_is_closed() {
    let read = r#"File/open(s, Path/of_str("a"), File/Mode/read())"#;
    let written = r#"File/open(s, Path/of_str("b"), File/Mode/write())"#;
    let serial = r#"Serial/open(s, Path/of_str("/dev/x"), Serial/config(Serial/Baud/of(9600)))"#;
    let child = r#"Proc/Child/spawn(s, Proc { ..Proc/of("x", []), stdin = Proc/Stdio/piped(), stdout = Proc/Stdio/piped() })"#;
    let peer = r#"tcp/Socket/connect(s, "h", tcp/Port/of(80), /std/time/Duration/zero)"#;
    let uses = [
        (read, "Io/read(r, 8)"),
        (written, "Io/write(r, 0x[1])"),
        (written, "Io/flush(r)"),
        ("Tty/open(s)", "Tty/size(r)"),
        ("Tty/open(s)", "Io/read(r, 8)"),
        (serial, "Io/flush(r)"),
        (serial, "Serial/set_dtr(r, true)"),
        (child, "Proc/Child/wait(r)"),
        (child, "Io/read(Proc/Child/stdout(r), 8)"),
        (child, "Io/write(Proc/Child/stdin(r), 0x[1])"),
        (peer, "Io/read(r, 8)"),
        (peer, "Io/finish(r)"),
        (
            r#"tcp/Listener/listen(s, "h", tcp/Port/of(80))"#,
            "Io/Try/scope((c) => Io/Try/bind(tcp/Listener/accept(c, r), (_) => Io/Try/pure(())))",
        ),
    ];

    for (open, used) in uses {
        let within = fill!(
            "Io/Try/scope((s) =>
                let r = ${open}!;
                let _ = ${used}!;
                Io/Try/pure(()))",
            open,
            used
        );
        let past = fill!(
            "let r = Io/Try/scope((s) => ${open})!;
            let _ = ${used}!;
            Io/Try/pure(())",
            open,
            used
        );

        assert_eq!(told(&within), "answered", "{used}");
        assert_eq!(told(&past), "it is closed", "{used}");
    }
}

/// A scope is a value too: a file opened into one that has ended is closed as it is opened, so the open answers and its first use is `closed`; and a resource closed already is closed again with nothing said.
#[test]
fn a_file_opened_into_a_scope_that_has_ended_is_closed_as_it_is_opened() {
    let open = r#"let s = Io/Try/scope((s) => Io/Try/pure(s))!;
            let f = File/open(s, Path/of_str("a"), File/Mode/read())!;"#;

    let used = |used: &str| {
        told(&format!(
            "{open}
            let _ = {used}!;
            Io/Try/pure(())"
        ))
    };

    assert_eq!(used("Io/read(f, 8)"), "it is closed");
    assert_eq!(used("Io/close(f)"), "answered");
}

/// A host whose listings are there as soon as they are asked for, as a native one's are where the disk answers before the host sleeps, and which tells `places` of the directories of `data` where that is some, every other row answered as `behind` does.
struct AtOnce {
    behind: MockHost,
    places: Option<Vec<u64>>,
}

impl HostFront for AtOnce {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn dir_list(&self, from: Option<Handle>, name: Box<[u8]>) -> Later<Result<Listing, Failure>> {
        let places = self.places.clone().filter(|_| *name == *b"data");
        let mut asked = self.behind.dir_list(from, name);

        loop {
            if let Poll::Ready(listing) = asked.poll(&mut Context::from_waker(Waker::noop())) {
                return Later::new(future::ready(listing.map(|listing| Listing {
                    directories: places.unwrap_or(listing.directories),
                    ..listing
                })));
            }
        }
    }
}

/// A walk lets what runs beside it run before each directory it opens, whether or not the host makes it wait: a call answered at once never reaches the driver, so a walk of directories read at once would let nothing run until its end.
#[test]
fn a_walk_lets_the_rest_run_before_each_directory() {
    let source = r#"
        use /std/{Nat, Bool, List, Result, Io, Path, Box, fs}

        def ticking(turns: Box(Nat)) -> Io({}) =>
            let () = Box/update(turns, (n: Nat) => n + 1)!;
            let () = Io/yield()!;
            ticking(turns);
        def asked(turns: Box(Nat), seen: Box(List(Nat))) -> Io/Try(Io/Error, Bool) =>
            let now = Box/get(turns)!;
            let () = Box/update(seen, (at: List(Nat)) => [..at, now])!;
            Io/Try/pure(true);
        def walked() -> Io/Try(Io/Error, Bool) =>
            let turns = Box/new(0)!;
            let start: List(Nat) = [];
            let seen = Box/new(start)!;
            let _ =
                Io/Try/scope((s) =>
                    let begun = Io/Latch/new()!;
                    let _ = Io/spawn(s, Io/bind(Io/Latch/trip(begun), (()) => ticking(turns)))!;
                    let () = Io/Latch/wait(begun)!;
                    fs/walk(Path/of_str("data"), (_) => asked(turns, seen)))!;
            let at = Box/get(seen)!;
            Io/Try/pure(match at | [a, b, c] => a < b && b < c | _ => false end);
        def entry() -> Io({}) =>
            let r = Io/Try/run(walked())!;
            /std/print(match r | success(true) => "each" | success(false) => "not each" | failure(_) => "failed" end);
        entry()
    "#;
    let (behind, io) = MockHost::builder()
        .files([("data/a/x", "x"), ("data/b/x", "x"), ("data/c/x", "x")])
        .build();
    let compiled = compile(source).expect("the fixture compiles");
    let host = AtOnce {
        behind,
        places: None,
    };

    assert_eq!(compiled.run(host, ForeignBindings::empty()), Ok(0));
    assert_eq!(io.output(), b"each");
    assert_eq!(io.held(), Vec::<&str>::new());
}

/// How often what runs beside a walk of `data` runs while it goes on, over a tree of `files` on a host that answers at once: `enter` answers each directory `entering`, and the walk is held to answer `walked` paths.
fn turns_beside(files: impl IntoIterator<Item = String>, entering: bool, walked: usize) -> usize {
    let source = fill!(
        r#"
        use /std/{Nat, Str, List, Show, Result, Io, Path, Box, fs}

        def ticking(turns: Box(Nat)) -> Io({}) =>
            let () = Box/update(turns, (n: Nat) => n + 1)!;
            let () = Io/yield()!;
            ticking(turns);
        def walked() -> Io/Try(Io/Error, Str) =>
            let turns = Box/new(0)!;
            Io/Try/scope((s) =>
                let begun = Io/Latch/new()!;
                let _ = Io/spawn(s, Io/bind(Io/Latch/trip(begun), (()) => ticking(turns)))!;
                let () = Io/Latch/wait(begun)!;
                let before = Box/get(turns)!;
                let paths = fs/walk(Path/of_str("data"), (_) => Io/Try/pure(${entering}))!;
                let after = Box/get(turns)!;
                Io/Try/pure(Str/join(
                    [Show/show(List/length(paths)), Show/show(before), Show/show(after)],
                    " ")));
        def entry() -> Io({}) =>
            let r = Io/Try/run(walked())!;
            /std/print(match r | success(told) => told | failure(_) => "failed" end);
        entry()
    "#,
        entering
    );
    let files = files.into_iter().map(|file| (file, "x"));
    let (behind, io) = MockHost::builder().files(files).build();
    let compiled = compile(&source).expect("the fixture compiles");
    let host = AtOnce {
        behind,
        places: None,
    };

    assert_eq!(
        compiled.run(host, ForeignBindings::empty()),
        Ok(0),
        "the fixture runs"
    );
    let output = String::from_utf8(io.output()).expect("the fixture prints text");
    let told = output
        .split(' ')
        .map(|figure| figure.parse::<usize>().expect("the fixture prints figures"))
        .collect::<Vec<_>>();
    let [listed, before, after] = told[..] else {
        panic!("the fixture prints three figures: {output}")
    };
    assert_eq!(listed, walked, "the paths the walk answers");

    after - before
}

/// A walk lets what runs beside it run between two portions of one directory's names, though the host answers at once: beside a directory of 2,500 names it takes two turns more than beside one of ten.
#[test]
fn a_walk_lets_the_rest_run_between_portions_of_one_directory() {
    let turns = |names: usize| {
        let files = (0..names).map(|name| format!("data/{name:04}"));

        turns_beside(files, true, names)
    };

    assert_eq!(turns(2_500), turns(10) + 2);
}

/// Nor does a directory the walk stays out of hold the rest up: a turn is taken before each is asked about, whatever is answered.
#[test]
fn a_walk_lets_the_rest_run_before_each_directory_it_stays_out_of() {
    let turns = |directories: usize| {
        let files = (0..directories).map(|name| format!("data/{name:04}/held"));

        turns_beside(files, false, 0)
    };

    assert_eq!(turns(100), turns(10) + 90);
}

/// A listing that places its directories out of order, or past its names, is a reply its row rules out, told of the directory it is of: a walk goes on from no place it was not given.
#[test]
fn a_listing_whose_places_are_none_of_its_names_is_refused() {
    const REFUSED: &str = "data: the answer was one the system cannot give";
    let source = r#"
        use /std/{Result, Show, Io, Path, fs}

        def entry() -> Io({}) =>
            let r = Io/Try/run(fs/walk(Path/of_str("data"), (_) => Io/Try/pure(true)))!;
            /std/print(match r | success(_) => "walked" | failure(e) => Show/show(e) end);
        entry()
    "#;
    let compiled = compile(source).expect("the fixture compiles");

    for (places, told) in [
        (vec![0, 1], "walked"),
        (vec![0, 2], REFUSED),
        (vec![1, 0], REFUSED),
        (vec![0, 0], REFUSED),
    ] {
        let (behind, io) = MockHost::builder()
            .files([("data/a/x", "x"), ("data/b/x", "x")])
            .build();
        let host = AtOnce {
            behind,
            places: Some(places.clone()),
        };

        assert_eq!(compiled.run(host, ForeignBindings::empty()), Ok(0));
        assert_eq!(io.output(), told.as_bytes(), "{places:?}");
        assert_eq!(io.held(), Vec::<&str>::new(), "{places:?}");
    }
}
