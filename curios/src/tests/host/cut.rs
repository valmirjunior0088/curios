//! A program dropped where it waits: an action raced against a branch that answers after a set number of the driver's passes, the count swept so that the cut lands at each of the action's waits in turn, and the scripted host asked what it still holds after each.

use {
    crate::test_support::*,
    curios_abi::ChildExit,
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

/// The arguments a program is cut by: its name, then one for each pass the branch beside its action yields through before it answers, which is how a program compiled once is cut at each pass in turn.
fn cut_after(passes: usize) -> Vec<&'static str> {
    vec!["pass"; passes + 1]
}

/// How many counts of passes a sweep cuts after, from none: more than any action here takes to end by itself.
const PASSES: usize = 16;

/// A program racing `action`, an `Io/Try(Io/Error, {})` written over the names `imports` bring, against a branch that yields a pass for each of its arguments and then answers: it prints `ended` where the action answered first, and `cut` where it was dropped.
fn raced(imports: &str, action: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, List, Io, Proc, print}
        ${imports}
        def action() -> Io/Try(Io/Error, {}) =>
            ${action};
        def cutter(k: Nat) -> Io({}) =>
            match k
            | 0 => Io/pure(())
            | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
            end;
        def program() -> Io({}) =>
            let arguments = Proc/args()!;
            let ended =
                Io/select([
                    Io/bind(Io/Try/run(action()), (_) => Io/pure(true)),
                    Io/bind(cutter(List/length(arguments)), (()) => Io/pure(false))])!;
            print(match ended | true => "ended" | false => "cut" end);
        program()
        "#,
        imports,
        action
    )
}

/// An action that opens through `open` into a scope of its own, `s`, and holds what it opened for two passes before the scope ends.
fn opening(open: &str) -> String {
    fill!(
        r#"Io/Try/scope((s) =>
                let _ = ${open}!;
                let () = Io/yield()!;
                let () = Io/yield()!;
                Io/Try/pure(()))"#,
        open
    )
}

/// Run the program [`raced`] makes of `imports` and `action`, compiled once, cut after each count of passes in turn over a host `host` seeds anew, and hold the host to holding nothing after each run. The first run is cut before the action takes a step, and the last is past the action's own end where `ends` says it ends beside a branch that only yields: a sleep does not, the scripted clock moving only where the host waits.
fn swept(imports: &str, action: &str, host: impl Fn() -> MockHostBuilder, ends: bool) {
    let compiled = compile(&raced(imports, action)).expect("the program compiles");
    let mut outputs = Vec::new();

    for passes in 0..PASSES {
        let (system, io) = host().args(cut_after(passes)).build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");
        outputs.push(io.output());
    }

    assert_eq!(outputs[0], b"cut");
    assert_eq!(
        outputs[PASSES - 1],
        if ends { b"ended".as_slice() } else { b"cut" }
    );
}

#[test]
fn a_file_is_closed() {
    swept(
        "use /std/{File, Path}",
        &opening(r#"File/open(s, Path/of_str("data.txt"), File/Mode/read())"#),
        || MockHost::builder().files([("data.txt", "x")]),
        true,
    );
}

// A scope's releases run once it has ended, and a file one of them opens into it is closed by the open's own release, wherever the program is then cut.
#[test]
fn a_file_a_release_opens_into_its_scope_is_closed() {
    swept(
        "use /std/{File, Path}\n        use /std/ops/{Monad}",
        r#"
            let opening(s: Io/Scope) -> Io({}) =>
                let _ = Io/Try/run(File/open(s, Path/of_str("data.txt"), File/Mode/read()))!;
                Monad/lift(Io/yield());
            Io/Try/scope((s) =>
                let _ = Io/defer(s, opening(s))!;
                Io/Try/pure(()))"#,
        || MockHost::builder().files([("data.txt", "x")]),
        true,
    );
}

/// Cut `making`, which makes a temporary into a scope `s`, after each count of passes in turn, and hold the directory it is made in to holding nothing once the scope has ended: what the open or the creation had begun is waited for, and then is its scope's to remove.
fn leaves_nothing(making: &str) {
    let source = fill!(
        r#"
        use /std/{Nat, List, Io, Proc, Path, File, Result, fs, print}
        def cutter(k: Nat) -> Io({}) =>
            match k
            | 0 => Io/pure(())
            | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
            end;
        def making() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let _ = ${making}!;
                Io/Try/pure(()));
        def program() -> Io({}) =>
            let arguments = Proc/args()!;
            let () =
                Io/select([
                    Io/bind(Io/Try/run(making()), (_) => Io/pure(())),
                    cutter(List/length(arguments))])!;
            let left = Io/Try/run(fs/list(Path/of_str("/scratch")))!;
            print(match left
            | success([]) => "nothing"
            | success(_) => "a temporary"
            | failure(_) => "no directory"
            end);
        program()
        "#,
        making
    );
    let compiled = compile(&source).expect("the program compiles");

    for passes in 0..PASSES {
        let (system, io) = MockHost::builder()
            .dirs(["/scratch"])
            .env([("TMPDIR", "/scratch")])
            .args(cut_after(passes))
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.output(), b"nothing", "cut after {passes} passes");
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");
    }
}

#[test]
fn a_temporary_file_is_left_nowhere() {
    leaves_nothing(r#"File/temp(s, "run-")"#);
}

#[test]
fn a_temporary_directory_is_left_nowhere() {
    leaves_nothing(r#"fs/temp_dir(s, "run-")"#);
}

/// A read of a file that is cut has taken nothing of it, wherever the cut lands: what the read answered, with what is read after it, is the whole file once.
#[test]
fn a_read_of_a_file_that_is_cut_takes_nothing() {
    let compiled = compile(
        r#"
        use /std/{Nat, List, Bytes, Io, Proc, Path, File}
        use /std/Bool/{Holds}
        use /std/ops/{Monad}
        def cutter(k: Nat) -> Io({}) =>
            match k
            | 0 => Io/pure(())
            | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
            end;
        def next(f: File/Source, n: Nat, @positive: Holds(0 < n)) -> Io(Bytes) =>
            let read = Io/Try/run(Io/read(f, n, @positive))!;
            Io/pure(match read | success(bytes(b)) => b | _ => 0x[] end);
        def program() -> Io({}) =>
            let arguments = Proc/args()!;
            let _ =
                Io/Try/run(Io/Try/scope((s) =>
                    let f = File/open(s, Path/of_str("data.txt"), File/Mode/read())!;
                    let first =
                        Monad/lift(Io/select([
                            next(f, 4),
                            Io/bind(cutter(List/length(arguments)), (()) => Io/pure(0x[]))]))!;
                    let rest = Monad/lift(next(f, 64))!;
                    let () = Io/write(Proc/stdout, first)!;
                    let () = Io/write(Proc/stdout, 0x[0x7C])!;
                    Io/write(Proc/stdout, rest)))!;
            Io/pure(());
        program()
        "#,
    )
    .expect("the program compiles");
    let mut outputs = Vec::new();

    for passes in 0..PASSES {
        let (system, io) = MockHost::builder()
            .files([("data.txt", "some text")])
            .args(cut_after(passes))
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        outputs.push(io.output());
    }

    assert_eq!(outputs[0], b"|some text");
    assert_eq!(outputs[PASSES - 1], b"some| text");
    for output in outputs {
        assert!([b"|some text".as_slice(), b"some| text"].contains(&&output[..]));
    }
}

/// A file written by `File/write_all` that is cut holds the whole of its text or none, and never a part of it.
#[test]
fn a_write_of_a_file_that_is_cut_is_whole_or_not_begun() {
    let compiled = compile(&raced(
        "use /std/{File, Path, Str}",
        r#"File/write_all(Path/of_str("data.txt"), Str/to_bytes("the whole text"))"#,
    ))
    .expect("the program compiles");
    let mut written = Vec::new();

    for passes in 0..PASSES {
        let (system, io) = MockHost::builder().args(cut_after(passes)).build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");
        written.push(io.file(b"data.txt"));
    }

    // The open had begun, so it ran through to its owner, which wrote nothing.
    assert_eq!(written[0].as_deref(), Some(b"".as_slice()));
    assert_eq!(
        written[PASSES - 1].as_deref(),
        Some(b"the whole text".as_slice())
    );
    for text in written.into_iter().flatten() {
        assert!(text.is_empty() || text == b"the whole text");
    }
}

#[test]
fn a_terminal_is_closed() {
    swept(
        "use /std/{Tty}",
        &opening("Tty/open(s)"),
        || MockHost::builder().tty_size(80, 24),
        true,
    );
}

#[test]
fn a_connection_is_closed() {
    swept(
        "use /std/tcp/{Socket, Port}",
        &opening(r#"Socket/connect(s, "example.com", Port/of(80), /std/time/Duration/zero)"#),
        || MockHost::builder().net([("example.com:80", "pong")]),
        true,
    );
}

// The connect pends, so a cut lands in its wait, before the connection is any scope's.
#[test]
fn a_connection_that_waits_to_be_made_is_closed() {
    swept(
        "use /std/tcp/{Socket, Port}",
        &opening(r#"Socket/connect(s, "example.com", Port/of(80), /std/time/Duration/zero)"#),
        || {
            MockHost::builder()
                .net([("example.com:80", "pong")])
                .connect_pending()
        },
        true,
    );
}

// Cut in that wait, it lets its socket go there and then, and not with the scope it was to open into, which goes on: the connection made after it is written to by a program that holds nothing of the first. The peer takes ten milliseconds to answer and the first connect is given five, so the cut finds a socket already made.
#[test]
fn a_connect_that_is_cut_keeps_nothing_in_a_scope_that_goes_on() {
    let compiled = compile(
        r#"
        use /std/{Io}
        use /std/tcp/{Socket, Port}
        use /std/time/{Duration}
        def connecting(s: Io/Scope) -> Io/Try(Io/Error, Socket) =>
            Socket/connect(s, "example.com", Port/of(80), Duration/zero);
        def twice(s: Io/Scope) -> Io/Try(Io/Error, {}) =>
            let _ = Io/timeout(Duration/of_millis(5), Io/Try/run(connecting(s)))!;
            let c = connecting(s)!;
            Io/write(c, 0x[0x61]);
        def program() -> Io({}) =>
            Io/bind(Io/Try/run(Io/Try/scope((s) => twice(s))), (_) => Io/pure(()));
        program()
        "#,
    )
    .expect("the program compiles");
    let (system, io) = MockHost::builder()
        .net([("example.com:80", "pong")])
        .connect_after([("example.com:80", Some(10))])
        .build();
    let ended = compiled.run(system, ForeignBindings::empty());

    assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
    assert_eq!(
        io.socket_events(),
        [
            SocketEvent::Closed,
            SocketEvent::Wrote(1),
            SocketEvent::Closed
        ]
    );
}

// Two connects under way at once, the first of them never answered: cut wherever it waits, neither is left open.
#[test]
fn connections_tried_beside_each_other_are_closed() {
    swept(
        "use /std/tcp/{Socket, Port}",
        &opening(r#"Socket/connect(s, "example.com", Port/of(80), /std/time/Duration/zero)"#),
        || {
            MockHost::builder()
                .resolving("example.com", ["first.example", "second.example"])
                .net([("second.example:80", "pong")])
                .connect_after([("first.example:80", None), ("second.example:80", Some(0))])
        },
        true,
    );
}

// A timeout cuts every address under way, and each lets its socket go there and then: two are closed before the scope they were to open into opens another, which is the one it closes as it ends.
#[test]
fn a_timeout_closes_every_address_under_way() {
    let compiled = compile(
        r#"
        use /std/{Str, Io}
        use /std/tcp/{Socket, Port}
        use /std/time/{Duration}
        def connecting(s: Io/Scope, host: Str) -> Io/Try(Io/Error, Socket) =>
            Socket/connect(s, host, Port/of(80), Duration/of_millis(250));
        def twice(s: Io/Scope) -> Io/Try(Io/Error, {}) =>
            let _ = Io/timeout(Duration/of_millis(300), Io/Try/run(connecting(s, "silent.example")))!;
            let c = connecting(s, "example.com")!;
            Io/write(c, 0x[0x61]);
        def program() -> Io({}) =>
            Io/bind(Io/Try/run(Io/Try/scope((s) => twice(s))), (_) => Io/pure(()));
        program()
        "#,
    )
    .expect("the program compiles");
    let (system, io) = MockHost::builder()
        .resolving("silent.example", ["first.example", "second.example"])
        .connect_after([("first.example:80", None), ("second.example:80", None)])
        .net([("example.com:80", "pong")])
        .build();
    let ended = compiled.run(system, ForeignBindings::empty());

    assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
    assert_eq!(
        io.socket_events(),
        [
            SocketEvent::Closed,
            SocketEvent::Closed,
            SocketEvent::Wrote(1),
            SocketEvent::Closed
        ]
    );
}

/// A connection made in a scope whose body writes a message and ends it, beside a branch that yields a pass for each of its arguments and then answers, which drops the scope wherever it waits by then.
const CONNECTION_CUT: &str = r#"
    use /std/{Nat, List, Io, Proc}
    use /std/tcp/{Socket, Port}
    def ending(s: Io/Scope) -> Io/Try(Io/Error, {}) =>
        let c = Socket/connect(s, "example.com", Port/of(80), /std/time/Duration/zero)!;
        let () = Io/write(c, 0x[0x61])!;
        Io/finish(c);
    def connected() -> Io({}) =>
        Io/bind(Io/Try/run(Io/Try/scope((s) => ending(s))), (_) => Io/pure(()));
    def cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    def program() -> Io({}) =>
        let arguments = Proc/args()!;
        let () = Io/select([connected(), cutter(List/length(arguments))])!;
        /std/print("cut");
    program()
    "#;

// A body that ends its message waits on the host to take the end. Dropped at each pass in turn by the branch beside it, the connection is closed wherever it had been opened, and one of those cuts lands while the finish waits: the message is written, its end is not, and the scope closes the connection all the same.
#[test]
fn a_connection_whose_finish_is_cut_is_still_closed() {
    let compiled = compile(CONNECTION_CUT).expect("the program compiles");
    let mut cut_in_the_finish = false;

    for passes in 0..6 {
        let (system, io) = MockHost::builder()
            .args(cut_after(passes))
            .net([("example.com:80", "pong")])
            .pending_finishes(2)
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.output(), b"cut");
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");

        cut_in_the_finish |= io.socket_events() == [SocketEvent::Wrote(1), SocketEvent::Closed];
    }

    assert!(
        cut_in_the_finish,
        "no cut landed while the finish of the message waited"
    );
}

#[test]
fn a_tls_connection_is_closed() {
    swept(
        "use /std/tcp/{Socket, Port}",
        &opening(
            r#"Socket/connect_tls(s, "secure.example", Port/of(443), /std/time/Duration/zero)"#,
        ),
        || MockHost::builder().net([("secure.example:443", "pong")]),
        true,
    );
}

#[test]
fn a_listener_is_closed() {
    swept(
        "use /std/tcp/{Listener, Port}",
        &opening(r#"Listener/listen(s, "0.0.0.0", Port/of(8080))"#),
        MockHost::builder,
        true,
    );
}

#[test]
fn an_accepted_connection_is_closed() {
    swept(
        "use /std/tcp/{Listener, Port}",
        &opening(
            r#"Io/Try/bind(Listener/listen(s, "0.0.0.0", Port/of(8080)), (l) => Listener/accept(s, l))"#,
        ),
        || MockHost::builder().inbound(["ping"]),
        true,
    );
}

// A server's connection is accepted by the branch that serves it, into the serving's scope, so a cut in the pass that accepts one finds it owned, where a branch not yet started once carried it and was dropped unrun.
#[test]
fn served_connections_are_closed() {
    swept(
        "use /std/tcp/{Listener, Port}\n        use /std/ops/{Monad}",
        r#"Io/Try/raise(Listener/serve("0.0.0.0", Port/of(8080), 8, (_) => Io/bind(Io/yield(), (()) => Io/yield()))!)"#,
        || MockHost::builder().inbound(["ping", "pong"]),
        true,
    );
}

/// A server over `serve` whose handler waits an hour, beside a branch that yields a pass for each of its arguments and then answers, which drops the server wherever it waits by then.
const SERVER_CUT: &str = r#"
    use /std/{Nat, List, Io, Proc}
    use /std/tcp/{Listener, Socket, Port}
    use /std/time/{Duration}
    use /std/ops/{Monad}
    def handler(c: Socket) -> Io({}) =>
        Monad/lift(Io/sleep(Duration/of_secs(3600)));
    def served() -> Io({}) =>
        Io/bind(
            Listener/serve("0.0.0.0", Port/of(8080), 8, handler),
            (_) => Io/pure(()));
    def cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    def program() -> Io({}) =>
        let arguments = Proc/args()!;
        let () = Io/select([served(), cutter(List/length(arguments))])!;
        /std/print("cut");
    program()
    "#;

// A server dropped at each pass in turn, the pass that accepts its one connection among them, leaves the host holding nothing: the connection's branch accepts into the serving's scope, so a scope owns it from the step that accepts it, where a branch not yet started once carried it and was dropped unrun.
#[test]
fn a_server_cut_at_any_pass_leaves_no_connection_open() {
    let compiled = compile(SERVER_CUT).expect("the program compiles");

    for passes in 0..6 {
        let (system, io) = MockHost::builder()
            .args(cut_after(passes))
            .inbound(["ping"])
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.output(), b"cut");
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");
    }
}

#[test]
fn served_tls_connections_and_their_configuration_are_closed() {
    swept(
        "use /std/{Str}\n        use /std/tcp/{Listener, Port}\n        use /std/ops/{Monad}",
        r#"Io/Try/raise(
                Listener/serve_tls(
                    "0.0.0.0",
                    Port/of(8443),
                    Str/to_bytes("CERT"),
                    Str/to_bytes("KEY"),
                    8,
                    (_) => Io/bind(Io/yield(), (()) => Io/yield()))!)"#,
        || MockHost::builder().inbound(["ping", "pong"]),
        true,
    );
}

#[test]
fn a_serial_port_is_closed() {
    swept(
        "use /std/{Serial, Path}",
        &opening(
            r#"Serial/open(s, Path/of_str("/dev/ttyUSB0"), Serial/config(Serial/Baud/of(115200)))"#,
        ),
        || MockHost::builder().serial([("/dev/ttyUSB0", vec!["OK\r\n"])]),
        true,
    );
}

#[test]
fn a_child_is_ended_and_its_pipes_are_closed() {
    swept(
        "",
        &opening(
            r#"Proc/Child/spawn(
                    s,
                    Proc {
                        ..Proc/of("greet", []),
                        stdin = Proc/Stdio/piped(),
                        stdout = Proc/Stdio/piped(),
                        stderr = Proc/Stdio/piped() })"#,
        ),
        || MockHost::builder().children([("greet", "hello\n", "", ChildExit::Code(0))]),
        true,
    );
}

// A child is started as its call reads that the disk has answered, and is its scope's in that same step. So one cut while it waits was never started, and has nothing to be ended; and one that had started is ended once, wherever its scope is cut.
#[test]
fn a_child_cut_before_it_starts_is_never_started() {
    let compiled = compile(&raced(
        "",
        &opening(r#"Proc/Child/spawn(s, Proc/of("sleepy", []))"#),
    ))
    .expect("the program compiles");
    let mut kills = Vec::new();

    for passes in 0..PASSES {
        let (system, io) = MockHost::builder()
            .running_children(["sleepy"])
            .args(cut_after(passes))
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");
        kills.push(io.kills().len());
    }

    assert_eq!(kills[0], 0);
    assert_eq!(kills[PASSES - 1], 1);
    assert!(kills.is_sorted(), "{kills:?}");
}

/// A wait for a child whose output is piped, beside a branch that yields a pass for each of its arguments and then answers, which drops the wait wherever it waits by then; and then the output read to its end, with what the wait had taken of it by that pass.
const WAIT_CUT: &str = r#"
    use /std/{Nat, List, Io, Proc, print}
    use /std/ops/{Monad}
    def cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    def program(passes: Nat) -> Io/Try(Io/Error, {}) =>
        Io/Try/scope((s) =>
            let c = Proc/Child/spawn(s, Proc { ..Proc/of("greet", []), stdout = Proc/Stdio/piped() })!;
            let waits() -> Io({}) =>
                let _ = Io/Try/run(Proc/Child/wait(c))!;
                Monad/pure(());
            let () = Io/select([waits(), cutter(passes)])!;
            let output = Io/Reader/new(Proc/Child/stdout(c))!;
            let read = Io/Reader/rest(output)!;
            Io/write(Proc/stdout, read));
    def main() -> Io({}) =>
        let arguments = Proc/args()!;
        let ended = Io/Try/run(program(List/length(arguments)))!;
        match ended | success(()) => Io/pure(()) | failure(e) => print(/std/Show/show(e)) end;
    main()
    "#;

// Dropped at each pass in turn, a wait for a child leaves the host holding nothing once the child's scope ends, and has lost nothing it took: the output is read whole after it, from what it held and from the pipe.
#[test]
fn a_wait_for_a_child_cut_at_any_pass_loses_nothing() {
    let compiled = compile(WAIT_CUT).expect("the program compiles");

    for passes in 0..PASSES {
        let (system, io) = MockHost::builder()
            .args(cut_after(passes))
            .children([("greet", "hello\n", "", ChildExit::Code(0))])
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.output(), b"hello\n", "cut after {passes} passes");
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");
    }
}

// The scripted clock moves only where the host waits, which a branch that only yields never lets it, so the sleep is cut at every count, and its deadline closed each time.
#[test]
fn a_sleep_leaves_no_deadline() {
    swept(
        "use /std/time/{Duration}\n        use /std/ops/{Monad}",
        "Io/Try/scope((_) => Monad/lift(Io/bind(Io/sleep(Duration/of_millis(5)), (()) => Io/pure(()))))",
        MockHost::builder,
        false,
    );
}

/// Every directory a walk stands in is closed, wherever it is cut: as one is opened, and while what it asks waits.
#[test]
fn a_walk_leaves_no_directory_open() {
    swept(
        "use /std/{Path, fs}",
        r#"
            let _ =
                fs/walk(Path/of_str("data"), (_) =>
                    let () = Io/yield()!;
                    Io/Try/pure(true))!;
            Io/Try/pure(())"#,
        || MockHost::builder().files([("data/sub/deep/c.txt", "c")]),
        true,
    );
}

// An accept lets what waits beside it run before it takes a connection, though one is always there, so a branch beside a run of them has its turn.
#[test]
fn an_accept_lets_what_waits_beside_it_run() {
    let source = r#"
        use /std/{Io, print}
        use /std/tcp/{Listener, Port}
        use /std/ops/{Monad}
        def three(s: Io/Scope, l: Listener) -> Io/Try(Io/Error, {}) =>
            let _ = Listener/accept(s, l)!;
            let _ = Listener/accept(s, l)!;
            let _ = Listener/accept(s, l)!;
            Io/Try/pure(());
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let l = Listener/listen(s, "0.0.0.0", Port/of(8080))!;
                let first =
                    Io/select([
                        Io/bind(Io/Try/run(three(s, l)), (_) => Io/pure("every accept")),
                        Io/bind(Io/yield(), (()) => Io/pure("the branch beside them"))])!;
                Monad/lift(print(first)));
        Io/bind(Io/Try/run(program()), (_) => Io/pure(()))
        "#;

    let (system, io) = MockHost::builder().inbound(["a", "b", "c"]).build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"the branch beside them");
}
