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

/// A program racing `action`, a `Try(Io, Io/Error, {})` written over the names `imports` bring, against a branch that yields a pass for each of its arguments and then answers: it prints `ended` where the action answered first, and `cut` where it was dropped.
fn raced(imports: &str, action: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, List, Try, Io, Proc, print}
        ${imports}
        let action() -> Try(Io, Io/Error, {}) =>
            ${action};
        let cutter(k: Nat) -> Io({}) =>
            match k
            | 0 => Io/pure(())
            | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
            end;
        let program() -> Io({}) =>
            let arguments = Proc/args()!;
            let ended =
                Io/select([
                    Io/bind(Try/run(action()), (_) => Io/pure(true)),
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
        r#"Try/scope((s) =>
                let _ = ${open}!;
                let () = Io/yield()!;
                let () = Io/yield()!;
                Try/pure(()))"#,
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
            let opening(s: Io/Scope) -> Io/Within(s, {}) =>
                let _ = Try/run(File/open(s, Path/of_str("data.txt"), File/Mode/read()))!;
                Monad/lift(Io/yield());
            Try/scope((s) =>
                let () = Io/Scope/defer(s, (_) => opening(s))!;
                Try/pure(()))"#,
        || MockHost::builder().files([("data.txt", "x")]),
        true,
    );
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
        "use /std/tcp/{Socket}",
        &opening(r#"Socket/connect(s, "example.com", /std/tcp/Port/of_nat(80))"#),
        || MockHost::builder().net([("example.com:80", "pong")]),
        true,
    );
}

// The connect pends, and so do the flush and the finish of the courtesy its scope ends with, so a cut lands in each of those waits, the courtesy's among them, where the close once followed the courtesy in one description and was dropped with it.
#[test]
fn a_connection_that_waits_at_each_step_is_closed() {
    swept(
        "use /std/tcp/{Socket}",
        &opening(r#"Socket/connect(s, "example.com", /std/tcp/Port/of_nat(80))"#),
        || {
            MockHost::builder()
                .net([("example.com:80", "pong")])
                .connect_pending()
                .pending_flushes(2)
                .pending_finishes(2)
        },
        true,
    );
}

/// A connection made in a scope that answers at once, beside a branch that yields a pass for each of its arguments and then answers, which drops the scope wherever it waits by then.
const CONNECTION_CUT: &str = r#"
    use /std/{Nat, List, Try, Io, Proc}
    use /std/tcp/{Socket}
    let connected() -> Io({}) =>
        Io/bind(
            Try/run(Try/scope((s) => let _ = Socket/connect(s, "example.com", /std/tcp/Port/of_nat(80))!; Try/pure(()))),
            (_) => Io/pure(()));
    let cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    let program() -> Io({}) =>
        let arguments = Proc/args()!;
        let () = Io/select([connected(), cutter(List/length(arguments))])!;
        /std/print("cut");
    program()
    "#;

// A connection's scope answers at once, so its courtesy runs and its flush waits on the host. Dropped at each pass in turn by the branch beside it, the connection is closed wherever it had been opened, and one of those cuts lands while the flush waits: the close is a release of its own, run however the courtesy ended, where it once followed the courtesy in one description and was dropped with it.
#[test]
fn a_connection_whose_courtesy_is_cut_is_still_closed() {
    let compiled = compile(CONNECTION_CUT).expect("the program compiles");
    let mut cut_in_the_courtesy = false;

    for passes in 0..6 {
        let (system, io) = MockHost::builder()
            .args(cut_after(passes))
            .net([("example.com:80", "pong")])
            .pending_flushes(2)
            .build();
        let ended = compiled.run(system, ForeignBindings::empty());
        assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
        assert_eq!(io.output(), b"cut");
        assert_eq!(io.held(), Vec::<&str>::new(), "cut after {passes} passes");

        let events = io.socket_events();
        cut_in_the_courtesy |= events.contains(&SocketEvent::Flushed)
            && !events.contains(&SocketEvent::Finished)
            && events.last() == Some(&SocketEvent::Closed);
    }

    assert!(
        cut_in_the_courtesy,
        "no cut landed while the courtesy's flush waited"
    );
}

#[test]
fn a_tls_connection_is_closed() {
    swept(
        "use /std/tcp/{Socket}",
        &opening(r#"Socket/connect_tls(s, "secure.example", /std/tcp/Port/of_nat(443))"#),
        || MockHost::builder().net([("secure.example:443", "pong")]),
        true,
    );
}

#[test]
fn a_listener_is_closed() {
    swept(
        "use /std/tcp/{Listener}",
        &opening(r#"Listener/listen(s, "0.0.0.0", /std/tcp/Port/of_nat(8080))"#),
        MockHost::builder,
        true,
    );
}

#[test]
fn an_accepted_connection_is_closed() {
    swept(
        "use /std/tcp/{Listener}",
        &opening(
            r#"Try/bind(Listener/listen(s, "0.0.0.0", /std/tcp/Port/of_nat(8080)), (l) => Listener/accept(s, l))"#,
        ),
        || MockHost::builder().inbound(["ping"]),
        true,
    );
}

// A server's connection is accepted by the branch that serves it, into that branch's own scope, so a cut in the pass that accepts one finds it owned, where a branch not yet started once carried it and was dropped unrun.
#[test]
fn served_connections_are_closed() {
    swept(
        "use /std/tcp/{Listener}\n        use /std/ops/{Monad}",
        r#"Try/raise(Io/scope((o) => Listener/serve(o, "0.0.0.0", /std/tcp/Port/of_nat(8080), (_) => Monad/lift(Io/bind(Io/yield(), (()) => Io/yield()))))!)"#,
        || MockHost::builder().inbound(["ping", "pong"]),
        true,
    );
}

/// A server over `serve` whose handler waits an hour, beside a branch that yields a pass for each of its arguments and then answers, which drops the server wherever it waits by then.
const SERVER_CUT: &str = r#"
    use /std/{Nat, List, Io, Proc}
    use /std/tcp/{Listener, Socket}
    use /std/time/{Duration}
    use /std/ops/{Monad}
    let handler(@s: Io/Scope, c: Socket(s)) -> Io/Within(s, {}) =>
        Monad/lift(Io/sleep(Duration/of_secs(3600)));
    let served() -> Io({}) =>
        Io/bind(
            Io/scope((o) => Listener/serve(o, "0.0.0.0", /std/tcp/Port/of_nat(8080), (c) => handler(c))),
            (_) => Io/pure(()));
    let cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    let program() -> Io({}) =>
        let arguments = Proc/args()!;
        let () = Io/select([served(), cutter(List/length(arguments))])!;
        /std/print("cut");
    program()
    "#;

// A server dropped at each pass in turn, the pass that accepts its one connection among them, leaves the host holding nothing: the connection's branch accepts into a scope of its own, so a scope owns it from the step that accepts it, where a branch not yet started once carried it and was dropped unrun.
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
        "use /std/{Str}\n        use /std/tcp/{Listener}\n        use /std/ops/{Monad}",
        r#"Try/raise(
                Io/scope((o) => Listener/serve_tls(
                    o,
                    "0.0.0.0",
                    /std/tcp/Port/of_nat(8443),
                    Str/to_bytes("CERT"),
                    Str/to_bytes("KEY"),
                    (_) => Monad/lift(Io/bind(Io/yield(), (()) => Io/yield()))))!)"#,
        || MockHost::builder().inbound(["ping", "pong"]),
        true,
    );
}

#[test]
fn a_serial_port_is_closed() {
    swept(
        "use /std/{Serial, Path}",
        &opening(r#"Serial/open(s, Path/of_str("/dev/ttyUSB0"), Serial/config(115200))"#),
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
                        ..Proc/new("greet", []),
                        stdin = Proc/Stdio/piped(),
                        stdout = Proc/Stdio/piped(),
                        stderr = Proc/Stdio/piped() })"#,
        ),
        || MockHost::builder().children([("greet", "hello\n", "", ChildExit::Code(0))]),
        true,
    );
}

/// A wait for a child whose output is piped, beside a branch that yields a pass for each of its arguments and then answers, which drops the wait wherever it waits by then; and then the output read to its end, with what the wait had taken of it by that pass.
const WAIT_CUT: &str = r#"
    use /std/{Nat, List, Try, Io, Proc, print}
    use /std/ops/{Monad}
    let cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    let program(passes: Nat) -> Try(Io, Io/Error, {}) =>
        Try/scope((s) =>
            let c = Proc/Child/spawn(s, Proc { ..Proc/new("greet", []), stdout = Proc/Stdio/piped() })!;
            let waits() -> Io/Within(s, {}) =>
                let _ = Try/run(Proc/Child/wait(c))!;
                Monad/pure(());
            let () = Io/Scope/select(s, [waits(), Monad/lift(cutter(passes))])!;
            let output = Io/Reader/new(Proc/Child/stdout(c))!;
            let read = Io/Reader/rest(output)!;
            Monad/lift(Io/write(Proc/stdout, read)));
    let main() -> Io({}) =>
        let arguments = Proc/args()!;
        let ended = Try/run(program(List/length(arguments)))!;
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
        "Try/scope((_) => Monad/lift(Io/bind(Io/sleep(Duration/of_millis(5)), (()) => Io/pure(()))))",
        MockHost::builder,
        false,
    );
}
