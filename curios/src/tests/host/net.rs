//! Calling and serving over the network, TLS, and the foreign declaration that reaches the host through supplied bindings.

use {
    crate::test_support::*,
    curios_abi::{Failure, Handle, HostFront, HostOps, Termination},
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::{Entrypoint, RootSource},
    std::sync::{
        Arc, Mutex,
        atomic::{AtomicUsize, Ordering},
    },
};

/// One exchange with `example.com:80` — a request written whole, the reply read to its end through a reader, and the request's message ended — its reply written out or its failure printed by name.
const EXCHANGE: &str = r#"
    use /std/{Str, Bytes, Show, Io, Proc}
    use /std/tcp/{Socket, Port}
    use /std/ops/{Monad}
    def exchange(c: Socket) -> Io/Try(Io/Error, Bytes) =>
        let () = Io/write(c, Str/to_bytes("GET /\r\n\r\n"))!;
        let r = Io/Reader/new(c)!;
        let reply = Io/Reader/rest(r)!;
        let () = Io/finish(c)!;
        Io/Try/pure(reply);
    def program() -> Io({}) =>
        let r = Io/Try/run(Io/Try/scope((s) => let opened = Socket/connect(s, "example.com", Port/of(80), /std/time/Duration/zero)!; exchange(opened)))!;
        match r
        | success(response) => Io/bind(Io/Try/run(Io/write(Proc/stdout, response)), (_) => Io/pure(()))
        | failure(e) => /std/print(Show/show(e))
        end;
    program()
    "#;

#[test]
fn an_exchange_round_trips_a_scripted_endpoint() {
    let (system, io) = MockHost::builder()
        .net([("example.com:80", "HTTP/1.0 200 OK\r\n\r\nhello")])
        .build();
    run_text(EXCHANGE, system).expect("expected result");
    assert_eq!(io.output(), b"HTTP/1.0 200 OK\r\n\r\nhello");
}

// A name that resolves to two addresses is tried at each in turn: nothing listens at the first, and the exchange is with the second. Where nothing listens at either, the refusal is the answer.
#[test]
fn a_name_of_two_addresses_connects_at_the_one_that_listens() {
    let exchange = compile(EXCHANGE).expect("the exchange compiles");
    let (system, io) = MockHost::builder()
        .resolving("example.com", ["first.example", "second.example"])
        .net([("second.example:80", "HTTP/1.0 200 OK\r\n\r\nhello")])
        .build();
    exchange
        .run(system, ForeignBindings::empty())
        .expect("expected result");
    assert_eq!(io.output(), b"HTTP/1.0 200 OK\r\n\r\nhello");

    let (system, io) = MockHost::builder()
        .resolving("example.com", ["first.example", "second.example"])
        .build();
    exchange
        .run(system, ForeignBindings::empty())
        .expect("expected result");
    assert_eq!(io.output(), b"example.com:80: the connection was refused");
}

/// A host that takes no connection: the first asked for fails as the first of `failures` says and the second as the second does; every other row is answered as `behind` does.
struct Unconnected {
    behind: MockHost,
    asked: AtomicUsize,
    failures: [Failure; 2],
}

impl HostFront for Unconnected {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn socket_connect(&self, _io: Handle, _addr: Box<[u8]>) -> Result<(), Failure> {
        Err(self.failures[self.asked.fetch_add(1, Ordering::Relaxed)])
    }
}

// Where no address takes the connection, the failure is the first one's. The system lists an address this machine has no route to last, so the last failure would say the network is unreachable of a peer that refused.
#[test]
fn a_name_none_of_whose_addresses_connects_fails_as_the_first_does() {
    let (behind, io) = MockHost::builder()
        .resolving("example.com", ["first.example", "second.example"])
        .build();
    compile(EXCHANGE)
        .expect("the exchange compiles")
        .run(
            Unconnected {
                behind,
                asked: AtomicUsize::new(0),
                failures: [Failure::ConnectionRefused, Failure::PermissionDenied],
            },
            ForeignBindings::empty(),
        )
        .expect("expected result");
    assert_eq!(io.output(), b"example.com:80: the connection was refused");
}

/// A program that connects to `example.com:80`, each address given `stagger` to itself, reads what the peer sends to its end, and writes how many milliseconds of the mock's time that took, then what was read or the failure by name. Nothing but the connect waits on the clock.
fn timed(stagger: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Int, Show, Io, Proc, print}
        use /std/tcp/{Socket, Port}
        use /std/time/{Duration, Instant}
        def program() -> Io({}) =>
            let began = Instant/now()!;
            let read =
                Io/Try/run(
                    Io/Try/scope((s) =>
                        let c = Socket/connect(s, "example.com", Port/of(80), ${stagger})!;
                        let r = Io/Reader/new(c)!;
                        Io/Reader/rest(r)))!;
            let ended = Instant/now()!;
            let () = print(Nat/to_str(Int/abs(Duration/to_millis(Instant/diff(ended, began)))))!;
            let () = print(" ")!;
            match read
            | success(reply) => Io/bind(Io/Try/run(Io/write(Proc/stdout, reply)), (_) => Io/pure(()))
            | failure(e) => print(Show/show(e))
            end;
        program()
        "#,
        stagger
    )
}

// An address that does not answer holds back no other: the next is begun once the one before it has had its time to itself, or at once where that one fails, and those begun before it go on. The first connection made is the answer, and the others are closed then, before anything is read of it. Of two made at one instant the earlier address's stands. Where none is made, the failure is told once the first address has failed.
#[test]
fn an_address_that_does_not_answer_holds_back_no_other() {
    const FIRST: &str = "first.example:80";
    const SECOND: &str = "second.example:80";
    const THIRD: &str = "third.example:80";

    let patient = compile(&timed("Duration/of_millis(250)")).expect("the program compiles");
    let at_once = compile(&timed("Duration/zero")).expect("the program compiles");

    for (client, answered, listening, said, cut) in [
        // Silent, then one that listens.
        (&patient, vec![(FIRST, None)], vec![SECOND], "250 second", 1),
        // Refused, then one that listens: no wait.
        (&patient, vec![], vec![SECOND], "0 second", 0),
        // Refused, silent, and one that listens: one wait, the second's.
        (&patient, vec![(SECOND, None)], vec![THIRD], "250 third", 1),
        // Silent, refused, and one that listens: one wait.
        (&patient, vec![(FIRST, None)], vec![THIRD], "250 third", 1),
        // Two silent: two waits.
        (
            &patient,
            vec![(FIRST, None), (SECOND, None)],
            vec![THIRD],
            "500 third",
            2,
        ),
        // The first answers after the second is begun, and before it.
        (
            &patient,
            vec![(FIRST, Some(300)), (SECOND, Some(100))],
            vec![FIRST, SECOND],
            "300 first",
            1,
        ),
        // Both at one instant.
        (
            &patient,
            vec![(FIRST, Some(300)), (SECOND, Some(50))],
            vec![FIRST, SECOND],
            "300 first",
            1,
        ),
        // The second answers before the first.
        (
            &patient,
            vec![(FIRST, Some(600)), (SECOND, Some(50))],
            vec![FIRST, SECOND],
            "300 second",
            1,
        ),
        // None: the others have failed by 250, and the first at 300.
        (
            &patient,
            vec![(FIRST, Some(300))],
            vec![],
            "300 example.com:80: the connection was refused",
            0,
        ),
        // No time to itself: the fastest of three.
        (
            &at_once,
            vec![(FIRST, Some(300)), (SECOND, Some(200)), (THIRD, Some(100))],
            vec![FIRST, SECOND, THIRD],
            "100 third",
            2,
        ),
    ] {
        let (system, io) = MockHost::builder()
            .resolving(
                "example.com",
                ["first.example", "second.example", "third.example"],
            )
            .net(
                listening
                    .iter()
                    .map(|endpoint| (*endpoint, endpoint.split('.').next().expect("a name"))),
            )
            .connect_after(answered.clone())
            .build();
        client
            .run(system, ForeignBindings::empty())
            .expect("expected result");

        let mut events = vec![SocketEvent::Closed; cut];
        if !listening.is_empty() {
            events.extend([SocketEvent::Ended, SocketEvent::Closed]);
        }
        assert_eq!(String::from_utf8_lossy(&io.output()), said, "{answered:?}");
        assert_eq!(io.socket_events(), events, "{answered:?}");
        assert_eq!(io.held(), Vec::<&str>::new(), "{answered:?}");
    }
}

// A network that drops what one family is sent holds the other back by one attempt, however many addresses that family has: of eight of IPv6 that say nothing, which the resolver puts first, and one of IPv4 that listens, the last is tried second. Tried in the resolver's order, it would be reached after two seconds.
#[test]
fn a_silent_family_holds_the_other_back_by_one_attempt() {
    let silent = (1..=8)
        .map(|host| format!("2001:db8::{host}"))
        .collect::<Vec<_>>();
    let (system, io) = MockHost::builder()
        .resolving(
            "example.com",
            silent.iter().map(String::as_str).chain(["192.0.2.1"]),
        )
        .net([("192.0.2.1:80", "reached")])
        .connect_after(silent.iter().map(|host| (format!("{host}:80"), None)))
        .build();

    compile(&timed("Duration/of_millis(250)"))
        .expect("the program compiles")
        .run(system, ForeignBindings::empty())
        .expect("expected result");

    assert_eq!(String::from_utf8_lossy(&io.output()), "250 reached");
    assert_eq!(
        io.socket_events(),
        [SocketEvent::Closed, SocketEvent::Ended, SocketEvent::Closed]
    );
    assert_eq!(io.held(), Vec::<&str>::new());
}

// Connecting to an endpoint that was never scripted is refused, and the status decodes to `connection_refused()`.
#[test]
fn an_exchange_with_an_unscripted_endpoint_is_refused() {
    assert_eq!(run(EXCHANGE), b"example.com:80: the connection was refused");
}

// A connect to a remote peer goes pending: the connect suspends on a watch of the socket's writability, `finish_connect` reads the outcome once the host's wait has reported it, and only then is the request sent. A refusal arrives the same way, deferred to the settle, and decodes to `connection_refused()` as a synchronous one does.
#[test]
fn a_pending_connect_is_awaited_before_the_request_is_sent() {
    let exchange = compile(EXCHANGE).expect("the exchange compiles");
    let (system, io) = MockHost::builder()
        .net([("example.com:80", "pong")])
        .connect_pending()
        .build();
    exchange
        .run(system, ForeignBindings::empty())
        .expect("expected result");
    assert_eq!(io.output(), b"pong");

    let (system, io) = MockHost::builder().connect_pending().build();
    exchange
        .run(system, ForeignBindings::empty())
        .expect("expected result");
    assert_eq!(io.output(), b"example.com:80: the connection was refused");
}

// A connection's message is ended by the body that wrote it, and the scope then closes the connection and says nothing. A finish that waits, as a TLS stream's does behind its closure alert, is parked on.
#[test]
fn a_connection_is_finished_by_its_body_and_closed_by_its_scope() {
    let exchange = compile(EXCHANGE).expect("the exchange compiles");
    for waits in [0, 2] {
        let (system, io) = MockHost::builder()
            .net([("example.com:80", "pong")])
            .pending_finishes(waits)
            .build();
        exchange
            .run(system, ForeignBindings::empty())
            .expect("expected result");
        assert_eq!(io.output(), b"pong");
        assert_eq!(
            io.socket_events(),
            [
                SocketEvent::Wrote(9),
                SocketEvent::Ended,
                SocketEvent::Finished,
                SocketEvent::Closed,
            ]
        );
    }
}

// How a message is ended without losing it, as `/std/tcp/Socket` says of `Io/finish`: the sending half first, then what the peer still sends, read within as many bytes and as long as it is allowed, and the close left to the scope. A peer that closes is read to its end, and one that never does is given up on.
#[test]
fn a_message_is_ended_and_its_peer_read_on_before_the_close() {
    let answered = compile(
        r#"
        use /std/{Str, Bytes, Show, Io}
        use /std/tcp/{Socket, Port}
        use /std/time/{Duration}
        def answer(c: Socket, message: Bytes) -> Io/Try(Io/Error, {}) =>
            let () = Io/write(c, message)!;
            let () = Io/finish(c)!;
            let r = Io/Reader/within(c, 65536)!;
            let _ = Io/timeout(Duration/of_secs(5), Io/Try/run(Io/Reader/rest(r)))!;
            Io/Try/pure(());
        def program() -> Io({}) =>
            let r = Io/Try/run(Io/Try/scope((s) =>
                let c = Socket/connect(s, "example.com", Port/of(80), Duration/zero)!;
                answer(c, Str/to_bytes("hello"))))!;
            match r
            | success(()) => Io/pure(())
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
    )
    .expect("the program compiles");

    let peer = || [("example.com:80", vec!["late"])];
    for (host, ended) in [
        (MockHost::builder().net_chunks(peer()), true),
        (MockHost::builder().net_open(peer()), false),
    ] {
        let (system, io) = host.build();
        answered
            .run(system, ForeignBindings::empty())
            .expect("expected result");
        assert_eq!(io.output(), b"");
        let mut expected = vec![SocketEvent::Wrote(5), SocketEvent::Finished];
        if ended {
            expected.push(SocketEvent::Ended);
        }
        expected.push(SocketEvent::Closed);
        assert_eq!(io.socket_events(), expected);
    }
}

// A body that raises after it wrote has not ended its message, so its connection is closed with nothing said: the peer, which reads an end where one is written, reads a message cut short.
#[test]
fn a_connection_whose_body_raises_is_closed_with_nothing_said() {
    let raised = EXCHANGE.replace(
        "let r = Io/Reader/new(c)!;",
        "let _: {} = Io/Try/raise(Io/Error/of(Io/Error/closed()))!;\n        let r = Io/Reader/new(c)!;",
    );
    let (system, io) = MockHost::builder()
        .net([("example.com:80", "pong")])
        .build();
    run_text(&raised, system).expect("expected result");
    assert_eq!(io.output(), b"it is closed");
    assert_eq!(
        io.socket_events(),
        [SocketEvent::Wrote(9), SocketEvent::Closed]
    );
}

// A write is one host call where the host hands the message on whole, and is followed by a flush only where the host says it still holds some: one that waits, as a TLS stream's does while its records wait for the socket, is asked again until it drains.
#[test]
fn a_write_is_flushed_only_where_the_host_still_holds_some() {
    let exchange = compile(EXCHANGE).expect("the exchange compiles");
    for (waits, flushes) in [(0, 0), (2, 3)] {
        let (system, io) = MockHost::builder()
            .net([("example.com:80", "pong")])
            .pending_flushes(waits)
            .build();
        exchange
            .run(system, ForeignBindings::empty())
            .expect("expected result");
        assert_eq!(io.output(), b"pong");
        assert_eq!(
            io.socket_events(),
            [
                vec![SocketEvent::Wrote(9)],
                vec![SocketEvent::Flushed; flushes],
                vec![
                    SocketEvent::Ended,
                    SocketEvent::Finished,
                    SocketEvent::Closed,
                ],
            ]
            .concat()
        );
    }
}

// A peer that resets the connection is a failure with a name, the same on every system, where its errno is not.
#[test]
fn a_peer_that_resets_reads_as_connection_reset() {
    let (system, io) = MockHost::builder()
        .net_reset([("example.com:80", vec!["par"])])
        .build();
    run_text(EXCHANGE, system).expect("expected result");
    assert_eq!(io.output(), b"the connection was reset");
}

/// A scope over the socket `open` connects into it, the body reading one chunk off it and answering it.
fn read_one_chunk(open: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Bytes, Show, Io, Proc}
        use /std/tcp/{Socket, Port}
        def program() -> Io({}) =>
            let r = Io/Try/run(Io/Try/scope((scope) =>
                let s = ${open}!;
                let c = Io/read(s, 64)!;
                Io/Try/pure(match c | bytes(b, @_) => b | _ => 0x[] end)))!;
            match r
            | success(bytes) => Io/bind(Io/Try/run(Io/write(Proc/stdout, bytes)), (_) => Io/pure(()))
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
        open
    )
}

// `connect` opens the socket into the scope, which closes it as it ends; `Io/read` pulls the scripted bytes off it inside the scope.
#[test]
fn connect_opens_a_connected_socket_into_its_scope() {
    let source = read_one_chunk(
        r#"Socket/connect(scope, "db.internal", Port/of(5432), /std/time/Duration/zero)"#,
    );

    let (system, io) = MockHost::builder()
        .net([("db.internal:5432", "PONG")])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"PONG");
}

// TLS client: `connect_tls` files the session on the connected socket before the body runs. The mock host serves the scripted endpoint cleartext (no real handshake under test), so the upgrade is a no-op identity and the round-trip still succeeds — exercising the wiring, types, and intrinsic threading end to end through codegen.
#[test]
fn connect_tls_upgrades_and_reads() {
    let source = read_one_chunk(
        r#"Socket/connect_tls(scope, "secure.example", Port/of(443), /std/time/Duration/zero)"#,
    );

    let (system, io) = MockHost::builder()
        .net([("secure.example:443", "SECURE-PONG")])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"SECURE-PONG");
}

/// A server over `serve`, the handler echoing each request under `prefix`, with `listener` the `serve` or `serve_tls` call to make.
fn echo_server(listener: &str, prefix: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Bytes, Show, Io}
        use /std/tcp/{Listener, Socket, Port}
        use /std/ops/{Monad}
        def handler(c: Socket) -> Io({}) =>
            let r = Io/Try/run(Io/read(c, 64))!;
            match r
            | success(bytes(bytes, @_)) =>
                let _ = Io/Try/run(Io/write(c, 0x[..Str/to_bytes("${prefix}"), ..bytes]))!;
                Monad/pure(())
            | _ => Monad/pure(())
            end;
        def program() -> Io({}) =>
            let why = ${listener}!;
            /std/print(Show/show(why));
        program()
        "#,
        prefix,
        listener
    )
}

// Server network IO: `serve` binds a listener, pulls the scripted inbound connection, and runs the handler per connection — which reads the request off the socket and writes a response the host captures. The exhausted inbound queue fails each `accept` after it, and the one tried once the connection has ended ends the serving and closes the bracketed listener.
#[test]
fn serve_handles_a_scripted_inbound_connection() {
    let source = echo_server(
        r#"Listener/serve("0.0.0.0", Port/of(8080), 8, handler)"#,
        "echo: ",
    );

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.captures(), vec![b"echo: ping".to_vec()]);
}

// A server stops only where its listener fails with no connection open, and `serve` answers why: the scripted host's accept fails once its connections are spent, and the server that answered the one it had answers that failure.
#[test]
fn serve_answers_the_failure_its_accept_stopped_on() {
    let source = echo_server(
        r#"Listener/serve("0.0.0.0", Port/of(8080), 8, handler)"#,
        "echo: ",
    );

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.captures(), vec![b"echo: ping".to_vec()]);
    assert_eq!(io.output(), b"0.0.0.0:8080: nothing is there");
}

// A server holds as many connections at once as it states and no more, whether that is fewer than come or more: each handler waits some passes and leaves the most it saw open beside its own.
#[test]
fn serve_holds_as_many_connections_as_it_states() {
    for (connections, most) in [(1, "1"), (2, "2"), (4, "4"), (9, "4")] {
        let source = fill!(
            r#"
            use /std/{Nat, Box, Io}
            use /std/tcp/{Listener, Socket, Port}
            def passes(k: Nat) -> Io({}) =>
                match k
                | 0 => Io/pure(())
                | j + 1 => Io/bind(Io/yield(), (()) => passes(j))
                end;
            def handler(open: Box(Nat), most: Box(Nat)) -> (Socket) -> Io({}) =>
                (_) =>
                    let now = Box/change(open, (n) => (n + 1, n + 1))!;
                    let () = Box/update(most, (m) => Nat/max(m, now))!;
                    let () = passes(20)!;
                    Box/update(open, (n) => n - 1);
            def program() -> Io({}) =>
                let open = Box/new(0)!;
                let most = Box/new(0)!;
                let _ = Listener/serve("0.0.0.0", Port/of(8080), ${connections}, handler(open, most))!;
                let seen = Box/get(most)!;
                /std/print(Nat/to_str(seen));
            program()
            "#,
            connections
        );

        let (system, io) = MockHost::builder().inbound(["a", "b", "c", "d"]).build();
        run_text(&source, system).expect("expected result");
        assert_eq!(io.output(), most.as_bytes(), "{connections} stated");
        assert_eq!(io.captures().len(), 4, "every connection is served");
    }
}

/// A host whose accept fails for want of a descriptor at its call `refused`, counted from none, every other answered as `behind` does.
struct Exhausted {
    behind: MockHost,
    accepts: AtomicUsize,
    refused: usize,
}

impl HostFront for Exhausted {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn socket_accept(&self, h: Handle) -> Result<Handle, Failure> {
        match self.accepts.fetch_add(1, Ordering::Relaxed) == self.refused {
            true => Err(Failure::TooManyFiles),
            false => self.behind.socket_accept(h),
        }
    }
}

// An accept that fails while a connection is open is tried again when it ends, so the peer behind it is served; one that fails with none open is what ends the serving, and its answer.
#[test]
fn serve_tries_a_failed_accept_again_when_a_connection_ends() {
    // Each handler waits some passes before it answers, so its connection is open when the accept beside it fails.
    let source = r#"
        use /std/{Str, Show, Io}
        use /std/tcp/{Listener, Socket, Port}
        def handler(c: Socket) -> Io({}) =>
            let () = Io/yield()!;
            let () = Io/yield()!;
            let () = Io/yield()!;
            let _ = Io/Try/run(Io/write(c, Str/to_bytes("served")))!;
            Io/pure(());
        def program() -> Io({}) =>
            let why = Listener/serve("0.0.0.0", Port/of(8080), 8, handler)!;
            /std/print(Show/show(why));
        program()
        "#;

    for (refused, served, why) in [
        (1, 2, "0.0.0.0:8080: nothing is there"),
        (0, 0, "0.0.0.0:8080: too many files are open"),
    ] {
        let (behind, io) = MockHost::builder().inbound(["ping", "pong"]).build();
        let system = Exhausted {
            behind,
            accepts: AtomicUsize::new(0),
            refused,
        };
        run_text(source, system).expect("expected result");
        assert_eq!(io.captures(), vec![b"served".to_vec(); served]);
        assert_eq!(io.output(), why.as_bytes());
    }
}

// A handler ends its own message: one that does leaves its connection finished and then closed, and one that answers without it leaves it closed with nothing said.
#[test]
fn serve_closes_a_connection_and_its_handler_finishes_it() {
    let broken_off = echo_server(
        r#"Listener/serve("0.0.0.0", Port/of(8080), 8, handler)"#,
        "echo: ",
    );
    let finished = broken_off.replacen(
        "Monad/pure(())",
        "Io/bind(Io/Try/run(Io/finish(c)), (_) => Monad/pure(()))",
        1,
    );

    for (source, said) in [
        (&broken_off, vec![]),
        (&finished, vec![SocketEvent::Finished]),
    ] {
        let (system, io) = MockHost::builder().inbound(["ping"]).build();
        run_text(source, system).expect("expected result");
        assert_eq!(
            io.socket_events(),
            [
                vec![SocketEvent::Wrote(10)],
                said,
                vec![SocketEvent::Closed]
            ]
            .concat()
        );
    }
}

// A handler uses what the program holds open around the server: it writes to a file of the scope the server runs in.
#[test]
fn a_handler_writes_to_a_file_open_around_its_server() {
    let source = r#"
        use /std/{File, Path, Str, Io}
        use /std/tcp/{Listener, Port}
        use /std/ops/{Monad}
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let log = File/open(s, Path/of_str("log.txt"), File/Mode/write())!;
                let _ = Listener/serve("0.0.0.0", Port/of(8080), 8, (_) =>
                    let _ = Io/Try/run(Io/write(log, Str/to_bytes("served;")))!;
                    Monad/pure(()))!;
                Io/Try/pure(()));
        Io/bind(Io/Try/run(program()), (_) => Io/pure(()))
        "#;

    let (system, io) = MockHost::builder().inbound(["ping", "pong"]).build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.file(b"log.txt"), Some(b"served;served;".to_vec()));
}

// A server waits for its own connections and no other child of the scope it is asked for in: it answers while one that never ends still runs.
#[test]
fn serve_answers_while_a_child_of_its_caller_still_runs() {
    let source = r#"
        use /std/{Show, Io}
        use /std/tcp/{Listener, Port}
        use /std/ops/{Monad}
        Io/scope((s) =>
            let _ = Io/spawn(s, Io/never(@{}))!;
            let why = Listener/serve("0.0.0.0", Port/of(8080), 8, (_) => Monad/pure(()))!;
            Monad/lift(/std/print(Show/show(why))))
        "#;

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(source, system).expect("the server answers");
    assert_eq!(io.output(), b"0.0.0.0:8080: nothing is there");
}

// Server TLS termination: `serve_tls` builds a config token, then files the server session on each accepted connection before the handler runs. The mock host runs cleartext, so the upgrade is a no-op identity and the handler echoes the scripted request the host captures.
#[test]
fn serve_tls_handles_a_scripted_inbound_connection() {
    let source = echo_server(
        r#"Listener/serve_tls("0.0.0.0", Port/of(8443), Str/to_bytes("CERT"), Str/to_bytes("KEY"), 8, handler)"#,
        "tls: ",
    );

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.captures(), vec![b"tls: ping".to_vec()]);
}

// The loop written by hand: `listen`, one `accept`, the exchange over the accepted socket, and both closed by the scope they were opened into — the pieces `serve` is made of, reachable on their own.
#[test]
fn listen_and_accept_serve_one_connection_by_hand() {
    let source = r#"
        use /std/{Str, Bytes, Result, Show, Io}
        use /std/tcp/{Listener, Socket, Port}
        use /std/ops/{Monad}
        def session() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let l = Listener/listen(s, "0.0.0.0", Port/of(8080))!;
                let c = Listener/accept(s, l)!;
                let r = Io/read(c, 64)!;
                let reply =
                    match r
                    | bytes(bytes, @_) => Io/write(c, 0x[..Str/to_bytes("one: "), ..bytes])
                    | _ => Io/Try/pure(())
                    end;
                reply);
        def program() -> Io({}) =>
            let r = Io/Try/run(session())!;
            match r
            | success(_) => Io/pure(())
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#;

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.captures(), vec![b"one: ping".to_vec()]);
}

/// `http/perform` against `example.com:80`, the status, content type and body printed, or the failure's arm.
const HTTP_GET: &str = r#"
    use /std/{Str, Nat, Option, Result, http, Io}
    def program() -> Io({}) =>
        let r = Io/Try/run(http/perform(http/Request/get(http/Url/of_str("http://example.com/"))))!;
        match r
        | success(response) =>
            let ct =
                Option/unwrap_or(
                    Option/bind(http/Response/header(response, "Content-Type"), http/Field/Value/try_to_str),
                    "none");
            let body = Result/unwrap_or(Str/try_of_bytes(response.body), "bad body");
            /std/print(Str/flatten([Nat/to_str(response.status.code), " ", ct, " ", body]))
        | failure(e) =>
            match e
            | net(_) => /std/print("net")
            | refused(_) => /std/print("refused")
            | incomplete(_) => /std/print("incomplete")
            | timeout() => /std/print("timeout")
            | redirected(_) => /std/print("redirected")
            | unresolvable(_) => /std/print("unresolvable")
            end
        end;
    program()
    "#;

// HTTP client: `http/perform` renders a `Request`, sends it through `/std/tcp`, and reads the reply off the socket as its framing delimits it — the framing core end to end through codegen.
#[test]
fn http_perform_parses_a_scripted_response() {
    // The bytes past `Content-Length: 5` are no part of the reply, which leaves the body exactly "hello".
    let (system, io) = MockHost::builder()
        .net([(
            "example.com:80",
            "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5\r\n\r\nhello AND MORE",
        )])
        .build();
    run_text(HTTP_GET, system).expect("expected result");
    assert_eq!(io.output(), b"200 text/plain hello");
}

/// An embedder answers a row that does not return by ending the program at once: the code its `Termination` carries is the run's, and nothing after the call runs.
#[test]
fn an_embedder_ends_the_program_through_a_row_that_does_not_return() {
    let source = r#"
        foreign abort(Byte) -> Never;
        def entry() -> /std/Io({}) =>
            let _ = abort(@{}, 7)!;
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/abort", Termination);

    let (system, io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 7);
    assert!(io.output().is_empty());
}

#[test]
fn foreign_declaration_runs_through_supplied_bindings() {
    // `double` has no host meaning at all — it's purely an embedder-supplied function, wired up via the store `compile_entrypoint` hands back and exercised end to end through `run_wasm`, not the compiler's own `sys` implementations.
    let source = r#"
        foreign double(Nat) -> Nat;
        def entry() -> /std/Io({}) =>
            let _ = /std/Proc/exit(@{}, /std/Byte/low(double(21)!))!;
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/double", |x: u64| x * 2);

    let (system, io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 42);
    assert!(io.output().is_empty());
}

/// A `Byte` crosses as its word in both directions, at both ends of its range: the embedder's function sees the byte the guest sent and the guest reads back the one it answered, with nothing narrowed or widened on the way.
#[test]
fn a_foreign_byte_crosses_as_its_word_in_both_directions() {
    let source = r#"
        foreign flip(Byte) -> Byte;
        def entry() -> /std/Io({}) =>
            let top = flip(0)!;
            let bottom = flip(255)!;
            let _ = /std/Proc/exit(@{}, match /std/Byte/to_nat(bottom) == 0 | true => top | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/flip", |byte: u8| 255 - byte);

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 255);
}

/// The whole `Flt` boundary in one pass: the guest reads the `f64` out of its box for the operand, and the host takes and returns a plain number.
///
/// **Nothing boxes the result here.** Its only use is a comparison, which wants the raw carrier, so the representation analysis holds the returned parameter in an `f64` register and no `$flt` is ever allocated. A boxing step at the call site would have built one for a value nothing reads as a reference.
///
/// The comparison is what makes this an assertion rather than a smoke test: a number that arrived in the wrong carrier is not an `Flt` that `Flt/eql` can read, so the exit code says the value came back usable rather than merely that the call returned.
#[test]
fn a_foreign_flt_crosses_raw_in_both_directions() {
    let source = r#"
        foreign halve(Flt) -> Flt;
        def entry() -> /std/Io({}) =>
            let halved = halve(/std/Flt/of_nat(84))!;
            let matched = /std/Flt/eql(halved, /std/Flt/of_nat(42));
            let _ = /std/Proc/exit(@{}, match matched | true => 7 | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/halve", |x: f64| x / 2.0);

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 7, "the halved float compared equal to 42.0");
}

/// An `Flt` that is *not* the last result, which is the shape a position restriction would have forbidden.
///
/// Each result lands in a parameter held at its own carrier — the float in an `f64` register, the status as the guest boxed it — so where the float sits in the tuple costs nothing and needs no stack juggling. This is the test that stops the withdrawal rule in `represent.rs` from being widened.
#[test]
fn a_foreign_flt_may_stand_before_another_result() {
    let source = r#"
        foreign probe(Nat) -> {value: Flt, status: Nat};
        def entry() -> /std/Io({}) =>
            let answered = probe(3)!;
            let matched = /std/Flt/eql(answered.value, /std/Flt/of_nat(6));
            let _ = /std/Proc/exit(@{}, match matched | true => /std/Byte/low(answered.status) | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/probe", |n: u64| (n as f64 * 2.0, n + 4));

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(
        code, 7,
        "the float matched and the status beside it came back"
    );
}

/// A reference that is not the last result, and more than one of them: the guest waits the results out in locals and embeds each where it stands, so a byte string before a count and a list of byte strings after it each read back as the embedder answered them.
#[test]
fn a_foreign_record_may_answer_references_in_any_slot() {
    let source = r#"
        use /std/{Bytes, List, Nat, Str}
        foreign split(Bytes) -> {head: Bytes, count: Nat, rest: List(Bytes)};
        def entry() -> /std/Io({}) =>
            let r = split(0x[1, 2, 3])!;
            /std/print(Str/flatten([
                Nat/to_str(Bytes/to_nat(r.head)), " ",
                Nat/to_str(r.count), " ",
                Str/join(List/map(r.rest, (b) => Nat/to_str(Bytes/to_nat(b))), ","),
            ]));
        entry()
        "#;

    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("failed to parse source");
    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/split", |bytes: Box<[u8]>| {
        (
            Box::<[u8]>::from(&bytes[..1]),
            7u64,
            vec![Box::<[u8]>::from(&bytes[1..2]), Box::from(&bytes[2..])],
        )
    });

    let (system, io) = MockHost::builder().build();
    run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(io.output(), b"1 7 2,3");
}

/// A list of scalars crosses one flat element per value, narrowed on the way out and boxed on the way back as a lone scalar is, so the host reads and answers plain numbers: a `Nat` the host doubles past `2⁶³` comes back whole, an `Int` past the 32-bit word crosses zero both ways, and a `Bool` list keeps its order.
#[test]
fn a_list_of_scalars_crosses_flat_in_both_directions() {
    let source = r#"
        foreign nats(List(Nat)) -> List(Nat);
        foreign ints(List(Int)) -> List(Int);
        foreign flags(List(Bool)) -> List(Bool);
        def entry() -> /std/Io({}) =>
            let n = nats([1, 6000000000000000000])!;
            let i = ints([-5, +7, -3000000000])!;
            let f = flags([true, false])!;
            let matched = n == [2, 12000000000000000000] && i == [+5, -7, +3000000000] && f == [false, true];
            let _ = /std/Proc/exit(@{}, match matched | true => 7 | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/nats", |xs: Vec<u64>| {
        xs.into_iter().map(|x| x * 2).collect::<Vec<u64>>()
    });
    bindings.define("/ints", |xs: Vec<i64>| {
        xs.into_iter().map(|x| -x).collect::<Vec<i64>>()
    });
    bindings.define("/flags", |xs: Vec<bool>| {
        xs.into_iter().rev().collect::<Vec<bool>>()
    });

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 7, "every list came back as the host answered it");
}

/// An option crosses both ways, over a scalar and over a reference, as a lone result and as a record's field: `none` as nothing, and `some` as the one value it holds.
#[test]
fn an_option_crosses_both_ways() {
    let source = r#"
        use /std/{Bool, Bytes, Option, Str, Io}
        foreign succ(Option(Nat)) -> Option(Nat);
        foreign shout(Option(Bytes)) -> {seen: Bool, text: Option(Bytes)};
        def entry() -> /std/Io({}) =>
            let a = succ(Option/some(41))!;
            let b = succ(Option/none())!;
            let c = shout(Option/some(Str/to_bytes("hi")))!;
            let d = shout(Option/none())!;
            let matched = Option/unwrap_or(a, 0) == 42
                && Option/is_none(b)
                && c.seen
                && Option/unwrap_or(c.text, 0x[]) == Str/to_bytes("HI")
                && d.seen == false
                && Option/is_none(d.text);
            let _ = /std/Proc/exit(@{}, match matched | true => 7 | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/succ", |n: Option<u64>| n.map(|n| n + 1));
    bindings.define("/shout", |text: Option<Box<[u8]>>| {
        (
            text.is_some(),
            text.map(|text| text.to_ascii_uppercase().into_boxed_slice()),
        )
    });

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 7, "every option came back as the host answered it");
}

/// An option of a handle crosses both ways: `none` as nothing, and `some` as the handle it holds, be it standard input, whose i31 `0` is not null, or one its host made.
#[test]
fn an_option_of_a_handle_crosses_both_ways() {
    let source = r#"
        use /std/{Bool, Option, Io}
        foreign made(Nat) -> Option(Handle);
        foreign pass(Option(Handle)) -> Option(Handle);
        def entry() -> /std/Io({}) =>
            let absent = made(0)!;
            let input = made(1)!;
            let held = made(2)!;
            let a = pass(absent)!;
            let b = pass(input)!;
            let c = pass(held)!;
            let _ = pass(a)!;
            let _ = pass(b)!;
            let _ = pass(c)!;
            let matched = Option/is_none(a) && Option/is_none(b) == false && Option/is_none(c) == false;
            let _ = /std/Proc/exit(@{}, match matched | true => 7 | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let held = Handle::Held(Arc::new(()));
    let made = held.clone();
    let passed = Arc::new(Mutex::new(Vec::new()));
    let seen = Arc::clone(&passed);
    let mut bindings = ForeignBindings::empty();
    bindings.define("/made", move |n: u64| match n {
        0 => None,
        1 => Some(Handle::Stdin),
        _ => Some(made.clone()),
    });
    bindings.define("/pass", move |handle: Option<Handle>| {
        seen.lock().unwrap().push(handle.clone());

        handle
    });

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 7, "every option came back as the host answered it");
    let once = [None, Some(Handle::Stdin), Some(held)];
    assert_eq!(*passed.lock().unwrap(), [once.clone(), once].concat());
}

/// An element past the wire stops the program, as a lone argument does: the guest narrows each one before the call, so the host never sees a number it would have to read as something else.
#[test]
fn a_list_element_past_the_wire_is_refused() {
    let source = r#"
        use /std/{Nat, Bytes, Option, Io}
        foreign nats(List(Nat)) -> List(Nat);
        def entry() -> /std/Io({}) =>
            let v = /std/Proc/env("CURIOS_UNSET_LIST")!;
            let _ = nats([1, Nat/shl(1, 70) + Bytes/length(Option/unwrap_or(v, 0x[]))])!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(&Judging::default(), &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/nats", |xs: Vec<u64>| xs);

    let (system, _io) = MockHost::builder().build();
    let refusal =
        run_wasm(&module, foreigns, system, bindings).expect_err("the element is past the wire");
    assert!(
        refusal.contains("takes a Nat below 2^64 only"),
        "stopped, but not on the wire:\n{refusal}"
    );
}

/// The last number the wire carries crosses whole, out and back, and the next is refused by the sentence that names its type, alone, in a list and in an option alike: a `Nat` up to `2⁶⁴ - 1`, and an `Int` from `-2⁶³` to `2⁶³ - 1`. The program is handed no argument, or one that makes the number the next, and two more for each way it crosses.
#[test]
fn the_last_number_the_wire_carries_crosses_whole_and_the_next_is_refused() {
    for (type_, edge, refused) in [
        (
            "Nat",
            "18446744073709551615 + past",
            "a foreign function takes a Nat below 2^64 only",
        ),
        (
            "Int",
            "+9223372036854775807 + Int/of_nat(past)",
            "a foreign function takes an Int from -2^63 to 2^63 - 1 only",
        ),
        (
            "Int",
            "-9223372036854775808 - Int/of_nat(past)",
            "a foreign function takes an Int from -2^63 to 2^63 - 1 only",
        ),
    ] {
        let compiled = compile(&fill!(
            r#"
            use /std/{Nat, Int, List, Option, Io, Proc, print}
            foreign alone(${type_}) -> ${type_};
            foreign listed(List(${type_})) -> List(${type_});
            foreign held(Option(${type_})) -> Option(${type_});
            def entry() -> Io({}) =>
                let given = List/length(Proc/args()!);
                let past = given % 2;
                let edge = ${edge};
                let same =
                    (match given / 2
                    | 0 =>
                        let back = alone(edge)!;
                        Io/pure(back == edge)
                    | 1 =>
                        let back = listed([edge])!;
                        Io/pure(back == [edge])
                    | _ =>
                        let back = held(Option/some(edge))!;
                        Io/pure(match back | some(number) => number == edge | none() => false end)
                    end)!;
                print(match same | true => "whole" | false => "changed" end);
            entry()
            "#,
            type_,
            edge
        ))
        .expect("the crossings compile");

        for given in 0..6 {
            let mut bindings = ForeignBindings::empty();
            match type_ {
                "Nat" => {
                    bindings.define("/alone", |n: u64| n);
                    bindings.define("/listed", |ns: Vec<u64>| ns);
                    bindings.define("/held", |n: Option<u64>| n);
                }
                _ => {
                    bindings.define("/alone", |n: i64| n);
                    bindings.define("/listed", |ns: Vec<i64>| ns);
                    bindings.define("/held", |n: Option<i64>| n);
                }
            }
            let (system, io) = MockHost::builder()
                .args(named(&vec!["argument"; given]))
                .build();
            let ran = compiled
                .run(system, bindings)
                .map_err(|stop| stop.to_string());

            match given % 2 {
                0 => {
                    assert_eq!(ran, Ok(0), "{edge}, handed {given}");
                    assert_eq!(io.output(), b"whole", "{edge}, handed {given}");
                }
                _ => {
                    let refusal = ran.expect_err("the number is past the wire");
                    assert!(
                        refusal.contains(refused),
                        "{edge}, handed {given}: {refusal}"
                    );
                }
            }
        }
    }
}
