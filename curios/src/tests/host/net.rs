//! Calling and serving over the network, TLS, and the foreign declaration that reaches the host through supplied bindings.

use {
    crate::test_support::*,
    curios_abi::Termination,
    curios_common::fill,
    curios_elab::DEFAULT_BUDGET,
    curios_module::RootSource,
    curios_native::{ForeignBindings, test_support::*},
    curios_pipeline::compile_with_prelude,
    curios_surface::Entrypoint,
};

/// One exchange with `example.com:80` — a request written whole and the reply read to its end through a reader — its reply written out or its failure printed by name.
const EXCHANGE: &str = r#"
    use /std/{Str, Bytes, Show, Try, Io, Proc};
    use /std/tcp/{Socket};
    let exchange(c: Socket) -> Try(Io, Io/Error, Bytes) =>
        let () = Io/write(c, Str/to_bytes("GET /\r\n\r\n"))!;
        let r = Io/Reader/new(c)!;
        Io/Reader/rest(r);
    let program() -> Io({}) =>
        let r = Try/run(Try/scope((s) => Try/bind(Socket/connect(s, "example.com", 80), exchange)))!;
        match r
        | success(response) => Io/bind(Try/run(Io/write(Proc/stdout, response)), (_) => Io/pure(()))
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

// Connecting to an endpoint that was never scripted is refused, and the status decodes to `connection_refused()`.
#[test]
fn an_exchange_with_an_unscripted_endpoint_is_refused() {
    assert_eq!(run(EXCHANGE), b"connection_refused");
}

// A connect to a remote peer goes pending: the connect suspends on a watch of the socket's writability, `finish_connect` reads the outcome once the host's wait has reported it, and only then is the request sent. A refusal arrives the same way, deferred to the settle, and decodes to `connection_refused()` as a synchronous one does.
#[test]
fn a_pending_connect_is_awaited_before_the_request_is_sent() {
    let (system, io) = MockHost::builder()
        .net([("example.com:80", "pong")])
        .connect_pending()
        .build();
    run_text(EXCHANGE, system).expect("expected result");
    assert_eq!(io.output(), b"pong");

    let (system, io) = MockHost::builder().connect_pending().build();
    run_text(EXCHANGE, system).expect("expected result");
    assert_eq!(io.output(), b"connection_refused");
}

// `with` ends its socket's sending half once the body has answered and before the close, so the peer is told the stream is over rather than left to find it gone. A finish that waits, as a TLS stream's does behind its closure alert, is parked on.
#[test]
fn with_finishes_its_socket_before_it_closes_it() {
    for waits in [0, 2] {
        let (system, io) = MockHost::builder()
            .net([("example.com:80", "pong")])
            .pending_finishes(waits)
            .build();
        run_text(EXCHANGE, system).expect("expected result");
        assert_eq!(io.output(), b"pong");
        assert_eq!(
            io.socket_events(),
            [
                SocketEvent::Wrote(9),
                SocketEvent::Ended,
                SocketEvent::Flushed,
                SocketEvent::Finished,
                SocketEvent::Closed,
            ]
        );
    }
}

// A write is one host call where the host hands the message on whole, and is followed by a flush only where the host says it still holds some: one that waits, as a TLS stream's does while its records wait for the socket, is asked again until it drains. The flush ahead of the finish is the release's own, a connection's courtesy to its peer.
#[test]
fn a_write_is_flushed_only_where_the_host_still_holds_some() {
    for (waits, flushes) in [(0, 0), (2, 3)] {
        let (system, io) = MockHost::builder()
            .net([("example.com:80", "pong")])
            .pending_flushes(waits)
            .build();
        run_text(EXCHANGE, system).expect("expected result");
        assert_eq!(io.output(), b"pong");
        assert_eq!(
            io.socket_events(),
            [
                vec![SocketEvent::Wrote(9)],
                vec![SocketEvent::Flushed; flushes],
                vec![
                    SocketEvent::Ended,
                    SocketEvent::Flushed,
                    SocketEvent::Finished,
                    SocketEvent::Closed,
                ],
            ]
            .concat()
        );
    }
}

/// The arguments a program is cut by: its name, then one for each pass the branch beside its action yields through before it answers, which is how a program compiled once is cut at each pass in turn.
fn cut_after(passes: usize) -> Vec<&'static str> {
    vec!["pass"; passes + 1]
}

/// A connection made in a scope that answers at once, beside a branch that yields a pass for each argument after the program's name and then answers, which drops the scope wherever it waits by then.
const CONNECTION_CUT: &str = r#"
    use /std/{Nat, List, Try, Io, Proc};
    use /std/tcp/{Socket};
    let connected() -> Io({}) =>
        Io/bind(
            Try/run(Try/scope((s) => Try/bind(Socket/connect(s, "example.com", 80), (_) => Try/pure(())))),
            (_) => Io/pure(()));
    let cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    let program() -> Io({}) =>
        let arguments = Proc/args()!;
        let () = Io/select([connected(), cutter(List/length(arguments) - 1)])!;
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

// A peer that resets the connection is a failure with a name, the same on every system, where its errno is not.
#[test]
fn a_peer_that_resets_reads_as_connection_reset() {
    let (system, io) = MockHost::builder()
        .net_reset([("example.com:80", vec!["par"])])
        .build();
    run_text(EXCHANGE, system).expect("expected result");
    assert_eq!(io.output(), b"connection_reset");
}

/// A scope over the socket `open` connects into it, the body reading one chunk off it and answering it.
fn read_one_chunk(open: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Bytes, Show, Try, Io, Proc};
        use /std/tcp/{Socket};
        let program() -> Io({}) =>
            let r = Try/run(Try/scope((scope) =>
                let s = ${open}!;
                let c = Io/read(s, 64)!;
                Try/pure(match c | bytes(b, @_) => b | _ => 0x[] end)))!;
            match r
            | success(bytes) => Io/bind(Try/run(Io/write(Proc/stdout, bytes)), (_) => Io/pure(()))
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
    let source = read_one_chunk(r#"Socket/connect(scope, "db.internal", 5432)"#);

    let (system, io) = MockHost::builder()
        .net([("db.internal:5432", "PONG")])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"PONG");
}

// TLS client: `connect_tls` files the session on the connected socket before the body runs. The mock host serves the scripted endpoint cleartext (no real handshake under test), so the upgrade is a no-op identity and the round-trip still succeeds — exercising the wiring, types, and intrinsic threading end to end through codegen.
#[test]
fn connect_tls_upgrades_and_reads() {
    let source = read_one_chunk(r#"Socket/connect_tls(scope, "secure.example", 443)"#);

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
        use /std/{Str, Bytes, Show, Try, Io};
        use /std/tcp/{Listener, Socket};
        let handler(c: Socket) -> Io({}) =>
            let r = Try/run(Io/read(c, 64))!;
            match r
            | success(bytes(bytes, @_)) =>
                let _ = Try/run(Io/write(c, 0x[..Str/to_bytes("${prefix}"), ..bytes]))!;
                Io/pure(())
            | _ => Io/pure(())
            end;
        let program() -> Io({}) =>
            let r = Try/run(${listener})!;
            match r
            | success(_) => Io/pure(())
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
        prefix,
        listener
    )
}

// Server network IO: `serve` binds a listener, pulls the scripted inbound connection, and runs the handler per connection — which reads the request off the socket and writes a response the host captures. The exhausted inbound queue then fails the next `accept`, ending the loop and closing the bracketed listener.
#[test]
fn serve_handles_a_scripted_inbound_connection() {
    let source = echo_server(r#"Listener/serve("0.0.0.0", 8080, handler)"#, "echo: ");

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.captures(), vec![b"echo: ping".to_vec()]);
}

// A served connection is finished before it is closed: the handler's reply is written, the sending half ended, and only then the handle closed.
#[test]
fn serve_finishes_a_connection_before_it_closes_it() {
    let source = echo_server(r#"Listener/serve("0.0.0.0", 8080, handler)"#, "echo: ");

    let (system, io) = MockHost::builder().inbound(["ping"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(
        io.socket_events(),
        [
            SocketEvent::Wrote(10),
            SocketEvent::Flushed,
            SocketEvent::Finished,
            SocketEvent::Closed,
        ]
    );
}

/// A server over `serve` whose handler waits an hour, beside a branch that yields a pass for each argument after the program's name and then answers, which drops the server wherever it waits by then.
const SERVER_CUT: &str = r#"
    use /std/{Nat, List, Try, Io, Proc};
    use /std/tcp/{Listener, Socket};
    use /std/time/{Duration};
    let handler(c: Socket) -> Io({}) =>
        Io/sleep(Duration/of_secs(3600));
    let served() -> Io({}) =>
        Io/bind(Try/run(Listener/serve("0.0.0.0", 8080, handler)), (_) => Io/pure(()));
    let cutter(k: Nat) -> Io({}) =>
        match k
        | 0 => Io/pure(())
        | j + 1 => Io/bind(Io/yield(), (()) => cutter(j))
        end;
    let program() -> Io({}) =>
        let arguments = Proc/args()!;
        let () = Io/select([served(), cutter(List/length(arguments) - 1)])!;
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

// Server TLS termination: `serve_tls` builds a config token, then files the server session on each accepted connection before the handler runs. The mock host runs cleartext, so the upgrade is a no-op identity and the handler echoes the scripted request the host captures.
#[test]
fn serve_tls_handles_a_scripted_inbound_connection() {
    let source = echo_server(
        r#"Listener/serve_tls("0.0.0.0", 8443, Str/to_bytes("CERT"), Str/to_bytes("KEY"), handler)"#,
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
        use /std/{Str, Bytes, Result, Show, Try, Io};
        use /std/tcp/{Listener, Socket};
        let session() -> Try(Io, Io/Error, {}) =>
            Try/scope((s) =>
                let l = Listener/listen(s, "0.0.0.0", 8080)!;
                let c = Listener/accept(s, l)!;
                let r = Io/read(c, 64)!;
                let reply =
                    match r
                    | bytes(bytes, @_) => Io/write(c, 0x[..Str/to_bytes("one: "), ..bytes])
                    | _ => Try/pure(())
                    end;
                reply);
        let program() -> Io({}) =>
            let r = Try/run(session())!;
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
    use /std/{Str, Nat, Option, Result, Try, http, Io};
    let program() -> Io({}) =>
        let r = Try/run(http/perform(http/get(http/Url/lit("http://example.com/"))))!;
        match r
        | success(response) =>
            let ct =
                Option/unwrap_or(
                    Option/bind(http/Response/header(response, "Content-Type"), http/Field/Value/to_str),
                    "none");
            let body = Result/unwrap_or(Str/of_bytes(response.body), "bad body");
            /std/print(Str/flatten([Nat/to_str(response.status.code), " ", ct, " ", body]))
        | failure(e) =>
            match e
            | net(_) => /std/print("net")
            | refused(_) => /std/print("refused")
            | incomplete(_) => /std/print("incomplete")
            | timeout() => /std/print("timeout")
            | redirected(_) => /std/print("redirected")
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

/// An embedder answers a row that does not return by ending the program, as the host answers `proc_exit`: the code its `Termination` carries is the run's, and nothing after the call runs.
#[test]
fn an_embedder_ends_the_program_through_a_row_that_does_not_return() {
    let source = r#"
        foreign abort(Byte) -> Never;
        let entry() -> /std/Io({}) =>
            let _ = abort(@{}, 7)!;
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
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
        let entry() -> /std/Io({}) =>
            let _ = /std/Proc/exit(@{}, /std/Nat/to_byte(double(21)! % 256))!;
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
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
        let entry() -> /std/Io({}) =>
            let top = flip(0)!;
            let bottom = flip(255)!;
            let _ = /std/Proc/exit(@{}, match /std/Byte/to_nat(bottom) == 0 | true => top | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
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
        let entry() -> /std/Io({}) =>
            let halved = halve(/std/Nat/to_flt(84))!;
            let matched = /std/Flt/eql(halved, /std/Nat/to_flt(42));
            let _ = /std/Proc/exit(@{}, match matched | true => 7 | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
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
        let entry() -> /std/Io({}) =>
            let answered = probe(3)!;
            let matched = /std/Flt/eql(answered.value, /std/Nat/to_flt(6));
            let _ = /std/Proc/exit(@{}, match matched | true => /std/Nat/to_byte(answered.status % 256) | false => 1 end)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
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
        use /std/{Bytes, List, Nat, Str};
        foreign split(Bytes) -> {head: Bytes, count: Nat, rest: List(Bytes)};
        let entry() -> /std/Io({}) =>
            let r = split(0x[1, 2, 3])!;
            /std/print(Str/flatten([
                Nat/to_str(Bytes/to_nat(r.head)), " ",
                Nat/to_str(r.count), " ",
                Str/join(",", List/map(r.rest, (b) => Nat/to_str(Bytes/to_nat(b)))),
            ]));
        entry()
        "#;

    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("failed to parse source");
    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &entrypoint, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/split", |bytes: Vec<u8>| {
        (
            bytes[..1].to_vec(),
            7u64,
            vec![bytes[1..2].to_vec(), bytes[2..].to_vec()],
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
        let entry() -> /std/Io({}) =>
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
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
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
        use /std/{Bool, Bytes, Option, Str, Io};
        foreign succ(Option(Nat)) -> Option(Nat);
        foreign shout(Option(Bytes)) -> {seen: Bool, text: Option(Bytes)};
        let entry() -> /std/Io({}) =>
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
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/succ", |n: Option<u64>| n.map(|n| n + 1));
    bindings.define("/shout", |text: Option<Vec<u8>>| {
        (text.is_some(), text.map(|text| text.to_ascii_uppercase()))
    });

    let (system, _io) = MockHost::builder().build();
    let code = run_wasm(&module, foreigns, system, bindings).expect("execution succeeded");

    assert_eq!(code, 7, "every option came back as the host answered it");
}

/// An element past the wire stops the program, as a lone argument does: the guest narrows each one before the call, so the host never sees a number it would have to read as something else.
#[test]
fn a_list_element_past_the_wire_is_refused() {
    let source = r#"
        use /std/{Nat, Bytes, Option, Io};
        foreign nats(List(Nat)) -> List(Nat);
        let entry() -> /std/Io({}) =>
            let v = /std/Proc/env("CURIOS_UNSET_LIST")!;
            let _ = nats([1, Nat/shl(1, 70) + Bytes/length(Option/unwrap_or(v, 0x[]))])!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) =
        compile_with_prelude(DEFAULT_BUDGET, &source, &RootSource::none(), |_| {})
            .expect("compile succeeded");

    let mut bindings = ForeignBindings::empty();
    bindings.define("/nats", |xs: Vec<u64>| xs);

    let (system, _io) = MockHost::builder().build();
    let refusal =
        run_wasm(&module, foreigns, system, bindings).expect_err("the element is past the wire");
    assert!(
        refusal.contains("past what the wire carries"),
        "stopped, but not on the wire:\n{refusal}"
    );
}
