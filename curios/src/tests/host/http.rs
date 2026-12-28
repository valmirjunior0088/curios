//! HTTP: the messages a program is refused where it writes them, a server's connection from the request it reads to the close, and a client's reply read as its framing delimits it.

use {
    crate::test_support::*,
    curios_abi::{Answered, Failure, Handle, HostFront, HostOps},
    curios_common::fill,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    std::sync::atomic::{AtomicI64, Ordering},
};

/// A program that makes one message and performs nothing.
fn making(message: &str) -> String {
    fill!(
        "use /std/{Str, http}\nuse /std/http/{Url, Request, Response}\nlet _ = ${message};\n/std/print(\"\")",
        message
    )
}

/// The report `message` is refused with.
fn refusal(message: &str) -> String {
    typecheck(&making(message)).expect_err("the message is refused")
}

// A message no wire could carry is refused where it is written, by the proposition its literal fails: a field name that is no token, or one with a capital letter, since a name is stored lowercase, a value that holds a line's end, a status code that is not three digits, and content under a status that carries none. The same makers accept what a wire carries.
#[test]
fn a_message_no_wire_carries_is_refused_where_it_is_written() {
    let get = r#"Request/get(Url/of_str("http://h/"))"#;

    for accepted in [
        format!(r#"Request/with_header({get}, "x-a", "one")"#),
        r#"Response/of_text(200, "hello")"#.to_string(),
        r#"Response/of(204, "text/plain", 0x[])"#.to_string(),
        "Response/empty(304)".to_string(),
    ] {
        assert_eq!(typecheck(&making(&accepted)), Ok(()), "{accepted}");
    }

    let name = refusal(&format!(r#"Request/with_header({get}, "X (A)", "one")"#));
    assert!(name.contains("nothing discharged"), "{name}");
    assert!(name.contains(r#"is_name("X (A)")"#), "{name}");
    let capital = refusal(&format!(r#"Request/with_header({get}, "X-A", "one")"#));
    assert!(capital.contains(r#"is_name("X-A")"#), "{capital}");

    // A `Url` is built by what reads one: its record written by hand, over one that read, is refused as its module's own, so no part of a URL reaches a renderer unread.
    let built = refusal(
        r#"Request/get(Url { ..Url/of_str("http://h/"), path = "/a b\r\nX-Injected: two" })"#,
    );
    assert!(
        built.contains("is private to its declaring module"),
        "{built}"
    );

    for refused in [
        format!(r#"Request/with_header({get}, "x-a", "one\r\nX-Injected: two")"#),
        r#"Response/of(204, "text/plain", Str/to_bytes("oops"))"#.to_string(),
        r#"Response/of_text(204, "oops")"#.to_string(),
        r#"Response/of_text(1000, "oops")"#.to_string(),
        "Response/empty(99)".to_string(),
    ] {
        let report = refusal(&refused);
        assert!(report.contains("nothing discharged"), "{refused}: {report}");
    }
}

// A field the renderer writes itself, a request's `host` and either message's framing fields and `connection`, is refused where `with_header` is asked for it, since it would not be sent; any other field is taken.
#[test]
fn a_field_the_renderer_writes_itself_is_refused_where_it_is_written() {
    let get = r#"Request/get(Url/of_str("http://h/"))"#;
    let reply = r#"Response/of_text(200, "hello")"#;

    for accepted in [
        format!(r#"Request/with_header({get}, "accept", "text/plain")"#),
        format!(r#"Response/with_header({reply}, "content-type", "text/html")"#),
    ] {
        assert_eq!(typecheck(&making(&accepted)), Ok(()), "{accepted}");
    }

    for refused in [
        format!(r#"Request/with_header({get}, "host", "virtual.example")"#),
        format!(r#"Request/with_header({get}, "content-length", "5")"#),
        format!(r#"Response/with_header({reply}, "connection", "keep-alive")"#),
    ] {
        let report = refusal(&refused);
        assert!(
            report.contains("nothing discharged") && report.contains("owned("),
            "{refused}: {report}"
        );
    }
}

/// A server over one connection: it accepts it, answers it as `http/Server/answer` does under the default bounds, and closes it. Its handler answers the method, the path and how many octets of content arrived, answers 500 with the name of the failure where its work fails, as it does where the path is `/fail`, and dates its own reply where it is `/dated`. `Listener/serve` is not what runs it: the scripted host's accept fails once its connections are spent, which ends that loop under a connection still parked.
const SERVER: &str = r#"
    use /std/{Str, Bytes, Nat, Show, Io}
    use /std/ops/{Monad}
    use /std/tcp/{Listener, Socket, Port}
    use /std/http/{Server, Request, Response, Url}
    def work(r: Request) -> Io/Try(Io/Error, Response) =>
        let said =
            Response/of_text(
                200,
                Str/flatten([Show/show(r.method), " ", Url/path(r.url), " ", Nat/to_str(Bytes/length(r.body))]));
        match
        | Url/path(r.url) == "/fail" => Io/Try/raise(Io/Error/of(Io/Error/connection_refused()))
        | Url/path(r.url) == "/dated" =>
            Io/Try/pure(Response/with_header(said, "date", "Tue, 15 Nov 1994 08:12:31 GMT"))
        | _ => Io/Try/pure(said)
        end;
    def handler(r: Request) -> Io(Response) =>
        let done = Io/Try/run(work(r))!;
        match done
        | success(reply) => Io/pure(reply)
        | failure(why) => Io/pure(Response/of_text(500, Show/show(why)))
        end;
    def session() -> Io/Try(Io/Error, {}) =>
        Io/Try/scope((s) =>
            let l = Listener/listen(s, "0.0.0.0", Port/of(8080))!;
            let c = Listener/accept(s, l)!;
            let _ = Server/answer(Server/default, Url/Scheme/http(), handler)(c)!;
            Monad/lift(Io/close(c)));
    def program() -> Io({}) =>
        let r = Io/Try/run(session())!;
        match r
        | success(_) => Io/pure(())
        | failure(e) => /std/print(Show/show(e))
        end;
    program()
    "#;

/// What the server wrote to its one connection under `host`, and that connection's events in order.
fn served(server: &Compiled, host: MockHostBuilder) -> (String, Vec<SocketEvent>) {
    let (system, io) = host.build();

    server
        .run(system, ForeignBindings::empty())
        .expect("the server runs to its end");
    assert_eq!(io.output(), b"", "the session fails nowhere");

    let written = io.captures().concat();

    (
        String::from_utf8(written).expect("a reply in ASCII"),
        io.socket_events(),
    )
}

/// The reply to `request`, sent whole by a peer that then waits for it.
fn reply(server: &Compiled, request: &str) -> String {
    served(server, MockHost::builder().inbound_waiting([vec![request]])).0
}

/// A reply's status line.
fn status(reply: &str) -> &str {
    reply.split("\r\n").next().expect("a first line")
}

/// A reply's body: what follows its head.
fn body(reply: &str) -> &str {
    reply.split_once("\r\n\r\n").expect("a head's end").1
}

// A server answers one connection as HTTP asks, from the request it reads to the close. The server is compiled once, and each claim below runs it under the scripted peers that show it.
#[test]
fn a_server_answers_a_connection_as_http_asks() {
    let server = compile(SERVER).expect("the server compiles");

    a_request_is_read_to_where_its_framing_ends(&server);
    a_chunked_request_is_read_whole_across_its_segments(&server);
    a_refused_request_is_answered_with_its_status(&server);
    a_request_that_stops_arriving_is_answered_408(&server);
    an_expectation_is_answered_from_the_head(&server);
    a_reply_to_head_is_its_head_alone(&server);
    options_is_asked_of_a_resource_or_of_the_server(&server);
    a_reply_carries_the_date_it_is_sent_at(&server);
    a_reply_is_written_finished_and_read_past_before_the_close(&server);
}

// A request is read to where its framing ends and no further: the peer keeps the connection open and says no more, so a server that read past the request would be waiting on it. The handler sees the content its length states and the content its chunks hold.
fn a_request_is_read_to_where_its_framing_ends(server: &Compiled) {
    for (request, answer) in [
        ("GET /x HTTP/1.1\r\nHost: h\r\n\r\n", "GET /x 0"),
        (
            "POST /x HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nhello",
            "POST /x 5",
        ),
        (
            "POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n",
            "POST /x 9",
        ),
        ("GET /x HTTP/1.0\r\nHost: h\r\n\r\n", "GET /x 0"),
    ] {
        let reply = reply(server, request);

        assert_eq!(status(&reply), "HTTP/1.1 200 OK", "{request}");
        assert_eq!(body(&reply), answer, "{request}");
    }
}

// A chunked request arrives in segments cut inside a size line, inside a chunk and inside the trailer section, and is read whole across each.
fn a_chunked_request_is_read_whole_across_its_segments(server: &Compiled) {
    let segments = vec![
        "POST /x HTTP/1.1\r\nHost: h\r\nTransfer-",
        "Encoding: chunked\r\n\r\n4",
        "\r\nWi",
        "ki\r\n5\r\npedia\r\n0\r\nExpires: ",
        "never\r\n\r\n",
    ];

    let (reply, _) = served(server, MockHost::builder().inbound_waiting([segments]));

    assert_eq!(status(&reply), "HTTP/1.1 200 OK");
    assert_eq!(body(&reply), "POST /x 9");
}

// Each refusal is answered with the status it names, and a request whose work fails with the 500 its handler answers it with: a request that is no request, one whose peer closes before it is whole, a request line, a head and content past their bounds, a method and a coding the server does not implement, and a version it does not serve.
fn a_refused_request_is_answered_with_its_status(server: &Compiled) {
    let long_line = format!("GET /{} HTTP/1.1\r\nHost: h\r\n\r\n", "a".repeat(9000));
    let large_head = format!(
        "GET / HTTP/1.1\r\nHost: h\r\n{}\r\n",
        format!("X-A: {}\r\n", "a".repeat(1000)).repeat(70)
    );

    for (request, expected) in [
        ("GET /\r\n\r\n", "HTTP/1.1 400 Bad Request"),
        ("GET / HTTP/1.1\r\n\r\n", "HTTP/1.1 400 Bad Request"),
        (
            "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 4194305\r\n\r\n",
            "HTTP/1.1 413 Content Too Large",
        ),
        (long_line.as_str(), "HTTP/1.1 414 URI Too Long"),
        (
            large_head.as_str(),
            "HTTP/1.1 431 Request Header Fields Too Large",
        ),
        (
            "GET /fail HTTP/1.1\r\nHost: h\r\n\r\n",
            "HTTP/1.1 500 Internal Server Error",
        ),
        (
            "BREW / HTTP/1.1\r\nHost: h\r\n\r\n",
            "HTTP/1.1 501 Not Implemented",
        ),
        (
            "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: gzip, chunked\r\n\r\n",
            "HTTP/1.1 501 Not Implemented",
        ),
        (
            "GET / HTTP/2.0\r\nHost: h\r\n\r\n",
            "HTTP/1.1 505 HTTP Version Not Supported",
        ),
    ] {
        assert_eq!(status(&reply(server, request)), expected, "{request:.40}");
    }

    // The peer is sent what the handler answered of its failure, the failure's own words, which no server of the library writes for it.
    assert_eq!(
        body(&reply(server, "GET /fail HTTP/1.1\r\nHost: h\r\n\r\n")),
        "the connection was refused"
    );

    // A peer that closes inside its request is answered too, where one that connects and says nothing is told nothing.
    for (request, expected) in [
        (
            "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nhel",
            "HTTP/1.1 400 Bad Request",
        ),
        ("GET / HTT", "HTTP/1.1 400 Bad Request"),
        ("", ""),
    ] {
        let (reply, _) = served(server, MockHost::builder().inbound([request]));

        assert_eq!(status(&reply), expected, "{request}");
    }
}

// A peer that stops sending and stays is answered 408 once the request's deadline has passed: the clock climbs a second a reading, and nothing else moves.
fn a_request_that_stops_arriving_is_answered_408(server: &Compiled) {
    let host = MockHost::builder()
        .inbound_waiting([vec![
            "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nhel",
        ]])
        .mono((0..200i64).map(|s| (s, 0)));

    let (reply, _) = served(server, host);

    assert_eq!(status(&reply), "HTTP/1.1 408 Request Timeout");
}

// A request that expects `100 Continue` is told to continue once its head is read and before its content is: the content is a segment of its own, which the peer would not send unasked. A request whose content came with its head is not told, and one its head already refuses is refused at once.
fn an_expectation_is_answered_from_the_head(server: &Compiled) {
    let head = "POST /x HTTP/1.1\r\nHost: h\r\nExpect: 100-continue\r\nContent-Length: 5\r\n\r\n";

    let (invited, events) = served(
        server,
        MockHost::builder().inbound_waiting([vec![head, "hello"]]),
    );
    let (continued, answered) = invited
        .split_once("\r\n\r\n")
        .expect("an interim reply ahead of the final one");

    assert_eq!(continued, "HTTP/1.1 100 Continue");
    assert_eq!(status(answered), "HTTP/1.1 200 OK");
    assert_eq!(body(answered), "POST /x 5");
    assert_eq!(events.first(), Some(&SocketEvent::Wrote(25)));

    let whole = reply(server, &format!("{head}hello"));

    assert_eq!(status(&whole), "HTTP/1.1 200 OK");

    let refused = reply(
        server,
        "POST /x HTTP/1.1\r\nHost: h\r\nExpect: 100-continue\r\nContent-Length: 4194305\r\n\r\n",
    );

    assert_eq!(status(&refused), "HTTP/1.1 413 Content Too Large");
}

// A reply to `HEAD` is its head alone, stating the length of the body the handler made.
fn a_reply_to_head_is_its_head_alone(server: &Compiled) {
    let reply = reply(server, "HEAD /x HTTP/1.1\r\nHost: h\r\n\r\n");

    assert_eq!(status(&reply), "HTTP/1.1 200 OK");
    assert!(reply.contains("\r\ncontent-length: 9\r\n"), "{reply}");
    assert_eq!(body(&reply), "");
}

// `OPTIONS` reaches the handler as any method does where it asks about a resource. Asked of the server itself, by a target of `*`, it is answered by the server with the methods it reads and a length of zero, and no handler runs; `*` under any other method is no target.
fn options_is_asked_of_a_resource_or_of_the_server(server: &Compiled) {
    let asked = reply(server, "OPTIONS /x HTTP/1.1\r\nHost: h\r\n\r\n");

    assert_eq!(status(&asked), "HTTP/1.1 200 OK");
    assert_eq!(body(&asked), "OPTIONS /x 0");

    let general = reply(server, "OPTIONS * HTTP/1.1\r\nHost: h\r\n\r\n");

    assert_eq!(status(&general), "HTTP/1.1 200 OK");
    assert!(
        general.contains("\r\nallow: GET, HEAD, POST, PUT, DELETE, PATCH, OPTIONS\r\n"),
        "{general}"
    );
    assert!(general.contains("\r\ncontent-length: 0\r\n"), "{general}");
    assert_eq!(body(&general), "");

    assert_eq!(
        status(&reply(server, "GET * HTTP/1.1\r\nHost: h\r\n\r\n")),
        "HTTP/1.1 400 Bad Request"
    );
}

// A reply carries the date it is sent at, read off the wall clock and spelled as HTTP spells one, a refusal's among them; a handler's own date is the one sent.
fn a_reply_carries_the_date_it_is_sent_at(server: &Compiled) {
    let host = MockHost::builder()
        .inbound_waiting([vec!["GET /x HTTP/1.1\r\nHost: h\r\n\r\n"]])
        .wall([(784_111_777, 0)]);
    let (stamped, _) = served(server, host);

    assert!(
        stamped.contains("\r\ndate: Sun, 06 Nov 1994 08:49:37 GMT\r\n"),
        "{stamped}"
    );

    let refused = reply(server, "GET /\r\n\r\n");

    assert!(
        refused.contains("\r\ndate: Thu, 01 Jan 1970 00:00:00 GMT\r\n"),
        "{refused}"
    );

    let dated = reply(server, "GET /dated HTTP/1.1\r\nHost: h\r\n\r\n");

    assert!(
        dated.contains("\r\ndate: Tue, 15 Nov 1994 08:12:31 GMT\r\n"),
        "{dated}"
    );
    assert_eq!(dated.matches("\r\ndate: ").count(), 1, "{dated}");
}

// A connection is ended as the protocol asks: the reply written, the sending half finished, what the peer still sends read until the peer closes, and only then the close. A refusal sent before the request's content is read reaches a peer that is still sending it; and a peer that neither sends nor closes is closed on once it has been quiet.
fn a_reply_is_written_finished_and_read_past_before_the_close(server: &Compiled) {
    let large = "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 4194305\r\n\r\n";

    let (reply, events) = served(
        server,
        MockHost::builder().inbound_chunks([vec![large, "aaaa", "bbbb"]]),
    );

    assert_eq!(status(&reply), "HTTP/1.1 413 Content Too Large");
    assert_eq!(
        events,
        [
            SocketEvent::Wrote(reply.len()),
            SocketEvent::Finished,
            SocketEvent::Ended,
            SocketEvent::Closed,
        ]
    );

    let (reply, events) = served(
        server,
        MockHost::builder()
            .inbound_open([vec!["GET /x HTTP/1.1\r\nHost: h\r\n\r\n"]])
            .mono((0..200i64).map(|s| (s, 0))),
    );

    assert_eq!(status(&reply), "HTTP/1.1 200 OK");
    assert_eq!(
        events,
        [
            SocketEvent::Wrote(reply.len()),
            SocketEvent::Finished,
            SocketEvent::Closed,
        ]
    );
}

/// A server over one connection, which says how many seconds of the monotonic clock it held it. It answers `/large` with 256 KiB, `/slow` once 45 seconds have passed and anything else at once, under the default bounds but for three seconds of quiet.
const HOLDING: &str = r#"
    use /std/{Str, Bytes, Nat, Int, Show, Io}
    use /std/time/{Duration, Instant}
    use /std/tcp/{Listener, Port}
    use /std/http/{Server, Request, Response, Url}
    def server: Server =
        Server { ..Server/default, quiet = Duration/of_secs(3) };
    def handler(r: Request) -> Io(Response) =>
        match
        | Url/path(r.url) == "/large" =>
            Io/pure(Response/of(200, "text/plain", Bytes/replicate(262144, 0x61)))
        | Url/path(r.url) == "/slow" =>
            let () = Io/sleep(Duration/of_secs(45))!;
            Io/pure(Response/of_text(200, "late"))
        | _ => Io/pure(Response/of_text(200, "at once"))
        end;
    def session() -> Io/Try(Io/Error, Nat) =>
        Io/Try/scope((s) =>
            let l = Listener/listen(s, "0.0.0.0", Port/of(8080))!;
            let c = Listener/accept(s, l)!;
            let from = Instant/now()!;
            let () = Server/answer(server, Url/Scheme/http(), handler)(c)!;
            let to = Instant/now()!;
            Io/Try/pure(Int/abs(Duration/to_secs(Instant/diff(to, from)))));
    def program() -> Io({}) =>
        let r = Io/Try/run(session())!;
        match r
        | success(held) => /std/print(Nat/to_str(held))
        | failure(e) => /std/print(Show/show(e))
        end;
    program()
    "#;

/// A host whose peer takes `every` seconds, on the scripted clock, over each piece it sends or takes: a wait to read or to write one is a deadline that far on.
struct Unhurried {
    behind: MockHost,
    every: i64,
    /// When the last piece written is taken.
    taken: AtomicI64,
}

impl Unhurried {
    fn now(&self) -> i64 {
        let reading = self.behind.clock_mono();

        reading.expect("the scripted clock reads").secs
    }
}

impl HostFront for Unhurried {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn handle_write(&self, h: Handle, bytes: Box<[u8]>) -> Answered<Result<(), Failure>> {
        match self.behind.handle_write(h.clone(), bytes) {
            Answered::Now(Ok(())) => {}
            other => return other,
        }
        if matches!(h, Handle::Held(_)) {
            self.taken.store(self.now() + self.every, Ordering::Relaxed);
        }

        Answered::Now(HostFront::handle_flush(self, h))
    }

    fn handle_flush(&self, h: Handle) -> Result<(), Failure> {
        let held = matches!(h, Handle::Held(_)) && self.now() < self.taken.load(Ordering::Relaxed);
        self.behind.handle_flush(h)?;

        match held {
            true => Err(Failure::WouldBlock),
            false => Ok(()),
        }
    }

    fn handle_watch(&self, h: Handle, readable: bool, writable: bool) -> Handle {
        let watch = self.behind.handle_watch(h, readable, writable);

        match self.behind.handle_ready(vec![watch.clone()]).is_empty() {
            // The script has nothing more to give it.
            true => watch,
            false => self.behind.clock_deadline(self.now() + self.every, 0),
        }
    }
}

/// What `server` replied to a peer that sent `sent` and takes `every` seconds over each piece, and the seconds it says it held it.
fn met(server: &Compiled, every: i64, sent: Vec<String>) -> (String, String) {
    let (behind, io) = MockHost::builder().inbound_open([sent]).build();
    let system = Unhurried {
        behind,
        every,
        taken: AtomicI64::new(0),
    };
    server
        .run(system, ForeignBindings::empty())
        .expect("the server runs to its end");
    let text = |bytes: Vec<u8>| String::from_utf8(bytes).expect("text in ASCII");

    (text(io.captures().concat()), text(io.output()))
}

// A peer is given nothing for the piece it is taking, so one that keeps to a pace of two seconds a KiB takes a piece in thirty-two, and is served whole by a server that waits for sixty and cut by one that waits for thirty.
#[test]
fn a_peer_at_the_pace_is_served_whole_where_the_timeout_covers_a_piece() {
    let get = "GET /large HTTP/1.1\r\nHost: h\r\n\r\n".to_string();

    for (timeout, whole, held) in [(30, false, "30"), (60, true, "547")] {
        let stated = format!(
            "timeout = Duration/of_secs({timeout}), pace = Duration/of_secs(2), quiet = Duration/of_secs(3)"
        );
        let source = HOLDING.replace("quiet = Duration/of_secs(3)", &stated);
        let server = compile(&source).expect("the server compiles");
        let (reply, told) = met(&server, 32, vec![get.clone()]);

        assert_eq!(told, held);
        assert_eq!(body(&reply).len() == 262_144, whole, "{timeout}");
    }
}

// A peer keeps its connection for no longer than the server states, whichever of the three waits it stops in and however much it moved before; one that keeps to the pace is served whole, however long that takes; and a handler takes the time it takes.
#[test]
fn a_peer_keeps_a_server_waiting_no_longer_than_it_states() {
    const NEVER: i64 = 1_000_000;
    let server = compile(HOLDING).expect("the server compiles");
    let get = |path: &str| format!("GET {path} HTTP/1.1\r\nHost: h\r\n\r\n");
    let post = "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 65536\r\n\r\n";
    let burst = format!("{post}{}", "a".repeat(65535));
    let trickle: Vec<String> = std::iter::once(get("/"))
        .chain(vec!["a".to_string(); 100])
        .collect();

    for (every, sent, status, written, held) in [
        // A request cut short: thirty seconds for it, and three of quiet once it is answered. Then all of one but an octet, sent at once, which buys no more.
        (0, vec![post.to_string()], 408, None, 33),
        (0, vec![burst], 408, None, 33),
        // Nothing sent and nothing taken: thirty seconds for the request and thirty for its reply, which is how a TLS peer that never greets is met.
        (NEVER, vec![], 408, None, 60),
        // A reply not taken: its first piece of 16 KiB is written, and no more.
        (NEVER, vec![get("/large")], 200, Some(16384), 30),
        // One taken at the pace: sixteen pieces and the rest of one, each in sixteen seconds, and then the quiet.
        (16, vec![get("/large")], 200, None, 275),
        // One taken a little slower: each piece spends three seconds more than it gives back, so the fifth would be taken at 95 seconds, and 94 were given.
        (19, vec![get("/large")], 200, Some(5 * 16384), 94),
        // An octet every other second once it is answered: two seconds to take the reply, and thirty of those.
        (2, trickle, 200, None, 32),
        // A handler of 45 seconds, and the quiet.
        (0, vec![get("/slow")], 200, None, 48),
    ] {
        let (reply, told) = met(&server, every, sent);
        let stated = reply
            .split("content-length: ")
            .nth(1)
            .and_then(|rest| rest.split("\r\n").next()?.parse::<usize>().ok())
            .expect("a reply states its length");

        assert_eq!(told, held.to_string(), "{reply:.40}");
        assert!(reply.starts_with(&format!("HTTP/1.1 {status} ")), "{held}");
        match written {
            Some(written) => assert_eq!(reply.len(), written, "{held}"),
            None => assert_eq!(body(&reply).len(), stated, "{held}"),
        }
    }
}

/// A client that asks `example.com` with `GET` and `head.example` with `HEAD`, and says of each what came of it on a line of its own: the status and the content, or the failure with what it carries.
const CLIENT: &str = r#"
    use /std/{Str, Bytes, Nat, Option, Result, Show, http, Io}
    use /std/http/{Method, Url, Request}
    def text(b: Bytes) -> Str =>
        Result/unwrap_or(Str/try_of_bytes(b), "not text");
    def told(method: Method, url: Url) -> Io(Str) =>
        let r =
            Io/Try/run(http/perform(Request { method = method, url = url, headers = [], body = 0x[] }))!;
        Io/pure(
            match r
            | success(response) =>
                Str/flatten([Nat/to_str(response.status.code), " ", text(response.body)])
            | failure(e) =>
                match e
                | net(why) => Str/concat("net ", Show/show(why))
                | refused(why) => Str/concat("refused ", Show/show(why))
                | incomplete(arrived) =>
                    match arrived
                    | none() => "incomplete"
                    | some((head, content)) =>
                        Str/flatten(["incomplete ", Nat/to_str(head.status.code), " ", text(content)])
                    end
                | timeout() => "timeout"
                | redirected(_) => "redirected"
                | unresolvable(host) => Str/concat("unresolvable ", host)
                end
            end);
    def program() -> Io({}) =>
        let got = told(Method/get(), Url/of_str("http://example.com/"))!;
        let headed = told(Method/head(), Url/of_str("http://head.example/"))!;
        /std/print(Str/flatten([got, "\n", headed]));
    program()
    "#;

/// What the client says of its `GET` to `example.com` under `host`.
fn got(client: &Compiled, host: MockHostBuilder) -> String {
    told(client, host).0
}

/// What the client says of its `GET` and of its `HEAD` under `host`.
fn told(client: &Compiled, host: MockHostBuilder) -> (String, String) {
    let (system, io) = host.build();

    client
        .run(system, ForeignBindings::empty())
        .expect("the client runs to its end");

    let said = String::from_utf8(io.output()).expect("lines of text");
    let (got, headed) = said.split_once('\n').expect("a line for each request");

    (got.to_string(), headed.to_string())
}

// A client reads a reply as its framing delimits it and says how one that is not whole fell short. The client is compiled once, and each claim below runs it under the scripted peers that show it.
#[test]
fn a_client_reads_a_reply_as_its_framing_delimits_it() {
    let client = compile(CLIENT).expect("the client compiles");

    a_reply_is_read_to_where_its_framing_ends(&client);
    a_reply_cut_short_is_incomplete_with_what_arrived(&client);
    a_request_is_finished_once_its_reply_is_read(&client);
    a_reply_that_is_not_read_says_why(&client);
    a_reply_sent_ahead_of_a_failed_write_is_the_answer(&client);
    a_redirect_goes_where_its_location_resolves(&client);
}

// A reply is read to where its framing ends, and no further: the peer answers and keeps the connection open, so a client that read to the close would wait out its deadline. A reply to `HEAD` that states a length has no body to wait for, and a `100 Continue` ahead of the final reply is passed over.
fn a_reply_is_read_to_where_its_framing_ends(client: &Compiled) {
    for (reply, said) in [
        (
            "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello",
            "200 hello",
        ),
        (
            "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n",
            "200 Wikipedia",
        ),
        ("HTTP/1.1 204 No Content\r\n\r\n", "204 "),
        (
            "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhi",
            "200 hi",
        ),
    ] {
        let host = MockHost::builder().net_open([("example.com:80", vec![reply])]);

        assert_eq!(got(client, host), said, "{reply}");
    }

    let host = MockHost::builder().net_open([(
        "head.example:80",
        vec!["HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\n"],
    )]);

    assert_eq!(told(client, host).1, "200 ");
}

// A reply the peer closes on before it is whole is `incomplete`, and what arrived comes with it: the head and the content received where the head was whole — the octets of a stated length, the whole chunks of a chunked body — and nothing where the head itself was cut short. A reply framed by the close is whole when the peer closes.
fn a_reply_cut_short_is_incomplete_with_what_arrived(client: &Compiled) {
    for (reply, said) in [
        (
            "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nhello",
            "incomplete 200 hello",
        ),
        (
            "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npe",
            "incomplete 200 Wiki",
        ),
        (
            "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n",
            "incomplete 200 Wiki",
        ),
        ("HTTP/1.1 200 OK\r\nContent-Le", "incomplete"),
        ("", "incomplete"),
        ("HTTP/1.1 200 OK\r\n\r\nhello", "200 hello"),
    ] {
        let host = MockHost::builder().net([("example.com:80", reply)]);

        assert_eq!(got(client, host), said, "{reply}");
    }
}

// A request written whole is ended once its reply is read, ahead of the close, so its peer reads the end of a message and no cut, a TLS peer its closure alert: a reply that is there as soon as it is looked for among them, which is read before the write of the request has ended.
fn a_request_is_finished_once_its_reply_is_read(client: &Compiled) {
    let reply = "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n";
    let (system, io) = MockHost::builder()
        .net_open([
            ("example.com:80", vec![reply]),
            ("head.example:80", vec![reply]),
        ])
        .build();

    client
        .run(system, ForeignBindings::empty())
        .expect("the client runs to its end");

    let events = io.socket_events();
    assert!(
        matches!(
            events[..],
            [
                SocketEvent::Wrote(_),
                SocketEvent::Finished,
                SocketEvent::Closed,
                SocketEvent::Wrote(_),
                SocketEvent::Finished,
                SocketEvent::Closed,
            ]
        ),
        "{events:?}"
    );
}

// A reply that is no reply, or one past the client's bounds, is refused with the reason; a peer that resets is a failure of the wire, in its own words; and one that is not there is refused its connection.
fn a_reply_that_is_not_read_says_why(client: &Compiled) {
    for (reply, said) in [
        ("not http at all\r\n\r\n", "refused malformed: "),
        (
            "HTTP/1.1 200 OK\r\nContent-Length: 67108865\r\n\r\n",
            "refused the content is too large",
        ),
    ] {
        let host = MockHost::builder().net([("example.com:80", reply)]);
        let got = got(client, host);

        assert!(got.starts_with(said), "{reply}: {got}");
    }

    let reset = MockHost::builder().net_reset([(
        "example.com:80",
        vec!["HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nhel"],
    )]);

    assert_eq!(
        got(client, reset),
        "net example.com:80: the connection was reset"
    );
    assert_eq!(
        got(client, MockHost::builder()),
        "net example.com:80: the connection was refused"
    );
}

// A peer that answers before it has read the request and then stops reading is still heard: the client's write fails, and the reply that had arrived is its answer. Where none had, the failed write is what the exchange reports.
fn a_reply_sent_ahead_of_a_failed_write_is_the_answer(client: &Compiled) {
    let early = MockHost::builder().net_deaf([(
        "example.com:80",
        vec!["HTTP/1.1 413 Content Too Large\r\nContent-Length: 0\r\n\r\n"],
    )]);

    assert_eq!(got(client, early), "413 ");

    let silent = MockHost::builder().net_deaf([("example.com:80", Vec::<&str>::new())]);

    assert_eq!(
        got(client, silent),
        "net example.com:80: the reader has gone"
    );
}

// A redirect goes where its `Location` resolves against the URL asked for: `//host/path` names another host, which the client connects to, rather than a path on the first. A letter of that host written as its escape is the letter, and a host that holds an escape still is one no connection is made to, whatever listens under its letters.
fn a_redirect_goes_where_its_location_resolves(client: &Compiled) {
    let pointing = |location: &str| {
        MockHost::builder().net_open([
            (
                "example.com:80",
                vec![format!(
                    "HTTP/1.1 303 See Other\r\nLocation: {location}\r\nContent-Length: 0\r\n\r\n"
                )],
            ),
            (
                "other.example:80",
                vec!["HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok".to_string()],
            ),
            (
                "caf%C3%A9:80",
                vec!["HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nno".to_string()],
            ),
        ])
    };

    for location in ["//other.example/x", "//%6Fther.example/x"] {
        assert_eq!(got(client, pointing(location)), "200 ok", "{location}");
    }
    assert_eq!(
        got(client, pointing("http://caf%C3%A9/")),
        "unresolvable caf%C3%A9"
    );
}

/// Clients of several policies, each asked for a page that redirects, and what each answers on a line of its own: the status, the `location` and the `set-cookie` of the reply, `-` for a field it does not have, or the failure.
const POLICIES: &str = r#"
    use /std/{Str, Nat, Option, Show, Io, print}
    use /std/http/{Client, Field, Request, Response, Url}
    def shown(r: Response, name: Str) -> Str =>
        Option/unwrap_or(
            Option/bind(Response/header(r, name), (value) => Field/Value/try_to_str(value)),
            "-");
    def told(c: Client, request: Request) -> Io({}) =>
        let r = Io/Try/run(Client/perform(c, request))!;
        print(
            Str/concat(
                match r
                | success(reply) =>
                    Str/join(
                        [Nat/to_str(reply.status.code), shown(reply, "location"), shown(reply, "set-cookie")],
                        " ")
                | failure(e) => Show/show(e)
                end,
                "\n"));
    def one_host: Client =
        Client { ..Client/default, follow = (sent, next) => Url/host(sent.url) == Url/host(next.url) };
    def any: Client =
        Client { ..Client/default, follow = (_, _) => true };
    def none: Client =
        Client { ..Client/default, redirects = 0, follow = (_, _) => false };
    def uncredentialed: Client =
        Client {
            ..Client/default,
            follow = (_, next) => Option/is_none(Request/header(next, "authorization")) };
    def speaking(url: Url) -> Request =>
        Request/with_header(Request/get(url), "authorization", "Basic eDp5");
    def program() -> Io({}) =>
        let hops = Request/get(Url/of_str("http://example.com/"));
        let () = told(Client/default, hops)!;
        let () = told(one_host, hops)!;
        let () = told(Client { ..Client/default, redirects = 0 }, hops)!;
        let () = told(none, hops)!;
        let secure = Request/get(Url/of_str("https://secure.example/"));
        let () = told(Client/default, secure)!;
        let () = told(any, secure)!;
        let () = told(uncredentialed, speaking(Url/of_str("http://a.example/")))!;
        let () = told(uncredentialed, speaking(Url/of_str("http://b.example/")))!;
        told(any, Request/get(Url/of_str("http://login.example/")));
    program()
    "#;

// A program decides which redirects its client follows, and one it does not admit is the reply, with its address and its cookie. The policy is asked at every hop, and before the limit, which is an error only for a redirect that would have been followed. Left to itself the client refuses to leave TLS and nothing else. And what speaks for the user stays behind once dropped: sent to another origin and redirected within it, a request meets the limit, never having carried it again, where one redirected within its first origin does carry it and is refused. An address the client reads no URL in is the reply too, whatever the policy: a login hands an application its code in one.
#[test]
fn a_client_follows_the_redirects_its_program_admits() {
    let to = |location: &str, cookie: &str| {
        format!(
            "HTTP/1.1 302 Found\r\nLocation: {location}\r\nSet-Cookie: {cookie}\r\nContent-Length: 0\r\n\r\n"
        )
    };
    let page = || "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n".to_string();
    let (system, io) = MockHost::builder()
        .net([
            ("example.com:80", to("http://example.com:8080/", "first=1")),
            ("example.com:8080", to("http://other.example/", "second=2")),
            ("other.example:80", page()),
            ("secure.example:443", to("http://secure.example/", "s=1")),
            ("secure.example:80", page()),
            ("a.example:80", to("http://b.example/", "a=1")),
            ("b.example:80", to("/again", "b=1")),
            ("login.example:80", to("com.example.app:/cb?code=1", "l=1")),
        ])
        .build();
    run_text(POLICIES, system).expect("expected result");

    assert_eq!(
        String::from_utf8(io.output())
            .expect("lines of text")
            .lines()
            .collect::<Vec<_>>(),
        [
            "200 - -",
            "302 http://other.example/ second=2",
            "there were more redirects than the limit of 0",
            "302 http://example.com:8080/ first=1",
            "302 http://secure.example/ s=1",
            "200 - -",
            "there were more redirects than the limit of 3",
            "302 /again b=1",
            "302 com.example.app:/cb?code=1 l=1",
        ]
    );
}

// A program that must know which address answered it admits no redirect, and follows each by hand from the library's own two parts: where a reply points, and the request it asks for. At one hop fewer than there are, it holds the redirect it stopped at.
#[test]
fn a_program_follows_redirects_by_hand() {
    let source = r#"
        use /std/{Str, Nat, Io, Show, print}
        use /std/http/{Client, Error, Request, Response, Url}
        def by_hand: Client = Client { ..Client/default, follow = (_, _) => false };
        def through(request: Request, left: Nat) -> Io/Try(Error, {request: Request, response: Response}) =>
            let response = Client/perform(by_hand, request)!;
            match Client/redirect_of(request, response)
            | none() => Io/Try/pure((request = request, response = response))
            | some(target) =>
                match left
                | 0 => Io/Try/pure((request = request, response = response))
                | rest + 1 => through(Client/redirected(request, response.status.code, target), rest)
                end
            end;
        def told(left: Nat) -> Io({}) =>
            let r = Io/Try/run(through(Request/get(Url/of_str("http://example.com/")), left))!;
            print(
                match r
                | success(last) =>
                    Str/flatten([Url/to_str(last.request.url), " ", Nat/to_str(last.response.status.code), "\n"])
                | failure(e) => Show/show(e)
                end);
        def program() -> Io({}) =>
            let () = told(3)!;
            told(1);
        program()
        "#;
    let to = |location: &str| {
        format!("HTTP/1.1 302 Found\r\nLocation: {location}\r\nContent-Length: 0\r\n\r\n")
    };
    let (system, io) = MockHost::builder()
        .net([
            ("example.com:80", to("http://example.com:8080/")),
            ("example.com:8080", to("http://other.example/")),
            (
                "other.example:80",
                "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n".to_string(),
            ),
        ])
        .build();
    run_text(source, system).expect("expected result");

    assert_eq!(
        String::from_utf8(io.output()).expect("lines of text"),
        "http://other.example/ 200\nhttp://example.com:8080/ 302\n"
    );
}
