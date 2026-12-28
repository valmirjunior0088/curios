use {
    super::*,
    curios_native::test_support::*,
    std::{io::Read, sync::mpsc},
    tungstenite::{Error, stream::MaybeTlsStream},
};

/// A page holding its document, its program and one file under a directory, served on a port of its own until the test's process ends.
fn serving() -> u16 {
    let listener = bound(0).expect("a port of loopback's own");
    let port = listener.local_addr().unwrap().port();
    let served = Served {
        files: BTreeMap::from([
            (INDEX_HTML.to_string(), b"<!doctype html>".to_vec()),
            ("index.wasm".to_string(), b"\0asm".to_vec()),
            ("web/a b.js".to_string(), b"export {};".to_vec()),
        ]),
    };

    thread::spawn(move || serve_page(&listener, served));

    port
}

/// What the server at `port` answers `request`, written as a client writes it, as its status line, its headers and its body.
fn asked(port: u16, request: &str) -> (String, Vec<String>, Vec<u8>) {
    let mut stream = TcpStream::connect((Ipv4Addr::LOCALHOST, port)).unwrap();
    stream.write_all(request.as_bytes()).unwrap();

    let mut reply = Vec::new();
    stream.read_to_end(&mut reply).unwrap();

    let split = reply
        .windows(4)
        .position(|window| window == b"\r\n\r\n")
        .expect("a reply's head ends in a blank line");
    let head = String::from_utf8(reply[..split].to_vec()).unwrap();
    let mut lines = head.split("\r\n").map(str::to_string);

    (
        lines.next().unwrap(),
        lines.collect(),
        reply[split + 4..].to_vec(),
    )
}

/// `GET path` from the server at `port`, by its own name.
fn get(port: u16, path: &str) -> (String, Vec<String>, Vec<u8>) {
    asked(
        port,
        &format!("GET {path} HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n"),
    )
}

#[test]
fn the_root_answers_the_page_and_a_path_its_file() {
    let port = serving();

    let (status, headers, body) = get(port, "/");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert!(
        headers.contains(&"Content-Type: text/html; charset=utf-8".to_string()),
        "{headers:?}"
    );
    assert_eq!(body, b"<!doctype html>");

    let (status, _, body) = get(port, "/web/a%20b.js?v=1");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert_eq!(body, b"export {};");
}

/// A connection the system starts no thread for is closed with nothing written over it, two in a row are told as one refusal, and the server answers the next one it can.
#[test]
fn connections_given_no_thread_are_told_once_and_the_next_is_answered() {
    let listener = bound(0).expect("a port of loopback's own");
    let port = port_of(&listener).expect("the port is read");
    let (tell, told) = mpsc::channel();
    thread::spawn(move || {
        let site = Site::Page(page("<!doctype html>", b"\0asm"));

        serve(&listener, &site, PATIENCE, |text| {
            let _ = tell.send(text);
        })
    });
    assert_eq!(get(port, "/").0, "HTTP/1.1 200 OK");

    let Some(refused) = starting_no_thread(|| {
        [(); 2].map(|()| {
            let mut stream = TcpStream::connect((Ipv4Addr::LOCALHOST, port)).unwrap();
            let mut reply = Vec::new();

            stream.read_to_end(&mut reply).map(|_| reply)
        })
    }) else {
        return;
    };

    for reply in refused {
        assert_eq!(reply.expect("the connection is closed in order"), b"");
    }
    assert_eq!(get(port, "/").0, "HTTP/1.1 200 OK");
    let told = told.try_iter().collect::<Vec<_>>();
    assert_eq!(told.len(), 1, "{told:?}");
    assert!(told[0].contains("reload the page"), "{told:?}");
}

/// What answering one connection comes to where its client is given `patience`, `client` being handed the client's end: held by this thread until the answer is over, so nothing but the limit can end one that waits.
fn answered_within(
    patience: Duration,
    site: &Site<'_>,
    client: impl FnOnce(&TcpStream),
) -> io::Result<()> {
    let listener = bound(0).expect("a port of loopback's own");
    let port = port_of(&listener).expect("the port is read");
    let held = TcpStream::connect((Ipv4Addr::LOCALHOST, port)).expect("the server's port opens");
    let (stream, _) = listener.accept().expect("the connection is accepted");
    client(&held);

    answer(&stream, site, port, patience)
}

/// Whether `answered` ended for a limit on its socket, which a system tells by either of two kinds.
fn timed_out(answered: io::Result<()>) -> bool {
    answered.is_err_and(|error| {
        matches!(
            error.kind(),
            io::ErrorKind::WouldBlock | io::ErrorKind::TimedOut
        )
    })
}

/// A client that sends nothing is let go of, and so is one that sends its head a byte at a time, each well within the limit, for as long as it is let: the limit is the whole head's.
#[test]
fn a_client_that_never_ends_its_request_is_let_go_of() {
    let site = Site::Page(page("<!doctype html>", b"\0asm"));
    let patience = Duration::from_millis(200);

    assert!(timed_out(answered_within(patience, &site, |_| {})));
    assert!(timed_out(answered_within(patience, &site, |client| {
        let mut client = client.try_clone().expect("the client's end is shared");
        thread::spawn(move || {
            while client.write_all(b"a").is_ok() {
                thread::sleep(Duration::from_millis(5));
            }
        });
    })));
}

/// A client that asks for a file larger than what the system holds of a reply, and reads none of it, is let go of.
#[test]
fn a_client_that_stops_reading_its_reply_is_let_go_of() {
    let site = Site::Page(page("<!doctype html>", &vec![0; 64 << 20]));

    assert!(timed_out(answered_within(
        Duration::from_millis(200),
        &site,
        |mut client| {
            let port = client.peer_addr().expect("the server's address").port();
            write!(
                client,
                "GET /index.wasm HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n"
            )
            .expect("the request is written");
        },
    )));
}

/// A thread refused for a moment is had once the system has one again: a page's file waits for it, and is not lost.
#[test]
fn a_start_refused_for_a_moment_is_asked_again() {
    let mut refusals = 3;
    let started = insisted(|| match refusals {
        0 => Ok("started"),
        _ => {
            refusals -= 1;
            Err(io::Error::from(io::ErrorKind::WouldBlock))
        }
    });

    assert_eq!(started.expect("the fourth ask is answered"), "started");
}

/// `index.html` is the page's own name for its document, so a request by that name is a request for the root.
#[test]
fn the_root_and_the_pages_own_name_for_its_document_are_one_resource() {
    let port = serving();

    assert_eq!(get(port, "/index.html"), get(port, "/"));
}

#[test]
fn the_program_is_served_as_webassembly() {
    let port = serving();

    let (_, headers, _) = get(port, "/index.wasm");

    assert!(
        headers.contains(&"Content-Type: application/wasm".to_string()),
        "{headers:?}"
    );
}

#[test]
fn every_reply_says_no_store_and_closes() {
    let port = serving();

    for path in ["/", "/missing", "/index.wasm"] {
        let (_, headers, _) = get(port, path);

        assert!(
            headers.contains(&"Cache-Control: no-store".to_string()),
            "{path}: {headers:?}"
        );
        assert!(
            headers.contains(&"Connection: close".to_string()),
            "{path}: {headers:?}"
        );
    }
}

#[test]
fn a_path_the_page_holds_no_file_at_is_not_found() {
    let port = serving();

    for path in ["/missing.js", "/app/", "/web", "/index.html/"] {
        assert_eq!(get(port, path).0, "HTTP/1.1 404 Not Found", "{path}");
    }
}

#[test]
fn a_method_other_than_get_is_refused_naming_get() {
    let port = serving();

    let (status, headers, _) = asked(
        port,
        &format!("POST / HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nContent-Length: 0\r\n\r\n"),
    );

    assert_eq!(status, "HTTP/1.1 405 Method Not Allowed");
    assert!(headers.contains(&"Allow: GET".to_string()), "{headers:?}");
}

/// A name that resolves to loopback is how a page some other site loads would reach this one.
#[test]
fn a_host_other_than_loopbacks_own_is_refused() {
    let port = serving();

    assert_eq!(
        asked(
            port,
            &format!("GET / HTTP/1.1\r\nHost: localhost:{port}\r\n\r\n")
        )
        .0,
        "HTTP/1.1 200 OK"
    );
    for host in [
        format!("attacker.example:{port}"),
        "127.0.0.1".to_string(),
        String::new(),
    ] {
        assert_eq!(
            asked(port, &format!("GET / HTTP/1.1\r\nHost: {host}\r\n\r\n")).0,
            "HTTP/1.1 421 Misdirected Request",
            "{host:?}"
        );
    }
}

/// A head is read to its end before it is answered, so one past the bound is refused however it arrives, and what parses as no request is refused as such.
#[test]
fn a_head_past_the_bound_or_that_is_no_request_is_refused() {
    let port = serving();
    let past = format!(
        "GET / HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nX-Long: {}\r\n\r\n",
        "a".repeat(HEAD)
    );

    assert_eq!(
        asked(port, &past).0,
        "HTTP/1.1 431 Request Header Fields Too Large"
    );
    assert_eq!(
        asked(port, "NOT HTTP AT ALL\r\n\r\n").0,
        "HTTP/1.1 400 Bad Request"
    );
}

#[test]
fn a_port_another_holds_is_refused_naming_the_flag_that_picks_another() {
    let taken = bound(0).unwrap();
    let port = taken.local_addr().unwrap().port();

    let refusal = bound(port).unwrap_err().render();

    assert!(
        refusal.starts_with(&format!(
            "address unavailable\n│  `127.0.0.1:{port}` could not be served on\n"
        )) && refusal.contains("write `--port` to serve on another"),
        "{refusal}"
    );
}

/// The query is the loader's to decode, so every byte but the unreserved ones crosses percent-encoded, a separator of the query's own among them.
#[test]
fn a_url_names_the_root_and_carries_each_argument_percent_encoded() {
    assert_eq!(url(8000, &[]), "http://127.0.0.1:8000/");
    assert_eq!(
        url(8001, &["one".into(), "a&b=c+d".into(), "é".into()]),
        "http://127.0.0.1:8001/?arg=one&arg=a%26b%3Dc%2Bd&arg=%C3%A9"
    );
}

#[test]
fn a_path_is_decoded_before_it_is_looked_for_and_a_malformed_escape_is_refused() {
    let port = serving();

    assert_eq!(get(port, "/%77eb/a%20b.js").0, "HTTP/1.1 200 OK");
    for path in ["/web/a%2", "/web/a%+1.js", "/%FF"] {
        assert_eq!(get(port, path).0, "HTTP/1.1 400 Bad Request", "{path}");
    }
}

/// A page of a run: its document and its program.
fn page(document: &str, program: &[u8]) -> Served {
    Served {
        files: BTreeMap::from([
            (INDEX_HTML.to_string(), document.as_bytes().to_vec()),
            ("index.wasm".to_string(), program.to_vec()),
        ]),
    }
}

/// A run's report as a test keeps it: a line written before anything is served, then for each step a line as it begins, what its guest wrote as it is told, and, once its outcome is taken, a line naming it and the posted trap, where there is one.
struct Kept(Vec<u8>);

impl Reporting for Kept {
    fn began(&mut self, step: Step) {
        self.0
            .extend(format!("began {}/{}\n", step.subject, step.test).into_bytes());
    }

    fn wrote(&mut self, _stream: Stream, bytes: &[u8]) {
        self.0.extend(bytes);
    }

    fn took(&mut self, step: Step, outcome: &Posted, _taken: Duration) {
        self.0
            .extend(format!("step {}/{}\n", step.subject, step.test).into_bytes());
        self.0
            .extend(outcome.trap.clone().unwrap_or_default().into_bytes());
    }

    fn written(&self) -> Vec<u8> {
        self.0.clone()
    }
}

/// A report with a defect: it panics at what a test writes.
struct Broken(Kept);

impl Reporting for Broken {
    fn began(&mut self, step: Step) {
        self.0.began(step);
    }

    fn wrote(&mut self, _stream: Stream, _bytes: &[u8]) {
        panic!("the report broke");
    }

    fn took(&mut self, step: Step, outcome: &Posted, taken: Duration) {
        self.0.took(step, outcome, taken);
    }

    fn written(&self) -> Vec<u8> {
        self.0.written()
    }
}

/// [`running_to`] a report kept by [`Kept`].
fn running() -> (u16, thread::JoinHandle<Result<(), Box<Report>>>) {
    running_to(Kept(b"begun\n".to_vec()))
}

/// A run of two pages, the first scheduling two tests and the second one, served on a port of its own, told to `report`; the thread serving the run ends once every step is taken.
fn running_to(
    report: impl Reporting + Send + 'static,
) -> (u16, thread::JoinHandle<Result<(), Box<Report>>>) {
    running_within(PATIENCE, report)
}

/// [`running_to`], its clients given `patience`.
fn running_within(
    patience: Duration,
    report: impl Reporting + Send + 'static,
) -> (u16, thread::JoinHandle<Result<(), Box<Report>>>) {
    let listener = bound(0).expect("a port of loopback's own");
    let port = listener.local_addr().unwrap().port();
    let served = thread::spawn(move || {
        let run = Run::new(
            vec![
                (page("<!doctype html>first", b"\0asm1"), 2),
                (page("<!doctype html>second", b"\0asm2"), 1),
            ],
            report,
        );

        serve(&listener, &Site::Run(run), patience, said)
    });

    (port, served)
}

/// A run's socket, as a client holds it.
type Socket = WebSocket<MaybeTlsStream<TcpStream>>;

/// The run's socket at `port`, opened as a runner opens it.
fn socket(port: u16) -> Result<Socket, Error> {
    tungstenite::connect(format!("ws://127.0.0.1:{port}/")).map(|(socket, _)| socket)
}

/// An outcome as a runner sends one, with `trap` where there is one.
fn outcome(trap: Option<&str>) -> Message {
    let trap = trap.map_or("null".to_string(), |trap| format!("{trap:?}"));

    Message::text(format!(
        "{{\"outcome\":{{\"exitCode\":0,\"trap\":{trap},\"held\":true}}}}"
    ))
}

/// A write on standard output as a runner sends one, `bytes` in base64.
fn wrote(bytes: &str) -> Message {
    Message::text(format!(
        "{{\"wrote\":{{\"stream\":\"stdout\",\"bytes\":\"{bytes}\"}}}}"
    ))
}

/// The next reply `socket` is sent: what was written, and the next step.
fn reply(socket: &mut Socket) -> (String, Option<Step>) {
    let Message::Text(text) = socket.read().expect("a reply") else {
        panic!("a reply is a text message");
    };
    let reply = Reply::parse(text.as_bytes()).expect("a reply");

    (
        String::from_utf8(reply.decoded().expect("base64")).unwrap(),
        reply.next,
    )
}

/// The status a handshake for the run's socket at `port` is answered with, stating `headers` beside the ones that ask for it.
fn handshake(port: u16, headers: &str) -> String {
    asked(
        port,
        &format!(
            "GET / HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n{headers}\r\n"
        ),
    )
    .0
}

#[test]
fn a_run_is_the_runner_at_the_root_and_the_page_in_hand_beside_it() {
    let (port, _served) = running();

    let (status, headers, runner) = get(port, "/");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert!(
        headers.contains(&"Content-Type: text/html; charset=utf-8".to_string()),
        "{headers:?}"
    );
    let runner = String::from_utf8(runner).unwrap();
    assert!(runner.contains("{\"argument\":\"arg\"}"), "{runner}");
    assert_eq!(get(port, "/index.html").2, b"<!doctype html>first");
    assert_eq!(get(port, "/index.wasm").2, b"\0asm1");
    assert_eq!(get(port, "/missing").0, "HTTP/1.1 404 Not Found");
    let (status, headers, _) = asked(
        port,
        &format!("POST / HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nContent-Length: 0\r\n\r\n"),
    );
    assert_eq!(status, "HTTP/1.1 405 Method Not Allowed");
    assert!(headers.contains(&"Allow: GET".to_string()), "{headers:?}");
}

/// A browser states the origin of every page that asks for a socket, so one stating another site's is no runner this run serves.
#[test]
fn a_socket_is_refused_from_another_origin_at_another_version_or_without_a_key() {
    let (port, _served) = running();
    let key = "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n";

    assert_eq!(
        handshake(
            port,
            &format!("{key}Sec-WebSocket-Version: 13\r\nOrigin: http://attacker.example\r\n")
        ),
        "HTTP/1.1 403 Forbidden"
    );
    assert_eq!(
        handshake(
            port,
            &format!(
                "{key}Sec-WebSocket-Version: 13\r\nOrigin: http://127.0.0.1:{}\r\n",
                port + 1
            )
        ),
        "HTTP/1.1 403 Forbidden"
    );
    assert_eq!(
        handshake(port, &format!("{key}Sec-WebSocket-Version: 8\r\n")),
        "HTTP/1.1 400 Bad Request"
    );
    assert_eq!(
        handshake(port, "Sec-WebSocket-Version: 13\r\n"),
        "HTTP/1.1 400 Bad Request"
    );
    // Nothing above held the run: a runner's socket still opens, from the run's own origin.
    let mut socket = tungstenite::connect(
        tungstenite::ClientRequestBuilder::new(format!("ws://127.0.0.1:{port}/").parse().unwrap())
            .with_header("Origin", format!("http://localhost:{port}")),
    )
    .expect("the runner's own origin opens the socket")
    .0;
    assert_eq!(
        reply(&mut socket).1,
        Some(Step {
            subject: 0,
            test: 0
        })
    );
}

#[test]
fn the_socket_is_sent_the_report_so_far_and_the_step_in_hand_and_drives_the_run_to_its_end() {
    let (port, served) = running();
    let mut socket = socket(port).expect("the run's socket opens");

    // Opened, it is sent what was written before anything was served, and the step in hand, begun as it is handed over.
    assert_eq!(
        reply(&mut socket),
        (
            "begun\nbegan 0/0\n".to_string(),
            Some(Step {
                subject: 0,
                test: 0
            })
        )
    );
    // The first step, its guest writing `hi`, which is told and answered with nothing, and then ending: what was written, and the next step.
    socket.send(wrote("aGk=")).unwrap();
    socket.send(outcome(None)).unwrap();
    assert_eq!(
        reply(&mut socket),
        (
            "histep 0/0\nbegan 0/1\n".to_string(),
            Some(Step {
                subject: 0,
                test: 1
            })
        )
    );
    // The first page's last step switches the page in hand.
    socket.send(outcome(None)).unwrap();
    assert_eq!(
        reply(&mut socket).1,
        Some(Step {
            subject: 1,
            test: 0
        })
    );
    assert_eq!(get(port, "/index.html").2, b"<!doctype html>second");
    assert_eq!(get(port, "/index.wasm").2, b"\0asm2");
    // The last step, trapped: its trap written, no next step, and the serve ends, its port closed.
    socket.send(outcome(Some("boom"))).unwrap();
    assert_eq!(reply(&mut socket), ("step 1/0\nboom".to_string(), None));
    served.join().unwrap().unwrap();
    assert!(TcpStream::connect((Ipv4Addr::LOCALHOST, port)).is_err());
}

/// A run's socket is held to no limit of a request's: a test that says nothing for longer than one ends as any does.
#[test]
fn a_test_that_outlasts_a_requests_limit_ends_its_step() {
    let patience = Duration::from_secs(2);
    let (port, served) = running_within(patience, Kept(Vec::new()));
    let mut socket = socket(port).expect("the run's socket opens");

    assert!(reply(&mut socket).1.is_some());
    thread::sleep(patience + patience / 4);
    socket.send(outcome(None)).unwrap();
    while reply(&mut socket).1.is_some() {
        socket.send(outcome(None)).unwrap();
    }

    served.join().unwrap().unwrap();
}

/// A message past what a run takes ends the run and is told by what it held, where it once closed its socket with nothing said and left the command waiting.
#[test]
fn a_message_past_what_a_run_takes_ends_the_run_and_is_told() {
    let (port, served) = running();
    let mut socket = socket(port).expect("the run's socket opens");
    reply(&mut socket);
    // The run hangs up at the message's head, so what is left of it may find nobody to take it.
    let _ = socket.send(wrote(&"a".repeat(OUTCOME)));

    let refused = served
        .join()
        .unwrap()
        .expect_err("a run is refused for a message it cannot take")
        .render();
    assert!(refused.contains("message too large"), "{refused}");
    assert!(TcpStream::connect((Ipv4Addr::LOCALHOST, port)).is_err());
}

#[test]
fn a_second_socket_is_refused_while_one_drives_and_the_next_resumes_at_the_step_in_hand_sent_the_whole_report()
 {
    let (port, _served) = running();
    let mut driving = socket(port).expect("the run's socket opens");
    reply(&mut driving);
    driving.send(outcome(None)).unwrap();
    reply(&mut driving);

    match socket(port) {
        Err(Error::Http(response)) => assert_eq!(response.status(), 409),
        other => panic!("a second socket is refused, not {:?}", other.map(|_| ())),
    }

    // Once the driving socket has closed, the run is let go, and the next to open resumes it where it stands, sent everything written so far: the step in hand is handed over again, and is the one test still, begun once.
    driving.close(None).unwrap();
    while driving.read().is_ok() {}
    let mut resumed = socket(port).expect("a socket opens once none drives the run");
    assert_eq!(
        reply(&mut resumed),
        (
            "begun\nbegan 0/0\nstep 0/0\nbegan 0/1\n".to_string(),
            Some(Step {
                subject: 0,
                test: 1
            })
        )
    );
}

/// A panic on a connection's thread lets the run go, and the next socket drives it to its end; the serve then ends on that panic as it was raised, where a scope that found it unjoined would raise one of its own and tell a second defect.
#[test]
fn a_run_whose_connection_panicked_ends_on_that_panic() {
    let (port, served) = running_to(Broken(Kept(Vec::new())));
    let mut broken = socket(port).expect("the run's socket opens");
    reply(&mut broken);
    broken.send(wrote("aGk=")).unwrap();
    while broken.read().is_ok() {}

    let mut socket = socket(port).expect("a socket opens once the one that broke let the run go");
    while reply(&mut socket).1.is_some() {
        socket.send(outcome(None)).unwrap();
    }

    let raised = served.join().expect_err("the serve ends on the panic");
    assert_eq!(raised.downcast_ref(), Some(&"the report broke"));
}

/// A connection that asks for nothing, as a browser opens one ahead of need, holds no run up: the serve ends with it still open, and it reads the end.
#[test]
fn a_run_ends_with_a_connection_open_that_asked_for_nothing() {
    let (port, served) = running();
    let mut idle = TcpStream::connect((Ipv4Addr::LOCALHOST, port)).unwrap();
    let mut socket = socket(port).expect("the run's socket opens");

    while reply(&mut socket).1.is_some() {
        socket.send(outcome(None)).unwrap();
    }

    let (ended, end) = std::sync::mpsc::channel();
    thread::spawn(move || ended.send(served.join().unwrap().is_ok()));
    assert_eq!(end.recv_timeout(Duration::from_secs(10)), Ok(true));
    assert_eq!(idle.read(&mut [0; 1]).unwrap(), 0);
}
