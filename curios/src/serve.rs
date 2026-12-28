//! Serving a browser on this machine: the files a browser build is, or a run of tests, held in memory and answered over loopback — a page until the process is stopped, a run until every test has reported.
//!
//! **Only what a page needs.** A request is a `GET` of a path, answered with the file at that page path, or with `index.html`, the page's own name for its document, for `/`; the page stands at the root, so its relative paths resolve there. Every reply says `Cache-Control: no-store`, since a page changes by running the command again, and `Connection: close`, so no connection outlives its one request but a run's socket.
//!
//! **A run is the runner at the root, its socket, and one subject's page beside them.** `GET /` answers the runner, and the same request asking to upgrade opens the socket the runner drives the run over. The run is driven over one socket at a time: it is sent the step in hand — the first unreported test in plan order — and each outcome it sends back is taken as that step's, answered with the next step and what the command has written that the socket has not been sent — every line of the run so far as the socket opens, so a page opened late or reloaded shows the whole report. A socket asked for while another drives the run is refused, and one that closes, however it closes, lets the run go, so the next to open resumes it at the step in hand. `index.html` and every other path is the page of the subject in hand, which switches to the next subject with its last report; the run is complete when every step is taken.
//!
//! **Loopback, and only by its own name.** The server binds `127.0.0.1` and refuses a request whose `Host` is not that address or `localhost` at its port, which keeps a page some other site loads from reaching it through a name that resolves here, and a socket asked for under an `Origin` other than those, which a browser states for every page and which no page can forge, so only the runner a run serves drives it.

#[cfg(test)]
mod tests;

use {
    crate::said,
    curios_browser::{
        ARGUMENT, INDEX_HTML, Posted, Reply, Sent, Step, Stream, content_type, runner,
    },
    curios_common::{OsError, Report, Said, Unstarted},
    curios_package::Refused,
    httparse::{EMPTY_HEADER, Error, Status},
    std::{
        any::Any,
        collections::BTreeMap,
        ffi::OsString,
        io::{self, Read, Write},
        mem,
        net::{Ipv4Addr, Shutdown, TcpListener, TcpStream},
        panic,
        sync::{Arc, Mutex, PoisonError, Weak},
        thread::{self, ScopedJoinHandle},
        time::{Duration, Instant},
    },
    tungstenite::{
        Message, WebSocket,
        error::CapacityError,
        handshake::server::{create_response, write_response},
        http::Version,
        protocol::{CloseFrame, Role, WebSocketConfig, frame::coding::CloseCode},
    },
};

/// The port a page is served on where `--port` names none.
pub const PORT: u16 = 8000;

/// The most a request's head may hold before it is refused: far past any a browser sends for a page.
const HEAD: usize = 16 * 1024;

/// The most headers a request's head may state before it is refused: far past any a browser sends.
const HEADERS: usize = 64;

/// How long the system is asked again for the thread of a connection before the connection is closed: past what the threads of a page's other files take to end.
const STARTING: Duration = Duration::from_secs(1);

/// How long is left between two asks for a thread, and after a connection the system would not accept.
const BETWEEN_ASKS: Duration = Duration::from_millis(10);

/// How long a client is given for the whole of its request's head, and how long a write of its reply may wait with none of it taken: what Node and nginx give a head, and nginx a write. A run's socket is held to neither, since a test may take as long as it likes.
const PATIENCE: Duration = Duration::from_secs(60);

/// The most a message a runner sends may hold before the run is ended for it: a write arrives in pieces far under it, and an outcome holds the records of one test's failed checks.
const OUTCOME: usize = 16 * 1024 * 1024;

/// A page held to serve: every file of it by its page path.
pub struct Served {
    pub files: BTreeMap<String, Vec<u8>>,
}

/// What a serve answers: one page, as `run` serves it, or a run of tests.
pub enum Site<'a> {
    Page(Served),
    Run(Run<'a>),
}

impl Site<'_> {
    /// Whether the serve is done: never for a page, and for a run once every step is taken.
    fn complete(&self) -> bool {
        match self {
            Site::Page(_) => false,
            Site::Run(run) => run.in_hand().is_none(),
        }
    }

    /// How a serve that is done ended: a run is refused where a page of it sent more in one message than a run takes.
    fn ending(&self) -> Result<(), Box<Report>> {
        match self {
            Site::Page(_) => Ok(()),
            Site::Run(run) => match run.state().refused {
                None => Ok(()),
                Some(size) => Err(Refused::of("message too large")
                    .stating(format_args!(
                        "a page of the run sent {size} bytes in one message"
                    ))
                    .stating(format_args!("a run takes {OUTCOME}"))
                    .stating("what a test writes is sent in pieces, so it is not that")
                    .stating("it is what the test's failed checks hold")
                    .about_named("--target browser")),
            },
        }
    }
}

/// A run of tests served: the runner document, each subject's page in plan order with how many tests it schedules, and where the run is.
pub struct Run<'a> {
    runner: Vec<u8>,
    pages: Vec<(Served, usize)>,
    state: Mutex<State<'a>>,
}

/// What a run tells of each step as its page runs it — the command, which prints and tallies — and the report it keeps of the run.
pub trait Reporting {
    /// `step` is handed to a page: its test is in hand from here, until its outcome is taken.
    fn began(&mut self, step: Step);

    /// The test of the step in hand wrote `bytes` on `stream`.
    fn wrote(&mut self, stream: Stream, bytes: &[u8]);

    /// Take `outcome` as `step`'s, `taken` being the time from the step's being sent to its outcome's arriving.
    fn took(&mut self, step: Step, outcome: &Posted, taken: Duration);

    /// Everything written of the run so far, in the order it was written: what every socket is sent, from its first byte as it opens.
    fn written(&self) -> Vec<u8>;
}

/// Where a run is, whether a socket drives it, and what takes its outcomes.
struct State<'a> {
    /// The page in hand, past the last once the run is complete, and the test in hand on it.
    page: usize,
    test: usize,
    driven: bool,
    /// Whether the report was told the step in hand began: a step handed over again is the one test still, begun once.
    begun: bool,
    /// What the message that ended the run held, where one was past [`OUTCOME`]: no step is in hand from then on.
    refused: Option<usize>,
    report: Box<dyn Reporting + Send + 'a>,
}

/// The step in hand's outcome is read only over a socket that has been sent that step, which a run past its last never sends.
const DRIVEN_WHILE_IN_HAND: &str = "an outcome is read only while a step is in hand";

impl<'a> Run<'a> {
    /// A run over `pages`, each with how many tests it schedules, `report` taking each step's outcome and keeping what is written of the run.
    pub fn new(pages: Vec<(Served, usize)>, report: impl Reporting + Send + 'a) -> Self {
        Self {
            runner: runner(),
            pages,
            state: Mutex::new(State {
                page: 0,
                test: 0,
                driven: false,
                begun: false,
                refused: None,
                report: Box::new(report),
            }),
        }
    }

    /// Where the run is, held past a poison: a socket's thread that panicked lets the run go as it unwinds, and the run's other sockets go on, and a panic leaves the step in hand where it stood, each field set in one step.
    fn state(&self) -> std::sync::MutexGuard<'_, State<'a>> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// The step in hand, or none once the run is complete.
    fn in_hand(&self) -> Option<Step> {
        let state = self.state();

        step_of(&state, self.pages.len())
    }

    /// The page in hand's files, where a page is in hand.
    fn current(&self) -> Option<&Served> {
        let state = self.state();

        self.pages.get(state.page).map(|(page, _)| page)
    }

    /// The run held for a socket opening now, or none where another socket drives it.
    fn held(&self) -> Option<Held<'_, 'a>> {
        let mut state = self.state();
        if state.driven {
            return None;
        }
        state.driven = true;

        Some(Held(self))
    }

    /// End the run at a message of `size` bytes, more than one takes: the rest of it stands unread on its socket, so nothing after it can be read.
    fn refuse(&self, size: usize) {
        self.state().refused = Some(size);
    }

    /// What the test of the step in hand wrote on `stream`, told as it arrives.
    fn wrote(&self, stream: Stream, bytes: &[u8]) {
        self.state().report.wrote(stream, bytes);
    }

    /// The step in hand's outcome taken, `taken` after the socket that read it was sent the step.
    fn reported(&self, outcome: &Posted, taken: Duration) {
        let mut state = self.state();
        let step = step_of(&state, self.pages.len()).expect(DRIVEN_WHILE_IN_HAND);

        state.report.took(step, outcome, taken);
        state.begun = false;
        state.test += 1;
        if state.test == self.pages[state.page].1 {
            state.page += 1;
            state.test = 0;
        }
    }

    /// The reply due a socket that has been sent `sent` bytes of the report: the rest of it, and the step in hand, which the report is told began where it has not been — `sent` moved past what the reply carries.
    fn reply(&self, sent: &mut usize) -> Reply {
        let mut state = self.state();
        let next = step_of(&state, self.pages.len());
        if let Some(step) = next
            && !mem::replace(&mut state.begun, true)
        {
            state.report.began(step);
        }
        let written = state.report.written();
        let reply = Reply::new(&written[*sent..], next);
        *sent = written.len();

        reply
    }
}

/// A run while one socket drives it, let go however the socket ends.
struct Held<'r, 'a>(&'r Run<'a>);

impl Drop for Held<'_, '_> {
    fn drop(&mut self) {
        self.0.state().driven = false;
    }
}

/// The step `state` is at, or none past the last of `pages` pages and in a run ended before it.
fn step_of(state: &State<'_>, pages: usize) -> Option<Step> {
    (state.refused.is_none() && state.page < pages).then_some(Step {
        subject: state.page,
        test: state.test,
    })
}

/// Where a browser opens the page served on `port`, its program handed `args`: the root, each argument a pair of the query under the key the page claims, every byte but the unreserved ones percent-encoded, as the loader decodes them.
pub fn url(port: u16, args: &[OsString]) -> String {
    let query = args
        .iter()
        .map(|arg| {
            let mut pair = format!("{ARGUMENT}=");
            for &byte in arg.as_encoded_bytes() {
                match byte {
                    b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => {
                        pair.push(char::from(byte));
                    }
                    _ => pair.push_str(&format!("%{byte:02X}")),
                }
            }

            pair
        })
        .collect::<Vec<_>>()
        .join("&");

    match query.is_empty() {
        true => format!("http://127.0.0.1:{port}/"),
        false => format!("http://127.0.0.1:{port}/?{query}"),
    }
}

/// The listener a page is served on, at `port` of loopback, or why there is none: a port another process holds is refused by its number and by the flag that picks another.
pub fn bound(port: u16) -> Result<TcpListener, Box<Report>> {
    TcpListener::bind((Ipv4Addr::LOCALHOST, port)).map_err(|error| {
        Refused::of("address unavailable")
            .stating(format_args!("`127.0.0.1:{port}` could not be served on"))
            .stating(OsError(&error))
            .stating("write `--port` to serve on another")
            .about_named(format!("127.0.0.1:{port}"))
    })
}

/// The port `listener` is bound to, which is the one asked for, or the one the system chose where none was.
pub fn port_of(listener: &TcpListener) -> Result<u16, Box<Report>> {
    listener
        .local_addr()
        .map(|address| address.port())
        .map_err(|error| {
            Refused::of("address unavailable")
                .stating("the address served on could not be read")
                .stating(OsError(&error))
                .about_named("--port")
        })
}

/// Answer every connection `listener` accepts with `served`, each on a thread of its own, until the process is stopped.
pub fn serve_page(listener: &TcpListener, served: Served) -> Result<(), Box<Report>> {
    serve(listener, &Site::Page(served), PATIENCE, said)
}

/// Answer every connection `listener` accepts with `run`, each on a thread of its own, until every step of the run is taken and its last reply sent.
pub fn serve_run(listener: &TcpListener, run: Run<'_>) -> Result<(), Box<Report>> {
    serve(listener, &Site::Run(run), PATIENCE, said)
}

/// Answer every connection `listener` accepts with `site`, each on a thread of its own, until the site is complete: the socket that takes a run's last step connects back once its reply is sent, so the accept ends.
///
/// **The end waits on no client.** A browser may open a connection ahead of need and ask for nothing over it, so each connection still open once the site is complete has its reading half shut: one waiting for a request reads the end and lets go, and one being answered is answered, or let go of once its client has taken nothing for `patience` ([`PATIENCE`]).
///
/// **A panic on a connection's thread is raised again once the site is complete** ([`Answering`]): the others go on until then, and it was reported on its own thread.
///
/// **A connection the system starts no thread for waits for one** ([`insisted`]), since a page that loses a file is a test told as failed. It waits on the accepting thread, which holds up nobody: while no thread is to be had, no other connection could be answered either. Past the wait it is closed unanswered, which `tell` is handed once for as long as it lasts. No answer is written for it: a client slow to ask would then hold the accepting thread from a connection it has a thread for.
fn serve(
    listener: &TcpListener,
    site: &Site<'_>,
    patience: Duration,
    tell: impl Fn(String),
) -> Result<(), Box<Report>> {
    let port = port_of(listener)?;

    thread::scope(|scope| {
        let mut open = Vec::<Weak<TcpStream>>::new();
        let mut answering = Answering::default();
        let mut refusing = false;
        for accepted in listener.incoming() {
            if site.complete() {
                break;
            }
            let stream = match accepted {
                Ok(stream) => stream,
                // One that fails before it is accepted is its client's, and ends nothing else. One the system has no descriptor for stands in the queue still, and is refused again at once, so the next ask waits.
                Err(_) => {
                    thread::sleep(BETWEEN_ASKS);
                    continue;
                }
            };

            // Held weakly, since a connection closes as the thread answering it lets go of it.
            let stream = Arc::new(stream);
            open.retain(|stream| stream.strong_count() > 0);
            open.push(Arc::downgrade(&stream));
            // Held here as well until it has its thread, or is told to have none and closes.
            let started = insisted(|| {
                answering.let_go();
                let stream = Arc::clone(&stream);
                thread::Builder::new().spawn_scoped(scope, move || {
                    // A client that goes away mid-reply is no failure of the server's.
                    let _ = answer(&stream, site, port, patience);
                })
            });
            match started {
                Ok(thread) => {
                    refusing = false;
                    answering.began(thread);
                }
                Err(error) => {
                    if !mem::replace(&mut refusing, true) {
                        let mut said =
                            Said::line("a connection was closed unanswered, so reload the page");
                        said.stating(Unstarted(&error));
                        tell(said.to_string());
                    }
                }
            }
        }
        for stream in open.iter().filter_map(Weak::upgrade) {
            // One its client has closed already has no half left to shut.
            let _ = stream.shutdown(Shutdown::Read);
        }
        answering.ended();
    });

    site.ending()
}

/// What `start` answers, asked again for as long as it is refused, and its last refusal once that has gone on for [`STARTING`].
fn insisted<T>(mut start: impl FnMut() -> io::Result<T>) -> io::Result<T> {
    let over = Instant::now() + STARTING;

    loop {
        match start() {
            Err(_) if Instant::now() < over => thread::sleep(BETWEEN_ASKS),
            started => return started,
        }
    }
}

/// The threads a site's connections are answered on, each joined, so a scope finds no panic of theirs to raise as one of its own: the first one joined that panicked is raised again as itself, which no hook hears.
#[derive(Default)]
struct Answering<'scope> {
    threads: Vec<ScopedJoinHandle<'scope, ()>>,
    panicked: Option<Box<dyn Any + Send>>,
}

impl<'scope> Answering<'scope> {
    /// Let go of the threads that have ended, and of the stack each holds until it is joined: a page is served until the process is stopped, over as many connections as are opened, and one that waits for a thread may be waiting for the room.
    fn let_go(&mut self) {
        self.join(ScopedJoinHandle::is_finished);
    }

    /// Hold `thread` until it has ended.
    fn began(&mut self, thread: ScopedJoinHandle<'scope, ()>) {
        self.threads.push(thread);
    }

    /// Wait for every thread held, and raise the panic kept, where one was.
    fn ended(mut self) {
        self.join(|_| true);
        if let Some(payload) = self.panicked {
            panic::resume_unwind(payload);
        }
    }

    /// Join each thread `joined` holds of, keeping the first panic.
    fn join(&mut self, joined: impl Fn(&ScopedJoinHandle<'scope, ()>) -> bool) {
        for thread in self.threads.extract_if(.., |thread| joined(thread)) {
            if let Err(payload) = thread.join() {
                self.panicked.get_or_insert(payload);
            }
        }
    }
}

/// One response: its status line, the headers past the ones every response carries, and its body.
struct Response {
    status: &'static str,
    headers: Vec<(&'static str, String)>,
    body: Vec<u8>,
}

impl Response {
    fn text(status: &'static str, body: &str) -> Self {
        Self {
            status,
            headers: vec![("Content-Type", "text/plain; charset=utf-8".to_string())],
            body: format!("{body}\n").into_bytes(),
        }
    }

    fn file(path: &str, bytes: &[u8]) -> Self {
        Self {
            status: "200 OK",
            headers: vec![("Content-Type", content_type(path).to_string())],
            body: bytes.to_vec(),
        }
    }
}

/// What a request is answered with: a response, or the switch to a run's socket its handshake asked for, the run held for it.
enum Answer<'r, 'a> {
    Response(Response),
    Socket {
        switch: tungstenite::handshake::server::Response,
        held: Held<'r, 'a>,
    },
}

impl From<Response> for Answer<'_, '_> {
    fn from(response: Response) -> Self {
        Answer::Response(response)
    }
}

/// Read one request from `stream` and answer it: write its response, or switch to the run's socket and drive the run over it. A client slower than `patience` allows ([`PATIENCE`]) is a failure of the read or the write that waited on it, and is told nothing.
fn answer(
    mut stream: &TcpStream,
    site: &Site<'_>,
    port: u16,
    patience: Duration,
) -> io::Result<()> {
    stream.set_write_timeout(Some(patience))?;
    // What the client sent past the head is the socket's, where one opens.
    let (answered, past) = match request(stream, patience)? {
        Ok((request, past)) => (replied(&request, site, port), past),
        Err(refused) => (refused.into(), Vec::new()),
    };

    match answered {
        Answer::Response(response) => {
            write!(stream, "HTTP/1.1 {}\r\n", response.status)?;
            for (name, value) in &response.headers {
                write!(stream, "{name}: {value}\r\n")?;
            }
            write!(
                stream,
                "Content-Length: {}\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n",
                response.body.len()
            )?;
            stream.write_all(&response.body)?;
            stream.flush()
        }
        Answer::Socket { switch, held } => {
            write_response(stream, &switch).map_err(io::Error::other)?;
            stream.flush()?;
            stream.set_read_timeout(None)?;
            stream.set_write_timeout(None)?;
            let socket = WebSocket::from_partially_read(
                stream,
                past,
                Role::Server,
                Some(WebSocketConfig::default().max_message_size(Some(OUTCOME))),
            );

            drive(socket, held, port).map_err(io::Error::other)
        }
    }
}

/// Drive the run `held` holds over `socket`: the report so far and the step in hand sent at once, then what the runner sends of that step — each write told as it arrives, and its outcome taken and answered with what the command wrote since and the next step, until the last, after which the socket is closed and the accept, listening on `port`, woken. A message that is no outcome closes the socket saying so.
fn drive(
    mut socket: WebSocket<&TcpStream>,
    held: Held<'_, '_>,
    port: u16,
) -> tungstenite::Result<()> {
    let run = held.0;
    // What of the report this socket has been sent: nothing as it opens, so its first reply carries all of it.
    let mut sent = 0;
    let mut reply = run.reply(&mut sent);
    // When this socket was sent the step in hand, which is when its page began to load: a step handed over again, to a page reloaded or opened in another's place, is run again from its start, and timed from there.
    let mut handed = Instant::now();
    socket.send(message_of(&reply))?;

    while reply.next.is_some() {
        let read = match socket.read() {
            Err(tungstenite::Error::Capacity(CapacityError::MessageTooLong { size, .. })) => {
                run.refuse(size);
                break;
            }
            read => read?,
        };
        let read = match read {
            Message::Text(text) => Sent::parse(text.as_bytes()),
            Message::Binary(_) => Err("a message of the run is text".to_string()),
            Message::Close(_) => return Ok(()),
            Message::Ping(_) | Message::Pong(_) | Message::Frame(_) => continue,
        };
        // A write is told and the step stays in hand; the outcome ends it and is answered.
        let taken = match read {
            Ok(Sent::Wrote(wrote)) => wrote.decoded().map(|bytes| {
                run.wrote(wrote.stream, &bytes);
            }),
            Ok(Sent::Outcome(outcome)) => {
                run.reported(&outcome, handed.elapsed());
                reply = run.reply(&mut sent);
                handed = Instant::now();
                socket.send(message_of(&reply))?;

                Ok(())
            }
            Err(refusal) => Err(refusal),
        };
        if taken.is_err() {
            return socket.close(Some(CloseFrame {
                code: CloseCode::Invalid,
                reason: "the message is none of the run's".into(),
            }));
        }
    }

    let closed = socket.close(None);
    // The accept is blocked until a connection arrives: this one is it, and the loop ends on it without answering it.
    let _ = TcpStream::connect((Ipv4Addr::LOCALHOST, port));

    closed
}

/// `reply` as the socket carries it.
fn message_of(reply: &Reply) -> Message {
    Message::text(String::from_utf8(reply.render()).expect("a reply renders as JSON"))
}

/// The request `stream` carries, read to the end of its head, with what the client sent past it, or the response refusing it: a head past [`HEAD`] or stating more than [`HEADERS`] headers, and one that is no HTTP request's. The whole head has `patience` to come, so each read waits for what is left of it: a limit of the socket's own begins again at every byte.
fn request(
    mut stream: &TcpStream,
    patience: Duration,
) -> io::Result<Result<(tungstenite::handshake::server::Request, Vec<u8>), Response>> {
    let over = Instant::now() + patience;
    let mut head = Vec::new();
    let mut chunk = [0; 4096];

    loop {
        let left = over.saturating_duration_since(Instant::now());
        if left.is_zero() {
            return Err(io::ErrorKind::TimedOut.into());
        }
        stream.set_read_timeout(Some(left))?;
        let read = stream.read(&mut chunk)?;
        if read == 0 {
            return Err(io::ErrorKind::UnexpectedEof.into());
        }
        head.extend_from_slice(&chunk[..read]);

        let mut headers = [EMPTY_HEADER; HEADERS];
        let mut parsed = httparse::Request::new(&mut headers);
        let refused = match parsed.parse(&head) {
            Ok(Status::Complete(length)) if length <= HEAD => {
                return Ok(stated(&parsed).map(|request| (request, head[length..].to_vec())));
            }
            Ok(Status::Partial) if head.len() <= HEAD => continue,
            Ok(_) | Err(Error::TooManyHeaders) => Response::text(
                "431 Request Header Fields Too Large",
                "the request's head is too large",
            ),
            Err(_) => no_request(),
        };

        return Ok(Err(refused));
    }
}

/// `parsed` as the request it states, or the refusal of one whose method, target or headers spell none.
fn stated(
    parsed: &httparse::Request<'_, '_>,
) -> Result<tungstenite::handshake::server::Request, Response> {
    let version = match parsed.version {
        Some(1) => Version::HTTP_11,
        _ => Version::HTTP_10,
    };
    let mut request = tungstenite::handshake::server::Request::builder()
        .method(parsed.method.unwrap_or_default())
        .uri(parsed.path.unwrap_or_default())
        .version(version);
    for header in parsed.headers.iter() {
        request = request.header(header.name, header.value);
    }

    request.body(()).map_err(|_| no_request())
}

/// The response refusing what is no HTTP request.
fn no_request() -> Response {
    Response::text("400 Bad Request", "the request is no HTTP request")
}

/// The header `name` of `request`, where it states one in visible ASCII.
fn header<'r>(request: &'r tungstenite::handshake::server::Request, name: &str) -> Option<&'r str> {
    request.headers().get(name)?.to_str().ok()
}

/// What answers `request`, served on `port`.
fn replied<'r, 'a>(
    request: &tungstenite::handshake::server::Request,
    site: &'r Site<'a>,
    port: u16,
) -> Answer<'r, 'a> {
    if !header(request, "host").is_some_and(|host| own(host, port)) {
        return Response::text(
            "421 Misdirected Request",
            "this server answers 127.0.0.1 and localhost at its own port alone",
        )
        .into();
    }

    let Some(path) = decoded(request.uri().path()) else {
        return Response::text("400 Bad Request", "the path is not percent-encoded UTF-8").into();
    };
    let upgrade =
        header(request, "upgrade").is_some_and(|upgrade| upgrade.eq_ignore_ascii_case("websocket"));

    match (request.method().as_str(), site) {
        ("GET", Site::Page(served)) => file(served, &path).into(),
        // The root is the run, and its socket; the page in hand stands beside them, by its own name for its document and its files' page paths.
        ("GET", Site::Run(run)) if path == "/" && upgrade => socket(request, run, port),
        ("GET", Site::Run(run)) if path == "/" => Response::file(INDEX_HTML, &run.runner).into(),
        ("GET", Site::Run(run)) => match run.current() {
            Some(page) => file(page, &path),
            None => Response::text("404 Not Found", "the run is complete"),
        }
        .into(),
        (_, Site::Page(_)) => refused("GET", "a page is read with GET alone").into(),
        (_, Site::Run(_)) => refused(
            "GET",
            "a run is read with GET, and driven over the socket its runner opens at /",
        )
        .into(),
    }
}

/// Whether `authority` names this server: `127.0.0.1` or `localhost` at `port`.
fn own(authority: &str, port: u16) -> bool {
    authority == format!("127.0.0.1:{port}") || authority == format!("localhost:{port}")
}

/// The socket of `run` the handshake `request` asks for: refused where it states an `Origin` other than this server's, where it is no handshake WebSocket's version 13 takes, and where another socket drives the run.
fn socket<'r, 'a>(
    request: &tungstenite::handshake::server::Request,
    run: &'r Run<'a>,
    port: u16,
) -> Answer<'r, 'a> {
    let foreign = header(request, "origin").is_some_and(|origin| {
        !origin
            .strip_prefix("http://")
            .is_some_and(|authority| own(authority, port))
    });
    if foreign {
        return Response::text(
            "403 Forbidden",
            "a run's socket is opened by the runner it serves alone",
        )
        .into();
    }
    let switch = match create_response(request) {
        Ok(switch) => switch,
        Err(error) => {
            return Response::text(
                "400 Bad Request",
                &format!("the handshake is refused: {error}"),
            )
            .into();
        }
    };

    match run.held() {
        Some(held) => Answer::Socket { switch, held },
        None => Response::text("409 Conflict", "the run is driven by another page").into(),
    }
}

/// The response refusing a method, naming the ones `allow` takes.
fn refused(allow: &str, why: &str) -> Response {
    let mut response = Response::text("405 Method Not Allowed", why);
    response.headers.push(("Allow", allow.to_string()));

    response
}

/// The file of `served` at `path`: `index.html`, the page's own name for its document, for `/`, and otherwise the file at the page path the rest of `path` spells.
fn file(served: &Served, path: &str) -> Response {
    let file = match path {
        "/" => INDEX_HTML,
        path => match path.strip_prefix('/') {
            Some(within) if !within.is_empty() => within,
            _ => return Response::text("404 Not Found", "the page holds no file there"),
        },
    };

    match served.files.get(file) {
        Some(bytes) => Response::file(file, bytes),
        None => Response::text("404 Not Found", "the page holds no file there"),
    }
}

/// `path` percent-decoded, where what it decodes to is UTF-8: the page path a URL the page wrote names.
fn decoded(path: &str) -> Option<String> {
    let bytes = path.as_bytes();
    let mut decoded = Vec::with_capacity(bytes.len());
    let mut i = 0;

    while i < bytes.len() {
        if bytes[i] == b'%' {
            let pair = bytes.get(i + 1..i + 3)?;
            // Two hex digits exactly: `from_str_radix` would take a sign in their place.
            if !pair.iter().all(u8::is_ascii_hexdigit) {
                return None;
            }
            decoded.push(u8::from_str_radix(std::str::from_utf8(pair).ok()?, 16).ok()?);
            i += 3;
        } else {
            decoded.push(bytes[i]);
            i += 1;
        }
    }

    String::from_utf8(decoded).ok()
}
