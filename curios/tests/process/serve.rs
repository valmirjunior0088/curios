//! `run --target browser` and `test --target browser` end to end: the compiler started on a port of loopback's own, the port read off the line that says its address, and its page or its run asked for over loopback as a browser asks — the runner's part played here with canned outcomes over the run's socket, since no engine runs a page in this suite, which the page suite under Node does.

use {
    curios::CABINET,
    curios_browser::{Reply, Step},
    curios_common::{digest, test_support::*},
    std::{
        fs,
        io::{BufRead, BufReader, Read, Write},
        net::{Ipv4Addr, TcpStream},
        path::Path,
        process::{Child, Command, Stdio},
        sync::mpsc,
        thread::{self, JoinHandle},
    },
    tungstenite::{Message, WebSocket, stream::MaybeTlsStream},
};

const GATEWAY: &[u8] = b"export const double = (n) => n * 2n;\n";

/// A package `clock` whose program prints what its one row's gateway answers, so its page holds the gateway beside the three files of its own.
fn package(root: &Path) {
    fs::create_dir_all(root.join("web")).expect("the test's directory is made");
    fs::write(root.join("web/double.js"), GATEWAY).expect("the test's file is written");
    fs::write(
        root.join("curios.toml"),
        format!(
            "compiler = \"{compiler}\"\nname = \"clock\"\n\n[foreign.page.browser]\npath = \"web/double.js\"\nhash = \"f1:{}\"\n\n[foreign.page.answers]\ndouble = \"double\"\n",
            digest(GATEWAY), compiler = env!("CARGO_PKG_VERSION")),
    )
    .expect("the test's file is written");
    fs::write(root.join("lib.crs"), "pub foreign double(Nat) -> Nat;\n")
        .expect("the test's file is written");
    fs::write(
        root.join("exe.crs"),
        "def main() -> /std/Io({}) => let doubled = /clock/double(3)!;\n/std/print(/std/Nat/to_str(doubled));\nmain()\n",
    )
    .expect("the test's file is written");
}

/// The port the line that says the address served names, where `line` is one.
fn port_of(line: &str) -> Option<u16> {
    let (_, after) = line.split_once("http://127.0.0.1:")?;

    after.split('/').next()?.parse().ok()
}

/// A served command's process, stopped and reaped when its handle goes, however the test holding it ends: a command that serves until stopped outlives a test that panics before stopping it, since a `Child` dropped leaves its process running.
struct Served {
    child: Child,
}

impl Drop for Served {
    fn drop(&mut self) {
        // A command already stopped or ended, as `Serving::stopped` and `Serving::ended` leave it, answers both without effect.
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The compiler started in `root` on `arguments` and `--port 0`, serving on a port of loopback's own: the port read off the line that says its address, and both of its streams drained to their ends on threads of their own, so a line it writes while serving never blocks it.
struct Serving {
    served: Served,
    port: u16,
    stdout: JoinHandle<Vec<u8>>,
    stderr: JoinHandle<Vec<u8>>,
}

impl Serving {
    fn start(root: &Path, arguments: &[&str]) -> Self {
        Self::writing_to(Stdio::piped(), root, arguments)
    }

    /// [`Serving::start`], its standard output at `stdout`: nothing is read back of one that is no pipe opened here.
    fn writing_to(stdout: Stdio, root: &Path, arguments: &[&str]) -> Self {
        let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
            .env_remove(CABINET)
            .current_dir(root)
            .args(arguments)
            .args(["--port", "0"])
            .stdout(stdout)
            .stderr(Stdio::piped())
            .spawn()
            .expect("the command starts");
        let out = child.stdout.take();
        let err = child.stderr.take().expect("the command's stream is piped");
        let stdout = thread::spawn(move || {
            let mut bytes = Vec::new();
            if let Some(out) = out {
                BufReader::new(out)
                    .read_to_end(&mut bytes)
                    .expect("the stream is read");
            }

            bytes
        });
        let (announced, port) = mpsc::channel();
        let stderr = thread::spawn(move || {
            let mut reader = BufReader::new(err);
            let mut bytes = Vec::new();
            let mut line = String::new();

            while reader.read_line(&mut line).expect("the stream is read") > 0 {
                bytes.extend_from_slice(line.as_bytes());
                if let Some(port) = port_of(&line) {
                    let _ = announced.send(port);
                }
                line.clear();
            }

            bytes
        });
        let port = port.recv().expect("the command prints where it serves");

        Self {
            served: Served { child },
            port,
            stdout,
            stderr,
        }
    }

    /// What the server answers `request`, written as a client writes it, as its status line, its headers and its body.
    fn asked(&self, request: &[u8]) -> (String, Vec<String>, Vec<u8>) {
        let mut stream = TcpStream::connect((Ipv4Addr::LOCALHOST, self.port))
            .expect("the server accepts a connection");
        stream.write_all(request).expect("the stream is written");

        let mut reply = Vec::new();
        stream.read_to_end(&mut reply).expect("the stream is read");

        let split = reply
            .windows(4)
            .position(|window| window == b"\r\n\r\n")
            .expect("a reply's head ends in a blank line");
        let head = String::from_utf8(reply[..split].to_vec()).expect("the text is UTF-8");
        let mut lines = head.split("\r\n").map(str::to_string);

        (
            lines.next().expect("the reply has a status line"),
            lines.collect(),
            reply[split + 4..].to_vec(),
        )
    }

    fn get(&self, path: &str) -> (String, Vec<String>, Vec<u8>) {
        self.asked(
            format!(
                "GET {path} HTTP/1.1\r\nHost: 127.0.0.1:{}\r\n\r\n",
                self.port
            )
            .as_bytes(),
        )
    }

    /// `POST path` with `body`, under `content_type` where one is given.
    fn post(
        &self,
        path: &str,
        content_type: Option<&str>,
        body: &[u8],
    ) -> (String, Vec<String>, Vec<u8>) {
        let typed = content_type.map_or(String::new(), |content_type| {
            format!("Content-Type: {content_type}\r\n")
        });
        let mut request = format!(
            "POST {path} HTTP/1.1\r\nHost: 127.0.0.1:{}\r\n{typed}Content-Length: {}\r\n\r\n",
            self.port,
            body.len()
        )
        .into_bytes();
        request.extend_from_slice(body);

        self.asked(&request)
    }

    /// The run's socket, opened as a runner opens it.
    fn socket(&self) -> WebSocket<MaybeTlsStream<TcpStream>> {
        tungstenite::connect(format!("ws://127.0.0.1:{}/", self.port))
            .expect("the run's socket opens")
            .0
    }

    /// Stop a command that serves until stopped, and take what it wrote.
    fn stopped(mut self) -> (Vec<u8>, Vec<u8>) {
        self.served.child.kill().expect("the command is stopped");
        self.served.child.wait().expect("the command is waited on");

        (
            self.stdout
                .join()
                .expect("the reading thread ends without a panic"),
            self.stderr
                .join()
                .expect("the reading thread ends without a panic"),
        )
    }

    /// Wait for a command that serves until its run is complete, and take its exit code and what it wrote.
    fn ended(mut self) -> (Option<i32>, Vec<u8>, Vec<u8>) {
        let status = self.served.child.wait().expect("the command is waited on");

        (
            status.code(),
            self.stdout
                .join()
                .expect("the reading thread ends without a panic"),
            self.stderr
                .join()
                .expect("the reading thread ends without a panic"),
        )
    }
}

/// A test that panics before it stops what it serves leaves nothing serving: the command is stopped as its handle goes, so its port refuses a connection once the test has ended.
#[test]
fn a_test_that_panics_leaves_nothing_serving() {
    let root = Temporary::new("cli-serve", "panicked");
    package(&root);
    let (told, port) = mpsc::channel();
    let ended = thread::spawn(move || {
        let serving = Serving::start(&root, &["run", "--target", "browser"]);
        told.send(serving.port).unwrap();
        panic!("the test fails while it serves");
    })
    .join();
    let port = port
        .recv()
        .expect("the command served before the test failed");

    assert!(ended.is_err());
    assert!(TcpStream::connect((Ipv4Addr::LOCALHOST, port)).is_err());
}

/// `run --target browser` serves the page at the root — `/` and `/index.html` one resource, its program and its gateway at their page paths — answers `GET` alone, and serves until it is stopped.
#[test]
fn run_serves_the_page_at_the_root_until_stopped() {
    let root = Temporary::new("cli-serve", "run");
    package(&root);
    let serving = Serving::start(&root, &["run", "--target", "browser"]);
    let port = serving.port;

    let (status, headers, index) = serving.get("/");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert!(
        headers.contains(&"Content-Type: text/html; charset=utf-8".to_string()),
        "{headers:?}"
    );
    assert!(index.starts_with(b"<!doctype html>"));
    assert_eq!(serving.get("/index.html").2, index);
    let (status, headers, program) = serving.get("/index.wasm");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert!(
        headers.contains(&"Content-Type: application/wasm".to_string()),
        "{headers:?}"
    );
    assert!(program.starts_with(b"\0asm"));
    let (status, _, gateway) = serving.get("/web/double.js");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert_eq!(gateway, GATEWAY);
    assert_eq!(serving.get("/clock/").0, "HTTP/1.1 404 Not Found");
    let (status, headers, _) = serving.post("/", Some("application/json"), b"{}");
    assert_eq!(status, "HTTP/1.1 405 Method Not Allowed");
    assert!(headers.contains(&"Allow: GET".to_string()), "{headers:?}");

    let (stdout, stderr) = serving.stopped();
    let stderr = String::from_utf8_lossy(&stderr);
    assert!(stdout.is_empty(), "{stdout:?}");
    assert!(
        stderr.contains(&format!("Serving `clock`: http://127.0.0.1:{port}/\n")),
        "{stderr}"
    );
}

/// A package `app` with a library of three outcomes, an executable `app` with a test of its own, and an executable `quiet` with none.
fn tested(root: &Path) {
    fs::create_dir_all(root).expect("the test's directory is made");
    fs::write(
        root.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[executables]\napp = {}\nquiet = {}\n"
        ),
    )
    .expect("the test's file is written");
    fs::write(
        root.join("lib.crs"),
        "use /std/{Test}\n\ntest holds =>\n    Test/assert(\"it holds\", true);\n\ntest fails =>\n    Test/equal(1, 2);\n\ntest exits =>\n    let _ = /std/Proc/exit(@{}, 7)!; Test/assert(\"it holds\", true);\n",
    )
    .expect("the test's file is written");
    fs::write(
        root.join("app.crs"),
        "use /std/{Test}\n\ntest own =>\n    Test/assert(\"it holds\", true);\n\n/std/print(\"ran\\n\")\n",
    )
    .expect("the test's file is written");
    fs::write(root.join("quiet.crs"), "/std/print(\"quiet\\n\")\n")
        .expect("the test's file is written");
}

/// An outcome as a runner sends one over the run's socket: the records its test reported, each in base64, given encoded as the JSON list or `null` they are sent as, and the rest as the harness resolves it.
fn posted(exit_code: &str, trap: &str, records: &str) -> Message {
    Message::text(format!(
        "{{\"outcome\":{{\"exitCode\":{exit_code},\"trap\":{trap},\"records\":{records}}}}}"
    ))
}

/// The message a runner sends for a write its page's test made on `stream`, `bytes` in base64.
fn wrote(stream: &str, bytes: &str) -> Message {
    Message::text(format!(
        "{{\"wrote\":{{\"stream\":\"{stream}\",\"bytes\":\"{bytes}\"}}}}"
    ))
}

/// `text` with each time a line states, at its end or before the place a test's ending names, replaced by `_`: what a step took is the one part of a report no two runs agree on.
fn untimed(text: &str) -> String {
    text.split_inclusive('\n')
        .map(|line| {
            let body = line.strip_suffix('\n').unwrap_or(line);
            let masked = body
                .split(' ')
                .map(|word| {
                    let (bare, after) = word
                        .strip_suffix(';')
                        .map_or((word, ""), |bare| (bare, ";"));
                    match bare
                        .strip_suffix('s')
                        .is_some_and(|seconds| seconds.parse::<f64>().is_ok())
                    {
                        true => format!("_{after}"),
                        false => word.to_string(),
                    }
                })
                .collect::<Vec<_>>()
                .join(" ");

            format!("{masked}{}", &line[body.len()..])
        })
        .collect()
}

/// What `report` holds from the line the address is said on.
fn served(report: &str) -> &str {
    &report[report.find("Serving ").expect("the address is said")..]
}

/// The next reply `socket` is sent: what the command wrote, and the next step.
fn reply(socket: &mut WebSocket<MaybeTlsStream<TcpStream>>) -> (String, Option<Step>) {
    let Message::Text(text) = socket.read().expect("a reply") else {
        panic!("a reply is a text message");
    };
    let reply = Reply::parse(text.as_bytes()).expect("a reply");

    (
        String::from_utf8(reply.decoded().expect("base64")).expect("the text is UTF-8"),
        reply.next,
    )
}

/// The step `subject`/`test`.
fn step(subject: usize, test: usize) -> Option<Step> {
    Some(Step { subject, test })
}

/// Each needle's first occurrence sits after the previous one's.
fn in_order(haystack: &str, needles: &[&str]) {
    let mut from = 0;
    for needle in needles {
        match haystack[from..].find(needle) {
            Some(at) => from += at + needle.len(),
            None => panic!("missing {needle:?} (after byte {from}) in:\n{haystack}"),
        }
    }
}

/// `test --target browser` builds every subject, serves the runner at the root and the first subject's page beside it, drives the run over the socket the runner opens there — sending each step in plan order and taking each outcome as its step's — switches the page with a subject's last outcome, writes each test as native writes one, and sends the runner what the terminal showed, and exits as `test` exits once the last step is taken.
#[test]
fn test_serves_the_run_at_the_root_and_ends_with_the_tally_once_every_step_is_taken() {
    let root = Temporary::new("cli-serve", "test");
    tested(&root);
    let serving = Serving::start(&root, &["test", "--target", "browser"]);
    let port = serving.port;

    let (status, headers, runner) = serving.get("/");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert!(
        headers.contains(&"Content-Type: text/html; charset=utf-8".to_string()),
        "{headers:?}"
    );
    let (status, _, page) = serving.get("/index.html");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert!(page.starts_with(b"<!doctype html>") && page != runner);
    let (status, _, library) = serving.get("/index.wasm");
    assert_eq!(status, "HTTP/1.1 200 OK");

    // What each page's runner sends of its test: the records it reported, each in base64 — none for a test that held, and for the failing one the one record `/std/Test` spells of `Test/equal(1, 2)`, none for an exit, which reports nothing — and, for the executable's, the base64 of a `drawn\n` it wrote on its standard output, ahead of the outcome.
    let held = vec![posted("0", "null", "[]")];
    let failed = vec![posted(
        "0",
        "null",
        "[\"RmFpbHVyZSB7IHN0ZXBzID0gW10sIHN0YXRlbWVudCA9ICJub3QgZXF1YWwiLCBmYWN0cyA9IFsoIm9idGFpbmVkIiwgIjEiKSwgKCJleHBlY3RlZCIsICIyIildIH0=\"]",
    )];
    let exited = vec![posted("7", "null", "null")];
    let own = vec![wrote("stdout", "ZHJhd24K"), posted("0", "null", "[]")];

    let mut socket = serving.socket();
    let (mut shown, first) = reply(&mut socket);
    assert_eq!(first, step(0, 0));
    // The run so far, sent whole as the socket opens: every subject's build, the tally of the one that schedules nothing, and the address.
    in_order(
        &shown,
        &[
            "Emitted `/app` · tests in ",
            "Emitted `app` · tests in ",
            "Checking `quiet` · tests\n",
            "Tested `quiet` · tests: 0 passed, 0 failed\n",
        ],
    );
    // The step handed over is the test in hand, begun: the one whose ending is yet to be said while its page runs.
    assert!(
        shown.ends_with(&format!(
            "Serving http://127.0.0.1:{port}/\nTesting `/app/holds`\n"
        )),
        "{shown}"
    );
    for (sent, next) in [
        (held, step(0, 1)),
        (failed, step(0, 2)),
        (exited, step(1, 0)),
    ] {
        // A write is told and answered with nothing; the outcome that follows it is answered with what the command wrote since.
        for message in sent {
            socket.send(message).unwrap();
        }
        let (written, after) = reply(&mut socket);
        shown.push_str(&written);
        assert_eq!(after, next);
    }
    // The library's last outcome switched the page in hand to the executable's.
    let (status, _, executable) = serving.get("/index.wasm");
    assert_eq!(status, "HTTP/1.1 200 OK");
    assert_ne!(executable, library);
    for message in own {
        socket.send(message).unwrap();
    }
    let (written, after) = reply(&mut socket);
    shown.push_str(&written);
    assert_eq!(after, None);
    // Past the address, each served subject's tests, a line as each begins and as it ends, what a test wrote between the two, each line of it behind the test's path.
    let run = |drawn: &str| {
        format!(
            concat!(
                "Serving http://127.0.0.1:{port}/\n",
                "Testing `/app/holds`\n",
                "Tested `/app/holds`: passed in _\n",
                "Testing `/app/fails`\n",
                "Tested `/app/fails`: failed in _; lib.crs:6:6\n",
                "  not equal\n",
                "    obtained: `1`\n",
                "    expected: `2`\n",
                "Testing `/app/exits`\n",
                "Tested `/app/exits`: exited 7 in _; lib.crs:9:6\n",
                "Tested `/app` · tests: 1 passed, 1 failed, 1 exited in _\n",
                "Testing `/own`\n",
                "{drawn}",
                "Tested `/own`: passed in _\n",
                "Tested `app` · tests: 1 passed, 0 failed in _\n",
                "\n",
                "lib.crs:6:6\n",
                "lib.crs:9:6\n",
                "\n",
                "2 passed, 1 failed, 1 exited; _\n",
            ),
            port = port,
            drawn = drawn,
        )
    };
    assert_eq!(untimed(served(&shown)), run("`/own`> drawn\n"));

    let (code, stdout, stderr) = serving.ended();
    assert_eq!(code, Some(1));
    // The terminal showed what the runner was sent, each stream its own: what a page's test wrote on its standard output is relayed on the command's.
    assert_eq!(String::from_utf8_lossy(&stdout), "`/own`> drawn\n");
    let stderr = String::from_utf8_lossy(&stderr);
    assert_eq!(untimed(served(&stderr)), run(""));
    assert_eq!(
        stderr,
        shown.replace("`/own`> drawn\n", ""),
        "the runner is sent the run from its first line"
    );
}

/// A run every test of which passes exits 0, and a subject with nothing selected is built and never served, closed by its tally as it is built — on the terminal, and in what the runner is sent as its socket opens.
#[test]
fn test_exits_zero_once_every_selected_test_has_passed() {
    let root = Temporary::new("cli-serve", "test-green");
    tested(&root);
    let serving = Serving::start(&root, &["test", "--target", "browser", "--filter", "/own"]);
    let port = serving.port;

    let mut socket = serving.socket();
    let (opening, first) = reply(&mut socket);
    assert_eq!(first, step(0, 0));
    in_order(
        &opening,
        &[
            "Checked `/app` · tests in ",
            "Tested `/app` · tests: 0 passed, 0 failed, 3 skipped\n",
            "Emitted `app` · tests in ",
            "Checking `quiet` · tests\n",
            "Tested `quiet` · tests: 0 passed, 0 failed\n",
        ],
    );
    assert!(
        opening.ends_with(&format!(
            "Serving http://127.0.0.1:{port}/\nTesting `/own`\n"
        )),
        "{opening}"
    );
    socket.send(posted("0", "null", "[]")).unwrap();
    let (closing, after) = reply(&mut socket);
    assert_eq!(after, None);
    assert_eq!(
        untimed(&closing),
        concat!(
            "Tested `/own`: passed in _\n",
            "Tested `app` · tests: 1 passed, 0 failed in _\n",
            "1 passed, 0 failed, 3 skipped; _\n",
        )
    );

    let (code, stdout, stderr) = serving.ended();
    assert_eq!(code, Some(0), "{}", String::from_utf8_lossy(&stderr));
    assert!(stdout.is_empty(), "{stdout:?}");
    assert_eq!(
        String::from_utf8_lossy(&stderr),
        format!("{opening}{closing}")
    );
}

/// A run whose standard output nobody reads any more ends at the first write a page's test makes there, with 141 and nothing said, as a query's answer does. The control is a test that writes nothing, whose run ends as any other.
#[test]
fn a_run_whose_output_nobody_reads_ends_with_141_at_a_test_s_first_write() {
    for (writes, ends) in [(true, 141), (false, 0)] {
        let root = Temporary::new("cli-serve", &format!("test-unread-{ends}"));
        tested(&root);
        let (reader, unread) = std::io::pipe().expect("a pipe opens");
        drop(reader);
        let serving = Serving::writing_to(
            unread.into(),
            &root,
            &["test", "--target", "browser", "--filter", "/own"],
        );

        let mut socket = serving.socket();
        let (_, first) = reply(&mut socket);
        assert_eq!(first, step(0, 0));
        if writes {
            socket.send(wrote("stdout", "ZHJhd24K")).unwrap();
        } else {
            socket.send(posted("0", "null", "[]")).unwrap();
            assert_eq!(reply(&mut socket).1, None);
        }

        let (code, _, stderr) = serving.ended();
        let stderr = String::from_utf8_lossy(&stderr);
        assert_eq!(code, Some(ends), "{stderr}");
        assert_eq!(stderr.ends_with("Testing `/own`\n"), writes, "{stderr}");
    }
}

/// `--port` beside the native target is refused, as `run` refuses it.
#[test]
fn a_port_beside_the_native_target_is_refused() {
    let root = Temporary::new("cli-serve", "port-native");
    tested(&root);

    let output = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&root)
        .args(["test", "--port", "1"])
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&output.stderr).contains(
            "surplus flag\n│  `--port` is where a page is served\n│  `--target native` runs the tests here\n│  write `--target browser` to serve their pages\n└─ [error] --port"
        ),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
