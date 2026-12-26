//! A server compiled to an executable and met over loopback by peers that connect and wait, in a process allowed few descriptors: what a scripted host cannot say, whose connections cost it nothing.

use {
    curios::CABINET,
    curios_common::{fill, test_support::*},
    std::{
        fs,
        io::Read,
        net::{Ipv4Addr, TcpListener, TcpStream},
        path::Path,
        process::{Child, Command, Stdio},
        thread,
        time::{Duration, Instant},
    },
};

/// A server that holds as many connections at once as it is given arguments. Its handler holds a file open for as long as its peer stays, so a connection costs two descriptors, and says `open` once it has the file, or else what kept it from it.
const SERVER: &str = r#"
use /std/{Str, List, Show, File, Path, Proc, Io}
use /std/Io/{Try}
use /std/tcp/{Listener, Socket, Port}

let handler(c: Socket) -> Io({}) =>
    let held =
        Try/run(
            Try/scope((s) =>
                let _ = File/open(s, Path/of_str("kept"), File/Mode/read())!;
                let () = Io/write(c, Str/to_bytes("open"))!;
                let _ = Io/read(c, 1)!;
                Try/pure(())))!;
    match held
    | success(()) => Io/pure(())
    | failure(why) =>
        let _ = Try/run(Io/write(c, Str/to_bytes(Show/show(why))))!;
        Io/pure(())
    end;

let main() -> Io({}) =>
    let arguments = Proc/args()!;
    match List/length(arguments)
    | 0 => /std/print("no connection to hold")
    | n + 1 =>
        let why = Listener/serve("127.0.0.1", Port/of_nat(${port}), n + 1, handler)!;
        /std/print(Show/show(why))
    end;
main()
"#;

/// How long anything here is waited for before the test gives up on it.
const PATIENCE: Duration = Duration::from_secs(20);

/// The server's process, ended with the test that started it.
struct Running(Child);

impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// The server in `root`, holding `stated` connections at once and allowed 64 descriptors.
fn started(root: &Path, stated: usize) -> Running {
    let child = Command::new("sh")
        .current_dir(root)
        .args(["-c", r#"ulimit -n 64; exec ./server "$@""#, "sh"])
        .args(vec!["one"; stated])
        .stdout(Stdio::null())
        .spawn();

    Running(child.expect("the server starts"))
}

/// A peer that connects, says nothing and hears what it is told.
struct Peer {
    stream: TcpStream,
    heard: String,
}

impl Peer {
    /// `count` peers of the server at `port`, waited for until it listens.
    fn met(port: u16, count: usize) -> Vec<Self> {
        let asked = Instant::now();
        let connected = || loop {
            match TcpStream::connect((Ipv4Addr::LOCALHOST, port)) {
                Ok(stream) => return stream,
                Err(error) if asked.elapsed() > PATIENCE => panic!("no server listens: {error}"),
                Err(_) => thread::sleep(Duration::from_millis(20)),
            }
        };

        (0..count)
            .map(|_| {
                let stream = connected();
                stream
                    .set_nonblocking(true)
                    .expect("a peer never waits on a read");

                Self {
                    stream,
                    heard: String::new(),
                }
            })
            .collect()
    }

    /// Whether its connection is held by a handler that has its file, having heard whatever has come.
    fn held(&mut self) -> bool {
        let mut buffer = [0; 64];
        while let Ok(read @ 1..) = self.stream.read(&mut buffer) {
            self.heard
                .push_str(&String::from_utf8_lossy(&buffer[..read]));
        }

        self.heard == "open"
    }
}

/// How many of `peers` are held.
fn held(peers: &mut [Peer]) -> usize {
    peers
        .iter_mut()
        .map(Peer::held)
        .filter(|held| *held)
        .count()
}

/// Whether `peers` come to be, in time, as `wanted` says of how many are held.
fn settled(peers: &mut [Peer], wanted: impl Fn(usize) -> bool) -> bool {
    settled_within(PATIENCE, peers, wanted)
}

/// [`settled`], waited for no longer than `patience`.
fn settled_within(patience: Duration, peers: &mut [Peer], wanted: impl Fn(usize) -> bool) -> bool {
    let asked = Instant::now();
    while asked.elapsed() < patience {
        if wanted(held(peers)) {
            return true;
        }
        thread::sleep(Duration::from_millis(20));
    }

    false
}

/// A server allowed 64 descriptors and met by 60 peers that wait holds the 20 it states and tells no handler the process is out of descriptors: a peer that leaves gives its place to another, and one that comes once all have left is held. Stating 100, more than the process can hold, it fills up short of it and serves on all the same.
#[test]
fn a_server_met_by_more_peers_than_it_can_hold_serves_on() {
    let root = Temporary::new("cli-peers", "held");
    fs::create_dir_all(&root).expect("the test's directory is made");
    let port = TcpListener::bind((Ipv4Addr::LOCALHOST, 0))
        .and_then(|listener| listener.local_addr())
        .expect("a port nothing listens on")
        .port();
    fs::write(root.join("kept"), "").expect("the file every handler opens");
    fs::write(root.join("server.crs"), fill!(SERVER, port)).expect("the server's source");
    let compiled = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&root)
        .args(["compile", "server.crs", "--output", "server"])
        .output()
        .expect("the compiler runs");
    assert!(compiled.status.success(), "{compiled:?}");

    let server = started(&root, 20);
    let mut peers = Peer::met(port, 60);
    assert!(settled(&mut peers, |held| held == 20));
    thread::sleep(Duration::from_millis(300));
    assert_eq!(held(&mut peers), 20, "no more than it states");
    assert!(
        peers
            .iter()
            .all(|peer| ["", "open"].contains(&peer.heard.as_str())),
        "no handler is told of descriptors"
    );
    let leaving = peers.iter().position(|peer| peer.heard == "open");
    drop(peers.remove(leaving.expect("20 are held")));
    assert!(settled(&mut peers, |held| held == 20), "another is let in");
    drop(peers);
    assert!(settled(&mut Peer::met(port, 1), |held| held == 1));
    drop(server);

    let _server = started(&root, 100);
    let mut peers = Peer::met(port, 60);
    assert!(settled(&mut peers, |held| held > 20));
    thread::sleep(Duration::from_millis(300));
    assert!(held(&mut peers) < 60, "the process holds fewer than come");
    drop(peers);
    // One that comes while the others are still being let go of may be told there is no descriptor for its file, and comes again.
    let asked = Instant::now();
    let late = || {
        settled_within(Duration::from_secs(1), &mut Peer::met(port, 1), |held| {
            held == 1
        })
    };
    while !late() {
        assert!(asked.elapsed() < PATIENCE, "the server serves on");
    }
}
