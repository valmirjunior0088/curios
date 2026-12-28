//! The native CLI selects a target before forwarding opaque arguments through the runtime.

use {
    curios::CABINET,
    curios_common::test_support::*,
    curios_native::test_support::*,
    std::{
        env,
        ffi::OsStr,
        fs,
        io::{BufRead, BufReader, Read, Write},
        os::unix::{self, ffi::OsStrExt},
        path::Path,
        process::{Child, Command, ExitStatus, Stdio},
        sync::mpsc,
        thread,
        time::{Duration, Instant},
    },
};

const ECHO: &str = r#"
use /std/{List, Str, Nat, Bytes}
def render(b: Bytes) -> Str => match Str/try_of_bytes(b)
    | success(s) => s
    | failure(_) => Str/concat("bytes:", Nat/to_str(Bytes/to_nat(b)))
    end;
def entry() -> /std/Io({}) =>
    let args = /std/Proc/args()!;
    /std/print(Str/join(List/map(args, render), "|"));
entry()
"#;

fn package(root: &Path) {
    fs::create_dir_all(root).expect("the test's directory is made");
    fs::write(
        root.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"echo\"\ndefault = \"chosen\"\n[executables]\nchosen = {}\nother = {}\n"
        ),
    )
    .expect("the test's file is written");
    fs::write(root.join("chosen.crs"), ECHO).expect("the test's file is written");
    fs::write(root.join("other.crs"), "/std/print(\"wrong executable\")")
        .expect("the test's file is written");
}

#[test]
fn another_compiler_version_refuses_a_previously_cached_executable() {
    let root = Temporary::new("run", "compiler-version");
    package(&root);
    let run = || {
        Command::new(env!("CARGO_BIN_EXE_curios"))
            .env_remove(CABINET)
            .current_dir(&root)
            .arg("run")
            .output()
            .unwrap()
    };
    let first = run();
    assert!(first.status.success(), "{first:?}");
    let manifest = root.join("curios.toml");
    let major = env!("CARGO_PKG_VERSION")
        .split('.')
        .next()
        .unwrap()
        .parse::<u64>()
        .unwrap()
        + 1;
    let required = format!("{major}.0.0");
    let source = fs::read_to_string(&manifest).unwrap().replace(
        concat!("compiler = \"", env!("CARGO_PKG_VERSION"), "\""),
        &format!("compiler = \"{required}\""),
    );
    fs::write(&manifest, source).unwrap();
    let refused = run();
    assert!(!refused.status.success(), "{refused:?}");
    let error = String::from_utf8_lossy(&refused.stderr);
    assert!(
        error.contains(&format!("`echo` requires Curios `{required}`\n")),
        "{error}"
    );
    assert!(error.contains(env!("CARGO_PKG_VERSION")), "{error}");
    assert!(error.contains("curios.toml"), "{error}");
}

#[test]
fn the_default_and_explicit_programs_receive_their_own_options() {
    let root = Temporary::new("run", "arguments");
    package(&root);
    for (words, expected) in [
        (vec!["run", "--", "mock"], "mock"),
        (
            vec![
                "run",
                "chosen",
                "--help",
                "--budget",
                "0",
                "--manifest",
                "absent",
            ],
            "--help|--budget|0|--manifest|absent",
        ),
        (vec!["run", "chosen.crs", "--", "--version"], "--version"),
        (vec!["run", "--", "--", "mock"], "--|mock"),
    ] {
        let output = Command::new(env!("CARGO_BIN_EXE_curios"))
            .env_remove(CABINET)
            .current_dir(&root)
            .args(words)
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        assert_eq!(output.stdout, expected.as_bytes());
    }
}

#[test]
fn a_program_on_standard_input_receives_its_trailing_arguments() {
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(["run", "-", "--", "mock", "--help"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(ECHO.as_bytes())
        .unwrap();
    let output = child.wait_with_output().unwrap();
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"mock|--help");
}

#[cfg(unix)]
#[test]
fn a_non_utf8_argument_reaches_the_default_program_as_bytes() {
    use std::{ffi::OsString, os::unix::ffi::OsStringExt};

    let root = Temporary::new("run", "bytes");
    package(&root);
    let output = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&root)
        .args(["run", "--"])
        .arg(OsString::from_vec(vec![0xff]))
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"bytes:255");
}

/// A package of one executable, `main`, whose source is `program`.
fn single(root: &Path, program: &str) {
    fs::create_dir_all(root).expect("the test's directory is made");
    fs::write(
        root.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"streams\"\ndefault = \"main\"\n[executables]\nmain = {}\n"
        ),
    )
    .expect("the test's file is written");
    fs::write(root.join("main.crs"), program).expect("the test's file is written");
}

const FINISHED: &str = r#"
use /std/{Str, Io, Proc}
def entry() -> Io({}) =>
    let _ = Io/Try/run(Io/write(Proc/stdout, Str/to_bytes("before\n")))!;
    let _ = Io/Try/run(Io/finish(Proc/stdout))!;
    let input = Io/Reader/new(Proc/stdin)!;
    let _ = Io/Try/run(Io/Reader/rest(input))!;
    Io/pure(());
entry()
"#;

// Finishing standard output lets the stream go while the program still runs: its reader reads the end before the program's own input has ended, which the program waits for. The read runs on a thread and is waited for with a bound, so a close that held the stream on fails rather than hangs.
#[test]
fn finishing_standard_output_gives_its_reader_the_end_while_the_program_runs() {
    let root = Temporary::new("run", "finished-output");
    single(&root, FINISHED);
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&root)
        .arg("run")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdout = child.stdout.take().unwrap();
    let (sent, read) = mpsc::channel();
    thread::spawn(move || {
        let mut bytes = Vec::new();
        let _ = stdout.read_to_end(&mut bytes);
        let _ = sent.send(bytes);
    });
    let ended = read.recv_timeout(Duration::from_secs(120));
    drop(child.stdin.take());
    let output = child.wait_with_output().unwrap();
    assert_eq!(ended.as_deref(), Ok(&b"before\n"[..]), "{output:?}");
    assert!(output.status.success(), "{output:?}");
}

const PRINTED_AFTER: &str = r#"
use /std/{Io, Proc, print}
def entry() -> Io({}) =>
    let _ = Io/Try/run(Io/finish(Proc/stdout))!;
    print("after");
entry()
"#;

// A print after standard output was finished meets a closed handle: the program ends with 1, and standard error says why.
#[test]
fn a_print_after_standard_output_is_finished_ends_the_program_saying_why() {
    let root = Temporary::new("run", "printed-after");
    single(&root, PRINTED_AFTER);
    let output = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&root)
        .arg("run")
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert_eq!(output.stdout, b"");
    assert!(
        String::from_utf8_lossy(&output.stderr)
            .contains("standard output could not be written: it is closed"),
        "{output:?}"
    );
}

const CUT_LAST: &str = r#"
use /std/{Nat, Bytes, Str, Io, Proc}
use /std/time/{Duration}
def grown(b: Bytes, n: Nat) -> Bytes => match n | 0 => b | m + 1 => grown(0x[..b, ..b], m) end;
def entry() -> Io({}) =>
    let timed = Io/timeout(Duration/of_millis(10), Io/Try/run(Io/write(Proc/stdout, grown(0x[0x61, 0x62, 0x63, 0x64, 0x65, 0x66, 0x67], 17))))!;
    let said = match timed | none() => "cut\n" | some(_) => "all\n" end;
    let _ = Io/Try/run(Io/write(Proc/stderr, Str/to_bytes(said)))!;
    Io/pure(());
entry()
"#;

// A write to standard output a timeout cuts, the program's last, reaches its reader whole and in order, its seven bytes over and over being a multiple of nothing a pipe takes at a time: the program's end hands on what the stream held. The reader reads only once the program has said on standard error, past the command's own progress lines, that the write was cut, so the pipe is full when it is; against an end that discarded what the stream held, it read the part the pipe took before the cut.
#[test]
fn a_cut_write_to_standard_output_reaches_its_reader_at_the_programs_end() {
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(["run", "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(CUT_LAST.as_bytes())
        .unwrap();
    let said = BufReader::new(child.stderr.take().unwrap())
        .lines()
        .map(Result::unwrap)
        .find(|line| line == "cut" || line == "all");
    let mut written = Vec::new();
    child
        .stdout
        .take()
        .unwrap()
        .read_to_end(&mut written)
        .unwrap();
    let status = child.wait().unwrap();

    assert_eq!(said.as_deref(), Some("cut"));
    assert_eq!(written.len(), 7 << 17, "{status:?}");
    assert!(written == b"abcdefg".repeat(1 << 17), "out of order");
    assert!(status.success(), "{status:?}");
}

/// `source` run by `command`, the compiler or what starts it, until it has written `ready` on standard output, sent `signals` in order, each once the program has written what stands beside it, and read to its end: the signal that ended the process, where one did, and what it wrote after `ready`.
fn signalled(
    command: &mut Command,
    source: &str,
    signals: &[(&str, &str)],
) -> (Option<i32>, String) {
    let mut child = command
        .env_remove(CABINET)
        .args(["run", "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("the command starts");
    child
        .stdin
        .take()
        .expect("standard input is piped")
        .write_all(source.as_bytes())
        .expect("the command takes the program");
    let mut stdout = child.stdout.take().expect("standard output is piped");
    let mut written = Vec::new();
    let mut chunk = [0; 256];
    for (seen, signal) in signals {
        while !written.ends_with(seen.as_bytes()) {
            let read = stdout.read(&mut chunk).expect("the program writes");
            assert!(read > 0, "ended before `{seen}`: {written:?}");
            written.extend_from_slice(&chunk[..read]);
        }
        let sent = Command::new("kill")
            .args([format!("-{signal}"), child.id().to_string()])
            .status()
            .expect("the signal is sent");
        assert!(sent.success(), "{sent:?}");
    }
    stdout
        .read_to_end(&mut written)
        .expect("the program writes to its end");
    let status = child.wait().expect("the command ends");

    (
        unix::process::ExitStatusExt::signal(&status),
        String::from_utf8(written).expect("the program writes text"),
    )
}

/// A program that waits a minute in a scope, and whose release writes, waits as many milliseconds as `HELD` is replaced by and writes again.
const HELD: &str = r#"
use /std/{Io, print}
use /std/time/{Duration}
def release() -> Io({}) =>
    Io/bind(print("releasing|"), (_) => Io/bind(Io/sleep(Duration/of_millis(HELD)), (_) => print("released|")));
def entry() -> Io({}) =>
    let () = Io/scope((s) =>
        let _ = Io/defer(s, release())!;
        let () = print("ready|")!;
        Io/sleep(Duration/of_secs(60)))!;
    print("after|");
entry()
"#;

/// The compiler, to run a program with.
fn curios() -> Command {
    Command::new(env!("CARGO_BIN_EXE_curios"))
}

/// The pseudo-terminal a test's child half runs its command on, named by the variable its parent sets.
const TERMINAL: &str = "CURIOS_TEST_TERMINAL";

/// `command` in place of the calling process, a test's child half, on the pseudo-terminal named `name`, which it reads and writes as a shell does its window's.
fn on_its_terminal(name: &OsStr, command: &mut Command) -> ! {
    let terminal = lead_session_on(name.as_bytes());
    let shared = || Stdio::from(terminal.try_clone().expect("the terminal is shared"));
    let refused = unix::process::CommandExt::exec(
        command
            .env_remove(TERMINAL)
            .env_remove(CABINET)
            .stdin(shared())
            .stdout(shared())
            .stderr(Stdio::null()),
    );

    panic!("the command starts: {refused}");
}

/// The child half of `test` started in `root` on a pseudo-terminal: its near end, a far end held open, and the child.
fn started_on_a_terminal(test: &str, root: &Path) -> (fs::File, fs::File, Child) {
    let (near, name) = pseudo_terminal();
    let held = far_end(&name);
    let child = Command::new(env::current_exe().expect("this test's own binary"))
        .args(["--exact", test, "--nocapture"])
        .env(TERMINAL, OsStr::from_bytes(&name))
        .current_dir(root)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .expect("the test runs again as a child");

    (fs::File::from(near), held, child)
}

/// The child half of `test` started in `root` on a pseudo-terminal, once the program it runs has taken the terminal and set it up: the near end, which has answered what a session asks, a far end held open, and the child.
fn on_a_terminal(test: &str, root: &Path) -> (fs::File, fs::File, Child) {
    let (mut near, held, child) = started_on_a_terminal(test, root);
    read_until(&near, b"\x1b[c");
    near.write_all(b"\x1b[?62c").expect("the terminal answers");
    read_until(&near, b"\x1b[?1004h");

    (near, held, child)
}

/// A program that takes the terminal and waits for keys, none of which ends it.
const WAITS: &str = r#"
use /std/{Nat, Io, Tui, print}
use /std/Tui/{View, Directive}
def app: Tui(Nat, Nat) =
    Tui {
        init = (0, Directive/none()),
        update(model, _) => (model, Directive/none()),
        view(_) => (w, h) => View/fit(View/blank(w, h), w, h),
    };
def entry() -> Io({}) =>
    let _ = Io/Try/run(Tui/main(app))!;
    print("over");
entry()
"#;

/// A program that takes the terminal and then computes without end, waiting for nothing, as the last of its releases does too: the screen it sets up is seen before the write that set it up is over, so the key that asks it to end may come while it still waits there, and has its releases run.
const COMPUTES: &str = r#"
use /std/{Nat, Io, print}
use /std/Tui/{Session}
def spin(n: Nat) -> Nat => match n % 7 | 9 => n | _ => spin(n + 1) end;
def endless() -> Io({}) =>
    let n = Io/pure(0)!;
    match spin(n) | 0 => Io/pure(()) | _ => print("over") end;
def entry() -> Io({}) =>
    let _ = Io/Try/run(Io/Try/scope((s) =>
        let _ = Io/defer(s, endless())!;
        let _ = Session/open(s)!;
        Io/Try/pure(spin(0))))!;
    print("over");
entry()
"#;

/// How `child` ended, `key` pressed on `near` again every tenth of a second until it has: two presses are one signal to a process that has had no processor between them.
fn pressed_until_ended(near: &mut fs::File, child: &mut Child, key: &[u8]) -> ExitStatus {
    for _ in 0..100 {
        thread::sleep(Duration::from_millis(100));
        if let Some(status) = child.try_wait().expect("the child is waited on") {
            return status;
        }
        near.write_all(key).expect("the terminal sends it");
    }

    ended_within(child, Duration::ZERO)
}

// The key that interrupts ends a program that took its terminal as it ends any, and the terminal is given back: a program that waits for keys at once, though a paste whose end was lost has it read every key as text; and one that computes, which holds the terminal to release and never waits, by the second. The key that quits ends one at once.
#[test]
fn a_key_that_interrupts_ends_a_program_that_took_its_terminal() {
    if let Some(name) = env::var_os(TERMINAL) {
        on_its_terminal(&name, curios().arg("run"));
    }

    let cases: [(&str, &[&[&[u8]]]); 2] = [
        (
            WAITS,
            &[
                &[b"\x03"],
                &[b"\x1b[200~the end is lost", b"\x03"],
                &[b"\x1c"],
            ],
        ),
        (COMPUTES, &[&[b"\x03", b"\x03"]]),
    ];
    for (program, sent) in cases {
        let root = Temporary::new("run", "interrupted");
        single(&root, program);
        for pieces in sent {
            let signal = match pieces.last().copied() {
                Some(b"\x1c") => 3,
                _ => 2,
            };
            let (mut near, _held, mut child) = on_a_terminal(
                "run::a_key_that_interrupts_ends_a_program_that_took_its_terminal",
                &root,
            );
            for (index, piece) in pieces.iter().enumerate() {
                if index > 0 {
                    thread::sleep(Duration::from_millis(100));
                    let ended = child.try_wait().expect("the child is waited on");
                    assert_eq!(ended, None, "{pieces:?}");
                }
                near.write_all(piece).expect("the terminal sends it");
            }
            let status = match program == COMPUTES {
                true => pressed_until_ended(&mut near, &mut child, b"\x03"),
                false => ended_within(&mut child, Duration::from_secs(10)),
            };
            assert_eq!(
                unix::process::ExitStatusExt::signal(&status),
                Some(signal),
                "{pieces:?}: {status:?}"
            );
            read_until(&near, b"\x1b[?1049l");
        }
    }
}

// What stands behind an interrupt in the paste that held it is left for nobody: a shell that reads the terminal next is given what is typed to it and no more.
#[test]
fn what_is_pasted_behind_an_interrupt_reaches_no_shell() {
    if let Some(name) = env::var_os(TERMINAL) {
        on_its_terminal(
            &name,
            Command::new("sh").args([
                "-c",
                r#"trap : INT; "$0" run; printf 'back|'; IFS= read -r line; printf '<%s>' "$line""#,
                env!("CARGO_BIN_EXE_curios"),
            ]),
        );
    }

    let root = Temporary::new("run", "interrupted-shell");
    single(&root, WAITS);
    let (mut near, _held, mut child) = on_a_terminal(
        "run::what_is_pasted_behind_an_interrupt_reaches_no_shell",
        &root,
    );
    near.write_all(b"\x1b[200~text \x03rest\rmore\r\x1b[201~")
        .expect("the terminal sends it");
    read_until(&near, b"back|");
    near.write_all(b"typed\r").expect("the terminal sends it");
    let shown = read_until(&near, b">");
    let status = ended_within(&mut child, Duration::from_secs(10));

    assert!(
        shown.ends_with(b"<typed>"),
        "{:?}",
        String::from_utf8_lossy(&shown)
    );
    assert!(status.success(), "{status:?}");
}

/// A program that runs `sh` over the script `CHILD` is replaced by, on the terminal it reads, in the way `RUNS` is replaced by, and tells what it does after.
const RUNS_A_CHILD: &str = r#"
use /std/{Nat, Bytes, Io, Proc, Tty, print}
use /std/Proc/{Child}
use /std/time/{Duration}
def child: Proc = Proc/of("sh", ["-c", "CHILD"]);
def waited() -> Io({}) => Io/bind(Io/Try/run(Proc/status(child)), (_) => Io/pure(()));
def beside() -> Io({}) =>
    let _ = Io/Try/run(Io/Try/scope((s) =>
        let _ = Child/spawn(s, child)!;
        let () = Io/sleep(Duration/of_secs(60))!;
        Io/Try/pure(())))!;
    Io/pure(());
def spun(n: Nat, at: Nat) -> Nat => match n | 0 => at | k + 1 => spun(k, (at * 31 + 7) % 1000003) end;
def working(n: Nat, at: Nat) -> Io({}) =>
    let next = spun(n, at);
    let () = match next | 1000003 => print("never|") | _ => Io/pure(()) end!;
    let () = Io/sleep(Duration/of_millis(1))!;
    working(n, next);
def busy() -> Io({}) => Io/select([waited(), working(3000000, 1)]);
def taken() -> Io({}) =>
    let _ = Io/Try/run(Io/Try/scope((s) =>
        let t = Tty/open(s)!;
        let () = Tty/raw(s, t, 0x[])!;
        let () = waited()!;
        Io/Try/pure(())))!;
    Io/pure(());
def fed() -> Io({}) =>
    let _ = Io/Try/run(Io/Try/scope((s) =>
        let c = Child/spawn(s, Proc { ..child, stdin = Proc/Stdio/piped() })!;
        let () = Io/write(Child/stdin(c), Bytes/replicate(1000000, 0x41))!;
        let () = Io/finish(Child/stdin(c))!;
        let _ = Child/wait(c)!;
        Io/Try/pure(())))!;
    Io/pure(());
def captured() -> Io({}) =>
    let _ = Io/Try/run(Io/Try/scope((s) =>
        let c = Child/spawn(s, Proc { ..child, stdout = Proc/Stdio/piped() })!;
        let _ = Io/read(Child/stdout(c), 4096)!;
        let () = print("whole|")!;
        Io/Try/pure(())))!;
    Io/pure(());
def wired(stdin: Proc/Stdio, stdout: Proc/Stdio) -> Io({}) =>
    Io/bind(Io/Try/run(Proc/status(Proc { ..child, stdin = stdin, stdout = stdout })), (_) => Io/pure(()));
def served() -> Io({}) => wired(Proc/Stdio/null(), Proc/Stdio/inherit());
def helped() -> Io({}) => wired(Proc/Stdio/piped(), Proc/Stdio/piped());
def entry() -> Io({}) =>
    let () = Io/scope((s) =>
        let _ = Io/defer(s, print("released|"))!;
        let () = RUNS()!;
        print("goes on|"))!;
    print("over|");
entry()
"#;

/// Wait until `program` has come to wait for a child that talks to its user, whose the keys are from then on. The host catches the key that quits once it has listed the child, and nothing else in these programs does.
///
/// Linux says in `/proc` which signals another process catches. macOS has no `/proc`, so there the program is given a tenth of a second.
fn waits_for_its_child(program: &Child) {
    if !cfg!(target_os = "linux") {
        thread::sleep(Duration::from_millis(100));

        return;
    }

    let quits = 1u64 << (3 - 1);
    let catches = || {
        let told = fs::read_to_string(format!("/proc/{}/status", program.id()))
            .expect("the system tells of the program");
        let caught = told
            .lines()
            .find_map(|line| line.strip_prefix("SigCgt:"))
            .expect("the system says what the program catches");

        u64::from_str_radix(caught.trim(), 16).expect("a bit for each signal") & quits != 0
    };
    let given_up = Instant::now() + Duration::from_secs(10);
    while !catches() {
        assert!(Instant::now() < given_up, "the program waits for no child");
        thread::sleep(Duration::from_millis(1));
    }
}

// While a program waits for a child that talks to its user, or writes to one, the keys that interrupt and quit are the child's: one that answers a key, by going on or by exiting, has the program go on, and one that a key ends ends the program by the same signal, its releases run and nothing after. They are the program's where it runs a child beside what it does, where it only reads the child's output, where the child takes nothing from the user, and where it holds the terminal itself.
#[test]
fn a_key_pressed_while_a_program_waits_for_a_child_is_the_childs() {
    if let Some(name) = env::var_os(TERMINAL) {
        on_its_terminal(&name, curios().arg("run"));
    }

    const GOES_ON: &str = "ready,goes on|released|over|";
    // A key may reach the shell ahead of what it waits by, so it is waited for until the trap has run.
    let answers = "trap 'printf heard,; heard=1' INT; printf ready,; until [ $heard ]; do sleep 1; done; printf done,";
    // A shell that waits for nothing runs its trap at once, so its end follows the key as closely as a child's can.
    let exits = "trap 'exit 0' INT; printf ready,; while :; do :; done";
    // It says so itself: a shell that said it could lose a key ahead of what it runs next, which Bash does the one that quits.
    let ends = "exec cat ready -";
    let ignores = "trap '' INT; printf ready,; exec sleep 60";
    // What the child writes to the terminal reaches it where its output is the program's.
    let logs = "trap '' INT; printf ready, > /dev/tty; exec sleep 60";
    // It ends by the key a while after it, so its output ends with nothing else to wake the program.
    let late = "trap 'sleep 0.2; trap - INT; kill -INT $$' INT; printf ready, > /dev/tty; while :; do sleep 1; done";
    // A pager is handed its text through a pipe, and while it has not read it all the program waits on that pipe.
    let read = "cat > /dev/null; trap 'printf heard,; heard=1' INT; printf ready,; until [ $heard ]; do sleep 1; done; printf done,";
    let unread = "trap 'printf heard,; heard=1' INT; printf ready,; until [ $heard ]; do sleep 1; done; cat > /dev/null; printf done,";
    for (runs, child, key, times, signal, written) in [
        (
            "waited",
            answers,
            b"\x03",
            1,
            None,
            "ready,heard,done,goes on|released|over|",
        ),
        (
            "fed",
            read,
            b"\x03",
            1,
            None,
            "ready,heard,done,goes on|released|over|",
        ),
        (
            "fed",
            unread,
            b"\x03",
            1,
            None,
            "ready,heard,done,goes on|released|over|",
        ),
        // The key and the child's end reach the program side by side, and the key is met as the child's.
        ("waited", exits, b"\x03", 10, None, GOES_ON),
        ("waited", ends, b"\x03", 1, Some(2), "ready,released|"),
        ("waited", ends, b"\x1c", 1, Some(3), "ready,released|"),
        // A program that computes beside the child is not waiting when the key ends it, and is asked all the same.
        ("busy", ends, b"\x03", 5, Some(2), "ready,released|"),
        // An output the key cut short is not read as a whole one.
        ("captured", late, b"\x03", 5, Some(2), "ready,released|"),
        // A server that ends quietly at the key takes nothing from the user, and a helper whose input and output are the program's only logs to the terminal.
        ("served", exits, b"\x03", 1, Some(2), "ready,released|"),
        ("helped", logs, b"\x03", 1, Some(2), "ready,released|"),
        ("beside", ignores, b"\x03", 1, Some(2), "ready,released|"),
        ("taken", ignores, b"\x03", 1, Some(2), "ready,released|"),
    ] {
        let root = Temporary::new("run", "childs-key");
        single(
            &root,
            &RUNS_A_CHILD.replace("CHILD", child).replace("RUNS", runs),
        );
        fs::write(root.join("ready"), "ready,").expect("the child's text is written");
        for _ in 0..times {
            let (mut near, _held, mut started) = started_on_a_terminal(
                "run::a_key_pressed_while_a_program_waits_for_a_child_is_the_childs",
                &root,
            );
            let mut shown = read_until(&near, b"ready,");
            match ["waited", "fed", "busy"].contains(&runs) {
                // One that feeds its child waits for it first on the pipe, and may still have the wait for its end to come.
                true => waits_for_its_child(&started),
                // The key is the program's wherever it finds it.
                false => thread::sleep(Duration::from_millis(100)),
            }
            near.write_all(key).expect("the terminal sends it");
            let status = ended_within(&mut started, Duration::from_secs(10));
            let last = written.rfind(['|']).map_or(0, |end| {
                written[..end]
                    .rfind(['|', ','])
                    .map_or(0, |start| start + 1)
            });
            shown.extend(read_until(&near, &written.as_bytes()[last..]));
            let shown = String::from_utf8_lossy(&shown)
                .replace("^C", "")
                .replace("^\\", "");

            assert_eq!(
                (
                    unix::process::ExitStatusExt::signal(&status),
                    shown.as_str()
                ),
                (signal, written),
                "{runs}: {child}: {status:?}"
            );
        }
    }
}

// A signal a process sends, and no key, is the program's whatever it waits for: what a service manager or a cancelled job sends has it release and end.
#[test]
fn a_signal_sent_to_a_program_that_waits_for_a_child_is_its_own() {
    let source = RUNS_A_CHILD
        .replace("CHILD", "trap '' INT TERM; printf 'ready|'; exec sleep 60")
        .replace("RUNS", "waited");

    for (signal, number) in [("INT", 2), ("TERM", 15)] {
        // In a group of its own, the program is in no terminal's foreground, wherever the test runs.
        let mut alone = curios();
        unix::process::CommandExt::process_group(&mut alone, 0);
        assert_eq!(
            signalled(&mut alone, &source, &[("ready|", signal)]),
            (Some(number), "ready|released|".to_string()),
            "{signal}"
        );
    }
}

// The first signal that asks a program to end is heard as an exit is: every scope still open is released, waits of its releases included, and the process then ends by that signal, so what started it sees what it saw before.
#[test]
fn a_signal_that_asks_a_program_to_end_runs_its_releases_first() {
    for (signal, number) in [("INT", 2), ("TERM", 15)] {
        assert_eq!(
            signalled(
                &mut curios(),
                &HELD.replace("HELD", "5"),
                &[("ready|", signal)]
            ),
            (Some(number), "ready|releasing|released|".to_string()),
            "{signal}"
        );
    }
}

/// A program that does what `BEFORE` is replaced by and then computes for some seconds without waiting, each computation told as it ends: `scoped` runs a body in a scope whose release writes, and `computing` has a scope release by computing and then by writing, so that a signal sent at `ready|` finds the computation ahead of it whether or not the program is done waiting for that print.
const COMPUTING: &str = r#"
use /std/{Io, Nat, print}
def count(n: Nat, sum: Nat) -> Nat => match n | 0 => sum | k + 1 => count(k, (sum * 7 + k) % 1000003) end;
def computed(n: Nat) -> Io({}) =>
    let from = Io/pure(n)!;
    match count(from, 1) < 1000003 | true => print("computed|") | false => print("past|") end;
def scoped(body: Io({})) -> Io({}) =>
    Io/scope((s) =>
        let _ = Io/defer(s, print("released|"))!;
        body);
def computing(n: Nat) -> Io({}) =>
    Io/scope((s) =>
        let _ = Io/defer(s, print("released|"))!;
        let _ = Io/defer(s, computed(n))!;
        print("ready|"));
def entry() -> Io({}) =>
    let () = BEFORE!;
    computed(4000000000);
entry()
"#;

// A signal waits for a program only where it has something to release: one that computes ends by the first signal, as any process does, where it opened no scope and where its scope has ended before the signal comes.
#[test]
fn a_signal_ends_a_program_that_computes_with_nothing_to_release() {
    for (before, written) in [
        (r#"print("ready|")"#, "ready|"),
        (
            r#"Io/bind(scoped(Io/pure(())), (_) => print("ready|"))"#,
            "released|ready|",
        ),
    ] {
        assert_eq!(
            signalled(
                &mut curios(),
                &COMPUTING.replace("BEFORE", before),
                &[("ready|", "TERM")]
            ),
            (Some(15), written.to_string()),
            "{before}"
        );
    }
}

/// A program one of whose branches prints a million letters, more than its reader takes at once, while the other computes for some seconds without waiting, in the one scope with something to release: its release is what `RELEASE` is replaced by, which waits for nothing.
const PRINTING_BESIDE: &str = r#"
use /std/{Io, Nat, Str, print}
def count(n: Nat, sum: Nat) -> Nat => match n | 0 => sum | k + 1 => count(k, (sum * 7 + k) % 1000003) end;
def computing() -> Io({}) =>
    Io/scope((s) =>
        let _ = Io/defer(s, RELEASE)!;
        let () = Io/yield()!;
        match count(400000000, 1) < 1000003 | true => Io/pure(()) | false => print("past|") end);
def entry() -> Io({}) =>
    let _ = Io/both(computing(), print(Str/repeat("x", 1000000)))!;
    print("after|");
entry()
"#;

// What a program printed reaches its reader whole where a signal asks it to end while it computes and its last release runs before it waits: the process ends there, once what the host still holds of its output is handed on.
#[test]
fn a_program_ended_as_its_last_release_runs_hands_on_what_it_printed() {
    let (ended, written) = signalled(
        &mut curios(),
        &PRINTING_BESIDE.replace("RELEASE", "Io/pure(())"),
        &[("x", "TERM")],
    );

    assert_eq!((ended, written.len()), (Some(15), 1_000_000));
    assert!(written.bytes().all(|byte| byte == b'x'), "another wrote");
}

// Where nobody takes what it printed it is waited on, as a process's exit waits, and a second signal ends it at once. The release makes a directory, which says that it has run.
#[test]
fn a_second_signal_ends_a_program_whose_output_nobody_takes() {
    let root = Temporary::new("run", "output-nobody-takes");
    fs::create_dir_all(&root).expect("the test's directory is made");
    let released = root.join("released");
    let release = format!(
        r#"Io/bind(Io/Try/run(/std/fs/create_dir(/std/Path/of_str("{}"))), (_) => Io/pure(()))"#,
        released.display()
    );
    let mut child = curios()
        .env_remove(CABINET)
        .args(["run", "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("the command starts");
    child
        .stdin
        .take()
        .expect("standard input is piped")
        .write_all(PRINTING_BESIDE.replace("RELEASE", &release).as_bytes())
        .expect("the command takes the program");
    let mut stdout = child.stdout.take().expect("standard output is piped");
    let id = child.id().to_string();
    let send = |signal: &str| {
        let sent = Command::new("kill")
            .args([signal, &id])
            .status()
            .expect("the signal is sent");
        assert!(sent.success(), "{sent:?}");
    };

    stdout.read_exact(&mut [0]).expect("the program prints");
    send("-TERM");
    for _ in 0..1_000 {
        if released.exists() {
            break;
        }
        thread::sleep(Duration::from_millis(20));
    }
    assert!(released.exists(), "the release has not run");
    thread::sleep(Duration::from_millis(500));
    let waiting = child.try_wait().expect("the command is asked after");
    assert_eq!(waiting, None, "its output was dropped");
    send("-INT");
    let status = ended_within(&mut child, Duration::from_secs(20));

    assert_eq!(unix::process::ExitStatusExt::signal(&status), Some(2));
}

// One that has something to release and computes is waited for: it goes on to its next wait, where it is released, unless a second signal ends it first.
#[test]
fn a_signal_waits_for_a_program_that_computes_with_something_to_release() {
    let source = COMPUTING.replace("BEFORE", "computing(200000000)");

    assert_eq!(
        signalled(&mut curios(), &source, &[("ready|", "TERM")]),
        (Some(15), "ready|computed|released|".to_string())
    );
    // Two of one signal sent before the first is taken are one, so the second is another, and the program ends by whichever it takes second.
    let (ended, written) = signalled(
        &mut curios(),
        &source.replace("200000000", "4000000000"),
        &[("ready|", "INT"), ("", "TERM")],
    );
    assert!(matches!(ended, Some(2 | 15)), "{ended:?}: {written}");
    assert_eq!(written, "ready|");
}

// A terminal's closing is no request to end: a program started ignoring it, as `nohup` starts one, goes on until it is asked, and one started without ends at once, no release run.
#[test]
fn a_program_that_ignores_its_terminals_closing_goes_on() {
    let source = HELD.replace("HELD", "5");
    let mut ignoring = Command::new("sh");
    ignoring.args([
        "-c",
        r#"trap '' HUP; exec "$0" "$@""#,
        env!("CARGO_BIN_EXE_curios"),
    ]);

    assert_eq!(
        signalled(&mut ignoring, &source, &[("ready|", "HUP"), ("", "TERM")]),
        (Some(15), "ready|releasing|released|".to_string())
    );
    assert_eq!(
        signalled(&mut curios(), &source, &[("ready|", "HUP")]),
        (Some(1), "ready|".to_string())
    );
}

// A program started ignoring the signal Ctrl-C sends, as a script starts what it runs behind `&`, goes on ignoring it with something to release, until it is asked by another, and a child it starts ignores it too; one started without has its child ended by it.
#[cfg(target_os = "linux")]
#[test]
fn a_program_started_ignoring_an_interrupt_goes_on_and_its_child_does() {
    let ignoring = || {
        let mut shell = Command::new("sh");
        shell.args([
            "-c",
            r#"trap '' INT; exec "$0" "$@""#,
            env!("CARGO_BIN_EXE_curios"),
        ]);

        shell
    };
    let interrupted = RUNS_A_CHILD
        .replace("CHILD", "kill -INT $$; printf 'alive|'")
        .replace("RUNS", "served");

    assert_eq!(
        signalled(
            &mut ignoring(),
            &HELD.replace("HELD", "5"),
            &[("ready|", "INT"), ("", "TERM")]
        ),
        (Some(15), "ready|releasing|released|".to_string())
    );
    assert_eq!(
        signalled(&mut ignoring(), &interrupted, &[]),
        (None, "alive|goes on|released|over|".to_string())
    );
    assert_eq!(
        signalled(&mut curios(), &interrupted, &[]),
        (None, "goes on|released|over|".to_string())
    );
}

// The second ends it at once, whichever it is, as a release that never ends needs.
#[test]
fn a_second_terminating_signal_ends_the_program_at_once() {
    assert_eq!(
        signalled(
            &mut curios(),
            &HELD.replace("HELD", "60000"),
            &[("ready|", "INT"), ("releasing|", "TERM")]
        ),
        (Some(15), "ready|releasing|".to_string())
    );
}

/// The code `source` ends with, and what it says on standard error after "cut", where the reader of its standard output goes once its last write was cut.
fn left_by_its_reader(source: &str) -> (Option<i32>, String) {
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(["run", "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the command starts");
    child
        .stdin
        .take()
        .expect("standard input is piped")
        .write_all(source.as_bytes())
        .expect("the command takes the program");
    let mut said = BufReader::new(child.stderr.take().expect("standard error is piped"))
        .lines()
        .map(|line| line.expect("standard error is text"));
    assert!(said.any(|line| line == "cut"), "the write was not cut");
    drop(child.stdout.take());
    let after = said.collect::<Vec<_>>().join("\n");
    let status = child.wait().expect("the command ends");

    (status.code(), after)
}

// A last write that was cut, and whose reader then goes, is lost once the program has returned: the run ends with 141, as a `print` whose reader has gone, and says nothing. A code the program exits with stands, 0 as any other.
#[test]
fn a_cut_write_whose_reader_goes_ends_a_returning_program_with_141() {
    for (ending, code) in [
        ("Io/pure(());", 141),
        ("Proc/exit(@{}, 0);", 0),
        ("Proc/exit(@{}, 3);", 3),
    ] {
        let (ended, after) = left_by_its_reader(&CUT_LAST.replace("Io/pure(());", ending));

        assert_eq!(ended, Some(code), "{ending} {after}");
        assert!(!after.contains("could not be written"), "{ending} {after}");
    }
}

const FAILED_WRITE: &str = r#"
use /std/{Show, Str, Result, Io, Proc}
def said(r: Result(Io/Error, {})) -> Str => match r | success(()) => "ok" | failure(e) => Show/show(e) end;
def entry() -> Io({}) =>
    let written = Io/Try/run(Io/write(Proc/stdout, 0x[0x61]))!;
    let flushed = Io/Try/run(Io/flush(Proc/stdout))!;
    let _ = Io/Try/run(Io/write(Proc/stderr, Str/to_bytes(Str/flatten([said(written), " ", said(flushed), "\n"]))))!;
    Io/pure(());
entry()
"#;

const CAPTURED: &str = r#"
use /std/{Io, Proc, Result, Show, Str, Nat, Bytes}
def told(r: Result(Io/Error, Proc/Outcome)) -> Str =>
    match r
    | success(ran) => Str/flatten([Nat/to_str(Bytes/length(ran.stdout)), " ", Show/show(ran.exit)])
    | failure(e) => Show/show(e)
    end;
def entry() -> Io({}) =>
    let r = Io/Try/run(Proc/run(Proc/of("/bin/echo", ["hello"]), 0x[]))!;
    /std/print(told(r));
entry()
"#;

// A program started with `SIGCHLD` ignored still learns how its child ended: an ignored signal stays ignored across `exec`, the kernel then reaps a process's children itself, and the host takes the signal back before its first child. The shell is what ignores it, and becomes the compiler.
#[test]
fn a_program_started_with_the_child_signal_ignored_learns_how_its_child_ended() {
    let root = Temporary::new("run", "child-signal");
    single(&root, CAPTURED);

    let output = Command::new("sh")
        .env_remove(CABINET)
        .current_dir(&root)
        .args([
            "-c",
            r#"trap '' CHLD; exec "$0" run"#,
            env!("CARGO_BIN_EXE_curios"),
        ])
        .output()
        .unwrap();

    assert!(output.status.success(), "{output:?}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "6 exited(0)",
        "{output:?}"
    );
}

// A write to standard output that fails, its reader gone, is answered by that write and by nothing after it: what was held is dropped with it, so a flush has nothing to hand on.
#[test]
fn a_write_to_standard_output_that_fails_is_answered_once() {
    let (reader, writer) = std::io::pipe().unwrap();
    drop(reader);
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(["run", "-"])
        .stdin(Stdio::piped())
        .stdout(writer)
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(FAILED_WRITE.as_bytes())
        .unwrap();
    let output = child.wait_with_output().unwrap();
    let said = String::from_utf8_lossy(&output.stderr);

    assert!(
        said.lines().any(|line| line == "the reader has gone ok"),
        "{output:?}"
    );
    assert!(output.status.success(), "{output:?}");
}

/// What makes a temporary file, a temporary directory and a plain file, and has `ls` say who may do what with each.
const TEMPORARIES: &str = r#"
use /std/{File, Io, Path, Proc, Show, fs, print}
def program() -> Io/Try(Io/Error, {}) =>
    Io/Try/scope((s) =>
        let t = File/temp(s, "file-")!;
        let d = fs/temp_dir(s, "directory-")!;
        let () = File/write_all(Path/of_str("plain"), 0x[])!;
        let _ = Proc/status(Proc/of("/bin/ls", ["-ld", Show/show(t.path), Show/show(d), "plain"]))!;
        Io/Try/pure(()));
def main() -> Io({}) =>
    match Io/Try/run(program())!
    | success(()) => Io/pure(())
    | failure(e) => print(Show/show(e))
    end;
main()
"#;

/// A temporary file and a temporary directory are their owner's alone, by what the program asks of them and not by its umask, which leaves every bit here: the plain file made beside them is everyone's to read and to write.
#[test]
fn a_temporary_is_its_owners_alone() {
    let root = Temporary::new("run", "private-temporaries");
    fs::create_dir_all(&root).expect("the test's directory is made");
    let mut child = Command::new("sh")
        .env_remove(CABINET)
        .env("TMPDIR", &*root)
        .current_dir(&root)
        .args([
            "-c",
            r#"umask 0; exec "$0" run -"#,
            env!("CARGO_BIN_EXE_curios"),
        ])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("the command starts");
    child
        .stdin
        .take()
        .expect("standard input is piped")
        .write_all(TEMPORARIES.as_bytes())
        .expect("the command takes the program");
    let output = child.wait_with_output().expect("the command ends");
    let listed = String::from_utf8(output.stdout).expect("the listing is text");
    let permissions = |named: &str| {
        listed
            .lines()
            .find(|line| line.contains(named))
            .and_then(|line| line.get(..10))
    };

    assert_eq!(
        ["/file-", "/directory-", " plain"].map(permissions),
        ["-rw-------", "drwx------", "-rw-rw-rw-"].map(Some),
        "{listed}"
    );
}
