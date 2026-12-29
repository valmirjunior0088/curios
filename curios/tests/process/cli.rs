//! The command line before any command runs: a line that does not parse fails as a command that could not run fails, help and the version are answers, and the drawing a command narrates in is chosen.

use {
    curios::CABINET,
    curios_common::test_support::*,
    curios_native::test_support::{far_end, pseudo_terminal, read_until, starting_no_thread},
    std::{
        fs,
        io::{Read, Write},
        os::{fd::OwnedFd, unix},
        process::{Command, Output, Stdio},
        thread,
        time::Duration,
    },
};

fn curios(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(args)
        .output()
        .expect("the command runs")
}

/// A line that does not parse exits 1, as a command that could not run does, with its refusal as a report on standard error: 2 is the tri-state's own, saying written goals stopped a program.
#[test]
fn a_line_that_does_not_parse_exits_one() {
    let refused = curios(&["--no-such-option"]);

    assert_eq!(refused.status.code(), Some(1), "{refused:?}");
    assert!(
        String::from_utf8_lossy(&refused.stderr)
            .starts_with("unknown flag\n│  `--no-such-option` is no flag of `curios`\n"),
        "{refused:?}"
    );
    assert!(refused.stdout.is_empty(), "{refused:?}");
}

/// Help and the version are answers: printed to standard output, exiting 0.
#[test]
fn help_and_the_version_exit_zero() {
    for asked in ["--help", "--version"] {
        let answered = curios(&[asked]);

        assert_eq!(answered.status.code(), Some(0), "{asked}: {answered:?}");
        assert!(!answered.stdout.is_empty(), "{asked} printed nothing");
    }
}

/// Help is written as any answer is: whole into a stream somebody else made non-blocking, though it is full as the command starts and its reader comes late.
#[test]
fn help_is_written_whole_into_a_full_stream_somebody_made_non_blocking() {
    let (mut near, mut far) = unix::net::UnixStream::pair().unwrap();
    near.set_nonblocking(true).unwrap();
    let mut filled = 0;
    while let Ok(wrote) = near.write(&[b'x'; 1 << 10]) {
        filled += wrote;
    }
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .arg("--help")
        .stdout(OwnedFd::from(near))
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    thread::sleep(Duration::from_millis(500));
    let mut read = Vec::new();
    far.read_to_end(&mut read).unwrap();

    assert!(child.wait().unwrap().success());
    assert_eq!(
        String::from_utf8_lossy(&read[filled..]),
        String::from_utf8_lossy(&curios(&["--help"]).stdout)
    );
}

/// What `args`, given `stdin`, write on a terminal named `term`, standard output and standard error alike, up to `marker`.
fn on_a_terminal(args: &[&str], stdin: &[u8], term: &str, marker: &str) -> String {
    let (near, name) = pseudo_terminal();
    let far = far_end(&name);
    let shared = || Stdio::from(far.try_clone().expect("the terminal is shared"));
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .env_remove("NO_COLOR")
        .env("TERM", term)
        .args(args)
        .stdin(Stdio::piped())
        .stdout(shared())
        .stderr(shared())
        .spawn()
        .expect("run the compiler");
    // Help reads none of it, and may have ended first.
    let _ = child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(stdin);
    let seen = read_until(&near, marker.as_bytes());
    let ended = child.wait().expect("the compiler exits");
    assert!(ended.success(), "it ends with {ended}");

    String::from_utf8(seen).expect("the text is UTF-8")
}

/// A terminal that shows an escape as text is written none, help and the line a check closes on alike, where any other is painted by both.
#[test]
fn a_dumb_terminal_is_written_no_escape() {
    let program = b"/std/print(\"\")\n";
    for (args, stdin, marker) in [
        (&["--help"][..], &b""[..], "Print help"),
        (
            &["--progress", "plain", "check", "-"][..],
            &program[..],
            "lints",
        ),
    ] {
        for (term, painted) in [("dumb", false), ("xterm", true)] {
            let seen = on_a_terminal(args, stdin, term, marker);

            assert_eq!(seen.contains('\x1b'), painted, "{args:?}, {term}: {seen:?}");
        }
    }
}

/// The environment variable naming the drawing where the command line does not.
const PROGRESS: &str = "CURIOS_PROGRESS";

/// What `run -` of a program that prints nothing says on standard error in a pipe, given `args` and, where it is `Some`, the environment's drawing `named`.
fn narrated(args: &[&str], named: Option<&str>) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_curios"));
    command.env_remove(CABINET).env_remove(PROGRESS);
    if let Some(named) = named {
        command.env(PROGRESS, named);
    }
    let mut child = command
        .args(args)
        .args(["run", "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run the compiler");
    child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(b"/std/print(\"\")\n")
        .expect("the program is written to the command");

    child.wait_with_output().expect("the compiler exits")
}

/// What the compiler does of `args`, given `stdin`, where the system starts it no thread: `None` where the limit does not hold it ([`starting_no_thread`]), which holds this process and the one it starts alike.
fn started_no_thread(args: &[&str], stdin: &[u8]) -> Option<Output> {
    starting_no_thread(|| ())?;
    // By `bash`, since a `sh` need not know the limit.
    let mut child = Command::new("bash")
        .args(["-c", r#"ulimit -u 0; exec "$0" "$@""#])
        .arg(env!("CARGO_BIN_EXE_curios"))
        .args(args)
        .env_remove(CABINET)
        .env_remove(PROGRESS)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run the compiler");
    // One that is refused before it reads takes none of it.
    let _ = child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(stdin);

    Some(child.wait_with_output().expect("the compiler exits"))
}

/// A live drawing goes on without its clock where the system starts it no thread, and the program is checked.
#[test]
fn a_live_drawing_given_no_thread_checks_the_program() {
    let Some(checked) =
        started_no_thread(&["--progress", "live", "check", "-"], b"/std/print(\"\")\n")
    else {
        return;
    };

    assert!(checked.status.success(), "{checked:?}");
}

/// A program is not compiled to machine code where the system starts the compiler no thread to do it on, and is told what was refused, and nothing of a defect of the compiler's.
#[test]
fn a_compile_given_no_thread_says_what_it_was_refused() {
    let Some(refused) = started_no_thread(&["run", "-"], b"/std/print(\"\")\n") else {
        return;
    };
    let said = String::from_utf8_lossy(&refused.stderr);

    assert_eq!(refused.status.code(), Some(1), "{refused:?}");
    assert!(
        said.contains("the machine starts the compiler no thread to compile on\n│  the system starts no more threads or processes\n│  a limit on them is met"),
        "{said}"
    );
}

/// A module whose exports the host cannot read, the system starting it no thread, is pinned and told so, and never that it is no valid one: with a thread to read it on, it is told what it exports.
#[test]
fn a_module_the_host_cannot_read_is_not_called_invalid() {
    let root = Temporary::new("cli", "module-unread");
    fs::create_dir_all(&root).expect("the package's folder is made");
    let manifest = root.join("curios.toml");
    let written = concat!(
        "compiler = \"",
        env!("CARGO_PKG_VERSION"),
        "\"\nname = \"app\"\n"
    );
    fs::write(&manifest, written).expect("the manifest is written");
    fs::write(root.join("m.wasm"), "\0asm\x01\0\0\0").expect("the module is written");
    let pin = [
        "pin",
        "foreign",
        "m",
        "--target",
        "native",
        "--path",
        "m.wasm",
        "--manifest",
        manifest.to_str().expect("a path of this suite is text"),
    ];
    let Some(unread) = started_no_thread(&pin, b"") else {
        return;
    };
    let said = String::from_utf8_lossy(&unread.stderr);

    assert!(unread.status.success(), "{unread:?}");
    assert!(
        said.contains("exports: not read")
            && said.contains("the system starts no more threads or processes")
            && !said.contains("valid"),
        "{said}"
    );
    let read = curios(&pin);
    let said = String::from_utf8_lossy(&read.stderr);
    assert!(
        said.contains("exports: none") && !said.contains("not read"),
        "{said}"
    );
}

/// The editor's server says what it was refused, and nothing of a defect of the compiler's.
#[test]
fn an_editors_server_given_no_thread_says_what_it_was_refused() {
    let Some(refused) = started_no_thread(&["wonder", "--server"], b"") else {
        return;
    };
    let said = String::from_utf8_lossy(&refused.stderr);

    assert_eq!(refused.status.code(), Some(1), "{refused:?}");
    assert!(
        said.contains("the system starts no more threads or processes"),
        "{said}"
    );
}

/// A pipe is drawn plain, a line as each step begins and as it ends, unless `--progress` asks for the tree or `CURIOS_PROGRESS` names it; the flag stands over the variable, and a name that spells no drawing is refused as a flag's value is.
#[test]
fn a_pipe_is_drawn_plain_unless_the_flag_or_the_variable_asks_for_the_tree() {
    let plain = "Checking `<stdin>`\nChecked `<stdin>` in ";
    // A tree opens on its subject's line, which plain lines never write.
    let tree = "<stdin>\n";
    let drawn = |args: &[&str], named: Option<&str>| {
        let output = narrated(args, named);
        assert!(output.status.success(), "{output:?}");

        String::from_utf8(output.stderr).unwrap()
    };

    assert!(drawn(&[], None).starts_with(plain));
    assert!(drawn(&["--progress", "live"], None).starts_with(tree));
    assert!(drawn(&[], Some("live")).starts_with(tree));
    assert!(drawn(&[], Some("plain")).starts_with(plain));
    assert!(drawn(&["--progress", "plain"], Some("live")).starts_with(plain));

    // Refused before it reads a program, so it is given none: writing one would race its exit.
    let refused = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .env(PROGRESS, "tree")
        .args(["run", "-"])
        .stdin(Stdio::null())
        .output()
        .expect("run the compiler");
    assert_eq!(refused.status.code(), Some(1), "{refused:?}");
    assert!(
        String::from_utf8_lossy(&refused.stderr).starts_with(
            "invalid value\n│  written: `tree`\n│  `CURIOS_PROGRESS` takes one of: `plain`, `live`\n"
        ),
        "{refused:?}"
    );
}
