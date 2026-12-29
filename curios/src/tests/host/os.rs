//! The few programs that run against the real host rather than a scripted one: what they assert is that the scheduler's park-poll-resume path works over a descriptor the certifier decides on, how the filesystem's symbolic links are read, which the scripted disk holds none of, that a host handed its standard streams runs a program over them in the test's own process, and that an exit releases every scope still open before the run ends. A program reports through a file the test reads back, or through the streams the test hands its host.

use {
    crate::test_support::*,
    curios_common::{fill, test_support::*},
    curios_native::{ForeignBindings, OsHost},
    std::{
        io::{Read, Write},
        os::unix,
    },
};

// A program the real host runs in the test's process over pipes it was handed reads and writes those pipes: what was fed to its input is copied to its output, and its error is left empty.
#[test]
fn a_program_reads_and_writes_the_streams_its_host_was_handed() {
    let source = r#"
        use /std/{Io, Proc}

        def copy() -> Io({}) =>
            let c = Io/Try/run(Io/read(Proc/stdin, 4096))!;
            match c
            | success(bytes(bytes, @_)) =>
                let _ = Io/Try/run(Io/write(Proc/stdout, bytes))!;
                copy()
            | _ => Io/pure(())
            end;

        copy()
    "#;
    let (input, mut feed) = std::io::pipe().expect("a pipe");
    let (mut output, written) = std::io::pipe().expect("a pipe");
    let (mut error, errored) = std::io::pipe().expect("a pipe");
    feed.write_all(b"fed").expect("the pipe takes the input");
    drop(feed);

    run_text(
        source,
        OsHost::with_streams(vec![], [input.into(), written.into(), errored.into()]),
    )
    .expect("expected result");

    let mut out = Vec::new();
    output.read_to_end(&mut out).expect("the output ends");
    assert_eq!(out, b"fed");
    let mut err = Vec::new();
    error.read_to_end(&mut err).expect("the error ends");
    assert!(err.is_empty(), "{}", String::from_utf8_lossy(&err));
}

// An exit made inside two scopes ends the run only once both are released, the inner first, whichever way the program exits: by `Proc/exit` itself, beside a branch that waits ten seconds, from a branch spawned into the inner scope, or through a `print` whose reader has gone, which no reader holds here. The control is the body that answers, whose scopes are released the same. How many arguments the program is handed names the ending, so one compile serves the five.
#[test]
fn every_way_of_exiting_releases_the_scopes_still_open_before_the_run_ends() {
    let program = compile(
        r#"
        use /std/{Io, List, Nat, Proc, Str, print, print_err}
        use /std/time/{Duration}
        use /std/ops/{Monad}

        def told(name: Str) -> Io({}) => print_err(Str/concat(name, "|"));

        def spin() -> Io({}) =>
            let () = print("y")!;
            spin();

        def ending(s: Io/Scope, count: Nat) -> Io({}) =>
            match count
            | 0 => Monad/pure(())
            | 1 => Monad/lift(Proc/exit(7))
            | 2 =>
                let _ = Io/both(Io/sleep(Duration/of_secs(+10)), Proc/exit(@{}, 9))!;
                Monad/pure(())
            | 3 =>
                let _ = Io/spawn(s, Proc/exit(@{}, 5))!;
                Io/join_all(s)
            | _ => Monad/lift(spin())
            end;

        def entry() -> Io/Try(Io/Error, {}) =>
            let count = List/length(Proc/args()!);
            Io/Try/scope((outer) =>
                let _ = Io/defer(outer, told("outer"))!;
                Io/Try/scope((inner) =>
                    let _ = Io/defer(inner, told("inner"))!;
                    let () = ending(inner, count)!;
                    Io/Try/pure(())));

        entry()
        "#,
    )
    .expect("the program compiles");

    for (count, status) in [(0, 0), (1, 7), (2, 9), (3, 5), (4, 141)] {
        let (input, feed) = std::io::pipe().expect("a pipe");
        drop(feed);
        let (output, written) = std::io::pipe().expect("a pipe");
        drop(output);
        let (mut error, errored) = std::io::pipe().expect("a pipe");
        let args = std::iter::once(b"prog".to_vec())
            .chain(std::iter::repeat_n(Vec::new(), count))
            .collect();

        let ended = program.run(
            OsHost::with_streams(args, [input.into(), written.into(), errored.into()]),
            ForeignBindings::empty(),
        );

        let mut err = Vec::new();
        error.read_to_end(&mut err).expect("the error ends");
        assert_eq!(
            (ended, String::from_utf8_lossy(&err).into_owned()),
            (Ok(status), "inner|outer|".to_string()),
            "the ending of {count} arguments"
        );
    }
}

// A child's piped outputs are drained side by side, and its input written beside them: the pipe answers would-block until the child writes, the reader suspends on a watch, the host's wait wakes it, and everything joins before the child is reaped. `/bin/echo` and `/bin/cat` are present on both release targets; `cat` writes back what it was fed and exits at the end of its input, which only finishing the input gives it.
#[test]
fn run_drains_a_real_child_through_the_scheduler() {
    let root = Temporary::new("host", "os-report");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let source = fill!(
        r#"
        use /std/{Str, Bytes, Option, Result, Show, Io, Path, File, Proc}
        def text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        def program() -> Io/Try(Io/Error, {}) =>
            let e = Proc/run(Proc/of("/bin/echo", ["hi"]), 0x[])!;
            let c = Proc/run(Proc/of("/bin/cat", []), Str/to_bytes("fed"))!;
            let first = Str/flatten([text(e.stdout), ":", Show/show(e.exit)]);
            let second = Str/flatten([text(c.stdout), ":", Show/show(c.exit)]);
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/flatten([first, "|", second])));
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(_) => Io/pure(())
            end;
        main()
        "#,
        path
    );

    run_text(&source, OsHost::with_args(vec![])).expect("expected result");

    let written = std::fs::read(&report).expect("the program wrote its report");
    assert_eq!(written, b"hi\n:exited(0)|fed:exited(0)");
}

// A name the system holds that is no text reaches a child as it is: `0xFF` begins no UTF-8 character, and `/bin/echo` writes back the argument it received.
#[test]
fn a_child_receives_an_argument_that_is_no_text_unchanged() {
    let root = Temporary::new("host", "os-bytes");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let source = fill!(
        r#"
        use /std/{Show, Io, Path, File, Proc}
        def program() -> Io/Try(Io/Error, {}) =>
            let e = Proc/run(Proc { ..Proc/of("/bin/echo", []), args = [0x[0xFF, 0x61]] }, 0x[])!;
            File/write_all(Path/of_str("${path}"), e.stdout);
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(_) => Io/pure(())
            end;
        main()
        "#,
        path
    );

    run_text(&source, OsHost::with_args(vec![])).expect("expected result");

    let written = std::fs::read(&report).expect("the program wrote what the child echoed");
    assert_eq!(written, b"\xFFa\n");
}

// A child given an empty path for its directory is not started: the system finds no directory there, and the failure is the program's to read, where a `Proc` that names none starts its child in this process's.
#[test]
fn a_real_child_given_an_empty_directory_fails_as_the_system_fails_it() {
    let root = Temporary::new("host", "os-directory");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let source = fill!(
        r#"
        use /std/{Str, Option, Show, Io, Path, File, Proc}
        def program() -> Io/Try(Io/Error, {}) =>
            let echo = Proc { ..Proc/of("/bin/echo", []), stdout = Proc/Stdio/null() };
            let here = Proc/status(echo)!;
            let nowhere = Io/Try/run(Proc/status(Proc { ..echo, cwd = Option/some(Path/of_str("")) }))!;
            let shown = match nowhere | success(e) => Show/show(e) | failure(e) => Show/show(e) end;
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/join([Show/show(here), shown], " ")));
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(_) => Io/pure(())
            end;
        main()
        "#,
        path
    );

    run_text(&source, OsHost::with_args(vec![])).expect("expected result");

    let written = std::fs::read(&report).expect("the program wrote its report");
    assert_eq!(
        written,
        b"exited(0) /bin/echo in an empty path: nothing is there"
    );
}

// `fs/create_dir_all` makes what `mkdir -p` makes: a path through a directory the same call makes, and one that ends in a separator. Over a file it is refused as `mkdir` refuses it, and beneath one too, the file left as it was.
#[test]
fn every_missing_directory_is_made_and_a_file_in_the_way_is_refused() {
    let root = Temporary::new("host", "os-directories");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    std::fs::write(root.join("file"), "kept").expect("a file in the way");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let base = root.to_str().expect("a UTF-8 temporary path");
    let source = fill!(
        r#"
        use /std/{Str, List, Show, Io, Path, File, fs}
        def made(name: Str) -> Io/Try(Io/Error, Str) =>
            let r = Io/Try/run(fs/create_dir_all(Path/of_str(Str/concat("${base}/", name))))!;
            Io/Try/pure(match r | success(_) => "ok" | failure(e) => Show/show(e) end);
        def program() -> Io/Try(Io/Error, {}) =>
            let through = made("g/./h")!;
            let ended = made("u/v/")!;
            let again = made("u/v")!;
            let over = made("file")!;
            let beneath = made("file/w")!;
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/join([through, ended, again, over, beneath], " ")));
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(_) => Io/pure(())
            end;
        main()
        "#,
        base,
        path
    );

    run_text(&source, OsHost::with_args(vec![])).expect("expected result");

    let written = std::fs::read_to_string(&report).expect("the program wrote its report");
    assert_eq!(
        written,
        format!(
            "ok ok ok {base}/file: something is there already {base}/file/w: it is not a directory"
        )
    );
    assert!(root.join("g/h").is_dir() && root.join("u/v").is_dir());
    assert_eq!(
        std::fs::read_to_string(root.join("file")).expect("the file"),
        "kept"
    );
}

/// The children the programs below wait on and write to, each through the stream its pipe gives, and a mebibyte of `a` to write: past what a pipe holds, so a write to a child that has not read yet waits.
const PIPED: &str = r#"
    use /std/{Nat, Bytes, Str, Option, Result, Show, Io, Path, File, Proc}
    use /std/time/{Duration}
    use /std/ops/{Monad}
    def grown(b: Bytes, n: Nat) -> Bytes => match n | 0 => b | m + 1 => grown(0x[..b, ..b], m) end;
    def mebibyte: Bytes = grown(0x[0x61], 20);
    def started(s: Io/Scope, script: Str, stdin: Proc/Stdio, stdout: Proc/Stdio) -> Io/Try(Io/Error, Proc/Child(stdin, stdout, Proc/Stdio/inherit())) =>
        Proc/Child/spawn(s, Proc { ..Proc/of("/bin/sh", ["-c", script]), stdin = stdin, stdout = stdout });
    def cut(@A: Type, timed: Option(A)) -> Str => match timed | none() => "cut" | some(_) => "whole" end;
"#;

/// What a program over [`PIPED`] whose `program()` reports through `${path}` wrote to its report, run against the real host.
fn reported(name: &str, program: &str) -> Vec<u8> {
    let root = Temporary::new("host", name);
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let source = [
        PIPED,
        fill!(program, path).as_str(),
        r#"
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(_) => Io/pure(())
            end;
        main()
        "#,
    ]
    .concat();

    run_text(&source, OsHost::with_args(vec![])).expect("expected result");

    std::fs::read(&report).expect("the program wrote its report")
}

// A write a timeout cuts while the child has not yet read takes its whole message before it waits, so the child reads the message whole and then the next write's, which hands the rest on first. Against a write that held the rest of its message at the wait, the child read the 65,536 bytes its pipe took and then `END`.
#[test]
fn a_write_a_timeout_cuts_reaches_its_reader_whole() {
    let written = reported(
        "write-cut",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "sleep 0.5; cat", Proc/Stdio/piped(), Proc/Stdio/piped())!;
                let into = Proc/Child/stdin(c);
                let back = Proc/Child/stdout(c);
                let echo = Io/Reader/within(back, 2097152)!;
                let writes() -> Io/Try(Io/Error, Str) =>
                    let timed = Io/timeout(Duration/of_millis(10), Io/Try/run(Io/write(into, mebibyte)))!;
                    let () = Io/write(into, Str/to_bytes("END"))!;
                    let () = Io/finish(into)!;
                    Io/Try/pure(cut(timed));
                let (how, echoed) = Io/Try/both(writes(), Io/Reader/rest(echo))!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(how), ..Str/to_bytes("|"), ..echoed]));
        "#,
    );

    let expected = [b"cut|".as_slice(), &[b'a'; 1 << 20], b"END"].concat();
    assert!(
        written == expected,
        "the child read {} bytes after {:?}",
        written.len(),
        String::from_utf8_lossy(&written[..written.len().min(8)])
    );
}

// A copy a timeout cuts while its destination has not yet read has moved whole chunks: run again it moves the rest, and the destination counts every byte of the source once. Against a copy whose write held a chunk at the wait, the chunk the timeout cut was lost.
#[test]
fn a_copy_a_timeout_cuts_loses_nothing() {
    let written = reported(
        "copy-cut",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let source = started(s, "head -c 1048576 /dev/zero", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let sink = started(s, "sleep 0.5; wc -c", Proc/Stdio/piped(), Proc/Stdio/piped())!;
                let from = Proc/Child/stdout(source);
                let into = Proc/Child/stdin(sink);
                let timed = Io/timeout(Duration/of_millis(10), Io/Try/run(Io/copy(from, into)))!;
                let () = Io/copy(from, into)!;
                let () = Io/finish(into)!;
                let back = Proc/Child/stdout(sink);
                let counted = Io/Reader/new(back)!;
                let count = Io/Reader/rest(counted)!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(cut(timed)), ..Str/to_bytes("|"), ..count]));
        "#,
    );

    let written = String::from_utf8(written).expect("a count is text");
    let (how, count) = written
        .split_once('|')
        .expect("how the copy went, then the count");
    assert_eq!((how, count.trim()), ("cut", "1048576"));
}

// A write a timeout cuts leaves the rest of its message held, and a flush after the child has gone without reading meets the broken pipe and answers it. Against a write that held nothing once cut, the flush found nothing to hand on and answered success.
#[test]
fn a_drain_that_fails_after_a_cut_write_is_answered_by_the_next_flush() {
    let written = reported(
        "drain-fails",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "sleep 0.3", Proc/Stdio/piped(), Proc/Stdio/null())!;
                let into = Proc/Child/stdin(c);
                let timed = Io/timeout(Duration/of_millis(10), Io/Try/run(Io/write(into, mebibyte)))!;
                let () = Io/sleep(Duration/of_millis(800))!;
                let flushed = Io/Try/run(Io/flush(into))!;
                let answered = match flushed | success(()) => "flushed" | failure(e) => Show/show(e) end;
                File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/flatten([cut(timed), "|", answered]))));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "cut|the reader has gone");
}

// A wait hands on what a cut write left held before the child reads the end of its input, and takes the child's output meanwhile: this one writes 938,895 bytes before it reads any, and counts every byte it was written. Against a wait that closed the input, the child counted the 65,536 bytes its pipe took; against one that handed the input on before it took the output, neither the child nor the wait went on. A first wait, cut the same way, closes nothing.
#[test]
fn a_wait_hands_on_what_a_cut_write_left_held() {
    let written = reported(
        "wait-hands-on",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "sleep 0.5; seq 1 150000; wc -c", Proc/Stdio/piped(), Proc/Stdio/piped())!;
                let into = Proc/Child/stdin(c);
                let timed = Io/timeout(Duration/of_millis(10), Io/Try/run(Io/write(into, mebibyte)))!;
                let _ = Io/timeout(Duration/of_millis(10), Io/Try/run(Proc/Child/wait(c)))!;
                let _ = Proc/Child/wait(c)!;
                let output = Io/Reader/new(Proc/Child/stdout(c))!;
                let read = Io/Reader/rest(output)!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(cut(timed)), ..Str/to_bytes("|"), ..read]));
        "#,
    );

    let expected = [b"cut|".as_slice(), &numbers(150_000)].concat();
    assert!(
        written.starts_with(&expected),
        "{} bytes were read",
        written.len()
    );
    let count = String::from_utf8_lossy(&written[expected.len()..]);
    assert_eq!(count.trim(), "1048576");
}

// A child that ends with its input unread is waited for as any other is: what it left unread is its own, whether it had ended when the wait began or closes its input while the wait hands it on, and ends after.
#[test]
fn a_wait_answers_how_a_child_that_reads_nothing_ended() {
    let written = reported(
        "wait-unread",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let waited(before: Duration) -> Io/Try(Io/Error, Str) =>
                    let c = started(s, "sleep 0.3; exec 0<&-; sleep 0.3; exit 3", Proc/Stdio/piped(), Proc/Stdio/null())!;
                    let timed = Io/timeout(Duration/of_millis(10), Io/Try/run(Io/write(Proc/Child/stdin(c), mebibyte)))!;
                    let () = Io/sleep(before)!;
                    let exit = Proc/Child/wait(c)!;
                    Io/Try/pure(Str/flatten([cut(timed), " ", Show/show(exit)]));
                let during = waited(Duration/zero)!;
                let after = waited(Duration/of_millis(800))!;
                File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/flatten([during, "|", after]))));
        "#,
    );

    assert_eq!(
        String::from_utf8_lossy(&written),
        "cut exited(3)|cut exited(3)"
    );
}

// A reader's `rest` a timeout cuts between two arrivals keeps what it read in the reader, so run again it answers both. A read to the end that held what it read at the wait, as `read_all` did, lost the first arrival and answered the second alone.
#[test]
fn a_rest_a_timeout_cuts_loses_nothing() {
    let written = reported(
        "rest-cut",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "printf abc; sleep 0.3; printf def", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let out = Proc/Child/stdout(c);
                let r = Io/Reader/new(out)!;
                let timed = Io/timeout(Duration/of_millis(100), Io/Try/run(Io/Reader/rest(r)))!;
                let read = Io/Reader/rest(r)!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(cut(timed)), ..Str/to_bytes("|"), ..read]));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "cut|abcdef");
}

/// What `seq 1 last` writes: a line for each number, so a byte lost, read twice or out of its place shows.
fn numbers(last: u32) -> Vec<u8> {
    let mut lines = Vec::new();
    for number in 1..=last {
        writeln!(lines, "{number}").expect("a buffer takes a line");
    }
    lines
}

// A wait takes what its child writes, so a child that writes more than its two pipes hold ends, and both outputs are read whole after it, standard error ahead of standard output. Each is 938,895 bytes, fourteen times what a pipe holds, and a wait that took nothing left the child asleep in its write and never answered.
#[test]
fn both_outputs_are_read_whole_after_a_wait() {
    let written = reported(
        "wait-then-read",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = Proc/Child/spawn(s, Proc {
                    ..Proc/of("/bin/sh", ["-c", "seq 1 150000; seq 1 150000 >&2"]),
                    stdout = Proc/Stdio/piped(),
                    stderr = Proc/Stdio/piped() })!;
                let exit = Proc/Child/wait(c)!;
                let errors = Io/Reader/new(Proc/Child/stderr(c))!;
                let second = Io/Reader/rest(errors)!;
                let output = Io/Reader/new(Proc/Child/stdout(c))!;
                let first = Io/Reader/rest(output)!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(Show/show(exit)), ..first, ..second]));
        "#,
    );

    let expected = [
        b"exited(0)".as_slice(),
        &numbers(150_000),
        &numbers(150_000),
    ]
    .concat();
    assert!(written == expected, "{} bytes were read", written.len());
}

// What a program read before the wait, what the wait took and what is read after it are the child's output in its order, each byte once.
#[test]
fn a_wait_between_two_reads_loses_nothing() {
    let written = reported(
        "read-wait-read",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "seq 1 30000", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let head = Io/read(Proc/Child/stdout(c), 10)!;
                let first = match head | bytes(b) => b | ended() => Str/to_bytes("ended") end;
                let _ = Proc/Child/wait(c)!;
                let output = Io/Reader/new(Proc/Child/stdout(c))!;
                let rest = Io/Reader/rest(output)!;
                File/write_all(Path/of_str("${path}"), 0x[..first, ..rest]));
        "#,
    );

    let expected = numbers(30_000);
    assert!(written == expected, "{} bytes were read", written.len());
}

// A branch that reads beside the wait reads the child's lines in their order, to the end, though the wait stands first and takes each line as it comes. Against a wait that held the lines where a read looked once, the reader read `end` ahead of them.
#[test]
fn a_reader_beside_a_wait_reads_in_order() {
    let written = reported(
        "read-beside-a-wait",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "for i in 1 2 3 4 5 6 7 8 9; do echo $i; sleep 0.02; done; echo end", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let output = Io/Reader/new(Proc/Child/stdout(c))!;
                let (exit, read) = Io/Try/both(Proc/Child/wait(c), Io/Reader/rest(output))!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(Show/show(exit)), '|', ..read]));
        "#,
    );

    assert_eq!(
        String::from_utf8_lossy(&written),
        "exited(0)|1\n2\n3\n4\n5\n6\n7\n8\n9\nend\n"
    );
}

// A branch that waits to read beside the wait is woken by what the wait took, while the child still runs. Against a wait that woke no reader, the line was there to read only once the child had ended, and the wait answered first.
#[test]
fn a_reader_beside_a_wait_is_woken_by_what_the_wait_takes() {
    let written = reported(
        "woken-beside-a-wait",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "sleep 0.1; echo early; sleep 2", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let waits() -> Io/Try(Io/Error, Bytes) =>
                    let exit = Proc/Child/wait(c)!;
                    Io/Try/pure(Str/to_bytes(Show/show(exit)));
                let reads() -> Io/Try(Io/Error, Bytes) =>
                    let chunk = Io/read(Proc/Child/stdout(c), 100)!;
                    Io/Try/pure(match chunk | bytes(b) => b | ended() => Str/to_bytes("ended") end);
                let first = Io/Try/attempt(Io/select([Io/Try/run(waits()), Io/Try/run(reads())]))!;
                File/write_all(Path/of_str("${path}"), first));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "early\n");
}

// A process the child leaves behind holds the pipe past the child's end: the wait answers for the child alone, and the pipe is read on to what that process writes.
#[test]
fn an_output_a_child_left_to_another_process_is_read_past_the_wait() {
    let written = reported(
        "left-behind",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let c = started(s, "(sleep 0.5; echo late) & echo now", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let exit = Proc/Child/wait(c)!;
                let output = Io/Reader/new(Proc/Child/stdout(c))!;
                let read = Io/Reader/rest(output)!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(Show/show(exit)), '|', ..read]));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "exited(0)|now\nlate\n");
}

// A child's status answers however much it wrote to an output its `Proc` pipes: 65,537 bytes is one past what a pipe holds, where the child slept in its write and the status never answered.
#[test]
fn the_status_of_a_child_that_fills_its_pipe_is_answered() {
    let written = reported(
        "status-of-a-full-pipe",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            let exit = Proc/status(Proc { ..Proc/of("head", ["-c", "65537", "/dev/zero"]), stdout = Proc/Stdio/piped() })!;
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Show/show(exit)));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "exited(0)");
}

// A child waited for holds no descriptor of this process's, its output read or not, so a scope that outlives many children holds no more for each: `/dev/fd` lists as many after the eleventh wait as after the first. Against a wait that left its child's pipe to the scope, each child added one.
#[test]
fn a_child_waited_for_holds_no_descriptor() {
    let written = reported(
        "descriptors",
        r#"
        use /std/{fs, List}
        def waited(s: Io/Scope, n: Nat) -> Io/Try(Io/Error, Nat) =>
            let c = started(s, "echo written", Proc/Stdio/null(), Proc/Stdio/piped())!;
            let _ = Proc/Child/wait(c)!;
            match n
            | 0 =>
                let open = fs/list(Path/of_str("/dev/fd"))!;
                Io/Try/pure(List/length(open))
            | m + 1 => waited(s, m)
            end;
        def program() -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((s) =>
                let after_one = waited(s, 0)!;
                let after_eleven = waited(s, 9)!;
                let shown = Str/join([Nat/to_str(after_one), Nat/to_str(after_eleven)], " ");
                File/write_all(Path/of_str("${path}"), Str/to_bytes(shown)));
        "#,
    );

    let written = String::from_utf8(written).expect("two counts are text");
    let (after_one, after_eleven) = written.split_once(' ').expect("two counts");
    assert_eq!(after_one, after_eleven);
}

/// A tree under the real host's temporary directory with symbolic links in it: `tree` holds `f` and `sub/g`, `tree/out` links to `outside`, a directory beside the tree holding `kept`, and `tree/sub/up` links back to `tree`; what a program whose `body` reads the three paths as `tree`, `outside` and `report` wrote to `report`, its paths relative to the root.
fn linked(name: &str, body: &str) -> String {
    let root = Temporary::new("host", name);
    for directory in ["tree/sub", "outside"] {
        std::fs::create_dir_all(root.join(directory)).expect("a directory of its own");
    }
    for file in ["tree/f", "tree/sub/g", "outside/kept"] {
        std::fs::write(root.join(file), "x").expect("a file of its own");
    }
    unix::fs::symlink(root.join("outside"), root.join("tree/out")).expect("a link out");
    unix::fs::symlink(root.join("tree"), root.join("tree/sub/up")).expect("a link up");
    let path = |name: &str| {
        root.join(name)
            .to_str()
            .expect("a UTF-8 temporary path")
            .to_string()
    };
    let (tree, outside, report) = (path("tree"), path("outside"), path("report"));
    let source = fill!(
        r#"
        use /std/{Str, List, Show, Io, Path, File, fs}
        def program() -> Io/Try(Io/Error, {}) =>
            let tree = Path/of_str("${tree}");
            let outside = Path/of_str("${outside}");
            let report = Path/of_str("${report}");
            ${body};
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(_) => Io/pure(())
            end;
        main()
        "#,
        tree,
        outside,
        report,
        body
    );

    run_text(&source, OsHost::with_args(vec![])).expect("expected result");

    let written = std::fs::read_to_string(&report).expect("the program wrote its report");
    written.replace(
        &format!("{}/", root.to_str().expect("a UTF-8 temporary path")),
        "",
    )
}

/// A walk lists a symbolic link and never follows it: a link to a directory beside the tree and a link back to the tree are each one entry, and the walk ends.
#[test]
fn a_walk_lists_a_link_and_never_follows_it() {
    let written = linked(
        "walk-links",
        r#"let walked = fs/walk(tree, (_) => Io/Try/pure(true))!;
            let () = File/write_all(report, Str/to_bytes(Str/join(List/map(walked, (p: Path) => Show/show(p)), ",")))!;
            Io/Try/pure(())"#,
    );

    assert_eq!(written, "tree/f,tree/out,tree/sub,tree/sub/g,tree/sub/up");
}

/// A link written with a slash at its end is, to a system, the directory it leads to: a removal handed one says that it is no directory, and that directory keeps what it holds. Written without, the link goes, and the directory keeps it still.
#[test]
fn a_removal_follows_a_link_by_no_spelling_of_it() {
    let written = linked(
        "remove-slashed",
        r#"let slashed = Io/Try/run(fs/remove_all(Path/join(tree, Path/of_str("out/"))))!;
            let refused = match slashed | success(_) => "removed" | failure(e) => Show/show(e) end;
            let held = fs/walk(outside, (_) => Io/Try/pure(true))!;
            let () = fs/remove_all(Path/join(tree, Path/of_str("out")))!;
            let kept = fs/walk(outside, (_) => Io/Try/pure(true))!;
            let left = fs/list(tree)!;
            File/write_all(report, Str/to_bytes(Str/join([refused, ..List/map(List/flatten([held, kept, left]), (p: Path) => Show/show(p))], " ")))"#,
    );

    assert_eq!(
        written,
        "tree/out/: it is not a directory outside/kept outside/kept f sub"
    );
}

/// Removing a tree removes a symbolic link in it as itself and nothing it names: the directory beside the tree, reached through a link inside it, keeps what it holds, and the link back to the tree ends no removal early.
#[test]
fn removing_a_tree_removes_a_link_in_it_and_not_what_it_names() {
    let written = linked(
        "remove-links",
        r#"let removed = Io/Try/run(fs/remove_all(tree))!;
            let answered = match removed | success(_) => "removed" | failure(e) => Show/show(e) end;
            let there = fs/exists(tree)!;
            let kept = fs/walk(outside, (_) => Io/Try/pure(true))!;
            File/write_all(report, Str/to_bytes(Str/join([answered, Show/show(there), ..List/map(kept, (p: Path) => Show/show(p))], " ")))"#,
    );

    assert_eq!(written, "removed false outside/kept");
}

/// Nothing is at a path that leads through a file, and asking says so on the system that answers a lookup there with a failure: the removal beside the questions is told of it.
#[test]
fn nothing_is_found_beneath_a_real_file() {
    let written = reported(
        "os-beneath-a-file",
        r#"
        def program() -> Io/Try(Io/Error, {}) =>
            let () = File/write_all(Path/of_str("${path}.file"), 0x[])!;
            let beneath = Path/of_str("${path}.file/x");
            let there = /std/fs/exists(beneath)!;
            let file = /std/fs/is_file(beneath)!;
            let directory = /std/fs/is_dir(beneath)!;
            let removed = Io/Try/run(/std/fs/remove_file(beneath))!;
            let why =
                match removed
                | failure(Io/Error { why = not_directory() }) => "not a directory"
                | _ => "another answer"
                end;
            let told = Str/join([/std/Bool/to_str(there), /std/Bool/to_str(file), /std/Bool/to_str(directory), why], " ");
            File/write_all(Path/of_str("${path}"), Str/to_bytes(told));
        "#,
    );

    assert_eq!(written, b"false false false not a directory");
}
