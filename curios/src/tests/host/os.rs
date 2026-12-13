//! The few programs that run against the real host rather than a scripted one: what they assert is that the scheduler's park-poll-resume path works over a descriptor the certifier decides on, how the filesystem's symbolic links are read, which the scripted disk holds none of, and that a host handed its standard streams runs a program over them in the test's own process. A program reports through a file the test reads back, or through the streams the test hands its host.

use {
    crate::test_support::*,
    curios_common::{fill, test_support::*},
    curios_native::OsHost,
    std::{
        io::{Read, Write},
        os::unix,
    },
};

// A program the real host runs in the test's process over pipes it was handed reads and writes those pipes: what was fed to its input is copied to its output, and its error is left empty.
#[test]
fn a_program_reads_and_writes_the_streams_its_host_was_handed() {
    let source = r#"
        use /std/{Io, Try, Proc}
        use /std/Io/{Chunk}

        let copy() -> Io({}) =>
            let c = Try/run(Io/read(Proc/stdin, 4096))!;
            match c
            | success(bytes(bytes, @_)) =>
                let _ = Try/run(Io/write(Proc/stdout, bytes))!;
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

// A child's piped outputs are drained side by side, and its input written beside them: the pipe answers would-block until the child writes, the reader suspends on a watch, the host's wait wakes it, and everything joins before the child is reaped. `/bin/echo` and `/bin/cat` are present on both release targets; `cat` writes back what it was fed and exits at the end of its input, which only finishing the input gives it.
#[test]
fn run_drains_a_real_child_through_the_scheduler() {
    let root = Temporary::new("host", "os-report");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let source = fill!(
        r#"
        use /std/{Str, Bytes, Option, Result, Show, Try, Io, Path, File, Proc}
        let text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        let program() -> Try(Io, Io/Error, {}) =>
            let e = Proc/run(Proc/new("/bin/echo", ["hi"]), 0x[])!;
            let c = Proc/run(Proc/new("/bin/cat", []), Str/to_bytes("fed"))!;
            let first = Str/flatten([text(e.stdout), ":", Show/show(e.exit)]);
            let second = Str/flatten([text(c.stdout), ":", Show/show(c.exit)]);
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/flatten([first, "|", second])));
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
        use /std/{Show, Try, Io, Path, File, Proc}
        let program() -> Try(Io, Io/Error, {}) =>
            let e = Proc/run(Proc/of_bytes(Path/of_str("/bin/echo"), [0x[0xFF, 0x61]]), 0x[])!;
            File/write_all(Path/of_str("${path}"), e.stdout);
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
        use /std/{Str, Option, Show, Try, Io, Path, File, Proc}
        let program() -> Try(Io, Io/Error, {}) =>
            let echo = Proc { ..Proc/new("/bin/echo", []), stdout = Proc/Stdio/null() };
            let here = Proc/status(echo)!;
            let nowhere = Try/run(Proc/status(Proc { ..echo, cwd = Option/some(Path/of_str("")) }))!;
            let shown = match nowhere | success(e) => Show/show(e) | failure(e) => Show/show(e) end;
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/join([Show/show(here), shown], " ")));
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
    assert_eq!(written, b"exited(0) not_found");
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
        use /std/{Str, List, Show, Try, Io, Path, File, fs}
        let made(name: Str) -> Try(Io, Io/Error, Str) =>
            let r = Try/run(fs/create_dir_all(Path/of_str(Str/concat("${base}/", name))))!;
            Try/pure(match r | success(_) => "ok" | failure(e) => Show/show(e) end);
        let program() -> Try(Io, Io/Error, {}) =>
            let through = made("g/./h")!;
            let ended = made("u/v/")!;
            let again = made("u/v")!;
            let over = made("file")!;
            let beneath = made("file/w")!;
            File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/join([through, ended, again, over, beneath], " ")));
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
    assert_eq!(written, "ok ok ok already_exists not_directory");
    assert!(root.join("g/h").is_dir() && root.join("u/v").is_dir());
    assert_eq!(
        std::fs::read_to_string(root.join("file")).expect("the file"),
        "kept"
    );
}

/// The children the programs below wait on and write to, each through the stream its pipe gives, and a mebibyte of `a` to write: past what a pipe holds, so a write to a child that has not read yet waits.
const PIPED: &str = r#"
    use /std/{Nat, Bytes, Str, Option, Result, Show, Try, Io, Path, File, Proc}
    use /std/time/{Duration}
    let grown(b: Bytes, n: Nat) -> Bytes => match n | 0 => b | m + 1 => grown(0x[..b, ..b], m) end;
    let mebibyte: Bytes = grown(0x[0x61], 20);
    let started(s: Io/Scope, script: Str, stdin: Proc/Stdio, stdout: Proc/Stdio) -> Try(Io, Io/Error, Proc/Child(stdin, stdout, Proc/Stdio/inherit())) =>
        Proc/Child/spawn(s, Proc { ..Proc/new("/bin/sh", ["-c", script]), stdin = stdin, stdout = stdout });
    let cut(@A: Type, timed: Option(A)) -> Str => match timed | none() => "cut" | some(_) => "whole" end;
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
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
        let program() -> Try(Io, Io/Error, {}) =>
            Try/scope((s) =>
                let c = started(s, "sleep 0.5; cat", Proc/Stdio/piped(), Proc/Stdio/piped())!;
                let into = Proc/Child/stdin(c);
                let back = Proc/Child/stdout(c);
                let echo = Io/Reader/within(back, 2097152)!;
                let writes() -> Try(Io, Io/Error, Str) =>
                    let timed = Io/timeout(Duration/of_millis(10), Try/run(Io/write(into, mebibyte)))!;
                    let () = Io/write(into, Str/to_bytes("END"))!;
                    let () = Io/finish(into)!;
                    Try/pure(cut(timed));
                let (how, echoed) = Try/both(writes(), Io/Reader/rest(echo))!;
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
        let program() -> Try(Io, Io/Error, {}) =>
            Try/scope((s) =>
                let source = started(s, "head -c 1048576 /dev/zero", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let sink = started(s, "sleep 0.5; wc -c", Proc/Stdio/piped(), Proc/Stdio/piped())!;
                let from = Proc/Child/stdout(source);
                let into = Proc/Child/stdin(sink);
                let timed = Io/timeout(Duration/of_millis(10), Try/run(Io/copy(from, into)))!;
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
        let program() -> Try(Io, Io/Error, {}) =>
            Try/scope((s) =>
                let c = started(s, "sleep 0.3", Proc/Stdio/piped(), Proc/Stdio/null())!;
                let into = Proc/Child/stdin(c);
                let timed = Io/timeout(Duration/of_millis(10), Try/run(Io/write(into, mebibyte)))!;
                let () = Io/sleep(Duration/of_millis(800))!;
                let flushed = Try/run(Io/flush(into))!;
                let answered = match flushed | success(()) => "flushed" | failure(e) => Show/show(e) end;
                File/write_all(Path/of_str("${path}"), Str/to_bytes(Str/flatten([cut(timed), "|", answered]))));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "cut|broken_pipe");
}

// A reader's `rest` a timeout cuts between two arrivals keeps what it read in the reader, so run again it answers both. A read to the end that held what it read at the wait, as `read_all` did, lost the first arrival and answered the second alone.
#[test]
fn a_rest_a_timeout_cuts_loses_nothing() {
    let written = reported(
        "rest-cut",
        r#"
        let program() -> Try(Io, Io/Error, {}) =>
            Try/scope((s) =>
                let c = started(s, "printf abc; sleep 0.3; printf def", Proc/Stdio/null(), Proc/Stdio/piped())!;
                let out = Proc/Child/stdout(c);
                let r = Io/Reader/new(out)!;
                let timed = Io/timeout(Duration/of_millis(100), Try/run(Io/Reader/rest(r)))!;
                let read = Io/Reader/rest(r)!;
                File/write_all(Path/of_str("${path}"), 0x[..Str/to_bytes(cut(timed)), ..Str/to_bytes("|"), ..read]));
        "#,
    );

    assert_eq!(String::from_utf8_lossy(&written), "cut|abcdef");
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
        use /std/{Str, List, Show, Try, Io, Path, File, fs}
        let program() -> Try(Io, Io/Error, {}) =>
            let tree = Path/of_str("${tree}");
            let outside = Path/of_str("${outside}");
            let report = Path/of_str("${report}");
            ${body};
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
        r#"let walked = fs/walk(tree)!;
            let () = File/write_all(report, Str/to_bytes(Str/join(List/map(walked, (p: Path) => Show/show(p)), ",")))!;
            Try/pure(())"#,
    );

    assert_eq!(written, "tree/f,tree/out,tree/sub,tree/sub/g,tree/sub/up");
}

/// Removing a tree removes a symbolic link in it as itself and nothing it names: the directory beside the tree, reached through a link inside it, keeps what it holds, and the link back to the tree ends no removal early.
#[test]
fn removing_a_tree_removes_a_link_in_it_and_not_what_it_names() {
    let written = linked(
        "remove-links",
        r#"let removed = Try/run(fs/remove_all(tree))!;
            let answered = match removed | success(_) => "removed" | failure(e) => Show/show(e) end;
            let there = fs/exists(tree)!;
            let kept = fs/walk(outside)!;
            File/write_all(report, Str/to_bytes(Str/join([answered, Show/show(there), ..List/map(kept, (p: Path) => Show/show(p))], " ")))"#,
    );

    assert_eq!(written, "removed false outside/kept");
}
