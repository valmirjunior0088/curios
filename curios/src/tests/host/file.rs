//! Opening, reading and writing a file, and the scope its handle lives inside — synchronous, and across a suspension through the stream witnesses.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

#[test]
fn read_all_reads_a_seeded_file() {
    let source = r#"
        use /std/{File, Path, Io, Proc}
        let entry() -> /std/Io({}) =>
            match Io/Try/run(File/read_all(Path/of_str("data.txt")))!
            | success(contents) => Io/bind(Io/Try/run(Io/write(Proc/stdout, contents)), (_) => Io/pure(()))
            | failure(_) => /std/print("error")
            end;
        entry()
        "#;

    let (system, io) = MockHost::builder()
        .files([("data.txt", "file contents")])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"file contents");
}

// A path holding a zero byte can name nothing, so each row that takes a path refuses it by that name and asks the system nothing; the same call at a path that is merely missing answers as the system does.
#[test]
fn a_path_holding_a_zero_byte_is_told_so() {
    for (call, missing) in [
        ("File/read_all(${path})", "nope: nothing is there"),
        ("File/write_all(${path}, 0x[0x61])", "done"),
        ("fs/list(${path})", "nope: nothing is there"),
    ] {
        for (path, answer) in [
            (
                "Path/of_bytes(0x[0x61, 0x00, 0x62])",
                "a\0b: what was handed over holds a zero byte, which no system takes",
            ),
            ("Path/of_str(\"nope\")", missing),
        ] {
            let call = call.replace("${path}", path);
            let source = fill!(
                r#"
                use /std/{File, Path, Io, Show, fs}
                let entry() -> Io({}) =>
                    match Io/Try/run(${call})!
                    | failure(e) => /std/print(Show/show(e))
                    | success(_) => /std/print("done")
                    end;
                entry()
                "#,
                call
            );

            assert_eq!(run(&source), answer.as_bytes(), "{call}");
        }
    }
}

#[test]
fn read_all_of_a_missing_path_is_not_found() {
    let source = r#"
        use /std/{File, Path, Io}
        let entry() -> /std/Io({}) =>
            match Io/Try/run(File/read_all(Path/of_str("nope.txt")))!
            | success(_) => /std/print("contents")
            | failure(e) =>
                match e.why
                | not_found() => /std/print("not found")
                | permission_denied() => /std/print("denied")
                | already_exists() => /std/print("already exists")
                | connection_refused() => /std/print("connection refused")
                | tls() => /std/print("tls")
                | certificate_not_current() => /std/print("certificate not current")
                | certificate_for_another() => /std/print("certificate for another")
                | certificate_untrusted() => /std/print("certificate untrusted")
                | not_empty() => /std/print("not empty")
                | is_directory() => /std/print("is a directory")
                | not_directory() => /std/print("not a directory")
                | connection_reset() => /std/print("connection reset")
                | broken_pipe() => /std/print("broken pipe")
                | closed() => /std/print("closed")
                | wrote_nothing() => /std/print("wrote nothing")
                | unnumbered() => /std/print("unnumbered")
                | disk_full() => /std/print("disk full")
                | too_many_files() => /std/print("too many files")
                | address_in_use() => /std/print("address in use")
                | timed_out() => /std/print("timed out")
                | unreachable() => /std/print("unreachable")
                | read_only_disk() => /std/print("read only disk")
                | lookup_failed() => /std/print("lookup failed")
                | no_terminal() => /std/print("no terminal")
                | zero_byte() => /std/print("zero byte")
                | unnamed_variable() => /std/print("unnamed variable")
                | speed_not_taken() => /std/print("speed not taken")
                | frame_not_taken() => /std/print("frame not taken")
                | unnamed_directory() => /std/print("unnamed directory")
                | address_not_here() => /std/print("address not here")
                | in_use() => /std/print("in use")
                | on_another_disk() => /std/print("on another disk")
                | name_too_long() => /std/print("name too long")
                | links_in_a_circle() => /std/print("links in a circle")
                | no_address_free() => /std/print("no address free")
                | no_more_processes() => /std/print("no more processes")
                | too_long() => /std/print("too long")
                | not_text(_) => /std/print("not text")
                | invalid_reply() => /std/print("invalid reply")
                | other(_) => /std/print("other")
                end
            end;
        entry()
        "#;

    assert_eq!(run(source), b"not found");
}

/// A file closed by hand is still the scope's, so a read after the close is accepted, and told the file is closed, never that a path names nothing.
#[test]
fn a_file_read_after_it_is_closed_by_hand_is_closed() {
    let source = r#"
        use /std/{File, Path, Io, Show}
        use /std/ops/{Monad}
        let entry() -> Io({}) =>
            Io/scope((s) =>
                let read =
                    Io/Try/run(
                        Io/Try/bind(File/open(s, Path/of_str("data.txt"), File/Mode/read()), (f) =>
                            let () = Io/close(f)!;
                            Io/read(f, 8)))!;
                Monad/lift(/std/print(match read | failure(e) => Show/show(e) | success(_) => "read" end)));
        entry()
        "#;

    let (system, io) = MockHost::builder()
        .files([("data.txt", "file contents")])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"it is closed");
}

/// A file read as text is its text, and one whose bytes are not text is refused with the length of their longest prefix that is.
#[test]
fn read_all_text_answers_text_and_refuses_bytes_that_are_none() {
    for (contents, said) in [
        (&b"caf\xc3\xa9"[..], "caf\u{e9}"),
        (
            &b"ab\xffcd"[..],
            "data.txt: it is not text from byte offset 2",
        ),
    ] {
        let source = r#"
            use /std/{File, Path, Show, Io, print}
            let entry() -> /std/Io({}) =>
                match Io/Try/run(File/read_all_text(Path/of_str("data.txt")))!
                | success(text) => print(text)
                | failure(why) => print(Show/show(why))
                end;
            entry()
            "#;

        let (system, io) = MockHost::builder().files([("data.txt", contents)]).build();
        run_text(source, system).expect("expected result");
        assert_eq!(String::from_utf8_lossy(&io.output()), said);
    }
}

#[test]
fn a_file_opened_to_write_persists_through_its_scopes_close() {
    let source = r#"
        use /std/{File, Path, Io}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            match Io/Try/run(Io/Try/scope((s) => let f = File/open(s, Path/of_str("out.txt"), File/Mode/write())!; Io/write(f, /std/Str/to_bytes("written"))))!
            | success(_) => /std/print("ok")
            | failure(_) => /std/print("error")
            end;
        entry()
        "#;

    let (system, io) = MockHost::builder().build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"ok");
    assert_eq!(io.file(b"out.txt"), Some(b"written".to_vec()));
}

// A scope's releases run once it has ended, so a file one of them opens into it is closed by the open's own release as it is deferred: the open still answers, and the host is left holding nothing, where an ended scope once filed a release nothing ran.
#[test]
fn a_file_a_release_opens_into_its_scope_is_closed_as_it_is_opened() {
    let source = r#"
        use /std/{File, Path, Io}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            let opening(s: Io/Scope) -> Io({}) =>
                let opened = Io/Try/run(File/open(s, Path/of_str("out.txt"), File/Mode/write()))!;
                Monad/lift(/std/print(match opened | success(_) => "opened" | failure(_) => "error" end));
            Io/scope((s) =>
                let _ = Io/defer(s, opening(s))!;
                Io/pure(()));
        entry()
        "#;

    let (system, io) = MockHost::builder().build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"opened");
    assert_eq!(io.held(), Vec::<&str>::new());
}

// A read inside the scope is synchronous, a `Try` region over `Io` sequencing an `Io` action through the identity edge, and the scope closes the file after the body's answer.
#[test]
fn read_pulls_bytes_inside_the_scope() {
    let source = r#"
        use /std/{File, Path, Str, Bytes, Io, Proc}
        let entry() -> /std/Io({}) =>
            let bytes = Io/Try/run(Io/Try/scope((s) =>
                let f = File/open(s, Path/of_str("lines.txt"), File/Mode/read())!;
                let c = Io/read(f, 1024)!;
                Io/Try/pure(match c | bytes(b, @_) => b | ended() => 0x[] end)))!;
            match bytes
            | success(b) => Io/bind(Io/Try/run(Io/write(Proc/stdout, b)), (_) => Io/pure(()))
            | failure(_) => /std/print("error")
            end;
        entry()
        "#;

    let (system, io) = MockHost::builder()
        .files([("lines.txt", "first\nsecond\n")])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"first\nsecond\n");
}

// The same scope over a body that suspends: the file reads through its stream witness after the body yields, and the close rides the suspension, so it is owed to whoever advances the body rather than to the body reaching its end.
#[test]
fn a_scoped_file_reads_through_its_stream_witness_across_a_suspension() {
    let source = r#"
        use /std/{File, Path, Str, Bytes, Io, Proc}
        let program: Io/Try(Io/Error, Bytes) =
            Io/Try/scope((s) =>
                let f = File/open(s, Path/of_str("lines.txt"), File/Mode/read())!;
                let _ = Io/yield()!;
                let c = Io/read(f, 1024)!;
                Io/Try/pure(match c | bytes(b, @_) => b | _ => 0x[] end));
        let main() -> Io({}) =>
            let r = Io/Try/run(program)!;
            match r
            | success(b) => Io/bind(Io/Try/run(Io/write(Proc/stdout, b)), (_) => Io/pure(()))
            | failure(_) => /std/print("error")
            end;
        main()
        "#;

    let (system, io) = MockHost::builder()
        .files([("lines.txt", "first\nsecond\n")])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"first\nsecond\n");
}

/// A file opened to create is one nothing was at: the first open writes it, and a second at the same path is refused with `already_exists`, the first one's contents kept.
#[test]
fn a_file_opened_to_create_refuses_a_path_something_is_at() {
    let source = r#"
        use /std/{File, Path, Io, Str, Show}
        use /std/ops/{Monad}
        let made() -> /std/Io(Str) =>
            match Io/Try/run(Io/Try/scope((s) => let f = File/open(s, Path/of_str("lock"), File/Mode/create())!; Io/write(f, Str/to_bytes("first"))))!
            | success(_) => Io/pure("made")
            | failure(e) => Io/pure(Show/show(e))
            end;
        let entry() -> /std/Io({}) =>
            let first = made()!;
            let second = made()!;
            /std/print(Str/join([first, second], " "));
        entry()
        "#;

    let (system, io) = MockHost::builder().build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"made lock: something is there already");
    assert_eq!(io.file(b"lock"), Some(b"first".to_vec()));
}

/// A file a program keeps open while it allocates past several collections is the file it opened: its handle is a reference the collector moves with everything else the program holds.
#[test]
fn a_file_kept_open_across_collections_is_still_its_own() {
    let source = r#"
        use /std/{File, Path, Io, List, Nat, Proc}
        use /std/ops/{Monad}
        let churn(n: Nat, kept: List(Nat)) -> Io(Nat) =>
            match n
            | 0 => Io/pure(List/length(kept))
            | k + 1 =>
                let () = Io/yield()!;
                churn(k, List/map([n, k, n, k, n, k, n, k], (m: Nat) => m + 1))
            end;
        let said(c: Io/Chunk) -> Io/Try(Io/Error, {}) =>
            match c | bytes(b, @_) => Io/write(Proc/stdout, b) | ended() => Io/Try/pure(()) end;
        let body(s: Io/Scope) -> Io/Try(Io/Error, {}) =>
            let one = File/open(s, Path/of_str("one"), File/Mode/read())!;
            let two = File/open(s, Path/of_str("two"), File/Mode/read())!;
            let _ = churn(400000, [])!;
            let a = Io/read(one, 16)!;
            let b = Io/read(two, 16)!;
            let () = said(a)!;
            said(b);
        let entry() -> Io({}) =>
            match Io/Try/run(Io/Try/scope(body))!
            | success(()) => Io/pure(())
            | failure(_) => /std/print("error")
            end;
        entry()
        "#;

    let compiled = compile(source).expect("the program compiles");
    let (system, io) = MockHost::builder()
        .files([("one", "first"), ("two", "second")])
        .build();
    let (ended, collected) = collected(|| compiled.run(system, ForeignBindings::empty()));
    assert_eq!(ended.map_err(|stop| stop.to_string()), Ok(0));
    assert!(collected.collections >= 2, "{}", collected.collections);
    assert_eq!(io.output(), b"firstsecond");
    assert_eq!(io.held(), Vec::<&str>::new());
}

/// A file goes the ways its mode opens it: a structure holds one opened to write as the `Sink` it is, a function takes one opened to read as a `Source`, one opened both ways is written and read, and a mode met as the program runs is matched, each arm with the type its mode gives.
#[test]
fn a_file_goes_the_ways_its_mode_opens_it() {
    let source = r#"
        use /std/{Str, Path, File, Io, Proc}
        use /std/File/{Mode}
        struct State: Type { log: File/Sink }
        let note(state: State, text: Str) -> Io/Try(Io/Error, {}) =>
            Io/write(state.log, Str/to_bytes(text));
        let put(s: Io/Scope, path: Path, mode: Mode) -> Io/Try(Io/Error, {}) =>
            let f = File/open(s, path, mode)!;
            match mode
            | read() => Io/Try/pure(())
            | write() | append() | create() | create_private() => Io/write(f, Str/to_bytes("|more"))
            | read_write() =>
                let _ = Io/read(f, 64)!;
                Io/write(f, Str/to_bytes("|both"))
            end;
        let told(from: File/Source) -> Io/Try(Io/Error, {}) => Io/copy(from, Proc/stdout);
        let program() -> Io/Try(Io/Error, {}) =>
            let path = Path/of_str("log.txt");
            Io/Try/scope((s) =>
                let log = File/open(s, path, Mode/write())!;
                let () = note(State { log = log }, "noted")!;
                let () = put(s, path, Mode/append())!;
                let () = put(s, path, Mode/read())!;
                let () = put(s, path, Mode/read_write())!;
                let from = File/open(s, path, Mode/read())!;
                told(from));
        program()
        "#;

    let (system, io) = MockHost::builder().build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"noted|more|both");
}

/// The report on a function handed a scope and a mode whose body is `body`.
fn refused(body: &str) -> String {
    error(&fill!(
        r#"
        use /std/{File, Path, Io}
        let put(s: Io/Scope, mode: File/Mode) -> Io/Try(Io/Error, {}) =>
            ${body};
        /std/print("unreachable")
        "#,
        body
    ))
}

/// A file used against the mode it was opened in is refused where it is used, by the mode its author wrote and the type it gives. A temporary file, opened to write, is one no read takes.
#[test]
fn a_file_used_against_the_mode_it_was_opened_in_is_refused() {
    for (body, wanted) in [
        (
            r#"let f = File/open(s, Path/of_str("a"), File/Mode/read())!; Io/write(f, 0x[0x61])"#,
            "`Io/Write(File/Opened(File/Mode/read()))`, which reduces to `Io/Write(File/Source)`",
        ),
        (
            r#"let f = File/open(s, Path/of_str("a"), File/Mode/append())!; let _ = Io/read(f, 8)!; Io/Try/pure(())"#,
            "`Io/Read(File/Opened(File/Mode/append()))`, which reduces to `Io/Read(File/Sink)`",
        ),
        (
            r#"let t = File/temp(s, "run-")!; let _ = Io/read(t.file, 8)!; Io/Try/pure(())"#,
            "`Io/Read(File/Sink)`",
        ),
    ] {
        let report = refused(body);
        assert!(
            report.contains(&format!("no witness\n│  wanted: {wanted}\n")),
            "{report}"
        );
    }
}

/// A mode met as the program runs says nothing of the file until it is matched: a write is refused in the arm of a mode that reads, and outside every arm.
#[test]
fn a_file_of_a_mode_not_known_is_written_in_an_arm_that_says_it_may_be() {
    for (rest, wanted) in [
        (
            "match mode
            | read() => Io/write(f, 0x[0x61])
            | write() | append() | create() | create_private() | read_write() => Io/Try/pure(())
            end",
            "which reduces to `Io/Write(File/Source)`\n",
        ),
        (
            "Io/write(f, 0x[0x61])",
            "`File/Opened(mode)` depends on `mode`, so `match` on `mode` and name its case\n",
        ),
    ] {
        let report = refused(&fill!(
            r#"let f = File/open(s, Path/of_str("a"), mode)!; ${rest}"#,
            rest
        ));
        assert!(
            report.contains("no witness") && report.contains(wanted),
            "{report}"
        );
    }

    // One chosen by a `match` names what that takes apart, which is what says which mode it is.
    let report = refused(
        r#"let picked = match mode | read() => File/Mode/append() | _ => File/Mode/write() end;
            let f = File/open(s, Path/of_str("a"), picked)!;
            Io/write(f, 0x[0x61])"#,
    );
    assert!(
        report.contains("no witness")
            && report.contains("so `match` on `mode` and name its case\n"),
        "{report}"
    );
}
