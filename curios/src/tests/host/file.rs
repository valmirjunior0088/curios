//! Opening, reading and writing a file, and the scope its handle lives inside — synchronous, and across a suspension through the stream witnesses.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

#[test]
fn read_all_reads_a_seeded_file() {
    let source = r#"
        use /std/{File, Path, Try, Io, Proc}
        let entry() -> /std/Io({}) =>
            match Try/run(File/read_all(Path/of_str("data.txt")))!
            | success(contents) => Io/bind(Try/run(Io/write(Proc/stdout, contents)), (_) => Io/pure(()))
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

// A path holding a NUL byte can name nothing, so each row that takes a path refuses it as invalid, `EINVAL`, as a child's argument holding one is, never as a failure the system gave no number; the same call at a path that is merely missing answers as the system does.
#[test]
fn a_path_holding_a_nul_byte_is_refused_as_invalid() {
    for (call, missing) in [
        ("File/read_all(${path})", "not_found"),
        ("File/write_all(${path}, 0x[0x61])", "done"),
        ("fs/list(${path})", "not_found"),
    ] {
        for (path, answer) in [
            ("Path/of_bytes(0x[0x61, 0x00, 0x62])", "other(22)"),
            ("Path/of_str(\"nope\")", missing),
        ] {
            let call = call.replace("${path}", path);
            let source = fill!(
                r#"
                use /std/{File, Path, Try, Io, Show, fs}
                let entry() -> Io({}) =>
                    match Try/run(${call})!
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
        use /std/{File, Path, Try, Io}
        let entry() -> /std/Io({}) =>
            match Try/run(File/read_all(Path/of_str("nope.txt")))!
            | success(_) => /std/print("contents")
            | failure(e) =>
                match e
                | not_found() => /std/print("not found")
                | permission_denied() => /std/print("denied")
                | already_exists() => /std/print("already exists")
                | connection_refused() => /std/print("connection refused")
                | tls() => /std/print("tls")
                | not_empty() => /std/print("not empty")
                | is_directory() => /std/print("is a directory")
                | not_directory() => /std/print("not a directory")
                | connection_reset() => /std/print("connection reset")
                | broken_pipe() => /std/print("broken pipe")
                | closed() => /std/print("closed")
                | wrote_nothing() => /std/print("wrote nothing")
                | unnumbered() => /std/print("unnumbered")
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
        use /std/{File, Path, Try, Io, Show}
        use /std/ops/{Monad}
        let entry() -> Io({}) =>
            Io/scope((s) =>
                let read =
                    Try/run(
                        Try/bind(File/open(s, Path/of_str("data.txt"), File/Mode/read()), (f) =>
                            let () = Io/close(f)!;
                            Io/read(f, 8)))!;
                Monad/lift(/std/print(match read | failure(e) => Show/show(e) | success(_) => "read" end)));
        entry()
        "#;

    let (system, io) = MockHost::builder()
        .files([("data.txt", "file contents")])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"closed");
}

/// A program whose scopes hold files: what each route a read might leave its scope by is written over.
fn opening(program: &str) -> Result<(), String> {
    typecheck(&fill!(
        r#"
        use /std/{Box, File, Io, Option, Path, Try}
        use /std/ops/{Monad}
        let opened(s: Io/Scope) -> Try(Io/Scoped(s), Io/Error, File(s)) =>
            File/open(s, Path/of_str("data.txt"), File/Mode/read());
        ${program}
        "#,
        program
    ))
}

// An action names the scope it runs in, so a read is no answer of the scope that closes its file; what the read answers is.
#[test]
fn a_read_is_no_answer_of_the_scope_its_file_is_open_in() {
    let answering = |answer: &str| {
        opening(&fill!(
            r#"
            let entry() -> Try(Io, Io/Error, {}) =>
                let _ = Try/scope((s) =>
                    let f = opened(s)!;
                    ${answer})!;
                Try/pure(());
            entry()
            "#,
            answer
        ))
    };

    assert_eq!(answering("Io/read(f, 8)"), Ok(()));
    let refused =
        answering("Monad/pure(Io/read(f, 8))").expect_err("a read leaves the scope of its file");
    assert!(refused.contains("binder out of scope"), "{refused}");
}

// A child of a scope outlives the scopes opened inside it, so it reads no file of theirs; a child of an inner scope reads a file of the outer one.
#[test]
fn a_child_reads_a_file_of_its_own_scope_or_of_one_around_it() {
    let reading = |opener: &str, reader: &str| {
        opening(&fill!(
            r#"
            Try/scope((outer) =>
                Try/inside(outer, (inner) =>
                    let f = Monad/lift(opened(${opener}))!;
                    let _ = Io/Scope/spawn(${reader}, Try/run(Io/read(f, 8)))!;
                    Try/pure(())))
            "#,
            opener,
            reader
        ))
    };

    assert_eq!(reading("outer", "inner"), Ok(()));
    assert_eq!(reading("inner", "inner"), Ok(()));
    let refused = reading("inner", "outer")
        .expect_err("a child of the outer scope reads a file of the inner");
    assert!(
        refused.contains("nothing discharged `Io/Scope/Outlives(inner, outer)`"),
        "{refused}"
    );
}

// A scope stored beside its file leaves with it, and is then no scope the reader runs in: the file is not read there, and what was stored may still be looked at.
#[test]
fn a_scope_stored_beside_its_file_lets_it_be_read_in_no_other() {
    let using = |used: &str| {
        opening(&fill!(
            r#"
            let Kept: Type = Option({s: Io/Scope, f: File(s)});
            let store(s: Io/Scope, kept: Box(Kept)) -> Try(Io/Scoped(s), Io/Error, {}) =>
                let f = opened(s)!;
                Monad/lift(Box/set(kept, Option/some((s, f))));
            let look(other: Io/Scope, kept: Box(Kept)) -> Try(Io/Scoped(other), Io/Error, {}) =>
                let held = Box/get(kept)!;
                match held
                | none() => Try/pure(())
                | some((s, f)) =>
                    ${used}
                    Try/pure(())
                end;
            let entry() -> Try(Io, Io/Error, {}) =>
                let kept = Box/new(@Kept, Option/none())!;
                let () = Try/scope((s) => store(s, kept))!;
                Try/scope((other) => look(other, kept));
            entry()
            "#,
            used
        ))
    };

    assert_eq!(using("let _ = Box/get(kept)!;"), Ok(()));
    let refused = using("let _ = Monad/lift(Io/read(f, 8))!;")
        .expect_err("a stored file is read in another scope");
    assert!(refused.contains("Io/Scope/Outlives("), "{refused}");
}

/// A file read as text is its text, and one whose bytes are not text is refused with the length of their longest prefix that is.
#[test]
fn read_all_text_answers_text_and_refuses_bytes_that_are_none() {
    for (contents, said) in [
        (&b"caf\xc3\xa9"[..], "caf\u{e9}"),
        (&b"ab\xffcd"[..], "not_text(2)"),
    ] {
        let source = r#"
            use /std/{File, Path, Show, Try, Io, print}
            let entry() -> /std/Io({}) =>
                match Try/run(File/read_all_text(Path/of_str("data.txt")))!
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
        use /std/{File, Path, Try, Io}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            match Try/run(Try/scope((s) => let f = File/open(s, Path/of_str("out.txt"), File/Mode/write())!; Monad/lift(Io/write(f, /std/Str/to_bytes("written")))))!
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
        use /std/{File, Path, Try, Io}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            let opening(s: Io/Scope) -> Io/Within(s, {}) =>
                let opened = Try/run(File/open(s, Path/of_str("out.txt"), File/Mode/write()))!;
                Monad/lift(/std/print(match opened | success(_) => "opened" | failure(_) => "error" end));
            Io/scope((s) => Io/Scope/defer(s, (_) => opening(s)));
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
        use /std/{File, Path, Str, Bytes, Try, Io, Proc}
        let entry() -> /std/Io({}) =>
            let bytes = Try/run(Try/scope((s) =>
                let f = File/open(s, Path/of_str("lines.txt"), File/Mode/read())!;
                let c = Io/read(f, 1024)!;
                Try/pure(match c | bytes(b, @_) => b | ended() => 0x[] end)))!;
            match bytes
            | success(b) => Io/bind(Try/run(Io/write(Proc/stdout, b)), (_) => Io/pure(()))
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
        use /std/{File, Path, Str, Bytes, Try, Io, Proc}
        let program: Try(Io, Io/Error, Bytes) =
            Try/scope((s) =>
                let f = File/open(s, Path/of_str("lines.txt"), File/Mode/read())!;
                let _ = Io/yield()!;
                let c = Io/read(f, 1024)!;
                Try/pure(match c | bytes(b, @_) => b | _ => 0x[] end));
        let main() -> Io({}) =>
            let r = Try/run(program)!;
            match r
            | success(b) => Io/bind(Try/run(Io/write(Proc/stdout, b)), (_) => Io/pure(()))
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
        use /std/{File, Path, Try, Io, Str, Show}
        use /std/ops/{Monad}
        let made() -> /std/Io(Str) =>
            match Try/run(Try/scope((s) => let f = File/open(s, Path/of_str("lock"), File/Mode/create())!; Monad/lift(Io/write(f, Str/to_bytes("first")))))!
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
    assert_eq!(io.output(), b"made already_exists");
    assert_eq!(io.file(b"lock"), Some(b"first".to_vec()));
}

/// A file a program keeps open while it allocates past several collections is the file it opened: its handle is a reference the collector moves with everything else the program holds.
#[test]
fn a_file_kept_open_across_collections_is_still_its_own() {
    let source = r#"
        use /std/{File, Path, Try, Io, List, Nat, Proc}
        use /std/ops/{Monad}
        let churn(n: Nat, kept: List(Nat)) -> Io(Nat) =>
            match n
            | 0 => Io/pure(List/length(kept))
            | k + 1 =>
                let () = Io/yield()!;
                churn(k, List/map([n, k, n, k, n, k, n, k], (m: Nat) => m + 1))
            end;
        let said(c: Io/Chunk) -> Try(Io, Io/Error, {}) =>
            match c | bytes(b, @_) => Io/write(Proc/stdout, b) | ended() => Try/pure(()) end;
        let body(s: Io/Scope) -> Try(Io/Scoped(s), Io/Error, {}) =>
            let one = File/open(s, Path/of_str("one"), File/Mode/read())!;
            let two = File/open(s, Path/of_str("two"), File/Mode/read())!;
            let _ = churn(400000, [])!;
            let a = Io/read(one, 16)!;
            let b = Io/read(two, 16)!;
            let () = said(a)!;
            Monad/lift(said(b));
        let entry() -> Io({}) =>
            match Try/run(Try/scope(body))!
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
