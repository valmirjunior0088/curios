//! The filesystem through `/std/fs`: what is at a path, listing, making, moving and removing, and the whole-file twins, against a scripted tree — every call a `Try` over `Io`, so a failure the test does not expect ends the program with its name.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

/// A scripted tree: two files under `data`, one of them a level down, so `data` and `data/sub` exist without being named.
fn seeded() -> (MockHost, MockIo) {
    MockHost::builder()
        .files([("data/a.txt", "aaa"), ("data/sub/b.txt", "b")])
        .build()
}

/// The `Str` a program's `Try` region computes, printed once at the tail; a failure that escapes the region prints as its name instead.
fn program(body: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Bytes, Nat, Bool, List, Option, Result, Show, Io, Path, File, fs, Proc}
        def show_unit(r: Result(Io/Error, {})) -> Str =>
            match r | success(_) => "ok" | failure(e) => Show/show(e) end;
        def text(b: Bytes) -> Str =>
            Result/unwrap_or(Str/try_of_bytes(b), "?");
        def program() -> Io/Try(Io/Error, Str) =>
            ${body};
        def entry() -> /std/Io({}) =>
            match Io/Try/run(program())!
            | failure(e) => /std/print(Show/show(e))
            | success(s) => /std/print(s)
            end;
        entry()
        "#,
        body
    )
}

// `exists`, `is_dir` and `is_file` read `not_found` as `false`; `list` hands back the names as paths in byte order; removing a directory that has entries is `not_empty`, caught at its own `run`; a file's size comes back through the envelope as `some(3)`.
#[test]
fn a_seeded_tree_is_inspected_listed_and_refused_removal_while_full() {
    let source = program(
        r#"
            let a = fs/exists(Path/of_str("data"))!;
            let b = fs/is_dir(Path/of_str("data"))!;
            let c = fs/is_file(Path/of_str("data/a.txt"))!;
            let d = fs/exists(Path/of_str("nope"))!;
            let names = fs/list(Path/of_str("data"))!;
            let listed = Str/join(List/map(names, (n: Path) => Show/show(n)), ",");
            let rm = Io/Try/run(fs/remove_dir(Path/of_str("data")))!;
            let m = fs/stat(Path/of_str("data/a.txt"))!;
            let size = Str/flatten([Show/show(m.kind), " ", Show/show(m.size)]);
            Io/Try/pure(Str/join([Bool/to_str(a), Bool/to_str(b), Bool/to_str(c), Bool/to_str(d), listed, show_unit(rm), size], " "))
        "#,
    );

    let (host, io) = seeded();
    run_text(&source, host).expect("expected result");
    assert_eq!(
        io.output(),
        b"true true true false a.txt,sub data: the directory is not empty file 3"
    );
}

// The rewriting surface end to end: `create_dir_all` makes every prefix, `write_all`/`read_all` round-trip a file inside it, `rename` moves the directory with its contents, `remove_all` takes the tree down, and `cwd` is the host's.
#[test]
fn directories_are_made_moved_and_removed_whole() {
    let source = program(
        r#"
            let _ = fs/create_dir_all(Path/of_str("x/y/z"))!;
            let made = fs/is_dir(Path/of_str("x/y/z"))!;
            let _ = File/write_all(Path/of_str("x/y/z/f.txt"), Str/to_bytes("hi"))!;
            let back = File/read_all(Path/of_str("x/y/z/f.txt"))!;
            let _ = fs/rename(Path/of_str("x/y"), Path/of_str("x/w"))!;
            let moved = fs/is_file(Path/of_str("x/w/z/f.txt"))!;
            let _ = fs/remove_all(Path/of_str("x"))!;
            let gone = fs/exists(Path/of_str("x"))!;
            let here = Proc/cwd()!;
            Io/Try/pure(Str/join([Bool/to_str(made), text(back), Bool/to_str(moved), Bool/to_str(gone), Show/show(here)], " "))
        "#,
    );

    let (host, io) = MockHost::builder().cwd("/work").build();
    run_text(&source, host).expect("expected result");
    assert_eq!(io.output(), b"true hi true false /work");
    assert_eq!(io.file(b"x/w/z/f.txt"), None);
}

// `create_dir_all` under a prefix that already exists leaves it as it is and makes the rest, and made twice it is `ok` twice.
#[test]
fn create_dir_all_keeps_an_existing_prefix_and_is_idempotent() {
    let source = program(
        r#"
            let _ = fs/create_dir_all(Path/of_str("data/sub/new/deep"))!;
            let again = Io/Try/run(fs/create_dir_all(Path/of_str("data/sub/new/deep")))!;
            let made = fs/is_dir(Path/of_str("data/sub/new/deep"))!;
            let kept = fs/is_file(Path/of_str("data/sub/b.txt"))!;
            Io/Try/pure(Str/join([show_unit(again), Bool/to_str(made), Bool/to_str(kept)], " "))
        "#,
    );

    let (host, io) = seeded();
    run_text(&source, host).expect("expected result");
    assert_eq!(io.output(), b"ok true true");
}

// Four status codes, each told apart by `Show(Io/Error)` at its own `run`: a file operation on a directory, a directory operation on a file, a listing of nothing, and a removal of a directory by no name of its own.
#[test]
fn the_named_filesystem_failures_show_in_words() {
    let source = program(
        r#"
            let a = Io/Try/run(fs/remove_file(Path/of_str("data")))!;
            let b = Io/Try/run(fs/remove_dir(Path/of_str("data/a.txt")))!;
            let c = Io/Try/run(fs/list(Path/of_str("nope")))!;
            let d = Io/Try/run(fs/remove_all(Path/of_str("data/..")))!;
            let listed = match c | success(_) => "listed" | failure(e) => Show/show(e) end;
            Io/Try/pure(Str/join([show_unit(a), show_unit(b), listed, show_unit(d)], " "))
        "#,
    );

    let (host, io) = seeded();
    run_text(&source, host).expect("expected result");
    assert_eq!(
        io.output(),
        b"data: it is a directory data/a.txt: it is not a directory nope: nothing is there data/..: no directory is removed as `/`, `.` or `..`"
    );
}

// A failure the region does not catch ends the program saying what it was: a `stat` of nothing is `not_found` at the tail, and nothing after it runs.
#[test]
fn an_uncaught_failure_ends_the_region_saying_what_it_was() {
    let source = program(
        r#"
            let m = fs/stat(Path/of_str("nope"))!;
            Io/Try/pure(Show/show(m.kind))
        "#,
    );

    let (host, io) = seeded();
    run_text(&source, host).expect("expected result");
    assert_eq!(io.output(), b"nope: nothing is there");
}

// A walk lists every path beneath its root joined onto it, a directory before what it holds and each directory's entries in byte order, and a root that is not there fails as `not_found`.
#[test]
fn a_walk_lists_every_path_beneath_its_root_in_pre_order() {
    let source = program(
        r#"
            let walked = fs/walk(Path/of_str("data"), (_) => Io/Try/pure(true))!;
            let listed = Str/join(List/map(walked, (p: Path) => Show/show(p)), ",");
            let missing = Io/Try/run(fs/walk(Path/of_str("nope"), (_) => Io/Try/pure(true)))!;
            Io/Try/pure(Str/join([listed, show_unit(Result/map(missing, (_) => ()))], " "))
        "#,
    );

    let (host, io) = seeded();
    run_text(&source, host).expect("expected result");
    assert_eq!(
        io.output(),
        b"data/a.txt,data/sub,data/sub/b.txt nope: nothing is there"
    );
}

/// A walk asks of each directory beneath its root, as it comes to it, whether to go into it, and one refused is neither listed nor entered: nothing beneath it is asked of.
#[test]
fn a_directory_a_walk_is_told_to_leave_is_neither_listed_nor_entered() {
    let source = program(
        r#"
            let start: List(Path) = [];
            let asked = /std/Box/new(start)!;
            let walked =
                fs/walk(Path/of_str("data"), (dir) =>
                    let () = /std/Box/update(asked, (dirs: List(Path)) => [..dirs, dir])!;
                    Io/Try/pure(dir != Path/of_str("data/sub")))!;
            let dirs = /std/Box/get(asked)!;
            let shown(paths: List(Path)) -> Str =>
                Str/join(List/map(paths, (p: Path) => Show/show(p)), ",");
            Io/Try/pure(Str/join([shown(walked), shown(dirs)], " "))
        "#,
    );

    let (host, io) = MockHost::builder()
        .files([
            ("data/a.txt", "a"),
            ("data/sub/deep/c.txt", "c"),
            ("data/up/d.txt", "d"),
        ])
        .build();
    run_text(&source, host).expect("expected result");
    assert_eq!(
        io.output(),
        b"data/a.txt,data/up,data/up/d.txt data/sub,data/up"
    );
    assert_eq!(io.held(), Vec::<&str>::new());
}

/// What a walk asks may itself read a file of the directory it is asked of, and a failure of its own ends the walk as it stands, every directory closed.
#[test]
fn what_a_walk_asks_may_read_a_file_and_fail() {
    let source = program(
        r#"
            let marked(dir: Path) -> Io/Try(Io/Error, Bool) =>
                let mark = File/read_all(Path/join(dir, Path/of_str("mark")))!;
                Io/Try/pure(text(mark) == "enter");
            let walked = fs/walk(Path/of_str("data"), marked)!;
            let listed = Str/join(List/map(walked, (p: Path) => Show/show(p)), ",");
            let refused = Io/Try/run(fs/walk(Path/of_str("bare"), marked))!;
            Io/Try/pure(Str/join([listed, show_unit(Result/map(refused, (_) => ()))], " "))
        "#,
    );

    let (host, io) = MockHost::builder()
        .files([
            ("data/in/mark", "enter"),
            ("data/out/mark", "leave"),
            ("bare/sub/b.txt", "b"),
        ])
        .build();
    run_text(&source, host).expect("expected result");
    assert_eq!(
        io.output(),
        b"data/in,data/in/mark bare/sub/mark: nothing is there"
    );
    assert_eq!(io.held(), Vec::<&str>::new());
}

/// The temporaries a program makes in a scope under a `/scratch` that `TMPDIR` names: a file written through the handle it answers and read back by its path, and a directory holding a file, each printed by its path, then whether each is still there once the scope has ended.
fn temporaries(prefix: &str) -> String {
    program(&fill!(
        r#"
            let made =
                Io/Try/scope((s) =>
                    let t = File/temp(s, "${prefix}")!;
                    let () = Io/write(t.file, Str/to_bytes("held"))!;
                    let held = File/read_all(t.path)!;
                    let d = fs/temp_dir(s, "work-")!;
                    let () = File/write_all(Path/join(d, Path/of_str("inner")), Str/to_bytes("x"))!;
                    Io/Try/pure((t.path, d, text(held))))!;
            let file_kept = fs/exists(made.0)!;
            let dir_kept = fs/exists(made.1)!;
            Io/Try/pure(Str/join([Show/show(made.0), Show/show(made.1), made.2, Bool/to_str(file_kept), Bool/to_str(dir_kept)], " "))
        "#,
        prefix
    ))
}

/// A temporary file and a temporary directory are made under the directory `TMPDIR` names, each named by its prefix and sixteen hexadecimal digits, the file written through the handle `File/temp` answers beside its path, and both removed when their scope ends, the directory with what it holds.
#[test]
fn a_temporary_file_and_directory_are_made_under_tmpdir_and_removed_with_their_scope() {
    let (host, io) = MockHost::builder()
        .files([("/scratch/keep", "")])
        .env([("TMPDIR", "/scratch")])
        .build();
    run_text(&temporaries("run-"), host).expect("expected result");
    let output = String::from_utf8(io.output()).expect("text");
    let fields = output.split(' ').collect::<Vec<_>>();

    let named = |path: &str, prefix: &str| {
        path.strip_prefix(prefix).is_some_and(|digits| {
            digits.len() == 16 && digits.chars().all(|digit| digit.is_ascii_hexdigit())
        })
    };
    assert_eq!(fields.len(), 5, "{output}");
    assert!(named(fields[0], "/scratch/run-"), "{output}");
    assert!(named(fields[1], "/scratch/work-"), "{output}");
    assert_eq!(fields[2..], ["held", "false", "false"], "{output}");
}

/// Where `TMPDIR` names nothing, or is empty, the temporaries are made under `/tmp`.
#[test]
fn a_temporary_is_made_under_tmp_where_tmpdir_names_nothing() {
    let compiled = compile(&temporaries("run-")).expect("the program compiles");
    for env in [vec![], vec![("TMPDIR", "")]] {
        let (host, io) = MockHost::builder()
            .files([("/tmp/keep", "")])
            .env(env)
            .build();
        compiled
            .run(host, ForeignBindings::empty())
            .expect("expected result");
        let output = String::from_utf8(io.output()).expect("text");

        assert!(output.starts_with("/tmp/run-"), "{output}");
        assert!(output.ends_with(" held false false"), "{output}");
    }
}

/// The `field`th path `temporaries` prints is drawn again where a file holds the name it took: the mock host's randomness draws the same bytes in every run, so the file a first run's temporary was named, there before a second run, sends that run's temporary to another name, and is left as it was.
fn drawn_again(field: usize) {
    let (host, io) = MockHost::builder()
        .files([("/scratch/keep", "")])
        .env([("TMPDIR", "/scratch")])
        .build();
    run_text(&temporaries("run-"), host).expect("expected result");
    let first = String::from_utf8(io.output()).expect("text");
    let taken = first.split(' ').nth(field).expect("a path").to_string();

    let (host, io) = MockHost::builder()
        .files([(taken.as_str(), "someone's")])
        .env([("TMPDIR", "/scratch")])
        .build();
    run_text(&temporaries("run-"), host).expect("expected result");
    let second = String::from_utf8(io.output()).expect("text");
    let drawn = second.split(' ').nth(field).expect("a path");

    assert_ne!(drawn, taken, "{second}");
    assert!(drawn.starts_with(&taken[..taken.len() - 16]), "{second}");
    assert_eq!(io.file(taken.as_bytes()), Some(b"someone's".to_vec()));
}

/// A temporary file's name another file holds is drawn again.
#[test]
fn a_temporary_file_name_a_file_holds_is_drawn_again() {
    drawn_again(0);
}

/// A temporary directory's name a file holds is drawn again.
#[test]
fn a_temporary_directory_name_a_file_holds_is_drawn_again() {
    drawn_again(1);
}

/// A prefix holding a `/` would name another directory, so it is refused where it is written: the bound it fails reduces to `Bool/False`, and the program never runs.
#[test]
fn a_temporary_prefix_holding_a_slash_is_refused_where_it_is_written() {
    let refusal = typecheck(&temporaries("../run-")).expect_err("the prefix is refused");

    assert!(refusal.contains("undischarged bound"), "{refusal}");
    assert!(refusal.contains("`plain`"), "{refusal}");
}

/// Nothing is at a path that leads through a file, and asking says so: what does something there is told that the file is no directory.
#[test]
fn nothing_is_found_beneath_a_file() {
    let source = program(
        r#"
            let beneath = Path/of_str("data/a.txt/x");
            let there = fs/exists(beneath)!;
            let file = fs/is_file(beneath)!;
            let directory = fs/is_dir(beneath)!;
            let removed = Io/Try/run(fs/remove_file(beneath))!;
            Io/Try/pure(Str/join([Bool/to_str(there), Bool/to_str(file), Bool/to_str(directory), show_unit(removed)], " "))
        "#,
    );

    let (host, io) = seeded();
    run_text(&source, host).expect("expected result");
    assert_eq!(
        io.output(),
        b"false false false data/a.txt/x: it is not a directory"
    );
}

/// Each operation on a path waits off the thread the program runs on, so what waits beside it runs first, whatever the disk takes: the branch beside each writes its mark before the operation has answered.
#[test]
fn what_waits_beside_an_operation_on_a_path_runs_meanwhile() {
    for operation in [
        r#"File/read_all(Path/of_str("data/a.txt"))"#,
        r#"fs/stat(Path/of_str("data/a.txt"))"#,
        r#"fs/lstat(Path/of_str("data/a.txt"))"#,
        r#"fs/list(Path/of_str("data"))"#,
        r#"fs/walk(Path/of_str("data"), (_) => Io/Try/pure(true))"#,
        r#"fs/create_dir(Path/of_str("data/new"))"#,
        r#"fs/rename(Path/of_str("data/a.txt"), Path/of_str("data/c.txt"))"#,
        r#"fs/remove_file(Path/of_str("data/a.txt"))"#,
        r#"fs/remove_all(Path/of_str("data"))"#,
    ] {
        let (host, io) = seeded();
        let source = fill!(
            r#"
            use /std/{Io, Path, File, fs, print}
            def operation() -> Io({}) =>
                let done = Io/Try/run(${operation})!;
                print(match done | success(_) => "done" | failure(_) => "failed" end);
            def program() -> Io({}) =>
                let _ = Io/both(operation(), print("beside, "))!;
                Io/pure(());
            program()
            "#,
            operation
        );
        run_text(&source, host).expect("expected result");
        assert_eq!(io.output(), b"beside, done", "{operation}");
    }
}
