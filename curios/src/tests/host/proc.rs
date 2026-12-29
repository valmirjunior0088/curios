//! The process surface through `/std/Proc`: argv, environment and exit, and children started from a `Proc` and reaped as a `Proc/Child`.

use {
    crate::test_support::*,
    curios_abi::{
        Answered, ChildExit, ChildHandles, Failure, Handle, HostFront, HostOps, Later, StdioMode,
    },
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::{Entrypoint, RootSource},
    std::{
        num::NonZeroU32,
        sync::atomic::{AtomicBool, Ordering},
    },
};

/// The arguments cross as a host-built `List(Bytes)` that starts after the program's name, so the first of them is the first word after it.
#[test]
fn the_first_argument_is_the_word_after_the_programs_name() {
    let (system, io) = MockHost::builder().args(["prog", "hello", "world"]).build();
    run_text(r#"
def entry() -> /std/Io({}) =>
    let _ = /std/Io/Try/run(/std/Io/write(/std/Proc/stdout, /std/Option/unwrap_or(/std/List/first(/std/Proc/args()!), 0x[])))!;
    /std/Io/pure(());
entry()
"#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"hello");
}

/// The program's name is answered apart from its arguments, as the bytes it arrived as, and is none of them.
#[test]
fn the_programs_name_is_answered_apart_from_its_arguments() {
    let (system, io) = MockHost::builder().args(["prog", "hello"]).build();
    run_text(
        r#"
        use /std/{Bytes, Io, List, Nat, Proc, print}
        def entry() -> Io({}) =>
            let name = Proc/program()!;
            let arguments = Proc/args()!;
            let _ = Io/Try/run(Io/write(Proc/stdout, name))!;
            print(Nat/to_str(List/length(arguments)));
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"prog1");
}

/// A list of byte strings crosses each string whole: one that is empty, one that holds every byte there is, and one after them.
#[test]
fn args_answer_an_empty_argument_and_one_of_every_byte() {
    let every: Vec<u8> = (0..=u8::MAX).collect();
    let (system, io) = MockHost::builder()
        .args([
            b"prog".as_slice(),
            b"".as_slice(),
            every.as_slice(),
            b"end".as_slice(),
        ])
        .build();
    run_text(
        r#"
        use /std/{Bytes, Io, List, Nat, Proc, Str, print}
        def entry() -> Io({}) =>
            let arguments = Proc/args()!;
            let () = print(Str/join(List/map(arguments, (b) => Nat/to_str(Bytes/length(b))), ","))!;
            let _ = Io/Try/run(Io/write(Proc/stdout, Bytes/flatten(arguments)))!;
            Io/pure(());
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(
        io.output(),
        [b"0,256,3".as_slice(), every.as_slice(), b"end".as_slice()].concat()
    );
}

#[test]
fn env_found_unwraps_to_some() {
    let (system, io) = MockHost::builder().env([("HOME", "/root")]).build();
    run_text(
        r#"
        use /std/{Io}
        def entry() -> /std/Io({}) =>
            match /std/Proc/env("HOME")!
            | some(v) => let _ = Io/Try/run(/std/Io/write(/std/Proc/stdout, v))!; /std/Io/pure(())
            | none() => let _ = /std/print("missing")!; /std/Io/pure(())
            end;
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"/root");
}

/// A variable set to nothing is there, and its value has no bytes.
#[test]
fn a_variable_set_to_nothing_is_some_of_no_bytes() {
    let (system, io) = MockHost::builder().env([("BLANK", "")]).build();
    run_text(
        r#"
        use /std/{Bytes, Nat, print}
        def entry() -> /std/Io({}) =>
            match /std/Proc/env("BLANK")!
            | some(v) => print(Nat/to_str(Bytes/length(v)))
            | none() => print("missing")
            end;
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"0");
}

#[test]
fn env_absent_is_none() {
    assert_eq!(
        run(r#"
        use /std/{Io}
        def entry() -> /std/Io({}) =>
            match /std/Proc/env("NOPE")!
            | some(v) => let _ = Io/Try/run(/std/Io/write(/std/Proc/stdout, v))!; /std/Io/pure(())
            | none() => let _ = /std/print("missing")!; /std/Io/pure(())
            end;
        entry()
        "#),
        b"missing"
    );
}

#[test]
fn exit_halts_with_code() {
    // The exit surfaces its code *and* the trailing write never runs: it waits on nothing once it has asked, so the run ends there. The result type is supplied because the exit yields whatever its region wants, and a `_` nothing reads wants nothing in particular; the function's local binder may carry the same annotation.
    let entrypoint = r#"
        def entry() -> /std/Io({}) =>
            let _ = /std/Proc/exit(@{}, 7)!;
            let _ = /std/print("unreachable")!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("compile succeeded");

    let (system, io) = MockHost::builder().build();
    let code =
        run_wasm(&module, foreigns, system, ForeignBindings::empty()).expect("execution succeeded");

    assert_eq!(code, 7);
    assert!(io.output().is_empty());
}

// A description is a value, so a proof may be handed one that exits, as it may be handed any, and nothing performs what a proof holds: the program goes on past it.
#[test]
fn a_proof_may_hold_an_exit_and_nothing_exits() {
    let source = r#"
        use /std/{Byte, Io, Nat, Proc}
        use /std/Bool/{True}
        def leave(code: Byte) -> Io(Nat) => Proc/exit(code);
        def lemma(_: Io(Nat)) -> True => True/qed();
        pub def p(code: Byte) -> True => lemma(leave(code));
        pub def went_on(code: Byte) -> Nat => let _: True = p(code); 7;
        /std/print(Nat/to_str(went_on(3)))
        "#;

    assert_eq!(run(source), b"7");
}

// An exit code is a `Byte`, so a code no parent would read whole is refused where it is written rather than at run time: POSIX keeps a status's low eight bits, and `256` would reach the parent as the `0` of a success.
#[test]
fn an_exit_code_past_a_byte_is_refused_before_it_runs() {
    let refusal = typecheck("/std/Proc/exit(256)").expect_err("256 is not a byte");
    assert!(
        refusal.contains("`256` is no `Byte`"),
        "refused, but not as a byte:\n{refusal}"
    );
}

#[test]
fn exit_in_local_binding_halts() {
    // A forced description bound to a name nothing reads still performs: `dead` is never mentioned again, and the program still exits 3 without reaching the write, so erasure must not collapse such a binding to the unit constant. `go` returns an `Io` for the force to have a region at all — an unforced `/std/Proc/exit(3)` would be an inert description, which is the whole point of the carrier.
    let entrypoint = r#"
        use /std/{Nat, Str, Io}
        def go(n : /std/Nat) -> Io(/std/Nat) =>
            let dead : {} = /std/Proc/exit(3)!;
            Io/pure(n);
        def entry() -> /std/Io({}) =>
            let v = go(1)!;
            let _ = /std/print(/std/Nat/to_str(v))!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("compile succeeded");

    let (system, io) = MockHost::builder().build();
    let code =
        run_wasm(&module, foreigns, system, ForeignBindings::empty()).expect("execution succeeded");

    assert_eq!(code, 3);
    assert!(io.output().is_empty());
}

#[test]
fn an_exit_ends_a_region_of_any_type() {
    // `exit` yields whatever its region wants, so an arm that exits ends an `Io(Str)` region without producing a string, and the program exits with the code before the write.
    let entrypoint = r#"
        use /std/{Nat, Str, Io}
        def f(n : Nat) -> Io(Str) =>
            match n
            | 0 => /std/Proc/exit(7)
            | _ => Io/pure("ok")
            end;
        def entry() -> /std/Io({}) =>
            let s = f(0)!;
            let _ = /std/print(s)!;
            /std/Io/pure(());
        entry()
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("compile succeeded");

    let (system, io) = MockHost::builder().build();
    let code =
        run_wasm(&module, foreigns, system, ForeignBindings::empty()).expect("execution succeeded");

    assert_eq!(code, 7);
    assert!(io.output().is_empty());
}

#[test]
fn an_exit_alone_in_the_tail_carries_its_code() {
    // A program needing no nominal rows emits no roster group, since Binaryen's reader refuses an empty recursion group.
    let entrypoint = r#"
        /std/Proc/exit(3)
        "#
    .parse::<Entrypoint>()
    .expect("failed to parse source");

    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("compile succeeded");

    let (system, io) = MockHost::builder().build();
    let code =
        run_wasm(&module, foreigns, system, ForeignBindings::empty()).expect("execution succeeded");

    assert_eq!(code, 3);
    assert!(io.output().is_empty());
}

/// A program computing one `Str` inside a `Try` region over `Io` with a scope `scope`, with the process names in scope; a failure that escapes the region prints as its name.
fn child_program(body: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Bytes, Nat, Option, Result, Show, Io, Path, Proc}
        def text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        def program() -> Io/Try(Io/Error, Str) =>
            Io/Try/scope((scope) => ${body});
        def main() -> Io({}) =>
            let r = Io/Try/run(program())!;
            match r
            | failure(e) => /std/print(Show/show(e))
            | success(s) => /std/print(s)
            end;
        main()
        "#,
        body
    )
}

// `run` captures both outputs and the exit: the two pipes are drained side by side, and both are read before the child is waited for, so neither output can stall the other.
#[test]
fn run_captures_both_outputs_and_the_exit() {
    let source = child_program(
        r#"
            let out = Proc/run(Proc/of("greet", ["world"]), 0x[])!;
            Io/Try/pure(Str/flatten([text(out.stdout), "|", text(out.stderr), "|", Show/show(out.exit)]))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "hello\n", "warn\n", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"hello\n|warn\n|exited(0)");
    assert!(
        io.kills().is_empty(),
        "a child that was waited for is not killed"
    );
}

// Two runs are compared as one value each: alike where the exit and both outputs are, and apart where one output alone differs. Each is spelled as a program would write it, which a test that finds two apart shows.
#[test]
fn what_two_runs_left_is_compared_whole() {
    let source = child_program(
        r#"
            let first = Proc/run(Proc/of("greet", []), 0x[])!;
            let again = Proc/run(Proc/of("greet", []), 0x[])!;
            let other = Proc/run(Proc/of("warn", []), 0x[])!;
            Io/Try/pure(Str/join([
                /std/Bool/to_str(first == again),
                /std/Bool/to_str(first == other),
                /std/Spell/spell(other)], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([
            ("greet", "hello\n", "", ChildExit::Code(0)),
            ("greet", "hello\n", "", ChildExit::Code(0)),
            ("warn", "hello\n", "warn\n", ChildExit::Code(0)),
        ])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(
        String::from_utf8_lossy(&io.output()),
        "true false Outcome { exit = Exit/exited(0), stdout = 0x[104, 101, 108, 108, 111, 10], stderr = 0x[119, 97, 114, 110, 10] }"
    );
}

// `status` wires every stream as the `Proc` says and reports how the child ended; a signal shows as `signaled`, and a program the host cannot find is `not_found` at its own `run`, as an unknown path is to `open`.
#[test]
fn status_reports_a_signal_and_an_unknown_program_is_not_found() {
    let source = child_program(
        r#"
            let crashed = Proc/status(Proc/of("crash", []))!;
            let missing = Io/Try/run(Proc/status(Proc { ..Proc/of("missing", []), cwd = Option/some(Path/of_str("/tmp")) }))!;
            let shown = match missing | success(e) => Show/show(e) | failure(e) => Show/show(e) end;
            Io/Try/pure(Str/join([Show/show(crashed), shown], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([(
            "crash",
            "",
            "",
            ChildExit::Signal(NonZeroU32::new(9).unwrap()),
        )])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(
        io.output(),
        b"signaled(9) missing in /tmp: nothing is there"
    );
}

// What no program can be handed is told by what is wrong with it, and nothing starts: a zero byte wherever it stands, and a variable whose name is empty or holds `=`. An entry a program can be handed starts it, an `=` in its value among them.
#[test]
fn what_no_program_can_be_handed_is_told_and_nothing_starts() {
    const ZERO: &str = "what was handed over holds a zero byte, which no system takes";
    const UNNAMED: &str = "an environment variable's name is empty or holds `=`";

    for (field, answer) in [
        ("args = [0x['a', 0x00, 'b']]", ZERO),
        ("cwd = Option/some(Path/of_bytes(0x['/', 0x00]))", ZERO),
        ("env = [(0x['A', 0x00], 0x['b'])]", ZERO),
        ("env = [(0x['A'], 0x['b', 0x00])]", ZERO),
        ("env = [(0x[], 0x['b'])]", UNNAMED),
        ("env = [(0x['A', '=', 'B'], 0x['b'])]", UNNAMED),
        ("env = [(0x['A'], 0x['b', '=', 'c'])]", "exited(0)"),
    ] {
        let source = child_program(&fill!(
            r#"
            let ended = Io/Try/run(Proc/status(Proc { ..Proc/of("x", []), ${field} }))!;
            Io/Try/pure(match ended | success(exit) => Show/show(exit) | failure(e) => Show/show(e.why) end)
            "#,
            field
        ));
        let (system, io) = MockHost::builder()
            .children([("x", "", "", ChildExit::Code(0))])
            .build();
        run_text(&source, system).expect("expected result");

        assert_eq!(String::from_utf8_lossy(&io.output()), answer, "{field}");
    }
}

// An exit code is the byte the host hands on, read as the `Byte` that `Proc/exit` takes: the largest a child can return shows whole, and nothing past a byte is a code a program has to answer for.
#[test]
fn a_childs_exit_code_is_a_byte() {
    let source = child_program(
        r#"
            let exit = Proc/status(Proc/of("fail", []))!;
            let code: /std/Byte = match exit | exited(code) => code | signaled(_) => 0 end;
            Io/Try/pure(Str/join([Show/show(exit), Nat/to_str(/std/Byte/to_nat(code))], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("fail", "", "", ChildExit::Code(u8::MAX))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"exited(255) 255");
}

// A child's directory crosses as what its `Proc` holds: one that names none starts its child in this process's, and an empty path, which names no directory, fails as the system fails it rather than standing for the parent's.
#[test]
fn a_child_given_an_empty_directory_is_not_started_in_the_parents() {
    let source = child_program(
        r#"
            let here = Proc/status(Proc/of("greet", []))!;
            let nowhere = Io/Try/run(Proc/status(Proc { ..Proc/of("greet", []), cwd = Option/some(Path/of_str("")) }))!;
            let shown = match nowhere | success(e) => Show/show(e) | failure(e) => Show/show(e) end;
            Io/Try/pure(Str/join([Show/show(here), shown], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(
        io.output(),
        b"exited(0) greet in an empty path: nothing is there"
    );
}

// A child spawned into a scope is killed when the scope is cancelled: a timeout, which leaves the child the time to start, drops the scope while it waits on a sleep the child would outlast, and the mock records the program name when the kill does.
#[test]
fn a_cancelled_scope_kills_the_child_spawned_into_it() {
    let source = child_program(
        r#"
            let body() -> Io/Try(Io/Error, {}) =>
                Io/Try/scope((inner) =>
                    let _ = Proc/Child/spawn(inner, Proc/of("sleepy", []))!;
                    let _ = Io/sleep(/std/time/Duration/of_secs(60))!;
                    Io/Try/pure(()));
            let ran = Io/timeout(/std/time/Duration/of_millis(1), Io/Try/run(body()))!;
            Io/Try/pure(match ran | none() => "cancelled" | some(_) => "finished" end)
        "#,
    );

    let (system, io) = MockHost::builder().running_children(["sleepy"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"cancelled");
    assert_eq!(io.kills(), vec![b"sleepy".to_vec()]);
}

// A scope whose body returns without waiting still ends with its child released: a child that has already ended is not signaled, and its handle is closed.
#[test]
fn a_scope_releases_its_child_and_kills_nothing_that_has_ended() {
    let source = child_program(
        r#"
            let () = Io/Try/scope((inner) =>
                let _ = Proc/Child/spawn(inner, Proc/of("done", []))!;
                Io/Try/pure(()))!;
            Io/Try/pure("returned")
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("done", "", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"returned");
    assert!(io.kills().is_empty(), "an ended child is not signaled");
    assert_eq!(io.held(), Vec::<&str>::new());
}

/// A host that wires a child's output the other way than it is asked to: a piped one is answered with no end, and one that is not piped with an end. Every other row is answered as the one behind does.
struct Miswired(MockHost);

impl HostFront for Miswired {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.0
    }

    fn proc_spawn(
        &self,
        argv: Vec<Box<[u8]>>,
        cwd: Option<Box<[u8]>>,
        env: Vec<Box<[u8]>>,
        stdin: StdioMode,
        stdout: StdioMode,
        stderr: StdioMode,
    ) -> Later<Result<ChildHandles, Failure>> {
        let stdout = match stdout {
            StdioMode::Pipe => StdioMode::Null,
            StdioMode::Inherit | StdioMode::Null => StdioMode::Pipe,
        };

        self.0.proc_spawn(argv, cwd, env, stdin, stdout, stderr)
    }
}

/// An end the host answers for each stream a program piped and for no other: a reply with one too few or one too many is one its row rules out. The start fails, and what it left is let go of, the child, which runs by then and which nothing the program is handed could end, and every end that did come, its input's among them. A host that answers as it is asked starts it.
#[test]
fn a_child_answered_with_other_ends_than_were_piped_is_let_go_of_and_its_start_fails() {
    for stdout in ["piped", "inherit"] {
        let source = child_program(&fill!(
            r#"
                let started = Io/Try/run(Io/Try/scope((inner) =>
                    let _ = Proc/Child/spawn(inner, Proc { ..Proc/of("sleepy", []), stdin = Proc/Stdio/piped(), stdout = Proc/Stdio/${stdout}() })!;
                    Io/Try/pure(())))!;
                Io/Try/pure(match started | success(()) => "started" | failure(e) => Show/show(e) end)
            "#,
            stdout
        ));

        let (behind, io) = MockHost::builder().running_children(["sleepy"]).build();
        run_text(&source, Miswired(behind)).expect("expected result");
        assert_eq!(
            String::from_utf8_lossy(&io.output()),
            "sleepy: the answer was one the system cannot give",
            "{stdout}"
        );
        assert_eq!(io.kills(), vec![b"sleepy".to_vec()], "{stdout}");
        assert_eq!(io.held(), Vec::<&str>::new(), "{stdout}");

        let (system, io) = MockHost::builder().running_children(["sleepy"]).build();
        run_text(&source, system).expect("expected result");
        assert_eq!(String::from_utf8_lossy(&io.output()), "started", "{stdout}");
        assert_eq!(io.held(), Vec::<&str>::new(), "{stdout}");
    }
}

// A child's pipes are streams: `spawn` with piped output hands back a child whose `stdout` is the stream a reader's `rest` drains through the `Read` witness, and `wait` reaps the child afterwards.
#[test]
fn a_piped_output_is_read_through_the_stream_witness() {
    let source = child_program(
        r#"
            let child = Proc/Child/spawn(scope, Proc { ..Proc/of("greet", []), stdout = Proc/Stdio/piped() })!;
            let bytes = Io/Try/bind(/std/ops/Monad/lift(/std/Io/Reader/new(Proc/Child/stdout(child))), /std/Io/Reader/rest)!;
            let exit = Proc/Child/wait(child)!;
            Io/Try/pure(Str/flatten([text(bytes), "|", Show/show(exit)]))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "hello\n", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"hello\n|exited(0)");
}

// What a child wrote is read after the wait for it as it would be before: the wait holds each output's bytes for the reads to come, and the end of the stream after them.
#[test]
fn both_outputs_are_read_after_a_wait() {
    let source = child_program(
        r#"
            let child = Proc/Child/spawn(scope, Proc { ..Proc/of("greet", []), stdout = Proc/Stdio/piped(), stderr = Proc/Stdio/piped() })!;
            let exit = Proc/Child/wait(child)!;
            let errors = Io/Reader/new(Proc/Child/stderr(child))!;
            let second = Io/Reader/rest(errors)!;
            let output = Io/Reader/new(Proc/Child/stdout(child))!;
            let first = Io/Reader/rest(output)!;
            Io/Try/pure(Str/flatten([Show/show(exit), "|", text(first), "|", text(second)]))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "hello\n", "warn\n", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"exited(0)|hello\n|warn\n");
}

/// A host whose pipes always have as many bytes as a read asks for, as where a child writes faster than it is read, and whose child still runs when it is first asked how it ended; every other row is answered as `behind` does.
struct Overflowing {
    behind: MockHost,
    asked: AtomicBool,
}

impl HostFront for Overflowing {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.behind
    }

    fn handle_read(&self, _io: Handle, count: u64) -> Answered<Result<Option<Box<[u8]>>, Failure>> {
        let count = usize::try_from(count).expect("a read asks for a count in memory");
        Answered::Now(Ok(Some(vec![b'y'; count].into_boxed_slice())))
    }

    fn proc_wait(&self, child: Handle) -> Result<ChildExit, Failure> {
        match self.asked.swap(true, Ordering::Relaxed) {
            false => Err(Failure::WouldBlock),
            true => self.behind.proc_wait(child),
        }
    }
}

// A pipe that never runs dry holds no wait: the wait lets what runs beside its reads go on after each, so it sees the child end, and then takes as much as a pipe holds and no more. Against a wait that read for as long as there was something to read, the child's end was never seen.
#[test]
fn a_wait_answers_though_the_output_never_stops() {
    let source = child_program(
        r#"
            let child = Proc/Child/spawn(scope, Proc { ..Proc/of("greet", []), stdout = Proc/Stdio/piped() })!;
            let exit = Proc/Child/wait(child)!;
            Io/Try/pure(Show/show(exit))
        "#,
    );

    let (behind, io) = MockHost::builder()
        .children([("greet", "", "", ChildExit::Code(0))])
        .build();
    let host = Overflowing {
        behind,
        asked: AtomicBool::new(false),
    };
    run_text(&source, host).expect("expected result");
    assert_eq!(io.output(), b"exited(0)");
}

// An output that was closed answers `closed` whatever a wait held of it, and whoever closed it: the program, or the kill of its child.
#[test]
fn an_output_closed_after_a_wait_answers_nothing_the_wait_held() {
    let source = child_program(
        r#"
            let greeted(s: Io/Scope) -> Io/Try(Io/Error, Proc/Child(Proc/Stdio/inherit(), Proc/Stdio/piped(), Proc/Stdio/inherit())) =>
                let child = Proc/Child/spawn(s, Proc { ..Proc/of("greet", []), stdout = Proc/Stdio/piped() })!;
                let _ = Proc/Child/wait(child)!;
                Io/Try/pure(child);
            let answered(i: Proc/Child/Source) -> Io/Try(Io/Error, Str) =>
                let r = Io/Try/run(Io/read(i, 100))!;
                Io/Try/pure(match r | success(bytes(b)) => text(b) | success(ended()) => "ended" | failure(e) => Show/show(e) end);
            let held = greeted(scope)!;
            let read = answered(Proc/Child/stdout(held))!;
            let closed = greeted(scope)!;
            let () = Io/close(Proc/Child/stdout(closed))!;
            let by_the_program = answered(Proc/Child/stdout(closed))!;
            let killed = greeted(scope)!;
            let () = Proc/Child/kill(killed)!;
            let by_the_kill = answered(Proc/Child/stdout(killed))!;
            Io/Try/pure(Str/join([by_the_program, by_the_kill, read], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "hello\n", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"it is closed it is closed hello\n");
}

// A child holds a pipe for exactly the streams its `Proc` piped, whichever of the three they are, and its type says which: the end of a piped stream is the stream, and an inherited stream's and a null one's are the unit.
#[test]
fn a_child_holds_a_pipe_for_exactly_the_streams_it_piped() {
    let source = child_program(
        r#"
            let c = Proc/Child/spawn(scope, Proc { ..Proc/of("greet", []), stdin = Proc/Stdio/piped(), stdout = Proc/Stdio/null() })!;
            let _: Proc/Child/Sink = Proc/Child/stdin(c);
            let (): {} = Proc/Child/stdout(c);
            let (): {} = Proc/Child/stderr(c);
            let d = Proc/Child/spawn(scope, Proc { ..Proc/of("greet", []), stdin = Proc/Stdio/null(), stdout = Proc/Stdio/piped(), stderr = Proc/Stdio/piped() })!;
            let (): {} = Proc/Child/stdin(d);
            let _: Proc/Child/Source = Proc/Child/stdout(d);
            let _: Proc/Child/Source = Proc/Child/stderr(d);
            Io/Try/pure("typed")
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "hello\n", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"typed");
}

// The end of a stream a `Proc` did not pipe is no stream: a program that reads it as one is refused where it is written.
#[test]
fn an_end_that_was_not_piped_is_refused_as_a_stream() {
    let refused = error(&child_program(
        r#"
            let c = Proc/Child/spawn(scope, Proc/of("greet", []))!;
            let out: Proc/Child/Source = Proc/Child/stdout(c);
            let bytes = Io/Try/bind(/std/Io/Reader/new(out), /std/Io/Reader/rest)!;
            Io/Try/pure(text(bytes))
        "#,
    ));

    assert!(
        refused.contains(
            r#"inferred: `Proc/Child/End(Proc/of("greet", []).stdout, Proc/Child/Source)`"#
        ) && refused.contains("expected: `Proc/Child/Source`"),
        "{refused}"
    );
}
