//! The process surface through `/std/Proc`: argv, environment and exit, and children started from a `Proc` and reaped as a `Proc/Child`.

use {
    crate::test_support::*,
    curios_abi::{ChildExit, Failure, Handle, HostFront, HostOps},
    curios_common::fill,
    curios_module::RootSource,
    curios_native::{ForeignBindings, test_support::*},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::Entrypoint,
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
let entry() -> /std/Io({}) =>
    let _ = /std/Try/run(std/Io/write(std/Proc/stdout, /std/Option/unwrap_or(/std/List/first(/std/Proc/args()!), 0x[])))!;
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
        use /std/{Bytes, Io, List, Nat, Proc, Try, print}
        let entry() -> Io({}) =>
            let name = Proc/program()!;
            let arguments = Proc/args()!;
            let _ = Try/run(Io/write(Proc/stdout, name))!;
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
        use /std/{Bytes, Io, List, Nat, Proc, Str, Try, print}
        let entry() -> Io({}) =>
            let arguments = Proc/args()!;
            let () = print(Str/join(List/map(arguments, (b) => Nat/to_str(Bytes/length(b))), ","))!;
            let _ = Try/run(Io/write(Proc/stdout, Bytes/flatten(arguments)))!;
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
        use /std/{Io, Try}
        let entry() -> /std/Io({}) =>
            match /std/Proc/env("HOME")!
            | some(v) => let _ = Try/run(std/Io/write(std/Proc/stdout, v))!; /std/Io/pure(())
            | none() => let _ = /std/print("missing")!; /std/Io/pure(())
            end;
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"/root");
}

#[test]
fn env_absent_is_none() {
    assert_eq!(
        run(r#"
        use /std/{Io, Try}
        let entry() -> /std/Io({}) =>
            match /std/Proc/env("NOPE")!
            | some(v) => let _ = Try/run(std/Io/write(std/Proc/stdout, v))!; /std/Io/pure(())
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
        let entry() -> /std/Io({}) =>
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

// A proof that reaches an exit is refused, as one that may not terminate: once it has asked, the exit waits in a recursion that never descends, and a proof reaches none.
#[test]
fn a_proof_that_reaches_an_exit_is_refused_as_one_that_may_not_terminate() {
    let report = error(
        r#"
        use /std/{Byte, Io, Nat, Proc}
        use /std/Bool/{True}
        pub let leave(code: Byte) -> Io(Nat) => Proc/exit(code);
        pub let lemma(_: Io(Nat)) -> True => True/qed();
        pub let p(code: Byte) -> True => lemma(leave(code));
        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("may not terminate"), "{report}");
    assert!(report.contains("a proof in `p` reaches"), "{report}");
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
        let go(n : std/Nat) -> Io(std/Nat) =>
            let dead : {} = /std/Proc/exit(3)!;
            Io/pure(n);
        let entry() -> /std/Io({}) =>
            let v = go(1)!;
            let _ = /std/print(std/Nat/to_str(v))!;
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
        let f(n : Nat) -> Io(Str) =>
            match n
            | 0 => /std/Proc/exit(7)
            | _ => Io/pure("ok")
            end;
        let entry() -> /std/Io({}) =>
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
        use /std/{Str, Bytes, Nat, Option, Result, Show, Try, Io, Path, Proc}
        let text(b: Bytes) -> Str => Result/unwrap_or(Str/try_of_bytes(b), "?");
        let program() -> Try(Io, Io/Error, Str) =>
            Try/scope((scope) => ${body});
        let main() -> Io({}) =>
            let r = Try/run(program())!;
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
            let out = Proc/run(Proc/new("greet", ["world"]), 0x[])!;
            Try/pure(Str/flatten([text(out.stdout), "|", text(out.stderr), "|", Show/show(out.exit)]))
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

// `status` wires every stream as the `Proc` says and reports how the child ended; a signal shows as `signaled`, and a program the host cannot find is `not_found` at its own `run`, as an unknown path is to `open`.
#[test]
fn status_reports_a_signal_and_an_unknown_program_is_not_found() {
    let source = child_program(
        r#"
            let crashed = Proc/status(Proc/new("crash", []))!;
            let missing = Try/run(Proc/status(Proc { ..Proc/new("missing", []), cwd = Option/some(Path/of_str("/tmp")) }))!;
            let shown = match missing | success(e) => Show/show(e) | failure(e) => Show/show(e) end;
            Try/pure(Str/join([Show/show(crashed), shown], " "))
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
    assert_eq!(io.output(), b"signaled(9) not_found");
}

// An exit code is the byte the host hands on, read as the `Byte` that `Proc/exit` takes: the largest a child can return shows whole, and nothing past a byte is a code a program has to answer for.
#[test]
fn a_childs_exit_code_is_a_byte() {
    let source = child_program(
        r#"
            let exit = Proc/status(Proc/new("fail", []))!;
            let code: /std/Byte = match exit | exited(code) => code | signaled(_) => 0 end;
            Try/pure(Str/join([Show/show(exit), Nat/to_str(/std/Byte/to_nat(code))], " "))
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
            let here = Proc/status(Proc/new("greet", []))!;
            let nowhere = Try/run(Proc/status(Proc { ..Proc/new("greet", []), cwd = Option/some(Path/of_str("")) }))!;
            let shown = match nowhere | success(e) => Show/show(e) | failure(e) => Show/show(e) end;
            Try/pure(Str/join([Show/show(here), shown], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"exited(0) not_found");
}

// A child spawned into a scope is killed when the scope is cancelled: a timeout drops the scope while it waits on a sleep the child would outlast, and the mock records the program name when the kill does.
#[test]
fn a_cancelled_scope_kills_the_child_spawned_into_it() {
    let source = child_program(
        r#"
            let body() -> Try(Io, Io/Error, {}) =>
                Try/scope((inner) =>
                    let _ = Proc/Child/spawn(inner, Proc/new("sleepy", []))!;
                    let _ = Io/sleep(/std/time/Duration/of_secs(60))!;
                    Try/pure(()));
            let ran = Io/timeout(/std/time/Duration/zero, Try/run(body()))!;
            Try/pure(match ran | none() => "cancelled" | some(_) => "finished" end)
        "#,
    );

    let (system, io) = MockHost::builder().running_children(["sleepy"]).build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"cancelled");
    assert_eq!(io.kills(), vec![b"sleepy".to_vec()]);
}

// A scope whose body returns without waiting still ends with its child released: a child that has already ended is not signaled, and its handle is closed, so a wait the body hands out, run after the scope, is told it is closed.
#[test]
fn a_scope_releases_its_child_and_kills_nothing_that_has_ended() {
    let source = child_program(
        r#"
            let waiting = Try/scope((inner) =>
                let child = Proc/Child/spawn(inner, Proc/new("done", []))!;
                Try/pure(Proc/Child/wait(child)))!;
            let late = Try/run(waiting)!;
            Try/pure(match late | success(e) => Show/show(e) | failure(e) => Show/show(e) end)
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("done", "", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"closed");
    assert!(io.kills().is_empty(), "an ended child is not signaled");
}

// A child's pipes are streams: `spawn` with piped output hands back a child whose `stdout` is the `Proc/Input` a reader's `rest` drains through the `Read` witness, and `wait` reaps the child afterwards.
#[test]
fn a_piped_output_is_read_through_the_stream_witness() {
    let source = child_program(
        r#"
            let child = Proc/Child/spawn(scope, Proc { ..Proc/new("greet", []), stdout = Proc/Stdio/piped() })!;
            let bytes = Try/bind(/std/ops/Monad/lift(/std/Io/Reader/new(Proc/Child/stdout(child))), /std/Io/Reader/rest)!;
            let exit = Proc/Child/wait(child)!;
            Try/pure(Str/flatten([text(bytes), "|", Show/show(exit)]))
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
            let child = Proc/Child/spawn(scope, Proc { ..Proc/new("greet", []), stdout = Proc/Stdio/piped(), stderr = Proc/Stdio/piped() })!;
            let exit = Proc/Child/wait(child)!;
            let errors = Io/Reader/new(Proc/Child/stderr(child))!;
            let second = Io/Reader/rest(errors)!;
            let output = Io/Reader/new(Proc/Child/stdout(child))!;
            let first = Io/Reader/rest(output)!;
            Try/pure(Str/flatten([Show/show(exit), "|", text(first), "|", text(second)]))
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

    fn handle_read(&self, _io: Handle, count: u64) -> Result<Option<Box<[u8]>>, Failure> {
        let count = usize::try_from(count).expect("a read asks for a count in memory");
        Ok(Some(vec![b'y'; count].into_boxed_slice()))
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
            let child = Proc/Child/spawn(scope, Proc { ..Proc/new("greet", []), stdout = Proc/Stdio/piped() })!;
            let exit = Proc/Child/wait(child)!;
            Try/pure(Show/show(exit))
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

// An output that was closed answers `closed` whatever a wait held of it, and whoever closed it: the program, the kill of its child, or the end of the scope the child was started into.
#[test]
fn an_output_closed_after_a_wait_answers_nothing_the_wait_held() {
    let source = child_program(
        r#"
            let greeted(s: Io/Scope) -> Try(Io/Scoped(s), Io/Error, Proc/Child(s, Proc/Stdio/inherit(), Proc/Stdio/piped(), Proc/Stdio/inherit())) =>
                let child = Proc/Child/spawn(s, Proc { ..Proc/new("greet", []), stdout = Proc/Stdio/piped() })!;
                let _ = Proc/Child/wait(child)!;
                Try/pure(child);
            let answered(i: Proc/Input) -> Try(Io, Io/Error, Str) =>
                let r = Try/run(Io/read(i, 100))!;
                Try/pure(match r | success(bytes(b)) => text(b) | success(ended()) => "ended" | failure(e) => Show/show(e) end);
            let held = greeted(scope)!;
            let read = answered(Proc/Child/stdout(held))!;
            let closed = greeted(scope)!;
            let () = Io/close(Proc/Child/stdout(closed))!;
            let by_the_program = answered(Proc/Child/stdout(closed))!;
            let killed = greeted(scope)!;
            let () = Proc/Child/kill(killed)!;
            let by_the_kill = answered(Proc/Child/stdout(killed))!;
            let left = Try/scope((inner) => let child = greeted(inner)!; Try/pure(Proc/Child/stdout(child)))!;
            let by_the_scope = answered(left)!;
            Try/pure(Str/join([by_the_program, by_the_kill, by_the_scope, read], " "))
        "#,
    );

    let (system, io) = MockHost::builder()
        .children([("greet", "hello\n", "", ChildExit::Code(0))])
        .build();
    run_text(&source, system).expect("expected result");
    assert_eq!(io.output(), b"closed closed closed hello\n");
}

// A child holds a pipe for exactly the streams its `Proc` piped, whichever of the three they are, and its type says which: the end of a piped stream is the stream, and an inherited stream's and a null one's are the unit.
#[test]
fn a_child_holds_a_pipe_for_exactly_the_streams_it_piped() {
    let source = child_program(
        r#"
            let c = Proc/Child/spawn(scope, Proc { ..Proc/new("greet", []), stdin = Proc/Stdio/piped(), stdout = Proc/Stdio/null() })!;
            let _: Proc/Output = Proc/Child/stdin(c);
            let (): {} = Proc/Child/stdout(c);
            let (): {} = Proc/Child/stderr(c);
            let d = Proc/Child/spawn(scope, Proc { ..Proc/new("greet", []), stdin = Proc/Stdio/null(), stdout = Proc/Stdio/piped(), stderr = Proc/Stdio/piped() })!;
            let (): {} = Proc/Child/stdin(d);
            let _: Proc/Input = Proc/Child/stdout(d);
            let _: Proc/Input = Proc/Child/stderr(d);
            Try/pure("typed")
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
            let c = Proc/Child/spawn(scope, Proc/new("greet", []))!;
            let out: Proc/Input = Proc/Child/stdout(c);
            let bytes = Try/bind(/std/Io/Reader/new(out), /std/Io/Reader/rest)!;
            Try/pure(text(bytes))
        "#,
    ));

    assert!(
        refused.contains(r#"inferred: `Proc/Child/End(Proc/new("greet", []).stdout, Proc/Input)`"#)
            && refused.contains("expected: `Proc/Input`"),
        "{refused}"
    );
}
