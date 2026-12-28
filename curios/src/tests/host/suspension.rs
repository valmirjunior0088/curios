//! A program that suspends: the host's turn loop advancing it — through a timer, through a cell already filled, through the binds a suspension passes out of, through a cancel that suspends in turn, through a FIFO a branch waits on, through an embedder's row answered later — what it reports of one suspended on nothing it can wait for, and how it ends one that asked to exit, or that was asked to end from outside.

use {
    crate::test_support::*,
    curios_abi::{ForeignStore, HostOps},
    curios_common::fill,
    curios_module::RootSource,
    curios_native::{ForeignBindings, OsHost, test_support::*},
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::Entrypoint,
};

/// A program compiled, ready to run.
fn compiled(source: &str) -> (curios_wasm::Module, ForeignStore) {
    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("failed to parse source");
    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("compile succeeded")
}

/// The status a compiled program ended with under `host`, `bindings` answering its own rows.
fn ran<H: HostOps + Send + Sync + 'static>(
    (module, foreigns): (curios_wasm::Module, ForeignStore),
    host: H,
    bindings: ForeignBindings,
) -> u8 {
    run_wasm(&module, foreigns, host, bindings).expect("execution succeeded")
}

/// The status a program ended with under `host`.
fn status<H: HostOps + Send + Sync + 'static>(source: &str, host: H) -> u8 {
    ran(compiled(source), host, ForeignBindings::empty())
}

/// What a program came to under a scripted host: the status it ended with, everything it wrote, and the standard error half of that.
fn ended(source: &str) -> (u8, Vec<u8>, Vec<u8>) {
    let (system, io) = MockHost::builder().build();
    let code = status(source, system);

    (code, io.output(), io.errors())
}

#[test]
fn a_program_suspended_on_a_timer_wakes_into_its_rest() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Nat}
        use /std/time/{Duration}
        let entry() -> /std/Io({}) =>
            let woke = Io/bind(Io/sleep(Duration/of_millis(50)), (_) => Io/pure(7))!;
            /std/print(Nat/to_str(woke));
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (0, b"7".as_slice()));
}

#[test]
fn a_suspension_passed_out_through_binds_resumes_into_their_continuations_in_order() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Nat}
        use /std/time/{Duration}
        let entry() -> /std/Io({}) =>
            let suspended = Io/bind(Io/sleep(Duration/zero), (_) => Io/pure(1));
            let x = Io/bind(Io/bind(suspended, (a) => Io/pure(a + 1)), (b) => Io/pure(b * 10))!;
            /std/print(Nat/to_str(x));
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (0, b"20".as_slice()));
}

// The host reads no cell, so the entry goes on itself into the rest of a suspension whose cell is already filled.
#[test]
fn a_program_suspended_on_a_filled_cell_goes_on_into_its_rest() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io}
        use /std/ops/{Monad}
        let told() -> Io({}) => /std/print("released|");
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) => let _ = Io/defer(scope, told())!; Monad/lift(Io/bind(Io/yield(), (_) => /std/print("resumed|"))))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!(
        (code, output.as_slice()),
        (0, b"resumed|released|after|".as_slice())
    );
}

// Only the program fills a cell, and nothing of it runs while the host waits, so a cell still empty at the top is no more a wait than no handle is.
#[test]
fn a_program_suspended_on_an_empty_cell_alone_ends_reporting_the_deadlock() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io}
        use /std/ops/{Monad}
        let told() -> Io({}) => /std/print("released|");
        let entry() -> /std/Io({}) =>
            let never = Io/Future/new(@{})!;
            let _ = Io/scope((scope) => let _ = Io/defer(scope, told())!; Monad/lift(Io/bind(Io/Future/wait(never), (_) => /std/print("resumed|"))))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!(code, 1);
    assert_eq!(
        output,
        [b"released|".as_slice(), curios_abi::DEADLOCK.as_bytes()].concat()
    );
}

/// `Io/Latch/tripped(l)` is a question asked each time it is performed: kept as a value and performed again, it answers what the latch is then. The latch outlives the branch that waited on it, so one tripped after that branch was cut is tripped, and one nothing trips is a deadlock where it is waited on.
#[test]
fn a_latch_is_asked_each_time_and_outlives_the_branch_that_waited_on_it() {
    let program = |trip: &str, last: &str| {
        fill!(
            r#"
            use /std/{Io, Bool, Option}
            use /std/Io/{Latch}
            use /std/time/{Duration}
            let say(b: Bool) -> Io({}) => /std/print(match b | true => "yes|" | false => "no|" end);
            let entry() -> /std/Io({}) =>
                let l = Latch/new()!;
                let ask = Latch/tripped(l);
                let new = ask!;
                let waited = Io/timeout(Duration/zero, Latch/wait(l))!;
                let cut = ask!;
                let () = ${trip}!;
                let once = ask!;
                let twice = ask!;
                let () = say(new)!;
                let () = say(Option/is_some(waited))!;
                let () = say(cut)!;
                let () = say(once)!;
                let () = say(twice)!;
                ${last};
            entry()
            "#,
            trip,
            last
        )
    };
    let nothing = "Io/pure(())";

    let (code, output, _) = ended(&program("Latch/trip(l)", nothing));
    assert_eq!(
        (code, output.as_slice()),
        (0, b"no|no|no|yes|yes|".as_slice())
    );

    let (code, output, _) = ended(&program(nothing, nothing));
    assert_eq!(
        (code, output.as_slice()),
        (0, b"no|no|no|no|no|".as_slice())
    );

    let (code, output, _) = ended(&program(nothing, "Latch/wait(l)"));
    assert_eq!(code, 1);
    assert_eq!(
        output,
        [
            b"no|no|no|no|no|".as_slice(),
            curios_abi::DEADLOCK.as_bytes()
        ]
        .concat()
    );
}

// The host advances a cancel as it does a rest, so what the cancel answers is surfaced the same way: a release that suspends inside a bind keeps the bind's continuation.
#[test]
fn a_cancel_that_suspends_part_way_runs_to_its_end() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            let release() -> Io({}) => Io/bind(Io/sleep(Duration/zero), (_) => /std/print("abandoned|"));
            let _ = Io/scope((scope) => let _ = Io/defer(scope, release())!; Monad/lift(Io/bind(Io/never(@{}), (_) => /std/print("resumed|"))))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!(code, 1);
    assert_eq!(
        output,
        [b"abandoned|".as_slice(), curios_abi::DEADLOCK.as_bytes()].concat()
    );
}

#[test]
fn a_program_suspended_on_no_handle_runs_its_cancel_and_ends_reporting_the_deadlock() {
    let (code, output, errors) = ended(
        r#"
        use /std/{Io}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) => let _ = Io/defer(scope, /std/print("abandoned|"))!; Monad/lift(Io/bind(Io/never(@{}), (_) => /std/print("resumed|"))))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!(code, 1);
    assert_eq!(
        output,
        [b"abandoned|".as_slice(), curios_abi::DEADLOCK.as_bytes()].concat()
    );
    assert_eq!(errors, curios_abi::DEADLOCK.as_bytes());
}

// An exit a sibling outruns in a select is dropped where it waits, and the program goes on: the run ends with the code asked where the program next waits on the host, a sleep here, and nothing after that wait runs.
#[test]
fn an_exit_a_sibling_outruns_ends_the_run_where_the_program_next_waits() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Proc}
        use /std/time/{Duration}
        let entry() -> /std/Io({}) =>
            let () = Io/select([Proc/exit(@{}, 3), Io/pure(())])!;
            let () = /std/print("after the select|")!;
            let () = Io/sleep(Duration/zero)!;
            /std/print("after the wait|");
        entry()
        "#,
    );

    assert_eq!(
        (code, output.as_slice()),
        (3, b"after the select|".as_slice())
    );
}

// A program that answers with an exit asked, never waiting on the host after it, ends with the code asked.
#[test]
fn a_program_that_answers_with_an_exit_asked_ends_with_its_code() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Proc}
        let entry() -> /std/Io({}) =>
            let () = Io/select([Proc/exit(@{}, 3), Io/pure(())])!;
            /std/print("answered|");
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (3, b"answered|".as_slice()));
}

// A suspension on no handle once an exit was asked is that exit's, not a deadlock: the run ends with the code asked and reports nothing.
#[test]
fn a_wait_on_nothing_after_an_exit_was_asked_ends_with_its_code_and_no_report() {
    let (code, _, errors) = ended(
        r#"
        use /std/{Io, Proc}
        let entry() -> /std/Io({}) =>
            let () = Io/select([Proc/exit(@{}, 3), Io/pure(())])!;
            Io/never(@{});
        entry()
        "#,
    );

    assert_eq!(code, 3);
    assert!(errors.is_empty(), "{}", String::from_utf8_lossy(&errors));
}

// A release that waits on a handle holds the ending for as long as it waits, and runs on past it before the run ends.
#[test]
fn a_release_that_waits_holds_an_exit_until_it_has_run() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Proc}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let release() -> Io({}) => Io/bind(Io/sleep(Duration/zero), (_) => /std/print("slept|"));
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) => let _ = Io/defer(scope, release())!; Monad/lift(Proc/exit(@{}, 7)))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (7, b"slept|".as_slice()));
}

// An exit asks the run for its code and waits on nothing, so the host ends the run where it next waits, past the cancel of that wait: the scope around the exit is released, and nothing after the scope runs.
#[test]
fn an_exit_releases_the_scope_it_is_made_in_before_the_run_ends() {
    let (code, output, errors) = ended(
        r#"
        use /std/{Io, Proc}
        use /std/ops/{Monad}
        let told() -> Io({}) => /std/print("released|");
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) => let _ = Io/defer(scope, told())!; Monad/lift(Proc/exit(@{}, 7)))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (7, b"released|".as_slice()));
    assert!(errors.is_empty(), "{}", String::from_utf8_lossy(&errors));
}

/// A program that waits in a scope whose release waits in turn, each step told on standard output.
const WAITING: &str = r#"
        use /std/{Io}
        use /std/time/{Duration}
        let release() -> Io({}) => Io/bind(/std/print("releasing|"), (_) => Io/bind(Io/sleep(Duration/of_millis(1)), (_) => /std/print("released|")));
        let entry() -> /std/Io({}) =>
            let () = Io/scope((s) => let _ = Io/defer(s, release())!; Io/sleep(Duration/of_secs(1)))!;
            /std/print("after|");
        entry()
        "#;

// A run asked to end from outside ends where it waits, as an exit made there would end it: the scope's release runs to its end, waits of its own included, nothing after the scope runs, and the run ends with the code it was asked to end with. Asked while the release waits, it lets it go on to its end all the same. The control, asked nothing, goes on past the scope.
#[test]
fn a_run_asked_to_end_from_outside_runs_its_releases_and_ends_with_that_code() {
    let (asked, asked_io) = MockHost::builder().asked_to_end(0, 143).build();
    let (begun, begun_io) = MockHost::builder().asked_to_end(1, 143).build();
    let (left, left_io) = MockHost::builder().build();

    assert_eq!(status(WAITING, asked), 143);
    assert_eq!(asked_io.output(), b"releasing|released|");
    assert_eq!(status(WAITING, begun), 143);
    assert_eq!(begun_io.output(), b"releasing|released|");
    assert_eq!(status(WAITING, left), 0);
    assert_eq!(left_io.output(), b"releasing|released|after|");
}

// A scope tells the host once that it has a release pending and once that the last has run, however many are deferred to it and wherever the run is asked to end, a wait of a release among them; one that defers nothing tells nothing, and a release deferred by another as it runs is among those the scope told of. The last run is asked at a wait it never makes.
#[test]
fn a_scope_tells_the_host_once_that_a_release_is_pending_and_once_that_none_is() {
    let source = r#"
        use /std/{Io}
        use /std/time/{Duration}
        let waits() -> Io({}) => Io/sleep(Duration/of_millis(1));
        let entry() -> Io({}) =>
            let () = Io/scope((_) => Io/pure(()))!;
            Io/scope((s) =>
                let _ = Io/defer(s, waits())!;
                let _ = Io/defer(s, Io/bind(Io/defer(s, waits()), (_) => Io/pure(())))!;
                let _ = Io/scope((inner) => Io/defer(inner, waits()))!;
                waits());
        entry()
        "#;

    for (waits, code) in [(0, 143), (1, 143), (2, 143), (3, 143), (4, 0)] {
        let (system, io) = MockHost::builder().asked_to_end(waits, 143).build();

        assert_eq!(status(source, system), code, "asked at wait {waits}");
        assert_eq!(
            io.releases_pending(),
            [true, true, false, false],
            "asked at wait {waits}"
        );
    }
}

// What a signal waits for is what a scope has left to run, and never what it had: one that lets go of its only release tells the host once that has run, and tells it again of the next. A release that asks for the last one is itself still running, so the host is told once both have run.
#[test]
fn a_scope_tells_the_host_where_the_last_of_its_releases_ran_early() {
    let told = |body: &str| {
        let (system, io) = MockHost::builder().build();
        let source = fill!(
            r#"
        use /std/{Io}
        use /std/time/{Duration}
        let waits() -> Io({}) => Io/sleep(Duration/of_millis(1));
        let entry() -> Io({}) =>
            Io/scope((s) => ${body});
        entry()
        "#,
            body
        );
        assert_eq!(status(&source, system), 0, "{body}");

        io.releases_pending()
    };

    let again = "let r = Io/defer(s, waits())!; let () = Io/release(r)!; let () = waits()!; let _ = Io/defer(s, waits())!; waits()";
    let asked = "let first = Io/defer(s, waits())!; let _ = Io/defer(s, Io/bind(Io/release(first), (()) => waits()))!; waits()";

    assert_eq!(told(again), [true, false, true, false]);
    assert_eq!(told(asked), [true, false]);
}

// A release deferred to a scope that has ended runs at once, and is one the host is told of as any other is, so an ending asked while it waits lets it run to its end.
#[test]
fn a_release_deferred_to_a_scope_that_has_ended_is_told_to_the_host() {
    let source = r#"
        use /std/{Io}
        use /std/time/{Duration}
        let release() -> Io({}) => Io/bind(Io/sleep(Duration/of_millis(1)), (_) => /std/print("released|"));
        let entry() -> Io({}) =>
            let s = Io/scope((s) => Io/pure(s))!;
            let _ = Io/defer(s, release())!;
            /std/print("after|");
        entry()
        "#;

    for (waits, code, output) in [
        (0, 143, b"released|".as_slice()),
        (1, 0, b"released|after|"),
    ] {
        let (system, io) = MockHost::builder().asked_to_end(waits, 143).build();

        assert_eq!(status(source, system), code, "asked at wait {waits}");
        assert_eq!(io.output(), output, "asked at wait {waits}");
        assert_eq!(
            io.releases_pending(),
            [true, false],
            "asked at wait {waits}"
        );
    }
}

// Asked to end while an exit's releases run, a run cuts none of them, and the code the program asked is the run's; whether the process then ends with it or by the signal is whoever ran it to say, and the native commands end by the signal.
#[test]
fn a_run_asked_to_end_while_an_exits_releases_run_keeps_the_exits_code() {
    let source = WAITING.replace("Io/sleep(Duration/of_secs(1))", "/std/Proc/exit(@{}, 7)");
    let (system, io) = MockHost::builder().asked_to_end(0, 143).build();

    assert_eq!(status(&source, system), 7);
    assert_eq!(io.output(), b"releasing|released|");
}

// A deadlock asks the exit with code 1 before its cancel runs, so a release that exits in that cancel leaves the deadlock's code, and the report is still said.
#[test]
fn a_release_that_exits_in_a_deadlock_leaves_the_deadlocks_code_and_its_report() {
    let (code, output, errors) = ended(
        r#"
        use /std/{Io, Proc}
        use /std/ops/{Monad}
        let release() -> Io({}) => Io/bind(/std/print("released|"), (_) => Proc/exit(@{}, 4));
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) => let _ = Io/defer(scope, release())!; Monad/lift(Io/bind(Io/never(@{}), (_) => /std/print("resumed|"))))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!(code, 1);
    assert_eq!(
        output,
        [b"released|".as_slice(), curios_abi::DEADLOCK.as_bytes()].concat()
    );
    assert_eq!(errors, curios_abi::DEADLOCK.as_bytes());
}

// A write lets what waits beside it run once its bytes are taken, though nothing made it wait, so of two branches that only write each has its turn.
#[test]
fn a_write_lets_what_waits_beside_it_run() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Nat, Str}
        let told(name: Str, n: Nat) -> Io({}) =>
            match n
            | 0 => Io/pure(())
            | m + 1 =>
                let () = /std/print(name)!;
                told(name, m)
            end;
        let entry() -> Io({}) =>
            let _ = Io/both(told("a", 3), told("b", 3))!;
            /std/print("|after");
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (0, b"ababab|after".as_slice()));
}

// Two branches each ask an exit before the program waits: the first code asked is the one the run ends with.
#[test]
fn the_first_exit_asked_is_the_code_the_run_ends_with() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Proc}
        let entry() -> /std/Io({}) =>
            let _ = Io/both(Proc/exit(@{}, 3), Proc/exit(@{}, 4))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (3, b"".as_slice()));
}

// A release that exits while an exit is carried out waits on nothing once it has asked, so nothing could wake it: it is dropped where it waits, and the release deferred before it still runs. The first code asked stands.
#[test]
fn a_release_that_exits_during_an_exit_lets_the_release_before_it_run() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Proc, Str}
        use /std/ops/{Monad}
        let told(name: Str) -> Io({}) => /std/print(Str/concat(name, "|"));
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) =>
                let _ = Io/defer(scope, told("first"))!;
                let _ = Io/defer(scope, Io/bind(told("second"), (_) => Proc/exit(@{}, 8)))!;
                Monad/lift(Proc/exit(@{}, 7)))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (7, b"second|first|".as_slice()));
}

// A release that waits for good within another, in one branch and in two that end side by side: each is dropped where it waits, once nothing is left to wake it, and what was deferred before it runs, in the scope within and in the one around.
#[test]
fn releases_that_wait_for_good_within_releases_are_dropped_at_the_end_of_a_program() {
    let program = |ending: &str| {
        fill!(
            r#"
            use /std/{Io, print}
            use /std/Io/{Future}
            let releasing(f: Future({}), last: Io({})) -> Io({}) =>
                Io/scope((s) =>
                    let _ = Io/defer(s, last)!;
                    let _ =
                        Io/defer(
                            s,
                            Io/scope((t) =>
                                let _ = Io/defer(t, print("inner|"))!;
                                let _ = Io/defer(t, Future/wait(f))!;
                                Io/pure(())))!;
                    Io/pure(()));
            let program() -> Io({}) =>
                let f = Future/new(@{})!;
                let () = ${ending}!;
                print("after|");
            program()
            "#,
            ending
        )
    };
    for (ending, printed) in [
        (r#"releasing(f, print("outer|"))"#, "inner|outer|"),
        (
            r#"Io/bind(Io/both(releasing(f, print("outer|")), releasing(f, print("outer|"))), (_) => Io/pure(()))"#,
            "inner|inner|outer|outer|",
        ),
        (
            r#"Io/select([Io/select([releasing(f, print("outer|")), Io/yield()]), Io/yield()])"#,
            "inner|outer|",
        ),
    ] {
        let (code, output, _) = ended(&program(ending));

        assert_eq!(code, 1, "{ending}");
        assert_eq!(
            String::from_utf8_lossy(&output),
            format!("{printed}{}", curios_abi::DEADLOCK),
            "{ending}"
        );
    }
}

// A scope that ends cancels its children side by side, and its body before its own releases: a release that waits for good holds up neither the release of the child beside it nor, once it is dropped, that of the scope around it.
#[test]
fn a_release_that_waits_for_good_keeps_no_other_from_running() {
    let program = |ending: &str| {
        fill!(
            r#"
            use /std/{Io, print}
            use /std/Io/{Future}
            let holding(begun: Future({}), release: Io({})) -> Io({}) =>
                Io/scope((s) =>
                    let _ = Io/defer(s, release)!;
                    let () = Future/fill(begun, ())!;
                    Io/never());
            let program() -> Io({}) =>
                let first = Future/new(@{})!;
                let second = Future/new(@{})!;
                let () = ${ending}!;
                print("after|");
            program()
            "#,
            ending
        )
    };
    for ending in [
        r#"Io/scope((s) =>
                    let _ = Io/spawn(s, holding(first, Io/never()))!;
                    let _ = Io/spawn(s, holding(second, print("released|")))!;
                    let () = Future/wait(first)!;
                    Future/wait(second))"#,
        r#"Io/select([
                    Io/scope((s) =>
                        let _ = Io/defer(s, print("released|"))!;
                        holding(first, Io/never())),
                    Future/wait(first)])"#,
    ] {
        let (code, output, _) = ended(&program(ending));

        assert_eq!(code, 1, "{ending}");
        assert_eq!(
            String::from_utf8_lossy(&output),
            format!("released|{}", curios_abi::DEADLOCK),
            "{ending}"
        );
    }
}

// In a deadlock's cancel too, a release that waits on nothing is dropped where it waits, and the release deferred before it runs before the deadlock is reported.
#[test]
fn a_release_that_waits_on_nothing_in_a_deadlock_lets_the_release_before_it_run() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io}
        use /std/ops/{Monad}
        let entry() -> /std/Io({}) =>
            let _ = Io/scope((scope) =>
                let _ = Io/defer(scope, /std/print("first|"))!;
                let _ = Io/defer(scope, Io/bind(/std/print("second|"), (_) => Io/never(@{})))!;
                Monad/lift(Io/never(@{})))!;
            /std/print("after|");
        entry()
        "#,
    );

    assert_eq!(code, 1);
    assert_eq!(
        output,
        [b"second|first|".as_slice(), curios_abi::DEADLOCK.as_bytes()].concat()
    );
}

// The real host sleeps in the kernel until the timer's instant; the program reads the clock on both sides of the wait and reports through a file, since the real host's standard output cannot be captured.
#[test]
fn the_real_host_sleeps_a_suspension_on_a_timer_until_its_instant() {
    let root = curios_common::test_support::Temporary::new("host", "suspension-timer");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let report = root.join("report");
    let path = report.to_str().expect("a UTF-8 temporary path");
    let source = fill!(
        r#"
        use /std/{Io, Str, Path, File}
        use /std/time/{Instant, Duration}
        let main() -> Io/Try(Io/Error, {}) =>
            let start = Instant/now()!;
            let _ = Io/sleep(Duration/of_millis(30))!;
            let slept = Duration/to_millis(Instant/diff(Instant/now()!, start));
            File/write_all(Path/of_str("${path}"), Str/to_bytes(match slept >= 30 | true => "slept" | false => "early" end));
        main()
        "#,
        path
    );

    // A write that fails closes the program with status 1, reporting why on standard error.
    assert_eq!(status(&source, OsHost::with_args(vec![])), 0);

    let written = std::fs::read(&report).expect("the program wrote its report");
    assert_eq!(written, b"slept");
}

// A FIFO opened by path waits on no writer: one branch reads it while the other writes a marker file, which the writer outside the program waits for before it opens the FIFO, so the read can end only where the other branch ran while it waited.
#[test]
fn the_real_host_runs_a_branch_while_another_waits_on_a_fifo() {
    let root = curios_common::test_support::Temporary::new("host", "suspension-fifo");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let (fifo, marker, report) = (root.join("fifo"), root.join("marker"), root.join("report"));
    let made = std::process::Command::new("mkfifo")
        .arg(&fifo)
        .status()
        .expect("mkfifo runs");
    assert!(made.success(), "mkfifo made the FIFO");

    let spelled =
        |path: &std::path::Path| path.to_str().expect("a UTF-8 temporary path").to_string();
    let source = fill!(
        r#"
        use /std/{Io, Str, Path, File}
        let main() -> Io/Try(Io/Error, {}) =>
            let (read, marked) = Io/both(Io/Try/run(File/read_all(Path/of_str("${fifo}"))), Io/Try/run(File/write_all(Path/of_str("${marker}"), Str/to_bytes("ran"))))!;
            let _ = marked!;
            let bytes = read!;
            File/write_all(Path/of_str("${report}"), bytes);
        main()
        "#,
        fifo = spelled(&fifo),
        marker = spelled(&marker),
        report = spelled(&report)
    );
    // Compiled before the writer starts its clock, so the deadline bounds the run alone.
    let program = compiled(&source);

    let writer = {
        let (fifo, marker) = (fifo.clone(), marker.clone());
        std::thread::spawn(move || {
            // Bounded, so a read that holds the whole program fails the test rather than holding it.
            let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
            while !marker.exists() && std::time::Instant::now() < deadline {
                std::thread::sleep(std::time::Duration::from_millis(5));
            }
            let marked = marker.exists();
            let mut end = std::fs::OpenOptions::new()
                .write(true)
                .open(&fifo)
                .expect("the reader holds the FIFO open");
            std::io::Write::write_all(&mut end, b"data").expect("the FIFO takes four bytes");

            marked
        })
    };

    assert_eq!(
        ran(program, OsHost::with_args(vec![]), ForeignBindings::empty()),
        0
    );
    assert!(
        writer.join().expect("the writer ends"),
        "the marker was written while the read waited"
    );
    assert_eq!(
        std::fs::read(&report).expect("the program wrote its report"),
        b"data"
    );
}

// Every turn allocates beside what one turn holds for the next, so collections run while the loop holds the rest and the abandon as owned roots: what crosses a turn must come back as it went.
#[test]
fn what_a_suspension_holds_survives_the_collections_between_its_turns() {
    let (code, output, _) = ended(
        r#"
        use /std/{Io, Nat, List}
        use /std/time/{Duration}
        let turn(n: Nat, held: List(Nat)) -> Io(Nat) =>
            match n
            | 0 => Io/pure(List/length(held))
            | m + 1 =>
                let garbage = List/range(0, 2000);
                let _ = Io/bind(Io/sleep(Duration/zero), (_) => Io/pure(List/length(garbage)))!;
                turn(m, [n, ..held])
            end;
        let entry() -> /std/Io({}) =>
            let counted = turn(3000, [])!;
            /std/print(Nat/to_str(counted));
        entry()
        "#,
    );

    assert_eq!((code, output.as_slice()), (0, b"3000".as_slice()));
}

/// How long the work behind a row answered later waits for what the test holds it to, before it answers what says it never came.
const PATIENCE: std::time::Duration = std::time::Duration::from_secs(10);

/// Wait until `came` holds, for at most [`PATIENCE`], and say whether it did.
fn came(came: impl Fn() -> bool) -> bool {
    let deadline = std::time::Instant::now() + PATIENCE;
    while !came() && std::time::Instant::now() < deadline {
        std::thread::sleep(std::time::Duration::from_millis(5));
    }

    came()
}

// An embedder's row answered later suspends its call alone: the work behind it answers only once the other branch's tick is in the output, so a run that waited on the row with the rest of the program held answers `0`.
#[test]
fn a_branch_ticks_while_an_embedder_s_row_is_answered_later() {
    let (system, io) = MockHost::builder().build();
    let io = std::sync::Arc::new(io);
    let mut bindings = ForeignBindings::empty();
    bindings.define_blocking("/fetch", {
        let io = std::sync::Arc::clone(&io);

        move |n: u64| match came(|| io.output().starts_with(b"tick ")) {
            true => n * 2,
            false => 0,
        }
    });

    let program = compiled(
        r#"
        use /std/{Io, Nat}
        use /std/time/{Duration}
        foreign fetch(Nat) -> Nat;
        let entry() -> /std/Io({}) =>
            let tick = Io/bind(Io/sleep(Duration/of_millis(5)), (_) => /std/print("tick "));
            let (n, _) = Io/both(fetch(3), tick)!;
            /std/print(Nat/to_str(n));
        entry()
        "#,
    );

    assert_eq!(ran(program, system, bindings), 0);
    assert_eq!(io.output(), b"tick 6");
}

// The real host files a row answered later as it files a timer: one branch waits on an embedder's row while the other writes a marker file, which the work behind the row waits for, so the row can answer only where the other branch ran while it waited.
#[test]
fn the_real_host_runs_a_branch_while_another_waits_on_a_row_answered_later() {
    let root = curios_common::test_support::Temporary::new("host", "suspension-later");
    std::fs::create_dir_all(&root).expect("a directory of its own");
    let (marker, report) = (root.join("marker"), root.join("report"));

    let spelled =
        |path: &std::path::Path| path.to_str().expect("a UTF-8 temporary path").to_string();
    let program = compiled(&fill!(
        r#"
        use /std/{Io, Str, Path, File, Nat}
        foreign fetch(Nat) -> Nat;
        let main() -> Io/Try(Io/Error, {}) =>
            let (n, marked) = Io/both(fetch(3), Io/Try/run(File/write_all(Path/of_str("${marker}"), Str/to_bytes("ran"))))!;
            let _ = marked!;
            File/write_all(Path/of_str("${report}"), Str/to_bytes(Nat/to_str(n)));
        main()
        "#,
        marker = spelled(&marker),
        report = spelled(&report)
    ));

    let mut bindings = ForeignBindings::empty();
    bindings.define_blocking("/fetch", move |n: u64| match came(|| marker.exists()) {
        true => n * 2,
        false => 0,
    });

    assert_eq!(ran(program, OsHost::with_args(vec![]), bindings), 0);
    assert_eq!(
        std::fs::read(&report).expect("the program wrote its report"),
        b"6"
    );
}

// A call cut while its answer is pending drops the future behind it: the timeout's cancel cuts the call through its row, and the host lets go of what the call waited on.
#[test]
fn a_call_cancelled_while_its_answer_is_pending_drops_the_future() {
    struct Held(std::sync::Arc<std::sync::atomic::AtomicBool>);

    impl Drop for Held {
        fn drop(&mut self) {
            self.0.store(true, std::sync::atomic::Ordering::Release);
        }
    }

    let dropped = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    let mut bindings = ForeignBindings::empty();
    bindings.define_async("/hang", {
        let dropped = std::sync::Arc::clone(&dropped);

        move |_: u64| {
            let held = Held(std::sync::Arc::clone(&dropped));

            async move {
                let _held = held;

                std::future::pending::<u64>().await
            }
        }
    });

    let (system, io) = MockHost::builder().build();
    let program = compiled(
        r#"
        use /std/{Io}
        use /std/time/{Duration}
        foreign hang(Nat) -> Nat;
        let entry() -> /std/Io({}) =>
            let came = Io/timeout(Duration/of_millis(10), hang(1))!;
            /std/print(match came | some(_) => "came" | none() => "timed out" end);
        entry()
        "#,
    );

    assert_eq!(ran(program, system, bindings), 0);
    assert_eq!(io.output(), b"timed out");
    assert!(dropped.load(std::sync::atomic::Ordering::Acquire));
}

// Work on a thread cannot be stopped, so a call cut while its work runs is over once the work has returned, and the rest of the program runs meanwhile: the work returns only once the other branch's tick is in the output, which that branch writes long after the timeout has passed, so a cut that held the program would time the work out, and one that left the work running would write `timed out` ahead of the tick.
#[test]
fn a_cut_waits_for_an_embedder_s_work_while_another_branch_runs() {
    let (system, io) = MockHost::builder().build();
    let io = std::sync::Arc::new(io);
    let ended = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    let mut bindings = ForeignBindings::empty();
    bindings.define_blocking("/work", {
        let (io, ended) = (std::sync::Arc::clone(&io), std::sync::Arc::clone(&ended));

        move |n: u64| {
            let seen = came(|| io.output().starts_with(b"tick "));
            ended.store(seen, std::sync::atomic::Ordering::Release);

            n
        }
    });

    let program = compiled(
        r#"
        use /std/{Io}
        use /std/time/{Duration}
        foreign work(Nat) -> Nat;
        let entry() -> /std/Io({}) =>
            let tick = Io/bind(Io/sleep(Duration/of_millis(50)), (_) => /std/print("tick "));
            let (came, _) = Io/both(Io/timeout(Duration/of_millis(10), work(1)), tick)!;
            /std/print(match came | some(_) => "came" | none() => "timed out" end);
        entry()
        "#,
    );

    assert_eq!(ran(program, system, bindings), 0);
    assert_eq!(io.output(), b"tick timed out");
    assert!(ended.load(std::sync::atomic::Ordering::Acquire));
}
