//! Descriptions run side by side through `/std/Io`'s public surface: waiting on a handle, a timer or a cell and resuming, a scope and its children, the combinators and the branches they cancel, brackets released on every exit, and the deadlock the host reports.

use {crate::test_support::*, curios_common::fill, curios_native::test_support::*};

/// A host whose monotonic clock climbs one second per reading, so a sleeper's deadline is passed by the scripted ramp rather than by waiting.
fn ticking() -> (MockHost, MockIo) {
    MockHost::builder().mono((0..40i64).map(|s| (s, 0))).build()
}

// A response scripted in two chunks reaches the reader only through a wait: the first read spends chunk one, the second answers would-block and the read suspends on a watch of the socket, the host's wait arms chunk two, and the drain runs on to the end. A host that is always ready never takes that path, which is why the chunked script exists.
#[test]
fn a_read_waits_and_resumes_across_a_chunk_boundary() {
    let (system, io) = MockHost::builder()
        .net_chunks([("example.com:80", vec!["ab", "cd"])])
        .build();
    run_text(
        r#"
        use /std/{Str, Bytes, Show, Try, Io, Proc}
        use /std/tcp/{Socket}
        use /std/ops/{Monad}
        let exchange(@s: Io/Scope, c: Socket(s)) -> Try(Io/Scoped(s), Io/Error, Bytes) =>
            let () = Io/write(c, Str/to_bytes("GET /\r\n\r\n"))!;
            let r = Io/Reader/new(c)!;
            Io/Reader/rest(r);
        let program() -> Io({}) =>
            let r = Try/run(Try/scope((s) => let opened = Socket/connect(s, "example.com", /std/tcp/Port/of_nat(80))!; Monad/lift(exchange(opened))))!;
            match r
            | success(response) => Io/bind(Try/run(Io/write(Proc/stdout, response)), (_) => Io/pure(()))
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"abcd");
}

// A stream read sequenced into a write: the standard input's read completes without waiting under the mock.
#[test]
fn a_stream_read_sequences_into_a_write() {
    let (system, io) = MockHost::builder().stdin_lines(["hello"]).build();
    run_text(
        r#"
        use /std/{Io, Try, Proc}
        let program() -> Io({}) =>
            let r = Try/run(Io/read(Proc/stdin, 1024))!;
            match r
            | success(bytes(bytes, @_)) => Io/bind(Try/run(Io/write(Proc/stdout, bytes)), (_) => Io/pure(()))
            | success(ended()) => Io/pure(())
            | failure(_) => Io/pure(())
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"hello\n");
}

// A scope answers with its body, and a child the body joins runs to its answer first: the body spawns the child, writes "root;" and waits on the child's task; the child, started at the scope's next pass, yields, writes "child;" and answers 5; the body resumes and answers 5 + 2.
#[test]
fn a_scope_answers_with_its_body_after_the_child_it_joins() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Option, Show, Io}
        use /std/ops/{Monad}
        let child() -> Io(Nat) =>
            let _ = Io/yield()!;
            let _ = /std/print("child;")!;
            Io/pure(5);
        let root(s: Io/Scope) -> Io/Within(s, Option(Nat)) =>
            let f = Io/Scope/spawn(s, child())!;
            let _ = /std/print("root;")!;
            let c = Io/Scope/Task/join(f)!;
            Monad/pure(Option/map(c, (n) => n + 2));
        let entry() -> /std/Io({}) =>
            let n = Io/scope(root)!;
            /std/print(Show/show(n));
        entry()
        "#),
        b"root;child;some(7)"
    );
}

// A scope composes inside a child of another: the inner scope's child yields and answers 3, the inner body answers 4, and the outer body, which wrote while its child ran, answers 40.
#[test]
fn a_scope_inside_a_child_of_another_composes() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Option, Show, Io}
        use /std/ops/{Monad}
        let leaf() -> Io(Nat) =>
            let _ = Io/yield()!;
            Io/pure(3);
        let inner(s: Io/Scope) -> Io/Within(s, Option(Nat)) =>
            let f = Io/Scope/spawn(s, leaf())!;
            let n = Io/Scope/Task/join(f)!;
            Monad/pure(Option/map(n, (n) => n + 1));
        let outer(s: Io/Scope) -> Io/Within(s, Option(Option(Nat))) =>
            let f = Io/Scope/spawn(s, Io/scope(inner))!;
            let _ = /std/print("outer;")!;
            let n = Io/Scope/Task/join(f)!;
            Monad/pure(Option/map(n, (n) => Option/map(n, (n) => n * 10)));
        let entry() -> /std/Io({}) =>
            let n = Io/scope(outer)!;
            /std/print(Show/show(n));
        entry()
        "#),
        b"outer;some(some(40))"
    );
}

// `all` answers each action's answer in the actions' order: both complete when first advanced, writing "a;" then "b;", and the answers [1, 2], read by their positions with no case for one missing, sum to 3.
#[test]
fn all_answers_in_the_order_of_its_actions() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Io, List}
        let program() -> Io({}) =>
            let rs = Io/all([
                Io/bind(/std/print("a;"), (_) => Io/pure(1)),
                Io/bind(/std/print("b;"), (_) => Io/pure(2))
            ])!;
            /std/print(Nat/to_str(Nat/add(List/Sized/get(rs, 0), List/Sized/get(rs, 1))));
        program()
        "#),
        b"a;b;3"
    );
}

// `race` cancels a loser it started before it answers: the slow branch enters its bracket and sleeps, the fast one answers 10, and the slow one's release runs where it waits — before the race answers — while its body never writes.
#[test]
fn race_cancels_a_started_loser_and_runs_its_release_before_answering() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Nat, Io}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let slow() -> Io(Nat) =>
            let _ = Io/sleep(Duration/of_secs(60))!;
            let _ = /std/print("slow;")!;
            Io/pure(20);
        let program() -> Io({}) =>
            let v = Io/select([
                Io/scope((scope) => let _ = Io/Scope/defer(scope, (_) => Monad/lift(/std/print("released;")))!; Monad/lift(slow())),
                Io/bind(/std/print("fast;"), (_) => Io/pure(10))
            ])!;
            /std/print(Nat/to_str(v));
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"fast;released;10");
}

// A description is inert until performed: building a stream read and discarding it does not touch the standard input, so the read performed after it still sees "hello".
#[test]
fn constructing_a_read_performs_no_effect() {
    let (system, io) = MockHost::builder().stdin_lines(["hello"]).build();
    run_text(
        r#"
        use /std/{Str, Io, Try, Proc}
        let discarded: Try(Io, Io/Error, Io/Chunk) = Io/read(Proc/stdin, 100);
        let entry() -> /std/Io({}) =>
            let r = Try/run(Io/read(Proc/stdin, 100))!;
            match r
            | success(bytes(bytes, @_)) => Io/bind(Try/run(Io/write(Proc/stdout, bytes)), (_) => Io/pure(()))
            | success(ended()) => /std/print("<eof>")
            | failure(_) => /std/print("<err>")
            end;
        entry()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"hello\n");
}

// A child still waiting when its scope's body answers is cancelled where it waits, and the bracket it entered is released: the child sends a notification from inside its bracket and sleeps far past the test, the body waits for the notification, writes "root;" and answers, and the child's release runs before the scope does.
#[test]
fn a_scope_cancels_a_child_still_waiting_when_its_body_answers() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Io, Channel}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let child(started: Channel({})) -> Io({}) =>
            let _ = Channel/try_push(started, ())!;
            let _ = Io/sleep(Duration/of_secs(1000))!;
            /std/print("child;");
        let body(s: Io/Scope) -> Io/Within(s, {}) =>
            let started = Channel/new(@{}, 1)!;
            let _ = Io/Scope/spawn(s, Io/scope((scope) => let _ = Io/Scope/defer(scope, (_) => Monad/lift(/std/print("released;")))!; Monad/lift(child(started))))!;
            let _ = Channel/take(started)!;
            Monad/lift(/std/print("root;"));
        let entry() -> /std/Io({}) =>
            let _ = Io/scope(body)!;
            /std/print("ended");
        entry()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"root;released;ended");
}

// `join_all` holds the body until every child it spawned has ended, so nothing is left for the scope to cancel: both sleepers write, in deadline order, before the scope answers.
#[test]
fn join_all_holds_the_body_until_every_child_has_ended() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Int, Io}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let child(seconds: Int, mark: Str) -> Io({}) =>
            let _ = Io/sleep(Duration/of_secs(seconds))!;
            /std/print(mark);
        let body(s: Io/Scope) -> Io/Within(s, {}) =>
            let _ = Io/Scope/spawn(s, child(5, "late;"))!;
            let _ = Io/Scope/spawn(s, child(2, "early;"))!;
            Monad/lift(Io/Scope/join_all(s));
        let entry() -> /std/Io({}) =>
            let _ = Io/scope(body)!;
            /std/print("done");
        entry()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"early;late;done");
}

// The success path: a bracket's release runs at its exit, after the body.
#[test]
fn a_brackets_release_runs_when_its_body_completes() {
    assert_eq!(
        run(r#"
        use /std/{Str, Io}
        use /std/ops/{Monad}
        let program: Io({}) =
            Io/scope((scope) => let _ = Io/Scope/defer(scope, (_) => Monad/lift(/std/print("closed;")))!; Monad/lift(/std/print("body;")));
        program
        "#),
        b"body;closed;"
    );
}

// A bracket's release runs once, at the exit: the program goes on after it, and nothing runs the release again.
#[test]
fn a_brackets_release_runs_once() {
    assert_eq!(
        run(r#"
        use /std/{Str, Io}
        use /std/ops/{Monad}
        let program() -> Io({}) =>
            let _ = Io/scope((scope) => let _ = Io/Scope/defer(scope, (_) => Monad/lift(/std/print("closed;")))!; Monad/lift(/std/print("body;")))!;
            /std/print("after;");
        program()
        "#),
        b"body;closed;after;"
    );
}

#[test]
fn heterogeneous_existential_task_list_through_a_generic_map() {
    // An `List` of existential-boxed tasks of DIFFERENT result types, mapped by a generic HOF whose body does an indirect closure call on a continuation pulled out of the box. The arity-1 closure definition is inlined away by the specializer, leaving the `call_indirect` with no surviving definition — the codegen path that needs the call-site arity among `clsr_arities`.
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, List, Io}
        induct Susp(A : Type) : Type
        | now(A)
        | later(() -> Susp(A))
        end
        let Box : Type = { A : Type, t : Susp(A) };
        let boxes : List(Box) =
            [(Nat, Susp/now(7)), ({}, Susp/now(()))];
        let entry() -> /std/Io({}) =>
            let stepped = List/map(boxes, (b : Box) =>
                let next: Box =
                    match b.t
                    | now(a) => (b.A, Susp/now(a))
                    | later(k) => (b.A, k())
                    end;
                next);
            let _ = /std/print(Nat/to_str(List/length(stepped)))!;
            /std/Io/pure(());
        entry()
        "#),
        b"2"
    );
}

// A sleep is a wait on a timer of its own: the program suspends on it, and the host's wait ends once the scripted clock passes the deadline.
#[test]
fn sleep_waits_until_the_clock_passes_the_deadline() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Io}
        use /std/time/{Duration}
        let program() -> Io({}) =>
            let _ = Io/sleep(Duration/of_secs(5))!;
            /std/print("woke;");
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"woke;");
}

// Two branches sleep three and six seconds side by side: each wakes when its own deadline passes, in deadline order, and `both` answers once both have.
#[test]
fn both_wakes_its_sleepers_in_deadline_order() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Io}
        use /std/time/{Duration}
        let mark(m: Str) -> Io({}) =>
            /std/print(m);
        let program() -> Io({}) =>
            let _ = Io/both(
                Io/bind(Io/sleep(Duration/of_secs(6)), (_) => mark("b;")),
                Io/bind(Io/sleep(Duration/of_secs(3)), (_) => mark("a;")))!;
            mark("done");
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"a;b;done");
}

// The body completes when first advanced, so the timeout answers it through `some`, and the deadline's timer, started beside it, is cancelled.
#[test]
fn timeout_answers_some_when_the_body_finishes_first() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Nat, Io}
        use /std/time/{Duration}
        let program() -> Io({}) =>
            let r = Io/timeout(Duration/of_secs(5), Io/pure(42))!;
            match r
            | some(v) => /std/print(Nat/to_str(v))
            | none() => /std/print("none")
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"42");
}

// A body that never waits is answered however late it ends: nothing cancels it where it does not wait, and what it took is taken. The change to the box stands and its answer is given, past a deadline of nothing.
#[test]
fn timeout_gives_the_answer_of_a_body_that_never_waits_however_late() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Nat, Io, Box}
        use /std/time/{Duration}
        let program() -> Io({}) =>
            let counter = Box/new(@Nat, 41)!;
            let r = Io/timeout(Duration/zero, Box/change(counter, (n: Nat) => (n + 1, n + 1)))!;
            match r
            | some(v) => /std/print(Nat/to_str(v))
            | none() => /std/print("none")
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"42");
}

// The deadline passes first: the two-second timer wakes and wins, and the fifty-second body, which holds a bracket, is cancelled while it sleeps — its release runs, told it was cancelled, before the timeout answers `none`.
#[test]
fn timeout_cancels_the_body_and_runs_its_release_before_answering_none() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Nat, Io}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let body() -> Io(Nat) =>
            let _ = Io/sleep(Duration/of_secs(50))!;
            let _ = /std/print("body;")!;
            Io/pure(0);
        let released(ended: Io/Scope/Ended) -> Io({}) =>
            /std/print(match ended | finished() => "finished;" | cancelled() => "cancelled;" end);
        let program() -> Io({}) =>
            let r = Io/timeout(Duration/of_secs(2), Io/scope((scope) => let _ = Io/Scope/defer(scope, (how) => Monad/lift(released(how)))!; Monad/lift(body())))!;
            match r
            | some(v) => /std/print("some")
            | none() => /std/print("none;")
            end;
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"cancelled;none;");
}

// Both branches sleep: the two-second branch wakes, writes and wins with 1, and the sixty-second loser is cancelled where it sleeps, its release running before the race answers and its body never.
#[test]
fn race_of_two_sleeps_answers_the_earlier_and_cancels_the_later() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Nat, Io}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let quick() -> Io(Nat) =>
            let _ = Io/sleep(Duration/of_secs(2))!;
            let _ = /std/print("quick;")!;
            Io/pure(1);
        let slow() -> Io(Nat) =>
            let _ = Io/sleep(Duration/of_secs(60))!;
            let _ = /std/print("slow;")!;
            Io/pure(2);
        let program() -> Io({}) =>
            let v = Io/select([quick(), Io/scope((scope) => let _ = Io/Scope/defer(scope, (_) => Monad/lift(/std/print("released;")))!; Monad/lift(slow()))])!;
            /std/print(Nat/to_str(v));
        program()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"quick;released;1");
}

// A selection over no actions waits on nothing, so at the top of a program nothing can ever end it: the host reports the deadlock rather than waiting for good.
#[test]
fn a_selection_over_no_actions_at_the_top_is_a_deadlock() {
    let (system, io) = MockHost::builder().build();
    let _ = run_text(
        r#"
        use /std/{Nat, Io}
        let stuck() -> Io(Nat) =>
            Io/select(@Nat, []);
        let entry() -> /std/Io({}) =>
            let _ = stuck()!;
            /std/print("finished");
        entry()
        "#,
        system,
    );
    assert_eq!(io.errors(), curios_abi::DEADLOCK.as_bytes());
}

// A notification through a capacity-one channel wakes its waiter, and one sent before anyone waits is kept, so the second wait answers at once rather than waiting on a notification already sent.
#[test]
fn a_notification_wakes_its_waiter_and_one_sent_before_anyone_waits_is_kept() {
    let (system, io) = ticking();
    run_text(
        r#"
        use /std/{Str, Io, Channel}
        use /std/time/{Duration}
        use /std/ops/{Monad}
        let notifier(s: Channel({})) -> Io({}) =>
            let _ = Io/sleep(Duration/of_secs(1))!;
            let _ = /std/print("notify ")!;
            let _ = Channel/try_push(s, ())!;
            Io/pure(());
        let body(scope: Io/Scope) -> Io/Within(scope, {}) =>
            let s = Channel/new(@{}, 1)!;
            let _ = Io/Scope/spawn(scope, notifier(s))!;
            let _ = /std/print("wait ")!;
            let _ = Channel/take(s)!;
            let _ = /std/print("woken ")!;
            let _ = Channel/try_push(s, ())!;
            let _ = Channel/take(s)!;
            Monad/lift(/std/print("again"));
        Io/scope(body)
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"wait notify woken again");
}

// A selection takes nothing out of a source that does not win it. Both channels hold a value and both takes could answer, so the losing take is what proves it: a selection that ran both to their ends would have taken from both.
#[test]
fn a_selection_keeps_the_value_of_the_take_it_did_not_choose() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Option, Io, Channel}
        let shown(o: Option(Nat)) -> Str =>
            match o | some(n) => Nat/to_str(n) | none() => "none" end;
        let left(t: Channel/Take(Nat)) -> Str =>
            match t | item(n) => Nat/to_str(n) | empty() => "empty" | ended() => "ended" end;
        let program() -> Io({}) =>
            let a = Channel/new(@Nat, 4)!;
            let b = Channel/new(@Nat, 4)!;
            let _ = Channel/push(a, 10)!;
            let _ = Channel/push(b, 20)!;
            let w = Io/select([
                Io/bind(Channel/take(a), (o) => Io/pure(("a", o))),
                Io/bind(Channel/take(b), (o) => Io/pure(("b", o)))])!;
            let rest_a = Channel/try_take(a)!;
            let rest_b = Channel/try_take(b)!;
            /std/print(
                Str/flatten(
                    [w.0, " ", shown(w.1), " ", left(rest_a), " ", left(rest_b)]));
        program()
        "#),
        b"a 10 empty 20"
    );
}

// Enqueueing is complete before receipt. A reply future makes the acknowledgement explicit, and joining the feeder keeps the body alive until it observes that fill. The body runs on to its take before the child it spawned starts, so the receiving comes first.
#[test]
fn a_sender_waits_for_acknowledgement_after_its_message_is_taken() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Option, Io, print, Channel}
        use /std/Io/{Future}
        use /std/ops/{Monad}
        let feeder(s: Channel({Nat, Future({})})) -> Io({}) =>
            let ack = Future/new()!;
            let _ = Channel/push(s, (7, ack))!;
            let _ = print("queued ")!;
            let _ = Future/wait(ack)!;
            print("acknowledged");
        let body(scope: Io/Scope) -> Io/Within(scope, {}) =>
            let c = Channel/new(@{Nat, Future({})}, 1)!;
            let task = Io/Scope/spawn(scope, feeder(c))!;
            let _ = print("receiving ")!;
            let got = Channel/take(c)!;
            let _ = match got
                | some((n, ack)) =>
                    let _ = print(Nat/to_str(n))!;
                    let _ = print(" ")!;
                    Future/fill(ack, ())
                | none() => Io/pure(())
                end!;
            let _ = Io/Scope/Task/join(task)!;
            Monad/pure(());
        Io/scope(body)
        "#),
        b"receiving queued 7 acknowledged"
    );
}

// Closing hands back what is already queued before it ends the stream, so a reader drains rather than losing the tail. Beside it, each attempt that does not wait answers its own outcome: a push at capacity is `full` and one after the close `closed`, and a take from an open channel with nothing queued is `empty` where one from a closed and drained channel is `ended`.
#[test]
fn a_closed_channel_drains_before_it_ends() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Bool, Option, Io, Channel}
        let shown(o: Option(Nat)) -> Str =>
            match o | some(n) => Nat/to_str(n) | none() => "end" end;
        let said(b: Bool) -> Str =>
            match b | true => "true" | false => "false" end;
        let pushed(p: Channel/Push) -> Str =>
            match p | taken() => "taken" | full() => "full" | closed() => "closed" end;
        let left(t: Channel/Take(Nat)) -> Str =>
            match t | item(n) => Nat/to_str(n) | empty() => "empty" | ended() => "ended" end;
        let program() -> Io({}) =>
            let c = Channel/new(@Nat, 2)!;
            let nothing_yet = Channel/try_take(c)!;
            let _ = Channel/push(c, 1)!;
            let _ = Channel/push(c, 2)!;
            let full = Channel/try_push(c, 3)!;
            let _ = Channel/finish(c)!;
            let refused = Channel/try_push(c, 3)!;
            let first = Channel/take(c)!;
            let second = Channel/take(c)!;
            let ended = Channel/take(c)!;
            let drained = Channel/try_take(c)!;
            let after = Channel/push(c, 4)!;
            /std/print(
                Str/flatten(
                    [
                        left(nothing_yet),
                        " ",
                        pushed(full),
                        " ",
                        pushed(refused),
                        " ",
                        shown(first),
                        " ",
                        shown(second),
                        " ",
                        shown(ended),
                        " ",
                        left(drained),
                        " ",
                        said(after)]));
        program()
        "#),
        b"empty full closed 1 2 end ended false"
    );
}

// A task is typed by the scope that runs it, so a body that answers with one is refused where it does: joined past its scope, which has cancelled it by then, it would be waited on for ever. The same child joined in the body is accepted.
#[test]
fn a_task_is_no_answer_of_the_scope_that_runs_it() {
    let joined = |body: &str| {
        typecheck(&fill!(
            "use /std/{Io, Nat, Option}\nuse /std/ops/{Monad}\nlet entry() -> Io(Option(Nat)) =>\n    ${body};\nIo/bind(entry(), (_) => Io/pure(()))",
            body
        ))
    };
    assert_eq!(
        joined(
            "Io/scope((s) => let t = Io/Scope/spawn(s, Io/pure(1))!; Monad/lift(Io/Scope/Task/join(t)))"
        ),
        Ok(())
    );
    let refused = joined(
        "Io/bind(Io/scope((s) => Io/Scope/spawn(s, Io/pure(1))), (t) => Io/pure(Option/none()))",
    )
    .expect_err("a task is no answer of its scope");
    assert!(
        refused.contains("cannot be `Io/Scope/Task(s, Nat)`"),
        "{refused}"
    );
}

/// A program whose scopes hold tasks: what each route a join might leave its scope by is written over.
fn tasked(program: &str) -> Result<(), String> {
    typecheck(&fill!(
        r#"
        use /std/{Box, Io, Nat, Option}
        use /std/ops/{Monad}
        ${program}
        "#,
        program
    ))
}

// An action names the scope it runs in, so a join is no answer of the scope whose child it waits for; the join made there is.
#[test]
fn a_join_is_no_answer_of_the_scope_it_waits_in() {
    let answering = |answer: &str| {
        tasked(&fill!(
            r#"
            let entry() -> Io({}) =>
                let _ = Io/scope((s) =>
                    let task = Io/Scope/spawn(s, Io/pure(1))!;
                    ${answer})!;
                Io/pure(());
            entry()
            "#,
            answer
        ))
    };

    assert_eq!(answering("Io/Scope/Task/join(task)"), Ok(()));
    let refused = answering("Monad/pure(Io/Scope/Task/join(task))")
        .expect_err("a join leaves the scope it waits in");
    assert!(refused.contains("binder out of scope"), "{refused}");
}

// A child of a scope outlives the scopes opened inside it, so it joins no task of theirs; a child of an inner scope joins a task of the outer one.
#[test]
fn a_child_joins_a_task_of_its_own_scope_or_of_one_around_it() {
    let joining = |spawned: &str, joined: &str| {
        tasked(&fill!(
            r#"
            Io/scope((outer) =>
                Io/Scope/inside(outer, (inner) =>
                    let task = Io/Scope/spawn(${spawned}, Io/pure(1))!;
                    let _ = Io/Scope/spawn(${joined}, Io/Scope/Task/join(task))!;
                    Monad/pure(())))
            "#,
            spawned,
            joined
        ))
    };

    assert_eq!(joining("outer", "inner"), Ok(()));
    assert_eq!(joining("inner", "inner"), Ok(()));
    let refused = joining("inner", "outer")
        .expect_err("a child of the outer scope joins a task of the inner");
    assert!(
        refused.contains("nothing discharged `Io/Scope/Outlives(inner, outer)`"),
        "{refused}"
    );
}

// A scope stored beside its task leaves with it, and is then no scope the reader runs in: neither the join nor a spawn into it is accepted there, and what was stored may still be looked at.
#[test]
fn a_scope_stored_beside_its_task_is_used_in_no_other() {
    let using = |used: &str| {
        tasked(&fill!(
            r#"
            let Kept: Type = Option({s: Io/Scope, t: Io/Scope/Task(s, Nat)});
            let store(s: Io/Scope, kept: Box(Kept)) -> Io/Within(s, {}) =>
                let task = Io/Scope/spawn(s, Io/pure(1))!;
                Monad/lift(Box/set(kept, Option/some((s, task))));
            let look(other: Io/Scope, kept: Box(Kept)) -> Io/Within(other, {}) =>
                let held = Box/get(kept)!;
                match held
                | none() => Monad/pure(())
                | some((s, t)) =>
                    ${used}
                    Monad/pure(())
                end;
            let entry() -> Io({}) =>
                let kept = Box/new(@Kept, Option/none())!;
                let () = Io/scope((s) => store(s, kept))!;
                Io/scope((other) => look(other, kept));
            entry()
            "#,
            used
        ))
    };

    assert_eq!(using("let _ = Box/get(kept)!;"), Ok(()));
    for used in [
        "let _ = Io/Scope/Task/join(t)!;",
        "let _ = Io/Scope/spawn(s, Io/pure(2))!;",
    ] {
        let refused = using(used).expect_err("a stored scope is used in another");
        assert!(
            refused.contains("expected: `Io/Within(other, "),
            "{refused}"
        );
    }
}
