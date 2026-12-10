//! The `Lift` edges between monads: an action lifted along a declared edge where a `!` runs it and nowhere else, a `Try` lifted by its base, and a missing edge or composite reported by the witness it lacks.

use {crate::test_support::*, curios_common::fill};

// === `/std/Try`: the error channel over a base monad, and its edges. ====

/// A `Try(Io, ..)` region sequences an `Io` action through the one generic `Io` edge, whose premise `Lift(Io, M)` is met by the identity edge at `M = Io`, and a bare `Result` through the `Result` edge; `raise` stops the region and `rescue` handles it, and `run` hands the outcome back as data at the boundary.
#[test]
fn a_try_region_over_io_sequences_io_actions_and_results() {
    let source = r#"
        use /std/{Nat, Str, Result, Try, Io, print}
        pub let step(n: Nat) -> Try(Io, Str, Nat) =>
            let _ = print("s")!;
            let m = Result/success(n + 1)!;
            match m == 3
            | true => Try/raise("three")
            | false => Try/pure(m)
            end;
        pub let twice() -> Try(Io, Str, Nat) =>
            let a = step(1)!;
            let b = step(a)!;
            Try/pure(b);
        let entry() -> /std/Io({}) =>
            let outcome = Try/run(Try/rescue(twice(), (e) => Try/pure(Str/length(e))))!;
            match outcome
            | success(n) => print(Nat/to_str(n))
            | failure(e) => print(e)
            end;
        entry()
        "#;

    // Two steps print `s` each; the second raises at 3, and the rescue answers the error's length, 5.
    assert_eq!(run(source), b"ss5");
}

/// A `Try(Io, ..)` region takes every edge at once: a `Try` over `Io`, an `Io` action, and a bare `Result`.
#[test]
fn a_try_region_over_io_takes_every_declared_edge() {
    let source = r#"
        use /std/{Nat, Str, Result, Try, Io, print}
        pub let sync(n: Nat) -> Try(Io, Str, Nat) =>
            let _ = print("i")!;
            Try/pure(n * 2);
        pub let body() -> Try(Io, Str, Nat) =>
            let a = sync(2)!;
            let _ = print("a")!;
            let b = Result/success(a + 1)!;
            let _ = Result/raise(@Str, @{}, "stop")!;
            Try/pure(b);
        pub let program() -> Io({}) =>
            let outcome = Try/run(body())!;
            match outcome
            | success(n) => print(Nat/to_str(n))
            | failure(e) => print(e)
            end;
        program()
        "#;

    assert_eq!(run(source), b"iastop");
}

/// `Try/run`'s declared result is `M(Result(E, A))` with `M` a binder, which the action's own elaboration solves from its argument: an `Io` outcome sequenced in a `Try` region over `Job` lifts through `Lift(Io, Job)` rather than letting unification guess the region's base.
#[test]
fn running_a_try_lifts_by_the_base_its_argument_was_declared_over() {
    let source = r#"
        use /std/{Nat, Str, Result, Try, Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub let step() -> Try(Io, Str, Nat) =>
            let _ = print("s")!;
            Try/pure(4);
        pub let wrapped() -> Try(Job, Str, Nat) =>
            let outcome = Try/run(step())!;
            let n = outcome!;
            Try/pure(n + 1);
        pub let program() -> Io({}) =>
            let r = Try/run(wrapped()).0!;
            match r
            | success(n) => print(Nat/to_str(n))
            | failure(e) => print(e)
            end;
        program()
        "#;

    assert_eq!(run(source), b"s5");
}

/// `Try/rescue`'s declared result is `Try(M, E, A)` with `M` a binder in a *context* slot, which the action's own elaboration solves from its argument: an `Io`-based rescue sequenced in a `Job`-based `Try` region lifts through the `Try` edge, as the action it wraps would have.
#[test]
fn a_try_action_lifts_by_the_base_its_context_argument_was_declared_over() {
    let source = r#"
        use /std/{Nat, Str, Result, Try, Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub let step() -> Try(Io, Str, Nat) =>
            let _ = print("s")!;
            Try/raise("e");
        pub let rescued() -> Try(Job, Str, {}) =>
            let n = Try/rescue(step(), (e) => Try/pure(4))!;
            let _ = print(Nat/to_str(n))!;
            Try/pure(());
        pub let program() -> Io({}) =>
            let r = Try/run(rescued()).0!;
            match r
            | success(_) => print("!")
            | failure(e) => print(e)
            end;
        program()
        "#;

    assert_eq!(run(source), b"s4!");
}

/// The bind's monad is the region's, supplied before any action is checked, so an action of another monad with no edge into it — here read through a projection — is reported at its own `!` as what it is, and the well-typed actions before it are never blamed: the region is `Job` throughout, not pinned to `Io` by that action.
#[test]
fn an_action_with_no_edge_is_reported_at_its_own_bang() {
    let source = r#"
        use /std/{Nat, Io, print}
        use /std/ops/{Monad}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        let job() -> Job({}) =>
            let _ = jpure(())!;
            let acts = (print("b"), 1);
            let _ = acts.0!;
            jpure(());
        job().0
        "#;

    let error = typecheck(source).expect_err("an action with no edge must refuse");
    assert!(
        error.contains("wanted: `Monad/Lift(Io, Job)`")
            && error.contains("acts.0!")
            && !error.contains("jpure(())!"),
        "expected the report at the projection's own `!`, got: {error}"
    );
}

// === The `Lift` embedding vocabulary and auto-lift at `!`. =======================

/// An action is elaborated by itself before its monad is read, so whatever its form, its type says what it embeds: an action read through a projection, and a `match` sequenced whole, lift at their `!` as a call does.
#[test]
fn an_action_of_any_form_lifts_by_its_type() {
    let source = r#"
            use /std/{Bool, Nat, Str, Io, print}
            use /std/ops/{Monad}
            pub struct Job(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(Job) {
                pure(a) => Job { Io/pure(a) },
                bind(job, next) => Job { Io/bind(job.0, (a) => next(a).0) },
            }
            satisfy Monad/Lift(Io, Job) {
                lift(action) => Job { action },
            }
            pub struct Holder: pub Type {
                Io(Nat),
            }
            pub let three() -> Io(Nat) =>
                Io/pure(3);
            pub let projected(h: Holder) -> Job(Nat) =>
                let n = h.0!;
                Monad/pure(n);
            pub let matched(b: Bool) -> Job(Nat) =>
                let n = match b | true => three() | false => Io/pure(4) end!;
                Monad/pure(n);
            Io/bind(projected(Holder { Io/pure(1) }).0, (a) =>
                Io/bind(matched(false).0, (b) => print(Str/concat(Nat/to_str(a), Nat/to_str(b)))))
            "#;

    assert_eq!(run(source), b"14");
}

/// A base the action's own call fixes through an argument's type is the action's monad, whether the argument's type holds it in its last position or in a context position: each `Try` over `Io` lifts into a `Try` over `Job` through the `Try` edge.
#[test]
fn a_base_an_argument_fixes_is_read_off_the_actions_type() {
    let source = r#"
            use /std/{Nat, Str, Result, Try, Io, print}
            use /std/ops/{Monad}
            pub struct Job(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(Job) {
                pure(a) => Job { Io/pure(a) },
                bind(job, next) => Job { Io/bind(job.0, (a) => next(a).0) },
            }
            satisfy Monad/Lift(Io, Job) {
                lift(action) => Job { action },
            }
            pub struct Wrap(M: (Type) -> Type): pub Type {
                Nat,
            }
            pub struct Wrap2(M: (Type) -> Type, X: Type): pub Type {
                Nat,
            }
            pub let act(@M: (Type) -> Type, use Monad(M), w: Wrap(M)) -> Try(M, Str, Nat) =>
                Try/pure(w.0);
            pub let act2(@M: (Type) -> Type, use Monad(M), w: Wrap2(M, Nat)) -> Try(M, Str, Nat) =>
                Try/pure(w.0);
            pub let last_position(w: Wrap(Io)) -> Try(Job, Str, Nat) =>
                let n = act(w)!;
                Try/pure(n);
            pub let context_position(w: Wrap2(Io, Nat)) -> Try(Job, Str, Nat) =>
                let n = act2(w)!;
                Try/pure(n);
            let shown(r: Result(Str, Nat)) -> Str =>
                match r | success(n) => Nat/to_str(n) | failure(e) => e end;
            Io/bind(Try/run(last_position(Wrap { 1 })).0, (a) =>
                Io/bind(Try/run(context_position(Wrap2 { 2 })).0, (b) => print(Str/concat(shown(a), shown(b)))))
            "#;

    assert_eq!(run(source), b"12");
}

/// A monad a premise names is a monad as a former with a witness is: an action of a rigid `M` sequences in a region of a rigid `N` through the `Lift(M, N)` premise, bare and under a `Try`, and an `Io` action in an `M` region through `Lift(Io, M)`.
#[test]
fn an_action_of_a_rigid_monad_lifts_through_its_premise() {
    let source = r#"
        use /std/{Nat, Str, Try, Io}
        use /std/ops/{Monad}
        pub let bare(@M: (Type) -> Type, @N: (Type) -> Type, use Monad(M), use Monad(N), use Monad/Lift(M, N), a: M(Nat)) -> N(Nat) =>
            let n = a!;
            Monad/pure(n + 1);
        pub let carried(@M: (Type) -> Type, @N: (Type) -> Type, use Monad(M), use Monad(N), use Monad/Lift(M, N), a: Try(M, Str, Nat)) -> Try(N, Str, Nat) =>
            let n = a!;
            Try/pure(n + 1);
        pub let generic(@M: (Type) -> Type, use Monad(M), use Monad/Lift(Io, M)) -> M(Nat) =>
            let n = Io/pure(3)!;
            Monad/pure(n);
        ()
        "#;

    typecheck(source).expect("each premise carries its action");
}

/// An `Io` action sequenced bare inside a region of a monad with a declared edge from `Io`, lifted through that edge with nothing spelled at the call site.
#[test]
fn an_io_action_lifts_into_a_region_with_a_declared_edge() {
    let source = r#"
        use /std/{Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub let job() -> Job({}) =>
            let _ = print("a")!;
            let _ = jpure(())!;
            let _ = print("b")!;
            jpure(());
        job().0
        "#;

    assert_eq!(run(source), b"ab");
}

/// A region's tail embeds an action of another monad by the lift written at it, through the same edge a `!` uses, and so does one ending a match arm, which is a region of its own.
#[test]
fn an_io_tail_is_embedded_by_the_lift_written_at_it() {
    let source = r#"
        use /std/{Bool, Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub let job(flag: Bool) -> Job({}) =>
            let _ = jpure(())!;
            match flag
            | true => Monad/lift(print("t"))
            | false => Monad/lift(print("f"))
            end;
        pub let plain: Job({}) =
            Monad/lift(print("p"));
        Io/bind(job(true).0, (_) => plain.0)
        "#;

    assert_eq!(run(source), b"tp");
}

/// A format print's result is computed from its format string, which the action's type has reduced by the time its monad is read: the print sequences in a `Try` region with nothing spelled, as an `Io` action whose result is written out does.
#[test]
fn a_format_print_lifts_into_a_try_region() {
    let source = r#"
        use /std/{Str, Try, Io, Fmt}
        let first() -> Try(Io, Str, {}) =>
            let _ = Fmt/print("a %\n")(1)!;
            let _ = Fmt/print("b %\n")(2)!;
            Try/pure(());
        first()
        "#;

    assert_eq!(run(source), b"a 1\nb 2\n");
}

/// A lift written at a tail with no declared edge reports the missing embedding as a `!` does, and says it embeds the action, which no `!` sequences.
#[test]
fn a_written_lift_with_no_edge_reports_the_lift_witness() {
    let source = r#"
        use /std/{Io}
        use /std/ops/{Monad}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        pub let job: Job({}) =
            Monad/lift(Io/yield());
        job.0
        "#;

    let error = typecheck(source).expect_err("a missing edge must refuse");
    assert!(
        error.contains("wanted: `Monad/Lift(Io, Job)`")
            && error.contains("needed to embed an `Io` action in this `Job` region"),
        "expected the embedding report, got: {error}"
    );
}

/// The explicit spelling stays available and means the same embedding: `lift` is `/std/ops/Monad/Lift`'s method, its target inferred from the region.
#[test]
fn an_explicit_lift_spells_the_same_embedding() {
    let source = r#"
        use /std/{Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        use /std/ops/Monad/Lift/{lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub let job() -> Job({}) =>
            let _ = lift(print("x"))!;
            jpure(());
        job().0
        "#;

    assert_eq!(run(source), b"x");
}

/// A pair with no declared edge refuses with the missing `Lift` witness — auto-lift consults the table and never invents an embedding.
#[test]
fn a_missing_edge_reports_the_lift_witness() {
    let source = r#"
        use /std/{Io}
        use /std/ops/{Monad}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        pub let job() -> Job({}) =>
            let _ = Io/yield()!;
            jpure(());
        job().0
        "#;

    let error = typecheck(source).expect_err("a missing edge must refuse");
    // The former-eta display fold renders the goal's monads as bare heads, and the embedding diagnosis speaks in terms of the sequencing rather than the synthesized wrapper.
    assert!(
        error.contains("wanted: `Monad/Lift(Io, Job)`")
            && error.contains("needed to sequence an `Io` action in this `Job` region"),
        "expected the embedding report with folded formers, got: {error}"
    );
}

/// A pair of monads spelled through a type alias is reported as written. Unification solves the monads reduced, and `Parse(Str, …)` reduces to its representation — `Of(Str, (input, offset) => Boundary(input, offset))` — so the report reads the monads the auto-lift site named instead: the region's type without its value slot, and the action's declared result the same way.
#[test]
fn a_missing_edge_between_aliased_monads_reports_them_as_written() {
    let source = r#"
        use /std/{Byte, Str, Parse}
        pub let mixed() -> Parse(Str, Byte) =>
            let b = Parse/bytes/byte()!;
            Parse/pure(b);
        /std/Io/pure(())
        "#;

    let error = typecheck(source).expect_err("a byte action in a text region must refuse");
    assert!(
        error.contains("wanted: `/std/ops/Monad/Lift(Parse(/std/Bytes), Parse(Str))`")
            && error.contains(
                "needed to sequence a `Parse(/std/Bytes)` action in this `Parse(Str)` region"
            ),
        "expected the embedding report with the monads as written, got: {error}"
    );
}

/// The same report over a region whose input is a type parameter. `Parse(T)` is a definition applied in part, which reduction leaves as written: a function is opened at as many arguments as it binds, so the report's normalization meets no call to unfold.
#[test]
fn a_missing_edge_in_a_region_over_a_type_parameter_is_reported_as_written() {
    let source = r#"
        use /std/{Byte, Parse}
        use /std/Parse/{Input}
        pub let mixed(@T: Type, use Input(T)) -> Parse(T, Byte) =>
            let b = Parse/bytes/byte()!;
            Parse/pure(b);
        /std/Io/pure(())
        "#;

    let error =
        typecheck(source).expect_err("a byte action in a region over any input must refuse");
    assert!(
        error.contains("wanted: `/std/ops/Monad/Lift(Parse(/std/Bytes), Parse(T))`")
            && error.contains(
                "needed to sequence a `Parse(/std/Bytes)` action in this `Parse(T)` region"
            ),
        "expected the embedding report with the region as written, got: {error}"
    );
}

/// A chain of declared edges that reaches the target without a composite is reported hop by hop — embeddings never chain automatically, and the report says where each hop lives.
#[test]
fn a_missing_composite_reports_the_declared_chain() {
    let source = r#"
        use /std/{Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub struct Sched(A: Type): pub Type {
            Job(A),
        }
        pub let spure(@A: Type, a: A) -> Sched(A) =>
            Sched { jpure(a) };
        pub let sbind(@A: Type, @B: Type, m: Sched(A), f: (A) -> Sched(B)) -> Sched(B) =>
            Sched { jbind(m.0, (a) => f(a).0) };
        satisfy Monad(Sched) {
            pure = spure,
            bind = sbind,
        }
        satisfy Lift(Job, Sched) {
            lift(action) => Sched { action },
        }
        pub let prog() -> Sched({}) =>
            let _ = print("io into sched")!;
            spure(());
        prog().0.0
        "#;

    let error = typecheck(source).expect_err("no composite Io-into-Sched edge exists");
    assert!(
        error.contains("declared embeddings chain from `Io` to `Sched`")
            && error.contains("embeddings never chain automatically"),
        "expected the chain report, got: {error}"
    );
}

/// An action that may fail has no edge into a monad that cannot hold a failure, so no witness is to be declared: the refusal names the function that hands the outcome back where the action stands, and that a region which is itself a `Try` sequences it.
#[test]
fn a_try_sequenced_in_a_region_with_no_edge_for_it_is_told_what_is_written_instead() {
    let error = typecheck(
        r#"
        use /std/{Result, Io, Try, File, Path, print}
        let entry() -> /std/Io({}) =>
            let text = File/read_all(Path/of_str("notes.txt"))!;
            print("read");
        entry()
        "#,
    )
    .expect_err("a `Try` has no edge into `Io`");

    assert!(
        error.contains(
            "needed to sequence a `(x0) => Try(Io, Io/Error, x0)` action in this `Io` region"
        ),
        "expected the missing edge, got: {error}"
    );
    assert!(
        error.contains(
            "`Try/run` hands the action's `Result` back to this region\n│  a region whose own type is a `Try` sequences it"
        ),
        "expected what is written instead, got: {error}"
    );
}

/// The same refusal between two monads neither of which is a `Try` offers no runner: an edge between them is the reader's to declare.
#[test]
fn a_missing_edge_between_monads_that_hold_no_failure_offers_no_runner() {
    let error = typecheck(
        r#"
        use /std/{Io}
        use /std/ops/{Monad}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub let jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub let jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        pub let job() -> Job({}) =>
            let _ = Io/yield()!;
            jpure(());
        job().0
        "#,
    )
    .expect_err("no Io-into-Job edge exists");

    assert!(
        error.contains("no witness") && error.contains("Lift"),
        "expected the missing edge, got: {error}"
    );
    assert!(!error.contains("hands the action's"), "{error}");
}

/// An action of another monad where no `!` runs it is no lift, though the edge is declared: at a region's tail, an argument, an annotation and a list element alike, it is refused as a mismatch that names the lift to write.
#[test]
fn an_action_of_another_monad_where_no_bang_runs_it_is_refused() {
    let source = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Io, List}
            use /std/ops/{Monad}
            pub struct Job(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(Job) {
                pure(a) => Job { Io/pure(a) },
                bind(job, next) => Job { Io/bind(job.0, (a) => next(a).0) },
            }
            satisfy Monad/Lift(Io, Job) {
                lift(action) => Job { action },
            }
            pub let three() -> Io(Nat) =>
                Io/pure(3);
            pub let takes(j: Job(Nat)) -> Job(Nat) =>
                j;
            ${body}
            ()
            "#,
            body = body,
        )
    };

    for body in [
        "pub let tail() -> Job(Nat) => three();",
        "pub let argument() -> Job(Nat) => takes(three());",
        "pub let annotated() -> Job(Nat) => let j: Job(Nat) = three(); j;",
        "pub let listed() -> List(Job(Nat)) => [three()];",
    ] {
        let error = typecheck(&source(body)).expect_err("an action no `!` runs is no lift");
        assert!(
            error.contains("monad mismatch")
                && error.contains("write `Monad/lift(action)` to embed it here"),
            "{body}: {error}"
        );
    }
}
