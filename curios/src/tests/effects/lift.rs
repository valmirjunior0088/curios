//! The `Lift` edges between monads: an action lifted along a declared edge where a `!` runs it and nowhere else, a transformer lifted by its base, and a missing edge or composite reported by the witness it lacks.

use {crate::test_support::*, curios_common::fill};

// === `/std/Io/Try` and its edges, and a transformer's own over another base. ====

/// A `Try` region sequences an `Io` action through the `Io` edge, and a bare `Result` through the `Result` edge; `raise` stops the region and `rescue` handles it, and `run` hands the outcome back as data at the boundary.
#[test]
fn a_try_region_over_io_sequences_io_actions_and_results() {
    let source = r#"
        use /std/{Nat, Str, Result, Io, print}
        pub def step(n: Nat) -> Io/Try(Str, Nat) =>
            let _ = print("s")!;
            let m = Result/success(n + 1)!;
            match m == 3
            | true => Io/Try/raise("three")
            | false => Io/Try/pure(m)
            end;
        pub def twice() -> Io/Try(Str, Nat) =>
            let a = step(1)!;
            let b = step(a)!;
            Io/Try/pure(b);
        def entry() -> /std/Io({}) =>
            let outcome = Io/Try/run(Io/Try/rescue(twice(), (e) => Io/Try/pure(Str/length(e))))!;
            match outcome
            | success(n) => print(Nat/to_str(n))
            | failure(e) => print(e)
            end;
        entry()
        "#;

    // Two steps print `s` each; the second raises at 3, and the rescue answers the error's length, 5.
    assert_eq!(run(source), b"ss5");
}

/// A `Try` region takes every edge at once: a `Try` of its failure, an `Io` action, and a bare `Result`.
#[test]
fn a_try_region_over_io_takes_every_declared_edge() {
    let source = r#"
        use /std/{Nat, Str, Result, Io, print}
        pub def sync(n: Nat) -> Io/Try(Str, Nat) =>
            let _ = print("i")!;
            Io/Try/pure(n * 2);
        pub def body() -> Io/Try(Str, Nat) =>
            let a = sync(2)!;
            let _ = print("a")!;
            let b = Result/success(a + 1)!;
            let _ = Result/raise(@Str, @{}, "stop")!;
            Io/Try/pure(b);
        pub def program() -> Io({}) =>
            let outcome = Io/Try/run(body())!;
            match outcome
            | success(n) => print(Nat/to_str(n))
            | failure(e) => print(e)
            end;
        program()
        "#;

    assert_eq!(run(source), b"iastop");
}

/// `Over/run`'s declared result is `M(Result(E, A))` with `M` a binder, which the action's own elaboration solves from its argument: an `Io` outcome sequenced in an `Over` region over `Job` lifts through `Lift(Io, Job)` rather than letting unification guess the region's base.
#[test]
fn running_a_try_lifts_by_the_base_its_argument_was_declared_over() {
    let source = [
        OVER,
        r#"
        use /std/{Nat, Str, Result, Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub def step() -> Over(Io, Str, Nat) =>
            let _ = print("s")!;
            Over/pure(4);
        pub def wrapped() -> Over(Job, Str, Nat) =>
            let outcome = Over/run(step())!;
            let n = outcome!;
            Over/pure(n + 1);
        pub def program() -> Io({}) =>
            let r = Over/run(wrapped()).0!;
            match r
            | success(n) => print(Nat/to_str(n))
            | failure(e) => print(e)
            end;
        program()
        "#,
    ]
    .concat();

    assert_eq!(run(&source), b"s5");
}

/// `Over/rescue`'s declared result is `Over(M, E, A)` with `M` a binder in a *context* slot, which the action's own elaboration solves from its argument: an `Io`-based rescue sequenced in a `Job`-based `Over` region lifts through the edge between the two bases, as the action it wraps would have.
#[test]
fn a_try_action_lifts_by_the_base_its_context_argument_was_declared_over() {
    let source = [
        OVER,
        r#"
        use /std/{Nat, Str, Result, Io, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub def step() -> Over(Io, Str, Nat) =>
            let _ = print("s")!;
            Over/raise("e");
        pub def rescued() -> Over(Job, Str, {}) =>
            let n = Over/rescue(step(), (e) => Over/pure(4))!;
            let _ = print(Nat/to_str(n))!;
            Over/pure(());
        pub def program() -> Io({}) =>
            let r = Over/run(rescued()).0!;
            match r
            | success(_) => print("!")
            | failure(e) => print(e)
            end;
        program()
        "#,
    ]
    .concat();

    assert_eq!(run(&source), b"s4!");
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        def job() -> Job({}) =>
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
            pub def three() -> Io(Nat) =>
                Io/pure(3);
            pub def projected(h: Holder) -> Job(Nat) =>
                let n = h.0!;
                Monad/pure(n);
            pub def matched(b: Bool) -> Job(Nat) =>
                let n = match b | true => three() | false => Io/pure(4) end!;
                Monad/pure(n);
            Io/bind(projected(Holder { Io/pure(1) }).0, (a) =>
                Io/bind(matched(false).0, (b) => print(Str/concat(Nat/to_str(a), Nat/to_str(b)))))
            "#;

    assert_eq!(run(source), b"14");
}

/// A base the action's own call fixes through an argument's type is the action's monad, whether the argument's type holds it in its last position or in a context position: each `Over` over `Io` lifts into one over `Job` through the edge between the two bases.
#[test]
fn a_base_an_argument_fixes_is_read_off_the_actions_type() {
    let source = [
        OVER,
        r#"
            use /std/{Nat, Str, Result, Io, print}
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
            pub def act(@M: (Type) -> Type, use Monad(M), w: Wrap(M)) -> Over(M, Str, Nat) =>
                Over/pure(w.0);
            pub def act2(@M: (Type) -> Type, use Monad(M), w: Wrap2(M, Nat)) -> Over(M, Str, Nat) =>
                Over/pure(w.0);
            pub def last_position(w: Wrap(Io)) -> Over(Job, Str, Nat) =>
                let n = act(w)!;
                Over/pure(n);
            pub def context_position(w: Wrap2(Io, Nat)) -> Over(Job, Str, Nat) =>
                let n = act2(w)!;
                Over/pure(n);
            def shown(r: Result(Str, Nat)) -> Str =>
                match r | success(n) => Nat/to_str(n) | failure(e) => e end;
            Io/bind(Over/run(last_position(Wrap { 1 })).0, (a) =>
                Io/bind(Over/run(context_position(Wrap2 { 2 })).0, (b) => print(Str/concat(shown(a), shown(b)))))
            "#,
    ]
    .concat();

    assert_eq!(run(&source), b"12");
}

/// A monad a premise names is a monad as a former with a witness is: an action of a rigid `M` sequences in a region of a rigid `N` through the `Lift(M, N)` premise, bare and under a transformer, and an `Io` action in an `M` region through `Lift(Io, M)`.
#[test]
fn an_action_of_a_rigid_monad_lifts_through_its_premise() {
    let source = [
        OVER,
        r#"
        use /std/{Nat, Str, Io}
        use /std/ops/{Monad}
        pub def bare(@M: (Type) -> Type, @N: (Type) -> Type, use Monad(M), use Monad(N), use Monad/Lift(M, N), a: M(Nat)) -> N(Nat) =>
            let n = a!;
            Monad/pure(n + 1);
        pub def carried(@M: (Type) -> Type, @N: (Type) -> Type, use Monad(M), use Monad(N), use Monad/Lift(M, N), a: Over(M, Str, Nat)) -> Over(N, Str, Nat) =>
            let n = a!;
            Over/pure(n + 1);
        pub def generic(@M: (Type) -> Type, use Monad(M), use Monad/Lift(Io, M)) -> M(Nat) =>
            let n = Io/pure(3)!;
            Monad/pure(n);
        ()
        "#,
    ]
    .concat();

    typecheck(&source).expect("each premise carries its action");
}

/// A former whose `Monad` is a premise is a monad as one with a declared witness is: its action is embedded in another's region through the premise that says how, and is refused where none does.
#[test]
fn an_action_whose_monad_is_a_premise_lifts_through_another() {
    let program = |edge: &str| {
        fill!(
            r#"
        use /std/{Nat, Io}
        use /std/ops/{Monad}
        pub struct Box(A: Type): pub Type { A }
        pub def opened(use Monad(Box)${edge}, held: Box(Nat)) -> Io(Nat) =>
            let n = held!;
            Io/pure(n);
        ()
        "#,
            edge
        )
    };

    typecheck(&program(", use Monad/Lift(Box, Io)")).expect("the premise carries the action");
    let refused = typecheck(&program("")).expect_err("nothing carries the action");
    assert!(
        refused.contains("Monad/Lift(Box, Io)") && !refused.contains("not a monad"),
        "{refused}"
    );
}

/// A premise names its monad by whatever computes to it, as a goal does: an alias, an alias of one, a function that applies either, and one that hands an alias a parameter it has beside the value.
#[test]
fn a_premise_over_an_alias_of_a_monad_carries_its_action() {
    for monad in [
        "Box",
        "Held",
        "Twice",
        "(A: Type) => Box(A)",
        "(A: Type) => Held(A)",
        "(A: Type) => Kept(Nat, A)",
    ] {
        let program = fill!(
            r#"
        use /std/{Io, Nat}
        use /std/ops/{Monad}
        struct Box(A: Type): pub Type { A }
        def Held(A: Type) -> Type => Box(A);
        def Twice(A: Type) -> Type => Held(A);
        def Kept(_S: Type, A: Type) -> Type => Box(A);
        pub def opened(use Monad(${monad}), use Monad/Lift(${monad}, Io), held: Box(Nat)) -> Io(Nat) =>
            let n = held!;
            Io/pure(n);
        Io/pure(())
        "#,
            monad
        );

        assert_eq!(typecheck(&program), Ok(()), "{monad}");
    }
}

/// The report on a missing edge reads the monad an alias is a name of, so it says of none that it is no monad: declared, the edge carries the action whichever name the call gives the monad by.
#[test]
fn a_missing_edge_of_an_aliased_monad_is_told_of_the_monad_it_names() {
    let program = |monad: &str, edge: &str| {
        fill!(
            r#"
        use /std/{Io, Nat}
        use /std/ops/{Monad}
        struct Box(A: Type): pub Type { A }
        satisfy Monad(Box) {
            pure(a) => Box { a },
            bind(held, next) => next(held.0),
        }
        ${edge}
        def Held(A: Type) -> Type => Box(A);
        def Twice(A: Type) -> Type => Held(A);
        def opened(@M: (Type) -> Type, use Monad(M), use Monad/Lift(M, Io), held: M(Nat)) -> Io(Nat) =>
            let n = held!;
            Io/pure(n);
        def _used(held: Box(Nat)) -> Io(Nat) => opened(@${monad}, held);
        Io/pure(())
        "#,
            edge,
            monad
        )
    };
    let edge = "satisfy Monad/Lift(Box, Io) { lift(held) => Io/pure(held.0) }";

    for monad in ["Held", "Twice", "(A: Type) => Held(A)"] {
        let refused = typecheck(&program(monad, "")).expect_err("nothing carries the action");
        assert!(
            refused.contains("no witness")
                && refused.contains("a region whose own type is `Box` sequences it")
                && !refused.contains("is not a monad"),
            "{monad}: {refused}"
        );
        assert_eq!(typecheck(&program(monad, edge)), Ok(()), "{monad}");
    }
}

/// No declaration states an edge of a monad that is a variable, so the report names the premise that is one, whichever of the two the variable is, and for a variable of one argument whether or not its `Monad` is a premise already; taken as it is written, it is the way out. A former with no `Monad` is told that it is no monad, and of no premise.
#[test]
fn a_missing_edge_of_a_variable_is_told_as_the_premise_to_take() {
    let program = |bound: &str, action: &str, region: &str| {
        fill!(
            r#"
        use /std/{Nat, Io}
        use /std/ops/{Monad}
        pub def entry(${bound}, a: ${action}) -> ${region}(Nat) =>
            let n = a!;
            Monad/pure(n);
        ()
        "#,
            bound,
            action,
            region
        )
    };
    let into_io = "wanted: `Monad/Lift(M, Io)`\n│  needed to sequence an `M` action in this `Io` region\n│  an embedding of a variable is a premise, taken where that is bound\n│  take `use Monad/Lift(M, Io)`";
    let from_io = "wanted: `Monad/Lift(Io, M)`\n│  needed to sequence an `Io` action in this `M` region\n│  an embedding of a variable is a premise, taken where that is bound\n│  take `use Monad/Lift(Io, M)`\n│  a region whose own type is `Io` sequences it";

    let of_two = "an embedding of a variable is a premise, taken where that is bound";

    for (bound, action, region, edge, told) in [
        (
            "@M: (Type) -> Type, use Monad(M)",
            "M(Nat)",
            "Io",
            "M, Io",
            into_io,
        ),
        ("@M: (Type) -> Type", "M(Nat)", "Io", "M, Io", into_io),
        (
            "@M: (Type) -> Type, use Monad(M)",
            "Io(Nat)",
            "M",
            "Io, M",
            from_io,
        ),
        (
            "@F: (Type, Type) -> Type, use Monad((A) => F(Nat, A))",
            "F(Nat, Nat)",
            "Io",
            "(A) => F(Nat, A), Io",
            of_two,
        ),
    ] {
        let refused =
            typecheck(&program(bound, action, region)).expect_err("no premise is the edge");
        assert!(
            refused.contains(told) && !refused.contains("not a monad"),
            "{bound}: {refused}"
        );

        let taken = format!("{bound}, use Monad/Lift({edge})");
        assert_eq!(
            typecheck(&program(&taken, action, region)),
            Ok(()),
            "{taken}"
        );
    }

    let refused = typecheck(
        r#"
        use /std/{Nat, Io}
        use /std/ops/{Monad}
        pub struct Crate(A: Type): pub Type { A }
        pub def entry(held: Crate(Nat)) -> Io(Nat) => Monad/lift(held);
        ()
        "#,
    )
    .expect_err("a `Crate` is no monad");
    assert!(
        refused.contains(
            "`Crate` is not a monad\n│  it has no `Monad` witness, so no embedding out of it can exist"
        ) && !refused.contains("premise"),
        "{refused}"
    );
}

/// An action of a variable of two arguments that no premise calls a monad is told the premise to take, and never to write the `!` that stands there; taken, it is the way out.
#[test]
fn a_variable_of_two_arguments_no_premise_names_is_told_the_premise_to_take() {
    let program = |premise: &str, region: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Io, Parse}
            use /std/ops/{Monad}
            pub def entry(@F: (Type, Type) -> Type${premise}, a: F(Nat, Nat)) -> ${region} =>
                let n = a!;
                Monad/pure(n);
            ()
            "#,
            premise,
            region
        )
    };

    for (region, told, monad) in [
        ("Io(Nat)", "Io)`", "Io"),
        ("Parse(Str, Nat)", "=> Parse(Str, ", "(A) => Parse(Str, A)"),
    ] {
        let refused =
            typecheck(&program("", region)).expect_err("nothing says that `F` is a monad");
        assert!(
            refused.contains("take `use Monad/Lift(")
                && refused.contains(told)
                && !refused.contains("only where a `!` runs it"),
            "{refused}"
        );
        let premise = fill!(", use Monad/Lift((A) => F(Nat, A), ${monad})", monad);
        typecheck(&program(&premise, region)).expect("the premise it names is the way out");
    }
}

/// Two monads one former makes are two where an argument of it differs, whether the two are variables or constructors: an action of the one lifts in a region of the other through the edge between them. Without the edge each is refused for it, and at one tag nothing is lifted and none is asked for.
#[test]
fn an_action_lifts_where_an_argument_of_its_monad_differs() {
    let program = |edge: &str, region: &str| {
        fill!(
            r#"
        use /std/{Nat, Io, print}
        use /std/ops/{Monad}
        induct Tag: pub Type | red() | blue() end
        pub struct On(tag: Tag, A: Type): pub Type {
            Io(A),
        }
        satisfy (@t: Tag) -> Monad((A: Type) => On(t, A)) {
            pure(a) => On { Io/pure(a) },
            bind(on, next) => On { Io/bind(on.0, (a) => next(a).0) },
        }
        ${edge}
        pub def act(t: Tag) -> On(t, Nat) =>
            On { Io/pure(3) };
        ${region}
        print("ok")
        "#,
            edge,
            region
        )
    };
    let edge = "satisfy (@s: Tag, @t: Tag) -> Monad/Lift((A: Type) => On(s, A), (A: Type) => On(t, A)) { lift(on) => On { on.0 } }";
    let constructors =
        "pub def region() -> On(Tag/red(), Nat) => let n = act(Tag/blue())!; Monad/pure(n);";
    let variables =
        "pub def region(s: Tag, t: Tag) -> On(t, Nat) => let n = act(s)!; Monad/pure(n);";
    let one = "pub def region() -> On(Tag/red(), Nat) => let n = act(Tag/red())!; Monad/pure(n);";

    for region in [constructors, variables] {
        assert_eq!(typecheck(&program(edge, region)), Ok(()), "{region}");
        let refused = typecheck(&program("", region)).expect_err("no edge carries the action");
        assert!(
            refused.contains("no witness") && refused.contains("Monad/Lift("),
            "{region}: {refused}"
        );
    }
    assert_eq!(typecheck(&program("", one)), Ok(()));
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub def job() -> Job({}) =>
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub def job(flag: Bool) -> Job({}) =>
            let _ = jpure(())!;
            match flag
            | true => Monad/lift(print("t"))
            | false => Monad/lift(print("f"))
            end;
        pub def plain: Job({}) =
            Monad/lift(print("p"));
        Io/bind(job(true).0, (_) => plain.0)
        "#;

    assert_eq!(run(source), b"tp");
}

/// A format print's result is computed from its format string, which the action's type has reduced by the time its monad is read: the print sequences in a `Try` region with nothing spelled, as an `Io` action whose result is written out does.
#[test]
fn a_format_print_lifts_into_a_try_region() {
    let source = r#"
        use /std/{Str, Io, Fmt}
        def first() -> Io/Try(Str, {}) =>
            let _ = Fmt/print("a %\n")(1)!;
            let _ = Fmt/print("b %\n")(2)!;
            Io/Try/pure(());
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        pub def job: Job({}) =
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        satisfy Lift(Io, Job) {
            lift(action) => Job { action },
        }
        pub def job() -> Job({}) =>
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        pub def job() -> Job({}) =>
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

/// A pair of monads spelled through a type alias is reported as written. Unification solves the monads reduced, and `Parse(Str, A)` reduces to its representation, `Of(Str, (input, offset) => Boundary(input, offset), A)`, so the report spells each by the type the `!` met: the region's as it is written and the action's as it is inferred, each as the function of its value it is.
#[test]
fn a_missing_edge_between_aliased_monads_reports_them_as_written() {
    let source = r#"
        use /std/{Byte, Str, Parse}
        pub def mixed() -> Parse(Str, Byte) =>
            let b = Parse/bytes/byte()!;
            Parse/pure(b);
        /std/Io/pure(())
        "#;

    let error = typecheck(source).expect_err("a byte action in a text region must refuse");
    assert!(
        error.contains(
            "wanted: `/std/ops/Monad/Lift((A) => Parse(/std/Bytes, A), (A2) => Parse(Str, A2))`"
        ) && error.contains(
            "needed to sequence a `(A) => Parse(/std/Bytes, A)` action in this `(A) => Parse(Str, A)` region"
        ),
        "expected the embedding report with the monads as written, got: {error}"
    );
}

/// The same report over a region whose input is a type parameter, which the premise that makes it one is left out of, as a program leaves it.
#[test]
fn a_missing_edge_in_a_region_over_a_type_parameter_is_reported_as_written() {
    let source = r#"
        use /std/{Byte, Parse}
        use /std/Parse/{Input}
        pub def mixed(@T: Type, use Input(T)) -> Parse(T, Byte) =>
            let b = Parse/bytes/byte()!;
            Parse/pure(b);
        /std/Io/pure(())
        "#;

    let error =
        typecheck(source).expect_err("a byte action in a region over any input must refuse");
    assert!(
        error.contains(
            "wanted: `/std/ops/Monad/Lift((A) => Parse(/std/Bytes, A), (A2) => Parse(T, A2))`"
        ) && error.contains(
            "needed to sequence a `(A) => Parse(/std/Bytes, A)` action in this `(A) => Parse(T, A)` region"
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
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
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
        pub def spure(@A: Type, a: A) -> Sched(A) =>
            Sched { jpure(a) };
        pub def sbind(@A: Type, @B: Type, m: Sched(A), f: (A) -> Sched(B)) -> Sched(B) =>
            Sched { jbind(m.0, (a) => f(a).0) };
        satisfy Monad(Sched) {
            pure = spure,
            bind = sbind,
        }
        satisfy Lift(Job, Sched) {
            lift(action) => Sched { action },
        }
        pub def prog() -> Sched({}) =>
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

/// An edge that is declared and does not fit is told by the type it is declared at, which states that the action and the region fail with one thing, and no composite is asked for.
#[test]
fn an_edge_that_does_not_fit_is_told_by_its_declared_type() {
    let error = typecheck(
        r#"
        use /std/{Nat, Str, Result, Io}
        def parsed() -> Result(Str, Nat) =>
            Result/failure("no");
        def read() -> Io/Try(Io/Error, Nat) =>
            let n = parsed()!;
            Io/Try/pure(n);
        let _ = Io/Try/run(read())!;
        Io/pure(())
        "#,
    )
    .expect_err("a `Str` is no `Io/Error`");

    for said in [
        "one embedding is declared between the two, in the module `/std/Io/Try`:",
        "(@E: Type) -> ",
        "it does not fit the two as they are applied here",
    ] {
        assert!(error.contains(said), "expected {said:?}, got: {error}");
    }
    assert!(!error.contains("never chain"), "{error}");
}

/// An edge that waits for a part of the action nothing settles is told so: here the failure of an action that raises nothing, in a test, whose edge asks how a failure is shown.
#[test]
fn an_edge_that_waits_for_what_nothing_settles_is_told_so() {
    let error = typecheck(
        r#"
        use /std/{Nat, Io, Test}
        def counted() -> Test({}) =>
            let n = Io/Try/scope((_) => Io/Try/pure(1))!;
            Test/equal(n, 1);
        Io/pure(())
        "#,
    )
    .expect_err("nothing says what the scope fails with");

    for said in [
        "one embedding is declared between the two, in the module `/std/Test`:",
        "it waits for a part of them that nothing here settles",
    ] {
        assert!(error.contains(said), "expected {said:?}, got: {error}");
    }
    assert!(!error.contains("never chain"), "{error}");
}

/// An action that may fail has no edge into a monad that cannot hold a failure: the refusal names the function that takes the action to one its region sequences, by the type its call has there, and says that a region which is itself a `Try` sequences it.
#[test]
fn a_try_sequenced_in_a_region_with_no_edge_for_it_is_told_what_is_written_instead() {
    let error = typecheck(
        r#"
        use /std/{Result, Io, File, Path, print}
        def entry() -> /std/Io({}) =>
            let text = File/read_all(Path/of_str("notes.txt"))!;
            print("read");
        entry()
        "#,
    )
    .expect_err("a `Try` has no edge into `Io`");

    assert!(
        error.contains(
            "needed to sequence a `(A) => Io/Try(Io/Error, A)` action in this `Io` region"
        ),
        "expected the missing edge, got: {error}"
    );
    assert!(
        error.contains(
            "`Io/Try/run` makes it an `Io(Result(Io/Error, /std/Bytes))`, which this region sequences\n│  a region whose own type is `Io/Try` sequences it"
        ),
        "expected what is written instead, got: {error}"
    );
}

/// What takes an action that may fail along answers an `Io`, so it is offered where the region takes one: in an `Io`, and in a monad a declared edge carries an `Io` into. Any other region is told of a `Try` region alone, `Try/run` there being refused as the action was. Each program is then written as it was told, or as it was not.
#[test]
fn what_runs_a_try_is_offered_only_where_its_region_takes_an_io() {
    for (region, answer, takes) in [
        ("Io(Nat)", "Io/pure(0)", true),
        ("Job(Nat)", "Job { Io/pure(0) }", true),
        ("Option(Nat)", "Option/some(0)", false),
        ("List(Nat)", "[0]", false),
    ] {
        let entry = |action: &str| {
            fill!(
                r#"
                use /std/{Nat, Str, List, Option, Io}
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
                def entry(t: Io/Try(Str, Nat)) -> ${region} => let _ = ${action}!; ${answer};
                Io/pure(())
                "#,
                region = region,
                action = action,
                answer = answer,
            )
        };

        let error = typecheck(&entry("t")).expect_err("no edge carries a `Try` there");
        assert!(
            error.contains("a region whose own type is `Io/Try` sequences it"),
            "{region}: {error}"
        );
        assert_eq!(
            error.contains(
                "`Io/Try/run` makes it an `Io(/std/Result(Str, Nat))`, which this region sequences"
            ),
            takes,
            "{region}: {error}"
        );
        assert_eq!(
            typecheck(&entry("Io/Try/run(t)")).is_ok(),
            takes,
            "{region}"
        );
    }
}

/// No list of functions decides what is offered: a function is found by its type beside the action's family, whichever monad that is, and none is named where none takes the action there.
#[test]
fn what_takes_an_action_to_its_region_is_found_by_its_type() {
    let entry = |signature: &str, action: &str, answer: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Option, Result, Io, Test}
            use /std/ops/{Monad}
            pub struct Job(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(Job) {
                pure(a) => Job { Io/pure(a) },
                bind(job, next) => Job { Io/bind(job.0, (a) => next(a).0) },
            }
            def taken(job: Job(Nat)) -> Option(Nat) => Option/some(0);
            def entry(${signature} => let _ = ${action}!; ${answer};
            Io/pure(())
            "#,
            signature = signature,
            action = action,
            answer = answer,
        )
    };

    for (signature, answer, told, taken) in [
        (
            "t: Result(Str, Nat)) -> Option(Nat)",
            "Option/some(0)",
            "`Result/to_option` makes it an `Option(Nat)`, which this region sequences\n│  a region whose own type is `Result` sequences it",
            Some("Result/to_option(t)"),
        ),
        (
            "t: Test(Nat)) -> Io(Nat)",
            "Io/pure(0)",
            "`Test/run` makes it an `Io(/std/List(Test/Failure))`, which this region sequences\n│  a region whose own type is `Test` sequences it",
            Some("Test/run(t)"),
        ),
        // Nothing beside a `Result` answers an `Io`, and an `Io` is of no module.
        (
            "t: Result(Str, Nat)) -> Io(Nat)",
            "Io/pure(0)",
            "needed to sequence a `(A) => Result(Str, A)` action in this `Io` region\n│  a region whose own type is `Result` sequences it",
            None,
        ),
        (
            "t: Io(Nat)) -> Option(Nat)",
            "Option/some(0)",
            "needed to sequence an `Io` action in this `Option` region\n│  a region whose own type is `Io` sequences it",
            None,
        ),
        // What the program declares beside a monad of its own is its author's to find.
        (
            "t: Job(Nat)) -> Option(Nat)",
            "Option/some(0)",
            "needed to sequence a `Job` action in this `Option` region\n│  a region whose own type is `Job` sequences it",
            Some("taken(t)"),
        ),
    ] {
        let error = typecheck(&entry(signature, "t", answer)).expect_err("no edge carries it");
        assert!(error.contains(told), "{signature}: {error}");
        if let Some(taken) = taken {
            assert_eq!(
                typecheck(&entry(signature, taken, answer)),
                Ok(()),
                "{signature}"
            );
        }
    }
}

/// An embedding written out records no action, so what takes it to its region is told as a function of the value it holds, as the action's monad is.
#[test]
fn an_embedding_written_out_is_told_what_takes_any_action_of_its_monad() {
    let error = typecheck(
        r#"
        use /std/{Nat, Str, Result, Io}
        use /std/ops/{Monad}
        def entry(t: Io/Try(Str, Nat)) -> Io(Nat) => Monad/lift(t);
        Io/pure(())
        "#,
    )
    .expect_err("no edge carries a `Try` into `Io`");

    assert!(
        error.contains(
            "needed to embed a `(A) => Io/Try(Str, A)` action in this `Io` region\n│  `Io/Try/run` makes it a `(A) => Io(Result(Str, A))`, which this region sequences"
        ),
        "{error}"
    );
}

/// Two monads of one family are apart in what they are applied to, which no edge joins, so the refusal says the argument: a `Try` and a `Result` in their failure. A `Try` is told what leaves its failure behind as data, which the region's own then stands for. Converted, the action is sequenced.
#[test]
fn an_action_of_its_regions_own_family_is_told_the_argument_they_part_in() {
    let entry = |family: &str, action: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Result, Io}
            def entry(t: ${family}(Nat, {})) -> ${family}(Str, {}) => let _ = ${action}!; ${family}/${pure}(());
            Io/pure(())
            "#,
            family = family,
            action = action,
            pure = match family {
                "Io/Try" => "pure",
                _ => "success",
            },
        )
    };

    for family in ["Io/Try", "Result"] {
        let error = typecheck(&entry(family, "t")).expect_err("no edge joins the two");
        assert!(
            error.contains(
                "they are apart in one argument: `Nat` in the action, `Str` in this region\n│  no embedding turns one into the other, so convert the action first"
            ),
            "{family}: {error}"
        );
        assert_eq!(
            error.contains(
                "\n│  `Io/Try/outcome` makes it an `Io/Try(Str, Result(Nat, {}))`, which this region sequences\n"
            ),
            family == "Io/Try",
            "{family}: {error}"
        );
        assert!(!error.contains("`Io/Try/run`"), "{family}: {error}");

        let converted = format!("{family}/map_failure(t, Nat/to_str)");
        assert_eq!(typecheck(&entry(family, &converted)), Ok(()), "{family}");
    }
}

/// The same refusal where nothing takes the action along names no function: the edge it names is the reader's to declare.
#[test]
fn a_missing_edge_nothing_stands_in_for_names_no_function() {
    let error = typecheck(
        r#"
        use /std/{Io}
        use /std/ops/{Monad}
        pub struct Job(A: Type): pub Type {
            Io(A),
        }
        pub def jpure(@A: Type, a: A) -> Job(A) =>
            Job { Io/pure(a) };
        pub def jbind(@A: Type, @B: Type, m: Job(A), f: (A) -> Job(B)) -> Job(B) =>
            Job { Io/bind(m.0, (a) => f(a).0) };
        satisfy Monad(Job) {
            pure = jpure,
            bind = jbind,
        }
        pub def job() -> Job({}) =>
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
    assert!(!error.contains("makes it"), "{error}");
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
            pub def three() -> Io(Nat) =>
                Io/pure(3);
            pub def takes(j: Job(Nat)) -> Job(Nat) =>
                j;
            ${body}
            ()
            "#,
            body = body,
        )
    };

    for body in [
        "pub def tail() -> Job(Nat) => three();",
        "pub def argument() -> Job(Nat) => takes(three());",
        "pub def annotated() -> Job(Nat) => let j: Job(Nat) = three(); j;",
        "pub def listed() -> List(Job(Nat)) => [three()];",
    ] {
        let error = typecheck(&source(body)).expect_err("an action no `!` runs is no lift");
        assert!(
            error.contains("monad mismatch")
                && error.contains("write `Monad/lift(action)` to embed it here"),
            "{body}: {error}"
        );
    }
}

/// A mismatch between two actions advises a lift only where the reader could write it. Between two monads of the library that no edge joins, a pair of one former among them, the two are told as the types they are; one that a function beside it takes to the monad expected is told the function.
#[test]
fn a_mismatch_advises_no_lift_where_no_edge_may_stand() {
    let declared = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, List, Option, Result, Io, Test}
            ${body}
            Io/pure(())
            "#,
            body = body,
        )
    };
    let types = "type mismatch";
    let run = "`Io/Try/run` makes it an `Io(Result(Nat, {}))`";

    for (body, told) in [
        (
            "def entry(t: Test({})) -> Io({}) => let _ = Io/select([t])!; Io/pure(());",
            "`Test/run` makes it an `Io(List(Test/Failure))`",
        ),
        ("def entry(t: Test({})) -> Io/Try(Str, {}) => t;", types),
        (
            "def entry(t: Io/Try(Nat, {})) -> Io/Try(Str, {}) => t;",
            types,
        ),
        (
            "def entry(r: Result(Nat, {})) -> Result(Str, {}) => r;",
            types,
        ),
        ("def entry(xs: List(Nat)) -> Option(Nat) => xs;", types),
        (
            "def entry(t: Io/Try(Nat, {})) -> Io({}) => let _ = Io/select([t])!; Io/pure(());",
            run,
        ),
        ("def entry(t: Io/Try(Nat, {})) -> Io({}) => t;", run),
    ] {
        let error = typecheck(&declared(body)).expect_err("no edge carries the one to the other");
        assert!(error.contains(told), "{body}: {error}");
        assert!(!error.contains("Monad/lift(action)"), "{body}: {error}");
    }

    typecheck(&declared(
        "def entry(t: Io/Try(Nat, {})) -> Io({}) => let _ = Io/select([Io/Try/run(t)])!; Io/pure(());",
    ))
    .expect("what the report names is what a program writes");
}

/// The other half: a lift is advised where an edge stands, declared or a premise of the function, where this program may declare one, and where a monad is a variable, whose edge is a premise. Written as advised, each whose edge stands is accepted, and the one whose edge does not is told the edge to declare.
#[test]
fn a_mismatch_advises_a_lift_where_an_edge_may_stand() {
    let declared = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Io, Test}
            use /std/ops/{Monad}
            pub struct Job(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(Job) {
                pure(a) => Job { Io/pure(a) },
                bind(job, next) => Job { Io/bind(job.0, (a) => next(a).0) },
            }
            ${body}
            Io/pure(())
            "#,
            body = body,
        )
    };

    for (signature, stands) in [
        ("def entry(a: Io({})) -> Test({})", true),
        ("def entry(a: Io/Try(Str, {})) -> Test({})", true),
        (
            "def entry(@M: (Type) -> Type, use Monad(M), use Monad/Lift(Io, M), a: Io(Nat)) -> M(Nat)",
            true,
        ),
        (
            "def entry(use Monad/Lift(Io, /std/Option), a: Io(Nat)) -> /std/Option(Nat)",
            true,
        ),
        ("def entry(a: Io(Nat)) -> Job(Nat)", false),
    ] {
        let error = typecheck(&declared(&format!("{signature} => a;")))
            .expect_err("an action no `!` runs is no lift");
        assert!(
            error.contains("write `Monad/lift(action)` to embed it here"),
            "{signature}: {error}"
        );

        let lifted = typecheck(&declared(&format!("{signature} => Monad/lift(a);")));
        match stands {
            true => lifted.unwrap_or_else(|error| panic!("{signature}: {error}")),
            false => {
                let error = lifted.expect_err("no edge is declared");
                assert!(
                    error.contains("wanted: `Monad/Lift(Io, Job)`"),
                    "{signature}: {error}"
                );
            }
        }
    }
}

/// A family over values is applied as a monad is, and is none: two of its types, or two of its propositions, that differ are told as the two types they are, and never as actions to embed.
#[test]
fn a_family_over_values_is_told_as_no_monad() {
    for family in ["Type", "Prop"] {
        let error = typecheck(&fill!(
            "use /std/{Nat, Io}
            pub def moved(P: (Nat) -> ${family}, f: (Nat) -> Nat, g: (Nat) -> Nat, held: P(f(0))) -> P(g(0)) => held;
            Io/pure(())",
            family
        ))
        .expect_err("two types of one family are two");
        assert!(error.contains("type mismatch"), "{family}: {error}");
    }
}

/// An action that names no monad of its own is one of the monad it is embedded into, through a written `Monad/lift` and through a function that takes the embedding, as it is under a `!`: in `Io`, in a transformer over it, in one whose base alone is unnamed, and in the monad of what a scope runs, where two actions go into one scope.
#[test]
fn an_action_that_names_no_monad_is_one_of_the_monad_it_is_embedded_into() {
    let source = [
        OVER,
        r#"
        use /std/{Nat, Str, Io, Option, Result, print}
        use /std/ops/{Monad}
        pub def in_io() -> Io(Nat) =>
            Monad/lift(Monad/pure(1));
        pub def in_an_over() -> Over(Io, Str, Nat) =>
            Monad/lift(Monad/pure(2));
        pub def raised() -> Over(Io, Str, Nat) =>
            Monad/lift(Over/raise("three"));
        def run(@A: Type, @N: (Type) -> Type, use Monad/Lift(N, Io), action: N(A)) -> Io(A) =>
            Monad/lift(action);
        pub def in_a_scope() -> Io(Nat) =>
            Io/scope((s) =>
                let one = Io/spawn(s, run(Monad/pure(4)))!;
                let another = Io/spawn(s, run(Monad/pure(5)))!;
                let four = Io/Task/join(one)!;
                let five = Io/Task/join(another)!;
                Monad/pure(Option/unwrap_or(four, 0) + Option/unwrap_or(five, 0)));
        def answered(run: Io(Result(Str, Nat))) -> Io(Nat) =>
            let outcome = run!;
            match outcome
            | success(n) => Io/pure(n)
            | failure(e) => Io/pure(Str/length(e) + 10)
            end;
        def entry() -> Io({}) =>
            let a = in_io()!;
            let b = answered(Over/run(in_an_over()))!;
            let c = answered(Over/run(raised()))!;
            let d = in_a_scope()!;
            print(Str/concat(Str/concat(Nat/to_str(a), Nat/to_str(b)), Str/concat(Nat/to_str(c), Nat/to_str(d))));
        entry()
        "#,
    ]
    .concat();

    assert_eq!(run(&source), b"12159");
}

/// The monad an open action takes is seen where its witnesses answer differently: the one it is embedded into, as under a `!`, unless the call names another or a later use of the action does, since the choice is made once the declaration is read whole.
#[test]
fn a_monad_named_anywhere_in_the_declaration_is_the_one_an_embedding_takes() {
    let source = r#"
        use /std/{Nat, Str, Io, print}
        use /std/ops/{Monad}
        pub struct On(A: Type): pub Type {
            Io(A),
        }
        satisfy Monad(On) {
            pure(a) => On { Io/pure(a) },
            bind(on, next) => On { Io/bind(on.0, (a) => next(a).0) },
        }
        satisfy Monad/Lift(On, Io) {
            lift(on) => on.0,
        }
        pub concept Named(M: (Type) -> Type): pub Type {
            named(Nat) -> M(Str),
        }
        satisfy Named(Io) {
            named(_) => Io/pure("Io "),
        }
        satisfy Named(On) {
            named(_) => On { Io/pure("On ") },
        }
        pub def through(@N: (Type) -> Type, @A: Type, use Monad/Lift(N, Io), action: N(A)) -> {N(A), Io(A)} =>
            (action, Monad/lift(action));
        pub def sequenced() -> Io(Str) =>
            let name = Named/named(0)!;
            Monad/pure(name);
        pub def unnamed() -> Io(Str) =>
            through(Named/named(0)).1;
        pub def written() -> Io(Str) =>
            through(@On, Named/named(0)).1;
        pub def used_later() -> Io(Str) =>
            let both = through(Named/named(0));
            let kept: On(Str) = both.0;
            let _ = kept.0!;
            both.1;
        def entry() -> Io({}) =>
            let a = sequenced()!;
            let b = unnamed()!;
            let c = written()!;
            let d = used_later()!;
            print(Str/concat(Str/concat(a, b), Str/concat(c, d)));
        entry()
        "#;

    assert_eq!(run(source), b"Io Io On On ");
}

/// A `!` region whose monad nothing else says is one of the monad the function it is handed to embeds it into, and its actions are lifted into that one.
#[test]
fn a_region_whose_monad_nothing_says_is_one_of_the_monad_it_is_embedded_into() {
    let source = r#"
        use /std/{Nat, Io, print}
        use /std/ops/{Monad}
        pub def served(@N: (Type) -> Type, use Monad/Lift(N, Io), handler: (Nat) -> N(Nat)) -> Io(Nat) =>
            Monad/lift(handler(1));
        def entry() -> Io({}) =>
            let n = served((k) =>
                let _ = print("in ")!;
                Monad/pure(k))!;
            print(Nat/to_str(n));
        entry()
        "#;

    assert_eq!(run(source), b"in 1");
}

/// One action that names no monad and goes into two embeddings takes neither's, whichever of the two is written first: into two monads, and into one by two routes that would each name it otherwise. Named where it is bound it goes into both, and two embeddings alike are one.
#[test]
fn an_action_that_goes_into_two_embeddings_is_refused_whichever_is_written_first() {
    let source = |bound: &str, uses: [&str; 2]| {
        fill!(
            r#"
            ${over}
            use /std/{Nat, Str, Io, Result}
            use /std/ops/{Monad}
            pub struct On(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(On) {
                pure(a) => On { Io/pure(a) },
                bind(on, next) => On { Io/bind(on.0, (a) => next(a).0) },
            }
            satisfy Monad/Lift(Io, On) {
                lift(action) => On { action },
            }
            satisfy Monad/Lift(On, On) {
                lift(on) => on,
            }
            pub def within(@M: (Type) -> Type, @A: Type, use Monad(M), action: M(A)) -> Over(M, Str, A) =>
                Over { Monad/bind(action, (a) => Monad/pure(Result/success(a))) };
            pub def twice() -> Io(Nat) =>
                ${bound} = Monad/pure(1);
                ${first};
                ${second};
                Io/pure(2);
            Io/pure(())
            "#,
            over = OVER,
            bound,
            first = uses[0],
            second = uses[1]
        )
    };
    let into_io = "let x: Io(Nat) = Monad/lift(a)";
    let into_an_over = "let x: Over(Io, Str, Nat) = Monad/lift(a)";

    for [one, another] in [
        [into_io, "let y: On(Nat) = Monad/lift(a)"],
        [
            into_an_over,
            "let y: Over(Io, Str, Nat) = Monad/lift(within(a))",
        ],
    ] {
        for uses in [[one, another], [another, one]] {
            typecheck(&source("let a: Io(Nat)", uses)).expect("an action of `Io` goes into both");
            let error = typecheck(&source("let a", uses)).expect_err("nothing names its monad");
            assert!(error.contains("was not inferred"), "{uses:?}: {error}");
        }
    }
    typecheck(&source(
        "let a",
        [into_io, "let y: Io(Nat) = Monad/lift(a)"],
    ))
    .expect("two embeddings alike are one");
}

/// A use inside a `!` region whose own monad is still open counts as one outside it, whichever is written first. A lift there is another embedding, so the action takes neither's and is refused; an annotation there names the action's monad, and the embedding beside it follows. Named where it is bound, the action is what it says: the lifts are accepted, and the annotation that says otherwise is refused.
#[test]
fn a_use_inside_a_region_still_to_be_read_counts_as_one_outside_it() {
    let source = |bound: &str, uses: [&str; 2]| {
        fill!(
            r#"
            use /std/{Nat, Io, print}
            use /std/ops/{Monad}
            pub struct On(A: Type): pub Type {
                Io(A),
            }
            satisfy Monad(On) {
                pure(a) => On { Io/pure(a) },
                bind(on, next) => On { Io/bind(on.0, (a) => next(a).0) },
            }
            satisfy Monad/Lift(Io, On) {
                lift(action) => On { action },
            }
            satisfy Monad/Lift(On, On) {
                lift(on) => on,
            }
            satisfy Monad/Lift(On, Io) {
                lift(on) => on.0,
            }
            pub def served(@N: (Type) -> Type, use Monad/Lift(N, On), handler: (Nat) -> N(Nat)) -> On(Nat) =>
                Monad/lift(handler(1));
            pub def both() -> Io(Nat) =>
                ${bound} = Monad/pure(1);
                ${first};
                ${second};
                x;
            Io/pure(())
            "#,
            bound,
            first = uses[0],
            second = uses[1]
        )
    };
    let outside = "let x: Io(Nat) = Monad/lift(a)";
    let lifted = "let y = served((_) => let _ = print(\"\")!; Monad/lift(a))";
    let annotated = "let y = served((_) => let _ = print(\"\")!; let kept: On(Nat) = a; kept)";

    for uses in [[outside, lifted], [lifted, outside]] {
        typecheck(&source("let a: Io(Nat)", uses)).expect("an action of `Io` goes into both");
        let error = typecheck(&source("let a", uses)).expect_err("nothing names its monad");
        assert!(error.contains("was not inferred"), "{uses:?}: {error}");
    }
    for uses in [[outside, annotated], [annotated, outside]] {
        typecheck(&source("let a", uses)).expect("the annotation names its monad");
        typecheck(&source("let a: Io(Nat)", uses)).expect_err("an action of `Io` is none of `On`");
    }
}

/// A monad with no embedding in itself is none an open action is taken to be of: the source is reported as what nothing gave, never as a witness the writer did not ask for.
#[test]
fn an_action_that_names_no_monad_is_refused_where_its_target_has_no_embedding_in_itself() {
    let source = |action: &str| {
        fill!(
            r#"
            use /std/{Nat, Io}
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
            pub def job() -> Job(Nat) =>
                Monad/lift(${action});
            Io/pure(())
            "#,
            action = action,
        )
    };

    typecheck(&source("Io/pure(1)")).expect("an action of `Io` has an embedding in `Job`");
    let error = typecheck(&source("Monad/pure(1)")).expect_err("nothing names the action's monad");
    assert!(
        error.contains("the 1st argument of the witness wanted")
            && error.contains("was not inferred"),
        "expected the source to be the argument nothing gave, got: {error}"
    );
}

/// An action of a family whose value comes first lifts by its first argument, at a `!` and in an embedding written out: an embedding asks that what it embeds is a monad, so the witness that says which argument is the value answers for it, whether the edge is declared or missing.
#[test]
fn an_action_whose_value_comes_first_lifts_by_its_own_monad() {
    let program = |edge: &str| {
        fill!(
            r#"
        use /std/{Nat, Io, print}
        use /std/ops/{Monad}
        struct Back(A: Type, S: Type): pub Type { A }
        satisfy (@S: Type) -> Monad((A: Type) => Back(A, S)) {
            pure(a) => Back { a },
            bind(m, next) => Back { next(m.0).0 },
        }
        ${edge}
        def tick() -> Back(Nat, Nat) => Back { 1 };
        def written() -> Io(Nat) => Monad/lift(tick());
        def entry() -> Io({}) =>
            let one = tick()!;
            let two = written()!;
            print(Nat/to_str(one + two));
        entry()
        "#,
            edge
        )
    };

    let edge =
        "satisfy (@S: Type) -> Monad/Lift((A: Type) => Back(A, S), Io) { lift(b) => Io/pure(b.0) }";
    assert_eq!(run(&program(edge)), b"2");

    let refused = typecheck(&program("")).expect_err("no edge carries the action");
    assert!(
        refused.contains("no witness")
            && refused.contains("Monad/Lift(")
            && !refused.contains("Back(Nat,"),
        "expected the edge from a function over the first argument, got: {refused}"
    );
}

/// The monad a missing edge's report names is the function its witness is declared at, under the name the family gives the parameter the value stands at, wherever that is; and it is what a program writes there, so pasted where a type function is expected it is accepted.
#[test]
fn a_missing_edge_spells_its_monad_as_a_program_writes_it() {
    for (former, parameters, declared, of, monad) in [
        (
            "Fwd",
            "S: Type, A: Type",
            "S, A",
            "Bool, Nat",
            "(A) => Fwd(Bool, A)",
        ),
        (
            "Back",
            "A: Type, S: Type",
            "A, S",
            "Nat, Bool",
            "(A) => Back(A, Bool)",
        ),
    ] {
        let program = |tail: &str| {
            fill!(
                r#"
            use /std/{Nat, Bool, Io, print}
            use /std/ops/{Monad}
            struct ${former}(${parameters}): pub Type { A }
            satisfy (@S: Type) -> Monad((A: Type) => ${former}(${declared})) {
                pure(a) => ${former} { a },
                bind(m, next) => ${former} { next(m.0).0 },
            }
            def tick() -> ${former}(${of}) => ${former} { 1 };
            ${tail}
            "#,
                former,
                parameters,
                declared,
                of,
                tail
            )
        };

        let refused = typecheck(&program(
            "def entry() -> Io({}) => let n = tick()!; print(Nat/to_str(n)); entry()",
        ))
        .expect_err("no edge carries the action");
        assert!(
            refused.contains(&format!("wanted: `Monad/Lift({monad}, Io)`"))
                && refused.contains(&format!(
                    "needed to sequence a `{monad}` action in this `Io` region"
                )),
            "{former}: {refused}"
        );

        let pasted = format!("def pasted: (Type) -> Type = {monad}; print(\"ok\")");
        assert_eq!(typecheck(&program(&pasted)), Ok(()), "{monad}");
    }
}

/// So are the three an alias is spelled by, one of them over a parameter whose premise the reader stands under.
#[test]
fn a_monad_spelled_through_an_alias_pastes_back() {
    let source = r#"
        use /std/{Str, Parse}
        use /std/Parse/{Input}
        def text: (Type) -> Type = (A) => Parse(Str, A);
        def bytes: (Type) -> Type = (A) => Parse(/std/Bytes, A);
        def any(@T: Type, use Input(T)) -> (Type) -> Type => (A) => Parse(T, A);
        /std/Io/pure(())
        "#;

    assert_eq!(typecheck(source), Ok(()));
}
