//! A `!` region's monad: read from its expected type, waited for where it has yet to come, refused where it is no monad or never comes, and a sequencing left stranded.

use {crate::test_support::*, curios_common::fill};

/// A value whose type's head is no monad is no action under `!`: nothing lifts it, and the bind refuses it as a mismatch at the value, between two type formers, where suggesting an edge that could never be declared would be a trap.
#[test]
fn a_value_of_a_non_monad_under_a_bang_is_a_mismatch_at_the_value() {
    let source = r#"
        use /std/{Io, Nat, print}
        pub struct Box(A: Type): pub Type {
            A,
        }
        pub let main() -> Io({}) =>
            let b: Box(Nat) = Box { 1 };
            let _ = b!;
            print("unreachable");
        main()
        "#;

    let error = typecheck(source).expect_err("a non-monad action must refuse");
    assert!(
        error.contains("type mismatch")
            && error.contains("inferred: `Box(Nat)`")
            && !error.contains("Lift")
            && !error.contains("never solved"),
        "expected the mismatch at the value, got: {error}"
    );
}

/// A monad-polymorphic action (`Monad/pure`) has no rigid monad of its own: its type's monad is a metavariable, so nothing is wrapped, and the region pins it as it would with no lift at all.
#[test]
fn a_flex_action_still_sequences_without_lifting() {
    let source = r#"
        use /std/{Io, Nat, print}
        use /std/ops/{Monad}
        pub let main() -> Io({}) =>
            let n = Monad/pure(65)!;
            print(Nat/to_str(n));
        main()
        "#;

    assert_eq!(run(source), b"65");
}

/// An action under a `!` is read once for its monad and once for the bind, so a callback's parameter is opened twice: a monad of the callback's own, named after that parameter and found by inference, is the same monad at both.
#[test]
fn a_callback_whose_monad_names_its_parameter_is_run_under_a_bang() {
    let source = r#"
        use /std/{Io, Nat, print}
        use /std/ops/{Monad}
        struct Tag: pub Type {
            Nat,
        }
        struct On(tag: Tag, A: Type): pub Type {
            Io(A),
        }
        satisfy (@tag: Tag) -> Monad((A: Type) => On(tag, A)) {
            pure(@_, a) => On { Io/pure(a) },
            bind(@_, @_, action, next) => On { Io/bind(action.0, (a) => next(a).0) },
        }
        let with(@A: Type, body: (tag: Tag) -> On(tag, A)) -> Io(A) =>
            body(Tag { 1 }).0;
        pub let main() -> Io({}) =>
            let n = with((tag) => Monad/pure(65))!;
            print(Nat/to_str(n));
        main()
        "#;

    assert_eq!(run(source), b"65");
}

/// Strict postponement: a bang in an inference-position region is refused rather than letting the action elect the monad. The parameter is annotated, so the region's monad is the one thing left undetermined.
#[test]
fn a_bang_in_an_inference_position_region_is_refused() {
    let source = r#"
        use /std/{Str, print}
        let f = (s: Str) => print(s)!;
        f("never")
        "#;

    let error = typecheck(source).expect_err("an inference-position bang must refuse");
    assert!(
        error.contains("the monad of this region was never determined"),
        "expected an inference refusal, got: {error}"
    );
}

/// A region whose type is an implicit nothing solves is refused as the inference-position one is, at its `!`: the sequencing waits under the one placeholder it parked with, so the item's drain meets no progress and ends.
#[test]
fn a_region_whose_type_never_comes_is_refused_at_its_bang() {
    let source = r#"
        use /std/{Io, print}
        let ignore(@T: Type, program: () -> T) -> Io({}) => print("x");
        ignore(() =>
            let _ = print("a")!;
            print("b"))
        "#;

    let error = typecheck(source).expect_err("a region nothing states must refuse");
    assert!(
        error.contains("the monad of this region was never determined"),
        "expected the region's refusal, got: {error}"
    );
    assert!(
        error.contains("let _ = print(\"a\")!;"),
        "expected the refusal at the `!`, got: {error}"
    );
}

/// A region waits for its type where a part read after it states one: the arm beside it solves the implicit both are checked at, and the sequencing is then read in that monad.
#[test]
fn a_region_waits_for_the_arm_beside_it_to_state_its_type() {
    let source = r#"
        use /std/{Nat, Io, print}
        let ignore(@T: Type, program: () -> T) -> Io({}) => print("x");
        let n: Nat = 3;
        ignore(() =>
            match n
            | 0 =>
                let _ = print("a")!;
                print("b")
            | _ => print("more")
            end)
        "#;

    assert_eq!(run(source), b"x");
}

/// A region whose type is known and is no monad names that type, rather than reporting the bind's unsolved hole.
///
/// The rigid twin of the refusal above. `elaborate_bang` reads the monad from the region, and when a *rigid* region yields none its head applies to nothing, so `?M(?B)` can never meet it — left to the wrapper's own inference it would report `wanted: Monad(?)`, blaming a premise of `/std/ops/Monad/bind`, a call the author never wrote, and printing a hole where the region's type is already in hand. `documentation/language.md` writes the first of these programs out with the intended reading beside it.
#[test]
fn a_bang_in_a_region_that_is_no_monad_names_the_region_type() {
    for (source, region) in [
        (
            r#"
        use /std/{Str, Bool, print}
        let probe(tag : Str, r : Bool) -> Bool =>
            let _ = print(tag)!;
            r;
        /std/Io/pure(())
        "#,
            "Bool",
        ),
        (
            r#"
        use /std/{Nat, List, print}
        let f(xs : List(Nat)) -> Nat => List/fold(xs, 0, (x, acc) => print("x")!);
        /std/Io/pure(())
        "#,
            "Nat",
        ),
        // A proof's region, which is a proposition: nothing is sequenced into a proof.
        (
            r#"
        use /std/{Io}
        use /std/Bool/{True, Holds}
        let sequenced() -> Holds(true) => let _ = Io/pure(1)!; True/qed();
        /std/Io/pure(())
        "#,
            "True",
        ),
    ] {
        let error = typecheck(source).expect_err("a non-monadic region must refuse");
        assert!(error.contains(&format!("region: `{region}`")), "{error}");
        assert!(!error.contains("Monad/bind"), "{error}");
    }
}

/// Values and functions receive the same type-directed sequencing diagnosis, placed at the written action.
#[test]
fn a_function_names_its_invalid_sequencing_type_and_a_value_the_rule_it_breaks() {
    for (binding, refusal) in [
        ("let n: Nat = Io/pure(3)!;", "region: `Nat`"),
        ("let latch: Latch = Latch/new()!;", "region: `Latch`"),
        (
            "let xs: List(Nat) = Io/pure([1])!;",
            "wanted: `/std/ops/Monad/Lift(Io, List)`",
        ),
    ] {
        let function = binding.replacen(':', "() ->", 1).replacen(" = ", " => ", 1);
        for (declaration, refusal) in [(binding, "`!` outside a function"), (&function, refusal)] {
            let source = fill!(
                "use /std/{Nat, List, Io}\nuse /std/Io/{Latch}\n${declaration}\n()\n",
                declaration
            );
            let error = typecheck(&source)
                .expect_err("sequencing needs a function whose result is a suitable monad");
            assert!(error.contains(refusal), "{error}");
            assert!(error.contains(declaration), "{error}");
            assert!(error.contains('^'), "{error}");
            assert!(!error.contains("Monad/bind"), "{error}");
        }
    }
}

/// A `!` after a value that is no action is refused at the value as the `!` the reader wrote, with no line naming the call of `bind` it is elaborated through.
#[test]
fn a_bang_after_a_value_names_no_call_of_bind() {
    let error = typecheck(
        "use /std/{Nat, Io}\nlet both() -> Io({}) =>\n    let x = 1!;\n    Io/pure(());\nboth()\n",
    )
    .expect_err("a numeral is no action");

    assert!(
        error.contains("inferred: `Nat`") && error.contains("expected: `Io(?)`"),
        "{error}"
    );
    assert!(!error.contains("checked as"), "{error}");
}

/// A region whose monad is a telescope binder still sequences: the imitation reads a variable head, so the refusal above cannot fire on one.
#[test]
fn a_bang_sequences_in_a_region_whose_monad_is_a_parameter() {
    let source = r#"
        use /std/{Nat}
        use /std/ops/{Monad}
        let f(@M : (Type) -> Type, use Monad(M), a : M(Nat)) -> M(Nat) =>
            let x = a!;
            Monad/pure(x + 1);
        /std/Io/pure(())
        "#;

    typecheck(source).expect("a parameterized monad region sequences");
}

#[test]
fn a_long_sequencing_chain_compiles_and_runs() {
    // `inline_known_calls` prunes each inlined callee's dead body between sweeps; left standing, its call sites would keep counting, callees would turn multi-site, and a `!` chain's continuations would duplicate exponentially — 16 sequenced actions would not finish compiling.
    let mut source = String::from("use /std/{Str, Io, print}\nlet main() -> Io({}) =>\n");
    for _ in 0..24 {
        source.push_str("let _ = print(\"x\")!;\n");
    }
    source.push_str("print(\"done\\n\");\nmain()");
    assert_eq!(run(&source), format!("{}done\n", "x".repeat(24)).as_bytes());
}

/// A `!` reads its region's monad from a type whose *value slot* is still open, which is what a lambda checked against a caller's signature always has.
///
/// The region here is `Try(Io, Io/Error, ?)`: rigid head, rigid context arguments, and only the slot the `!` itself solves left open. Refusing it as `which is no monad` would be wrong twice — the type is one whose monad is plainly `(X) => Try(Io, Io/Error, X)`, and what would be missing is the reading, not the monad — and annotating the enclosing result type, which changes nothing about the monad, would make the identical program compile.
#[test]
fn a_bang_reads_its_monad_where_only_the_value_slot_is_open() {
    let source = r#"
        use /std/{Try, Io, Nat, Str}
        let take(@A: Type, body: (Nat) -> Try(Io, Io/Error, A)) -> Try(Io, Io/Error, A) =>
            body(1);
        let entry() -> /std/Io({}) =>
            let outcome = Try/run(take((n) =>
                let a = Try/pure(@Io, @Io/Error, n)!;
                Try/pure(a + 1)))!;
            match outcome
            | success(v) => /std/print(Nat/to_str(v))
            | failure(_) => /std/print("error")
            end;
        entry()
        "#;
    assert_eq!(run(source), b"2");
}

/// The two refusals the reading above must not have swallowed: a region whose type can never name a monad, and one whose type is never determined at all.
#[test]
fn a_region_that_names_no_monad_is_still_refused() {
    let rigid = error(
        r#"
        use /std/{Bool, Str, print}
        let probe(tag: Str, r: Bool) -> Bool =>
            let _ = print(tag)!;
            r;
        /std/print("x")
        "#,
    );
    assert!(rigid.contains("not a monad"), "unexpected error: {rigid}");

    let undetermined = error(
        r#"
        use /std/{Try, Io, Nat}
        let entry() -> /std/Io({}) =>
            let go = Try/run((() => let a = Try/pure(@Io, @Io/Error, 1)!; Try/pure(a + 1))())!;
            /std/print("ok");
        entry()
        "#,
    );
    assert!(
        undetermined.contains("never determined"),
        "unexpected error: {undetermined}"
    );
}

/// The region a refusal shows is written as a program writes it, as every type of a report is: its equality by its operator, with no line saying a term is shown as the compiler holds it.
#[test]
fn a_region_that_is_no_monad_is_written_as_its_reader_writes_it() {
    let report = error(
        r#"
        use /std/{Str, print, prove}
        use /std/Bool/{Holds}
        let region(s: Str, t: Str) -> Holds(s == t) =>
            let _ = print(s)!;
            prove();
        /std/print("x")
        "#,
    );
    assert!(
        report.contains("not a monad\n│  region: `Holds(s == t)`")
            && !report.contains("as the compiler holds it"),
        "unexpected report:\n{report}"
    );
}

/// A sequencing stranded in a region that is no monad names the monad the region would have to be, and leaves the result its continuation never produced as a goal: a blank is no term, so the report writes none.
#[test]
fn a_stranded_sequencing_leaves_its_result_a_goal() {
    let stranded = error(
        r#"
        use /std/{Nat, Str}
        use /std/ops/{Monad}
        let g(@M: (Type) -> Type, use Monad(M), a: M(Str)) -> Nat =>
            Monad/bind(a, (_) => Monad/pure(1));
        /std/print("x")
        "#,
    );
    assert!(
        stranded.contains("this sequencing needs a region whose type is M(?)"),
        "unexpected error: {stranded}"
    );
}

// Each kind of resource is used in the scope it was opened into and nowhere past it: an action over it is the answer of no scope but its own, where the same action run there is.
#[test]
fn an_action_over_a_resource_leaves_its_scope_for_none_of_them() {
    let child = "Proc/Child/spawn(s, Proc { ..Proc/new(\"x\", []), stdin = Proc/Stdio/piped(), stdout = Proc/Stdio/piped() })";
    let serial = "Serial/open(s, Path/of_str(\"/dev/x\"), Serial/config(9600))";
    let uses = [
        ("Tty/open(s)", "Tty/size(r)"),
        ("Tty/open(s)", "Io/read(r, 8)"),
        (serial, "Serial/drain(r)"),
        (serial, "Io/read(r, 8)"),
        (child, "Proc/Child/wait(r)"),
        (child, "Io/read(Proc/Child/stdout(r), 8)"),
        (child, "Io/write(Proc/Child/stdin(r), 0x[1])"),
        ("Tui/Session/open(s)", "Tui/Session/read(r)"),
        (
            "tcp/Socket/connect(s, \"h\", tcp/Port/of_nat(80))",
            "Io/read(r, 8)",
        ),
        (
            "tcp/Listener/listen(s, \"h\", tcp/Port/of_nat(80))",
            "Try/bind(tcp/Listener/accept(s, r), (_) => Try/pure(()))",
        ),
    ];

    for (open, used) in uses {
        let answering = |answer: &str| {
            typecheck(&fill!(
                "use /std/{Io, Path, Proc, Serial, Try, Tty, Tui, tcp}
                use /std/ops/{Monad}
                let entry() -> Try(Io, Io/Error, {}) =>
                    let _ = Try/scope((s) =>
                        let r = ${open}!;
                        ${answer})!;
                    Try/pure(());
                entry()",
                open,
                answer
            ))
        };

        assert_eq!(answering(used), Ok(()), "{used}");
        let refused = answering(&format!("Monad/pure({used})"))
            .expect_err("an action over a resource leaves the scope it was opened into");
        assert!(refused.contains("binder out of scope"), "{used}: {refused}");
    }
}

/// A program that opens `open` into a scope and into one inside it, `around` and `within`, and runs `used` in the inner one.
fn nested(open: &str, used: &str) -> Result<(), String> {
    let opened = |scope: &str| open.replace("SCOPE", scope);
    typecheck(&fill!(
        "use /std/{File, Io, Nat, Path, Try, Tty, Tui, http, tcp}
        use /std/ops/{Monad}
        let entry() -> Try(Io, Io/Error, {}) =>
            Try/scope((outer) =>
                let around = ${around}!;
                Try/inside(outer, (inner) =>
                    let within = ${within}!;
                    let _ = ${used}!;
                    Try/pure(())));
        entry()",
        around = opened("outer"),
        within = opened("inner"),
        used
    ))
}

/// A `Try` action of one scope lifts in a `Try` region of a scope inside it, as one of no failure does, and in none its scope does not outlive: the two bases have one former, and are two for the scope each names. In its own scope nothing is lifted.
#[test]
fn a_try_action_of_an_outer_scope_lifts_in_an_inner_one() {
    let taken = |held: &str, region: &str| {
        typecheck(&fill!(
            "use /std/{File, Io, Try}
            use /std/ops/{Monad}
            pub let taken(
                @o: Io/Scope,
                @s: Io/Scope,
                @_: Io/Scope/Outlives(o, s),
                f: File(${held}),
            ) -> Try(Io/Scoped(${region}), Io/Error, Io/Chunk) =>
                let c = Io/read(f, 8)!;
                Try/pure(c);
            Io/pure(())",
            held,
            region
        ))
    };

    assert_eq!(taken("o", "s"), Ok(()));
    assert_eq!(taken("s", "s"), Ok(()));
    let refused = taken("s", "o").expect_err("an inner scope's file is read in no outer one");
    assert!(refused.contains("Io/Scope/Outlives(s, o)"), "{refused}");
}

// What takes a resource of one scope into another takes it inward alone: a terminal is raw, and a connection accepted, for no longer than the scope the terminal or the listener is open in.
#[test]
fn a_resource_is_taken_into_a_scope_inside_its_own_and_not_out_of_it() {
    let listener = "tcp/Listener/listen(SCOPE, \"h\", tcp/Port/of_nat(80))";
    let taken = [
        (
            "Tty/open(SCOPE)",
            "Tty/raw(inner, around, 0x[])",
            "Monad/lift(Tty/raw(outer, within, 0x[]))",
        ),
        (
            listener,
            "tcp/Listener/accept(inner, around)",
            "Monad/lift(tcp/Listener/accept(outer, within))",
        ),
    ];

    for (open, inward, outward) in taken {
        assert_eq!(nested(open, inward), Ok(()), "{inward}");
        let refused = nested(open, outward).expect_err("a resource is not taken outward");
        assert!(
            refused.contains("Io/Scope/Outlives(inner, outer)"),
            "{outward}: {refused}"
        );
    }
}

// What a program hands `/std` to run in a scope of its own uses what is open in the scope it asked in, and nothing of a scope opened inside that one, which may end while it runs.
#[test]
fn a_callback_uses_the_scope_it_is_asked_in_and_none_inside_it() {
    let log = "File/open(SCOPE, Path/of_str(\"log.txt\"), File/Mode/write())";
    let callbacks = [
        "tcp/Listener/serve(outer, \"h\", tcp/Port/of_nat(80), (_) =>
            let _ = Try/run(Io/write(LOG, 0x[1]))!;
            Monad/pure(()))",
        "http/Server/serve(outer, http/Server/default, \"h\", tcp/Port/of_nat(80), (_) =>
            Monad/bind(Try/run(Io/write(LOG, 0x[1])), (_) => Monad/pure(http/Response/of_text(200, \"ok\"))))",
        "Tui/main(outer, Tui {
            init = (0, Tui/Directive/perform(Monad/bind(Try/run(Io/write(LOG, 0x[1])), (_) => Monad/pure(0)))),
            update(model: Nat, _) => (model, Tui/Directive/none()),
            view(_) => Tui/Pane/paragraph(Tui/Style/plain, \"\") })",
    ];

    for callback in callbacks {
        let used = |scope: &str| {
            nested(
                log,
                &format!("Monad/lift({})", callback.replace("LOG", scope)),
            )
        };

        assert_eq!(used("around"), Ok(()), "{callback}");
        let refused =
            used("within").expect_err("a callback uses no scope inside the one it is asked in");
        assert!(
            refused.contains("Io/Scope/Outlives(inner, "),
            "{callback}: {refused}"
        );
    }
}
