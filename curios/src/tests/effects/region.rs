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
        pub def main() -> Io({}) =>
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
        pub def main() -> Io({}) =>
            let n = Monad/pure(65)!;
            print(Nat/to_str(n));
        main()
        "#;

    assert_eq!(run(source), b"65");
}

/// A `match` under a `!` whose type is stuck on what it matches is an action of the region's monad where each arm is one: `Fam(n)` is no monad's while `n` is open, and is `Io(Nat)` in either arm. The control states the type.
#[test]
fn a_match_whose_arms_alone_are_actions_is_run_under_a_bang() {
    for bound in ["match n | 0 => act(n) | _ + 1 => act(n) end!", "stated(n)!"] {
        let source = fill!(
            r#"
            use /std/{Io, Nat, print}
            def Fam(n: Nat) -> Type => match n | 0 => Io(Nat) | _ + 1 => Io(Nat) end;
            def act(n: Nat) -> Fam(n) => match n | 0 => Io/pure(1) | _ + 1 => Io/pure(2) end;
            def stated(n: Nat) -> Io(Nat) => match n | 0 => act(n) | _ + 1 => act(n) end;
            def go(n: Nat) -> Io({}) =>
                let x = ${bound};
                print(Nat/to_str(x));
            go(3)
            "#,
            bound
        );

        assert_eq!(run(&source), b"2", "{bound}");
    }
}

/// An action under a `!` whose type has a head is read once, for its monad, and handed to the bind as it came out: a monad of a callback's own, named after the callback's parameter and found by inference, stands under the one binder it was read under.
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
        def with(@A: Type, body: (tag: Tag) -> On(tag, A)) -> Io(A) =>
            body(Tag { 1 }).0;
        pub def main() -> Io({}) =>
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
        def ignore(@T: Type, program: () -> T) -> Io({}) => print("x");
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
        def ignore(@T: Type, program: () -> T) -> Io({}) => print("x");
        def n: Nat = 3;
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
        def probe(tag : Str, r : Bool) -> Bool =>
            let _ = print(tag)!;
            r;
        /std/Io/pure(())
        "#,
            "Bool",
        ),
        (
            r#"
        use /std/{Nat, List, print}
        def f(xs : List(Nat)) -> Nat => List/fold(xs, 0, (x, acc) => print("x")!);
        /std/Io/pure(())
        "#,
            "Nat",
        ),
        // A proof's region, which is a proposition: nothing is sequenced into a proof.
        (
            r#"
        use /std/{Io}
        use /std/Bool/{True, Holds}
        def sequenced() -> Holds(true) => let _ = Io/pure(1)!; True/qed();
        /std/Io/pure(())
        "#,
            "Holds(true)",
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
        ("def n: Nat = Io/pure(3)!;", "region: `Nat`"),
        (
            "def latch: Io/Latch = Io/Latch/new()!;",
            "region: `Io/Latch`",
        ),
        (
            "def xs: List(Nat) = Io/pure([1])!;",
            "wanted: `/std/ops/Monad/Lift(Io, List)`",
        ),
    ] {
        let function = binding.replacen(':', "() ->", 1).replacen(" = ", " => ", 1);
        for (declaration, refusal) in [(binding, "`!` outside a function"), (&function, refusal)] {
            let source = fill!(
                "use /std/{Nat, List, Io}\n${declaration}\n()\n",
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
        "use /std/{Nat, Io}\ndef both() -> Io({}) =>\n    let x = 1!;\n    Io/pure(());\nboth()\n",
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
        def f(@M : (Type) -> Type, use Monad(M), a : M(Nat)) -> M(Nat) =>
            let x = a!;
            Monad/pure(x + 1);
        /std/Io/pure(())
        "#;

    typecheck(source).expect("a parameterized monad region sequences");
}

#[test]
fn a_long_sequencing_chain_compiles_and_runs() {
    // `inline_known_calls` prunes each inlined callee's dead body between sweeps; left standing, its call sites would keep counting, callees would turn multi-site, and a `!` chain's continuations would duplicate exponentially — 16 sequenced actions would not finish compiling.
    let mut source = String::from("use /std/{Str, Io, print}\ndef main() -> Io({}) =>\n");
    for _ in 0..24 {
        source.push_str("let _ = print(\"x\")!;\n");
    }
    source.push_str("print(\"done\\n\");\nmain()");
    assert_eq!(run(&source), format!("{}done\n", "x".repeat(24)).as_bytes());
}

/// A `!` reads its region's monad from a type whose *value slot* is still open, which is what a lambda checked against a caller's signature always has.
///
/// The region here is `Io/Try(Io/Error, ?)`: rigid head, rigid context arguments, and only the slot the `!` itself solves left open. Refusing it as `which is no monad` would be wrong twice — the type is one whose monad is plainly `(X) => Io/Try(Io/Error, X)`, and what would be missing is the reading, not the monad — and annotating the enclosing result type, which changes nothing about the monad, would make the identical program compile.
#[test]
fn a_bang_reads_its_monad_where_only_the_value_slot_is_open() {
    let source = r#"
        use /std/{Io, Nat, Str}
        def take(@A: Type, body: (Nat) -> Io/Try(Io/Error, A)) -> Io/Try(Io/Error, A) =>
            body(1);
        def entry() -> /std/Io({}) =>
            let outcome = Io/Try/run(take((n) =>
                let a = Io/Try/pure(@Io/Error, n)!;
                Io/Try/pure(a + 1)))!;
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
        def probe(tag: Str, r: Bool) -> Bool =>
            let _ = print(tag)!;
            r;
        /std/print("x")
        "#,
    );
    assert!(
        rigid.contains("not a monad")
            && rigid.contains("one whose result is `/std/Io(Bool)` sequences this one"),
        "unexpected error: {rigid}"
    );

    let undetermined = error(
        r#"
        use /std/{Io, Nat}
        def entry() -> /std/Io({}) =>
            let go = Io/Try/run((() => let a = Io/Try/pure(@Io/Error, 1)!; Io/Try/pure(a + 1))())!;
            /std/print("ok");
        entry()
        "#,
    );
    assert!(
        undetermined.contains("never determined"),
        "unexpected error: {undetermined}"
    );
}

/// The result that would sequence a `!` is the monad of the action it runs at the function's own result. A `!` on a value of no monad is told none, having none to be sequenced by.
#[test]
fn a_region_that_is_no_monad_is_told_the_result_to_write() {
    for (parameter, told) in [
        (
            "Option(Nat)",
            "one whose result is `Option(Str)` sequences this one",
        ),
        (
            "Io/Try(Nat, Nat)",
            "one whose result is `Io/Try(Nat, Str)` sequences this one",
        ),
        ("Nat", ""),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Io, Nat, Option, Str}
            def f(a: ${parameter}) -> Str =>
                let n = a!;
                Nat/to_str(n);
            /std/print("")
            "#,
            parameter
        ));

        assert!(
            report.contains("not a monad")
                && report.contains(told)
                && report.contains("one whose result is") != told.is_empty(),
            "{parameter}: {report}"
        );
    }
}

/// The result that would sequence a `!` is read off the action's type, and where that takes too long to compute the report says that it ran out, and tells none.
#[test]
fn a_result_to_write_that_was_not_computed_is_said_to_be_left_out() {
    let report = |rounds: &str| {
        let source = fill!(
            r#"
            use /std/{Nat, Option, Str}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def Act(n: Nat) -> Type => match n | 0 => Option(Nat) | _ + 1 => Nat end;
            def f(a: Act(slow(${rounds}))) -> Str =>
                let n = a!;
                "";
            /std/print("")
            "#,
            rounds
        );
        typecheck_within(3_000_000, &source).expect_err("the region is refused")
    };
    let told = "one whose result is `Option(Str)` sequences this one";
    let ran_out = "this report ran out of its budget, and may leave something out";

    let computed = report("3");
    assert!(
        computed.contains(told) && !computed.contains(ran_out),
        "{computed}"
    );
    let uncomputed = report("100000000");
    assert!(
        uncomputed.contains("not a monad")
            && uncomputed.contains(ran_out)
            && !uncomputed.contains("one whose result is")
            && !uncomputed.contains("budget spent"),
        "{uncomputed}"
    );
}

/// A result is told where its author wrote it beside the function: a definition's, one a `let` states, and one an arm of its body specializes, told as it is written. It is told of no function whose result is another's to fix, one handed to a call, held by a structure or a witness, or stated under a name that stands for its type, nor of one that answers a type, whose readers read a type there.
#[test]
fn a_result_is_told_to_the_author_who_wrote_it_alone() {
    let told = "one whose result is `Io(Nat)` sequences this one";
    for (item, result) in [
        ("def f(n: Nat) -> Nat => let () = print(\"a\")!; n;", told),
        (
            "def f(n: Nat) -> Nat => let g(m: Nat) -> Nat => match print(\"a\")! | () => m end; g(n);",
            told,
        ),
        (
            "def Fam(n: Nat) -> Type => match n | 0 => Nat | _ => Str end;\ndef f(n: Nat) -> Fam(n) => match n | 0 => let () = print(\"a\")!; 0 | _ => \"\" end;",
            "one whose result is `Io(Fam(n))` sequences this one",
        ),
        (
            "def f(xs: List(Nat)) -> Nat => List/fold(xs, 0, (x, acc) => let () = print(\"a\")!; acc + x);",
            "",
        ),
        (
            "struct Step: pub Type { run: (Nat) -> Nat }\ndef s: Step = Step { run = (n) => let () = print(\"a\")!; n };",
            "",
        ),
        (
            "struct Own: pub Type { n: Nat }\nsatisfy Show(Own) { show(o) => let () = print(\"a\")!; Nat/to_str(o.n) }",
            "",
        ),
        (
            "def Step: Type = (Nat) -> Nat;\ndef f: Step = (n) => let () = print(\"a\")!; n;",
            "",
        ),
        ("def f(n: Nat) -> Type => let () = print(\"a\")!; Nat;", ""),
    ] {
        let report = error(&fill!(
            "use /std/{Io, List, Nat, Show, Str, print}\n${item}\nprint(\"\")\n",
            item
        ));

        assert!(
            report.contains("not a monad")
                && report.contains(result)
                && report.contains("one whose result is") != result.is_empty(),
            "{item}: {report}"
        );
    }
}

/// A goal in the action a refused `!` runs is told by no report, as no goal of a refused declaration is, though the refusal reads the action.
#[test]
fn a_goal_in_a_refused_bangs_action_is_told_by_no_report() {
    let report = error(
        r#"
        use /std/{Nat, print}
        def f(n: Nat) -> Nat =>
            let () = print(?)!;
            n;
        print("")
        "#,
    );

    assert!(
        report.contains("not a monad")
            && report.matches("[error]").count() == 1
            && !report.contains("expected"),
        "{report}"
    );
}

/// The region a refusal shows is written as a program writes it, as every type of a report is: its equality by its operator, with no line saying a term is shown as the compiler holds it. A proposition is what no action answers, so no result to write is told.
#[test]
fn a_region_that_is_no_monad_is_written_as_its_reader_writes_it() {
    let report = error(
        r#"
        use /std/{Str, print, prove}
        use /std/Bool/{Holds}
        def region(s: Str, t: Str) -> Holds(s == t) =>
            let _ = print(s)!;
            prove();
        /std/print("x")
        "#,
    );
    assert!(
        report.contains("not a monad\n│  region: `Holds(s == t)`")
            && !report.contains("one whose result is")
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
        def g(@M: (Type) -> Type, use Monad(M), a: M(Str)) -> Nat =>
            Monad/bind(a, (_) => Monad/pure(1));
        /std/print("x")
        "#,
    );
    assert!(
        stranded.contains("this sequencing needs a region whose type is M(?)"),
        "unexpected error: {stranded}"
    );
}

/// A program whose types name a number bound by the body that is handed it, as `within` and `beneath` hand one: `Key(n)` is read by an action of `In(n, _)`, which nothing outside the body may name. The read's own type is found by a witness, the one that names the monad a `Stream` is read in, or the one at the constructor its value's type is made with.
const INDEXED: &str = r#"
    use /std/{Io, Nat}
    use /std/ops/{Monad}
    struct In(n: Nat, A: Type): Type { Io(A) }
    satisfy (@n: Nat) -> Monad((A: Type) => In(n, A)) {
        pure(@_, a) => In { Io/pure(a) },
        bind(@_, @_, m, f) => In { Io/bind(m.0, (a) => f(a).0) },
    }
    struct Over(M: (Type) -> Type, A: Type): Type { M(A) }
    satisfy (@M: (Type) -> Type, use Monad(M)) -> Monad((A: Type) => Over(M, A)) {
        pure(@_, a) => Over { Monad/pure(a) },
        bind(@_, @_, m, f) => Over { Monad/bind(m.0, (a) => f(a).0) },
    }
    struct Key(n: Nat): Type { Nat }
    concept Stream(S: Type): Type {
        On(Type) -> Type,
        read(S) -> Over((A: Type) => On(A), Nat),
    }
    satisfy (@n: Nat) -> Stream(Key(n)) {
        On(A) => In(n, A),
        read(k) => Over { In { Io/pure(k.0) } },
    }
    concept Reads(F: (Nat) -> Type): Type {
        read_once(@n: Nat, stream: F(n)) -> In(n, Nat),
    }
    satisfy Reads(Key) { read_once(k) => In { Io/pure(k.0) } }
    def answer(@M: (Type) -> Type, @A: Type, use Monad(M), a: A) -> Over(M, A) =>
        Over { Monad/pure(a) };
    def within(@A: Type, body: (n: Nat) -> In(n, A)) -> Io(A) => body(3).0;
    def beneath(@A: Type, body: (n: Nat) -> Over((X: Type) => In(n, X), A)) -> Io(A) =>
        body(3).0.0;
    def key(n: Nat) -> In(n, Key(n)) => In { Io/pure(Key { n }) };
    def key_beneath(n: Nat) -> Over((X: Type) => In(n, X), Key(n)) => Over { key(n) };
    "#;

/// An action kept for after the body it needs is told of the answer that would carry the body's binder out, the type named, though that type is known only once a witness is found, late in its declaration, and in a function of no parameter as in one of a parameter. The value itself, whose type needs no witness, is told the same, and the action run in the body is accepted.
#[test]
fn an_action_kept_for_after_its_body_is_told_of_the_binder_it_names() {
    for parameters in ["", "m: Nat"] {
        let answering = |body: &str, key: &str, answer: &str| {
            typecheck(&fill!(
                "${indexed}
                def entry(${parameters}) -> Io({}) =>
                    let _ = ${body}((n) =>
                        let k = ${key}(n)!;
                        ${answer})!;
                    Io/pure(());
                Io/pure(())",
                indexed = INDEXED,
                parameters,
                body,
                key,
                answer
            ))
        };

        for (body, key, kept, value, run) in [
            (
                "beneath",
                "key_beneath",
                ("answer(Stream/read(k))", "Over("),
                "answer(k)",
                "Stream/read(k)",
            ),
            (
                "within",
                "key",
                (
                    "Monad/pure(@(X: Type) => In(n, X), Reads/read_once(k))",
                    "In(n, Nat)`",
                ),
                "Monad/pure(k)",
                "Reads/read_once(k)",
            ),
        ] {
            assert_eq!(answering(body, key, run), Ok(()), "({parameters}) {run}");
            for (refused, type_) in [kept, (value, "Key(n)`")] {
                let report = answering(body, key, refused)
                    .expect_err("an answer names the binder of the body it leaves");
                assert!(
                    report.contains("binder out of scope")
                        && report.contains(&format!(
                            "the implicit argument `A` of `{body}` cannot be `{type_}"
                        ))
                        && report.contains("`n` is bound inside the argument, where `A` is not"),
                    "({parameters}) {refused}: {report}"
                );
            }
        }
    }
}

/// An action kept by a `pure` whose monad nothing names is told as undecided, that monad among what was never solved: at `(X) => X` the action is the body's own and its answer a number, as where it is written alone, and at `(X) => In(n, X)` it is kept, and its answer names `n`. Which is meant is the program's to say, and where it says the second it is told of `n`.
#[test]
fn an_action_kept_by_a_pure_of_no_named_monad_is_told_as_undecided() {
    for parameters in ["", "m: Nat"] {
        let report = typecheck(&fill!(
            "${indexed}
            def entry(${parameters}) -> Io({}) =>
                let _ = within((n) =>
                    let k = key(n)!;
                    Monad/pure(Reads/read_once(k)))!;
                Io/pure(());
            Io/pure(())",
            indexed = INDEXED,
            parameters
        ))
        .expect_err("nothing says which monad is meant");
        assert!(
            report.contains("`M` of `Monad/pure`") && !report.contains("cannot be"),
            "({parameters}): {report}"
        );
    }
}

/// A guess among several is no reason for a refusal: `?F(?n)` against `Slot(3, n)` is answered by `(i) => Slot(i, n)` at `3` as well as by the function the compiler guesses, `(k) => Slot(3, k)` at `n`, which would carry `n` out. The program is told as undecided where nothing says which, and accepted where it writes the first or asks for a witness declared at it.
#[test]
fn an_escape_behind_a_guess_among_several_is_not_told() {
    let reading = |call: &str| {
        typecheck(&fill!(
            r#"
            use /std/{Io, Nat}
            struct In(n: Nat, A: Type): Type { Io(A) }
            struct Slot(i: Nat, k: Nat): Type { Nat }
            concept Reads(F: (Nat) -> Type): Type {
                read_once(@n: Nat, stream: F(n)) -> In(n, Nat),
            }
            satisfy (@k: Nat) -> Reads((i: Nat) => Slot(i, k)) {
                read_once(s) => In { Io/pure(s.0) },
            }
            def plain(@F: (Nat) -> Type, @n: Nat, _stream: F(n)) -> In(n, Nat) =>
                In { Io/pure(0) };
            def out(@A: Type, _body: (n: Nat, s: Slot(3, n)) -> A) -> Nat => 0;
            def entry(m: Nat) -> Nat => out((n, s) => ${call}) + m;
            Io/pure(())
            "#,
            call
        ))
    };

    assert_eq!(reading("plain(@(i: Nat) => Slot(i, n), s)"), Ok(()));
    assert_eq!(reading("Reads/read_once(s)"), Ok(()));
    let report = reading("plain(s)").expect_err("nothing says which function is meant");
    assert!(
        report.contains("of `plain`") && !report.contains("cannot be"),
        "{report}"
    );
}
