//! What a goal reports — its solution, its pin, its scope and its batch. The candidates suggested to fill one are `suggestion`'s.

use {
    super::test_support::*,
    crate::*,
    curios_common::{Report, fill},
    curios_surface::RootSource,
};

#[test]
fn a_goal_batch_classifies_as_incomplete_and_a_hard_error_as_failure() {
    // The typed split the CLI's exit codes rest on: a written-goal batch is incomplete development state, a type mismatch a hard failure.
    let goals = entrypoint_of("def m : /std/Nat = ?; /std/Io/pure(())");
    assert!(matches!(
        compile_with_prelude(&Judging::default(), &goals, &RootSource::none(), |_| {}),
        Err(CompileError::Incomplete(_))
    ));

    let mismatch = entrypoint_of("def bad : /std/Nat = true; /std/Io/pure(())");
    assert!(matches!(
        compile_with_prelude(&Judging::default(), &mismatch, &RootSource::none(), |_| {}),
        Err(CompileError::Failure(_))
    ));
}

/// What fits a goal is read off the text and never off what was built before it: a function the baseline holds and the edit did not touch is offered as it is to the same text compiled over nothing of it.
#[test]
fn a_goal_is_offered_a_function_kept_from_the_baseline() {
    let source = |body: &str| {
        fill!(
            "use /std/{Nat}\n\npub def mid(n: Nat) -> Nat => Nat/max(n, 3);\n\npub def area(a: Nat, b: Nat) -> Nat => ${body};\n",
            body
        )
    };
    let report = |baseline: &str| {
        recompile_over(&source("? * b"), &unit_of(baseline))
            .err()
            .expect("a goal is no program")
    };

    let kept = report(&source("a * b"));

    assert!(kept.contains("mid(a)"), "unexpected report: {kept}");
    assert_eq!(kept, report("pub def other: {} = ();\n"));
}

#[test]
fn solved_goal_reports_its_solution() {
    // `id ? 5`: the type argument `?` is solved to `Nat` from the value `5` (`id ? x`) — but a written goal never compiles: the module still elaborates fully, then zonk reports what it determined.
    let source = r#"
        def id(A : Type, a : A) -> A => a;
        def subject : /std/Nat = id(?, 5);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("? : Type"), "unexpected error: {error}");
    assert!(
        error.contains("`/std/Nat` inferred"),
        "unexpected error: {error}"
    );
}

#[test]
fn a_goal_solved_by_a_proposition_is_reported_at_prop() {
    // The goal stands for a type left to inference, whose sort is a quality its solution decides: `True` is a proposition, so the goal is reported at `Prop`.
    let error = compile("def u : ? = /std/Bool/True/qed(); /std/Io/pure(())").unwrap_err();

    assert!(error.contains("? : Prop"), "unexpected error: {error}");
    assert!(
        error.contains("` inferred") && error.contains("True"),
        "unexpected error: {error}"
    );
}

/// A prelude signature is reported under the names it was written with: `pow(base: Nat, exp: Nat)` is one type with `shl(a: Nat, b: Nat)`, a row beside it in `/sys/Nat`, and is stored as its own spelling of it.
#[test]
fn a_prelude_signature_is_reported_under_the_names_it_was_written_with() {
    let error = compile("def y : ? = /std/Nat/pow; /std/Io/pure(())").unwrap_err();

    assert!(
        error.contains("`(base: /std/Nat, exp: /std/Nat) -> /std/Nat` inferred"),
        "unexpected report: {error}"
    );
}

#[test]
fn pinned_through_the_expected_type_reports_the_pin() {
    // `id ? true` checked against `/std/Bool`: the turnaround pins the type argument `?` to `Bool` through the expected type (a type-level pin), and the goal report names that solution.
    let source = r#"
        use /std/{Bool}
        def id(A : Type, a : A) -> A => a;
        def subject : /std/Bool = id(?, true);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(
        error.contains("`Bool` inferred"),
        "unexpected error: {error}"
    );
}

#[test]
fn unconstrained_goal_reports_undetermined() {
    // `let m : Nat = ? in m`: nothing constrains the value of `?`, so the goal report shows its type but no solution.
    let source = r#"
        use /std/{Nat}
        def m : Nat = ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(
        error.contains("`Nat` expected"),
        "unexpected error: {error}"
    );
    // No `? =` clause: nothing determined the goal.
    assert!(!error.contains("inferred"), "unexpected error: {error}");
}

#[test]
fn report_includes_the_local_scope() {
    // The goal sits under `x`'s binder, so the Γ frozen at its birth — just that binder — appears in the report.
    let source = r#"
        use /std/{Nat}
        def f(x : Nat) -> Nat => ?;
        def subject : /std/Nat = f(1);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("x : Nat"), "unexpected error: {error}");
}

/// A goal lists what its reader can use where it stands: each name in scope, and under `_` a proof, one a tuple holds among them, and a premise, which a bound follows from and resolution finds with no name written. A value no name reaches has no line, whether a match opened it to read a pattern, its reader left it blank or a later binder took its name, but where a term shown beside it mentions it. Nor has a name of elaboration's own, as what it writes at the head of an arm to say what the arm's equations say of a field takes: where a term holds one, it is shown as what its reader wrote for it.
#[test]
fn a_goal_lists_what_its_reader_can_use() {
    for (item, listed) in [
        (
            r#"pub def f(s: Str) -> Nat => match s | "ab" => ? | _ => 0 end;"#,
            &["s : Str"][..],
        ),
        (
            "pub def f(p: {Nat, Nat}) -> Nat => match p | (_, x) => ? end;",
            &["p : {Nat, Nat}", "x : Nat"],
        ),
        (
            "pub def f(o: Option(Nat)) -> Nat => match o | none() => 0 | some(_) => ? end;",
            &["o : Option(Nat)"],
        ),
        (
            "pub def f(_: Nat, n: Nat, _: Holds(n < 5)) -> Nat => ?;",
            &["n : Nat", "_ : Holds(n < 5)"],
        ),
        (
            "pub def f(n: Nat, _: {Nat, Holds(n < 5)}, _: {Nat, Str}) -> Nat => ?;",
            &["n : Nat", "_ : {Nat, Holds(n < 5)}"],
        ),
        (
            "pub def f(n: Nat) -> (Str) -> Nat => (n) => ?;",
            &["n : Str"],
        ),
        (
            "pub def f(n: Nat) -> (Nat) -> Nat => (n) => ?;",
            &["n : Nat"],
        ),
        (
            "pub def f(@A: Type, a: A, use Show(A)) -> Nat => ?;",
            &["A : Type", "a : A", "_ : Show(A)"],
        ),
        (
            "pub def f(xs: List(Nat)) -> Eq()(xs, xs) => match xs | [] => Eq/refl() | [_, ..t] => ? end;",
            &["xs : List(Nat)", "?\u{2070} : Nat", "t : List(Nat)"],
        ),
        (
            "pub def f(xs: List(Nat), u: {Nat, Nat}, e: Eq()(u.1, List/length(xs) + 1)) -> Nat => match e | refl() => ? end;",
            &[
                "xs : List(Nat)",
                "u : {Nat, Nat}",
                "e : Eq(@Nat)(List/length(xs) + 1, List/length(xs) + 1)",
            ],
        ),
        (
            "induct Same: (Nat, Nat) -> pub Prop | same(@z: Nat): (z, z) end\npub def f(u: {Nat, Nat}, h: Same(u.0, u.1)) -> Nat => match h | same() => ? end;",
            &["u : {Nat, Nat}", "h : Same(u.1, u.1)"],
        ),
    ] {
        let error = compile(&fill!(
            "use /std/{Nat, Str, Option, List, Eq, Show, Io}\nuse /std/Bool/{Holds}\n\n${item}\n\nIo/pure(())\n",
            item
        ))
        .unwrap_err();
        // The scope's lines are the facts that state a type, none of them the goal's own or a quoted line's.
        let lines = error
            .lines()
            .map(|line| line.trim_start_matches(['│', ' ']))
            .filter(|line| line.contains(" : ") && !line.starts_with("? "))
            .collect::<Vec<_>>();

        assert_eq!(lines, listed, "`{item}`: {error}");
    }
}

#[test]
fn goal_in_synthesis_position_reports_a_meta_type() {
    // A bare `?` with nothing to check against: a fresh metavariable stands in as its type, so the goal still reaches zonk's report (instead of dying with `CannotInfer` during elaboration) and shows the undetermined stand-in.
    //
    // The synthesis position is a typeless local `let`, not the entrypoint tail: the tail is always *checked* — against the fixture's stated type here, against `Io({})` in a real program — so it cannot host a term with nothing to check against.
    let source = r#"
        let anything = ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("`?` expected"), "unexpected error: {error}");
    // No `? =` clause: nothing determined the goal.
    assert!(!error.contains("inferred"), "unexpected error: {error}");
}

#[test]
fn several_goals_report_together_in_declaration_order() {
    // Two written goals in different declarations: one elaboration reports both — in declaration order — instead of stopping at the first.
    let source = r#"
        use /std/{Nat, Bool}
        def m : Nat = ?;
        def b : Bool = ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert_eq!(
        error.matches("└─ [goal]").count(),
        2,
        "unexpected error: {error}"
    );
    let nat = error
        .find("`Nat` expected")
        .expect("the Nat goal is reported");
    let bool_ = error
        .find("`Bool` expected")
        .expect("the Bool goal is reported");
    assert!(nat < bool_, "goals out of declaration order: {error}");
}

#[test]
fn item_and_entrypoint_tail_goals_share_one_batch() {
    // A goal in a declaration and a goal in the entrypoint tail: both land in the same report.
    let source = r#"
        use /std/{Nat}
        def m : Nat = ?;
        def subject : /std/Nat = /std/Nat/add(m, ?);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert_eq!(
        error.matches("└─ [goal]").count(),
        2,
        "unexpected error: {error}"
    );
}

#[test]
fn solved_and_unsolved_goals_share_one_batch() {
    // An unconstrained goal and a solved one: the batch keeps each entry's own verdict — no solution line for the first, `? = Nat` for the second.
    let source = r#"
        use /std/{Nat}
        def id(A : Type, a : A) -> A => a;
        def m : Nat = ?;
        def subject : /std/Nat = id(?, 5);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert_eq!(
        error.matches("└─ [goal]").count(),
        2,
        "unexpected error: {error}"
    );
    assert!(
        error.contains("`Nat` expected"),
        "unexpected error: {error}"
    );
    assert!(error.contains("? : Type"), "unexpected error: {error}");
    assert!(error.contains("` inferred"), "unexpected error: {error}");
}

#[test]
fn each_goal_in_a_batch_names_its_binders_as_written() {
    // Two items each bind `n`. The rename map is per report, so both goals say `n`; a batch-wide map would suffix the second `n2` — a collision with a binder from a goal this one cannot see.
    let source = r#"
        use /std/{Nat}
        def first(n : Nat) -> Nat => ?;
        def second(n : Nat) -> Nat => ?;
        /std/print("")
    "#;

    let error = compile(source).unwrap_err();

    assert_eq!(
        error.matches("  n : Nat").count(),
        2,
        "unexpected error: {error}"
    );
    assert!(!error.contains("n2"), "unexpected error: {error}");
}

#[test]
fn types_spell_operators_as_infix_not_witness_projections() {
    // The concept-dispatch rebuild (`a + b` ≙ a witness projection call — `elaborate_infix`) folds back to its source spelling in reports, nested operands parenthesized, and no anonymous witness name leaks.
    let source = r#"
        use /std/{Nat, Eq}
        def claim : Eq()((1 + 2) * 3, 9) = ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("(1 + 2) * 3"), "unexpected error: {error}");
    assert!(!error.contains("witness"), "unexpected error: {error}");
}

#[test]
fn a_hole_where_a_congruences_function_belongs_reports_as_a_goal_with_its_obligation() {
    // The hole stands where `Eq/cong` takes its function: `?f(double(p))` against `double(p) + 2` is a metavariable-headed application against a value, which has no imitation to try but no refutation either — a constant solution could exist. A survivor held up by written goals alone is the goals' own report — neither a hard `type mismatch` telling the author the program is wrong nor a postponed-conversion error: the batch names the hole, its type, and — as `? such that` lines — the conversions it has to make true, which is what tells the author `f` sends `double(p)` to `double(p) + 2`. A program with a goal in it never compiles, so the surrendered conversion is never unchecked; the classification is incomplete, not failure.
    let source = r#"
        use /std/{Nat, Eq}
        def double(n : Nat) -> Nat => match n | 0 => 0 | p + 1 => double(p) + 2 end;
        def double_correct(n : Nat) -> Eq()(double(n), n * 2) =>
            match n
            | 0 => Eq/refl()
            | p + 1 => Eq/cong(?, double_correct(p))
            end;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(
        error.contains("`(Nat) -> Nat` expected"),
        "unexpected error: {error}"
    );
    assert!(
        error.contains("? such that ?(double(p)) \u{2261} double(p) + 2"),
        "unexpected error: {error}"
    );
    assert!(
        !error.contains("type mismatch"),
        "unexpected error: {error}"
    );
    assert!(
        !error.contains("undecided conversion"),
        "unexpected error: {error}"
    );
    // `subst`'s result `P(y)` meets any goal once `double_correct(p)` fills its proof slot; an undecided fit of a parameter-headed result is refused.
    assert!(!error.contains("Eq/subst("), "vacuous fit offered: {error}");

    let entrypoint = entrypoint_of(source);
    assert!(matches!(
        compile_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            |_| {}
        ),
        Err(CompileError::Incomplete(_))
    ));
}

#[test]
fn typecheck_rejects_a_goal() {
    // `zonk` is included in the fast path, so a written goal is still reported — type-checking is fully validated even though nothing is compiled past it.
    let error = typecheck(
        r#"
        use /std/{Nat}
        def m : Nat = ?;
        /std/Io/pure(())
        "#,
    )
    .unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
}

/// A refusal beside a written goal is the refusal's exit and both reports: the refused item's first, then the goal at its occurrence.
#[test]
fn a_goal_beside_a_refusal_classifies_as_mixed() {
    let mixed = entrypoint_of("def bad : /std/Nat = true; def m : /std/Nat = ?; /std/Io/pure(())");
    let Err(error) = compile_with_prelude(&Judging::default(), &mixed, &RootSource::none(), |_| {})
    else {
        panic!("a refused item compiles nothing");
    };

    let CompileError::Mixed { reports, failures } = error else {
        panic!("mixed, got {error:?}");
    };
    assert_eq!(failures, 1);
    assert_eq!(reports.len(), 2, "{reports:?}");
    assert_eq!(reports[0].headline, "type mismatch");
    assert_eq!(reports[1].headline, "`/std/Nat` expected");
}

/// A written `?` is given no type that contains itself, though a solved one stays spelled as the `?` its report shows: `b` is no list of itself, and no function from itself.
#[test]
fn a_goal_is_given_no_type_that_contains_itself() {
    for call in ["e(b, [b])", "e([b], b)", "e(b, Option/some(b))", "g(b, b)"] {
        let error = compile(&fill!(
            r#"
            use /std/{Nat, Option}
            def e(@S: Type, a: S, b: S) -> Nat => 0;
            def g(@S: Type, m: (S) -> Nat, s: S) -> Nat => m(s);
            def f(b: ?) -> Nat => ${call};
            /std/Io/pure(())
            "#,
            call
        ))
        .unwrap_err();

        assert!(error.contains("└─ [error]"), "{call} is accepted: {error}");
    }
}

/// What fits a goal is tried with a local of every type, one whose type is a `?` of its own among them: a candidate that would have to be given itself is no candidate.
#[test]
fn a_goal_is_offered_what_fits_beside_a_local_of_an_unknown_type() {
    let error = compile(
        r#"
        use /std/{Nat}
        def f(b: ?, o: Nat) -> Nat => match o | 1 => 0 | _ => ? end;
        /std/Io/pure(())
        "#,
    )
    .unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
}

/// A `Monad` witness that holds a goal, or is refused, is declared still: an action of its monad is embedded as it is under a witness that stands, and the function that binds it is told nothing.
#[test]
fn an_action_of_a_monad_whose_witness_is_held_is_embedded_still() {
    let program = |bind: &str| {
        entrypoint_of(&fill!(
            r#"
            use /std/{Nat, Io}
            use /std/ops/{Monad}
            use /std/ops/Monad/{Lift}
            pub struct Box(A: Type): pub Type { value: A }
            def boxed(n: Nat) -> Box(Nat) => Box { value = n };
            satisfy Monad(Box) { pure(@_, a) => Box { value = a }, bind(@_, @_, m, f) => ${bind} }
            satisfy Lift(Box, Io) { lift(@_, m) => Io/pure(m.value) }
            def run(n: Nat) -> Io(Nat) => let m = boxed(n)!; Io/pure(m);
            def main() -> Io({}) => let n = run(3)!; /std/print(Nat/to_str(n));
            main()
            "#,
            bind
        ))
    };
    let stopped = |bind: &str| {
        compile_with_prelude(
            &Judging::default(),
            &program(bind),
            &RootSource::none(),
            |_| {},
        )
        .err()
    };

    assert!(stopped("f(m.value)").is_none());
    assert!(matches!(stopped("?"), Some(CompileError::Incomplete(_))));
    let refused = stopped("3")
        .map(String::from)
        .expect("the witness is refused");
    assert_eq!(refused.matches("type mismatch").count(), 1, "{refused}");
}

// A goal's type may be a sort only where it is met: `F(b)` is stuck where the goal is written, and `Type` where `g` is applied to `true`.
#[test]
fn a_goal_whose_type_is_a_sort_only_where_it_is_met_is_reported() {
    let source = r#"
        use /std/{Bool, Nat}
        def F(b: Bool) -> Type => match b | true => Type | false => Nat end;
        def at(n: Nat) -> Nat =>
            let g(b: Bool) -> F(b) => ?;
            let keep(@x: g(true), m: Nat) -> Nat => m;
            keep(n);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(
        error.contains("`F(b)` expected"),
        "unexpected error: {error}"
    );
}

/// What stops the program of `items`.
fn stopped(items: &str) -> CompileError {
    let program = entrypoint_of(&fill!(
        "use /std/{Nat}\n${items}\n/std/print(\"x\")\n",
        items
    ));
    let Err(error) =
        compile_with_prelude(&Judging::default(), &program, &RootSource::none(), |_| {})
    else {
        panic!("the program is stopped");
    };

    error
}

/// A refusal of two terms that differ says so where one stops at a definition holding a goal, which may make them equal once it is filled; and says nothing of one neither side stops at, nor of the definition once its goal is filled.
#[test]
fn a_mismatch_that_stops_at_a_definition_holding_a_goal_names_it() {
    let told = |hole: &str, pair: &str| {
        String::from(stopped(&fill!(
            "def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => ${hole} end;\ndef _p: /std/Eq()(${pair}) = /std/Eq/refl();",
            hole,
            pair
        )))
    };
    let line = "`f` holds a goal, and nothing unfolds it until that is filled";

    let held = told("?", "f(0), 0");
    assert!(held.contains(line), "{held}");
    for (hole, pair) in [("?", "2, 0"), ("k", "f(0), 1")] {
        let told = told(hole, pair);
        assert!(told.contains("type mismatch"), "{told}");
        assert!(!told.contains("holds a goal"), "{told}");
    }
}

/// What the goals of a program are told: a report each, with nothing else told of the program.
fn told_in(program: &str) -> Vec<String> {
    let entrypoint = entrypoint_of(program);

    match compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    ) {
        Err(CompileError::Incomplete(reports)) => reports.iter().map(Report::render).collect(),
        other => panic!("{program}: its goals alone are told, got {:?}", other.err()),
    }
}

/// [`told_in`] of the declarations `items`, over `use /std/{Nat, Eq}`.
fn told_of(items: &str) -> Vec<String> {
    told_in(&fill!(
        "use /std/{Nat, Eq}\n${items}\n/std/print(\"x\")\n",
        items
    ))
}

/// A goal is told wherever it is written, one in an arm the compiler drops as any other. A match on a term an arm around it is on is one arm of its own, and the goal of another is told with its scope and what fits it: over a number and over a call, in a declaration and in a program's last line. The control is the same goal in an arm that is kept.
#[test]
fn a_goal_in_an_arm_the_compiler_drops_is_told_as_any_other() {
    let nested = |outer: &str, inner: &str| {
        fill!(
            "f(g: (Nat) -> Nat, n: Nat) -> Nat => match ${outer} | 0 => 0 | k + 1 => match ${inner} | 0 => ? | m + 1 => m end end;",
            outer,
            inner
        )
    };
    let last = |f: &str| {
        fill!(
            "use /std/{Nat, print}\nmatch true | true => let ${f} print(Nat/to_str(f((n) => n, 3))) | false => print(\"\") end\n",
            f
        )
    };

    for (outer, inner) in [("n", "k"), ("n", "n"), ("g(n)", "g(n)")] {
        let f = nested(outer, inner);
        for told in [told_of(&format!("def {f}")), told_in(&last(&f))] {
            assert_eq!(told.len(), 1, "{f}: {told:?}");
            assert!(
                ["`Nat` expected", "k : Nat", "? \u{2248} "]
                    .iter()
                    .all(|said| told[0].contains(said)),
                "{f}: {told:?}"
            );
        }
    }
}

/// A type is asked for its goals before anything closes it, so each goal is told whatever a pass that closes one would make of it: one that speaks of the type it stands in, one in the indices of a later member, which names every binder in scope, each goal of a record or a concept, not the first alone, and one that stands for a superclass.
#[test]
fn a_type_is_asked_for_its_goals_before_it_closes() {
    let offered = |report: &str, fit: &str| report.contains(&format!("? \u{2248} {fit}"));

    let own = told_of("induct Twin: Type | leaf() | node(left: Twin, same: Eq()(left, ?)) end");
    assert_eq!(own.len(), 1, "{own:?}");
    assert!(own[0].contains("`Twin` expected"), "{own:?}");
    assert!(offered(&own[0], "left"), "{own:?}");

    for later in [
        "induct A: Type | a(n: Nat, b: B(n)) end\ninduct B: (n: ?) -> Type | b(x: A): (0) end",
        "induct A: Type | a(n: Nat, b: B(n, 0)) end\ninduct B: (n: Nat, m: ?) -> Type | b(x: A): (0, 0) end",
    ] {
        let told = told_of(later);
        assert_eq!(told.len(), 1, "{later}: {told:?}");
    }

    let superclass = told_of("concept C(A: Type): Type { use ?, op(A) -> A }");
    assert_eq!(superclass.len(), 1, "{superclass:?}");
    assert!(
        superclass[0].contains("A : Type") && !superclass[0].contains("as a superclass"),
        "{superclass:?}"
    );

    for each in [
        "induct Twice: Type | twice(n: Nat, p: Eq()(n, ?), q: Eq()(?, n)) end",
        "struct Twice: Type { n: Nat, p: Eq()(n, ?), q: Eq()(?, n) }",
        "concept Twice(A: Type): Type { n: Nat, p: Eq()(n, ?), q: Eq()(?, n) }",
    ] {
        let told = told_of(each);
        assert_eq!(told.len(), 2, "{each}: {told:?}");
        for report in &told {
            assert!(report.contains("`Nat` expected"), "{each}: {report}");
            assert!(offered(report, "n"), "{each}: {report}");
        }
    }
}

/// A recursion and a witness are asked for their goals before what they recorded is restated, so a report reads both the goal's type and its scope in one set of names: a fact in scope answers a goal that speaks of the function it stands in, and nothing is spelled as the compiler holds it.
#[test]
fn a_recursion_and_a_witness_are_asked_for_their_goals_before_they_close() {
    let own = told_of(
        "def f(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => let back(e: Eq()(f(p), 0)) -> Eq()(0, f(p)) => Eq/sym(?); f(p) end;",
    );
    assert_eq!(own.len(), 1, "{own:?}");
    assert!(
        own[0].contains("it follows from the facts in scope") && own[0].contains("? \u{2248} e"),
        "{own:?}"
    );
    assert!(!own[0].contains("/f("), "{own:?}");

    let witness = told_of(
        "concept Same(A: Type): Type { same(A, A) -> /std/Bool, }\ninduct Tree: Type | leaf() | node(left: Tree) end\nsatisfy Same(Tree) { same(a, b) => match a | leaf() => true | node(l) => let _e: Eq()(Same/same(l, l), ?) = Eq/refl(); true end, }",
    );
    assert_eq!(witness.len(), 1, "{witness:?}");
    assert!(
        witness[0].contains("`Same/same(l, l)` inferred")
            && !witness[0].contains("in the compiler's form"),
        "{witness:?}"
    );
}

/// A definition that holds a goal is read by its type alone, which names the members of its recursion by their declarations: here the type of `odd` holds the element type its signature left out, which the body of `even` solves to a type that names `even`. A reader that states another is told so, and one that states this is told nothing.
#[test]
fn a_held_member_is_declared_at_a_type_that_names_its_recursion_from_outside() {
    let items = |read: &str| {
        fill!(
            "def even(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => let none: /std/List(Eq()(even(0), 0)) = []; let same: Eq()(none, none) = Eq/refl(); odd(k, same) end;\ndef odd(n: Nat, _e: Eq()([], [])) -> Nat => match n | 0 => ? | k + 1 => even(k) end;\ndef _r(e: Eq(@/std/List(Eq()(even(${read}), 0)))([], [])) -> Nat => odd(1, e);",
            read
        )
    };

    assert_eq!(told_of(&items("0")).len(), 1);

    let other = compile(&fill!(
        "use /std/{Nat, Eq}\n${items}\n/std/print(\"x\")\n",
        items = items("1")
    ))
    .unwrap_err();
    assert!(other.contains("`1` and `0` differ"), "{other}");
}

/// What closing a type would refuse of it is told once its goals are filled: a member indexed by its own recursion is refused where the item holds no goal, and its goal alone is told where it holds one.
#[test]
fn what_a_type_breaks_as_it_closes_is_told_once_its_goals_are_filled() {
    let items = |proof: &str| {
        fill!(
            "induct A: Type | a() | two(x: A, p: Eq()(0, ${proof}), b: B(x)) end\ninduct B: (x: A) -> Type | b(y: A): (y) end",
            proof
        )
    };

    let told = told_of(&items("?"));
    assert_eq!(told.len(), 1, "{told:?}");
    assert!(told[0].contains("`Nat` expected"), "{told:?}");

    let filled = compile(&fill!(
        "use /std/{Nat, Eq}\n${items}\n/std/print(\"x\")\n",
        items = items("0")
    ))
    .unwrap_err();
    assert!(
        filled.contains("`B` is indexed by `A`, which needs it in turn"),
        "{filled}"
    );
}
