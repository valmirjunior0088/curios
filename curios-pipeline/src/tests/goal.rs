//! What a goal reports — its solution, its pin, its scope and its batch. The candidates suggested to fill one are `suggestion`'s.

use {super::test_support::*, crate::*, curios_common::fill, curios_module::RootSource};

#[test]
fn a_goal_batch_classifies_as_incomplete_and_a_hard_error_as_failure() {
    // The typed split the CLI's exit codes rest on: a written-goal batch is incomplete development state, a type mismatch a hard failure.
    let goals = entrypoint_of("let m : /std/Nat = ?; /std/Io/pure(())");
    assert!(matches!(
        compile_with_prelude(&Judging::default(), &goals, &RootSource::none(), |_| {}),
        Err(CompileError::Incomplete(_))
    ));

    let mismatch = entrypoint_of("let bad : /std/Nat = true; /std/Io/pure(())");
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
            "use /std/{Nat}\n\npub let mid(n: Nat) -> Nat => Nat/max(n, 3);\n\npub let area(a: Nat, b: Nat) -> Nat => ${body};\n",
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
    assert_eq!(kept, report("pub let other: {} = ();\n"));
}

#[test]
fn solved_goal_reports_its_solution() {
    // `id ? 5`: the type argument `?` is solved to `Nat` from the value `5` (`id ? x`) — but a written goal never compiles: the module still elaborates fully, then zonk reports what it determined.
    let source = r#"
        let id(A : Type, a : A) -> A => a;
        let subject : /std/Nat = id(?, 5);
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
    let error = compile("let u : ? = /std/Bool/True/qed(); /std/Io/pure(())").unwrap_err();

    assert!(error.contains("? : Prop"), "unexpected error: {error}");
    assert!(
        error.contains("` inferred") && error.contains("True"),
        "unexpected error: {error}"
    );
}

/// A prelude signature is reported under the names it was written with: `pow(base: Nat, exp: Nat)` is one type with `shl(a: Nat, b: Nat)`, a row beside it in `/sys/Nat`, and is stored as its own spelling of it.
#[test]
fn a_prelude_signature_is_reported_under_the_names_it_was_written_with() {
    let error = compile("let y : ? = /std/Nat/pow; /std/Io/pure(())").unwrap_err();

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
        let id(A : Type, a : A) -> A => a;
        let subject : /std/Bool = id(?, true);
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
        let m : Nat = ?;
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
        let f(x : Nat) -> Nat => ?;
        let subject : /std/Nat = f(1);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("x : Nat"), "unexpected error: {error}");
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
        let m : Nat = ?;
        let b : Bool = ?;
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
        let m : Nat = ?;
        let subject : /std/Nat = /std/Nat/add(m, ?);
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
        let id(A : Type, a : A) -> A => a;
        let m : Nat = ?;
        let subject : /std/Nat = id(?, 5);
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
        let first(n : Nat) -> Nat => ?;
        let second(n : Nat) -> Nat => ?;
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
        let claim : Eq()((1 + 2) * 3, 9) = ?;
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
        let double(n : Nat) -> Nat => match n | 0 => 0 | p + 1 => double(p) + 2 end;
        let double_correct(n : Nat) -> Eq()(double(n), n * 2) =>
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
    // `zonk` is included in the fast path, so a written goal is still reported — type-checking is fully validated even though lowering is skipped.
    let error = typecheck(
        r#"
        use /std/{Nat}
        let m : Nat = ?;
        /std/Io/pure(())
        "#,
    )
    .unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
}

/// A refusal beside a written goal is the refusal's exit and both reports: the refused item's first, then the goal at its occurrence.
#[test]
fn a_goal_beside_a_refusal_classifies_as_mixed() {
    let mixed = entrypoint_of("let bad : /std/Nat = true; let m : /std/Nat = ?; /std/Io/pure(())");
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
            let e(@S: Type, a: S, b: S) -> Nat => 0;
            let g(@S: Type, m: (S) -> Nat, s: S) -> Nat => m(s);
            let f(b: ?) -> Nat => ${call};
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
        let f(b: ?, o: Nat) -> Nat => match o | 1 => 0 | _ => ? end;
        /std/Io/pure(())
        "#,
    )
    .unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
}
