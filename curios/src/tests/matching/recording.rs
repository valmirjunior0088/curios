//! Which guards an arm records an equation under: only a spelling that mentions a local, the same rule in both checkers, so a dead arm under a closed guard is refused where it is written rather than accepted and then refused by the certifier.

use {
    crate::test_support::*,
    curios_common::{DEFECT_LINE, fill},
};

/// The refusal a proof resting on a guard that records nothing gets: the proof's own mismatch, and the note that the arm is never taken.
fn assert_refused_in_a_dead_arm(source: &str) {
    let error = error(source);
    assert!(
        error.contains("type mismatch")
            && error.contains("this arm is never taken\n│  its guard")
            && error.contains("is always `false`")
            && !error.contains("certifier refusal"),
        "expected the elaborator to refuse the dead arm, got: {error}"
    );
}

/// A bound nothing discharges under a guard that is always another case is reported once its arm has closed, and still says the arm is never taken: the guard is asked where the bound is given up, and the reason kept for the report.
#[test]
fn a_bound_given_up_in_a_dead_arm_says_the_arm_is_never_taken() {
    let error = error(
        r#"
        use /std/{Nat, Bool, print}
        use /std/Bool/{Holds}

        def flag: Bool = false;
        def needs(n: Nat, @_: Holds(flag)) -> Nat => n;
        def dead(n: Nat) -> Nat => match flag | true => needs(n) | false => 0 end;

        print(Nat/to_str(dead(1)))
        "#,
    );
    assert!(
        error.contains("undischarged bound\n│  the bound of `needs` was not discharged")
            && error.contains("this arm is never taken\n│  its guard `flag` is always `false`"),
        "expected the bound's report to say the arm is dead, got: {error}"
    );
}

/// A guard that is long to compute is no part of what a report under it costs: whether the arm is ever taken is asked on an allowance of its own, so the report names what is wrong and not a spent budget, says that it ran out, and the declaration goes on with the budget it had. The control asks no bound under the same guard.
#[test]
fn a_bound_given_up_under_a_guard_long_to_compute_is_told_as_the_bound() {
    let under = |divided: &str| {
        fill!(
            r#"
        use /std/{Nat, print}

        def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
        def asked(n: Nat) -> Nat =>
            match slow(20000000)
            | 0 => let q = ${divided}; q + 1
            | _ + 1 => 0
            end;

        print(Nat/to_str(asked(1)))
        "#,
            divided
        )
    };

    assert_eq!(typecheck(&under("n + 3")), Ok(()));
    let error = error(&under("10 / n"));
    assert!(
        error.contains("undischarged bound")
            && error.contains("this report ran out of its budget, and may leave something out")
            && !error.contains("budget spent"),
        "expected the report to be of the division, got: {error}"
    );
}

/// An arm no value takes is said to be one where its guard is computed within what a report may ask, and where it is not the report says that it ran out and nothing of the arm: a bound given up in the arm and an error raised in it alike, once each.
#[test]
fn a_report_that_does_not_reach_the_guard_of_its_arm_says_it_ran_out() {
    let report = |rounds: &str, wrong: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, Bool, print}
            use /std/Bool/{True, Holds}

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def flag: Bool = false;
            def needs(n: Nat, @_: Holds(flag)) -> Nat => n;
            def asked(n: Nat) -> Nat =>
                match slow(${rounds})
                | 0 => 0
                | _ + 1 => ${wrong}
                end;

            print(Nat/to_str(asked(1)))
            "#,
            rounds,
            wrong
        ))
    };

    for wrong in ["needs(n)", "let _p: Holds(1 < 0) = True/qed(); 0"] {
        let reached = report("3", wrong);
        assert!(
            reached.contains("this arm is never taken") && !reached.contains("ran out"),
            "{wrong}: {reached}"
        );

        let unreached = report("20000000", wrong);
        let said = unreached.matches("this report ran out of its budget");
        assert!(
            said.count() == 1
                && !unreached.contains("never taken")
                && !unreached.contains("budget spent"),
            "{wrong}: {unreached}"
        );
    }
}

/// The program of `dead`, whose parameters are `binders` and whose body is `body`, over functions that ignore what they are handed, a family indexed by a natural, and a bound nothing but a contradiction proves.
fn dead(binders: &str, body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, List, Option, print}
        use /std/Bool/{True, Holds}

        def three(_k: Nat) -> Nat => 3;
        def six(k: Nat) -> Nat => three(k) + three(k);
        def nought(_k: Nat) -> Nat => 0;
        def one_of(_k: Nat) -> List(Nat) => [1];
        def none_of(_k: Nat) -> List(Nat) => [];
        def off(_k: Nat) -> Bool => false;
        def pick(_k: Nat) -> Option(Nat) => Option/some(1);

        induct Tag: (Nat) -> Type
        | zero(): (0)
        | other(n: Nat): (n + 1)
        end

        def flag: Bool = false;
        def unproved(n: Nat, @_: Holds(flag)) -> Nat => n;
        def nine(n: Nat, @_: Holds(n == 9)) -> Nat => n;

        def dead(${binders}) -> Nat => ${body};

        print("unreachable")
        "#,
        binders,
        body
    )
}

/// The report of [`dead`].
fn told(binders: &str, body: &str) -> String {
    error(&dead(binders, body))
}

/// A body wrong in itself, so that what its report says of the arm rests on no guard.
const WRONG: &str = "let _p: Holds(1 < 0) = True/qed(); 0";

/// An error in an arm whose own guard is always another case says so, whatever the match is on: the guard is asked outside the arm, whose own equation would answer it with the arm's case. A bound there is proved by the contradiction, of two numbers, two truth values or two constructors.
#[test]
fn an_error_in_an_arm_its_own_guard_rules_out_says_so() {
    for (guard, arms) in [
        ("three(n)", "| 0 => ${body} | _ + 1 => 1"),
        ("nought(n)", "| 0 => 1 | _ + 1 => ${body}"),
        ("off(n)", "| true => ${body} | false => 1"),
        ("one_of(n)", "| [] => ${body} | [_, .._] => 1"),
        ("none_of(n)", "| [] => 1 | [_, .._] => ${body}"),
        ("pick(n)", "| none() => ${body} | some(_) => 1"),
    ] {
        let under = |body: &str| format!("match {guard} {} end", fill!(arms, body));
        let report = told("n: Nat", &under(WRONG));

        assert!(
            report.contains("type mismatch")
                && report.contains(&format!(
                    "this arm is never taken\n│  its guard `{guard}` is always"
                )),
            "expected the report to say the arm of `{guard}` is dead, got: {report}"
        );
        assert_eq!(
            typecheck(&dead("n: Nat", &under("unproved(n)"))),
            Ok(()),
            "{guard}"
        );
    }
}

/// A guard that computes through what a match inside its arm takes apart is told as any other is: the arm is asked as it stands once it has closed. A bound in it is proved by the contradiction.
#[test]
fn an_arm_whose_guard_computes_through_a_match_inside_it_says_so() {
    let under = |body: &str| {
        fill!(
            "match six(n) | 0 => match three(n) | 0 => 0 | _ + 1 => ${body} end | _ + 1 => 1 end",
            body
        )
    };

    let report = told("n: Nat", &under(WRONG));
    assert!(
        report.contains("type mismatch")
            && report.contains("this arm is never taken\n│  its guard `six(n)` is always `6`"),
        "expected the report to say the arm of `six(n)` is dead, got: {report}"
    );
    assert_eq!(typecheck(&dead("n: Nat", &under("unproved(n)"))), Ok(()));
}

/// An error in an arm that contradicts the guard around it says so, and that the arm may be left out, whatever the arm is of: the guard is asked in the arm, where what the arm solved is in force, a constructor's index as much as a scrutinee's case. A bound given up in the arm is told the same, and is proved where the index of the value matched says that the guard fails.
#[test]
fn an_error_in_an_arm_that_contradicts_the_guard_around_it_says_so() {
    for (matched, proved) in [
        ("match n | 0 => ${body} | _ + 1 => 1 end", false),
        ("match t | zero() => ${body} | other(_) => 1 end", true),
        ("match mk(n) | zero() => ${body} | other(_) => 1 end", true),
    ] {
        for (body, refusal) in [(WRONG, "type mismatch"), ("nine(1)", "undischarged bound")] {
            let binders = "n: Nat, t: Tag(n), mk: (k: Nat) -> Tag(k)";
            let matched = fill!(matched, body);
            let under = format!("match 0 < n | true => {matched} | false => 2 end");
            if proved && body != WRONG {
                assert_eq!(typecheck(&dead(binders, &under)), Ok(()), "`{under}`");
                continue;
            }
            let report = told(binders, &under);

            assert!(
                report.contains(refusal)
                    && report.contains(
                        "this arm is never taken\n│  in it the guard `0 < n` is always `false`\n│  the arm may be left out"
                    ),
                "expected the report to say the arm is dead, got: {report}"
            );
        }
    }
}

/// A bound in an arm whose guards contradict each other is proved, though no case of the arm's rules it out, by what a guard around the arm computes to. Where the match around the arm is on the same guard, nothing in the arm says its second answer, and the bound is given up: its report names the arm's own guard and says nothing of a proof. The control's guards agree, and the bound in it is refused as one in an arm a value takes.
#[test]
fn a_bound_under_guards_that_contradict_each_other_is_proved() {
    let program = |body: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool, print}

        def both(n: Nat, m: Nat) -> Bool => (0 < n) && (0 < m);
        def f(n: Nat, m: Nat) -> Nat => ${body};

        print(Nat/to_str(f(1, 1)))
        "#,
            body
        )
    };

    assert_eq!(
        typecheck(&program(
            "match both(n, m) | false => 0 | true => match 0 < n | true => 0 | false => 10 / m end end",
        )),
        Ok(())
    );

    let twice = error(&program(
        "match 1 < n | true => 0 | false => match 1 < n | true => 10 / n | false => 0 end end",
    ));
    assert!(
        twice.contains("undischarged bound")
            && twice.contains("this arm is never taken\n│  its guard `1 < n` is always `false`")
            && twice.contains("the arm may be left out")
            && !twice.contains("a proof was found")
            && !twice.contains(DEFECT_LINE),
        "expected the report to say the arm is dead and no more, got: {twice}"
    );

    let control = error(&program(
        "match both(n, m) | false => 0 | true => match 0 < n | true => 10 / (m - 1) | false => 0 end end",
    ));
    assert!(
        control.contains("undischarged bound") && !control.contains("this arm is never taken"),
        "expected the report of a bound in an arm a value takes, got: {control}"
    );
}

/// An arm inside a dead one is not told a second time what only the arm around it contradicts.
#[test]
fn an_arm_inside_a_dead_one_says_it_once() {
    let body = format!(
        "match n < 3 | true => match n | 5 => match b | true => {WRONG} | false => 1 end | _ => 1 end | false => 2 end"
    );
    let report = told("n: Nat, b: Bool", &body);

    assert_eq!(
        report.matches("this arm is never taken").count(),
        1,
        "{report}"
    );
}

/// A dispatch whose method ignores its locals resolves to a spelling that mentions none, `Nat/lt(3, 2)`, the equality of a type with no value, where answering `false` at every pair is the law. The written guard `x == y` is recorded; the resolved one is not, in either checker, so a proof about it is refused in the arm.
#[test]
fn a_dispatch_that_resolves_to_a_closed_comparison_records_nothing() {
    assert_refused_in_a_dead_arm(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}
        use /std/ops/{Eql}

        induct U: pub Type
        end

        satisfy Eql(U) {
            eql(a, b) => Nat/lt(3, 2),
        }

        def dead(x: U, y: U) -> Nat =>
            match x == y
            | true =>
                let _p: Holds(Nat/lt(3, 2)) = True/qed();
                0
            | false => 1
            end;

        print("unreachable")
        "#,
    );
}

#[test]
fn a_guard_over_a_top_level_name_records_nothing() {
    assert_refused_in_a_dead_arm(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        def flag: Bool = false;

        def dead(n: Nat) -> Nat =>
            match flag
            | true =>
                let _p: Holds(flag) = True/qed();
                n
            | false => 0
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
}

#[test]
fn a_guard_over_a_global_projection_records_nothing() {
    assert_refused_in_a_dead_arm(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        def pair: {Bool, Nat} = (false, 0);

        def dead(n: Nat) -> Nat =>
            match pair.0
            | true =>
                let _p: Holds(pair.0) = True/qed();
                n
            | false => 0
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
}

/// The certifier reads a local definition by value, so the guard it meets is the closed term the definition names; the elaborator judges the guard in that spelling too.
#[test]
fn a_guard_over_a_local_definition_of_a_closed_term_records_nothing() {
    assert_refused_in_a_dead_arm(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}

        def dead(n: Nat) -> Nat =>
            let c = Nat/lt(3, 2);
            match c
            | true =>
                let _p: Holds(c) = True/qed();
                n
            | false => 0
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
}

/// The control: the same proof under a guard over a parameter is the arm's own equation, recorded in both checkers.
#[test]
fn a_guard_over_a_parameter_records_its_equation() {
    let output = run(r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        def live(b: Bool, n: Nat) -> Nat =>
            match b
            | true =>
                let _p: Holds(b) = True/qed();
                n
            | false => 0
            end;

        print(Nat/to_str(live(true, 7)))
        "#);

    assert_eq!(output, b"7");
}

/// The refusal a proof resting on a guard gets in an arm, inside that guard's, whose case contradicts it: the proof's own mismatch, and the note that the arm is never taken.
fn assert_refused_under_a_contradicted_guard(source: &str) {
    let error = error(source);
    assert!(
        error.contains("type mismatch")
            && error.contains("this arm is never taken\n│  in it the guard")
            && !error.contains("certifier refusal"),
        "expected the elaborator to refuse the dead arm, got: {error}"
    );
}

/// A second match on a variable the guard names, at a value the guard excludes. The certifier checks that arm with the variable substituted, so the guard is a closed comparison there and no equation is recorded for it; the elaborator, which keeps the variable spelled, withholds its own in that arm, and the proof is refused where it is written.
#[test]
fn a_guard_an_inner_case_contradicts_answers_nothing_in_that_arm() {
    assert_refused_under_a_contradicted_guard(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}

        def dead(n: Nat) -> Nat =>
            match n < 3
            | true =>
                match n
                | 5 =>
                    let _p: Holds(n < 3) = True/qed();
                    0
                | _ => 1
                end
            | false => 2
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
}

#[test]
fn a_guard_an_inner_boolean_case_contradicts_answers_nothing_in_that_arm() {
    assert_refused_under_a_contradicted_guard(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        def dead(flag: Bool) -> Nat =>
            match Bool/not(flag)
            | true =>
                match flag
                | true =>
                    let _p: Holds(Bool/not(flag)) = True/qed();
                    0
                | false => 1
                end
            | false => 2
            end;

        print(Nat/to_str(dead(false)))
        "#,
    );
}

/// The guard is over a call, and it is the call's value at the inner case that contradicts it.
#[test]
fn a_guard_over_a_call_an_inner_case_contradicts_answers_nothing_in_that_arm() {
    assert_refused_under_a_contradicted_guard(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}

        def bound(n: Nat) -> Nat => match n | 0 => 7 | _ => 0 end;

        def dead(n: Nat) -> Nat =>
            match bound(n) < 5
            | true =>
                match n
                | 0 =>
                    let _p: Holds(bound(n) < 5) = True/qed();
                    0
                | _ => 1
                end
            | false => 2
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
}

/// The two matches nested the other way: the guard is written inside the arm that fixes its variable, so it is a closed comparison where it is written, records nothing, and is the arm's own dead guard.
#[test]
fn a_guard_under_the_case_that_contradicts_it_records_nothing() {
    assert_refused_in_a_dead_arm(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}

        def dead(n: Nat) -> Nat =>
            match n
            | 5 =>
                match n < 3
                | true =>
                    let _p: Holds(n < 3) = True/qed();
                    0
                | false => 1
                end
            | _ => 2
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
}

/// A second match on a variable an arm around it already fixed: the certifier matches on the value the variable was substituted by, a literal, so the inner arm at another literal refines nothing and is dead. The elaborator judges the scrutinee in that spelling too, and leaves the variable at the value the outer arm gave it.
#[test]
fn a_second_match_on_a_variable_an_arm_fixed_refines_nothing() {
    let error = error(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}

        def dead(n: Nat) -> Nat =>
            match n
            | 5 =>
                match n
                | 7 =>
                    let _p: Holds(n == 7) = True/qed();
                    0
                | _ => 1
                end
            | _ => 2
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
    assert!(
        error.contains("type mismatch")
            && error.contains("this arm is never taken\n│  its guard `n` is always `5`")
            && !error.contains("certifier refusal"),
        "expected the elaborator to refuse the dead arm, got: {error}"
    );
}

/// The bound procedure reads no fact from a guard the arm contradicts, so it reports the bound as one that does not follow, never a proof of its own that did not check.
#[test]
fn a_contradiction_claimed_in_a_dead_arm_is_refused_as_one_that_does_not_follow() {
    let error = error(
        r#"
        use /std/{Nat, print, prove}
        use /std/Bool/{False}

        def dead(n: Nat) -> Nat =>
            match n < 3
            | true =>
                match n
                | 5 => match prove(@False) end
                | _ => 1
                end
            | false => 2
            end;

        print(Nat/to_str(dead(1)))
        "#,
    );
    assert!(
        error.contains("undischarged bound")
            && !error.contains(DEFECT_LINE)
            && !error.contains("certifier refusal"),
        "expected the bound to be refused as not following, got: {error}"
    );
}

/// The control: where the inner case agrees with the guard, the guard's fact holds there by reduction, the closed comparison computing to the case its arm assumed.
#[test]
fn a_guard_an_inner_case_agrees_with_holds_there_by_reduction() {
    let output = run(r#"
        use /std/{Nat, print}
        use /std/Bool/{True, Holds}

        def bound(n: Nat) -> Nat => match n | 0 => 1 | _ => 9 end;

        def live(n: Nat) -> Nat =>
            match bound(n) < 5
            | true =>
                match n
                | 0 =>
                    let _p: Holds(bound(n) < 5) = True/qed();
                    7
                | _ => 1
                end
            | false => 2
            end;

        print(Nat/to_str(live(0)))
        "#);

    assert_eq!(output, b"7");
}

/// A guard that is always another case by what the guard around it says is told so whether or not its arm solves a variable: an arm that solves one restates every equation around it in its own frame, and the guard is asked outside that frame.
#[test]
fn a_guard_ruled_out_by_the_guard_around_it_says_so_where_its_arm_solves_a_variable() {
    for (matched, guard) in [
        ("let x = picked(n); match x", "x"),
        ("match picked(n)", "picked(n)"),
    ] {
        let program = |body: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, print}
                use /std/Bool/{True, Holds}

                def flag: Bool = false;
                def unproved(n: Nat, @_: Holds(flag)) -> Nat => n;
                def small(n: Nat) -> Bool => n < 5;
                def picked(n: Nat) -> Nat => match small(n) | true => 3 | false => 0 end;

                def dead(n: Nat) -> Nat =>
                    match small(n)
                    | true => ${matched} | 0 => ${body} | _ + 1 => 1 end
                    | false => 0
                    end;

                print("unreachable")
                "#,
                matched,
                body
            )
        };

        let report = error(&program(WRONG));
        assert!(
            report.contains("type mismatch")
                && report.contains(&format!(
                    "this arm is never taken\n│  its guard `{guard}` is always `3`"
                )),
            "expected the report to say the arm of `{guard}` is dead, got: {report}"
        );
        assert_eq!(typecheck(&program("unproved(n)")), Ok(()), "{matched}");
    }
}

/// A scrutinee written as a value is no guard: the note tells the value once, beside the case the arm asks for, whether the scrutinee is the dead arm's own or that of an arm around it. The controls, a comparison and a local that names a value, are guards that are always one of their cases.
#[test]
fn a_dead_arm_over_a_value_tells_the_value_and_the_case_it_never_is() {
    for (body, note) in [
        (
            r#"match Option/some(1) | none() => "no" | some(x) => x end"#,
            "its scrutinee is `Option/some(1)`, never `Option/none()`\n│  the arm may be left out",
        ),
        (
            r#"match Option/some(n) | none() => match n | 0 => "no" | _ => 0 end | some(x) => x end"#,
            "its scrutinee is `Option/some(n)`, never `Option/none()`\n│  the arm may be left out",
        ),
        (
            r#"match [n, ..xs] | [] => "no" | [x, .._] => x end"#,
            "its scrutinee is `[n, ..xs]`, never `[]`\n│  the arm may be left out",
        ),
        (
            r#"match [n + n] | [] => match n | 0 => "no" | _ => 0 end | [x, .._] => x end"#,
            "in it the scrutinee `[0]` is never `[]`",
        ),
        (
            r#"match 2 <= 1 | true => "no" | false => n end"#,
            "its guard `2 <= 1` is always `false`\n│  the arm may be left out",
        ),
        (
            r#"let x = 3; match x | 0 => "no" | _ => n end"#,
            "its guard `x` is always `3`\n│  the arm may be left out",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, List, Option, print}
            def dead(n: Nat, xs: List(Nat)) -> Nat => ${body};
            print(Nat/to_str(dead(1, [])))
            "#,
            body
        ));
        assert!(
            report.contains("this arm is never taken") && report.contains(note),
            "{body}:\n{report}"
        );
    }
}

/// An arm of a second match on a variable, at another case than the variable stands for, is told as never taken where the value is a number past a name or a list ahead of one, which no reduction tells from the arm's case. A bound given up in it is told the same, and so is a match on a proof that the case would have refuted.
#[test]
fn an_arm_at_another_case_than_a_solved_variables_value_says_so() {
    for (binders, arms, said) in [
        (
            "n: Nat",
            "match n | 0 => 0 | k + 1 => match n | 0 => ${body} | _ + 1 => k end end",
            "its guard `n` is always `k + 1`",
        ),
        (
            "xs: List(Nat)",
            "match xs | [] => 0 | [h, ..t] => match xs | [] => ${body} | [_, .._] => h + List/length(t) end end",
            "its guard `xs` is always `[h, ..t]`",
        ),
    ] {
        for (body, refusal) in [
            (WRONG, "type mismatch"),
            ("unproved(0)", "undischarged bound"),
        ] {
            let report = told(binders, &fill!(arms, body));

            assert!(
                report.contains(refusal)
                    && report.contains(&format!(
                        "this arm is never taken\n│  {said}\n│  the arm may be left out"
                    )),
                "{report}"
            );
        }
    }

    let report = told(
        "n: Nat",
        "match n | 0 => 0 | k + 1 => let kept(p: Holds(0 < n)) -> Nat => match n | 0 => match p end | _ + 1 => k end; kept(True/qed()) end",
    );
    assert!(
        report.contains("missing arm")
            && report.contains(
                "this arm is never taken\n│  its guard `n` is always `k + 1`\n│  the arm may be left out"
            ),
        "{report}"
    );
}

/// A guard that names a type parameter names a local in every arm, and an arm it rules out is told as any other: never taken, with the guard as it is written, and free to be left out.
#[test]
fn a_guard_over_a_type_parameter_says_the_arm_it_rules_out_is_never_taken() {
    let report = error(
        r#"
        use /std/{Nat, List, Eq}
        def rest(@A: Type, xs: List(A)) -> Nat =>
            match 0 < List/length(xs)
            | false => 0
            | true => match xs | [] => let _: Eq()(1, 2) = Eq/refl(); 1 | [_, ..t] => List/length(t) end
            end;
        /std/print("ok")
        "#,
    );
    assert!(
        report.contains(
            "this arm is never taken\n│  in it the guard `0 < List/length(xs)` is always `false`\n│  the arm may be left out"
        ),
        "{report}"
    );
}

/// An index that reads a field off a literal is shown as what stands there: `p` opened over its fields by a match on `e`, and a `let` of a pair. By value the two are `(q.0, p.1).0` and `(0, 7).0`, which nobody wrote.
#[test]
fn a_field_read_off_a_literal_is_shown_as_what_stands_there() {
    for (declared, read) in [
        (
            r#"
            def dead(p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()(p.0, q.0), g: Eq()(p.0, 3)) -> Nat =>
                match e
                | refl() =>
                    match q.0
                    | 0 => let refl() = g; let _: Eq()(1, 2) = Eq/refl(); 1
                    | _ + 1 => 2
                    end
                end;
            "#,
            "q.0",
        ),
        (
            r#"
            def dead(q: Nat, k: (z: Nat) -> Eq()(z, 3)) -> Nat =>
                let r = (q, 7);
                let g = k(r.0);
                match q
                | 0 => let refl() = g; let _: Eq()(1, 2) = Eq/refl(); 1
                | _ + 1 => 2
                end;
            "#,
            "0",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Eq}
            ${declared}
            /std/print("ok")
            "#,
            declared
        ));
        assert!(
            report.contains(&format!(
                "this arm is never taken\n│  its case has type `Eq(@Nat)(?⁰, ?⁰)` and its scrutinee has type `Eq(@Nat)({read}, 3)`"
            )),
            "{report}"
        );
    }
}

/// An arm that contradicts a case recorded at another term than its guard still names the guard as it was written. In the second the inner match recorded nothing, `p.0` being `0` there already, so no guard says it: the equation matched in it does, by its two sides, as it does where the two are variables.
#[test]
fn a_contradicted_guard_recorded_at_another_term_is_named_as_written() {
    for (equated, body, told) in [
        (
            "(q.0, p.0)",
            "match p.0 | 0 => ${contradicted} | _ + 1 => 2 end",
            "in it the guard `p.0` is always `3`",
        ),
        (
            "(p.0, q.0)",
            "match q.0 | 0 => match p.0 | 0 => ${contradicted} | _ + 1 => 2 end | _ + 1 => 3 end",
            "its case has type",
        ),
    ] {
        let contradicted = "let refl() = g; let _: Eq()(1, 2) = Eq/refl(); 1";
        let body = fill!(body, contradicted);
        let report = error(&fill!(
            r#"
            use /std/{Nat, Eq}
            def dead(p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()${equated}, g: Eq()((3, 0), p)) -> Nat =>
                let refl() = e;
                ${body};
            /std/print("ok")
            "#,
            equated,
            body
        ));
        assert!(
            report.contains(&format!("this arm is never taken\n│  {told}")),
            "{report}"
        );
    }
}
