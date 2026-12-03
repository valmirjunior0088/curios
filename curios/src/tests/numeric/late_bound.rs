//! A bound whose subject, proposition or scope is pinned later, and a case left to no arm whose facts are: discharged or closed once a later argument, the expected type or the goal pins it, held under the guard its slot was born under, and what a failing one reports.

use {crate::test_support::*, curios_common::fill};

/// The names the programs of a bound or a case that waits on its scope use.
const HEADER: &str = "use /std/{Nat, Bool, Eq, Option, Io, prove} use /std/Bool/{Holds}";

// A bound is tried when it is inserted, where an arm's refinements are in scope — but its subject may not be known yet. Here a later argument pins `n`, after `ok` was inserted over an unsolved `n`; the bound is parked and discharged once the subject is known, instead of reported with the subject already substituted into it.
#[test]
fn a_bound_whose_subject_a_later_argument_pins_discharges() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}
        let need(@n: Nat, @_ok: Holds(n < 10), _witness: Eq()(n, 3)) -> Nat => n;
        let g: Nat = need(Eq/refl());
        /std/print(Nat/to_str(g))
        "#),
        b"3"
    );
}

// The expectation pins the subject only at the call's turnaround, after every argument was inserted: the shape of any constructor indexed by a value whose bound is an implicit.
#[test]
fn a_bound_whose_subject_the_expected_type_pins_discharges() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Vec}
        use /std/Bool/{Holds}
        let mk(@n: Nat, @_ok: Holds(n < 10)) -> Vec(Nat, n) => Vec/replicate(n, 0);
        let v: Vec(Nat, 3) = mk();
        /std/print(Nat/to_str(Vec/length(v)))
        "#),
        b"3"
    );
}

// A witness's telescope is instantiated before the goal pins its parameters, so its bounds are tried once the goal has unified with its head.
#[test]
fn a_bound_in_a_witness_telescope_discharges_once_the_goal_pins_it() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, Show}
        use /std/Bool/{Holds}
        struct Small(n: Nat): pub Type { Nat }
        satisfy (@n: Nat, @_ok: Holds(n < 10)) -> Show(Small(n)) { show(_s) => "small" }
        /std/print(Show/show(Small(3) { 0 }))
        "#),
        b"small"
    );
}

// A late subject that makes the bound false is refused, and the refusal says what the bound came to, which the insertion could not: the bound was still waiting then.
#[test]
fn a_late_pinned_bound_that_fails_reports_what_it_reduces_to() {
    let error = typecheck(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}
        let need(@n: Nat, @_ok: Holds(n < 10), _witness: Eq()(n, 30)) -> Nat => n;
        let g: Nat = need(Eq/refl());
        /std/print("unreachable")
        "#,
    )
    .expect_err("30 is not below 10");

    assert!(
        error.contains("nothing discharged `Holds(30 < 10)`, which reduces to `/std/Bool/False`"),
        "unexpected report: {error}"
    );
}

// A bound that is an inductive proposition as written reduces to itself, and the report says it once: the clause that tells a decided bound from the `False` it reduces to has nothing to add where reduction moved nothing.
#[test]
fn a_refused_bound_reduction_does_not_move_is_said_once() {
    let error = typecheck(
        r#"
        use /std/{Nat, prove}
        induct Even: (Nat) -> Prop | zero(): (0) end
        let other(n: Nat, m: Nat, p: Even(m)) -> Even(n) => prove();
        /std/print("unreachable")
        "#,
    )
    .expect_err("nothing proves an arbitrary number even");

    assert!(error.contains("nothing discharged `Even(n)`"), "{error}");
    assert!(!error.contains("which reduces to"), "{error}");
}

// A late fill is a metavariable solution, decided under the refinements its slot was born under: a bound true only under `m < 10` is filled when its subject arrives late inside that arm, as it is when written first — `need(@m, …)`. The control is the same bound with its slot born outside the arm, at a call whose witness is the match: the guard is not one the slot was born under, so the bound is refused.
#[test]
fn a_late_pinned_bound_holds_under_the_guard_its_slot_was_born_under() {
    typecheck(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}
        let need(m: Nat, @n: Nat, @_ok: Holds(n < 10), _witness: Eq()(n, m)) -> Nat => n;
        let f(m: Nat) -> Nat =>
            match m < 10 | true => need(m, Eq/refl()) | false => 0 end;
        /std/print("ok")
        "#,
    )
    .expect("the slot was born in the arm, so the arm's guard fills it");

    let error = typecheck(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}
        let need(m: Nat, @n: Nat, @_ok: Holds(n < 10), _witness: Eq()(n, m)) -> Nat => n;
        let f(m: Nat) -> Nat =>
            need(m, match m < 10 | true => Eq/refl() | false => Eq/refl() end);
        /std/print("unreachable")
        "#,
    )
    .expect_err("a slot born outside the arm does not rest on its guard");

    assert!(
        error.contains("nothing discharged `Holds(m < 10)`"),
        "unexpected report: {error}"
    );
}

// **A bound whose proposition is pinned after its insertion is filled on retry.** `prove`'s `p` has type `P`, an unsolved metavariable when the call inserts it, so it is a bound only because `P`'s own type is `Prop`: the sort is read off the metavariable's type rather than defaulted to `Type`, the bound is parked, and the expectation's `Holds(n <= n + 1)` brings it to truth once `P` is solved. The control is a proposition that reduces to `False`, which the retry refuses as it would a bound known at insertion.
#[test]
fn a_bound_whose_proposition_is_pinned_later_is_filled_on_retry() {
    assert_eq!(
        run(r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        let prove(@P: Prop, @p: P) -> P => p;
        let filled(n : Nat) -> Holds(n <= n + 1) => prove();
        /std/print("ok")
        "#),
        b"ok"
    );

    let error = typecheck(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{Holds}
        let prove(@P: Prop, @p: P) -> P => p;
        let refused(n : Nat) -> Holds(n + 1 <= n) => prove();
        /std/print("unreachable")
        "#,
    )
    .expect_err("a proposition that reduces to False is not filled");

    assert!(
        error.contains("nothing discharged `Holds(n + 1 <= n)`, which reduces to `Bool/False`"),
        "expected the undischarged bound, got: {error}"
    );
}

// **The retry sees the guard its slot was born under.** A fill made on retry is a metavariable solution, so it is decided as re-validation decides one: under `a < b`, a `prove()` whose proposition the annotation pins afterwards is filled on retry, as the same call with its proposition written is at insertion. The control is a `prove()` made before the match and pinned inside its arm: its slot was born outside the arm, so the guard does not fill it.
#[test]
fn a_bound_pinned_later_holds_under_the_guard_its_slot_was_born_under() {
    assert_eq!(
        run(r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        let prove(@P: Prop, @p: P) -> P => p;
        let guarded(a : Nat, b : Nat) -> Nat =>
            match a < b | true => let q: Holds(a < b) = prove(); a | false => b end;
        /std/print("ok")
        "#),
        b"ok"
    );

    let error = typecheck(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        let prove(@P: Prop, @p: P) -> P => p;
        let guarded(a : Nat, b : Nat) -> Nat =>
            let early = prove();
            match a < b | true => let q: Holds(a < b) = early; a | false => b end;
        /std/print("unreachable")
        "#,
    )
    .expect_err("a slot born outside the arm does not rest on its guard");

    assert!(
        error.contains("nothing discharged"),
        "expected the undischarged bound, got: {error}"
    );
}

// --- A bound that waits on its scope. ---

/// The programs that ask for `goal` at `x` where the fact in scope is stated of `n`, with `n` known to be 5 before the proof is asked for and only after it. `scope` is the type of the hypothesis that holds the fact, and none of its kind waits on `n` itself, as a hypothesis at `Holds(x < n)` does, whose lambda is read once `n` is known. Each asks in two ways: by `prove(@goal)`, whose bound is searched as it is inserted, and by `prove()`, whose proposition the annotation gives afterwards, so that its bound is searched on a retry.
fn known_before_and_after(scope: &str, goal: &str) -> Vec<String> {
    let program = |parameters: &str, arguments: &str| {
        fill!(
            r#"
            ${HEADER}
            let known(@n: Nat, x: Nat, ${parameters}) -> Nat => 0;
            let row(x: Nat) -> Nat => known(x, ${arguments});
            Io/pure(())
            "#,
            HEADER,
            parameters,
            arguments,
        )
    };
    let body = fill!("(h: ${scope}) -> Nat", scope);
    let asks = [fill!("prove(@${goal})", goal), "prove()".to_string()];

    asks.iter()
        .flat_map(|ask| {
            let proof = fill!("(h) => let _p: ${goal} = ${ask}; 1", goal, ask);

            [
                program(
                    &fill!("five: Eq()(n, 5), body: ${body}", body),
                    &fill!("Eq/refl(), ${proof}", proof),
                ),
                program(
                    &fill!("body: ${body}, five: Eq()(n, 5)", body),
                    &fill!("${proof}, Eq/refl()", proof),
                ),
            ]
        })
        .collect()
}

/// A bound is proved wherever its scope is known by the end, whether what the scope holds is solved before the proof is asked for or after it: a proof stands however a metavariable is solved, and a refusal does not, so a refused bound is asked again. The fact is a field of a hypothesis, an equation read as two comparisons, one that states the bound, and one stated of a local definition.
///
/// A bound the fact does not give is refused in both orders, for the fact as it comes to stand.
///
/// Mutation-checked: where a refused bound is not parked as it is inserted, `prove(@goal)` is refused if its scope is solved after it, and where one is given up on its first retry, `prove()` is.
#[test]
fn a_bound_is_proved_alike_whenever_its_scope_is_solved() {
    let field = "{at: Nat, ok: Holds(x < n)}";
    for (scope, goal) in [
        (field, "Holds(x < 6)"),
        ("Eq()(x, n)", "Holds(x < 6)"),
        ("{at: Nat, same: Eq()(x, n)}", "Eq()(x, 5)"),
    ] {
        for program in known_before_and_after(scope, goal) {
            typecheck(&program).unwrap_or_else(|error| panic!("{program}\n{error}"));
        }
    }
    for program in known_before_and_after(field, "Holds(x < 4)") {
        let report = typecheck(&program).expect_err("the fact leaves `x = 4`");
        assert!(
            report.contains("nothing discharged `Holds(x < 4)`")
                && report.contains("a proof field, `h.ok`: `x < 5`")
                && report.contains("it fails at `x = 4`"),
            "{report}"
        );
    }

    let defined = |goal: &str, before: &str, after: &str| {
        fill!(
            r#"
            ${HEADER}
            let held(@n: Nat) -> Nat => n;
            let row(x: Nat, given: (m: Nat) -> Holds(x < m)) -> Nat =>
                let m = held();
                ${before}
                let _h: Holds(x < m) = given(m);
                let _p: ${goal} = prove();
                ${after}
                0;
            Io/pure(())
            "#,
            HEADER,
            goal,
            before,
            after,
        )
    };
    let five = "let _five: Eq()(m, 5) = Eq/refl();";
    for (before, after) in [(five, ""), ("", five)] {
        let program = defined("Holds(x < 6)", before, after);
        typecheck(&program).unwrap_or_else(|error| panic!("{program}\n{error}"));

        let report = typecheck(&defined("Holds(x < 4)", before, after))
            .expect_err("the fact leaves `x = 4`");
        assert!(
            report.contains("nothing discharged `Holds(x < 4)`"),
            "{report}"
        );
    }
}

/// A bound refused again on a retry goes on waiting while its scope does: the fact is of two metavariables, each solved by an argument of its own, and gives the bound only once both are.
///
/// Mutation-checked: given up on its first retry, the bound the fact gives is refused.
#[test]
fn a_bound_refused_on_a_retry_waits_on_the_rest_of_its_scope() {
    let program = |goal: &str| {
        fill!(
            r#"
            ${HEADER}
            let known(
                @n: Nat,
                @m: Nat,
                x: Nat,
                body: (h: {at: Nat, ok: Holds(x < n + m)}) -> Nat,
                five: Eq()(n, 5),
                three: Eq()(m, 3),
            ) -> Nat => 0;
            let row(x: Nat) -> Nat =>
                known(x, (h) => let _p: ${goal} = prove(); 1, Eq/refl(), Eq/refl());
            Io/pure(())
            "#,
            HEADER,
            goal,
        )
    };

    let given = program("Holds(x < 8)");
    typecheck(&given).unwrap_or_else(|error| panic!("{given}\n{error}"));

    let report = typecheck(&program("Holds(x < 7)")).expect_err("the fact leaves `x = 7`");
    assert!(
        report.contains("nothing discharged `Holds(x < 7)`")
            && report.contains("a proof field, `h.ok`: `x < 5 + 3`"),
        "{report}"
    );
}

/// A bound over a definition not known to terminate is proved by a fact that states it and by nothing else, so its refusal, which names the definition, waits as any other does: the fact is of two metavariables that the arguments after the bound solve, one at a time. The same refusal is given where the fact comes to be of other values, and where there is none.
///
/// Mutation-checked: with the definition named at once, as the bound is inserted or on a retry, the bound the fact comes to state is refused; with it never named on a retry, the one the fact does not state is reported as an undischarged bound alone.
#[test]
fn a_bound_over_a_loop_is_refused_once_no_fact_can_come_to_state_it() {
    let program = |row: &str| {
        fill!(
            r#"
            ${HEADER}
            let spin(a: Nat, b: Nat) -> Bool => spin(a + 1, b);
            let needs(a: Nat, b: Nat, @ok: Holds(spin(a, b))) -> Nat => a;
            let known(
                @m: Nat,
                @k: Nat,
                a: Nat,
                b: Nat,
                body: (h: {at: Nat, ok: Holds(spin(m, k))}) -> Nat,
                one: Eq()(m, a),
                two: Eq()(k, b),
            ) -> Nat => 0;
            let row(a: Nat, b: Nat) -> Nat => ${row};
            Io/pure(())
            "#,
            HEADER,
            row,
        )
    };

    let stated = program("known(a, b, (h) => needs(a, b), Eq/refl(), Eq/refl())");
    typecheck(&stated).unwrap_or_else(|error| panic!("{stated}\n{error}"));

    for row in [
        "known(b, a, (h) => needs(a, b), Eq/refl(), Eq/refl())",
        "needs(a, b)",
    ] {
        let report = typecheck(&program(row)).expect_err("no fact states the bound");
        assert!(
            report.contains("the bound `ok` of `needs` is a proof position")
                && report.contains("it reaches `spin`, which is not known to terminate"),
            "{report}"
        );
    }
}

/// What a bound states may name a metavariable whose solution holds another, which reduction leaves where it stands beneath a stuck call: `ok` is `Holds(f(o))` with `o` solved to `Option/some(n)` and `n` known only by the argument after it. Refused before that argument is read, it is asked again once it is, and proved by the fact that states it. With no such fact it is refused.
///
/// Mutation-checked: with no solution read through, the bound the fact states is refused.
#[test]
fn a_bound_waits_on_what_its_statements_metavariables_were_solved_to() {
    let program = |fact: &str| {
        fill!(
            r#"
            ${HEADER}
            struct Tag(o: Option(Nat)): Type { mark: Nat }
            let tagged(@n: Nat) -> Tag(Option/some(n)) => Tag { mark = 0 };
            let needs(
                @o: Option(Nat),
                f: (Option(Nat)) -> Bool,
                tag: Tag(o),
                @ok: Holds(f(o)),
                same: Eq()(o, Option/some(5)),
            ) -> Nat => 0;
            let row(f: (Option(Nat)) -> Bool${fact}) -> Nat => needs(f, tagged(), Eq/refl());
            Io/pure(())
            "#,
            HEADER,
            fact,
        )
    };

    let stated = program(", h: Holds(f(Option/some(5)))");
    typecheck(&stated).unwrap_or_else(|error| panic!("{stated}\n{error}"));

    let report = typecheck(&program("")).expect_err("no fact states the bound");
    assert!(
        report.contains("the bound `ok` of `needs` was not discharged"),
        "{report}"
    );
}

/// Where nothing ever solves what the scope holds, that is what is reported, and the bound that waited on it says nothing of its own: the argument nothing inferred, or the goal a program wrote for what would have solved it. It is so of a comparison and of an equation, whose search elaborates statements and solves metavariables of their own.
///
/// Mutation-checked: with what a refused search solved left in place, the equation is asked again without end and spends the budget.
#[test]
fn a_bound_whose_scope_is_never_solved_leaves_the_report_to_what_it_waits_on() {
    let reported = |parameter: &str, argument: &str, goal: &str| {
        let program = fill!(
            r#"
            ${HEADER}
            let open(
                @n: Nat,
                x: Nat,
                body: (h: {at: Nat, ok: Holds(x < n)}) -> Nat${parameter}
            ) -> Nat => 0;
            let row(x: Nat) -> Nat => open(x, (h) => let _p: ${goal} = prove(); 1${argument});
            Io/pure(())
            "#,
            HEADER,
            parameter,
            argument,
            goal,
        );

        typecheck(&program).expect_err("nothing gives `n`")
    };

    for goal in ["Holds(x < 6)", "Eq()(x, 5)"] {
        for (parameter, argument, expected) in [
            (
                "",
                "",
                "the implicit argument `n` of `open` was not inferred",
            ),
            (", five: Eq()(n, 5)", ", ?", "`Eq(@Nat)(?, 5)` expected"),
        ] {
            let report = reported(parameter, argument, goal);
            assert!(
                report.contains(expected)
                    && !report.contains("was not discharged")
                    && !report.contains("budget spent"),
                "{goal}\n{report}"
            );
        }
    }
}

// --- A case that waits on its scope. ---

/// The calls of `take` whose lambda, `lambda` at `parameters`, leaves a case to no arm over a fact stated of `n`, which `known` makes `n`: with `n` given, with `known` handed before the lambda, and with it handed after, so that the case is first searched while `n` is unsolved.
fn cased(parameters: &str, lambda: &str, n: &str) -> [String; 3] {
    let program = |signature: &str, call: &str| {
        fill!(
            r#"
            ${HEADER}
            pub induct Sized: (length: Nat) -> pub Type
            | empty(): (0)
            | push(@n: Nat, tail: Sized(n)): (n + 1)
            end
            let take(@n: Nat, x: Nat, g: (Nat) -> Nat, @m: Nat, s: Sized(m), ${signature}) -> Nat => x;
            let row(x: Nat, g: (Nat) -> Nat, @m: Nat, s: Sized(m)) -> Nat => take(${call});
            Io/pure(())
            "#,
            HEADER,
            signature,
            call,
        )
    };
    let k = fill!("k: (${parameters}) -> Nat", parameters);
    let known = fill!("known: Eq()(n, ${n})", n);

    [
        program(
            &fill!("${k}, ${known}", k, known),
            &fill!("@${n}, x, g, s, ${lambda}, Eq/refl()", n, lambda),
        ),
        program(
            &fill!("${known}, ${k}", known, k),
            &fill!("x, g, s, Eq/refl(), ${lambda}", lambda),
        ),
        program(
            &fill!("${k}, ${known}", k, known),
            &fill!("x, g, s, ${lambda}, Eq/refl()", lambda),
        ),
    ]
}

/// A case left to no arm is closed wherever its facts are known by the end, whether what they hold is solved before the case is searched or after it: a case no row reaches, what a row's guards leave, and a constructor no row names, by its arm's facts and by the type its scrutinee was declared at, alone and beside a fact that does not refute it. Where `n` makes the facts refute nothing, each is a missing arm over the facts as `n` makes them, in every order.
#[test]
fn a_case_is_closed_alike_whenever_its_facts_are_solved() {
    let bounded = "h: {at: Nat, ok: Holds(x <= n)}";
    let equated = "e: Eq()(g(x), g(x) + n)";
    let beside = fill!("${bounded}, ${equated}", bounded, equated);
    for (parameters, lambda, closes, refuses, fact) in [
        (
            bounded,
            "(h) => match x | 0 => 1 end",
            "0",
            "1",
            " + 1 <= 1`",
        ),
        (
            bounded,
            "(h) => match x | y, y == 0 => 1 end",
            "0",
            "1",
            "`h.ok`: `x <= 1`",
        ),
        (
            "h: {at: Nat, ok: Holds(m <= n)}, t: Sized(m)",
            "(h, t) => match t | empty() => 1 end",
            "0",
            "1",
            " + 1 <= 1`",
        ),
        (
            equated,
            "(e) => match e end",
            "1",
            "0",
            "`g(x) + 0 <= g(x)`",
        ),
        (
            beside.as_str(),
            "(h, e) => match e end",
            "1",
            "0",
            "`h.ok`: `x <= 0`",
        ),
    ] {
        for program in cased(parameters, lambda, closes) {
            typecheck(&program).unwrap_or_else(|error| panic!("{program}\n{error}"));
        }
        for program in cased(parameters, lambda, refuses) {
            let report = typecheck(&program).expect_err("the facts refute nothing");
            assert!(
                report.contains("missing arm") && report.contains(fact),
                "{program}\n{report}"
            );
        }
    }
}

/// Where nothing ever solves what a case's facts hold, that is what is reported, and the case that waited on it says nothing of its own, as a bound does.
#[test]
fn a_case_whose_facts_are_never_solved_leaves_the_report_to_what_it_waits_on() {
    let program = fill!(
        r#"
        ${HEADER}
        let open(@n: Nat, x: Nat, k: (h: {at: Nat, ok: Holds(x <= n)}) -> Nat) -> Nat => 0;
        let row(x: Nat) -> Nat => open(x, (h) => match x | 0 => 1 end);
        Io/pure(())
        "#,
        HEADER,
    );

    let report = typecheck(&program).expect_err("nothing gives `n`");
    assert!(
        report.contains("the implicit argument `n` of `open` was not inferred")
            && !report.contains("missing arm"),
        "{report}"
    );
}
