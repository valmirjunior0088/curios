//! A decision that holds is the equation of it with `true`, whether it is written `Holds(b)` or as the equation: what proves it, what a match on it concludes, and what neither does.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

/// What each program here imports.
const HEADER: &str = "use /std/{Nat, Eq, List, print}\nuse /std/Bool/{True, False, Holds}\n";

// One equation under its two spellings: a closed decision is proved by `Eq/refl()` at either, `True/qed()` proves the equation, and each is handed where the other is asked.
#[test]
fn a_decision_that_holds_is_its_equation_with_true() {
    let program = control(
        &fill!(
            r#"
            ${HEADER}
            def written: Eq()(2 < 3, true) = Eq/refl();
            def named: Holds(2 < 3) = Eq/refl();
            def handed: Eq()(2 < 3, true) = True/qed();
            def across(a: Nat, b: Nat, h: Eq()(a <= b, true)) -> Holds(a + 1 <= b + 1) => h;

            print("ok")
            "#,
            HEADER
        ),
        b"ok",
    );

    for (at, edit) in [
        (
            "/written",
            (
                "Eq()(2 < 3, true) = Eq/refl()",
                "Eq()(3 < 2, true) = Eq/refl()",
            ),
        ),
        ("/named", ("Holds(2 < 3)", "Holds(3 < 2)")),
        (
            "/across",
            ("Holds(a + 1 <= b + 1)", "Holds(a + 2 <= b + 1)"),
        ),
    ] {
        program
            .refused(&[edit])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// Under a guard the equation's side is the case the guard took, so `Eq/refl()` proves it in the arm at `true` and in no other; and a hypothesis of it closes the arm at `false`, at data, where its two sides are apart.
#[test]
fn a_guard_serves_the_equation_it_decides() {
    let program = control(
        &fill!(
            r#"
            ${HEADER}
            def under(a: Nat, b: Nat) -> Nat =>
                match a < b | true => let _: Eq()(a < b, true) = Eq/refl(); 1 | false => 0 end;
            def at(xs: List(Nat), i: Nat, h: Eq()(i < List/length(xs), true)) -> Nat =>
                match i < List/length(xs) | true => List/get(xs, i) | false => match h end end;

            print(Nat/to_str(under(1, 2) + at([4, 6], 1, Eq/refl())))
            "#,
            HEADER
        ),
        b"7",
    );

    program
        .refused(&[(
            "| true => let _: Eq()(a < b, true) = Eq/refl(); 1 | false => 0 end",
            "| true => 1 | false => let _: Eq()(a < b, true) = Eq/refl(); 0 end",
        )])
        .by_elaborator_in("/under", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    program
        .refused(&[(
            "| true => List/get(xs, i) | false => match h end end",
            "| true => match h end | false => 0 end",
        )])
        .by_elaborator_in("/at", |error| {
            matches!(error, Error::MatrixUncovered { value, indices, .. } if !indices.is_empty() && value == "refl()")
        });
}

// A bound written as the equation is filled as one written `Holds` is, by reduction where it is closed and from a hypothesis that is the equation where it is not, and is refused where the decision fails.
#[test]
fn a_bound_written_as_the_equation_is_filled() {
    control(
        &fill!(
            r#"
            ${HEADER}
            struct Small: Type { n: Nat, @ok: Eq()(n < 256, true) }
            def small: Small = Small { n = 5 };
            def first(xs: List(Nat), h: Eq()(0 < List/length(xs), true)) -> Nat => List/get(xs, 0);

            print(Nat/to_str(small.n + first([2], Eq/refl())))
            "#,
            HEADER
        ),
        b"7",
    )
    .refused(&[("n = 5", "n = 300")])
    .by_elaborator_in("/small", |error| {
        matches!(error, Error::UndischargedBound { reduct: Some(reduct), refuted: true, .. } if pinned(&reduct.shown) == "/sys/Bool/False")
    });
}

// An equation states a decision where its right side is `true` as it stands: a definition that is `true`, or a variable a guard makes so. Read as one, a hypothesis gives a bound that follows from it by arithmetic; where the name stands for `false` it states nothing of the decision.
#[test]
fn an_equation_with_a_name_that_stands_for_true_states_a_decision() {
    let program = control(
        &fill!(
            r#"
            ${HEADER}
            def yes: /std/Bool = true;
            def under(xs: List(Nat), i: Nat, h: Eq()(i + 1 < List/length(xs), yes)) -> Nat =>
                List/get(xs, i);
            def guarded(xs: List(Nat), i: Nat, b: /std/Bool, h: Eq()(i + 1 < List/length(xs), b)) -> Nat =>
                match b | true => List/get(xs, i) | false => 0 end;

            print(Nat/to_str(under([4, 6], 0, Eq/refl()) + guarded([3, 5], 0, true, Eq/refl())))
            "#,
            HEADER
        ),
        b"7",
    );

    for (at, edit) in [
        ("/under", ("/std/Bool = true;", "/std/Bool = false;")),
        (
            "/guarded",
            (
                "| true => List/get(xs, i) | false => 0 end",
                "| true => 0 | false => List/get(xs, i) end",
            ),
        ),
    ] {
        program
            .refused(&[edit])
            .by_elaborator_in(at, |error| matches!(error, Error::UndischargedBound { .. }));
    }
}

// Whether an equation states a decision is told with nothing computed, so a hypothesis no bound uses costs none of them anything: `long(3000000)` is more than this budget, as the equation that has to be told by computing it shows.
#[test]
fn an_equation_is_told_from_a_decision_with_nothing_computed() {
    let within = |declaration: &str| {
        typecheck_within(
            1_000_000,
            &fill!(
                r#"
                ${HEADER}
                def long(n: Nat) -> /std/Bool => match n | 0 => true | m + 1 => long(m) end;
                ${declaration}

                print("ok")
                "#,
                HEADER,
                declaration
            ),
        )
    };

    within(
        r#"
        def f(n: Nat, d: Nat, h: Eq()(n == 1, long(3000000))) -> Nat =>
            match 1 < d | true => n / d | false => 0 end;
        "#,
    )
    .expect("a hypothesis nothing uses costs nothing");

    let spent = within("def told: Eq()(long(3000000), true) = Eq/refl();")
        .expect_err("the side is longer than the budget");
    assert!(spent.contains("budget spent"), "{spent}");
}
