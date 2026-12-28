//! What an arm knows of a recursion not shown to end: each program is judged over one, by its name and by its call, as it is over a call no checker unfolds that names a parameter, and as it is over a parameter.
//!
//! The programs are written so that an answer read in an arm and kept past it would show: a guard asked again inside another, after an arm that knew it, and in the other arm.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

/// `steps`, a recursion not shown to end, and `found`, which calls it; `one` and `two`, which ask that a claim compute to `true` and to `false`; and `need` and `three`, which ask it as a bound.
const HEAD: &str = r#"
        use /std/{Nat, Eq, Bool}
        use /std/Bool/{Holds}

        let steps(n: Nat, count: Nat) -> Nat =>
            match n <= 1
            | true => count
            | false =>
                match n % 2
                | 0 => steps(n / 2, count + 1)
                | _ => steps(3 * n + 1, count + 1)
                end
            end;
        let found: Nat = steps(6, 0);

        let need(n: Nat, @_: Holds(n < 9)) -> Nat => n;
        let one(b: Bool, e: Eq()(b, true)) -> Nat => 1;
        let two(b: Bool, e: Eq()(b, false)) -> Nat => 2;
        let pick(b: Bool) -> Nat => match b | true => 3 | false => 7 end;
        let three(b: Bool, @_: Eq()(pick(b), 3)) -> Nat => 3;
"#;

/// The programs both checkers accept, `${v}` being the value guarded.
const ACCEPTED: [(&str, &str); 17] = [
    (
        "inner_right",
        "match ${v} < 9 | true => match f(pick(${v} < 9)) | true => one(f(3), Eq/refl()) | false => two(f(3), Eq/refl()) end | false => match f(pick(${v} < 9)) | true => one(f(7), Eq/refl()) | false => two(f(7), Eq/refl()) end end",
    ),
    (
        "outer_right",
        "match f(pick(${v} < 9)) | true => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => one(f(7), Eq/refl()) end | false => 0 end",
    ),
    (
        "outer_before",
        "match f(pick(${v} < 9)) | true => let a: Nat = match ${v} < 9 | true => one(f(3), Eq/refl()) | false => 0 end; one(f(pick(${v} < 9)), Eq/refl()) | false => 0 end",
    ),
    (
        "deep_right",
        "match f(pick(${v} < 9)) | true => match g(0) | true => match ${v} < 9 | true => match g(1) | true => one(f(3), Eq/refl()) | false => one(f(3), Eq/refl()) end | false => match g(1) | true => one(f(7), Eq/refl()) | false => one(f(7), Eq/refl()) end end | false => 0 end | false => 0 end",
    ),
    (
        "number_right",
        "match f(${v}) | true => match ${v} | 0 => one(f(0), Eq/refl()) | k + 1 => one(f(k + 1), Eq/refl()) end | false => 0 end",
    ),
    (
        "refined_right",
        "match f(pick(${v} < 9)) | true => match n | 0 => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => one(f(7), Eq/refl()) end | k + 1 => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => one(f(7), Eq/refl()) end end | false => 0 end",
    ),
    (
        "lambda_right",
        "match f(pick(${v} < 9)) | true => match ${v} < 9 | true => ((x: Nat) => one(f(3), Eq/refl()))(0) | false => ((x: Nat) => one(f(7), Eq/refl()))(0) end | false => 0 end",
    ),
    (
        "bound_right",
        "match ${v} < 9 | true => three(${v} < 9) | false => 0 end",
    ),
    (
        "then_number",
        "match ${v} < 9 | true => match ${v} | 0 => 0 | k + 1 => one(k + 1 < 9, Eq/refl()) end | false => 0 end",
    ),
    (
        "then_bound",
        "match ${v} < 9 | true => match ${v} | 0 => 0 | k + 1 => need(k) end | false => 0 end",
    ),
    (
        "two_guards",
        "match ${v} < 9 | true => match f(${v}) | true => match ${v} | 0 => 0 | k + 1 => let a: Nat = one(k + 1 < 9, Eq/refl()); one(f(k + 1), Eq/refl()) end | false => 0 end | false => 0 end",
    ),
    (
        "between",
        "match f(${v}) | true => match g(n) | true => match ${v} | 0 => one(f(0), Eq/refl()) | k + 1 => one(f(k + 1), Eq/refl()) end | false => 0 end | false => 0 end",
    ),
    (
        "beside_local",
        "match f(n + ${v}) | true => match ${v} | 0 => one(f(n), Eq/refl()) | k + 1 => one(f(n + k + 1), Eq/refl()) end | false => 0 end",
    ),
    (
        "local_in_step",
        "match f(${v}) | true => match n | 0 => 0 | j + 1 => match ${v} | 0 => 0 | k + 1 => one(f(k + 1), Eq/refl()) end end | false => 0 end",
    ),
    (
        "held_number",
        "match ${v} | 0 => 0 | k + 1 => match f(${v}) | true => one(f(k + 1), Eq/refl()) | false => 0 end end",
    ),
    (
        "named_apart",
        "match f(${v} + 1) | true => match ${v} | 0 => one(f(1), Eq/refl()) | k + 1 => one(f(k + 2), Eq/refl()) end | false => 0 end",
    ),
    (
        "asked_ahead",
        "match f(pick(${v} < 9)) | true => match g(0) | true => match f(5) | true => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => 0 end | false => 0 end | false => 0 end | false => 0 end",
    ),
];

/// Those they refuse, each a claim the arm around it does not make.
const REFUSED: [(&str, &str); 18] = [
    (
        "inner_stale",
        "match ${v} < 9 | true => match f(pick(${v} < 9)) | true => one(f(3), Eq/refl()) | false => 0 end | false => match f(pick(${v} < 9)) | true => one(f(3), Eq/refl()) | false => 0 end end",
    ),
    (
        "inner_stale_first",
        "match ${v} < 9 | true => match f(pick(${v} < 9)) | true => one(f(7), Eq/refl()) | false => 0 end | false => match f(pick(${v} < 9)) | true => one(f(7), Eq/refl()) | false => 0 end end",
    ),
    (
        "outer_stale",
        "match f(pick(${v} < 9)) | true => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => one(f(3), Eq/refl()) end | false => 0 end",
    ),
    (
        "outer_after",
        "match f(pick(${v} < 9)) | true => let a: Nat = match ${v} < 9 | true => one(f(3), Eq/refl()) | false => 0 end; one(f(3), Eq/refl()) | false => 0 end",
    ),
    (
        "deep_stale",
        "match f(pick(${v} < 9)) | true => match g(0) | true => match ${v} < 9 | true => match g(1) | true => one(f(3), Eq/refl()) | false => 0 end | false => match g(1) | true => one(f(3), Eq/refl()) | false => 0 end end | false => 0 end | false => 0 end",
    ),
    (
        "deep_after",
        "match f(pick(${v} < 9)) | true => match g(0) | true => let a: Nat = match ${v} < 9 | true => match g(1) | true => one(f(3), Eq/refl()) | false => 0 end | false => 0 end; match g(1) | true => one(f(3), Eq/refl()) | false => 0 end | false => 0 end | false => 0 end",
    ),
    (
        "number_stale",
        "match f(${v}) | true => match ${v} | 0 => one(f(0), Eq/refl()) | k + 1 => one(f(0), Eq/refl()) end | false => 0 end",
    ),
    (
        "number_after",
        "match f(${v}) | true => let a: Nat = match ${v} | 0 => one(f(0), Eq/refl()) | k + 1 => 0 end; one(f(0), Eq/refl()) | false => 0 end",
    ),
    (
        "refined_stale",
        "match f(pick(${v} < 9)) | true => match n | 0 => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => one(f(7), Eq/refl()) end | k + 1 => match ${v} < 9 | true => one(f(7), Eq/refl()) | false => one(f(7), Eq/refl()) end end | false => 0 end",
    ),
    (
        "refined_after",
        "match f(pick(${v} < 9)) | true => match n | 0 => match ${v} < 9 | true => one(f(3), Eq/refl()) | false => 0 end | k + 1 => one(f(3), Eq/refl()) end | false => 0 end",
    ),
    (
        "lambda_stale",
        "match f(pick(${v} < 9)) | true => match ${v} < 9 | true => ((x: Nat) => one(f(3), Eq/refl()))(0) | false => ((x: Nat) => one(f(3), Eq/refl()))(0) end | false => 0 end",
    ),
    (
        "bound_stale",
        "match ${v} < 9 | true => three(${v} < 9) | false => three(${v} < 9) end",
    ),
    (
        "bound_after",
        "let a: Nat = match ${v} < 9 | true => three(${v} < 9) | false => 0 end; three(${v} < 9)",
    ),
    (
        "then_bound_wrong",
        "match ${v} < 12 | true => match ${v} | 0 => 0 | k + 1 => need(k) end | false => 0 end",
    ),
    (
        "then_number_wrong",
        "match ${v} < 9 | true => match ${v} | 0 => 0 | k + 1 => one(k + 1 < 8, Eq/refl()) end | false => 0 end",
    ),
    (
        "then_after",
        "match ${v} < 9 | true => match ${v} | 0 => 0 | k + 1 => let a: Nat = one(k + 1 < 9, Eq/refl()); one(k < 5, Eq/refl()) end | false => 0 end",
    ),
    (
        "held_number_wrong",
        "match ${v} | 0 => 0 | k + 1 => match f(${v}) | true => one(f(k), Eq/refl()) | false => 0 end end",
    ),
    (
        "asked_ahead_stale",
        "match f(pick(${v} < 9)) | true => match g(0) | true => match f(5) | true => match ${v} < 9 | true => one(f(7), Eq/refl()) | false => 0 end | false => 0 end | false => 0 end | false => 0 end",
    ),
];

/// The declarations of `programs` over `value`, a term over `parameters`.
fn over(programs: &[(&str, &str)], parameters: &str, value: &str) -> String {
    programs
        .iter()
        .map(|(name, body)| {
            fill!(
                "let ${name}(${parameters}f: (Nat) -> Bool, g: (Nat) -> Bool, n: Nat) -> Nat => ${body};\n",
                name,
                parameters,
                body = &body.replace("${v}", value)
            )
        })
        .collect()
}

/// That over `value` each of [`ACCEPTED`] is accepted, and that each of [`REFUSED`] is refused where it is written.
fn judged(parameters: &str, value: &str) {
    let end = "/std/print(\"ok\")";
    let accepted = over(&ACCEPTED, parameters, value);
    let refused = over(&REFUSED, parameters, value);
    let refusals = control(
        &fill!("${HEAD}${accepted}${end}", HEAD, accepted, end),
        b"ok",
    )
    .refused(&[(end, &fill!("${refused}${end}", refused, end))]);
    for (name, _) in REFUSED {
        refusals.by_elaborator_in(&fill!("/${name}", name), |error| {
            matches!(
                error,
                Error::TypeMismatch { .. } | Error::UndischargedBound { .. }
            )
        });
    }
}

#[test]
fn an_arm_knows_its_case_of_a_loop_as_of_a_stuck_call_that_names_a_parameter() {
    judged("q: (Nat) -> Nat, ", "q(n + 1)");
    judged("", "found");
}

#[test]
fn an_arm_knows_its_case_of_a_loop_by_its_call_as_of_a_parameter() {
    judged("p: Nat, ", "p");
    judged("", "steps(6, 0)");
}

// **A call written two ways is one call in an arm that knows its value.** The guard names `steps(6, 0)` and the claim `steps(2 * 3, 0)`, or `found`. In an arm that takes the call for `0`, a question reduction asks meets that by its spelling alone, so one side was a call on `0` and the other a call on a call. `part` holds beside it a call only a fact makes `0`, so that no single set of facts reads both arguments: the question is asked with the facts of a loop, and again without them. The refusal is the claim of another call.
#[test]
fn a_guard_answers_every_spelling_of_a_loops_call_in_an_arm_that_knows_its_value() {
    let program = |call: &str, spelled: &str| {
        fill!(
            r#"${HEAD}
        let inside(f: (Nat) -> Bool) -> Nat =>
            match f(${call}) | true => match ${call} | 0 => one(f(${spelled}), Eq/refl()) | _ + 1 => one(f(${spelled}), Eq/refl()) end | false => 0 end;
        let around(f: (Nat) -> Bool) -> Nat =>
            match ${call} | 0 => match f(${call}) | true => one(f(${spelled}), Eq/refl()) | false => 0 end | _ + 1 => 0 end;
        let part(h: (Nat, Nat) -> Bool, p: (Nat) -> Nat, n: Nat) -> Nat =>
            match p(n)
            | 0 => match h(${call}, p(n)) | true => match ${call} | 0 => one(h(${spelled}, 0), Eq/refl()) | _ + 1 => 0 end | false => 0 end
            | _ + 1 => 0
            end;
        /std/print("ok")"#,
            HEAD,
            call,
            spelled
        )
    };

    for (call, spelled) in [
        ("steps(6, 0)", "steps(2 * 3, 0)"),
        ("steps(2 * 3, 0)", "steps(6, 0)"),
        ("found", "steps(2 * 3, 0)"),
        ("steps(2 * 3, 0)", "found"),
    ] {
        assert_eq!(
            run(&program(call, spelled)),
            b"ok",
            "`{spelled}` for `{call}`"
        );
    }

    control(&program("found", "steps(2 * 3, 0)"), b"ok")
        .refused(&[(
            "one(h(steps(2 * 3, 0), 0), Eq/refl())",
            "one(h(steps(7, 0), 0), Eq/refl())",
        )])
        .by_elaborator_in("/part", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What a program meets first: a value of a loop at the top of a file, guarded and then used, each accepted there as it is in a function handed the value. The group is two functions that call each other, a guard on whose call was accepted inside the group alone. The refusal is the bound of another call.
#[test]
fn a_loops_value_is_guarded_at_the_top_of_a_file_as_a_functions_parameter_is() {
    let program = fill!(
        r#"${HEAD}
        use /std/{List, Str}
        let names: List(Str) = ["a", "b"];
        let positive(n: Nat, @_: Holds(0 < n)) -> Nat => n;
        let at_top: Str = match found < List/length(names) | true => List/get(names, found) | false => "" end;
        let handed(n: Nat) -> Str => match n < List/length(names) | true => List/get(names, n) | false => "" end;
        let number: Nat = match found | 0 => 0 | _ + 1 => positive(found) end;
        let both: Nat = match (found < 9, found < 9) | (true, true) => 1 | (false, false) => 0 end;
        let bound: Nat = match found < 9 | true => need(found) | false => 0 end;
        let there(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => back(k) end;
        let back(n: Nat) -> Nat => there(n + 1);
        let group: Nat = match there(0) < 9 | true => need(there(0)) | false => 0 end;
        /std/print("ok")"#,
        HEAD
    );

    control(&program, b"ok")
        .refused(&[(
            "let bound: Nat = match found < 9 | true => need(found)",
            "let bound: Nat = match found < 9 | true => need(steps(7, 0))",
        )])
        .by_elaborator_in("/bound", |error| {
            matches!(error, Error::UndischargedBound { .. })
        });
}

// No value reaches an arm of two guards on one loop that contradict each other, and there `5 < 3` is `true` by a closed proof. A cast along it fires with nothing asked, so a number stands there as a `Bool`, a function of one number as one of two, and a `Bool` as a number, and both checkers reduce each. What is true of such a value whatever it is stands, and each false claim of one is a mismatch.
#[test]
fn a_value_cast_in_an_arm_no_value_reaches_proves_nothing_false() {
    let program = fill!(
        r#"${HEAD}
        let five(e: Eq()(found, 5), low: Eq()(found < 3, true)) -> Eq()(5 < 3, true) =>
            Eq/subst((x: Nat) => Eq()(x < 3, true), e, low);
        let cast(@A: Type, @B: Type, e: Eq()(5 < 3, true), a: A) -> B =>
            Eq/subst((b: Bool) => match b | true => B | false => A end, e, a);
        let is(@A: Type, a: A, b: A, e: Eq()(a, b)) -> Nat => 1;
        let out() -> Nat =>
            match found < 3
            | true => match found
                | 5 =>
                    is(cast(@Nat, @Nat, five(Eq/refl(), Eq/refl()), 3), 3, Eq/refl())
                    + is(cast(@Nat, @Bool, five(Eq/refl(), Eq/refl()), 3) && true, cast(@Nat, @Bool, five(Eq/refl(), Eq/refl()), 3) && true, Eq/refl())
                    + is(cast(@(Nat) -> Nat, @(Nat, Nat) -> Nat, five(Eq/refl(), Eq/refl()), (x) => x)(1, 2), cast(@(Nat) -> Nat, @(Nat, Nat) -> Nat, five(Eq/refl(), Eq/refl()), (x) => x)(1, 2), Eq/refl())
                    + is(cast(@Bool, @Nat, five(Eq/refl(), Eq/refl()), true) + 1, cast(@Bool, @Nat, five(Eq/refl(), Eq/refl()), true) + 1, Eq/refl())
                | _ => 0
                end
            | false => 1
            end;
        /std/print(Nat/to_str(out()))"#,
        HEAD
    );
    let control = control(&program, b"1");

    for (claimed, wrong) in [
        ("3), 3, Eq/refl())", "3), 4, Eq/refl())"),
        (
            "&& true, cast(@Nat, @Bool, five(Eq/refl(), Eq/refl()), 3) && true, Eq/refl())",
            "&& true, true, Eq/refl())",
        ),
        (
            "(1, 2), cast(@(Nat) -> Nat, @(Nat, Nat) -> Nat, five(Eq/refl(), Eq/refl()), (x) => x)(1, 2), Eq/refl())",
            "(1, 2), 3, Eq/refl())",
        ),
        (
            "+ 1, cast(@Bool, @Nat, five(Eq/refl(), Eq/refl()), true) + 1, Eq/refl())",
            "+ 1, 2, Eq/refl())",
        ),
    ] {
        control
            .refused(&[(claimed, wrong)])
            .by_elaborator_in("/out", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}
