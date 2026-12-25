//! What descends: a call through a local definition, graded wherever it stands and refused where it does not descend, a type reaching partial definitions, a split of a lambda's binder applied on the spot, and a descent beside arguments permuted without shrinking; and what a refusal names of a recursion that does not: its circuit, each call at its place, and each definition reached on the way, in its own text.

use {crate::test_support::*, curios_common::fill};

#[test]
fn a_descent_through_a_local_definition_is_graded_wherever_the_call_stands() {
    // The call's argument names a `let` bound before it. In the tail the walk reads it as its value; in a later binding's value it once read the binding as stored, and refused a proof the certifier accepts.
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        let halved(n: Nat) -> Holds(0 <= n) =>
            match n < 2
            | true => True/qed()
            | false => let half = n / 2; let _inner = halved(half); True/qed()
            end;
        let depth(n: Nat) -> Nat =>
            match n < 2
            | true => 0
            | false => let half = n / 2; let below = depth(half); below + 1
            end;
        let Chosen: Type = match depth(5) | 2 => Nat | _ => Bool end;
        let chosen: Chosen = 7;
        /std/print(Nat/to_str(chosen + depth(9)))
        "#;

    assert_eq!(run(source), b"10");
}

#[test]
fn a_call_through_a_local_definition_that_does_not_descend_is_refused() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        let grown(n: Nat) -> Holds(0 <= n) =>
            match n < 2
            | true => True/qed()
            | false => let more = n + 1; let _inner = grown(more); True/qed()
            end;
        /std/print("unreachable")
        "#;

    assert!(error(source).contains("not known to terminate"));
}

/// A proof reaching two partial definitions is refused by the one written first, whichever spells first: renaming either moves nothing. Each is handed to `keep`, a proof, which no checker unfolds, so reduction keeps both.
#[test]
fn a_proof_reaching_two_partial_definitions_names_the_first_written() {
    let refusal = |arguments: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, Io}
            pub let zeta(n: Nat) -> Nat => zeta(n);
            pub let alpha(n: Nat) -> Nat => alpha(n);
            pub let keep(_a: Nat, _b: Nat) -> /std/Bool/True => /std/Bool/True/qed();
            pub let x: /std/Bool/True = keep(${arguments});
            Io/pure(())
            "#,
            arguments,
        ))
    };

    assert!(refusal("zeta(0), alpha(0)").contains("reaches `zeta`"));
    assert!(refusal("alpha(0), zeta(0)").contains("reaches `alpha`"));
}

/// A proof that splits a lambda's binder, the lambda applied on the spot to the parameter or to a payload of it, descends on what the binder stands for, and both checkers hold it.
#[test]
fn a_proof_splitting_an_applied_lambdas_binder_descends_on_what_it_stands_for() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub let below(n: Nat) -> True =>
            ((x: Nat) => match x | 0 => True/qed() | k + 1 => below(k) end)(n);
        pub let twice(n: Nat) -> True =>
            match n
            | 0 => True/qed()
            | k + 1 => ((x: Nat) => match x | 0 => True/qed() | j + 1 => twice(j) end)(k)
            end;
        /std/print("held")
        "#;

    assert_eq!(run(source), b"held");
}

/// A call on what an arm scrutinizes descends inside the arm as it does outside it: where `n` is not zero `n - 1` is below it, and an arm on `n - 1` says which case that is and nothing of its size. Both checkers hold it, the arm's equation answering neither where it reads the call.
#[test]
fn a_descent_is_read_past_an_arm_on_the_argument_it_is_made_at() {
    let source = r#"
        use /std/{Nat}
        pub let f(n: Nat) -> Type =>
            match n == 0
            | true => Nat
            | false => match n - 1 | 0 => Nat | _ + 1 => f(n - 1) end
            end;
        let held: f(3) = 7;
        /std/print(Nat/to_str(held))
        "#;

    assert_eq!(run(source), b"7");
}

/// A proof whose first argument is smaller at every call descends however the calls permute the arguments beside it: seven permuted at two calls close to a matrix for each of their 5040 permutations, past the bound of the closure, unless the entries among them, on no cycle that shrinks, are erased first. Both checkers hold it.
#[test]
fn a_descent_beside_arguments_permuted_without_shrinking_is_held() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub let f(n: Nat, a: Nat, b: Nat, c: Nat, d: Nat, e: Nat, g: Nat, h: Nat) -> True =>
            match n
            | 0 => True/qed()
            | k + 1 => let _: True = f(k, b, c, d, e, g, h, a); f(k, b, a, c, d, e, g, h)
            end;
        /std/print("held")
        "#;

    assert_eq!(run(source), b"held");
}

/// A refusal of a loop names what going round it hands each parameter back, and a note stands at each call of it saying what the call hands each parameter of its callee, in three grades: smaller than a parameter, at most one, and of no known size.
#[test]
fn a_loop_is_named_by_what_each_call_hands_on() {
    for (written, round, calls) in [
        (
            "pub let spin(n: Nat) -> True => spin(n);",
            "`n` comes back at most `n`",
            vec!["`spin` calls `spin` here, `n` at most `n`"],
        ),
        (
            "pub let swap(a: Nat, b: Nat) -> True => match a | 0 => True/qed() | k + 1 => swap(b, k + 2) end;",
            "`a` comes back at most `b` and `b` of no known size",
            vec!["`swap` calls `swap` here, `a` at most `b` and `b` of no known size"],
        ),
        // Each call is smaller in one argument and the two composed in neither, so the circuit is both calls.
        (
            "pub let f(x: Nat, y: Nat) -> True => match x | 0 => True/qed() | p + 1 => match y | 0 => True/qed() | q + 1 => let _: True = f(p, y + 1); f(x + 1, q) end end;",
            "`x` comes back of no known size and `y` of no known size",
            vec![
                "`f` calls `f` here, `x` smaller than `x` and `y` of no known size",
                "`f` calls `f` here, `x` of no known size and `y` smaller than `y`",
            ],
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{True}
            ${written}
            /std/print("unreachable")
            "#,
            written,
        ));

        assert!(
            report.contains(&format!(
                "around the calls below no argument comes back smaller: {round}"
            )),
            "{report}"
        );
        let mut rest = report.as_str();
        for call in calls {
            let (_, after) = rest
                .split_once(&format!("├─ {call}; "))
                .unwrap_or_else(|| panic!("no note `{call}` in order: {report}"));
            rest = after;
        }
    }
}

/// A circuit through two members is named through the one the refusal reaches, each call in the order the circuit makes them: `ping` reaches `pong`, whose circuit starts at its call of `ping`.
#[test]
fn a_circuit_through_two_members_starts_at_the_member_reached() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub let ping(n: Nat, m: Nat) -> True => pong(m, n);
        let pong(a: Nat, b: Nat) -> True =>
            match a
            | 0 => ping(b, a)
            | _ + 1 => ping(a, b)
            end;
        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("reaches `pong`"), "{report}");
    assert!(
        report.contains(
            "around the calls below no argument comes back smaller: `a` comes back at most `a` and `b` at most `b`"
        ),
        "{report}"
    );
    let (_, after) = report
        .split_once("├─ `pong` calls `ping` here, `n` at most `b` and `m` at most `a`; ")
        .unwrap_or_else(|| panic!("no note at `pong`'s call: {report}"));
    assert!(
        after.contains("├─ `ping` calls `pong` here, `a` at most `m` and `b` at most `n`; "),
        "{report}"
    );
}

/// A member that reaches a sibling's loop is refused by the sibling, and the circuit named is the sibling's alone: `down` descends into `stay`, whose call hands `n` on.
#[test]
fn a_member_reaching_a_siblings_loop_names_the_siblings_circuit() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub let down(n: Nat) -> True => match n | 0 => True/qed() | p + 1 => stay(p) end;
        let stay(n: Nat) -> True => match n | 0 => down(0) | _ + 1 => stay(n) end;
        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("reaches `stay`"), "{report}");
    assert!(
        report.contains("├─ `stay` calls `stay` here, `n` at most `n`; "),
        "{report}"
    );
    assert!(!report.contains("`down` calls"), "{report}");
}

/// A loop written where it is refused is named as one reached is: a type unfolding a local group that does not descend.
#[test]
fn a_loop_written_in_the_refused_position_is_named() {
    let report = error(
        r#"
        use /std/{Nat, List}
        pub let Sized(n: Nat) -> Type =>
            let spin(k: Nat) -> Nat => spin(k);
            List/Sized(Nat, spin(n));
        /std/print("unreachable")
        "#,
    );

    assert!(
        report.contains(
            "around the calls below no argument comes back smaller: `k` comes back at most `k`"
        ),
        "{report}"
    );
    assert!(
        report.contains("├─ `spin` calls `spin` here, `k` at most `k`; "),
        "{report}"
    );
}

/// Each definition a refusal reaches on the way is noted where it reaches the next, each in its own text: `leave` reaches `quit`, which reaches `spin`, whose own call is noted last. The proof hands `leave` a parameter of its own lambda, so it is read by the names it writes; under none, it would reduce to `spin`'s call and be refused by `spin` alone.
#[test]
fn a_definition_reached_on_the_way_is_noted_in_its_own_text() {
    let report = error(
        r#"
        use /std/{Io, Nat}
        use /std/Bool/{True}
        pub let spin(n: Nat) -> Io(Nat) => spin(n);
        pub let quit(n: Nat) -> Io(Nat) => spin(n);
        pub let leave(n: Nat) -> Io(Nat) => quit(n);
        pub let lemma(_: (Nat, Nat) -> Io(Nat)) -> True => True/qed();
        pub let p: True = lemma((n: Nat, _other: Nat) => leave(n));
        /std/print("unreachable")
        "#,
    );

    let mut rest = report.as_str();
    for note in [
        "`leave` reaches `quit` here",
        "`quit` reaches `spin` here",
        "`spin` calls `spin` here, `n` at most `n`",
    ] {
        let (_, after) = rest
            .split_once(&format!("├─ {note}; "))
            .unwrap_or_else(|| panic!("no note `{note}` in order: {report}"));
        rest = after;
    }
}

/// A loop of the standard library is named in the library's text, where its calls are written, by the arguments its calls write: `bind`'s `@A` and `@B` are filled by unification, and neither its line nor its note lists them.
#[test]
fn a_loop_of_the_standard_library_is_named_in_its_text() {
    let report = error(
        r#"
        use /std/{Nat, Test}
        use /std/Bool/{True}
        pub let lemma(_t: Test(Nat)) -> True => True/qed();
        pub let p: True = lemma(Test/bind(Test/pure(0), (n: Nat) => Test/pure(n)));
        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("reaches `Test/bind`"), "{report}");
    assert!(
        report.contains(
            "around the calls below no argument comes back smaller: `test` comes back of no known size and `next` at most `next`"
        ),
        "{report}"
    );
    assert!(
        report.contains(
            "├─ `bind` calls `bind` here, `test` of no known size and `next` at most `next`; "
        ),
        "{report}"
    );
    assert!(report.contains("; /std/Test.crs:"), "{report}");
}

/// A recursion refused because a member's type yields a sort names the circuit that does not descend, from its first member: `Tower` alone, and the local pair from `Up`.
#[test]
fn a_recursion_owing_descent_names_the_circuit_that_does_not_descend() {
    let tower = error(
        r#"
        use /std/{Nat}
        pub let Tower(n: Nat) -> Type => Tower(n);
        /std/print("unreachable")
        "#,
    );
    assert!(
        tower.contains(
            "around the calls below no argument comes back smaller: `n` comes back at most `n`"
        ),
        "{tower}"
    );
    assert!(
        tower.contains("├─ `Tower` calls `Tower` here, `n` at most `n`; "),
        "{tower}"
    );

    let pair = error(
        r#"
        use /std/{Nat}
        pub let outer(n: Nat) -> Nat =>
            let Up(k: Nat) -> Type => Down(k)
            and Down(k: Nat) -> Type => Up(k + 1);
            n;
        /std/print("unreachable")
        "#,
    );
    assert!(
        pair.contains(
            "the recursive definitions `Up` and `Down` are type positions\n│  they are not known to terminate"
        ),
        "{pair}"
    );
    let (_, after) = pair
        .split_once("├─ `Up` calls `Down` here, `k` at most `k`; ")
        .unwrap_or_else(|| panic!("no note at `Up`'s call: {pair}"));
    assert!(
        after.contains("├─ `Down` calls `Up` here, `k` of no known size; "),
        "{pair}"
    );
}

// What the arms around a local recursion say of a size is none of its own descent, which is judged of the recursion as it stands alone: so one is judged alike in an arm of a function that recurses and of one that does not, taken where it descends by itself and refused where only the arm around it would show it does.
#[test]
fn a_local_recursion_is_judged_alike_whatever_the_function_around_it_is() {
    let counting = "let go(k: Nat) -> Nat => match k | 0 => 5 | j + 1 => go(j) end; go(2)";
    for (arm, local, descends) in [
        ("n < 3 | true =>", counting, true),
        (
            "n | m + 1 =>",
            "let go(k: Nat) -> Nat => match k | 0 => 5 | j + 1 => go(j) end; go(m)",
            true,
        ),
        (
            "n | m + 1 =>",
            "let go(k: Nat, a: Nat) -> Nat => match k | 0 => 5 | j + 1 => go(j, m) end; go(n, m)",
            true,
        ),
        (
            "n < 3 | true =>",
            "let go(k: Nat) -> Nat => match k | 0 => 5 | _ => go(k / 2) end; go(2)",
            true,
        ),
        (
            "n < 3 | true =>",
            "let go(k: Nat) -> Nat => match n < 3 | true => match k | 0 => 5 | j + 1 => go(j) end | false => go(k) end; go(2)",
            false,
        ),
        (
            "n | m + 1 =>",
            "let go(k: Nat) -> Nat => match k | 0 => 5 | _ => go(k - (m + 1)) end; go(1)",
            false,
        ),
    ] {
        let rest = match arm.starts_with("n <") {
            true => "| false =>",
            false => "| 0 =>",
        };
        for other in ["1", "match z | 0 => 1 | y + 1 => f(n, y) end"] {
            let source = fill!(
                r#"
                use /std/{Eq, Nat}
                let f(n: Nat, z: Nat) -> Nat => match ${arm} ${local} ${rest} ${other} end;
                let computes: Eq()(f(1, 1), 5) = Eq/refl();
                /std/print(Nat/to_str(f(1, 1)))
                "#,
                arm,
                local,
                rest,
                other
            );
            match descends {
                true => assert_eq!(run(&source), b"5", "{source}"),
                false => {
                    let error = error(&source);
                    assert!(
                        error.contains("is kept folded: its recursion does not descend"),
                        "unexpected error: {error}"
                    );
                }
            }
        }
    }
}
