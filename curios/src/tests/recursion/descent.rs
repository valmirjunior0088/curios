//! What descends: a call through a local definition, graded wherever it stands and refused where it does not descend, a type reaching partial definitions, a split of a lambda's binder applied on the spot, and a descent beside arguments permuted without shrinking; and what a refusal names of a recursion that does not: its circuit, each call at its place, and each definition reached on the way, in its own text.

use {
    crate::{test_support::*, tests::rules::test_support::*},
    curios_common::fill,
};

#[test]
fn a_descent_through_a_local_definition_is_graded_wherever_the_call_stands() {
    // The call's argument names a `let` bound before it. In the tail the walk reads it as its value; in a later binding's value it once read the binding as stored, and refused a proof the certifier accepts.
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        def halved(n: Nat) -> Holds(0 <= n) =>
            match n < 2
            | true => True/qed()
            | false => let half = n / 2; let _inner = halved(half); True/qed()
            end;
        def depth(n: Nat) -> Nat =>
            match n < 2
            | true => 0
            | false => let half = n / 2; let below = depth(half); below + 1
            end;
        def Chosen: Type = match depth(5) | 2 => Nat | _ => Bool end;
        def chosen: Chosen = 7;
        /std/print(Nat/to_str(chosen + depth(9)))
        "#,
        b"10",
    )
    .loops(
        "/halved",
        &[(
            "let half = n / 2; let _inner",
            "let half = n + 1; let _inner",
        )],
    );
}

/// A proof that splits a lambda's binder, the lambda applied on the spot to the parameter or to a payload of it, descends on what the binder stands for, and both checkers hold it.
#[test]
fn a_proof_splitting_an_applied_lambdas_binder_descends_on_what_it_stands_for() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub def below(n: Nat) -> True =>
            ((x: Nat) => match x | 0 => True/qed() | k + 1 => below(k) end)(n);
        pub def twice(n: Nat) -> True =>
            match n
            | 0 => True/qed()
            | k + 1 => ((x: Nat) => match x | 0 => True/qed() | j + 1 => twice(j) end)(k)
            end;
        /std/print("held")
        "#,
        b"held",
    )
    .loops("/below", &[("k + 1 => below(k)", "_ + 1 => below(x)")])
    .loops("/twice", &[("twice(j)", "twice(k + 1)")]);
}

/// Two arguments that fall by turns, each rising as the other falls, end nothing, though every call hands one on smaller: `zig(1, 0)` calls `zig(0, 1)`, which calls it again. With the second handed on as it is, the first falls until the second does.
#[test]
fn a_recursion_whose_arguments_rise_and_fall_by_turns_does_not_descend() {
    control(
        r#"
        use /std/{Nat}
        def zig(x: Nat, y: Nat) -> Nat =>
            match x
            | k + 1 => zig(k, y)
            | 0 => match y | 0 => 0 | j + 1 => zig(1, j) end
            end;
        /std/print(Nat/to_str(zig(2, 3)))
        "#,
        b"0",
    )
    .loops("/zig", &[("zig(k, y)", "zig(k, y + 1)")]);
}

/// A number less a literal is below it wherever the number is not zero, however far below it the literal reaches: the guard says only that `n` is not `0`, and `1` less `2` is `0`.
#[test]
fn a_number_not_zero_is_above_itself_less_any_literal() {
    control(
        r#"
        use /std/{Nat}
        def by_twos(n: Nat) -> Nat => match n == 0 | true => 0 | false => by_twos(n - 2) end;
        /std/print(Nat/to_str(by_twos(5)))
        "#,
        b"0",
    )
    .loops("/by_twos", &[("by_twos(n - 2)", "by_twos(n - 0)")]);
}

/// The size order reads naturals. No integer is below another, so a recursion that counts one down is not shown to end, whatever guard stands around the call.
#[test]
fn a_recursion_that_counts_an_integer_down_does_not_descend() {
    control(
        r#"
        use /std/{Int, Nat}
        def down(n: Nat) -> Nat => match 0 < n | true => down(n - 1) | false => 0 end;
        /std/print(Nat/to_str(down(3)))
        "#,
        b"0",
    )
    .loops("/down", &[("(n: Nat)", "(n: Int)")]);
}

/// A call on what an arm scrutinizes descends inside the arm as it does outside it: where `n` is not zero `n - 1` is below it, and an arm on `n - 1` says which case that is and nothing of its size. Both checkers hold it, the arm's equation answering neither where it reads the call.
#[test]
fn a_descent_is_read_past_an_arm_on_the_argument_it_is_made_at() {
    let source = r#"
        use /std/{Nat}
        pub def f(n: Nat) -> Type =>
            match n == 0
            | true => Nat
            | false => match n - 1 | 0 => Nat | _ + 1 => f(n - 1) end
            end;
        def held: f(3) = 7;
        /std/print(Nat/to_str(held))
        "#;

    assert_eq!(run(source), b"7");
}

/// A proof whose first argument is smaller at every call descends however the calls permute the arguments beside it: seven permuted at two calls close to a matrix for each of their 5040 permutations, past the bound of the closure, unless the entries among them, on no cycle that shrinks, are erased first. Both checkers hold it.
#[test]
fn a_descent_beside_arguments_permuted_without_shrinking_is_held() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub def f(n: Nat, a: Nat, b: Nat, c: Nat, d: Nat, e: Nat, g: Nat, h: Nat) -> True =>
            match n
            | 0 => True/qed()
            | k + 1 => let _: True = f(k, b, c, d, e, g, h, a); f(k, b, a, c, d, e, g, h)
            end;
        /std/print("held")
        "#,
        b"held",
    )
    .loops(
        "/f",
        &[("f(k, b, a, c, d, e, g, h)", "f(n, b, a, c, d, e, g, h)")],
    );
}

/// A recursion refused for having no value is told why it is not shown to end: what going round it hands each parameter back, against that parameter alone, and a note stands at each call of it saying what the call hands each parameter of its callee, in three grades: smaller than a parameter, at most one, and of no known size. `Found` has a value, a number over 7, that the search for one does not build, and `known` answers it where a number is zero and nowhere else, so each program may write its base cases and shows no value by them.
#[test]
fn a_loop_is_named_by_what_each_call_hands_on() {
    for (written, round, calls) in [
        (
            "pub def spin(n: Nat) -> Found => spin(n);",
            "`n` comes back at most `n`",
            vec!["`spin` calls `spin` here, `n` at most `n`"],
        ),
        (
            "pub def swap(a: Nat, b: Nat) -> Found => match a | 0 => known(a) | k + 1 => swap(b, k + 2) end;",
            "`a` comes back of no known size and `b` of no known size",
            vec!["`swap` calls `swap` here, `a` at most `b` and `b` of no known size"],
        ),
        // Each call is smaller in one argument and the two composed in neither, so the circuit is both calls.
        (
            "pub def f(x: Nat, y: Nat) -> Found => match x | 0 => known(x) | p + 1 => match y | 0 => known(y) | q + 1 => let _: Found = f(p, y + 1); f(x + 1, q) end end;",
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
            use /std/Bool/{True, Holds}
            induct Found: Prop | found(n: Nat, big: Holds(7 < n)) end
            def known(n: Nat, @_: Holds(n == 0)) -> Found => Found/found(8, True/qed());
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

/// A recursion on a proof that comes round with no known size is told what a proof's size is: `Eq/subst` hands back a proof no case handed out. One that has no proof to descend on is told nothing of proofs, an equation being none.
#[test]
fn a_proof_that_comes_round_with_no_size_is_told_what_is_smaller() {
    let line = "a proof is smaller only as a case hands it out\n│  the constructor must write its type as a declared proposition";
    for (written, told) in [
        (
            "pub def fall(k: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), n: Nat, h: Deep(n)) -> False => match Eq/subst((P: Prop) => P, k(n), h) | succ(p) => fall(k, n, p) end;",
            true,
        ),
        (
            "pub def turn(n: Nat, e: Eq()(n, n)) -> False => turn(n + 1, Eq/refl());",
            false,
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Eq, Nat}
            use /std/Bool/{False}
            induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end
            ${written}
            /std/print("unreachable")
            "#,
            written,
        ));

        assert!(
            report.contains("around the calls below no argument comes back smaller: "),
            "{report}"
        );
        assert_eq!(report.contains(line), told, "{report}");
    }
}

/// A call that is itself a parameter or an index of a type is noted where it is written, as one an operation or a function takes is: `loops` calls `back` first in the type of what a function takes, an index, a record's parameter, a side of an equation, or beneath a function's call, the control.
#[test]
fn a_call_that_is_an_argument_of_a_type_is_noted_where_it_is_written() {
    for type_ in [
        "At(back(n))",
        "Box(back(n))",
        "Eq()(back(n), back(n))",
        "(x: Found) -> Both(back(n))(x)",
        "At(same(back(n)))",
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Eq}
            induct Found: Type end
            induct At: (f: Found) -> Type | at(f: Found): (f) end
            induct Both(f: Found): (g: Found) -> Type | both(g: Found): (g) end
            struct Box(f: Found): Type { n: Nat }
            def same(f: Found) -> Found => f;
            pub def loops(n: Nat) -> Found =>
                let held = (_: ${type_}) => 0;
                back(n);
            def back(n: Nat) -> Found => loops(n);
            /std/print("unreachable")
            "#,
            type_,
        ));

        assert!(
            report.contains("├─ `loops` calls `back` here, `n` at most `n`; "),
            "{type_}: {report}"
        );
    }
}

/// A circuit through two members is told from the member the refusal is of, each call in the order the circuit makes them: `ping` is refused, and its circuit starts at its call of `pong`.
#[test]
fn a_circuit_through_two_members_starts_at_the_member_refused() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{True, Holds}
        induct Found: Prop | found(n: Nat, big: Holds(7 < n)) end
        def known: Found = Found/found(8, True/qed());
        pub def ping(n: Nat, m: Nat) -> Found => pong(m, n);
        def pong(a: Nat, b: Nat) -> Found =>
            match a
            | 0 => ping(b, a)
            | _ + 1 => ping(a, b)
            end;
        /std/print("unreachable")
        "#,
    );

    assert!(
        report.contains(
            "`ping` is not shown to end\n│  no value was found of the type it answers: `Found`"
        ),
        "{report}"
    );
    assert!(
        report.contains(
            "around the calls below no argument comes back smaller: `n` comes back at most `n` and `m` at most `m`"
        ),
        "{report}"
    );
    let (_, after) = report
        .split_once("├─ `ping` calls `pong` here, `a` at most `m` and `b` at most `n`; ")
        .unwrap_or_else(|| panic!("no note at `ping`'s call: {report}"));
    assert!(
        after.contains("├─ `pong` calls `ping` here, `n` at most `b` and `m` at most `a`; "),
        "{report}"
    );
}

/// A member that reaches a sibling's loop is told of the circuit that goes round, which is the sibling's alone: `down` descends into `stay`, whose call hands `n` on.
#[test]
fn a_member_reaching_a_siblings_loop_names_the_siblings_circuit() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{True, Holds}
        induct Found: Prop | found(n: Nat, big: Holds(7 < n)) end
        def known(n: Nat, @_: Holds(n == 0)) -> Found => Found/found(8, True/qed());
        pub def down(n: Nat) -> Found => match n | 0 => known(n) | p + 1 => stay(p) end;
        def stay(n: Nat) -> Found => match n | 0 => down(0) | _ + 1 => stay(n) end;
        /std/print("unreachable")
        "#,
    );

    assert!(
        report.contains(
            "`down` is not shown to end\n│  no value was found of the type it answers: `Found`"
        ),
        "{report}"
    );
    assert!(
        report.contains("├─ `stay` calls `stay` here, `n` at most `n`; "),
        "{report}"
    );
    assert!(!report.contains("`down` calls"), "{report}");
}

/// A call that hands on what a `match` nothing decides answers is told so and what to write, the `match` written in its argument or behind a definition's name. Written in each arm, the recursion ends. An argument of no known size that is no `match` is told nothing of one.
#[test]
fn a_match_handed_on_is_told_with_what_to_write() {
    let over = |call: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{True, Holds}
            induct Found: Prop | found(n: Nat, big: Holds(7 < n)) end
            def known(n: Nat, @_: Holds(n == 0)) -> Found => Found/found(8, True/qed());
            def half(k: Nat, big: Bool) -> Nat => match big | true => k | false => k / 2 end;
            pub def go(n: Nat, big: Bool) -> Found => match n | 0 => known(n) | k + 1 => ${call} end;
            /std/print("ok")
            "#,
            call
        )
    };
    let remedy = "a value a `match` chooses has no known size\n│  write the call in each arm of that `match`";
    for (call, chosen) in [
        ("go(match big | true => k | false => k / 2 end, big)", true),
        ("go(half(k, big), big)", true),
        ("go(n + 1, big)", false),
    ] {
        let report = error(&over(call));
        let size = match chosen {
            true => "of a size a `match` chooses",
            false => "of no known size",
        };

        assert!(
            report.contains(&format!(
                "├─ `go` calls `go` here, `n` {size} and `big` at most `big`; "
            )),
            "{report}"
        );
        assert_eq!(report.contains(remedy), chosen, "{report}");
    }
    assert_eq!(
        run(&over(
            "match big | true => go(k, big) | false => go(k / 2, big) end"
        )),
        b"ok"
    );
}
