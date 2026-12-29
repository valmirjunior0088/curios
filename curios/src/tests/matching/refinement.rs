//! What an arm learns from a guard: the dual its false arm proves, a bound its strict order is, and the definition the guard answers.

use {crate::test_support::*, curios_common::fill};

// A refinement on an operator of `Bool` reaches every spelling of the scrutinee that reduces to it. `x && g(7)` is the scrutinee; the occurrence is spelled `x && h(7)`, with `h` a different function folding to the same `true`, so the written key misses. Each is stuck at the match on `x` that `/std`'s `and` is, whose arms are `g(7)` and `h(7)` as written, so the two are one by conversion alone, which each checker's `refined_reduct` asks.
//
// Two occurrences, two routes to that match. `x && h(7)` arrives at each reducer as the witness projection the scrutinee was written as, and `Bool/and(x, h(7))` as a call of the definition.
//
// Both checkers run this.
#[test]
fn a_boolean_refinement_reaches_an_occurrence_spelled_differently_on_its_right() {
    let source = r#"
        use /std/{Eq, Bool, Nat, Str}

        def g(n : Nat) -> Bool => n == 7;
        def h(n : Nat) -> Bool => n == 7;

        def refined(x : Bool) -> Str =>
            match x && g(7)
            | true =>
                let p : Eq()(x && h(7), true) = Eq/refl();
                let q : Eq()(Bool/and(x, h(7)), true) = Eq/refl();
                "refined"
            | false => "unrefined"
            end;

        /std/print(refined(true))
        "#;

    assert_eq!(run(source), b"refined");
}

/// An operator a match is on is that match's case where it is written again, and is not worked out to learn it, as a call of the program's own function is not: `even(100000000, 0)` counts to its first argument, which no budget covers. Nor does a value that is a test of itself go round by one, `p.0` being a match on `q.0 == b` where `p` and `q` are one.
#[test]
fn an_operator_a_match_is_on_is_its_case_and_is_not_worked_out() {
    let own = "def own(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;";
    for (own, guard) in [
        ("", "even(100000000, 0) && y"),
        ("", "even(100000000, 0) == y"),
        (own, "own(even(100000000, 0), y)"),
    ] {
        let program = |claim: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, Eq, Io}
                def even(n: Nat, a: Nat) -> Bool => match n | 0 => a % 2 == 0 | k + 1 => even(k, a + 1) end;
                ${own}
                def at(y: Bool) -> Nat =>
                    match ${guard}
                    | false => 0
                    | true => let _p: Eq()(${guard}, ${claim}) = Eq/refl(); 1
                    end;
                Io/pure(())
                "#,
                own,
                guard,
                claim
            )
        };
        typecheck(&program("true"))
            .unwrap_or_else(|error| panic!("{guard} is the match's case: {error}"));
        let refusal = error(&program("false"));
        assert!(refusal.contains("type mismatch"), "{guard}: {refusal}");
    }

    let program = |claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq, Io}
            def round(p: {Bool, Nat}, q: {Bool, Nat}, b: Bool, a: Eq()(p.0, match q.0 == b | true => true | false => false end), c: Eq()(p, q)) -> Nat =>
                match a | refl() => match q.0 == b | false => 0 | true => match c | refl() =>
                    let _p: Eq()(p.0, ${claim}) = Eq/refl(); 1 end end end;
            Io/pure(())
            "#,
            claim
        )
    };
    typecheck(&program("true")).expect("`p.0` is `true` by `==`");
    let refusal = error(&program("false"));
    assert!(refusal.contains("type mismatch"), "{refusal}");
}

/// An operator matched on is still worked out where a hole born outside the match is checked: `v` fills `@a` from inside an arm of `match k + 1`, and is held to `Bool` where `@a` was born, where `F(k + 1)` is `Bool` by `k + 1` being a successor.
#[test]
fn an_operator_matched_on_is_worked_out_where_a_hole_outside_is_checked() {
    let program = |given: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq, Io}
            def F(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => Bool end;
            def seen(@a: Bool, p: Eq()(a, a)) -> Nat => 1;
            def at(k: Nat, v: F(${given}), e: Eq(@Bool)(v, v)) -> Nat =>
                seen(match k + 1 | 0 => e | _ + 1 => e end);
            Io/pure(())
            "#,
            given
        )
    };
    typecheck(&program("k + 1")).expect("`F(k + 1)` is `Bool`");
    let refusal = error(&program("k"));
    assert!(refusal.contains("type mismatch"), "{refusal}");
}

// The false arm of `n < m` is the fact `m <= n`, read the other way. The arm records its equation on the guard as written and neither checker reads the dual off it: the prover writes it, `/std/Nat/linear/le_of_not` over the arm's own fact.
#[test]
fn the_false_arm_of_a_comparison_proves_its_dual() {
    let source = r#"
        use /std/{Nat, Option, prove}
        use /std/Bool/{Holds}

        def at_least(n : Nat, m : Nat) -> Option(Holds(m <= n)) =>
            match n < m
            | true => Option/none()
            | false => Option/some(prove())
            end;

        def shown(n : Nat, m : Nat) -> Nat =>
            match at_least(n, m) | some(_) => n | none() => m end;

        /std/print(Nat/to_str(shown(7, 3)))
        "#;
    assert_eq!(run(source), b"7");
}

// The false arm of an order proves the strict order it negates, which is a `<=` of the successor. The false arm of `n <= 4` is the fact `4 < n`, spelled `5 <= n` as every strict order is, and the prover writes it from the guard that failed, at `Nat` and at `Int`. `/std/Str/Valid`'s decoder narrows a quotient's range this way.
#[test]
fn the_false_arm_of_an_order_proves_the_successor_bound_it_negates() {
    let source = r#"
        use /std/{Nat, Int, Option, prove}
        use /std/Bool/{Holds}

        def above(n : Nat) -> Option(Holds(5 <= n)) =>
            match n <= 4
            | true => Option/none()
            | false => Option/some(prove())
            end;

        def below(i : Int) -> Option(Holds(i <= +4)) =>
            match +5 <= i
            | true => Option/none()
            | false => Option/some(prove())
            end;

        def shown(n : Nat, i : Int) -> Nat =>
            match above(n)
            | some(_) => match below(i) | some(_) => n | none() => 0 end
            | none() => 0
            end;

        /std/print(Nat/to_str(shown(7, +3)))
        "#;
    assert_eq!(run(source), b"7");
}

// A zero check proves the order it rules out, and an order check the zero it rules out: at `Nat` the false arm of `n == 0` is the fact `0 < n`, and the true arm of `0 < n` is the fact `n != 0`, each proved from the arm's own fact and a natural being at least zero.
#[test]
fn a_zero_check_and_the_order_it_rules_out_prove_each_other() {
    let source = r#"
        use /std/{Nat, Option, prove}
        use /std/Bool/{Holds}

        def positive(n : Nat) -> Option(Holds(0 < n)) =>
            match n == 0
            | true => Option/none()
            | false => Option/some(prove())
            end;

        def apart(n : Nat) -> Option(Holds(n != 0)) =>
            match 0 < n
            | true => Option/some(prove())
            | false => Option/none()
            end;

        def shown(n : Nat) -> Nat =>
            match positive(n)
            | some(_) => match apart(n) | some(_) => n | none() => 0 end
            | none() => 0
            end;

        /std/print(Nat/to_str(shown(7)))
        "#;
    assert_eq!(run(source), b"7");
}

// The control: one step past the dual is another fact. `n <= 4` failing leaves `n` at 5, so `6 <= n` does not follow, and the prover says so.
#[test]
fn the_false_arm_of_a_comparison_proves_nothing_one_step_past_its_dual() {
    let source = r#"
        use /std/{Nat, Option, prove}
        use /std/Bool/{Holds}

        def past(n : Nat) -> Option(Holds(6 <= n)) =>
            match n <= 4
            | true => Option/none()
            | false => Option/some(prove())
            end;

        def shown(n : Nat) -> Nat => match past(n) | some(_) => n | none() => 0 end;

        /std/print(Nat/to_str(shown(7)))
        "#;
    let message = error(source);
    assert!(
        message.contains("undischarged bound") && message.contains("6 <= n"),
        "the prover wrote a fact one step past the guard's dual:\n{message}"
    );
}

// A guard answers its own definition one unfolding down. `small(k)` is `k < 10` by definition, so the arm's hypothesis `Holds(k < 10)` is the guard itself, and each checker answers it from the guard's reduced spelling, where comparing keys only as written, with their arguments reduced and their heads never opened, would refuse it. Certifying is what asserts the two agree.
#[test]
fn a_guard_answers_its_definition_one_unfolding_down() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def small(n : Nat) -> Bool => n < 10;

        def below(k : Nat) -> Nat =>
            match small(k)
            | true => let _p : Holds(k < 10) = True/qed(); k
            | false => 10
            end;

        /std/print(Nat/to_str(below(3)))
        "#;
    assert_eq!(run(source), b"3");
}

// The same unfolding met late: a struct literal whose parameter is inferred checks its fields before the parameter is known, so the proof's check parks on a metavariable already unfolded past the guard's head, and is retried as `k < 10` once the parameter is solved. Writing `Below(k) { … }` would avoid the unfolding this pins.
#[test]
fn a_field_checked_before_its_struct_parameter_is_inferred_meets_the_guard() {
    let source = r#"
        use /std/{Nat, Bool, Option}
        use /std/Bool/{True, Holds}

        def small(n : Nat) -> Bool => n < 10;

        struct Below(k : Nat) : pub Type {
            value : Nat,
            proof : Holds(small(k)),
        }

        def below(k : Nat) -> Option(Below(k)) =>
            match small(k)
            | true => Option/some(Below { value = k, proof = True/qed() })
            | false => Option/none()
            end;

        /std/print(Nat/to_str(Option/unwrap_or(Option/map(below(3), (b) => b.value), 10)))
        "#;
    assert_eq!(run(source), b"3");
}

// A guard whose definition unfolds to a `match` rather than a comparison — a range check written as one — answers the same `match` reached through another definition. The reduced spellings are compared as terms, so the two bodies must agree even in the result their `match` states, which two definitions elaborated alike do.
#[test]
fn a_guard_whose_definition_is_a_match_answers_that_match() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def between(n : Nat) -> Bool =>
            match n >= 3 | true => n <= 9 | false => false end;

        def also_between(n : Nat) -> Bool =>
            match n >= 3 | true => n <= 9 | false => false end;

        def inside(k : Nat) -> Nat =>
            match between(k)
            | true => let _p : Holds(also_between(k)) = True/qed(); k
            | false => 0
            end;

        /std/print(Nat/to_str(inside(5)))
        "#;
    assert_eq!(run(source), b"5");
}

// The `match` a guard's definition unfolds to and a call of that definition meet whichever is the scrutinee: each checker reads a call it keeps at the stuck `match` its unfolding is, at the probe and at the equation's reduced spelling alike, so the two are one term to the equation, as they are to conversion.
const WRITTEN_OUT: &str = r#"
    use /std/{Nat, Bool}
    use /std/Bool/{True, Holds}

    def zero(n : Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
    def positive(n : Nat) -> Bool => match n | 0 => false | _ + 1 => true end;

    def through_the_call(k : Nat) -> Nat =>
        match (match k | 0 => true | _ + 1 => false end)
        | true => let _p : Holds(zero(k)) = True/qed(); 7
        | false => 1
        end;

    def through_the_match(k : Nat) -> Nat =>
        match zero(k)
        | true => let _p : Holds(match k | 0 => true | _ + 1 => false end) = True/qed(); 7
        | false => 1
        end;

    /std/print(Nat/to_str(through_the_call(0) + through_the_match(0)))
    "#;

// A scrutinee written out as a `match` answers a call that unfolds to it, and a call as the scrutinee answers its unfolding written out. The controls put another definition on the call's side, whose `match` states the other result, and are refused.
#[test]
fn a_guard_and_the_match_its_definition_unfolds_to_answer_each_other() {
    assert_eq!(run(WRITTEN_OUT), b"14");
    for (written, control) in [
        ("Holds(zero(k))", "Holds(positive(k))"),
        ("match zero(k)", "match positive(k)"),
    ] {
        assert_eq!(WRITTEN_OUT.matches(written).count(), 1);
        let message = error(&WRITTEN_OUT.replacen(written, control, 1));
        assert!(
            message.contains("type mismatch"),
            "the equation answered another definition's call:\n{message}"
        );
    }
}

// A recursion's call is answered by a guard written as the `match` it is stuck at: its own, and one three calls further on, which the run goes past. The control claims it of the recursion that starts from the other value, and is refused.
#[test]
fn a_guard_answers_a_recursions_call_at_the_match_it_is_stuck_at() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def even(n : Nat) -> Bool => match n | 0 => true | j + 1 => Bool/not(even(j)) end;
        def odd(n : Nat) -> Bool => match n | 0 => false | j + 1 => Bool/not(odd(j)) end;
        def after(m : Nat, n : Nat) -> Bool =>
            match m
            | 0 => match n | 0 => true | _ + 1 => false end
            | l + 1 => after(l, n)
            end;

        def its_own(k : Nat) -> Nat =>
            match (match k | 0 => true | j + 1 => Bool/not(even(j)) end)
            | true => let _p : Holds(even(k)) = True/qed(); 7
            | false => 1
            end;

        def further_on(k : Nat) -> Nat =>
            match (match k | 0 => true | _ + 1 => false end)
            | true => let _p : Holds(after(3, k)) = True/qed(); 7
            | false => 1
            end;

        /std/print(Nat/to_str(its_own(0) + further_on(0)))
        "#;
    assert_eq!(run(source), b"14");

    assert_eq!(source.matches("Holds(even(k))").count(), 1);
    let message = error(&source.replacen("Holds(even(k))", "Holds(odd(k))", 1));
    assert!(
        message.contains("type mismatch"),
        "the equation answered another recursion's call:\n{message}"
    );
}

/// A guard on a recursion's call answers another recursion's that comes to the one comparison, or to the one call of a parameter: one of the same body, one of another body, one the guard goes through, the other of a pair that call each other, and one handed the predicate. The control claims each of them false.
#[test]
fn a_guard_on_a_recursions_call_answers_another_that_comes_to_one_comparison() {
    for (guard, claimed) in [
        ("small(3, n)", "tiny(3, n)"),
        ("small(3, n)", "count(n, 2)"),
        ("via(1, n)", "small(2, n)"),
        ("ev(3, n)", "od(2, n)"),
        ("read(3, p, n)", "seen(3, p, n)"),
    ] {
        let program = |claim: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool}
                use /std/Bool/{True, Holds}
                def small(m: Nat, n: Nat) -> Bool => match m | 0 => n < 5 | l + 1 => small(l, n) end;
                def tiny(m: Nat, n: Nat) -> Bool => match m | 0 => n < 5 | l + 1 => tiny(l, n) end;
                def count(n: Nat, m: Nat) -> Bool => match m | 0 => n < 5 | l + 1 => count(n, l) end;
                def via(m: Nat, n: Nat) -> Bool => match m | 0 => small(2, n) | l + 1 => via(l, n) end;
                def ev(m: Nat, n: Nat) -> Bool => match m | 0 => n < 5 | l + 1 => od(l, n) end;
                def od(m: Nat, n: Nat) -> Bool => match m | 0 => n < 5 | l + 1 => ev(l, n) end;
                def read(m: Nat, p: (Nat) -> Bool, n: Nat) -> Bool => match m | 0 => p(n) | l + 1 => read(l, p, n) end;
                def seen(m: Nat, p: (Nat) -> Bool, n: Nat) -> Bool => match m | 0 => p(n) | l + 1 => seen(l, p, n) end;
                def f(p: (Nat) -> Bool, n: Nat) -> Nat =>
                    match ${guard} | true => let _: Holds(${claim}) = True/qed(); 1 | false => 0 end;
                /std/print("ok")
                "#,
                guard,
                claim
            )
        };

        assert_eq!(typecheck(&program(claimed)), Ok(()), "{guard}: {claimed}");
        let refused = typecheck(&program(&format!("Bool/not({claimed})")))
            .expect_err("the guard holds, so the claim does");
        assert!(refused.contains("type mismatch"), "{refused}");
    }
}

/// An arm on a recursion's call reads every spelling of that call by its own equation, ahead of one recorded outside it. Under an arm that takes for `true` the `match` that `after(3, k)` is stuck at, one that takes `after(3, k)` for `false` knows `after(2, k)` to be `false`, and is refused the claim that it holds. No value reaches the inner arm.
#[test]
fn an_arm_on_a_recursions_call_reads_it_by_its_own_equation() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def after(m : Nat, n : Nat) -> Bool =>
            match m
            | 0 => match n | 0 => true | _ + 1 => false end
            | l + 1 => after(l, n)
            end;

        def f(k : Nat) -> Nat =>
            match (match k | 0 => true | _ + 1 => false end)
            | true =>
                match after(3, k)
                | true => 0
                | false => let _p : Holds(Bool/not(after(2, k))) = True/qed(); 1
                end
            | false => 2
            end;

        /std/print(Nat/to_str(f(0) + f(1)))
        "#;
    assert_eq!(run(source), b"2");

    let claimed = "Holds(Bool/not(after(2, k)))";
    assert_eq!(source.matches(claimed).count(), 1);
    let message = error(&source.replacen(claimed, "Holds(after(2, k))", 1));
    assert!(
        message.contains("type mismatch"),
        "an equation recorded outside the arm answered first:\n{message}"
    );
}

// A strict guard decides the bound of its successor. `List/slice`'s precondition is `s + l <= len`, so slicing one element at `i` asks for `i + 1 <= len(l)`, while the guard a program writes to establish it is `i < len(l)`, which `/std` defines as that `<=` — one term once reduced, so a bound discharges without the author having to spell the comparison the way the standard library's signature happens to.
//
// It certifies, which is the half that matters: both checkers meet the guard's reduct at the bound.
#[test]
fn a_strict_guard_discharges_the_bound_of_its_successor() {
    let source = r#"
        use /std/{Nat, List}

        def one_at(@T : Type, l : List(T), i : Nat) -> List(T) =>
            match i < List/length(l)
            | false => []
            | true => List/slice(l, i, 1)
            end;

        /std/print(Nat/to_str(List/length(one_at([1, 2, 3], 1))))
        "#;
    assert_eq!(run(source), b"1");
}

// The other direction, where the guard is the `<=` and the bound the `<`: `List/get` asks for `i < len(l)`, and a program that established `i + 1 <= len(l)` has proved it, the one being the other's spelling.
#[test]
fn a_bound_below_a_length_is_decided_by_the_successor_guard() {
    let source = r#"
        use /std/{Nat, List, Option}

        def get_at(@T : Type, l : List(T), i : Nat) -> Option(T) =>
            match i + 1 <= List/length(l)
            | false => Option/none()
            | true => Option/some(List/get(l, i))
            end;

        def shown(l : List(Nat), i : Nat) -> Nat =>
            match get_at(l, i) | some(x) => x | none() => 0 end;

        /std/print(Nat/to_str(shown([4, 5, 6], 2)))
        "#;
    assert_eq!(run(source), b"6");
}

/// An arm's equation answers a call at other levels only where the two calls may be one. Under a match on `g(n)`, a line that puts a second `g(n)` over the first's levels keeps the two apart, and what is asked of the second below it is read by the call itself: two functions of one body agree on it, as they do without the line, and what is not so of it is refused as that.
#[test]
fn an_equation_answers_no_call_a_line_above_keeps_at_other_levels() {
    let source = |lines: [&str; 2]| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Code: pub Type
            | code(t: Type)
            end
            struct At(A: Type, a: A): pub Type { b: A }
            def g(n: Nat) -> Code => match n | 0 => Code/code(Nat) | _ + 1 => Code/code(Nat) end;
            def size(c: Code) -> Nat => match c | code(_) => 1 end;
            def count(c: Code) -> Nat => match c | code(_) => 1 end;
            def f(n: Nat) -> Nat =>
                match g(n)
                | code(t) =>
                    let y: Code = g(n);
                    ${lines}
                    0
                end;
            /std/print("ok")
            "#,
            lines = lines.join(" ")
        )
    };
    let over = "let _: (Eq()(y, Code/code(At(Type, t)))) -> Nat = (_) => 0;";

    for line in ["", over] {
        // The line stands by itself, so what is refused below it is refused for the claim.
        for claim in ["", "let _: Eq()(size(y), count(y)) = Eq/refl();"] {
            typecheck(&source([line, claim]))
                .unwrap_or_else(|error| panic!("{line} {claim}: {error}"));
        }
        let refusal = error(&source([line, "let _: Eq()(size(y), 3) = Eq/refl();"]));
        assert!(refusal.contains("type mismatch"), "{line}: {refusal}");
    }
}

/// Two calls a comparison made one before it failed are two again below it, so what is asked there is answered as if the comparison had not been written: `size(y)` is told apart from `1` where a line puts `y` over the levels of the match, with a line above that joined the two and then compared `1` with `2`, and without it.
#[test]
fn a_call_joined_by_a_comparison_that_failed_is_told_apart_below_it() {
    let source = |lines: [&str; 3]| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Code: pub Type
            | code(t: Type)
            end
            struct At(A: Type, a: A): pub Type { b: A }
            def g(n: Nat) -> Code => match n | 0 => Code/code(Nat) | _ + 1 => Code/code(Nat) end;
            def size(c: Code) -> Nat => match c | code(_) => 1 end;
            def h(@A: Type, a: Nat, b: Nat, v: A) -> Nat => 0;
            def f(n: Nat) -> Nat =>
                let x = g(n);
                match x
                | code(t) =>
                    let y = g(n);
                    ${lines}
                    0
                end;
            /std/print("ok")
            "#,
            lines = lines.join(" ")
        )
    };
    let failed = "let _: Eq()(h(size(y), 1, y), h(1, 2, x)) = Eq/refl();";
    let over = "let _: (Eq()(y, Code/code(At(Type, t)))) -> Nat = (_) => 0;";
    let claim = "let _: Eq()(size(y), 1) = Eq/refl();";

    for lines in [["", "", claim], [failed, "", claim], [failed, over, ""]] {
        typecheck(&source(lines)).unwrap_or_else(|error| panic!("{lines:?}: {error}"));
    }
    for first in ["", failed] {
        let refusal = error(&source([first, over, claim]));
        assert!(refusal.contains("type mismatch"), "{first}: {refusal}");
    }
}

/// Whether a binder is a proof is what the arm in force says of its type: `F(g(u) == 0)` is a proposition where `g(u) == 0` is `true`, so there a match on `w(h1)` answers `w(h)`, whatever was asked of `h` in the arm where it is `false`, which no value reaches. What the match does not say is refused.
#[test]
fn a_binder_is_a_proof_by_what_the_arm_in_force_says_of_its_type() {
    let source = |first: &str, claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            def Kind(b: Bool) -> Type => match b | true => Prop | false => Type end;
            def f(F: (b: Bool) -> Kind(b), g: (Nat) -> Nat, u: Nat) -> Nat =>
                match g(u)
                | 0 =>
                    let go(w: (F(g(u) == 0)) -> Nat, h: F(g(u) == 0), h1: F(g(u) == 0)) -> Nat =>
                        match g(u) == 0
                        | false => ${first}
                        | true =>
                            match w(h1)
                            | 4 => let _: Eq()(w(h), ${claim}) = Eq/refl(); 1
                            | _ => 0
                            end
                        end;
                    1
                | _ + 1 => 0
                end;
            /std/print("ok")
            "#,
            first,
            claim
        )
    };

    for first in ["0", "let _: Eq()(w(h) + 0, w(h)) = Eq/refl(); 0"] {
        typecheck(&source(first, "4")).unwrap_or_else(|error| panic!("{first}: {error}"));
        typecheck(&source(first, "5")).expect_err("the match says `4`");
    }
}

/// A goal left in a text that its second matches computed would mend is what is reported, and not what the text was refused for as it is written.
#[test]
fn a_goal_in_a_text_mended_by_its_second_matches_computed_is_reported() {
    let program = |answer: &str| {
        fill!(
            r#"
            use /std/{Nat, Option, Eq}
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def again(n: Nat) -> Option(Nat) => Option/some(n);
            def both(n: Nat) -> Nat =>
                match wrap(n)
                | none() => 0
                | some(w) =>
                    match again(n)
                    | none() => 0
                    | some(u) =>
                        let _: Eq()(w, u) = Eq/refl();
                        let x: Nat = ${answer};
                        x
                    end
                end;
            /std/print(Nat/to_str(both(1)))
            "#,
            answer
        )
    };

    assert_eq!(run(&program("u")), b"1");
    let report = error(&program("?"));
    assert!(
        report.contains("└─ [goal]") && !report.contains("type mismatch"),
        "{report}"
    );
}

/// What a second match's names are one with is read by computing alone, whichever of its arms are written: the match is written at the case its scrutinee comes to once the declaration that holds it is refused. So it is in a declaration, in a recursion that ends and in a program's entry, for a claim and for a type that reads the value. One refused either way is told as it was written, by the names its author gave.
#[test]
fn a_refused_text_is_attempted_again_with_its_second_matches_computed() {
    let program = |text: &str| {
        fill!(
            r#"
            use /std/{Nat, Option, Eq}
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def again(n: Nat) -> Option(Nat) => Option/some(n);
            induct Of: (Nat) -> Type | of(n: Nat): (n) end
            def read(n: Nat, _of: Of(n)) -> Nat => 1;
            def use_(f: (n: Nat) -> Nat) -> Nat => f(1);
            ${text}
            "#,
            text
        )
    };
    let named = "match wrap(n) | none() => 0 | some(y) => let _: Eq()(y, THAT) = Eq/refl(); y end";
    let twice = "match wrap(n) | none() => 0 | some(w) => match again(n) | none() => 0 | some(u) => let _: Eq()(w, THAT) = Eq/refl(); u end end";
    let typed = "match wrap(n) | none() => 0 | some(y) => read(THAT, Of/of(y)) end";
    let places = [
        "def f(n: Nat) -> Nat => TEXT; /std/print(Nat/to_str(f(1)))",
        "def f(n: Nat, m: Nat) -> Nat => match m | 0 => 0 | k + 1 => f(n, k) + TEXT end; /std/print(Nat/to_str(f(1, 1)))",
        "/std/print(Nat/to_str(use_((n) => TEXT)))",
    ];

    for place in places {
        for (text, holds, fails, told) in [
            (named, "n", "n + 1", "`y`"),
            (twice, "u", "u + 1", "`w`"),
            (typed, "n", "n + 1", "`Of(y)`"),
        ] {
            let at = |that: &str| program(&place.replace("TEXT", &text.replace("THAT", that)));
            assert_eq!(run(&at(holds)), b"1", "{place}: {text}");
            let refusal = error(&at(fails));
            assert!(refusal.contains("type mismatch"), "{place}: {refusal}");
            assert!(refusal.contains(told), "{place}: {refusal}");
        }
    }
}

/// Two matches on one value name it twice, and every spelling of the value is one with every other by computing alone, whichever of the two names it is spelled by and whichever match stands outside. A value that is another is refused.
#[test]
fn two_names_for_one_value_are_one_with_every_spelling_of_it() {
    let boxed = (
        "match wrap(n) | none() => 0 | some(w) => match again(n) | none() => 0 | some(u) => ARM end end",
        vec![
            "Option/some(w)",
            "Option/some(u)",
            "Option/some(n)",
            "wrap(n)",
            "again(n)",
        ],
        "Option/some(m)",
    );
    let counted = (
        "match n / 2 | 0 => 0 | w + 1 => match half(n) | 0 => 0 | u + 1 => ARM end end",
        vec!["w + 1", "u + 1", "n / 2", "half(n)"],
        "u + 2",
    );

    for (arms, spellings, other) in [boxed, counted] {
        let program = |left: &str, right: &str| {
            let body = arms.replace(
                "ARM",
                &format!("let _: Eq()({left}, {right}) = Eq/refl(); 1"),
            );

            fill!(
                r#"
                use /std/{Nat, Option, Eq}
                def wrap(n: Nat) -> Option(Nat) => Option/some(n);
                def again(n: Nat) -> Option(Nat) => Option/some(n);
                def half(n: Nat) -> Nat => n / 2;
                def f(n: Nat, m: Nat) -> Nat => ${body};
                /std/print("")
                "#,
                body
            )
        };

        for left in &spellings {
            for right in &spellings {
                assert_eq!(
                    typecheck(&program(left, right)),
                    Ok(()),
                    "{left} and {right}"
                );
            }
            let refusal = error(&program(left, other));
            assert!(
                refusal.contains("type mismatch"),
                "{left} and {other}: {refusal}"
            );
        }
    }
}

// A guard over a computed value answers a bound over what a match on that value binds: `n / 2 < 10` is `k < 9` where `n / 2` is `k + 1`. It is answered whatever else the arm asks and in whichever order, a bound over `n` alone among it, and a bound the guard does not state is refused.
#[test]
fn a_guard_over_a_value_bounds_what_a_match_on_the_value_binds() {
    let program = |arm: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def row(n: Nat) -> Nat =>
                match n < 50
                | true =>
                    match n / 2 < 10
                    | true => match n / 2 | 0 => 0 | k + 1 => ${arm} end
                    | false => 100
                    end
                | false => 200
                end;
            /std/print(Nat/to_str(row(15) + row(40)))
            "#,
            arm
        )
    };

    for arm in [
        "told(k < 9)",
        "told(k < 9) + told(n <= 49) - 1",
        "told(n <= 49) + told(k < 9) - 1",
    ] {
        assert_eq!(run(&program(arm)), b"101", "{arm}");
    }
    assert!(error(&program("told(k < 8)")).contains("undischarged bound"));
}

/// Beside a proof of what a field is, a guard answers a claim by computing through a binder an arm inside it brings in, as it does beside none. `f(n) <= 9` is `k + 1 <= 9` where `f(n)` is `k + 1`, and a claim of it by `Eq/refl()` stands outside an arm that matches a proof of `u.1` being a list's length and one more, after that arm and inside it. A claim the guard does not state is refused there, and so is a bound.
#[test]
fn beside_a_proof_of_a_field_a_guard_answers_a_claim_through_a_binder_brought_in() {
    let program = |arm: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Eq}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def read(f: (Nat) -> Nat, n: Nat, table: List(Nat), u: {List(Nat), Nat}, e: Eq()(u.1, List/length(table) + 1)) -> Nat =>
                match f(n) <= 9
                | true => match f(n) | 0 => 0 | k + 1 => ${arm} end
                | false => 0
                end;
            /std/print(Nat/to_str(read((x) => x, 4, [], ([], 1), Eq/refl())))
            "#,
            arm
        )
    };
    let claim = "let _: Eq()(k + 1 <= 9, true) = Eq/refl();";

    for arm in [
        format!("{claim} 1"),
        format!("let w: Nat = match e | refl() => 0 end; {claim} 1 + w"),
        "match e | refl() => told(k + 1 <= 9) end".to_owned(),
        format!("match e | refl() => {claim} 1 end"),
        format!("{claim} match e | refl() => {claim} 1 end"),
    ] {
        assert_eq!(run(&program(&arm)), b"1", "{arm}");
    }

    let past = "let _: Eq()(k + 1 <= 8, true) = Eq/refl();";
    for arm in [
        format!("match e | refl() => {past} 1 end"),
        format!("{claim} match e | refl() => {past} 1 end"),
    ] {
        let refused = error(&program(&arm));
        assert!(
            refused.contains("type mismatch") && !refused.contains("certifier refusal"),
            "{arm}: {refused}"
        );
    }
    assert!(
        error(&program("match e | refl() => told(k + 1 <= 8) end")).contains("undischarged bound")
    );
}

/// A case of a type over a parameter is an arm's own, though every such case names the parameter. In a function over `A`, inside a match on an `Option(A)` and one on a call handed a `List(A)`, `f(n) <= 9` still answers `k + 1 <= 9` where `f(n)` is `k + 1`, as it does over `Nat`, and the claim the guard does not state is refused.
#[test]
fn a_case_of_a_type_over_a_parameter_is_an_arms_own() {
    let program = |bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, Option, List}
            def first(@A: Type, xs: List(A)) -> Option(A) =>
                match xs | [] => Option/none() | [a, .._] => Option/some(a) end;
            def read(@A: Type, f: (Nat) -> Nat, g: (Nat) -> Option(A), xs: List(A), n: Nat) -> Nat =>
                match g(n)
                | none() => 0
                | some(_) =>
                    match first(xs)
                    | none() => 0
                    | some(_) =>
                        match f(n) <= 9
                        | true => match f(n) | 0 => 0 | k + 1 => let _: Eq()(k + 1 <= ${bound}, true) = Eq/refl(); k end
                        | false => 0
                        end
                    end
                end;
            /std/print(Nat/to_str(read((x) => x, (x) => Option/some(x), [1], 3)))
            "#,
            bound
        )
    };

    assert_eq!(run(&program("9")), b"2");
    let refused = error(&program("8"));
    assert!(refused.contains("type mismatch"), "{refused}");
}

/// A constructor's call inside the value a matched proof hands is read as the value it builds. `e` equates a field of `u` with `Option/some` of a pair that holds another `Option/some(x)`: where the equation is recorded the outer is a constructed value and the inner still a call of its constructor's definition, handed the function's type `A`, which the match on `first(xs)` names before it. The fact is a pattern over `x` all the same, so `f(n) <= 9` answers `k + 1 <= 9` through the binder the arm inside it brings in, and the claim the guard does not state is refused.
#[test]
fn a_constructors_call_in_a_matched_fact_is_read_as_the_value_it_builds() {
    let program = |bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, Option, List}
            def first(@A: Type, xs: List(A)) -> Option(A) =>
                match xs | [] => Option/none() | [a, .._] => Option/some(a) end;
            def read(
                @A: Type,
                f: (Nat) -> Nat,
                xs: List(A),
                x: A,
                n: Nat,
                u: {Option({Option(A), Nat}), Nat},
                e: Eq()(u.0, Option/some((Option/some(x), 3))),
            ) -> Nat =>
                match first(xs)
                | none() => 0
                | some(_) =>
                    match e
                    | refl() =>
                        match f(n) <= 9
                        | true => match f(n) | 0 => 0 | k + 1 => let _: Eq()(k + 1 <= ${bound}, true) = Eq/refl(); k end
                        | false => 0
                        end
                    end
                end;
            /std/print(Nat/to_str(read((x) => x, [7], 7, 3, (Option/some((Option/some(7), 3)), 0), Eq/refl())))
            "#,
            bound
        )
    };

    assert_eq!(run(&program("9")), b"2");
    let refused = error(&program("8"));
    assert!(refused.contains("type mismatch"), "{refused}");
}

/// What an arm's equations answer a term with does not follow what was claimed before it. Under two matches on `mk(p, n)` and `mk(q, n)`, which are one value, `bare(n)` is the inner match's case, alone and after a claim over `p` that is put to the outer match's equation and to no other. The value at another number is refused in both places.
#[test]
fn a_term_is_answered_alike_whatever_was_claimed_before_it() {
    let program = |before: &str, number: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct T: Type | d() | c(u: {}, n: Nat) end
            def mk(u: {}, n: Nat) -> T => T/c(u, n);
            def bare(n: Nat) -> T => T/c((), n);
            def keep(t: T) -> T => t;
            def f(p: {}, q: {}, n: Nat) -> Nat =>
                match mk(p, n)
                | d() => 0
                | c(_, _) =>
                    match mk(q, n)
                    | d() => 0
                    | c(b, u) =>
                        ${before}
                        let _: Eq()(bare(n), T/c(b, ${number})) = Eq/refl();
                        1
                    end
                end;
            let _keep = keep;
            /std/print("")
            "#,
            before,
            number
        )
    };

    for before in ["", "let _: Eq()(T/c(p, 5), keep(T/c(p, 5))) = Eq/refl();"] {
        assert_eq!(typecheck(&program(before, "u")), Ok(()), "after `{before}`");
        let refusal = error(&program(before, "u + 1"));
        assert!(
            refusal.contains("type mismatch"),
            "after `{before}`: {refusal}"
        );
    }
}

// **A guard answers its own term, not a second fact.** A probe looks up a guard's term and decides no proposition, so a bound the guards do not imply stays stuck — `i < n` and `len(l) == n * k` bound `i * k + k` by `len(l)` and say nothing of `i * k + k + 1`. A bound they do imply through arithmetic is the procedure that proves a bound from the facts in scope, which `tests::bounds` holds: its grid fills `i * k + k <= len(l)` from these two guards by a product.
#[test]
fn a_bound_the_guards_do_not_imply_is_still_stuck() {
    let source = r#"
        use /std/{Nat, List}

        def chunk(@T : Type, n : Nat, k : Nat, l : List(T), i : Nat) -> List(T) =>
            match i < n
            | false => []
            | true =>
                match List/length(l) == n * k
                | false => []
                | true => List/slice(l, i * k + 1, k)
                end
            end;

        /std/print("unreached")
        "#;
    let message = error(source);
    assert!(
        message.contains("nothing discharged"),
        "a bound the guards do not imply was discharged:\n{message}"
    );
}

// A guard's fact holds under a second match on a variable the guard names. The certifier checks that arm with the variable substituted by its case value, so the guard's equation has to follow the substitution, or the certifier refuses what the elaborator, which keeps the variable spelled, accepts: the `0` arm states the bound as the guard wrote it and with the case value written, and both discharge.
#[test]
fn a_guards_fact_holds_under_a_match_on_a_variable_it_names() {
    let source = r#"
        use /std/{Nat, List, Str}
        use /std/Bool/{Holds, True}

        def first_or(xs : List(Nat), i : Nat) -> Str =>
            match i < List/length(xs)
            | true =>
                match i
                | 0 =>
                    let _ : Holds(i < List/length(xs)) = True/qed();
                    let _ : Holds(0 < List/length(xs)) = True/qed();
                    "first"
                | _ => "later"
                end
            | false => "past"
            end;

        /std/print(first_or([7, 8], 0))
        "#;

    assert_eq!(run(source), b"first");
}

// An arm's goal takes the case wherever the scrutinee occurs in it, an occurrence an operator spells through a witness of its own among them. `f`'s result matches on `a <= b` and so does `f`, so in each arm that match is decided, and the goal of the match inside the arm is at what it answers there.
#[test]
fn an_arms_goal_takes_the_case_where_an_operator_spells_the_scrutinee() {
    let elaborated = core_elab(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        def g(a: Nat, b: Nat, @ok: Holds(a <= b)) -> Nat => 1;
        def f(a: Nat, b: Nat, k: Nat) -> Holds((match a <= b | true => g(a, b, @True/qed()) | false => 0 end) <= 1) =>
            match a <= b
            | true => match k | 0 => True/qed() | _ + 1 => True/qed() end
            | false => match k | 0 => True/qed() | _ + 1 => True/qed() end
            end;
        /std/print("held")
        "#,
    );

    for answered in ["0", "/g(a, b, @/sys/Bool/True/qed())"] {
        assert!(
            unlaid(&elaborated).contains(&unlaid(&fill!("(${answered}, 1))} match k", answered))),
            "{answered}: {elaborated}"
        );
    }
}

// A match on an equation reads its goal for the side it moves, by spelling, and an arm around it decides the goal and leaves the side as the equation states it: `match true | true => twice(n) | … end` beside a goal at `twice(n)`. Neither reduct spells the goal's: the number's unfolds `twice`, and the pair's keeps its field as it stands. The third stands whole in both, no arm having decided any of it.
#[test]
fn an_equations_side_is_met_in_a_goal_an_arm_has_decided() {
    for (type_, left, side) in [
        (
            "Nat",
            "g(0)",
            "match b | true => twice(n) | false => g(n) end",
        ),
        (
            "{Nat, Nat}",
            "(g(0), 0)",
            "(match b | true => g(n) | false => g(n + 1) end, 0)",
        ),
        ("Nat", "g(0)", "twice(n)"),
    ] {
        let source = fill!(
            r#"
            use /std/{Bool, Eq, Nat, print}

            def twice(n: Nat) -> Nat => n + n;

            def carried(
                b: Bool,
                n: Nat,
                g: (Nat) -> Nat,
                P: (${type_}) -> Type,
                h: Eq()(${left}, ${side}),
                p: P(${left}),
            ) -> P(${side}) =>
                match b
                | true => match h | refl() => p end
                | false => match h | refl() => p end
                end;

            print("ok")
            "#,
            type_,
            left,
            side
        );

        assert_eq!(run(&source), b"ok", "{side}");
    }
}

/// A goal is decided where it is read and not only as an arm enters: `at()` states `c` at `true` by its index, inside the arm that decided `b`, so the goal holds one of its two matches as its arm and the other on a value.
#[test]
fn an_equations_side_is_met_in_a_goal_an_index_decides_the_rest_of() {
    let program = |proof: &str| {
        fill!(
            r#"
            use /std/{Bool, Eq, Nat, Option, print}

            induct At: (Option(Bool)) -> Type
            | at(): (Option/some(true))
            end

            def carried(
                Q: (Nat) -> Prop,
                k: (Nat) -> Nat,
                x: Nat,
                y: Nat,
                b: Bool,
                c: Bool,
                e: At(Option/some(c)),
                h: Eq()(k(0), (match b | true => k(x) | false => 0 end) + (match c | true => k(y) | false => 0 end)),
                q: Q(${proof}),
            ) -> Q((match b | true => k(x) | false => 0 end) + (match c | true => k(y) | false => 0 end)) =>
                match b
                | true => match e | at() => match h | refl() => q end end
                | false => match e | at() => match h | refl() => q end end
                end;

            print("ok")
            "#,
            proof
        )
    };

    assert_eq!(run(&program("k(0)")), b"ok");
    let refusal = error(&program("k(1)"));
    assert!(refusal.contains("type mismatch"), "{refusal}");
}

/// A scrutinee as the fixtures below write one over a call: the call's answer's type, what is read of the answer, and what an answer holding `3` there is.
const READ: [(&str, &str, &str); 2] = [("{Nat, Nat}", ".0", "(3, m)"), ("Nat", "", "3")];

/// An arm on a projection is followed into a match on a variable its base names, as an arm on a call is: under `g(i).0` at `3`, the `0` arm of a match on `i` holds `g(0).0 == 3`.
#[test]
fn a_projections_fact_holds_under_a_match_on_a_variable_it_names() {
    for (answer, read, value) in READ {
        let source = fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{True, Holds}

            def restated(i: Nat, g: (Nat) -> ${answer}) -> Nat =>
                match g(i)${read}
                | 3 =>
                    match i
                    | 0 => let _: Holds(g(0)${read} == 3) = True/qed(); 0
                    | _ + 1 => 1
                    end
                | _ => 2
                end;

            /std/print(Nat/to_str(restated(0, (m) => ${value})))
            "#,
            answer,
            read,
            value
        );

        assert_eq!(run(&source), b"0", "g(i){read}");
    }
}

/// An arm on a projection answers the projection of another spelling of its base, as an arm on a call answers another spelling of the call: under `g(i).0` at `3`, `g(i + 0).0 == 3`.
#[test]
fn a_projections_fact_answers_another_spelling_of_its_base() {
    for (answer, read, value) in READ {
        let source = fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{True, Holds}

            def respelled(i: Nat, g: (Nat) -> ${answer}) -> Nat =>
                match g(i)${read}
                | 3 => let _: Holds(g(i + 0)${read} == 3) = True/qed(); 0
                | _ => 1
                end;

            /std/print(Nat/to_str(respelled(0, (m) => ${value})))
            "#,
            answer,
            read,
            value
        );

        assert_eq!(run(&source), b"0", "g(i){read}");
    }
}

/// A form that drops a binder only through an arm around a guard is not put to the guard, whether the arm is on a projection or on a call, since the filter in front of an equation reads with none in force: the proof is refused where it is written, in both, and not by the certifier.
#[test]
fn a_form_an_outer_arm_alone_rids_of_a_binder_is_refused_where_it_is_written() {
    for (answer, read, _) in READ {
        let error = error(&fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{True, Holds}

            def filtered(n: Nat, b: Nat, c: Nat, p: (Nat) -> ${answer}, f: (Nat) -> Nat) -> Nat =>
                match p(n)${read}
                | 0 =>
                    match f(b) < 5
                    | true => let _: Holds(f(b + p(n)${read} * c) < 5) = True/qed(); 0
                    | false => 1
                    end
                | _ => 2
                end;

            /std/print("ok")
            "#,
            answer,
            read
        ));

        assert!(
            error.contains("type mismatch") && !error.contains("certifier refusal"),
            "expected the elaborator to refuse the proof over p(n){read}, got: {error}"
        );
    }
}

/// An arm on a projection that an inner arm's solution closes is in force no longer, as a guard it closes is not: with `v` solved to `(3, 4)`, `v.0` is `3`, and a proof that it is `5` is refused where it is written.
#[test]
fn an_arm_on_a_projection_a_solution_closes_proves_nothing() {
    for (binders, scrutinee, case, claim) in [
        ("v: {Nat, Nat}, h: Eq()(v, (3, 4))", "v.0", "5", "v.0 == 5"),
        ("k: Nat, h: Eq()(k, 7)", "k < 5", "true", "k < 5"),
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Nat, Eq}
            use /std/Bool/{True, Holds}

            def closed(${binders}) -> Nat =>
                match ${scrutinee}
                | ${case} =>
                    let refl() = h;
                    let _: Holds(${claim}) = True/qed();
                    0
                | _ => 1
                end;

            /std/print("ok")
            "#,
            binders,
            scrutinee,
            case,
            claim
        ));

        assert!(
            error.contains("type mismatch") && !error.contains("certifier refusal"),
            "expected the elaborator to refuse `{claim}`, got: {error}"
        );
    }
}

/// What the fixtures below are typed by: `F(n)` takes a proof second where `n` is `0` and a number where it is not, and a value of `Tag(n)` says which `n` is.
const TYPED_BY_A_VARIABLE: &str = r#"
use /std/{Nat, Bool}
use /std/Bool/{True, Holds}

induct Tag: (n: Nat) -> pub Type
| zero(): (0)
| succ(m: Nat): (m + 1)
end

def F(n: Nat) -> Type => match n | 0 => (Nat, True) -> Bool | _ + 1 => (Nat, Nat) -> Bool end;
"#;

/// A block under an arm where `of` is `0`, which binds `f` at `F(of)` inside it, where no arm re-types it: its fact about `f(a, q)` answers `f(claimed, mk(z))`, another proof in the proof's place, which a law handed `mk` answers, where `claimed` is `a`.
fn past_a_proof(of: &str, claimed: &str) -> String {
    fill!(
        r#"
        let proved(f: F(${of}), a: Nat, q: True, z: Nat, mk: (Nat) -> True) -> Nat =>
            match f(a, q)
            | true => let _: Holds(f(${claimed}, mk(z))) = True/qed(); 0
            | false => 1
            end;
        proved((x, q) => true, 1, True/qed(), 2, (z) => True/qed())"#,
        of,
        claimed
    )
}

/// A block under an arm where `n` is not `0`, whose fact about `f(a, q)` answers `f(a, claimed + 0 * z)`, another spelling of the number in the proof's place, where `claimed` is `q`.
fn past_a_number(claimed: &str) -> String {
    fill!(
        r#"
        let counted(f: F(n), a: Nat, q: Nat, z: Nat) -> Nat =>
            match f(a, q)
            | true => let _: Holds(f(a, ${claimed} + 0 * z)) = True/qed(); 0
            | false => 1
            end;
        counted((x, q) => true, 1, 1, 2)"#,
        claimed
    )
}

/// A program that prints what `body` answers, over the fixtures' types and the variables it matches on.
fn typed_by_a_variable(body: &str) -> String {
    fill!(
        r#"
        ${TYPED_BY_A_VARIABLE}
        def probe(n: Nat, m: Nat, u: (Nat) -> Bool, t: (Nat) -> Tag(n), c: Nat) -> Nat =>
            ${body};

        /std/print(Nat/to_str(probe(0, 0, (x) => true, (x) => Tag/zero(), 1)))
        "#,
        TYPED_BY_A_VARIABLE,
        body
    )
}

/// Two equations a case makes one are answered by the inner in both checkers, whichever variable each names: under `k` at one variable `true` and, inside it, at the other `false`, the arm where the two variables are one reads `k` there as `false`, so `g` takes two arguments. No run takes that arm, and the refusal is the elaborator's.
#[test]
fn the_inner_of_two_equations_a_case_makes_one_answers_in_both_checkers() {
    for (outer, inner) in [("x", "y"), ("y", "x")] {
        let under = |call: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, Eq}
                def Shape(b: Bool) -> Type => match b | true => (Nat) -> Nat | false => (Nat, Nat) -> Nat end;
                def f(k: (Nat) -> Bool, x: Nat, y: Nat, p: Eq()(x, y)) -> Nat =>
                    match k(${outer})
                    | false => 0
                    | true =>
                        let g: Shape(k(${outer})) = (a) => a + 1;
                        match k(${inner}) | true => g(1) | false => let refl() = p; ${call} end
                    end;
                /std/print(Nat/to_str(f((_) => true, 3, 3, Eq/refl())))
                "#,
                outer,
                inner,
                call
            )
        };

        assert_eq!(run(&under("g(1, 2)")), b"2", "{outer} around {inner}");
        let error = error(&under("g(1)"));
        assert!(
            error.contains("argument count mismatch"),
            "{outer} around {inner}: {error}"
        );
    }
}

/// Two equations are made one by a case that solves a variable only one of them names, and the inner answers here too: with `f(x)` at `j + 1` and `f(0)` at `k + 1`, whichever stands inside, the arm where `x` is `0` reads `f(0)` as the inner match's case and no longer as the outer's. The outer's is met there through a proof made before that arm.
#[test]
fn the_inner_of_two_equations_answers_where_a_case_moves_one_of_them() {
    for (outer, inner) in [("f(x)", "f(0)"), ("f(0)", "f(x)")] {
        let program = |before: &str, claim: &str, proof: &str| {
            fill!(
                r#"
                use /std/{Nat, Eq}
                def test(f: (Nat) -> Nat, x: Nat) -> Nat =>
                    match ${outer}
                    | 0 => 0
                    | j + 1 =>
                        match ${inner}
                        | 0 => 0
                        | k + 1 =>
                            ${before}
                            match x
                            | 0 => let _claimed: Eq()(f(0), ${claim}) = ${proof}; 1
                            | _ + 1 => 2
                            end
                        end
                    end;
                /std/print(Nat/to_str(test((_) => 3, 0)))
                "#,
                outer,
                inner,
                before,
                claim,
                proof
            )
        };
        let kept = fill!("let kept: Eq()(${outer}, j + 1) = Eq/refl();", outer);

        for (before, claim, proof) in [("", "k + 1", "Eq/refl()"), (&*kept, "j + 1", "kept")] {
            let program = program(before, claim, proof);
            assert_eq!(run(&program), b"1", "{program}");
        }
        for claim in ["j + 1", "k + 2"] {
            let program = program("", claim, "Eq/refl()");
            let error = error(&program);
            assert!(error.contains("type mismatch"), "{program}\n{error}");
        }
    }
}

/// A match on a local solves it with the variables its indices name, so of two equations its case makes one the inner answers in both checkers here too: under `w` at `x`, `y` and `s` `true` and, inside it, at one of the variables twice and `u`, a case already, `false`, the arm on `s`, or on a `let` of it, reads both as `false`, whichever variable the inner names. No run takes that arm. `u` stands at a case by a match of its own, since a constructor written in the program is a call of its function, another spelling than the case's.
#[test]
fn a_local_a_match_takes_apart_is_solved_with_the_variables_of_its_indices() {
    for (named, matched) in [
        ("x", "match s"),
        ("y", "match s"),
        ("x", "let t = s; match t"),
        ("y", "let t = s; match t"),
    ] {
        let under = |call: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool}
                def Shape(b: Bool) -> Type => match b | true => (Nat) -> Nat | false => (Nat, Nat) -> Nat end;
                induct D: (a: Nat, b: Nat) -> Type | poly(m: Nat): (m, m) end
                def f(w: (a: Nat, b: Nat, _: D(a, b)) -> Bool, x: Nat, y: Nat, s: D(x, y), u: D(${named}, ${named})) -> Nat =>
                    match w(x, y, s)
                    | false => 0
                    | true =>
                        let g: Shape(w(x, y, s)) = (a) => a + 1;
                        match u
                        | poly(_) =>
                            match w(${named}, ${named}, u)
                            | true => g(1)
                            | false => ${matched} | poly(m) => ${call} end
                            end
                        end
                    end;
                /std/print(Nat/to_str(f((_, _, _) => true, 3, 3, D/poly(3), D/poly(3))))
                "#,
                named,
                matched,
                call
            )
        };

        assert_eq!(run(&under("g(1, 2)")), b"2", "{matched} at {named}");
        let error = error(&under("g(1)"));
        assert!(
            error.contains("argument count mismatch"),
            "{matched} at {named}: {error}"
        );
    }
}

/// A fact answers a form whose proof's place only an arm's variable shows to be one: under `n` at `0`, a local bound at `F(n)` takes a proof second, so another proof there leaves the form the fact's. So it does under an arm on an unrelated expression around the case, and where one arm on an expression of `Tag(n)` solves `n` itself. The certifier's `recheck::equation_tests` holds this proposition under this name.
#[test]
fn a_fact_answers_past_a_proof_typed_by_a_variable_an_arm_refines() {
    for (opens, closes) in [
        ("match n | 0 => ", " | _ + 1 => 2 end"),
        (
            "match u(c) | true => match n | 0 => ",
            " | _ + 1 => 2 end | false => 3 end",
        ),
        ("match t(c) | zero() => ", " | succ(_) => 2 end"),
    ] {
        let program = |claimed: &str| {
            let block = past_a_proof("n", claimed);
            typed_by_a_variable(&fill!("${opens}${block}${closes}", opens, block, closes))
        };

        assert_eq!(run(&program("a")), b"0", "{opens}");
        let refused = error(&program("z"));
        assert!(refused.contains("Holds(f(z, mk(z)))"), "{opens}: {refused}");
    }
}

/// Hold `program` to its claims, each given as it holds, as it does not, and as what the second is refused at: it runs where every claim holds, and is refused where one alone does not.
fn judged_claim_by_claim(claims: &[(&str, &str, &str)], program: impl Fn(&[&str]) -> String) {
    let held = claims.iter().map(|(held, ..)| *held).collect::<Vec<_>>();
    let holds = program(&held);
    assert_eq!(run(&holds), b"0", "{holds}");

    for (at, (_, refuted, refused_at)) in claims.iter().enumerate() {
        let mut claimed = held.clone();
        claimed[at] = refuted;
        let refused = error(&program(&claimed));
        assert!(refused.contains(refused_at), "claim {at}: {refused}");
    }
}

/// A fact is read by the variables its own arm refines, whatever the filter read in another: in sibling arms where `F(n)`'s second argument is a proof in one and a number in the other, in either order, and before, inside and after an arm on `n` within one on `m`. Each claim is refused where it alone is false. The certifier's `recheck::equation_tests` holds this proposition under this name.
#[test]
fn a_fact_is_read_by_the_variables_its_own_arm_refines() {
    // Each claim as it holds, as it does not, and what the second is refused at.
    let proof = ("a", "z", "Holds(f(z, mk(z)))");
    let number = ("q", "(q + 1)", "Holds(f(a, q + 1 + 0 * z))");
    let under_a_guard = |body: String| {
        typed_by_a_variable(&fill!(
            "match u(c) | true => ${body} | false => 3 end",
            body
        ))
    };
    let siblings = |proved: &str, counted: &str| {
        let (proved, counted) = (past_a_proof("n", proved), past_a_number(counted));
        fill!(
            "match n | 0 => ${proved} | _ + 1 => ${counted} end",
            proved,
            counted
        )
    };

    let proof_first = |claims: &[&str]| under_a_guard(siblings(claims[0], claims[1]));
    let number_first = |claims: &[&str]| {
        let (counted, proved) = (past_a_number(claims[0]), past_a_proof("n", claims[1]));
        under_a_guard(fill!(
            "match n | _ + 1 => ${counted} | 0 => ${proved} end",
            counted,
            proved
        ))
    };
    let around_an_arm = |claims: &[&str]| {
        let (before, after) = (past_a_proof("m", claims[0]), past_a_proof("m", claims[3]));
        let inside = siblings(claims[1], claims[2]);
        under_a_guard(fill!(
            r#"
            match m
            | 0 =>
                let before(_: Nat) -> Nat => ${before};
                let inside(_: Nat) -> Nat => ${inside};
                let after(_: Nat) -> Nat => ${after};
                before(0) + inside(0) + after(0)
            | _ + 1 => 2
            end
            "#,
            before,
            inside,
            after
        ))
    };

    judged_claim_by_claim(&[proof, number], proof_first);
    judged_claim_by_claim(&[number, proof], number_first);
    judged_claim_by_claim(&[proof, proof, number, proof], around_an_arm);
}

/// `S(k(0))` is `Type` in the arm of `k(0)`'s truth, so a value's type may be a binder of it there. A reader outside the arm's equation reads no sort of that binder, and goes on as for a type.
#[test]
fn a_type_an_arm_reveals_types_a_binder_in_it() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat, print}
            def S(b: Bool) -> Type => match b | true => Type | false => Nat end;
            def f(k: (Nat) -> Bool) -> Nat => match k(0) | true => ${body} | false => 0 end;
            print(Nat/to_str(f((_) => true)))
            "#,
            body
        )
    };

    assert_eq!(
        run(&program(
            "let keep(t: S(k(0)), x: t) -> t => x; keep(Nat, 3)"
        )),
        b"3"
    );
    assert_eq!(
        run(&program(
            "let both(t: S(k(0)), g: (t) -> Bool, x: t, y: t) -> Nat =>
                match g(x) | true => match g(y) | true => 1 | false => 2 end | false => 3 end;
            both(Nat, (_) => true, 3, 4)"
        )),
        b"1"
    );
}

/// Two arms apart in what they answer at a type only their equation reveals are two terms, and the proof that they are one is refused.
#[test]
fn two_arms_that_differ_at_a_type_they_reveal_are_apart() {
    let report = error(
        r#"
        use /std/{Bool, Nat, Eq, print}
        def S(b: Bool) -> Type => match b | true => Type | false => Nat end;
        def same(k: (Nat) -> Bool, h: (A: Type, a: A) -> Nat)
            -> Eq()(
                match k(0) | true => h((t: S(k(0)), x: t, y: t) -> t, (t, x, y) => x) | false => 0 end,
                match k(0) | true => h((t: S(k(0)), x: t, y: t) -> t, (t, x, y) => y) | false => 0 end)
            => Eq/refl();
        print("unreachable")
        "#,
    );

    assert!(report.contains("type mismatch"), "{report}");
    assert!(report.contains("differ"), "{report}");
}

/// A pair compared at a type only an arm reveals is compared by a lookup in both checkers: `x` against `idt(t, x)` at `t`, whose own type `S(k(0))` is `Type` in the arm alone, so no sort of `t` is read to ask whether the pair is a proof's. The same claim at `S(true)` is its control.
#[test]
fn a_pair_at_a_type_an_arm_reveals_is_compared_by_a_lookup() {
    let program = |family: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat, Eq, print}
            def S(b: Bool) -> Type => match b | true => Type | false => Nat end;
            def idt(A: Type, a: A) -> A => a;
            def same(k: (Nat) -> Bool, h: (A: Type, a: A) -> Nat)
                -> Eq()(
                    match k(0) | true => h((t: ${family}, x: t, g: (A: Type, a: A) -> A) -> t, (t, x, g) => g(t, x)) | false => 0 end,
                    match k(0) | true => h((t: ${family}, x: t, g: (A: Type, a: A) -> A) -> t, (t, x, g) => g(t, idt(t, x))) | false => 0 end)
                => Eq/refl();
            print("ok")
            "#,
            family
        )
    };

    assert_eq!(run(&program("S(true)")), b"ok");
    assert_eq!(run(&program("S(k(0))")), b"ok");
}

/// A fact is read past a proof that stands beside a part at a type only an arm reveals, in both checkers: the parts conversion reads nowhere are listed part by part, and a part whose type has no sort to read where it stands is no proof and is compared. Each claim holds `lemma(…)` where its fact holds `p1`, beside a part at `t: S(k(0))`: in a family's parameters, in an intrinsic's operands and in a call's arguments.
#[test]
fn a_fact_is_read_past_a_proof_beside_a_part_at_a_type_an_arm_reveals() {
    let in_a_familys_parameters = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{Holds, True}
        def S(b: Bool) -> Type => match b | true => Type | false => Nat end;
        def lemma(a: Nat, c: Nat, p: Holds(a < 10)) -> Holds(a < 10) => match c | 0 => p | _ => p end;
        induct Pinned(T: Type, x: T, n: Nat, at: Holds(n < 10)): Type | pinned() end
        def probe(k: (Nat) -> Bool, h: (A: Type, a: A) -> Nat, a: Nat, c: Nat, p1: Holds(a < 10), ft: (Type) -> Nat) -> Nat =>
            match k(0)
            | true => h((t: S(k(0)), x: t) -> Nat, (t, x) =>
                match ft(Pinned(t, x, a, p1)) < 5
                | true => let _: Holds(ft(Pinned(t, x, a, lemma(a, c, p1))) < 5) = True/qed(); 1
                | false => 0
                end)
            | false => 0
            end;
        /std/print(Nat/to_str(probe((n) => true, (A, a) => 0, 1, 2, True/qed(), (T) => 0)))
    "#;
    let in_an_intrinsics_operands = r#"
        use /std/{Nat, Bool, List}
        use /std/Bool/{Holds, True}
        def S(b: Bool) -> Type => match b | true => Type | false => Nat end;
        def lemma(i: Nat, n: Nat, c: Nat, p: Holds(i < n)) -> Holds(i < n) => match c | 0 => p | _ => p end;
        def probe(k: (Nat) -> Bool, h: (A: Type, a: A) -> Nat, a: Nat, c: Nat) -> Nat =>
            match k(0)
            | true => h((t: S(k(0)), l: List(t), g: (t) -> Nat, p1: Holds(a < List/length(l))) -> Nat, (t, l, g, p1) =>
                match g(List/get(l, a, @p1)) < 5
                | true => let _: Holds(g(List/get(l, a, @lemma(a, List/length(l), c, p1))) < 5) = True/qed(); 1
                | false => 0
                end)
            | false => 0
            end;
        /std/print(Nat/to_str(probe((n) => true, (A, a) => 0, 1, 2)))
    "#;
    let in_a_calls_arguments = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{Holds, True}
        def S(b: Bool) -> Type => match b | true => Type | false => Nat end;
        def lemma(a: Nat, c: Nat, p: Holds(a < 10)) -> Holds(a < 10) => match c | 0 => p | _ => p end;
        def probe(k: (Nat) -> Bool, h: (A: Type, a: A) -> Nat, a: Nat, c: Nat, p1: Holds(a < 10), w: (T: Type, x: T, n: Nat, at: Holds(n < 10)) -> Nat) -> Nat =>
            match k(0)
            | true => h((t: S(k(0)), x: t) -> Nat, (t, x) =>
                match w(t, x, a, p1) < 5
                | true => let _: Holds(w(t, x, a, lemma(a, c, p1)) < 5) = True/qed(); 1
                | false => 0
                end)
            | false => 0
            end;
        /std/print(Nat/to_str(probe((n) => true, (A, a) => 0, 1, 2, True/qed(), (T, x, n, at) => n)))
    "#;

    for program in [
        in_a_familys_parameters,
        in_an_intrinsics_operands,
        in_a_calls_arguments,
    ] {
        assert_eq!(run(program), b"0", "{program}");
    }
}

/// Two guards an arm spells alike each step aside for the whole arm: `f`'s guard at `b` is, in the `true` arm of `match b`, the guard at `true` around it, and neither recorded one is settled there, where `p` and `q` are units, the ends of the proof `e` are one and the guard's cast along it is `k(0)`, as the arm claims. After the arm `b` is open and nothing says `k(0)`. The elaborator refuses it in either order of the two, and where the guard at `true` stands alone; the control claims after the arm what holds of any value.
#[test]
fn guards_an_arm_spells_alike_prove_nothing_after_it() {
    let at = |last: &str| fill!("f(e, k, ${last})", last);
    for (outer, inner) in [
        (at("true"), at("b")),
        (at("b"), at("true")),
        (at("true"), "k(7)".to_owned()),
    ] {
        let program = |after: &str| {
            fill!(
                r#"
            use /std/{Bool, Nat, Eq}
            use /std/Bool/{True, Holds}

            def Fam(b: Bool) -> Type => match b | true => {} | false => Nat end;
            def same(b: Bool) -> Bool => b;
            def cast(@x: Nat, @y: Nat, e: Eq()(x, y), b: Bool) -> Bool => match e | refl() => b end;
            def f(@x: Nat, @y: Nat, e: Eq()(x, y), k: (Nat) -> Bool, c: Bool) -> Bool =>
                match c | true => cast(e, k(0)) | false => k(2) end;

            def lemma(b: Bool, h: (Fam(b)) -> Nat, k: (Nat) -> Bool, p: Fam(b), q: Fam(b), e: Eq()(h(p), h(q))) -> Nat =>
                match ${outer}
                | false => 0
                | true =>
                    match ${inner}
                    | false => 0
                    | true =>
                        let w: Nat =
                            match b
                            | true => let _: Eq()(same(k(5)), k(5)) = Eq/refl(); let _: Holds(k(0)) = True/qed(); 1
                            | false => 3
                            end;
                        let _: Holds(${after}) = True/qed();
                        w
                    end
                end;

            /std/print("ok")
            "#,
                outer,
                inner,
                after
            )
        };

        assert_eq!(run(&program("true")), b"ok", "under {outer} and {inner}");
        let error = error(&program("k(0)"));
        assert!(
            error.contains("type mismatch")
                && error.contains("Holds(k(0))")
                && !error.contains("certifier refusal"),
            "expected the elaborator to refuse `k(0)` after the arm, under {outer} and {inner}, got: {error}"
        );
    }
}

/// A guard's spelling that a hole holds back is worked out again once the hole is filled, though a question read it before: `e`, whose type a later line settles, stands in the outer guard, and the inner one, written as the match it settles to, is `p(y)` only from there on.
#[test]
fn a_guard_a_question_read_while_a_hole_stood_in_it_is_read_again_once_it_is_filled() {
    let program = |claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, Eq, Io}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def same(n: Nat) -> Nat => n;
            def far(q: (@A: Type, Option(A), Nat) -> Bool, p: (Nat) -> Bool, k: (Bool) -> Bool, x: Nat, y: Nat) -> Nat =>
                let e = Option/none();
                match q(e, x)
                | false => 0
                | true =>
                    match (match q(@Nat, Option/none(), x) | true => p(y) | false => p(0) end)
                    | false => 0
                    | true =>
                        let _: Eq()(match q(@Nat, Option/none(), same(x)) | true => p(y) | false => p(0) end, true) = Eq/refl();
                        let _: Option(Nat) = e;
                        match k(p(y)) | false => 0 | true => told(k(${claim})) end
                    end
                end;
            Io/pure(())
            "#,
            claim
        )
    };

    typecheck(&program("true")).expect("the inner guard answers `p(y)`");
    let refusal = error(&program("false"));
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}
