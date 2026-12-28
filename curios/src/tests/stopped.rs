//! What a refusal says of a definition nothing unfolds, where its judgment stopped at one: a recursion not shown to end, with the calls that go round it, or a definition a goal is written in. One account whatever was refused, and none where nothing waited on such a definition.

use {crate::test_support::*, curios_common::fill};

/// `error(source)`, held to state each of `lines`, in that order.
fn told(source: &str, lines: &[&str]) {
    let report = error(source);
    let mut rest = report.as_str();
    for line in lines {
        let (_, after) = rest
            .split_once(line)
            .unwrap_or_else(|| panic!("no `{line}` in its order: {report}"));
        rest = after;
    }
}

/// `error(source)`, held to state `line` and to say nothing of a definition nothing unfolds.
fn untold(source: &str, line: &str) {
    let report = error(source);

    assert!(report.contains(line), "{report}");
    for said in ["not shown to end", "holds a goal"] {
        assert!(!report.contains(said), "{report}");
    }
}

/// A mismatch met inside a recursion that is not shown to end is a mismatch, told of the member its comparison stopped at and of each call of the circuit: at a side's head, and past the comparison a proof's proposition makes of it, whichever member is written first.
#[test]
fn a_mismatch_inside_a_recursion_is_told_of_the_member_it_stopped_at() {
    let g = "let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end;";
    for (use_, parted) in [
        ("need(g(0), True/qed())", "`true` and `g(0) == 0` differ"),
        (
            "let _: Eq()(g(0), 0) = Eq/refl(); 0",
            "`g(0)` and `0` differ",
        ),
    ] {
        let h = fill!(
            "let h(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => ${use_} end;",
            use_
        );
        for (first, second) in [(g, h.as_str()), (h.as_str(), g)] {
            told(
                &fill!(
                    r#"
                    use /std/{Nat, Eq}
                    use /std/Bool/{True, Holds}
                    let need(n: Nat, p: Holds(n == 0)) -> Nat => n;
                    ${first}
                    ${second}
                    /std/print("unreachable")
                    "#,
                    first,
                    second,
                ),
                &[
                    "type mismatch",
                    parted,
                    "`g` is not shown to end, so nothing unfolds it",
                    "around the calls below no argument comes back smaller: `n` comes back of no known size",
                    "├─ `g` calls `h` here, `n` smaller than `n`; ",
                    "├─ `h` calls `g` here, `n` of no known size; ",
                ],
            );
        }
    }
}

/// A mismatch that waits on no recursion says nothing of one its sides write: two families apart, a type that unfolds past an argument it does not read, and a method beside the one that loops. The same argument where the comparison comes to it is named.
#[test]
fn a_loop_nothing_waited_on_is_not_told() {
    let program = |given: &str, due: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Io}
            induct Vect: (n: Nat) -> Type | nil(): (0) end
            induct Other: (n: Nat) -> Type | other(): (0) end
            let Of(_: Nat, A: Type) -> Type => A;
            let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k + 1) end;
            pub concept Held(S: Type): pub Type { On(Type) -> Type, run(S) -> Io(Nat) }
            let spin(n: Nat) -> Io(Nat) => spin(n);
            satisfy Held(Nat) { On(A) => A, run(n) => spin(n) }
            let taken(v: ${given}) -> ${due} => v;
            /std/print("unreachable")
            "#,
            given,
            due,
        )
    };

    for (given, due) in [
        ("Vect(g(0))", "Other(g(0))"),
        ("Of(g(0), Nat)", "Str"),
        ("Str", "Held/On(@Nat, Nat)"),
    ] {
        untold(&program(given, due), "type mismatch");
    }
    told(
        &program("Vect(g(0))", "Vect(0)"),
        &[
            "type mismatch",
            "`g(0)` and `0` differ",
            "`g` is not shown to end, so nothing unfolds it",
        ],
    );
}

/// A definition a goal is written in is named wherever a comparison stops at it, among an operation's operands as at a side's head, and one whose body is written is not.
#[test]
fn a_goal_is_told_of_past_the_operation_that_waits_on_it() {
    let program = |body: &str, side: &str, other: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            let held(n: Nat) -> Nat => ${body};
            let taken(a: Nat) -> Eq()(${side}, ${other}) => Eq/refl();
            /std/print("unreachable")
            "#,
            body,
            side,
            other,
        )
    };

    for (side, other) in [
        ("held(a)", "1"),
        ("held(a) + 1", "1"),
        ("held(a) == 1", "true"),
    ] {
        told(
            &program("?", side, other),
            &["`held` holds a goal, so nothing unfolds it until the goal is filled"],
        );
        untold(&program("n", side, other), "type mismatch");
    }
}

/// A type whose `match` waits on a loop is refused where a shape is asked of it, told of the loop through the name written: reduction hands the call back as it is written, open or closed, and nested in another's. One whose `match` waits on a parameter is told of none.
#[test]
fn a_call_stuck_on_a_match_is_read_to_what_the_match_waits_on() {
    let program = |type_: &str| {
        fill!(
            r#"
            use /std/{Nat, Str}
            let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k + 1) end;
            let T(n: Nat) -> Type => match g(n) | 0 => Nat | _ + 1 => Str end;
            let U(n: Nat) -> Type => T(n);
            let S(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => Str end;
            let taken(n: Nat, x: ${type_}) -> Nat => x;
            /std/print("unreachable")
            "#,
            type_,
        )
    };

    for (type_, name) in [("T(0)", "T"), ("T(n)", "T"), ("U(0)", "U"), ("U(n)", "U")] {
        told(
            &program(type_),
            &[
                "type mismatch",
                &format!("`{name}` reaches `g`, which is not shown to end, so nothing unfolds it"),
            ],
        );
    }
    untold(&program("S(n)"), "type mismatch");
}

/// `declared` over `g`, a recursion not shown to end, and `need`, which wants its number below three.
fn needing(declared: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, List, prove}
        use /std/Bool/{Holds}
        let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k + 1) end;
        let past(n: Nat) -> Nat => g(n) + 1;
        let need(n: Nat, @_: Holds(n < 3)) -> Nat => n;
        ${declared}
        /std/print("ran")
        "#,
        declared,
    )
}

/// A bound that waits on a recursion not shown to end is told of the recursion, in the place of a value for its call, which any number is as much: written at the call, reached through a definition or a `let`'s name, and asked for with no call around it.
#[test]
fn a_bound_is_told_of_the_recursion_it_waits_on_and_of_no_value() {
    for (declared, named) in [
        (
            "let used() -> Nat => need(g(0));",
            "`g` is not shown to end, so nothing unfolds it",
        ),
        (
            "let used() -> Holds(g(0) < 3) => prove();",
            "`g` is not shown to end, so nothing unfolds it",
        ),
        (
            "let used() -> Nat => need(past(0));",
            "`past` reaches `g`, which is not shown to end, so nothing unfolds it",
        ),
        (
            "let used() -> Nat => let k = g(0); need(k);",
            "`g` is not shown to end, so nothing unfolds it",
        ),
    ] {
        let report = error(&needing(declared));
        assert!(report.contains("undischarged bound"), "{report}");
        assert!(report.contains(named), "{report}");
        assert!(!report.contains("failing at"), "{report}");
        assert!(!report.contains("it fails at"), "{report}");
    }
}

/// Inside the recursion's own declaration, where a member stands under a local, its call is no variable a program gives any value: the bound is told of the member and of the calls that go round it, whichever member is written first.
#[test]
fn a_bound_inside_a_recursion_is_told_of_the_member_it_waits_on() {
    let g = "let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end;";
    let h = "let h(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => List/get([1, 2, 3], g(0)) end;";
    for (first, second) in [(g, h), (h, g)] {
        let source = fill!(
            r#"
            use /std/{Nat, List}
            ${first}
            ${second}
            /std/print("unreachable")
            "#,
            first,
            second,
        );
        told(
            &source,
            &[
                "undischarged bound",
                "`g` is not shown to end, so nothing unfolds it",
                "or supply it explicitly",
                "├─ `g` calls `h` here, `n` smaller than `n`; ",
                "├─ `h` calls `g` here, `n` of no known size; ",
            ],
        );
        assert!(!error(&source).contains("it fails at"));
    }
}

/// Beside a variable's, the value the search gives such a call is kept, as the search's and never as sure; and a bound over variables alone fails at values a program takes, and is told of no recursion.
#[test]
fn a_bound_over_a_variable_keeps_the_values_it_fails_at() {
    told(
        &needing("let used(x: Nat) -> Nat => need(x + g(0));"),
        &[
            "the search finds it failing at",
            "`g` is not shown to end, so nothing unfolds it",
        ],
    );
    untold(
        &needing("let used(x: Nat) -> Nat => need(x);"),
        "it fails at `x = 3`",
    );
}

/// A guard teaches its arm what a recursion not shown to end answers, though it names no local: written on the call, on a `let` that stands for it, and on a call over a variable a `match` settled. A bound no guard decides is told to be guarded, over a call as over a variable.
#[test]
fn a_guard_on_a_recursion_not_shown_to_end_decides_the_bound() {
    for guarded in [
        "let used() -> Nat => match g(0) < 3 | true => need(g(0)) | false => 0 end;",
        "let used() -> Nat => let k = g(0); match k < 3 | true => need(k) | false => 0 end;",
        r#"
        let used(x: Nat) -> Nat =>
            match x
            | 0 => match g(x) < 3 | true => need(g(x)) | false => 0 end
            | _ + 1 => 0
            end;
        "#,
    ] {
        assert_eq!(run(&needing(guarded)), b"ran", "{guarded}");
    }

    for (unguarded, decision) in [
        ("let used(x: Nat) -> Nat => need(x);", "x < 3"),
        ("let used() -> Nat => need(g(0));", "g(0) < 3"),
    ] {
        let report = error(&needing(unguarded));
        assert!(
            report.contains(&format!("guard the call with `{decision}`")),
            "{report}"
        );
    }
}

/// A bound that waits on a definition a goal is written in is told of the goal, and of no value for the call.
#[test]
fn a_bound_is_told_of_the_goal_it_waits_on() {
    let report = error(&needing(
        "let held(n: Nat) -> Nat => ?;\nlet used(a: Nat) -> Nat => need(held(a));",
    ));

    assert!(
        report.contains("`held` holds a goal, so nothing unfolds it until the goal is filled"),
        "{report}"
    );
    assert!(!report.contains("failing at"), "{report}");
}

/// A guard on a definition a goal is written in decides the bound in its arm, so the goal is all the report holds; with no guard the bound is refused beside it.
#[test]
fn a_guard_on_a_definition_a_goal_is_written_in_decides_the_bound() {
    let held = "let held: Nat = ?;";
    let guarded = error(&needing(&fill!(
        "${held}\nlet used() -> Nat => match held < 3 | true => need(held) | false => 0 end;",
        held
    )));
    let unguarded = error(&needing(&fill!(
        "${held}\nlet used() -> Nat => need(held);",
        held
    )));

    for (report, refused) in [(&guarded, false), (&unguarded, true)] {
        assert!(report.contains("[goal]"), "{report}");
        assert_eq!(report.contains("undischarged bound"), refused, "{report}");
    }
}

/// An arm left out is told of the recursion its scrutinee's index waits on, and of none where the index is a variable.
#[test]
fn a_missing_arm_is_told_of_the_recursion_its_index_waits_on() {
    let program = |index: &str| {
        needing(&fill!(
            r#"
            induct Vect: (n: Nat) -> Type
            | nil(): (0)
            | cons(n: Nat, Nat, Vect(n)): (n + 1)
            end
            let used(n: Nat, v: Vect(${index})) -> Nat => match v | nil() => 0 end;
            "#,
            index,
        ))
    };

    told(
        &program("g(0)"),
        &[
            "missing arm",
            "its indices are not provably impossible at the scrutinee's",
            "`g` is not shown to end, so nothing unfolds it",
            "write the arm",
        ],
    );
    untold(&program("n"), "missing arm");
}

/// A witness wanted at a type that stands for itself is told of the type's recursion, and one wanted at a type that merely has none is not.
#[test]
fn a_missing_witness_is_told_of_the_recursion_its_type_waits_on() {
    let program = |type_: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            let T(n: Nat) -> Type => T(n);
            let used(x: ${type_}) -> Bool => x == x;
            /std/print("unreachable")
            "#,
            type_,
        )
    };

    told(
        &program("T(0)"),
        &[
            "no witness",
            "`T` is not shown to end, so nothing unfolds it",
        ],
    );
    untold(&program("(Nat) -> Nat"), "no witness");
}

/// A refusal in a declaration after the recursion's says why it is not shown to end as one inside it does, each call that goes round it noted where it is written: a mismatch that stops at it, and a bound that reaches it through another definition.
#[test]
fn a_later_declaration_is_told_why_a_recursion_is_not_shown_to_end() {
    for (declared, headed) in [
        (
            "let used() -> /std/Eq()(g(0), 0) => /std/Eq/refl();",
            "type mismatch",
        ),
        ("let used() -> Nat => need(past(0));", "undischarged bound"),
    ] {
        told(
            &needing(declared),
            &[
                headed,
                "is not shown to end, so nothing unfolds it",
                "around the calls below no argument comes back smaller: `n` comes back at most `n`",
                "├─ `g` calls `g` here, `n` at most `n`; ",
            ],
        );
    }
}

/// A recursion whose calls compose to more paths than the check follows says so, and is noted where it is declared, since no call is to blame alone: seven arguments, each handed on smaller, once turned round and once with two of them swapped, come to a path for each of their 5040 orders.
#[test]
fn a_recursion_with_too_many_call_paths_is_noted_where_it_is_declared() {
    told(
        &needing(
            r#"
            let turned(a: Nat, b: Nat, c: Nat, d: Nat, e: Nat, f: Nat, h: Nat) -> Nat =>
                match (a, b, c, d, e, f, h)
                | (a + 1, b + 1, c + 1, d + 1, e + 1, f + 1, h + 1) =>
                    turned(b, c, d, e, f, h, a) + turned(b, a, c, d, e, f, h)
                | _ => 0
                end;
            let used() -> Holds(turned(1, 1, 1, 1, 1, 1, 1) < 3) => prove();
            "#,
        ),
        &[
            "`turned` is not shown to end, so nothing unfolds it",
            "its calls compose to more call paths than the check follows",
            "├─ its recursion is here; ",
        ],
    );
}

/// What comes off both sides of a refused comparison stopped neither, two sums that add the call alike or two lists that open or close with it, and what the constructors of a side answer for did not: a successor is no nought and an element no end, whatever the call is worth, and two lists whose first elements are apart are apart whatever follows. None is told of a recursion. Two calls at other arguments, or one an operation reads and does not add, may be one at some value, and are.
#[test]
fn a_call_both_sides_add_alike_is_not_told_of() {
    let program = |this: &str, that: &str| {
        needing(&fill!(
            r#"
            let h(n: Nat) -> List(Nat) => match n | 0 => [] | k + 1 => h(k + 1) end;
            let used(a: Nat, b: Nat) -> /std/Eq()(${this}, ${that}) => /std/Eq/refl();
            "#,
            this,
            that,
        ))
    };

    for (this, that) in [
        ("g(0) + 1", "g(0) + 2"),
        ("g(0) + a", "g(0) + b"),
        ("[..h(0), a]", "[..h(0), b]"),
        ("[a, ..h(0)]", "[b, ..h(0)]"),
        ("[a, ..h(0)]", "[b, ..h(1)]"),
        ("g(0) + a + b", "g(0) + b + a"),
        ("g(0) + 1", "0"),
        ("g(0) + 2", "1"),
        ("[a, ..h(0)]", "[]"),
        ("[a, b, ..h(0)]", "[a, ..h(0)]"),
        ("g(0) + a", "g(0)"),
    ] {
        untold(&program(this, that), "type mismatch");
    }
    for (this, that) in [
        ("g(0) + 1", "g(1) + 2"),
        ("g(0) + 1", "2"),
        ("g(0) < 1", "g(0) < 2"),
        ("[..h(0), a]", "[..h(1), b]"),
        ("[a, ..h(0)]", "[a, ..h(1)]"),
        ("[g(0), ..h(0)]", "[1, ..h(0)]"),
        ("a + g(0)", "g(1) + a"),
        ("a + g(0) + b", "b + g(1) + a"),
        ("g(0) + a + b", "g(1) + b + a"),
    ] {
        let report = error(&program(this, that));
        assert!(
            report.contains("is not shown to end, so nothing unfolds it"),
            "{this} and {that}: {report}"
        );
    }
}

/// Two numbers a law makes one are told of the law and of no recursion a call in them waits on, wherever the call stands among what is added: the law proves the two whatever the call comes to, and what the report says proves them does.
#[test]
fn a_pair_a_law_makes_one_is_told_of_no_recursion() {
    for (this, that) in [
        ("a + g(0)", "g(0) + a"),
        ("a + g(0) + b", "b + g(0) + a"),
        ("g(0) + a + b", "g(0) + b + a"),
    ] {
        let program = |type_: &str, proof: &str| {
            needing(&fill!(
                r#"
                let used(a: Nat, b: Nat, x: List/Sized(Nat, ${this})) -> ${type_} => ${proof};
                "#,
                this,
                type_,
                proof,
            ))
        };
        let equal = format!("/std/Eq()({this}, {that})");
        let carried = format!("List/Sized(Nat, {that})");
        for (type_, proof) in [(equal.as_str(), "/std/Eq/refl()"), (carried.as_str(), "x")] {
            untold(&program(type_, proof), "are equal by a law");
        }
        assert_eq!(run(&program(&equal, "prove()")), b"ran");
        assert_eq!(
            run(&program(
                &carried,
                "/std/Eq/subst((n) => List/Sized(Nat, n), prove(), x)"
            )),
            b"ran"
        );
    }
}

/// A case left out keeps the values that reach it where its report tells of no recursion in their place: the values are a guard's, and the report looks at the scrutinee's indices.
#[test]
fn a_missing_arm_keeps_the_values_that_reach_it() {
    for (value, holding) in [
        ("g(x)", "the search finds them all holding at `g(x) = 5`"),
        ("x", "they all hold at `x = 5`"),
    ] {
        untold(
            &needing(&fill!(
                r#"
                let used(x: Nat) -> Nat =>
                    match (${value} < 9, ${value} < 5) | (true, true) => 1 | (false, _) => 0 end;
                "#,
                value,
            )),
            holding,
        );
    }
}

/// A goal at a bound is told of the recursion its refusal waits on, and of the calls that go round it, as the bound left out there is; one over a variable, of the value it fails at.
#[test]
fn a_goal_at_a_bound_is_told_of_the_recursion_it_waits_on() {
    let source = needing("let used() -> Holds(g(0) < 3) => ?;");
    told(
        &source,
        &[
            "`Holds(g(0) < 3)` expected",
            "`g` is not shown to end, so nothing unfolds it",
            "├─ `g` calls `g` here, `n` at most `n`; ",
        ],
    );
    assert!(!error(&source).contains("failing at"));
    untold(
        &needing("let used(x: Nat) -> Holds(x < 3) => ?;"),
        "it fails at `x = 3`",
    );
}
