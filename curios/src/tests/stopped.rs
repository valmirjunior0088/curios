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
