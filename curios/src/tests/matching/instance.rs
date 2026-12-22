//! What the certifier types of a type the elaborator derived by substitution: one typed where a reader wrote it is typed at every value put in a variable's place, an arm no reduction takes there being typed by no rule.

use {crate::test_support::*, curios_common::fill};

// An arm its scrutinee's indices rule out is not typed. `h`'s result matches on `t: Tag(n)`, and its `zero()` arm holds a proof that `n == 0`, typed under that case's `n := 0`. A `let` at `h(1, t)` is written at the result at `1`, where `Tag/zero()`'s target clashes with the index; at `0` the arm is the one taken and is typed.
#[test]
fn a_result_is_typed_at_an_index_that_rules_an_arm_of_it_out() {
    let at = |index: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        induct Tag: (Nat) -> Type
        | zero(): (0)
        | other(n: Nat): (n + 1)
        end
        let needs_zero(n: Nat, @ok: Holds(n == 0)) -> Nat => 7;
        let h(n: Nat, t: Tag(n)) -> Holds((match t | zero() => needs_zero(n) | other(_) => 0 end) <= 7) =>
            match t
            | zero() => True/qed()
            | other(_) => True/qed()
            end;
        let used(t: Tag(${index})) -> Nat =>
            let x = h(${index}, t);
            0;
        /std/print("held")
        "#,
            index
        )
    };

    assert_eq!(run(&at("1")), b"held");
    assert_eq!(run(&at("0")), b"held");
}

/// `g`, whose bound a guard's arm proves by standing under it.
const BOUNDED: &str = r#"
    use /std/{Nat, Bool, prove}
    use /std/Bool/{True, Holds}
    let g(c: Bool, @ok: Holds(c)) -> Nat => 1;
    "#;

// An arm under a scrutinee that computes to another case is not typed. `h`'s result matches on `c`, and its `true` arm holds a proof that `c` holds, which the arm's case is. A `let` at `h(Bool/not(true))` is written at the result at a scrutinee that names no local, so no equation is recorded for the arm, and that computes to `false`; at `Bool/not(false)` the arm is the one taken, and its proof holds by reduction.
#[test]
fn a_result_is_typed_at_a_value_that_computes_to_another_case() {
    let at = |argument: &str| {
        format!(
            r#"{BOUNDED}
        let h(c: Bool) -> Holds((match c | true => g(c, @True/qed()) | false => 0 end) <= 1) =>
            match c
            | false => True/qed()
            | true => True/qed()
            end;
        let used() -> Nat =>
            let x = h({argument});
            0;
        /std/print("held")
        "#
        )
    };

    assert_eq!(run(&at("Bool/not(true)")), b"held");
    assert_eq!(run(&at("Bool/not(false)")), b"held");
    assert_eq!(run(&at("false")), b"held");
}

// The value an arm stands at is read as another case at every carrier a match reads by its value. `f`'s result matches on `c`, and its arm at the first literal holds a proof that `c` is it; under the arm at the second, the match on `k` types that result again, whose first arm no run takes there. An index is ruled out alike, and one at the case's own literal is owed its arm.
#[test]
fn a_literal_is_another_case_than_the_one_beside_it_at_every_carrier() {
    for (carrier, first, second) in [
        ("Nat", "3", "5"),
        ("Int", "+3", "+5"),
        ("Byte", "0x03b", "0x05b"),
    ] {
        let typed = fill!(
            r#"
        use /std/{Nat, Int, Byte}
        use /std/Bool/{True, Holds}
        let g(c: ${carrier}, @_: Holds(c == ${first})) -> Nat => 1;
        pub let f(c: ${carrier}, k: Nat) -> Holds((match c | ${first} => g(c, @True/qed()) | _ => 0 end) <= 1) =>
            match c
            | ${first} => True/qed()
            | ${second} => match k | 0 => True/qed() | _ + 1 => True/qed() end
            | _ => True/qed()
            end;
        /std/print("held")
        "#,
            carrier,
            first,
            second,
        );
        assert_eq!(run(&typed), b"held", "at {carrier}");

        let indexed = |index: &str| {
            fill!(
                r#"
        use /std/{Nat, Int, Byte}
        induct At: (${carrier}) -> Type | at(): (${first}) end
        pub let none(x: At(${index})) -> Nat => match x end;
        /std/print("held")
        "#,
                carrier,
                first,
                index,
            )
        };
        assert_eq!(run(&indexed(second)), b"held", "at {carrier}");
        assert!(
            error(&indexed(first)).contains("no arm matches"),
            "at {carrier}"
        );
    }
}

// The same instance wherever the elaborator writes it: as the domain of a lambda checked at an arm's goal, as the goal of a match inside an arm, over a comparison a match on its operand decides, and in a local function's body.
#[test]
fn an_arms_goal_is_typed_wherever_it_is_written() {
    let domain = format!(
        r#"{BOUNDED}
        let k(c: Bool) -> (x: Holds((match Bool/not(c) | true => g(Bool/not(c), @True/qed()) | false => 0 end) <= 1)) -> Nat =>
            match c
            | false => (x) => 0
            | true => (x) => 1
            end;
        /std/print("held")
        "#
    );
    let goal = format!(
        r#"{BOUNDED}
        let f(c: Bool, k: Nat) -> Holds((match Bool/not(c) | true => g(Bool/not(c), @True/qed()) | false => 0 end) <= 1) =>
            match c
            | false => prove()
            | true => match k | 0 => True/qed() | _ + 1 => True/qed() end
            end;
        /std/print("held")
        "#
    );
    let comparison = r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{True, Holds}
        let positive(n: Nat, @ok: Holds(0 < n)) -> Nat => 1;
        let f(n: Nat, k: Nat) -> Holds((match 0 < n | true => positive(n, @True/qed()) | false => 0 end) <= 1) =>
            match n
            | 0 => match k | 0 => True/qed() | _ + 1 => True/qed() end
            | _ + 1 => prove()
            end;
        /std/print("held")
        "#;
    let again = fill!(
        r#"${BOUNDED}
        use /std/{Eq}
        let h(c: Bool) -> Holds((match c | true => g(c, @True/qed()) | false => 0 end) <= 1) =>
            match c
            | false => True/qed()
            | true => True/qed()
            end;
        let used(n: Nat) -> Eq()(0, 0) =>
            let of(k: Nat) -> Nat =>
                match k
                | 0 =>
                    let x = h(Bool/not(true));
                    0
                | m + 1 => of(m)
                end;
            let same: Eq()(of(n), of(n)) = Eq/refl();
            Eq/refl();
        /std/print("held")
        "#,
        BOUNDED
    );

    assert_eq!(run(&domain), b"held");
    assert_eq!(run(&goal), b"held");
    assert_eq!(run(comparison), b"held");
    assert_eq!(run(&again), b"held");
}

// An arm is typed under the equations around it, and an instance may leave one of those computing to another case. In `h2` the inner arm solves `d`, and the outer equation it restates names no local at `c := true`. In `h3` the scrutinee still names `d` at the instance and computes to `false` all the same.
#[test]
fn a_result_is_typed_where_an_equation_around_an_arm_computes_to_another_case() {
    let restated = format!(
        r#"{BOUNDED}
        let h2(c: Bool, d: Bool) -> Holds((match Bool/not(c) && d | true => (match d | true => g(Bool/not(c) && d, @True/qed()) | false => 0 end) | false => 0 end) <= 1) =>
            match c
            | true => True/qed()
            | false => match d | true => True/qed() | false => True/qed() end
            end;
        let used(d: Bool) -> Nat =>
            let x = h2(true, d);
            0;
        /std/print("held")
        "#
    );
    let respelled = format!(
        r#"{BOUNDED}
        let h3(c: Bool, d: Bool) -> Holds((match Bool/not(c) && d | true => g(Bool/not(c) && d, @True/qed()) | false => 0 end) <= 1) =>
            match c
            | true => True/qed()
            | false => match d | true => True/qed() | false => True/qed() end
            end;
        let used(d: Bool) -> Nat =>
            let x = h3(true, d);
            0;
        /std/print("held")
        "#
    );

    assert_eq!(run(&restated), b"held");
    assert_eq!(run(&respelled), b"held");
}

// A row that a binder of its own puts under cases it does not state is elaborated once, at its own pattern, and each leaf that takes it holds that body with the leaf's binders in its variables' places, typed by the certifier where it stands. `(_, true)` is reached under `some` and under `none`, and its body holds a match of its own.
#[test]
fn a_row_reached_at_two_leaves_is_typed_at_each() {
    let source = r#"
        use /std/{Bool, Nat, Option}
        let f(m: Option(Nat), c: Bool, d: Bool) -> Nat =>
            match (m, c)
            | (_, true) => (match d | true => 1 | false => 2 end)
            | (some(x), false) => x
            | (none(), false) => 0
            end;
        /std/print(Nat/to_str(f(Option/some(5), true, true) + 10 * f(Option/none(), true, false) + 100 * f(Option/some(5), false, true)))
        "#;

    assert_eq!(run(source), b"521");
}

// What such a row answers may wait for a type the arms after it settle, as a pair or a lambda does at a type nothing states: each leaf reads it under its own binders, whenever it is settled. `[a, ..rest]` is reached at a list of one and at a list of three or more, `[a, ..rest], a == 7` likewise.
#[test]
fn a_row_reached_at_two_leaves_answers_a_pair_whose_type_nothing_states() {
    let source = r#"
        use /std/{Nat, List, Str}
        let pair(l: List(Nat)) -> Nat =>
            let r = match l | [a, b] => (a, b) | [a, ..rest] => (a, List/length(rest)) | [] => (0, 0) end;
            r.0 + r.1;
        let guarded(l: List(Nat)) -> Nat =>
            let r = match l
                | [a, b] => (a, b)
                | [a, ..rest], a == 7 => (a, List/length(rest))
                | _ => (0, 0)
                end;
            r.0 + r.1;
        let applied(l: List(Nat)) -> Nat =>
            let f = match l
                | [a, b] => ((n) => n + a + b)
                | [a, ..rest] => ((n) => n + a + List/length(rest))
                | [] => ((n) => n)
                end;
            f(1);
        let each(l: List(Nat)) -> Nat => pair(l) + 100 * guarded(l) + 10000 * applied(l);
        /std/print(Str/flatten([
            Nat/to_str(each([7, 1, 1, 1])), " ", Nat/to_str(each([7])), " ", Nat/to_str(each([6, 1, 1])),
        ]))
        "#;

    assert_eq!(run(source), b"111010 80707 90008");
}

// What inference solved in such a row's body is read at each leaf under that leaf's binders, so a solution that names a binder of the row's own walk names the leaf's in each instance. `(some(_), _ + 1)` is reached where `some`'s payload is `0` and where it is a successor, cases the rows before it wrote, and the proposition its `prove()` leaves to inference is the goal at `some` of that payload.
#[test]
fn a_row_reached_at_two_leaves_holds_what_inference_solved_at_each() {
    let source = r#"
        use /std/{Nat, Option, prove}
        use /std/Bool/{True, Holds}
        let weight(x: Option(Nat)) -> Nat => match x | none() => 0 | some(n) => n end;
        let held(x: Option(Nat), y: Nat) -> Holds(weight(x) <= weight(x)) =>
            match (x, y)
            | (none(), _) => True/qed()
            | (some(0), 0) => True/qed()
            | (some(_ + 1), 0) => prove()
            | (some(_), _ + 1) => prove()
            end;
        let checked(x: Option(Nat), y: Nat) -> Nat =>
            let _ = held(x, y);
            weight(x) + y;
        /std/print(Nat/to_str(checked(Option/some(4), 1)))
        "#;

    assert_eq!(run(source), b"5");
}

// The elaborator reads such an arm as the certifier does where it checks a term it built. `same`'s type holds a proof whose `true` arm rests on `d == 0`; at `256` that guard is `false`, and `Eq/sym` has its hidden argument solved to a side holding the proof, which the check of a solution types again.
#[test]
fn a_solution_holding_an_arm_no_value_reaches_is_accepted() {
    let with = |back: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq}
        use /std/Bool/{True, False, Holds}
        use /std/ops/{Eql}
        let positive_is_not_zero(d: Nat, ok: Holds(0 < d), z: Holds(d == 0)) -> False =>
            let refl() = Eql/Lawful/eq(d, 0, z);
            ok;
        let same(n: Nat, d: Nat, @ok: Holds(0 < d)) -> Eq()(Nat/rem(n, d, @(match d == 0 | true => match positive_is_not_zero(d, ok, True/qed()) end | false => True/qed() end)), n % d) =>
            Eq/refl();
        ${back}
        /std/print("held")
        "#,
            back
        )
    };

    for back in [
        "let back(n: Nat) -> {} => let own = same(n, 256); let _ = Eq/sym(own); ();",
        "let at(n: Nat) -> Eq()(Nat/rem(n, 256, @True/qed()), n % 256) => same(n, 256);",
    ] {
        assert_eq!(run(&with(back)), b"held", "{back}");
    }
}

// An action under `!` is elaborated by itself and once more where it stands, so the type its `let` was given is checked as a term elaboration built. Named first, the action is elaborated once; at `Bool/not(false)` the arm is the one taken.
#[test]
fn an_action_elaborated_again_keeps_an_arm_no_value_reaches() {
    let at = |main: &str| {
        fill!(
            r#"${BOUNDED}
        use /std/{Io, print}
        let h(c: Bool) -> Holds((match c | true => g(c, @True/qed()) | false => 0 end) <= 1) =>
            match c | true => True/qed() | false => True/qed() end;
        let run(f: (Nat) -> Io(Nat)) -> Io(Nat) => f(0);
        pub let main() -> Io({}) =>
            ${main}
            print(Nat/to_str(n));
        main()
        "#,
            BOUNDED,
            main
        )
    };

    for main in [
        "let n = run((_k) => let x = h(Bool/not(true)); Io/pure(0))!;",
        "let act: Io(Nat) = run((_k) => let x = h(Bool/not(true)); Io/pure(0)); let n = act!;",
        "let n = run((_k) => let x = h(Bool/not(false)); Io/pure(0))!;",
    ] {
        assert_eq!(run(&at(main)), b"0", "{main}");
    }
}

// An arm a reader wrote is typed whether a value reaches it or not.
#[test]
fn an_arm_a_reader_wrote_that_no_value_reaches_is_refused_where_it_is_written() {
    let error = error(
        r#"
        use /std/{Nat, print}
        let dead() -> Nat => match 256 == 0 | true => 1 / 0 | false => 0 end;
        print(Nat/to_str(dead()))
        "#,
    );
    assert!(
        error.contains("this arm is never taken") && !error.contains("certifier refusal"),
        "expected the elaborator to refuse the dead arm, got: {error}"
    );
}
