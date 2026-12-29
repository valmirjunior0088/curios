//! How an infix resolves: against a literal's or a variable's type, to a user type's witness or a local premise, and the refusals that name what is missing.

use {crate::test_support::*, curios_common::fill};

// A default is a literal's. An operator with no literal operand takes none: its operand type waits for whatever pins it, here the line after, and where nothing does the program is refused at the parameter nothing typed, not read at `Nat`.
#[test]
fn an_operator_with_no_literal_operand_takes_no_default() {
    assert_eq!(
        run(r#"
        use /std/{Byte, Bool, print}
        def id(@A: Type, a: A) -> A => a;
        let same = id((x) => x == x);
        let at_byte: (Byte) -> Bool = same;
        print(Bool/to_str(at_byte(7)))
        "#),
        b"true"
    );

    let report = error(
        r#"
        use /std/{Bool}
        def id(@A: Type, a: A) -> A => a;
        let same = id((x) => x == x);
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("the type of the parameter `x` was never determined"),
        "unexpected report:\n{report}"
    );
}

#[test]
fn infix_resolves_to_int_for_signed_literals() {
    // Both operands carry a written sign, so the operand type defaults to `Int`.
    assert_eq!(
        run(r#"
            use /std/{Str, Int, Io}
            def entry() -> /std/Io({}) =>
                let _ = /std/print(Int/to_str(-2 - +3))!;
                /std/Io/pure(());
            entry()
        "#),
        b"-5"
    );
}

#[test]
fn infix_resolves_against_a_bound_variable_type() {
    // A bare literal takes the type of the variable it is combined with: here `x : Int`, so `x + 1` is `Int` addition, not a `Nat`/`Int` mismatch.
    assert_eq!(
        run(r#"
            use /std/{Str, Int, Io}
            def x : Int = -10;
            def entry() -> /std/Io({}) =>
                let _ = /std/print(Int/to_str(x + 1))!;
                /std/Io/pure(());
            entry()
        "#),
        b"-9"
    );
}

#[test]
fn infix_mixes_a_float_variable_with_an_integer_literal() {
    // `x : Flt` pins the operand type, so the bare literal `1` in `x + 1` becomes a `Flt`, which `Flt/lt` then compares with the `Flt` literal `4.5`.
    assert_eq!(
        run(r#"
            use /std/{Str, Flt, Io}
            def x : Flt = 3.0;
            def entry() -> /std/Io({}) =>
                let _ = (match Flt/lt(x + 1, 4.5)
                | true => /std/print("less")
                | false => /std/print("more")
                end)!;
                /std/Io/pure(());
            entry()
        "#),
        b"less"
    );
}

#[test]
fn infix_undefined_operator_for_type_is_rejected() {
    // `&&` only has a witness on `Bool`, so `nat && nat` has no `And(Nat)` — a compile-time error, same as any other operator at an un-witnessed type.
    let source = r#"
        use /std/{Str, Io}
        def entry() -> /std/Io({}) =>
            let _ = (match 1 && 2
            | true => /std/print("yes")
            | false => /std/print("no")
            end)!;
            /std/Io/pure(());
        entry()
    "#;
    let report = error(source);
    assert!(
        report.contains("wanted: `/std/ops/And(/std/Nat)`"),
        "{report}"
    );
}

#[test]
fn infix_mismatched_operand_types_are_rejected() {
    // No implicit coercion: a `Nat` and an `Int` cannot be added.
    let source = r#"
        use /std/{Nat, Str, Int, Io}
        def n : Nat = 1;
        def i : Int = -1;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Int/to_str(n + i))!;
            /std/Io/pure(());
        entry()
    "#;
    let report = error(source);
    assert!(report.contains("type mismatch"), "{report}");
}

// === Concept-dispatched operators (one path, no overload table) =============

// `+` on a user struct resolves the user's `Add` witness — the operator surface is witness-governed.
#[test]
fn infix_add_on_a_user_record_resolves_its_witness() {
    assert_eq!(
        run(r#"
            use /std/{Nat, Str, Io}
            use /std/ops/{Add}
            struct Point : pub Type { x : Nat, y : Nat }
            satisfy Add(Point) {
                add(a, b) => Point { x = a.x + b.x, y = a.y + b.y }
            }
            def p : Point = Point { x = 3, y = 4 };
            def q : Point = p + p;
            def entry() -> /std/Io({}) =>
                let _ = /std/print(Nat/to_str(q.y))!;
                /std/Io/pure(());
            entry()
        "#),
        b"8"
    );
}

// `a > b` is `lt(b, a)`, read once the lowering has hoisted each operand's `!` in the order written, so the effects run as the program writes them, `f` before `g`, whatever order the operator reads its operands in.
#[test]
fn a_swapped_comparison_runs_its_operands_in_written_order() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Bool, Str, print}
        def f() -> /std/Io(Nat) => let _ = print("f ")!; /std/Io/pure(1);
        def g() -> /std/Io(Nat) => let _ = print("g ")!; /std/Io/pure(2);
        def entry() -> /std/Io({}) => print(Bool/to_str(f()! > g()!));
        entry()
        "#),
        b"f g false"
    );
}

// A refused `>` names the operator written, not the method it reads.
#[test]
fn a_refused_swapped_comparison_names_its_own_operator() {
    let message = error(
        r#"
        use /std/{Nat, Bool, Str, print}
        struct Point: pub Type { x: Nat }
        def p: Point = Point { x = 1 };
        print(Bool/to_str(p > p))
        "#,
    );
    assert!(message.contains("`>` operator"), "{message}");
}

// `!=` is the negation of the `eql` a witness states, with no method of its own to disagree with it: a witness answering `true` at every pair, as the law has it on a type of one value, answers `false` for `!=` at every pair. A `!=` reading `eql` as it stands breaks every bound `/std` states over `!=` before any test runs, so the claim is held here by the fixture alone, which the shape with a `neq` of its own refused for the method it did not write.
#[test]
fn a_disequality_is_the_negation_of_its_witness_s_equality() {
    assert_eq!(
        run(r#"
            use /std/{Bool, Eq, print}
            use /std/Bool/{True}
            use /std/ops/{Eql}
            induct Any : pub Type | any() end
            satisfy Eql(Any) {
                eql(_, _) => true,
            }
            def a : Any = Any/any();
            def b : Any = Any/any();
            print(Bool/to_str(a != b))
        "#),
        b"false"
    );
}

// In generic code, `x + x` resolves against the local `use Add(A)` premise, which resolution tries before the table — no extra machinery.
#[test]
fn infix_resolves_against_a_local_use_premise() {
    assert_eq!(
        run(r#"
            use /std/{Nat, Str, Io}
            use /std/ops/{Add}
            pub def double(@A : Type, use Add(A), x : A) -> A => x + x;
            def entry() -> /std/Io({}) =>
                let _ = /std/print(Nat/to_str(double(21)))!;
                /std/Io/pure(());
            entry()
        "#),
        b"42"
    );
}

/// `&&` at `Bool` is one thing, whatever premise of `And(Bool)` is in scope: the premise answers a call of `And/and` and no operator.
#[test]
fn a_connective_of_bool_asks_no_premise() {
    assert_eq!(
        run(r#"
            use /std/{Bool, Str}
            use /std/ops/{And}
            def always: And(Bool) = And { and(_, _) => true };
            def told(use And(Bool), a: Bool, b: Bool) -> Str =>
                Str/join([Bool/to_str(a && b), Bool/to_str(And/and(a, b))], " ");
            /std/print(told(use always, false, true))
        "#),
        b"false true"
    );
}

/// Where nothing has said the type of the left side as it is read, the operator is the call of its concept's method, whose right side knows nothing of the left. Written with its type, the binder is known there.
#[test]
fn a_connective_whose_left_side_has_no_type_yet_is_a_call() {
    let program = |binder: &str| {
        fill!(
            r#"
            use /std/{Bool, prove}
            use /std/Bool/{Holds}
            def kept(a: Bool, _ok: Holds(a)) -> Bool => a;
            def told() -> Bool => let both = (${binder}) => a && kept(a, prove()); both(true);
            /std/print(Bool/to_str(told()))
            "#,
            binder
        )
    };

    assert_eq!(run(&program("a: Bool")), b"true");
    let refused = error(&program("a"));
    assert!(refused.contains("undischarged bound"), "{refused}");
}

// An operator at a type with no witness is a missing-witness diagnostic — the single operator error vocabulary (`operator ... not defined` survives only for the exotic no-prelude embedding, where the concept itself is absent from the context).
#[test]
fn infix_without_witness_reports_no_witness() {
    let source = r#"
        use /std/{Bool, Str, Io}
        def b : Bool = true + false;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Bool/to_str(b))!;
            /std/Io/pure(());
        entry()
    "#;
    let error = error(source);
    assert!(error.contains("no witness"), "unexpected error: {error}");
}

// A literal mixed with a witnessed user type still errors on the literal: `p` pins the operand type to `Point`, and `1` has no `Point` realization.
#[test]
fn infix_literal_against_a_user_type_is_rejected() {
    let source = r#"
        use /std/{Nat, Str, Io}
        use /std/ops/{Add}
        struct Point : pub Type { x : Nat, y : Nat }
        satisfy Add(Point) {
            add(a, b) => Point { x = a.x + b.x, y = a.y + b.y }
        }
        def p : Point = Point { x = 1, y = 2 };
        def q : Point = p + 1;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(q.x))!;
            /std/Io/pure(());
        entry()
    "#;
    let report = error(source);
    assert!(report.contains("type mismatch"), "{report}");
}

// A second operand refused at the type the first gave names that type, not the placeholder it arrived through: the shared operand type is a metavariable solved to `Nat` by the time the text is checked, and the report renders the solution rather than `?`.
#[test]
fn an_operand_refused_at_a_solved_operand_type_names_the_type() {
    let report = error(
        r#"
        use /std/{Nat, Str}
        def f(n: Nat) -> Nat => n + "two";
        /std/print("")
        "#,
    );

    assert!(
        report.contains("inferred: `Str`")
            && report.contains("expected: `Nat`")
            && report.contains("checked as the 2nd operand of `+`"),
        "{report}"
    );
}

/// Where the operator has no meaning at the type one operand gave, no other would do beside it, so the missing witness is told and not the operand: of text, with what joins two. A name nothing binds is told as it is anywhere.
#[test]
fn an_operator_of_no_meaning_at_one_operand_is_told_ahead_of_the_other() {
    let refused = |expression: &str| {
        error(&fill!(
            r#"
            use /std/{Io, Nat, Option, Str}
            def f(o: Option(Nat)) -> Io({}) =>
                let _ = ${expression};
                /std/print("");
            f(Option/none())
            "#,
            expression
        ))
    };

    for (expression, wanted, joins) in [
        (r#""total: " + 3"#, "Add(Str)", true),
        (r#"3 + " apples""#, "Add(Str)", true),
        (r#"(1 * 2) + " apples""#, "Add(Str)", true),
        ("o + 1", "Add(Option(Nat))", false),
    ] {
        let report = refused(expression);
        assert!(
            report.contains("no witness")
                && report.contains(wanted)
                && report.contains("joins two texts") == joins
                && !report.contains("operand of"),
            "{expression}: {report}"
        );
    }

    let unbound = refused(r#""total: " + missing"#);
    assert!(unbound.contains("`missing` is not in scope"), "{unbound}");
}

/// A type the operator has no meaning at says nothing of its operands: what they come to is what does not fit there, and where the operator has no meaning at their own type either, that is what is told. The control stands at a type the operator has a meaning at, which its operands are held to.
#[test]
fn a_place_the_operator_has_no_meaning_at_is_held_to_what_it_comes_to() {
    let refused = |answer: &str, expression: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, Option, Str, print}
            def f(count: Nat, name: Str) -> ${answer} => ${expression};
            print("")
            "#,
            answer,
            expression
        ))
    };

    for (answer, expression) in [
        ("Str", "1 + 2"),
        ("Str", "1 + 2 * 3"),
        ("Str", "count + 1"),
        ("Str", "(count + 1) * 2"),
        ("Option(Nat)", "count + 1"),
    ] {
        let report = refused(answer, expression);
        assert!(
            report.contains("inferred: `Nat`")
                && report.contains(&format!("expected: `{answer}`"))
                && !report.contains("operand of"),
            "{expression}: {report}"
        );
    }

    for expression in [
        r#"3 + " apples""#,
        r#"(1 * 2) + " apples""#,
        r#"name + "!""#,
    ] {
        let report = refused("Str", expression);
        assert!(
            report.contains("no witness")
                && report.contains("Add(Str)")
                && report.contains("joins two texts")
                && !report.contains("operand of"),
            "{expression}: {report}"
        );
    }

    let held = refused("Nat", "name + 1");
    assert!(held.contains("checked as the 1st operand of `+`"), "{held}");
}

// An operator's witness is resolved where it stands, both operands read and no part of an operator naming a dictionary: parked for the operator's completion it is answered under a frame that settles each guard's scrutinee again, and this function costs four times the budget.
#[test]
fn infix_under_a_guard_takes_its_witness_where_it_stands() {
    let source = r#"
        use /std/{Nat, Bool}
        def guarded(a: Nat, b: Nat, c: Nat) -> Nat =>
            match (a * b + c) % 7 <= (a + b * c) % 5
            | true =>
                match (a + c) / 3 <= (b * b + a) % 11
                | true =>
                    (a + b) * (b + c) + (c + a) * (a + b) + (a * a + b * b) * (c + 1)
                        + (a + 2 * b) * (b + 3 * c) + (a * b + b * c + c * a) % 13
                        + (a + b + c) / 2 + (a * c + 5) * (b + 7) + (a + b * 9) % 17
                        + (a + b) * (b + c) + (c + a) * (a + b) + (a * a + b * b) * (c + 1)
                        + (a + 2 * b) * (b + 3 * c) + (a * b + b * c + c * a) % 13
                        + (a + b + c) / 2 + (a * c + 5) * (b + 7) + (a + b * 9) % 17
                | false => 0
                end
            | false => 0
            end;
        /std/print("ok")
    "#;

    typecheck_within(120_000, source).unwrap();
}

/// `+` is no operator of text, and the refusal says what is: the function that joins two, and the one that builds a text from a format.
#[test]
fn adding_two_texts_is_told_what_joins_them() {
    let refusal = error(
        r#"
        use /std/{Str, Fmt, print}
        let name = "world";
        print("Hello, " + name + "!\n")
        "#,
    );

    assert!(
        refusal.contains("no witness") && refusal.contains("Add(Str)"),
        "expected the missing witness, got: {refusal}"
    );
    assert!(
        refusal
            .contains("`Str/concat` joins two texts\n│  `Fmt/render` builds a text from a format"),
        "expected what is written instead, got: {refusal}"
    );
}

/// The same operator at a type of the program's own names no function of text: what joins two of them is its author's to say.
#[test]
fn adding_two_values_of_another_type_names_no_function_of_text() {
    let refusal = error(
        r#"
        use /std/{Io}
        struct Point: Type { x: /std/Nat }
        let p = Point { x = 1 };
        let q = p + p;
        Io/pure(())
        "#,
    );

    assert!(refusal.contains("no witness"), "{refusal}");
    assert!(!refusal.contains("joins two texts"), "{refusal}");
}
