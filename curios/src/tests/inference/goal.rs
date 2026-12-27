//! Where a written `?` is reported from.
//!
//! A goal is never accepted in a compiled program, so what these check is the *report*: which scope it names and at which position, for each syntactic place a goal may be written.

use {crate::test_support::*, curios_common::fill};

#[test]
fn a_goal_in_a_local_let_annotation_is_reported() {
    // `let y : ? = e` inside a body lowers to the same bare metavariable the typeless `let y = e` does, marked as a goal. The goal takes the annotation path, where the check solves it and the report carries the solution, exactly as a top-level `let y : ? = e` is reported; the typeless let's inference path would discard it unelaborated, leaving nothing for zonk to report and a program with a `?` in it compiling.
    let source = r#"
        use /std/{Nat}

        let g(x : Nat) -> Nat =>
            let y : ? = x + 1;
            y;

        /std/print("unreachable\n")
        "#;
    let error = typecheck(source).expect_err("a program with a written goal never compiles");
    assert!(error.contains("└─ [goal]"), "{error}");
    assert!(error.contains("`Nat` inferred"), "{error}");
}

#[test]
fn a_goal_as_a_lambda_domain_is_reported() {
    // `elaborate_func_infer` refuses a lambda whose domain nothing pins only where that domain is a silent hole: a written `?` domain is a question rather than a failure to infer, so the goal rides on, is solved by the application, and is reported with its solution.
    let source = r#"
        use /std/{Nat}

        let h = (x : ?) => x;
        let r = h(1);

        /std/print("unreachable\n")
        "#;
    let error = typecheck(source).expect_err("a program with a written goal never compiles");
    assert!(error.contains("└─ [goal]"), "{error}");
    assert!(error.contains("`Nat` inferred"), "{error}");
}

#[test]
fn a_goal_as_a_scrutinee_or_a_guard_is_reported_at_the_type_its_arms_name() {
    // A scrutinee is inferred, so a written goal there has a stand-in for its type that nothing has decided. The arms name the carrier — `true` and `false` a `Bool`, as a guard is one, `0` a `Nat`, `0x[]` a `Bytes`, `[]` a list — and the stand-in is held to it, so the goal is reported at that type rather than the match refused for a scrutinee of no carrier.
    let source = r#"
        use /std/{Bool, Bytes, List, Nat, Option}

        let a(k: Nat) -> Nat => match ? | true => k | false => 0 end;
        let b(o: Option(Nat)) -> Nat => match o | some(k), ? => k | _ => 0 end;
        let c(o: Option(Nat)) -> Nat => match o | some(k), k > 2, ? => k | _ => 0 end;
        let d(k: Nat) -> Nat => match ? | 0 => k | _ + 1 => 0 end;
        let e(k: Nat) -> Nat => match ? | 0x[] => k | 0x[_, .._] => 0 end;
        let f(k: Nat) -> Nat => match ? | [] => k | [_, .._] => 0 end;

        /std/print("unreachable\n")
        "#;
    let error = typecheck(source).expect_err("a program with a written goal never compiles");

    assert_eq!(error.matches("└─ [goal]").count(), 6, "{error}");
    assert!(!error.contains("[error]"), "{error}");
    for expected in [
        "`Bool` expected",
        "`Nat` expected",
        "`Bytes` expected",
        "`List(?)` expected",
    ] {
        assert!(error.contains(expected), "{error}");
    }
}

/// The program that declares `lemma` and leaves its use, at the type `goal` over the binders `scope`, as `answer`.
fn answered(lemma: &str, scope: &str, goal: &str, answer: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Option, prove}
        use /std/Bool/{Holds}
        use /std/ops/{Eql}
        pub induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
        pub let ${lemma};
        pub let used(${scope}) -> ${goal} => ${answer};
        /std/print("ok")
        "#,
        lemma,
        scope,
        goal,
        answer,
    )
}

/// A goal is offered the call an author would write there, its hidden arguments inferred as a written call's are: from an operation or a comparison the goal is stated by, and from a function type applied. Each offer compiles where the goal stood.
#[test]
fn a_goal_is_offered_a_call_whose_arguments_the_call_infers() {
    for (lemma, scope, goal, offered) in [
        (
            "minus(@a: Nat, @b: Nat, _g: Gap(a)) -> Gap(a - b) => Gap/gap(a - b)",
            "x: Nat, y: Nat, h: Gap(y), g: Gap(x)",
            "Gap(x - y)",
            "minus(g)",
        ),
        (
            "below(@a: Nat, @b: Nat, p: Holds(a < b)) -> Holds(a <= b) => prove()",
            "x: Nat, y: Nat, z: Nat, q: Holds(z < y), p: Holds(x < y)",
            "Holds(x <= y)",
            "below(p)",
        ),
        (
            "times(@a: Nat, @b: Nat, _p: Gap(a), _q: Gap(b)) -> Gap(a * b) => Gap/gap(a * b)",
            "x: Nat, y: Nat, h: Gap(y), g: Gap(x)",
            "Gap(x * y)",
            "times(g, h)",
        ),
        (
            "under(@F: (Type) -> Type, @A: Type, x: F(A)) -> F(A) => x",
            "@M: (Type) -> Type, m: M(Nat)",
            "M(Nat)",
            "under(m)",
        ),
    ] {
        let report = error(&answered(lemma, scope, goal, "?"));
        assert!(report.contains(&format!("? ≈ {offered}\n")), "{report}");
        assert_eq!(run(&answered(lemma, scope, goal, offered)), b"ok");
    }
}

/// A call elaboration refuses is no offer: `shown(A, A)` has every argument its types ask for and no witness that two types are compared by, and nothing gives `phantom(n)` its hidden type.
#[test]
fn a_goal_is_offered_no_call_that_would_be_refused() {
    let shown = "shown(@A: Type, use Eql(A), a: A, b: A) -> Option(Bool) => Option/some(a == b)";
    let report = error(&answered(shown, "@A: Type, _a: A", "Option(Bool)", "?"));
    assert!(!report.contains("≈ shown"), "{report}");

    let report = error(&answered(shown, "a: Nat", "Option(Bool)", "?"));
    assert!(report.contains("? ≈ shown(a, a)\n"), "{report}");

    for (lemma, is_offered) in [
        ("phantom(@A: Type, n: Nat) -> Gap(n) => Gap/gap(n)", false),
        (
            "phantom(@A: Type, n: Nat, _a: A) -> Gap(n) => Gap/gap(n)",
            true,
        ),
    ] {
        let report = error(&answered(lemma, "n: Nat", "Gap(n)", "?"));
        assert_eq!(report.contains("≈ phantom("), is_offered, "{report}");
    }
}

/// One call is offered once, whichever pools find it: the constructor of a goal's family is tried for the family and as a name the module mentions, and an index it states as its payload is spelled as the goal spells it by both.
#[test]
fn a_constructor_found_twice_is_offered_once() {
    for (goal, other) in [
        ("Gap(x * y)", "other() -> Gap(3) => Gap/gap(3)"),
        ("Gap(x * y)", "other() -> Nat => 3"),
        ("Gap(x)", "other() -> Gap(3) => Gap/gap(3)"),
    ] {
        let report = error(&answered(other, "x: Nat, y: Nat", goal, "?"));
        let offered = goal.replace("Gap(", "≈ Gap/gap(");
        assert_eq!(report.matches(&offered).count(), 1, "{other}: {report}");
    }
}

/// A hidden bound nothing proves is offered as a hole of its own, under its mark and at its place: a hidden argument before it in its run holds its place as `@_`.
#[test]
fn a_bound_an_offer_leaves_open_stands_at_its_own_place() {
    let small = "small(@n: Nat, @p: Holds(n < 10), _g: Gap(n)) -> Gap(0) => Gap/gap(0)";
    let scope = "n: Nat, g: Gap(n)";
    let report = error(&answered(small, scope, "Gap(0)", "?"));
    assert!(report.contains("? ≈ small(@_, @?, g)\n"), "{report}");

    let pasted = error(&answered(small, scope, "Gap(0)", "small(@_, @?, g)"));
    assert!(pasted.contains("`Holds(n < 10)` expected"), "{pasted}");

    let scope = "n: Nat, g: Gap(n), _p: Holds(n < 3)";
    let report = error(&answered(small, scope, "Gap(0)", "?"));
    assert!(report.contains("? ≈ small(g)\n"), "{report}");
    assert_eq!(run(&answered(small, scope, "Gap(0)", "small(g)")), b"ok");
}

/// A constructor the goal's index spells whole is offered as the call it is: with its bound where nothing proves it, and as it stands where a fact in scope does. Written without it, it is refused.
#[test]
fn a_constructor_is_offered_with_the_bound_nothing_proves() {
    let row = "made() -> Nat => 0;\n        pub induct Row: (Nat) -> Type | kept(n: Nat, @_: Holds(n < 10)): (n) end\n        pub let other() -> Nat => 1";
    let report = error(&answered(row, "k: Nat", "Row(k)", "?"));
    assert!(report.contains("? ≈ Row/kept(k, @?)\n"), "{report}");
    assert!(!report.contains("≈ Row/kept(k)\n"), "{report}");

    let pasted = error(&answered(row, "k: Nat", "Row(k)", "Row/kept(k)"));
    assert!(pasted.contains("undischarged bound"), "{pasted}");

    let scope = "k: Nat, _p: Holds(k < 5)";
    let report = error(&answered(row, scope, "Row(k)", "?"));
    assert!(report.contains("? ≈ Row/kept(k)\n"), "{report}");
    assert_eq!(run(&answered(row, scope, "Row(k)", "Row/kept(k)")), b"ok");
}

/// A binder is placed only where its own type is held to the slot's: `shaped`'s second argument waits for its first, and so says nothing of what may stand there, a number no more than a function.
#[test]
fn a_binder_is_offered_for_no_slot_whose_type_waits() {
    let shaped = r#"Shape(n: Nat) -> Type => match n | 0 => Gap(0) | _ => Gap(1) end;
        pub let shaped(n: Nat, _c: Holds(n < 5)) -> Shape(n) =>
            match n | 0 => Gap/gap(0) | _ => Gap/gap(1) end"#;

    for scope in ["k: Nat", "f: (@k: Nat, Gap(k)) -> Nat"] {
        let report = error(&answered(shaped, scope, "Gap(1)", "?"));
        assert!(report.contains("? ≈ Gap/gap(1)\n"), "{report}");
        assert!(!report.contains("≈ shaped("), "{report}");
    }
}

/// A witness being declared answers no goal of its own yet, and will once it is declared, so what is reported from inside it leaves out what the call takes from its arguments as a report outside it does: the call's `use` slot is held as it stands, and not looked for.
#[test]
fn a_report_inside_a_witness_leaves_out_what_a_call_over_it_gives_back() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/ops/{Eql}
        induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
        let alike(@A: Type, use Eql(A), a: A, n: Nat) -> Nat =>
            match a == a | true => n | false => 0 end;
        struct Own: pub Type { Nat }
        satisfy Eql(Own) {
            eql(a, b) =>
                let _kept(g: Gap(alike(@Own, a, b.0))) -> Gap(2) => ?;
                true,
        }
        /std/print("no")
        "#,
    );

    assert!(report.contains("g : Gap(alike(a, b.0))"), "{report}");
}

/// The program whose `made` takes `held` and leaves a value of `due` as `answer`, under a `use` of `imports`.
fn made(imports: &str, held: &str, due: &str, answer: &str) -> String {
    fill!(
        r#"
        use /std/{${imports}}
        let made(held: ${held}) -> ${due} => ${answer};
        /std/print("ok")
        "#,
        imports,
        held,
        due,
        answer,
    )
}

/// A goal is offered what the module of its type makes of what is held, whether or not a `use` brought the module, under the name its reader writes it by there, and however many names the program imports ahead of it. Each offer compiles where the goal stood.
#[test]
fn a_goal_is_offered_what_its_types_module_makes_of_what_is_held() {
    for (imports, held, due, offered) in [
        ("Str, Path", "Str", "Path", "Path/of_str(held)"),
        ("Str", "Str", "/std/Path", "/std/Path/of_str(held)"),
        (
            "Bytes",
            "Bytes",
            "/std/Str",
            "/std/Str/of_bytes_lossy(held)",
        ),
        (
            "Str, List, Map, Char, Path",
            "Str",
            "Path",
            "Path/of_str(held)",
        ),
    ] {
        let report = error(&made(imports, held, due, "?"));
        assert!(report.contains(&format!("? ≈ {offered}\n")), "{report}");
        assert_eq!(run(&made(imports, held, due, offered)), b"ok");
    }
}

/// Where a value in scope stands at the goal as it is, nothing is made for it, and a function of the program's own keeps its line.
#[test]
fn a_goal_a_value_in_scope_meets_is_offered_nothing_its_types_module_makes() {
    let report = error(
        r#"
        use /std/{Nat}
        let pad(_: Nat, text: /std/Str) -> /std/Str => text;
        let made(held: /std/Str) -> /std/Str => ?;
        /std/print("ok")
        "#,
    );

    assert!(report.contains("? ≈ held\n"), "{report}");
    assert!(report.contains("? ≈ pad(?, held)\n"), "{report}");
    assert!(!report.contains("≈ /std/Str/"), "{report}");
}

/// What no `use` brought is offered only with every explicit argument written, a bound of it open where nothing proves it: `/std/Str/repeat(?, held)` would say of a number held only that the module has it. An intrinsic's type is declared in no module, so a `Nat` is offered nothing the program has not named.
#[test]
fn a_goal_is_offered_no_unimported_call_with_an_argument_left_open() {
    let imported = error(&made("Str", "/std/Nat", "Str", "?"));
    assert!(imported.contains("? ≈ Str/repeat(?, held)\n"), "{imported}");
    let unimported = error(&made("Bool", "/std/Nat", "/std/Str", "?"));
    assert!(!unimported.contains("repeat("), "{unimported}");

    let bounded = error(&made("Nat", "Nat", "/std/http/Status", "?"));
    assert!(
        bounded.contains("? ≈ /std/http/Status/of(held, @?)\n"),
        "{bounded}"
    );

    let imported = error(&made("Str", "Str", "/std/Nat", "?"));
    assert!(imported.contains("? ≈ Str/"), "{imported}");
    let unimported = error(&made("Bool", "/std/Str", "/std/Nat", "?"));
    assert!(!unimported.contains('≈'), "{unimported}");
}

/// The program whose `made` takes `scope` and leaves a value of `due` as a goal, under a `use` of `imports`, and what the goal is offered.
fn fits(imports: &str, scope: &str, due: &str) -> Vec<String> {
    let report = error(&fill!(
        r#"
        use /std/{${imports}}
        let made(${scope}) -> ${due} => ?;
        /std/print("ok")
        "#,
        imports,
        scope,
        due,
    ));

    report
        .lines()
        .filter_map(|line| Some(line.split_once("? ≈ ")?.1.to_owned()))
        .collect()
}

/// What a goal is offered is found however many names its program imports, and is the same in whatever order its `use` line names their modules: of a number, the text it is written as, `Nat` first or last of five modules; and of four values, each with a text of its own, the same three lines.
#[test]
fn a_goal_is_offered_the_same_in_whatever_order_its_program_imports() {
    let last = fits("Str, List, Map, Char, Nat", "n: Nat", "Str");
    assert_eq!(last, fits("Nat, Str, List, Map, Char", "n: Nat", "Str"));
    assert_eq!(last[0], "Nat/to_str(n)");

    let scope = "a: Bool, b: Flt, c: Int, d: Nat";
    let written = fits("Bool, Flt, Int, Nat, Str", scope, "Str");
    assert_eq!(written, fits("Str, Nat, Int, Flt, Bool", scope, "Str"));
    assert_eq!(
        written,
        ["Bool/to_str(a)", "Flt/to_hex_str(b)", "Flt/to_str(b)"]
    );
}
