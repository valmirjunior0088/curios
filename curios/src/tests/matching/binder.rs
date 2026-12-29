//! A binder beside a concrete pattern: the cases a row is reached under, the value no arm matches, and the arm no value reaches.

use {crate::test_support::*, curios_common::fill};

/// `function` put to `calls` over `z`, a `Nat` that is zero: the answers as one numeral, the first call's in the units, the second's in the tens. Once with `z` written `0`, which leaves every call for the compiler to fold, and once with a zero no fold reads, which leaves each to run.
fn answers(function: &str, calls: &[&str]) -> [Vec<u8>; 2] {
    let answer = calls
        .iter()
        .enumerate()
        .map(|(place, call)| format!("{} * {call}", 10usize.pow(place as u32)))
        .collect::<Vec<_>>()
        .join(" + ");

    ["0", "List/length(Proc/args()!)"].map(|zero| {
        run(&fill!("use /std/{Bool, Bytes, List, Nat, Option, Proc}\n${function}\ndef main() -> /std/Io({}) => let z = ${zero};\n/std/print(Nat/to_str(${answer}));\nmain()\n", function, zero, answer))
    })
}

// A row that writes a binder where other rows name a case is reached under each of those cases, and under every case no row names. Each match answers what its arms state at every input, folded and executed.
#[test]
fn a_binder_beside_a_concrete_pattern_answers_as_its_arms_state() {
    let options = [
        "f(Option/some(1 + z), Option/some(2 + z))",
        "f(Option/some(1 + z), Option/none())",
        "f(Option/none(), Option/some(5 + z))",
        "f(Option/none(), Option/none())",
    ];

    for (function, calls, expected) in [
        (
            "def f(a: Option(Nat), b: Option(Nat)) -> Nat =>\n    match (a, b) | (some(x), some(y)) => x + y | (_, none()) => 7 | (none(), some(y)) => y end;",
            &options[..],
            "7573",
        ),
        (
            "def f(a: Option(Nat), flag: Bool) -> Nat =>\n    match (a, flag) | (_, true) => 1 | (some(x), false) => x | (none(), false) => 0 end;",
            &[
                "f(Option/some(5 + z), z == 0)",
                "f(Option/none(), z == 0)",
                "f(Option/some(5 + z), z == 1)",
                "f(Option/none(), z == 1)",
            ],
            "511",
        ),
        (
            "def f(p: Bool, q: Bool) -> Nat =>\n    match (p, q) | (true, true) => 1 | (_, false) => 2 | (false, true) => 3 end;",
            &[
                "f(z == 0, z == 0)",
                "f(z == 0, z == 1)",
                "f(z == 1, z == 1)",
                "f(z == 1, z == 0)",
            ],
            "3221",
        ),
        (
            "def f(a: Option(Nat), b: Option(Nat)) -> Nat =>\n    match (a, b) | (some(x), some(y)) => x + y | _ => 9 end;",
            &options[..],
            "9993",
        ),
        (
            "def f(a: Option(Nat), b: Option(Nat)) -> Nat =>\n    match (a, b) | (some(_), _) => 1 | (_, _) => 2 end;",
            &[options[0], options[3]],
            "21",
        ),
        (
            "def f(m: Option(Option(Nat))) -> Nat =>\n    match m | some(some(x)) => x | some(_) => 7 | none() => 1 end;",
            &[
                "f(Option/some(Option/some(3 + z)))",
                "f(Option/some(Option/none()))",
                "f(Option/none())",
            ],
            "173",
        ),
        (
            "def f(xs: List(Nat), ys: List(Nat)) -> Nat =>\n    match (xs, ys) | ([], _) => 1 | ([_, .._], []) => 2 | ([x, .._], [y, .._]) => x + y end;",
            &["f([], [1 + z])", "f([1 + z], [])", "f([3 + z], [4 + z])"],
            "721",
        ),
        (
            "def f(n: Nat, b: Bool) -> Nat =>\n    match (n, b) | (_, true) => 1 | (0, false) => 0 | (k + 1, false) => k end;",
            &[
                "f(z, z == 0)",
                "f(4 + z, z == 0)",
                "f(4 + z, z == 1)",
                "f(z, z == 1)",
            ],
            "311",
        ),
        (
            "def f(m: Option(Nat)) -> Nat =>\n    match m | some(5) => 1 | some(n) => n | none() => 0 end;",
            &[
                "f(Option/some(5 + z))",
                "f(Option/some(7 + z))",
                "f(Option/none())",
            ],
            "71",
        ),
        (
            "struct P: Type { a: Option(Nat), b: Nat }\ndef f(p: P) -> Nat =>\n    match p | P { a = some(x), b } => x + b | q => q.b end;",
            &[
                "f(P { a = Option/some(1 + z), b = 2 })",
                "f(P { a = Option/none(), b = 5 + z })",
            ],
            "53",
        ),
    ] {
        for answer in answers(function, calls) {
            assert_eq!(answer, expected.as_bytes(), "{function}");
        }
    }
}

// Rows of one constructor meet its payloads each by its own marks: one may write a hidden payload another leaves out.
#[test]
fn rows_of_one_constructor_may_write_different_hidden_payloads() {
    let function = r#"
        induct V: (length: Nat) -> Type
        | nil(): (0)
        | cons(@k: Nat, head: Nat, tail: V(k)): (k + 1)
        end
        def f(n: Nat, v: V(n), w: V(n)) -> Nat =>
            match (v, w)
            | (cons(x, _), cons(@j, y, _)) => x + y + j
            | (nil(), _) => 0
            end;
        "#;

    for answer in answers(
        function,
        &["f(1, V/cons(1 + z, V/nil()), V/cons(2 + z, V/nil()))"],
    ) {
        assert_eq!(answer, b"3");
    }
}

// A constructor the scrutinee's indices rule out is no case a binder row is put under: `v: V(n + 1)` is no `nil()`, so the row that writes `_` there is reached under `cons` alone, and the match has no arm for anything else.
#[test]
fn a_binder_row_is_under_no_case_inversion_rules_out() {
    let function = r#"
        induct V: (length: Nat) -> Type
        | nil(): (0)
        | cons(@k: Nat, head: Nat, tail: V(k)): (k + 1)
        end
        def f(n: Nat, v: V(n + 1), b: Bool) -> Nat =>
            match (v, b)
            | (cons(x, _), true) => x
            | (_, false) => 9
            end;
        "#;

    for answer in answers(
        function,
        &[
            "f(0, V/cons(4 + z, V/nil()), z == 0)",
            "f(0, V/cons(4 + z, V/nil()), z == 1)",
        ],
    ) {
        assert_eq!(answer, b"94");
    }
}

// A row's body rests on what its own pattern states, wherever the tree puts the row: `(_, true)` is reached under `some` and under `none`, cases it does not state, and the bound `g` asks for is decided by the `true` it does.
#[test]
fn a_row_rests_on_its_own_case_under_cases_it_does_not_state() {
    let function = r#"
        use /std/Bool/{Holds}
        def g(c: Bool, @ok: Holds(c)) -> Nat => 1;
        def f(p: {Option(Nat), Bool}) -> Nat =>
            match p
            | (_, true) => g(p.1)
            | (some(x), false) => x
            | (none(), false) => 0
            end;
        "#;

    for answer in answers(
        function,
        &[
            "f((Option/some(5 + z), z == 0))",
            "f((Option/none(), z == 0))",
            "f((Option/some(5 + z), z == 1))",
        ],
    ) {
        assert_eq!(answer, b"511");
    }
}

// A row a binder of its own puts under one case alone is that case's arm, resting on it as a row that writes the case does: beside `0` a binder is the successor's, at the top and nested under a successor, and beside `true` it is `false`, so each bound asked there is met.
#[test]
fn a_binder_the_arms_before_it_leave_one_case_rests_on_that_case() {
    let function = r#"
        use /std/Bool/{Holds}
        def positive(n: Nat, @ok: Holds(0 < n)) -> Nat => n;
        def past_one(n: Nat, @ok: Holds(1 < n)) -> Nat => n;
        def off(b: Bool, @ok: Holds(Bool/not(b))) -> Nat => 7;
        def f(n: Nat) -> Nat => match n | 0 => 0 | m => positive(m) end;
        def g(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => match p | 0 => 1 | _ => past_one(n) end end;
        def h(b: Bool) -> Nat => match b | true => 0 | c => off(c) end;
        "#;

    for answer in answers(function, &["f(3 + z)", "g(4 + z)", "h(z == 1)"]) {
        assert_eq!(answer, b"743");
    }
}

// So it is of a run, whose cases are the empty one and an element ahead of what follows it, and of the one constructor a family without indices is left: past `[]` a binder is not empty, and past `[]` and `[_]` neither is what follows the first element, which a heap kept in a list asks for; past `none()` it is a `some`.
#[test]
fn a_binder_rests_on_the_runs_or_the_one_constructor_it_is_left() {
    let function = r#"
        induct Way: Type | near() | far() | by(n: Nat) end
        def first(xs: List(Nat)) -> Nat => match xs | [] => 0 | _ => List/get(xs, 0) end;
        def named(xs: List(Nat)) -> Nat => match xs | [] => 0 | ys => match ys | [y, .._] => y end end;
        def second(xs: List(Nat)) -> Nat => match xs | [] => 0 | [_] => 1 | _ => List/get(xs, 1) end;
        def after(xs: List(Nat)) -> Nat => match xs | [] => 0 | [_] => 1 | [_, ..rest] => List/get(rest, 0) end;
        def byte(b: Bytes) -> Nat => match b | 0x[] => 0 | c => match c | 0x[_, .._] => Bytes/length(b) - 1 end end;
        def held(o: Option(Nat)) -> Nat => match o | none() => 0 | p => match p | some(n) => n end end;
        def last(w: Way) -> Nat => match w | near() => 0 | far() => 1 | v => match v | by(n) => n end end;
        "#;
    let calls = [
        "first([3 + z, 9])",
        "named([4 + z])",
        "second([9, 5 + z])",
        "after([9, 6 + z, 9])",
        "byte(0x[00, 00])",
        "held(Option/some(7 + z))",
        "last(Way/by(8 + z))",
    ];

    for answer in answers(function, &calls) {
        assert_eq!(answer, b"8716543");
    }
}

// Where more than one case is left it rests on none: a run of one element leaves the empty list and the longer ones, a guarded arm leaves its own case, and one constructor named of three leaves two. And over a family with indices the scrutinee keeps the type it was declared at, which a call written over it may rest on.
#[test]
fn a_binder_left_more_than_one_run_or_constructor_rests_on_none() {
    for (function, value) in [
        (
            "def f(xs: List(Nat)) -> Nat => match xs | [_] => 0 | _ => List/get(xs, 0) end;",
            "`List/length(xs) = 0`",
        ),
        (
            "def f(xs: List(Nat), c: Bool) -> Nat => match xs | [], c => 0 | _ => List/get(xs, 0) end;",
            "`List/length(xs) = 0`",
        ),
        (
            "induct Way: Type | near() | far() | by(n: Nat) end\ndef f(w: Way) -> Nat => match w | near() => 0 | v => match v | by(n) => n end end;",
            "no arm matches",
        ),
    ] {
        let error = error(&fill!(
            "use /std/{Bool, List, Nat}\n${function}\n/std/print(\"\")\n",
            function
        ));
        assert!(error.contains(value), "`{function}`: {error}");
    }

    typecheck(
        r#"
        use /std/{List, Nat}
        induct Vect: (n: Nat) -> Type
        | nil(): (0)
        | cons(@n: Nat, x: Nat, rest: Vect(n)): (n + 1)
        end
        use /Vect/{cons, nil}
        def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, v: Vect(List/length(xs))) -> Nat =>
            match v | nil() => 0 | _ => g(xs, v) end;
        /std/print("")
        "#,
    )
    .unwrap_or_else(|refusal| panic!("a family with an index: {refusal}"));
}

// A row a binder of its own puts under several cases is typed once, resting on none of them: `(_, _)` is reached at `0` beside `false` and at every successor, and `h(n)`, true at each by its own case, holds at neither as `n` stands; reached at the successor alone, the same call is met.
#[test]
fn a_binder_reached_at_several_cases_rests_on_none_of_them() {
    let source = |arms: &str| {
        fill!(
            "use /std/{Bool, Eq, Nat}\n\ndef h(n: Nat) -> Bool => match n | 0 => true | _ + 1 => true end;\ndef pin(n: Nat, _ok: Eq()(h(n), true)) -> Nat => n;\ndef f(n: Nat) -> Nat => ${arms};\n\n/std/print(Nat/to_str(f(5)))\n",
            arms
        )
    };

    let error = error(&source(
        "match (n, n == 3) | (0, true) => 0 | (_, _) => pin(n, Eq/refl()) end",
    ));
    assert!(
        error.starts_with("type mismatch") && error.contains("`h(n)` and `true` differ"),
        "{error}"
    );
    assert_eq!(
        run(&source("match n | 0 => 0 | _ => pin(n, Eq/refl()) end")),
        b"5"
    );
}

// A value no arm matches is reported as the pattern that matches it: the cases read on the way to it, and `_` wherever none was.
#[test]
fn a_value_no_arm_matches_is_reported_as_its_pattern() {
    for (signature, arms, value) in [
        (
            "a: Option(Nat), b: Option(Nat)",
            "match (a, b) | (some(x), some(y)) => x + y | (none(), none()) => 0 end",
            "(none(), some(_))",
        ),
        (
            "m: Option(Option(Nat))",
            "match m | some(some(x)) => x | none() => 0 end",
            "some(none())",
        ),
        ("b: Bool", "match b | true => 1 end", "false"),
        ("b: List(Nat)", "match b | [] => 0 end", "[_, .._]"),
        ("b: Nat", "match b | p + 1 => p end", "0"),
        ("b: Bytes", "match b | 0x[] => 0 end", "0x[_, .._]"),
        ("b: Nat", "match b | 0 => 1 | 1 => 2 end", "2"),
        (
            "b: Option(Nat)",
            "match b | some(5) => 1 | some(6) => 2 | none() => 0 end",
            "some(0)",
        ),
    ] {
        let source = fill!(
            "use /std/{Bool, Bytes, List, Nat, Option}\ndef f(${signature}) -> Nat =>\n    ${arms};\n/std/print(\"\")\n",
            signature,
            arms
        );

        let error = error(&source);
        assert!(
            error.contains(&format!("no arm matches `{value}`")),
            "{source:?} reported {error}"
        );
    }
}

// The cases of one dispatch that no arm matches are told at once, in the order its family declares them, a nested one as the value it is of: three by name, and how many more no arm names. A case its indices rule out is none of them, and neither is one the facts in scope refute, asked after the first was refused as it would have been before it.
#[test]
fn every_case_no_arm_matches_is_told_at_once() {
    for (function, told, untold) in [
        (
            "def f(l: Light) -> Nat => match l | red() => 0 end;",
            &[
                "no arm matches `amber()`\n",
                "no arm matches `green()` either",
            ][..],
            "`red()`",
        ),
        (
            "def f(o: Option(Light)) -> Nat => match o | some(red()) => 0 | none() => 1 end;",
            &[
                "no arm matches `some(amber())`\n",
                "no arm matches `some(green())` either",
            ],
            "`none()`",
        ),
        (
            "def f(l: Light) -> Nat => match l | red() => 0 | amber() => 1 end;",
            &["no arm matches `green()`\n"],
            " either",
        ),
        (
            "def f(k: Key) -> Nat => match k | up() => 0 end;",
            &[
                "no arm matches `down()`\n",
                "no arm matches `left()`, `right()` either\n│  no arm names 2 cases more\n",
            ],
            "`fire()`",
        ),
        (
            "def f(a: At(0)) -> Nat => match a | zero() => 0 end;",
            &[
                "no arm matches `any(_)`\n",
                "no arm matches `also(_)` either\n│  write the arms",
            ],
            "`one()`",
        ),
        (
            "def lit(l: Light) -> Bool => match l | green() => false | _ => true end;\ndef f(l: Light, @q: Holds(lit(l))) -> Nat => match l | red() => 0 end;",
            &["no arm matches `amber()`\n"],
            "`green()`",
        ),
    ] {
        let report = error(&fill!(
            "use /std/{Bool, Nat, Option}\nuse /std/Bool/{Holds}\ninduct Light: pub Type | red() | amber() | green() end\ninduct Key: pub Type | up() | down() | left() | right() | fire() | quit() end\ninduct At: (Nat) -> Type | zero(): (0) | one(): (1) | any(n: Nat): (n) | also(n: Nat): (n) end\n${function}\n/std/print(\"\")\n",
            function
        ));

        assert!(
            told.iter().all(|told| report.contains(told)) && !report.contains(untold),
            "{report}"
        );
    }
}

// An arm written after one it is a case of is reached by no value, and so is a final `_` after arms that cover every case: each is refused where it is written, with an arm before it that takes its values.
#[test]
fn an_arm_no_value_reaches_is_refused() {
    for (source, arm) in [
        (
            "use /std/{Nat, Option}\n\ndef f(m: Option(Option(Nat))) -> Nat =>\n    match m\n    | some(_) => 0\n    | some(some(x)) => x\n    | none() => 1\n    end;\n\n/std/print(Nat/to_str(f(Option/none())))\n",
            "│  6 │     | some(some(x)) => x\n│    │       ^^^^^^^^^^^^^",
        ),
        (
            "use /std/{Bool, Nat}\n\ndef f(b: Bool) -> Nat =>\n    match b\n    | true => 1\n    | false => 0\n    | _ => 2\n    end;\n\n/std/print(Nat/to_str(f(true)))\n",
            "│  7 │     | _ => 2\n│    │       ^",
        ),
        (
            "use /std/{Nat, Option}\n\ndef f(o: Option(Nat)) -> Nat =>\n    match o\n    | x => 0\n    | some(y) => y\n    end;\n\n/std/print(Nat/to_str(f(Option/some(3))))\n",
            "│  6 │     | some(y) => y\n│    │       ^^^^^^^",
        ),
    ] {
        let error = error(source);
        assert!(
            error.contains("unreachable arm") && error.contains(arm),
            "{source:?} reported {error}"
        );
    }
}

// Two arms that match one value, neither a case of the other, would mean one thing in one order and another in the other: the match is refused with the value they share, which is the arm that parts them.
#[test]
fn two_arms_that_meet_are_refused_with_the_value_they_share() {
    let source = r#"
        use /std/{Bool, Nat}
        def f(p: Bool, q: Bool) -> Nat =>
            match (p, q) | (true, _) => 1 | (_, true) => 2 | (false, false) => 3 end;
        /std/print(Nat/to_str(f(true, true)))
        "#;

    let error = error(source);
    assert!(
        error.contains("the arms `(true, _)` and `(_, true)` both match `(true, true)`"),
        "unexpected error: {error}"
    );
}

// A struct pattern names the structure it matches: one written under another head is refused, though both declare the field it reads.
#[test]
fn a_struct_pattern_names_the_structure_of_its_scrutinee() {
    let source = r#"
        use /std/{Nat}
        struct A: Type { x: Nat }
        struct B: Type { x: Nat }
        def f(a: A) -> Nat =>
            match a | B { x } => x end;
        /std/print(Nat/to_str(f(A { x = 1 })))
        "#;

    let error = error(source);
    assert!(
        error.contains("a `B` pattern matches a value of that structure"),
        "unexpected error: {error}"
    );
}

// A tuple pattern's label is held to the tuple's at its place where the pattern takes the tuple apart, whatever it writes there: one that names no field is refused at a `_` as at a binder.
#[test]
fn a_tuple_patterns_label_that_names_no_field_is_refused_at_a_wildcard_too() {
    for field in ["_", "m"] {
        let refused = error(&fill!(
            "use /std/{Nat}
            def f(t: {a: Nat, b: Nat}) -> Nat => match t | (z = ${field}, b = n) => n end;
            /std/print(Nat/to_str(f((a = 1, b = 2))))",
            field,
        ));

        assert!(
            refused.contains("field 0 is written `z`"),
            "`{field}`: {refused}"
        );
    }
}

// A tuple written at the head is its values, each a scrutinee of its own: an arm that states a case of one refines it, as an arm of a match on that value alone does. `g` asks for a proof of `c`, which the `true` its row writes decides, at both leaves the row reaches.
#[test]
fn a_tuple_written_at_the_head_is_matched_value_by_value() {
    let function = r#"
        use /std/Bool/{Holds}
        def g(c: Bool, @ok: Holds(c)) -> Nat => 1;
        def f(m: Option(Nat), c: Bool) -> Nat =>
            match (m, c)
            | (_, true) => g(c)
            | (some(x), false) => x
            | (none(), false) => 0
            end;
        "#;

    for answer in answers(
        function,
        &[
            "f(Option/some(5 + z), z == 0)",
            "f(Option/none(), z == 0)",
            "f(Option/some(5 + z), z == 1)",
        ],
    ) {
        assert_eq!(answer, b"511");
    }
}

// A struct pattern's head means one thing wherever a pattern is written. Under a `let` and a parameter it is held to the structure its binder is, as an arm's is to its scrutinee's, though both structures declare the field it reads; and a head that names nothing is refused as the name it is.
#[test]
fn a_struct_pattern_names_its_structure_at_every_binder() {
    let program = |function: &str| {
        fill!(
            r#"
            use /std/{Nat}
            struct A: Type { x: Nat }
            struct B: Type { x: Nat }
            ${function}
            /std/print(Nat/to_str(f(A { x = 3 })))
            "#,
            function
        )
    };
    // Each binder position, its head written `HEAD`, beside what the program prints under the structure's own name.
    let binders: [(&str, &[u8]); 2] = [
        ("def f(a: A) -> Nat => let HEAD { x } = a; x;", b"3"),
        ("def f(HEAD { x }: A) -> Nat => x;", b"3"),
    ];

    for (written, answer) in binders {
        let under = |head: &str| program(&written.replace("HEAD", head));
        assert_eq!(run(&under("A")), answer);

        let other = error(&under("B"));
        assert!(
            other.contains("a `B` pattern matches a value of that structure\n│  scrutinee: `A`"),
            "{other}"
        );
        let unknown = error(&under("Nope"));
        assert!(unknown.contains("`Nope` is not in scope"), "{unknown}");
    }
}

// A tuple pattern writes every field of its tuple, wherever a pattern is written: under a `let`, a parameter, a lambda's parameter, an arm and the row that cannot fail, one narrower than its tuple is refused, and one wider is refused by the same rule rather than by the projection past the tuple's end.
#[test]
fn a_tuple_pattern_takes_apart_every_field_of_its_tuple() {
    let program = |function: &str| {
        fill!(
            r#"
            use /std/{Nat}
            ${function}
            /std/print(Nat/to_str(f((1, 2, 3))))
            "#,
            function
        )
    };
    let binders = [
        "def f(t: {Nat, Nat, Nat}) -> Nat => let PATTERN = t; a;",
        "def f(PATTERN: {Nat, Nat, Nat}) -> Nat => a;",
        "def f(t: {Nat, Nat, Nat}) -> Nat => let g = (PATTERN: {Nat, Nat, Nat}) => a; g(t);",
        "def f(t: {Nat, Nat, Nat}) -> Nat => match t | PATTERN => a end;",
        "def f(t: {Nat, Nat, Nat}) -> Nat => match (t.0, t) | (0, _) => 0 | (_, PATTERN) => a end;",
    ];

    for written in binders {
        let under = |pattern: &str| program(&written.replace("PATTERN", pattern));
        assert_eq!(run(&under("(a, _, _)")), b"1", "{written}");

        for (pattern, fields) in [("(a, _)", "2 fields"), ("(a, _, _, _)", "4 fields")] {
            let error = error(&under(pattern));
            assert!(
                error.contains(&format!(
                    "a tuple pattern of {fields} matches a tuple of as many\n│  scrutinee: `{{Nat, Nat, Nat}}`"
                )),
                "{written}: {error}"
            );
        }
    }

    // Over a value that is no tuple, the refusal says what the value is and asks for no field it does not have.
    let error = error(&program(
        "def f(t: {Nat, Nat, Nat}) -> Nat => let (a, _) = t.0; a;",
    ));
    assert!(
        error.contains(
            "a tuple pattern matches a tuple\n│  scrutinee: `Nat`\n│  which is no tuple type"
        ),
        "{error}"
    );
    assert!(
        !error.contains("write a pattern for every field"),
        "{error}"
    );
    assert!(!error.contains("does not reduce"), "{error}");
}

/// A tuple pattern over a type that reduces to no former is told so: the type is shown as it is written, which alone says nothing against the pattern.
#[test]
fn a_tuple_pattern_over_a_type_that_does_not_reduce_says_so() {
    for (pattern, rule) in [
        ("(_, _)", "a tuple pattern matches a tuple"),
        ("()", "`()` matches the value of `{}`"),
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Nat}
            def f(@A: Type, t: A) -> Nat => match t | ${pattern} => 0 end;
            /std/print(Nat/to_str(f((1, 2))))
            "#,
            pattern
        ));
        assert!(
            error.contains(&format!(
                "{rule}\n│  scrutinee: `A`\n│  which does not reduce to a tuple type"
            )),
            "{pattern}: {error}"
        );
        assert!(
            !error.contains("write a pattern for every field"),
            "{pattern}: {error}"
        );
    }
}

/// Constructor arms over a structure are told that it has none and what its fields are, since what they are written for is what one of them holds: a failure's `why`, where they are written over the failure. A structure that is private where the match stands names no field, and a type that is no structure is told of none.
#[test]
fn constructor_arms_over_a_structure_are_told_its_fields() {
    let rule = "constructor arms match a value of an inductive type";
    let told = error(
        r#"
        use /std/{Io, Str}
        def said(e: Io/Error) -> Str => match e | not_found() => "none" | _ => "other" end;
        /std/print(said(Io/Error/of(Io/Error/not_found())))
        "#,
    );
    assert!(
        told.contains(&format!(
            "{rule}\n│  scrutinee: `Io/Error`\n│  a structure has no constructors, and is matched by its fields\n│  fields in order: `why`, `subject`"
        )),
        "{told}"
    );

    for held in [
        "pub mod m { pub struct P: Type { x: /std/Nat } pub def p: P = P { x = 1 }; }",
        "pub mod m { pub def p: /std/Nat = 1; }",
    ] {
        let told = error(&fill!(
            r#"
            ${held}
            /std/print(match m/p | some(_) => "some" end)
            "#,
            held
        ));
        assert!(
            told.contains(rule) && !told.contains("fields in order"),
            "{told}"
        );
    }
}

/// A tuple pattern over a structure is told the same: what takes one apart is its fields by name, a hidden one under its mark. One whose fields may not be read here is told that it is no tuple, and nothing of them.
#[test]
fn a_tuple_pattern_over_a_structure_is_told_its_fields() {
    let under = |held: &str| {
        error(&fill!(
            r#"
            ${held}
            let (read, _) = m/p;
            /std/print(/std/Nat/to_str(read))
            "#,
            held
        ))
    };
    let rule = "a tuple pattern matches a tuple\n│  scrutinee: `m/P`\n│  ";

    for (sort, told) in [
        (
            "pub Type",
            "a structure is no tuple, and is matched by its fields\n│  fields in order: `x`, `@low`\n",
        ),
        ("Type", "which is no tuple type\n"),
    ] {
        let error = under(&fill!(
            "pub mod m { use /std/{Nat} use /std/Bool/{Holds} pub struct P: ${sort} { x: Nat, @low: Holds(x < 9) } pub def p: P = P { x = 1 }; }",
            sort
        ));
        assert!(error.contains(&format!("{rule}{told}")), "{sort}: {error}");
    }
}

/// A constructor's arm, a match with no arms and a structure's pattern over a type that reduces to no former say what is not known of it, as a tuple's does.
#[test]
fn a_pattern_over_a_type_that_does_not_reduce_says_what_is_not_known() {
    for (arms, rule, known) in [
        (
            "| none() => 0",
            "constructor arms match a value of an inductive type",
            "an inductive type",
        ),
        (
            "",
            "a match with no arms matches a value of a type with no constructors",
            "an inductive type",
        ),
        (
            "| P { x } => x",
            "a `P` pattern matches a value of that structure",
            "a structure",
        ),
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Nat}
            struct P: Type { x: Nat }
            def f(@A: Type, t: A) -> Nat => match t ${arms} end;
            /std/print(Nat/to_str(f(1)))
            "#,
            arms
        ));
        assert!(
            error.contains(&format!(
                "{rule}\n│  scrutinee: `A`\n│  which is not known here to be {known}"
            )),
            "{arms}: {error}"
        );
    }
}

// A tuple pattern's label is the tuple's at the place it is written, as a literal's is, under a `let`, a parameter and an arm. One written out of its place is refused, beside an unlabeled field, which would read by its place what the label read by name, and beside another label.
#[test]
fn a_tuple_patterns_label_is_the_tuples_at_its_place() {
    for written in [
        "def f(t: {a: Nat, b: Nat}) -> Nat => let PATTERN = t; x * 10 + y;",
        "def f(PATTERN: {a: Nat, b: Nat}) -> Nat => x * 10 + y;",
        "def f(t: {a: Nat, b: Nat}) -> Nat => match t | PATTERN => x * 10 + y end;",
    ] {
        let under = |pattern: &str| {
            fill!(
                r#"
                use /std/{Nat}
                ${function}
                /std/print(Nat/to_str(f((a = 1, b = 2))))
                "#,
                function = written.replace("PATTERN", pattern)
            )
        };

        assert_eq!(run(&under("(x, y)")), b"12", "{written}");
        assert_eq!(run(&under("(a = x, b = y)")), b"12", "{written}");
        assert_eq!(run(&under("(a = y, x)")), b"21", "{written}");
        for pattern in ["(b = y, x)", "(b = y, a = x)"] {
            let error = error(&under(pattern));
            assert!(
                error.contains("field 0 is written `b`") && error.contains("expected: `a`"),
                "{written} at {pattern}: {error}"
            );
        }
    }
}

// Each arm writes a tuple's labels or leaves them out, whatever the arm before it does: a label is the tuple's at its place, so it says nothing of which field is read. Each arm's own are held to the tuple, not the first arm's alone.
#[test]
fn an_arm_writes_the_labels_another_leaves_out() {
    let under = |first: &str, second: &str| {
        fill!(
            r#"
            use /std/{Nat}
            def f(t: {a: Nat, b: Nat}) -> Nat => match t | ${first} => y | ${second} => x * 10 + y end;
            /std/print(Nat/to_str(f((a = 0, b = 7)) * 100 + f((a = 1, b = 2))))
            "#,
            first,
            second,
        )
    };

    for first in ["(a = 0, b = y)", "(0, y)", "(a = 0, y)"] {
        for second in ["(a = x, b = y)", "(x, y)", "(x, b = y)"] {
            assert_eq!(run(&under(first, second)), b"712", "{first} then {second}");
        }
        let error = error(&under(first, "(z = x, b = y)"));
        assert!(error.contains("field 0 is written `z`"), "{first}: {error}");
    }
}

// Each arm writes the fields of a structure it reads and leaves out the rest, whatever another arm writes: fewer of them, as many others, none, by label or by a bare name, which is the field it is spelled as, a hidden one, and one another arm splits under a case it does not name. `f` is put to a structure whose first field is zero, then to one where it is two.
#[test]
fn an_arm_leaves_out_the_fields_another_writes() {
    for (arms, answer) in [
        ("| P { x = 0 } => 1 | P { x = a, y = b } => a + b", b"71"),
        ("| P { x = 0, y = b } => b | P {} => 9", b"95"),
        ("| P { x = 0 } => 1 | P { y } => y", b"51"),
        ("| P { x = 0 } => 1 | P { y = b } => b", b"51"),
        ("| P { y = 0 } => 1 | P { x = a } => a", b"20"),
    ] {
        let function = fill!(
            "struct P: Type { x: Nat, y: Nat }\ndef f(p: P) -> Nat => match p ${arms} end;",
            arms
        );

        for answered in answers(
            &function,
            &["f(P { x = z, y = 5 })", "f(P { x = 2 + z, y = 5 })"],
        ) {
            assert_eq!(answered, answer, "{arms}");
        }
    }

    let hidden = "struct Q: Type { @k: Nat, v: Nat }\ndef f(q: Q) -> Nat => match q | Q { v = 0 } => 1 | Q { @k = k, v } => k + v end;";
    for answered in answers(
        hidden,
        &["f(Q { @k = 2, v = z })", "f(Q { @k = 2, v = 5 + z })"],
    ) {
        assert_eq!(answered, b"71");
    }

    let under_a_case = "struct S: Type { a: Option(Nat), b: Option(Nat) }\ndef f(s: S) -> Nat => match s | S { a = some(x), b = none() } => x | S { b = some(y) } => 10 + y | S {} => 99 end;";
    for answered in answers(
        under_a_case,
        &[
            "f(S { a = Option/some(1 + z), b = Option/none() })",
            "f(S { a = Option/some(1), b = Option/some(2 + z) })",
            "f(S { a = Option/none(), b = Option/some(3 + z) })",
            "f(S { a = Option/none(), b = Option/none() }) + z",
        ],
    ) {
        assert_eq!(answered, b"100421");
    }
}

// Arms that write different fields are held to every other rule of a match: two that share a value are refused with it, a value none matches is written with the fields of them all, and an arm of another structure is refused.
#[test]
fn arms_that_write_different_fields_are_refused_where_they_are_wrong() {
    for (arms, said) in [
        (
            "| P { x = 0 } => 1 | P { y = 0 } => 2 | P {} => 3",
            "both match `P { x = 0, y = 0 }`",
        ),
        (
            "| P { x = 0 } => 1 | P { x = a + 1, y = 0 } => a",
            "no arm matches `P { x = _ + 1, y = 1 }`",
        ),
        (
            "| P { x = 0 } => 1 | Q { x = a, y = b } => a + b",
            "one arm takes apart a `P`, another a `Q`",
        ),
    ] {
        let error = error(&fill!(
            "use /std/{Nat}\nstruct P: Type { x: Nat, y: Nat }\nstruct Q: Type { x: Nat, y: Nat }\ndef f(p: P) -> Nat => match p ${arms} end;\n/std/print(Nat/to_str(f(P { x = 1, y = 2 })))\n",
            arms
        ));

        assert!(error.contains(said), "{arms}: {error}");
    }
}

// `()` is the pattern of `{}` wherever a pattern is written, and of nothing else: it takes apart the value of `{}` under a `let`, a parameter, a lambda's parameter and an arm, in both checkers, and is refused over a value of another type.
#[test]
fn the_pattern_of_no_fields_takes_apart_the_unit_alone() {
    let source = r#"
        use /std/{Nat}
        def at_let(u: {}) -> Nat => let () = u; 1;
        def at_parameter((): {}) -> Nat => 2;
        def at_lambda(u: {}) -> Nat => let g: ({}) -> Nat = (()) => 3; g(u);
        def at_arm(u: {}) -> Nat => match u | () => 4 end;
        /std/print(Nat/to_str(at_let(()) * 1000 + at_parameter(()) * 100 + at_lambda(()) * 10 + at_arm(())))
        "#;
    assert_eq!(run(source), b"1234");

    // Under a binder the refusal stands at the `()` it is about, which has no name of its own to stand on; an arm's stands at its `match`, as a struct pattern's head does.
    for (written, at) in [
        ("def f(n: Nat) -> Nat => let () = n; n;", "()"),
        (
            "def f(n: Nat) -> Nat => let g: (Nat) -> Nat = (()) => 0; g(n);",
            "()",
        ),
        ("def f(n: Nat) -> Nat => match n | () => 0 end;", "match"),
    ] {
        let error = error(&fill!(
            "use /std/{Nat}\n${written}\n/std/print(Nat/to_str(f(1)))\n",
            written
        ));
        assert!(
            error.contains("`()` matches the value of `{}`\n│  scrutinee: `Nat`"),
            "{written}: {error}"
        );
        let column = written.find(at).expect("the place is written") + 1;
        assert!(
            error.contains(&format!("[error] 2:{column}")),
            "{written}: {error}"
        );
    }
}

// A pattern written in a shape its column does not have is wrong whichever arm reads it. A row written after an arm a guard rules out joins that arm's case, so the pattern is first met there, and the refusal states the pattern's shape alone, with no word of the dead arm it was met in.
#[test]
fn a_pattern_of_the_wrong_shape_is_refused_whatever_arm_reads_it() {
    let program = |pattern: &str| {
        fill!(
            r#"
            use /std/{Nat}
            struct A: Type { x: Nat }
            struct B: Type { x: Nat }
            def f(a: A, t: {Nat, Nat, Nat}) -> Nat =>
                match (0, a, t) | (1, _, _) => 0 | (_, ${pattern}) => x end;
            /std/print(Nat/to_str(f(A { x = 1 }, (1, 2, 3))))
            "#,
            pattern
        )
    };

    for (pattern, said) in [
        (
            "B { x }, _",
            "a `B` pattern matches a value of that structure",
        ),
        (
            "A { x }, (_, _)",
            "a tuple pattern of 2 fields matches a tuple of as many",
        ),
    ] {
        let error = error(&program(pattern));
        assert!(
            error.contains(said) && !error.contains("this arm is never taken"),
            "{error}"
        );
    }
}

// A match that stands in an arm no value takes has every pattern of it there, so a pattern of the wrong shape says that the arm is never taken and may be left out, as whatever else is wrong in it does.
#[test]
fn a_pattern_of_the_wrong_shape_in_a_dead_arm_says_the_arm_is_never_taken() {
    for arms in [
        "(a, c) => a + c",
        "B { x } => x",
        "5 => 1 | _ => 0",
        "some(a) => a | (_, _) => 0",
        "success(a) => a | failure(c) => c",
    ] {
        let error = error(&fill!(
            r#"
            use /std/{Nat, Bool, Option, Result}
            struct B: Type { x: Nat }
            def f(b: Bool, x: Option(Nat)) -> Nat =>
                match b
                | true => match b | true => 0 | false => match x | ${arms} end end
                | false => 2
                end;
            /std/print(Nat/to_str(f(true, Option/some(3))))
            "#,
            arms
        ));
        assert!(
            error.contains(
                "this arm is never taken\n│  its guard `b` is always `true`\n│  the arm may be left out"
            ),
            "{arms}: {error}"
        );
    }
}

// A binder beside `0` and no other literal is under the successor's case, `0` and a binder being induction's two cases: `| 0 => … | _ => …` is the term `| 0 => … | _ + 1 => …` is, and takes its arm at a successor whose predecessor is unknown, where a dispatch takes an arm only at a literal.
#[test]
fn a_binder_beside_zero_alone_is_the_successors_arm() {
    let source = r#"
        use /std/{Nat, Eq}
        def defaulted(n: Nat) -> Nat => match n | 0 => 5 | _ => 7 end;
        def peeled(n: Nat) -> Nat => match n | 0 => 5 | _ + 1 => 7 end;
        def same(n: Nat) -> Eq()(defaulted(n), peeled(n)) => Eq/refl();
        def past_zero(m: Nat) -> Eq()(defaulted(m + 1), 7) => Eq/refl();
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}
