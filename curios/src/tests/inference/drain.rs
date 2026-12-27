//! A problem nothing wakes, and one the drain decides: what each refusal names, and an argument held to the value its call's type states.

use {crate::test_support::*, curios_common::fill};

// A lambda whose expectation never gains structure settles by synthesizing its own type — annotations state what they state, and an unannotated domain stands as a metavariable for the body, or whatever the settled type later meets, to pin. `(x) => x` pins nothing anywhere, so the survivor is the domain itself, and it is reported as the parameter it is rather than as an internal expectation.
#[test]
fn a_domain_nothing_pins_is_reported_as_its_parameter() {
    let source = r#"
        use /std/{Nat, Str}
        let use_it(@A : Type, a : A) -> Nat => 0;
        let z : Nat = use_it((x) => x);
        /std/print(Nat/to_str(z))
        "#;
    let error = error(source);
    assert!(
        error.contains("the type of the parameter `x` was never determined"),
        "{error}"
    );
}

// The same refusal where nothing settles at all: a lambda bound by a `let` that states no type is synthesized on the spot, and its unannotated parameter is named there too rather than reported as an expression whose type cannot be inferred.
#[test]
fn an_unannotated_parameter_of_a_let_bound_lambda_is_reported_by_name() {
    let source = r#"
        use /std/{Nat}
        let g = (x) => x;
        /std/print(Nat/to_str(g(1)))
        "#;
    let error = error(source);
    assert!(
        error.contains("the type of the parameter `x` was never determined"),
        "{error}"
    );
}

// A postponement whose blocker is itself blocked. `List/slice` carries a `Holds(start + length <= len)` bound; undischarged inside `bad`, its proof metavariable rides into the candidate for `resize`'s implicit length when the reducer unfolds `bad`'s body, and `Convert::solve`'s embedded-metavariable guard postpones that candidate rather than committing a solution of a wider context. The drain follows the recorded blocking edges to the end of the chain and reports what nothing was ever going to solve, rather than the goal that merely waited — which would name an implicit the author never wrote (`the implicit argument `n` of `/resize``), at the `resize` call rather than at the bound, without mentioning `List/slice` at all.
#[test]
fn a_postponement_reports_the_bound_its_blocker_never_discharged() {
    let source = r#"
        use /std/{Nat, List}

        induct Vec(T: Type): (n: Nat) -> pub Type
        | nil(): (0)
        | cons(@n: Nat, head: T, tail: Vec(T)(n)): (n + 1)
        end

        let of_list(@T: Type, l: List(T)) -> {n: Nat, Vec(T)(n)} =>
            match l | [] => (0, Vec/nil()) | [x, ..t] => let (m, v) = of_list(t); (m + 1, Vec/cons(x, v)) end;

        let resize(@T: Type, fill: T, m: Nat, @n: Nat, v: Vec(T)(n)) -> Vec(T)(m) =>
            match m
            | 0 => Vec/nil()
            | p + 1 =>
                match v
                | nil() => Vec/cons(fill, resize(fill, p, Vec/nil()))
                | cons(@q, y, ys) => Vec/cons(y, resize(fill, p, ys))
                end
            end;

        let cascade(l: List(Nat), k: Nat, w: Nat) -> Vec(Nat)(w) =>
            let bad(u: List(Nat)) -> List(Nat) => List/slice(u, k, 3);
            let paired = of_list(bad(l));
            resize(0, w, paired.1);

        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("`within` of `List/slice`") && report.contains("nothing discharged"),
        "the report should name the bound nothing discharged, got: {report}"
    );
    assert!(
        !report.contains("undecided conversion"),
        "the waiting goal should not be reported in place of its cause, got: {report}"
    );
}

// Two metavariables a conversion holds to one another and nothing else pins are solved one as the other where the completing term holds them, and the one left reports as what it is, the implicit never inferred, as the `List/length([])` report does: never `between: ?` and `and: ?`, which name nothing a reader can act on.
#[test]
fn two_holes_held_to_one_another_report_only_the_implicit_left() {
    let report = error(
        r#"
        use /std/{Nat, Eq, Result}
        pub let probe(f: (Nat) -> Nat, x: Nat) -> Eq()(Result/map(Result/success(x), f), Result/success(f(x))) => Eq/refl();
        /std/print("ok")
        "#,
    );
    assert!(
        !report.contains("between: `?")
            && report.contains("the implicit argument `E` of `Result/map` was not inferred"),
        "unexpected report:\n{report}"
    );
}

// A destructuring whose head's type nothing decided is refused where it is written, at its pattern: it holds its value to a tuple of as many fields, located at the pattern's fields rather than at the `let` of the value it destructures.
#[test]
fn a_destructuring_nothing_types_is_refused_at_its_pattern() {
    let report = error(
        r#"
        use /std/{Nat}
        let g(n: Nat) -> Nat =>
            let p = ?;
            let (a, b) = p;
            a;
        /std/print("unreachable")
        "#,
    );
    assert!(
        report
            .contains("undetermined type\n│  a tuple pattern of 2 fields takes apart a value whose type is not known here")
            && report.contains("let (a, b) = p;"),
        "the report should point at the destructuring:\n{report}"
    );
}

// What reads a value for what its type alone says is refused, at a type nothing settled, for the type: with the binder to write it at and the argument it waits on, and never as a type that has no field, is no function or has no constructors. The type written in either place is what the program wanted.
#[test]
fn a_value_read_at_a_type_nothing_settled_is_refused_for_its_type() {
    let program = |call: &str| {
        fill!(
            r#"
            use /std/{Nat, Option}
            struct P: Type { x: Nat }
            let Pair: Type = {Nat, Nat};
            let Step: Type = (Nat) -> Nat;
            let read(@S: Type, k: (S) -> Nat) -> Nat => 1;
            let used() -> Nat => ${call};
            /std/print("ok")
            "#,
            call
        )
    };
    for (type_, body, said) in [
        ("P", "t.x", "`.x` reads a field of"),
        ("Pair", "t.0", "`.0` reads a field of"),
        ("Step", "t(1)", "this calls"),
        (
            "Option(Nat)",
            "match t | none() => 0 | some(_) => 1 end",
            "constructor arms match",
        ),
        (
            "Pair",
            "match t | (a, _) => a end",
            "a tuple pattern of 2 fields takes apart",
        ),
    ] {
        let report = error(&program(&format!("read((t) => {body})")));
        assert!(
            report.contains(&format!(
                "undetermined type\n│  {said} a value whose type is not known here\n│  write the type where `t` is bound\n│  or supply the implicit argument `S` of `read` explicitly, `read(@...)`"
            )),
            "{body}: {report}"
        );

        for call in [
            format!("read((t: {type_}) => {body})"),
            format!("read(@{type_}, (t) => {body})"),
        ] {
            assert_eq!(run(&program(&call)), b"ok", "{call}");
        }
    }
}

/// A pattern that is one type's alone says that type where nothing else does: `()` is `{}`'s, and a pattern of a structure of no parameter is that structure's. What else states a type is held to, and is refused where the pattern is another's.
#[test]
fn a_pattern_of_one_type_says_it_where_nothing_else_does() {
    let program = |scope: &str, call: &str| {
        fill!(
            r#"
            use /std/{Nat, Io, Proc, print}
            struct P: Type { x: Nat }
            struct Kept(A: Type): Type { kept: A }
            let read(@S: Type, k: (S) -> Nat) -> Nat => 1;
            let ended() -> Io({}) =>
                ${scope}
                print("past");
            let used() -> Nat => ${call};
            print("ok")
            "#,
            scope,
            call
        )
    };
    let after = |pattern: &str| format!("let {pattern} = Proc/exit(3)!;");

    for (pattern, body) in [("()", "1"), ("P { x }", "x")] {
        let read = format!("read((t) => match t | {pattern} => {body} end)");
        assert_eq!(run(&program(&after(pattern), &read)), b"ok", "{pattern}");
    }

    // A type stated is the one the pattern is held to.
    let report = error(&program("let P { x }: Kept(Nat) = Proc/exit(3)!;", "1"));
    assert!(!report.contains("undetermined type"), "{report}");

    // A pattern of more types than one says none, and the type is asked for where the value is bound: a tuple's fields say none of their types, nor does a structure's name what it is given.
    for (pattern, told) in [
        ("(a, _)", "a tuple pattern of 2 fields takes apart"),
        ("Kept { kept }", "a `Kept` pattern takes apart"),
    ] {
        let report = error(&program(&after(pattern), "1"));
        assert!(
            report.contains("undetermined type") && report.contains(told),
            "{pattern}: {report}"
        );
    }
    let kept = "let Kept { kept }: Kept(Nat) = Proc/exit(3)!; let _: Nat = kept;";
    assert_eq!(run(&program(kept, "1")), b"ok");
}

// No type may be written beside a name a pattern binds, so a value read through one is refused for the type of what the pattern matches, whether the pattern takes a tuple, a structure or a constructor apart. Written on the lambda's parameter, which each pattern here matches, that type is what the program wanted.
#[test]
fn a_name_a_pattern_binds_is_told_of_the_value_the_pattern_matches() {
    let program = |taken: &str, call: &str| {
        fill!(
            r#"
            use /std/{Nat, Option}
            struct P: Type { x: Nat }
            struct Kept(A: Type): Type { kept: A }
            let read(@S: Type, k: (${taken}) -> Nat) -> Nat => 1;
            let used() -> Nat => ${call};
            /std/print("ok")
            "#,
            taken,
            call
        )
    };
    for (taken, type_, body) in [
        ("{S, Nat}", "{P, Nat}", "match t | (a, _) => a.x end"),
        (
            "Kept(S)",
            "Kept(P)",
            "match t | Kept { kept = a } => a.x end",
        ),
        (
            "Option(S)",
            "Option(P)",
            "match t | some(a) => a.x | none() => 0 end",
        ),
    ] {
        let report = error(&program(taken, &format!("read((t) => {body})")));
        assert!(
            report.contains(
                "undetermined type\n│  `.x` reads a field of a value whose type is not known here\n│  `a` is bound by a pattern: write the type of the value the pattern matches\n│  or supply the implicit argument `S` of `read` explicitly, `read(@...)`"
            ),
            "{body}: {report}"
        );

        for call in [
            format!("read((t: {type_}) => {body})"),
            format!("read(@P, (t) => {body})"),
        ] {
            assert_eq!(run(&program(taken, &call)), b"ok", "{call}");
        }
    }
}

// The two lambdas have their type where `Eq()`'s call completes, so the declared type is whole before the body is read, and reflexivity is refused between two whole types: the fault keeps a mismatch's words, with both sides spelled.
#[test]
fn reflexivity_at_two_lambdas_that_differ_is_a_mismatch() {
    let report = error(
        r#"
        use /std/{Eq, Nat}
        let differ(g : (Nat) -> Nat) -> Eq()((x : Nat) => g(0), (x : Nat) => g(1)) => Eq/refl();
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("type mismatch") && report.contains("g(0)") && report.contains("g(1)"),
        "{report}"
    );
}

// A type former is in weak-head normal form whatever its operands become, so `Io(?)` against `Nat` is decided at once, though `Io/bind`'s `A` is open: the value is refused where it is written, and nothing waits for an `A` no solution would reconcile.
#[test]
fn a_value_where_an_action_is_taken_is_a_mismatch_at_the_value() {
    let report = error(
        r#"
        use /std/{Nat, Io}
        let clash(x: Nat) -> Io({}) => Io/bind(x, (n) => Io/pure(()));
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("type mismatch")
            && report.contains("checked as `m`, the 1st argument of `Io/bind`")
            && !report.contains("never solved"),
        "{report}"
    );
}

// The same of a list, an intrinsic former of a carrier rather than of an effect.
#[test]
fn a_value_where_a_list_is_taken_is_a_mismatch_at_the_value() {
    let report = error(
        r#"
        use /std/{Nat, List}
        let listed(x: Nat) -> Nat => List/length(x);
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("type mismatch")
            && report.contains("checked as `a`, the 1st argument of `List/length`")
            && !report.contains("never solved"),
        "{report}"
    );
}

// A parked problem that fails where its item is drained is the item's refusal as much as one raised while the item is elaborated: the report leads with the declaration, and tells of the two types that were compared. What waited is the part of them that differs, and is said beneath the two.
#[test]
fn a_comparison_that_fails_at_the_drain_names_its_declaration_and_what_was_compared() {
    let boxed = error(
        r#"
        use /std/{Nat}
        induct Boxed(@A : Type) : (A) -> Type
        | box(z : A) : (z)
        end
        let boxed : Boxed()((n : Nat) => n + 7) = Boxed/box((n : Nat) => n + 1);
        /std/print("unreachable")
        "#,
    );
    assert!(boxed.contains("let boxed : Boxed()"), "{boxed}");
    assert!(
        boxed.contains("type mismatch")
            && boxed.contains("`(n) => n + 1` and `(n) => n + 7` differ"),
        "{boxed}"
    );

    let typed = error(
        r#"
        use /std/{List, Nat}
        induct Tagged(@A : Type) : (A) -> Type
        | tag(@z : A) : (z)
        end
        let relevant : Tagged()([7, 8, 9]) = Tagged/tag(@List(Nat), @[1]);
        /std/print("unreachable")
        "#,
    );
    assert!(
        typed.contains("type mismatch") && typed.contains("inferred: `Tagged(@List(Nat))([1])`"),
        "{typed}"
    );
}

// A refusal raised where the entry is drained undoes what the entry recorded, as one raised at an item's drain does. The passes over the recorded terms then read nothing of a refused entry, so the implicit its call leaves open is reported once, at the call, and not again from its callee's declaration by each of those passes.
#[test]
fn a_refusal_at_the_entrys_drain_is_reported_once() {
    let report = error(
        r#"
        use /std/{Proc}
        let entry() -> /std/Io({}) =>
            let _ = Proc/exit(1)!;
            /std/print("unreachable");
        entry()
        "#,
    );
    assert_eq!(
        report
            .matches("the implicit argument `A` of `Proc/exit` was not inferred")
            .count(),
        1,
        "{report}"
    );
}

// A written argument is checked as written, and then held to its call's type. A tuple at a slot whose type is still a metavariable waits behind a placeholder, as a numeral does in a list read where it stands, and the call's expected type states the slot's value before the argument is checked. Conversion waits on the placeholder as it waits on a recursive group's slot, so nothing but the argument's own check fills it, and the value the type states meets the argument that was written.
#[test]
fn a_hidden_argument_is_held_to_the_value_its_calls_type_states() {
    let tagged = error(
        r#"
        use /std/{List, Nat}
        induct Tagged(@A : Type) : (A) -> Type
        | tag(@z : A) : (z)
        end
        let relevant : Tagged()([7]) = Tagged/tag(@_, @[1]);
        /std/print("unreachable")
        "#,
    );
    assert!(tagged.contains("type mismatch"), "{tagged}");

    let reflexive = error(
        r#"
        use /std/{Eq, List, Nat}
        let also(x : Nat, y : Nat) -> Eq()((x, x), (x, x)) => Eq/refl(@_, @(y, y));
        /std/print("unreachable")
        "#,
    );
    assert!(reflexive.contains("type mismatch"), "{reflexive}");
}

// A plain argument as well, where what would stand in its place is a value the program runs with.
#[test]
fn a_plain_argument_is_held_to_the_value_its_calls_type_states() {
    let list = error(
        r#"
        use /std/{List, Nat}
        induct Boxed(@A : Type) : (A) -> Type
        | box(z : A) : (z)
        end
        let boxed : Boxed()([7]) = Boxed/box([1]);
        /std/print("unreachable")
        "#,
    );
    assert!(list.contains("type mismatch"), "{list}");

    let tuple = error(
        r#"
        use /std/{Nat}
        induct Boxed(@A : Type) : (A) -> Type
        | box(z : A) : (z)
        end
        let boxed : Boxed()((7, 8)) = Boxed/box((1, 2));
        /std/print("unreachable")
        "#,
    );
    assert!(tuple.contains("type mismatch"), "{tuple}");
}

// A literal that parks inside an argument — a match arm's tuple — is run by its retry or by the completion of the term that awaits its type, and is held to the call's type as the argument itself is.
#[test]
fn a_literal_inside_an_argument_is_held_to_the_value_its_calls_type_states() {
    let arm = error(
        r#"
        use /std/{Nat, Bool}
        induct Boxed(@A : Type) : (A) -> Type
        | box(z : A) : (z)
        end
        let boxed : Boxed()((7, 8)) =
            Boxed/box(match true | true => (1, 2) | false => (3, 4) end);
        /std/print("unreachable")
        "#,
    );
    assert!(arm.contains("type mismatch"), "{arm}");
}

// A literal or a lambda checked at a type an implicit leaves open is settled where the item's choices drain, after the walk that places a refusal at each term it unwinds through. Its refusal is still about that term, and stands at it, as the same refusal of a term the walk checks does: the proof alone is the control, placed by the walk.
#[test]
fn a_choice_refused_at_the_drain_is_reported_where_it_is_written() {
    let program = |value: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{True}
            let direct(b: Bool, @x: Type) -> Type => x;
            let at(n: Nat) -> Nat =>
                let t() -> Type => let b = true; direct(b);
                let q: t() = ${value};
                n;
            /std/print(Nat/to_str(at(1)))
            "#,
            value
        )
    };

    for value in [
        "True/qed()",
        "(True/qed(), True/qed())",
        "(y: Nat) => True/qed()",
    ] {
        let report = error(&program(value));
        assert!(
            report.contains("the implicit argument `x` of `direct` cannot be")
                && report.contains("[error] 7:30"),
            "{value}:\n{report}"
        );
    }
}
