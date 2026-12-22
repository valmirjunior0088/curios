//! The refusals that carry the rule: a cycle the source did not declare, one through a registry entry, a declared group that is no cycle, a value that reads itself, and a rebinding that shadows into a self-reference.

use {crate::test_support::*, curios_common::fill};

#[test]
fn an_undeclared_cycle_is_refused_with_the_way_out() {
    let source = r#"
        use /std/{Nat}
        let f(n : Nat) -> Nat => g(n);
        let g(n : Nat) -> Nat => f(n);
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("`f` and `g` need one another") && report.contains("`let ... and ...`"),
        "expected the cycle named with its way out:\n{report}"
    );
    // Placed at the first member's name: a cycle is about its declarations as wholes, and holds no position of its own.
    assert!(
        report.contains("let f(n : Nat) -> Nat => g(n);"),
        "expected the snippet at `f`'s declaration:\n{report}"
    );
    assert_eq!(
        report.matches("need one another").count(),
        1,
        "expected the cycle reported once:\n{report}"
    );
}

/// A cycle through a family's constructor and one through a record's field are cycles as one through two bodies is: a registry entry reaches what its payload and field types name, so each is refused by name, with the way out, by the one place that refuses any.
#[test]
fn a_cycle_through_a_registry_entry_is_refused_by_name() {
    let through_a_family = r#"
        induct Tree : pub Type | leaf() | node(Forest) end
        let Forest : Type = Tree;
        /std/print("unreachable")
        "#;
    let through_a_record = r#"
        struct Tree : pub Type { held: Forest }
        let Forest : Type = Tree;
        /std/print("unreachable")
        "#;

    for source in [through_a_family, through_a_record] {
        let report = error(source);
        assert!(
            report.contains("`Tree` and `Forest` need one another")
                && report.contains("`let ... and ...`"),
            "expected the cycle named with its way out:\n{report}"
        );
        assert_eq!(
            report.matches("need one another").count(),
            1,
            "expected the cycle reported once:\n{report}"
        );
    }
}

/// A top-level group ties declarations that need one another and nothing else, a declaration reading any other wherever it is written: one whose members fall into parts is refused once, at its first member, naming each part, whether it groups definitions, families or witnesses, and each is accepted declared part by part. A witness's resolutions count as what its member reaches.
#[test]
fn a_top_level_group_that_is_no_cycle_is_refused_naming_its_parts() {
    let cases = [
        (
            r#"
            use /std/{Nat}
            let alone(n: Nat) -> Nat => n
            and generic(A: Type, n: Nat) -> Nat => alone(n);
            /std/print(Nat/to_str(generic(Nat, 1)))
            "#,
            r#"
            use /std/{Nat}
            let alone(n: Nat) -> Nat => n;
            let generic(A: Type, n: Nat) -> Nat => alone(n);
            /std/print(Nat/to_str(generic(Nat, 1)))
            "#,
            "`alone` alone and `generic` alone",
        ),
        (
            r#"
            induct Pause: pub Type
            | yield_now()
            and Step(A: Type): pub Type
            | done(A)
            | step(pause: Pause)
            end
            /std/print("1")
            "#,
            r#"
            induct Pause: pub Type
            | yield_now()
            end
            induct Step(A: Type): pub Type
            | done(A)
            | step(pause: Pause)
            end
            /std/print("1")
            "#,
            "`Pause` alone and `Step` alone",
        ),
        (
            r#"
            use /std/{Show}
            induct A: pub Type | a() end
            induct B: pub Type | b() end
            satisfy Show(A) {
                show(_) => "1",
            }
            and Show(B) {
                show(_) => Show/show(A/a()),
            }
            /std/print(Show/show(B/b()))
            "#,
            r#"
            use /std/{Show}
            induct A: pub Type | a() end
            induct B: pub Type | b() end
            satisfy Show(A) {
                show(_) => "1",
            }
            satisfy Show(B) {
                show(_) => Show/show(A/a()),
            }
            /std/print(Show/show(B/b()))
            "#,
            "the witness of `Show(A)` alone and the witness of `Show(B)` alone",
        ),
    ];

    for (grouped, apart, parts) in cases {
        let report = error(grouped);
        assert!(
            report.contains("are grouped, and do not all need one another")
                && report.contains(&format!("declare each part on its own: {parts}")),
            "expected the group refused, naming its parts:\n{report}"
        );
        assert_eq!(
            report.matches("do not all need one another").count(),
            1,
            "expected the group refused once:\n{report}"
        );
        assert_eq!(
            run(apart),
            b"1",
            "declared part by part, the group is accepted"
        );
    }
}

// Read outside every lambda, the self-reference is an initializer evaluating itself, which the erased verifier refuses at the value's own initializer, whether or not anything reads the value. The refusal stays at the erase boundary on purpose: forcing on first use is what a recursive value means, and no syntactic net can tell this from the knots the language admits — a member read through a closure, a later member forced first.
#[test]
fn a_value_that_reads_itself_is_refused_at_the_erase_boundary_read_or_not() {
    for tail in ["/std/print(Nat/to_str(xs))", "/std/print(\"unread\")"] {
        let source = fill!(
            r#"
            use /std/{Nat}
            let xs : Nat = xs + 1;
            ${tail}
            "#,
            tail
        );

        let report = error(&source);
        assert!(
            report.contains("`xs` evaluates itself"),
            "expected the verifier's refusal with `{tail}`:\n{report}"
        );
        assert!(
            report.contains("├─ `xs` is declared here; 3:17"),
            "expected a note at the value's name with `{tail}`:\n{report}"
        );
        assert!(
            report.contains("└─ [error] 3:28"),
            "expected the refusal framed at the value's initializer with `{tail}`:\n{report}"
        );
    }
}

#[test]
fn a_local_value_that_reads_itself_is_refused_at_the_erase_boundary_read_or_not() {
    for tail in ["m", "n"] {
        let source = fill!(
            r#"
            use /std/{Nat}
            let f(n : Nat) -> Nat =>
                let m : Nat = m + 1;
                ${tail};
            /std/print("unreachable")
            "#,
            tail
        );

        let report = error(&source);
        assert!(
            report.contains("`m` evaluates itself"),
            "expected the verifier's refusal with `{tail}`:\n{report}"
        );
        assert!(
            report.contains("└─ [error] 4:31"),
            "expected the refusal framed at the local's initializer with `{tail}`:\n{report}"
        );
    }
}

// The function that applies its argument is one, called twice, and only one of the calls hands it a lambda that reads the value: each call is read at its own argument, whichever is written first.
#[test]
fn a_value_read_through_either_call_of_one_function_is_refused() {
    for value in [
        "apply(() => 1) + apply(() => n)",
        "apply(() => n) + apply(() => 1)",
    ] {
        let source = fill!(
            r#"
            use /std/{Nat}
            let apply(f: () -> Nat) -> Nat => f();
            let n: Nat = ${value};
            /std/print(Nat/to_str(n))
            "#,
            value
        );

        let report = error(&source);
        assert!(
            report.contains("`n` evaluates itself through a call"),
            "expected the verifier's refusal of `{value}`:
{report}"
        );
    }
}

/// A local recursive value is computed where it is first read, whether the function around it reads it or calls a local function that does, so what its initializer reads and applies is read there either way: a cycle through it is refused, and a program without one prints.
#[test]
fn a_cycle_through_a_local_value_is_refused_where_a_local_function_reads_it() {
    let program = |rest: &str| {
        fill!(
            r#"
            use /std/{Nat}
            induct Knot: Type | stop() | knot(Nat, () -> Knot) end
            let head(k: Knot) -> Nat => match k | stop() => 0 | knot(n, _) => n end;
            ${rest}
            /std/print(Nat/to_str(n))
            "#,
            rest
        )
    };
    let applying = |argument: &str| {
        program(&fill!(
            r#"let f(h: () -> Nat) -> Nat =>
                let k: Knot = Knot/knot(h(), () => k);
                let read(q: Nat) -> Nat => head(k) + q;
                read(0);
            let n: Nat = f(() => ${argument});"#,
            argument
        ))
    };
    let naming = |value: &str| {
        program(&fill!(
            r#"let n: Nat = f(0)
            and f(p: Nat) -> Nat =>
                let k: Knot = ${value};
                let read() -> Nat => head(k);
                read();"#,
            value
        ))
    };

    for source in [applying("n"), naming("Knot/knot(n + p, () => k)")] {
        let report = error(&source);
        assert!(
            report.contains("`n` evaluates itself through a call"),
            "{source}\n{report}"
        );
    }
    assert_eq!(run(&applying("4")), b"4");
    assert_eq!(
        run(&naming("Knot/knot(p, () => Knot/knot(n, () => k))")),
        b"0"
    );
}

/// A local value whose initializer calls the function around it is computed: each call binds its own `k`, so the inner call reads another than the one being computed, whether it is called outright or through a function of the same group.
#[test]
fn a_local_value_that_calls_the_function_around_it_is_computed() {
    for (call, rest) in [
        ("f(p)", ""),
        ("step(p)", " and step(n: Nat) -> Nat => f(n)"),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat}
            induct Knot: Type | stop() | knot(Nat, () -> Knot) end
            let head(k: Knot) -> Nat => match k | stop() => 0 | knot(n, _) => n end;
            let f(n: Nat) -> Nat =>
                match n
                | 0 => 0
                | p + 1 =>
                    let k: Knot = Knot/knot(${call} + 1, () => k);
                    head(k)
                end${rest};
            /std/print(Nat/to_str(f(3)))
            "#,
            call,
            rest
        );

        assert_eq!(run(&source), b"3", "`{call}` answers for a `k` of its own");
    }
}

/// The same value read by a function bound beside it is the one being computed, and is refused: a lambda handed down to the inner call, which applies it, and a local function that calls the function around it on its way.
#[test]
fn a_local_value_read_through_the_function_around_it_is_refused() {
    for (call, rest, callee) in [
        ("f(p, () => head(k))", "", "a function written in place"),
        (
            "g(p)",
            " and g(q: Nat) -> Nat => f(q, () => 0) + head(k)",
            "`g`",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat}
            induct Knot: Type | stop() | knot(Nat, () -> Knot) end
            let head(k: Knot) -> Nat => match k | stop() => 0 | knot(n, _) => n end;
            let f(n: Nat, h: () -> Nat) -> Nat =>
                match n
                | 0 => h()
                | p + 1 =>
                    let k: Knot = Knot/knot(${call} + 1, () => k)${rest};
                    head(k)
                end;
            /std/print(Nat/to_str(f(1, () => 0)))
            "#,
            call,
            rest
        );

        let report = error(&source);
        assert!(
            report.contains(&format!(
                "`k` evaluates itself through a call to {callee} as it is initialized"
            )),
            "expected the refusal of `{call}`:\n{report}"
        );
    }
}

/// The inner call applies what it is handed inside the initializer of its own `k`, which only a local function reads: the lambda handed there reads the outer `k`, whose initializer the call is in.
#[test]
fn a_local_value_read_through_what_its_own_initializer_applies_is_refused() {
    for tail in ["read(0)", "head(k) + 0"] {
        let source = fill!(
            r#"
            use /std/{Nat}
            induct Knot: Type | stop() | knot(Nat, () -> Knot) end
            let head(k: Knot) -> Nat => match k | stop() => 0 | knot(n, _) => n end;
            let f(n: Nat, h: () -> Nat) -> Nat =>
                let k: Knot = Knot/knot(match n | 0 => h() | p + 1 => f(p, () => head(k)) end, () => k);
                let read(q: Nat) -> Nat => head(k) + q;
                ${tail};
            /std/print(Nat/to_str(f(1, () => 0)))
            "#,
            tail
        );

        let report = error(&source);
        assert!(
            report.contains("`k` evaluates itself through a call"),
            "`{tail}`:\n{report}"
        );
    }
}

// The shadowing idiom: the new `n` is in scope of its own value, so the value mentions it, and an untyped recursive binding is refused before elaboration — with the rename it needs.
#[test]
fn a_shadowing_rebinding_is_refused_as_a_self_reference() {
    let source = r#"
        use /std/{Nat}
        let f(n : Nat) -> Nat =>
            let n = n + 1;
            n;
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("`n` mentions itself and states no type")
            && report.contains("rename one of them"),
        "expected the self-reference named with the rename:\n{report}"
    );
}
