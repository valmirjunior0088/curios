//! Declarations that need one another are one recursion, found wherever each is written, and the refusals that bound it: a type beside a definition, a value that reads itself, and a rebinding that shadows into a self-reference.

use {crate::test_support::*, curios_common::fill};

/// Definitions that call one another are one recursion, wherever each is written and whatever stands between them: `far` is reached through `near`, which is of the recursion, and `beside` calls it from outside.
#[test]
fn definitions_that_need_one_another_are_one_recursion_in_any_order() {
    let near = "let near(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => far(p) + 1 end;";
    let far = "let far(n: Nat) -> Nat => match n | 0 => 10 | p + 1 => back(p) + 1 end;";
    let back = "let back(n: Nat) -> Nat => match n | 0 => 20 | p + 1 => near(p) + 1 end;";
    let beside = "let beside: Nat = near(4);";

    for order in [
        [near, far, back, beside],
        [beside, back, far, near],
        [far, beside, near, back],
    ] {
        let source = fill!(
            r#"
            use /std/{Nat}
            ${declared}
            /std/print(Nat/to_str(beside))
            "#,
            declared = order.join("\n")
        );

        assert_eq!(run(&source), b"14", "{source}");
    }
}

/// Each member of a recursion is numbered by its own lowering, so what two of them leave to be inferred is inferred apart: `f`'s list is of `Nat` and `g`'s of `Bool`, and each binder a lambda leaves untyped is of its own list's.
#[test]
fn what_two_members_leave_to_be_inferred_is_inferred_apart() {
    let source = r#"
        use /std/{Nat, Bool, List}
        let f(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | p + 1 => let xs = []; let ys: List(Nat) = xs; List/length(List/map([true], (b) => g(p) + List/length(ys)))
            end;
        let g(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | p + 1 => let xs = []; let ys: List(Bool) = xs; List/length(List/map([1], (k) => k + f(p) + List/length(ys)))
            end;
        /std/print(Nat/to_str(f(3)))
        "#;

    assert_eq!(run(source), b"1");
}

/// A recursion across two modules is judged a member at a time, each in the module it is written in: `f` reads the private field of a structure of its own module, whichever of the two modules is first by name, and `g`, of the other, does not.
#[test]
fn a_member_of_a_recursion_reads_what_is_private_to_its_own_module() {
    let program = |own: &str, reads: &str| {
        fill!(
            r#"
            mod ${own} {
                use /std/{Nat}
                use /m/{g}
                pub struct Secret: Type { n: Nat }
                pub let make(n: Nat) -> Secret => Secret { n = n };
                pub let f(n: Nat) -> Nat => match n | 0 => make(7).n | p + 1 => g(p) end;
            }
            mod m {
                use /std/{Nat}
                use /${own}/{f, make}
                pub let g(n: Nat) -> Nat => match n | 0 => ${reads} | p + 1 => f(p) end;
            }
            /std/print(/std/Nat/to_str(/${own}/f(2)))
            "#,
            own,
            reads
        )
    };

    for own in ["a", "z"] {
        assert_eq!(
            run(&program(own, "f(0)")),
            b"7",
            "`{own}` reads a field of its own"
        );

        let report = error(&program(own, "make(2).n"));
        assert!(
            report.contains(&format!(
                "`n` of `/{own}/Secret` is private to its declaring module"
            )),
            "expected `g` refused, and spelled for its own module:\n{report}"
        );
    }
}

/// A type and a definition that need one another are no recursion Core holds, whether through a family's constructor or a record's field: a registry entry reaches what its payload and field types name, so each is refused by name, once.
#[test]
fn a_type_and_a_definition_that_need_one_another_are_refused_by_name() {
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
                && report.contains("a type and a definition may not"),
            "expected the cycle named with the rule it breaks:\n{report}"
        );
        assert_eq!(
            report.matches("`Tree` and `Forest` need").count(),
            1,
            "expected the cycle reported once:\n{report}"
        );
    }
}

/// The types of a recursion are settled one after another, so two that need one another are refused, whichever is written or named first: `get(x)` is the number `x`'s type states, so between them `a` and `b` would answer a number equal to its own successor. One that needs the other is settled after it, and is accepted.
#[test]
fn two_types_of_a_recursion_that_need_one_another_are_refused() {
    let program = |[first, second]: [&str; 2]| {
        fill!(
            r#"
            use /std/{Nat}
            induct Is: (Nat) -> Type | is(n: Nat): (n) end
            let get(@k: Nat, x: Is(k)) -> Nat => match x | is(n) => n end;
            ${first}
            ${second}
            /std/print("ok")
            "#,
            first,
            second
        )
    };
    let of_five = "let a(u: {}) -> Is(5) => a(u);";
    let of_the_other = "let a(u: {}) -> Is(get(b(())) + 1) => a(u);";
    let beside = "let b(u: {}) -> Is(get(a(()))) => b(u);";

    for order in [[of_five, beside], [beside, of_five]] {
        assert_eq!(run(&program(order)), b"ok");
    }
    for order in [[of_the_other, beside], [beside, of_the_other]] {
        let report = error(&program(order));
        assert!(
            report.contains("this type needs `b`, whose own type is not settled before it"),
            "expected the type that is asked for too early named:\n{report}"
        );
    }
}

/// A recursion's witnesses answer its bodies and none of its types, whichever of their names is first: `value`'s body calls the witness that calls it back, and its type may not.
#[test]
fn a_type_needs_no_witness_that_needs_its_declaration() {
    let program = |name: &str, held: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            struct Key: Type {}
            concept Gives(T: Type): Type { give: (Nat) -> Nat }
            let ${name}(n: Nat, p: Eq()(${held}, ${held})) -> Nat =>
                match n | 0 => 1 | m + 1 => Gives/give(@Key, m) end;
            satisfy Gives(Key) { give(n) => match n | 0 => 7 | m + 1 => ${name}(m, Eq/refl()) end }
            /std/print(Nat/to_str(${name}(4, Eq/refl())))
            "#,
            name,
            held
        )
    };

    for name in ["a", "zz"] {
        assert_eq!(run(&program(name, "3")), b"1", "`{name}`");

        let report = error(&program(name, "Gives/give(@Key, 0)"));
        assert!(
            report.contains("this type needs the witness of `Gives` for the head `Key`"),
            "expected `{name}`'s type refused for the witness:\n{report}"
        );
    }
}

/// Which declarations are one recursion is found and never read off how they are written: members joined by `and` that do not all need one another are what they are apart, definitions, families and witnesses alike.
#[test]
fn members_joined_that_do_not_need_one_another_are_what_they_are_apart() {
    for (source, printed) in [
        (
            r#"
            use /std/{Nat}
            let alone(n: Nat) -> Nat => n;
            let generic(A: Type, n: Nat) -> Nat => alone(n);
            /std/print(Nat/to_str(generic(Nat, 1)))
            "#,
            b"1",
        ),
        (
            r#"
            induct Pause: pub Type
            | yield_now()
            end
            induct Step(A: Type): pub Type
            | done(A)
            | step(pause: Pause)
            end
            /std/print("2")
            "#,
            b"2",
        ),
        (
            r#"
            use /std/{Show}
            induct A: pub Type | a() end
            induct B: pub Type | b() end
            satisfy Show(A) {
                show(_) => "3",
            }
            satisfy Show(B) {
                show(_) => Show/show(A/a()),
            }
            /std/print(Show/show(B/b()))
            "#,
            b"3",
        ),
    ] {
        assert_eq!(run(source), printed, "{source}");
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
            r#"let n: Nat = f(0);
            let f(p: Nat) -> Nat =>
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
