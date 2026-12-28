//! Declarations that need one another are one recursion, found wherever each is written, and the refusals that bound it: a type beside a definition, a value that reads itself, and a rebinding that shadows into a self-reference.

use {crate::test_support::*, curios_common::fill};

/// Definitions that call one another are one recursion, wherever each is written and whatever stands between them: `far` is reached through `near`, which is of the recursion, and `beside` calls it from outside.
#[test]
fn definitions_that_need_one_another_are_one_recursion_in_any_order() {
    let near = "def near(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => far(p) + 1 end;";
    let far = "def far(n: Nat) -> Nat => match n | 0 => 10 | p + 1 => back(p) + 1 end;";
    let back = "def back(n: Nat) -> Nat => match n | 0 => 20 | p + 1 => near(p) + 1 end;";
    let beside = "def beside: Nat = near(4);";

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
        def f(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | p + 1 => let xs = []; let ys: List(Nat) = xs; List/length(List/map([true], (b) => g(p) + List/length(ys)))
            end;
        def g(n: Nat) -> Nat =>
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
                pub def make(n: Nat) -> Secret => Secret { n = n };
                pub def f(n: Nat) -> Nat => match n | 0 => make(7).n | p + 1 => g(p) end;
            }
            mod m {
                use /std/{Nat}
                use /${own}/{f, make}
                pub def g(n: Nat) -> Nat => match n | 0 => ${reads} | p + 1 => f(p) end;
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
                "only the module of `/{own}/Secret` and those below may read `n`"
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
        def Forest : Type = Tree;
        /std/print("unreachable")
        "#;
    let through_a_record = r#"
        struct Tree : pub Type { held: Forest }
        def Forest : Type = Tree;
        /std/print("unreachable")
        "#;

    for source in [through_a_family, through_a_record] {
        let report = error(source);
        assert!(
            report.contains("`Tree` and `Forest` need one another")
                && report.contains("a type and a definition or a witness may not"),
            "expected the cycle named with the rule it breaks:\n{report}"
        );
        assert_eq!(
            report.matches("`Tree` and `Forest` need").count(),
            1,
            "expected the cycle reported once:\n{report}"
        );
    }
}

/// A cycle is told by the declarations it passes through, in whatever order they are written: `F` and `G` are one recursion, and only `F` stands on the cycle with the family `A`.
#[test]
fn a_cycle_names_the_declarations_it_passes_through_whatever_their_order() {
    let family = "induct A: pub Type | mk(F(0)) end";
    let through = "def F(n: /std/Nat) -> Type => match n | 0 => /std/Nat | _ => {A, G(0)} end;";
    let beside = "def G(n: /std/Nat) -> Type => F(n);";

    for order in [
        [family, through, beside],
        [through, beside, family],
        [beside, through, family],
        [beside, family, through],
    ] {
        let report = error(&format!(
            "{}\n/std/print(\"unreachable\")",
            order.join("\n")
        ));
        assert!(
            report.contains("`A` and `F` need one another")
                || report.contains("`F` and `A` need one another"),
            "{order:?}:\n{report}"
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
            def get(@k: Nat, x: Is(k)) -> Nat => match x | is(n) => n end;
            ${first}
            ${second}
            /std/print("ok")
            "#,
            first,
            second
        )
    };
    let of_five = "def a(u: {}) -> Is(5) => a(u);";
    let of_the_other = "def a(u: {}) -> Is(get(b(())) + 1) => a(u);";
    let beside = "def b(u: {}) -> Is(get(a(()))) => b(u);";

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

/// A declaration whose type only leads to two that need one another is not on their cycle, and is not the one refused, whatever its name: the refusal stands at one of the two.
#[test]
fn a_type_that_leads_to_a_cycle_of_types_is_not_the_one_refused() {
    for leading in ["a", "z"] {
        let report = error(&fill!(
            r#"
            use /std/{Nat}
            induct Is: (Nat) -> Type | is(n: Nat): (n) end
            def get(@k: Nat, x: Is(k)) -> Nat => match x | is(n) => n end;
            def ${leading}(u: {}) -> Is(get(c(()))) => ${leading}(u);
            def c(u: {}) -> Is(get(d(())) + 1) => let _w = ${leading}(u); c(u);
            def d(u: {}) -> Is(get(c(()))) => d(u);
            /std/print("")
            "#,
            leading
        ));

        assert!(
            report.contains("this type needs `d`, whose own type is not settled before it"),
            "expected `c` refused beside `{leading}`:\n{report}"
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
            def ${name}(n: Nat, p: Eq()(${held}, ${held})) -> Nat =>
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

/// Which declarations are one recursion is found and never read off how they are written: two that stand together, the later naming the earlier alone, are two, definitions, families and witnesses alike.
#[test]
fn declarations_that_do_not_need_one_another_are_apart() {
    for (source, printed) in [
        (
            r#"
            use /std/{Nat}
            def alone(n: Nat) -> Nat => n;
            def generic(A: Type, n: Nat) -> Nat => alone(n);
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
            def xs : Nat = xs + 1;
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

/// Erasure computes no type and no proof, so it meets no cycle among them, and elaboration refuses one in the words erasure has for a cycle of values: at the first member, where it reads the next, each member named. Members that read one another in one order alone, or under a lambda, evaluate nothing before it exists.
#[test]
fn a_type_or_a_proof_that_evaluates_itself_is_refused_by_elaboration() {
    for (declared, words, place) in [
        ("def T: Type = T;", "`T` evaluates itself", "3:27"),
        (
            "def Tree: Type = {Nat, List(Tree)};",
            "`Tree` evaluates itself",
            "3:41",
        ),
        (
            "def Bad: Prop = (Bad) -> Holds(0 < 0);",
            "`Bad` evaluates itself",
            "3:30",
        ),
        ("def b: True = b;", "`b` evaluates itself", "3:27"),
        (
            "def T: Type = U; def U: Type = T;",
            "`T` and `U` evaluate each other",
            "3:27",
        ),
        (
            "def b: True = c; def c: True = d; def d: True = b;",
            "`b`, `c` and `d` evaluate each other",
            "3:27",
        ),
    ] {
        let report = error(&fill!(
            r#"use /std/{Nat, List}
            use /std/Bool/{True, Holds}
            ${declared}
            /std/print("ok")
            "#,
            declared
        ));
        assert!(
            report.contains("evaluation cycle") && report.contains(words),
            "`{declared}`:\n{report}"
        );
        assert!(
            report.contains(&format!("[error] {place}")),
            "`{declared}`:\n{report}"
        );
    }

    for declared in [
        "pub def T: Type = U; pub def U: Type = Nat;",
        "pub def b: True = c; pub def c: True = True/qed();",
        "pub def T(n: Nat) -> Type => match n | 0 => Nat | m + 1 => T(m) end;",
    ] {
        assert_eq!(
            run(&fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{True}
                ${declared}
                /std/print("ok")
                "#,
                declared
            )),
            b"ok",
            "{declared}"
        );
    }
}

/// A type that only what the compiler filled in names is refused with what names it and the way out: by an argument left out, by the annotation of a `let`, and as one of two types. With a parameter it is accepted. Where the text holds the cycle, whatever is filled in beside it, the report says nothing of either.
#[test]
fn a_type_named_only_by_what_is_filled_in_is_refused_with_the_way_out() {
    let program = |declared: &str| {
        fill!(
            r#"
            use /std/{Nat, List}
            def hold(@A: Type, _x: A) -> Type => Nat;
            ${declared}
            /std/print("held")
            "#,
            declared
        )
    };

    for declared in [
        "def T: Type = hold(val); def val(a: T) -> T => val(a);",
        "def T: Type = let _f = (x: T) => x; Nat;",
        "def T: Type = hold(val); def U: Type = T; def val(a: U) -> U => val(a);",
    ] {
        let report = error(&program(declared));
        assert!(
            report.contains("evaluation cycle")
                && report.contains(
                    "the compiler filled in this mention, which is not in the text\n│  give `T` a parameter"
                ),
            "`{declared}`:\n{report}"
        );
    }
    for declared in [
        "def T: Type = T;",
        "def T: Type = hold(@List(T), []);",
        "def T: Type = {hold(val), T}; def val(a: T) -> T => val(a);",
    ] {
        let report = error(&program(declared));
        assert!(
            report.contains("`T` evaluates itself") && !report.contains("filled in"),
            "`{declared}`:\n{report}"
        );
    }

    for parameter in [
        "def T(_n: Nat) -> Type => hold(val); def val(a: T(0)) -> T(0) => val(a);",
        "def T(_n: Nat) -> Type => hold(val); def U: Type = T(0); def val(a: U) -> U => val(a);",
    ] {
        assert_eq!(run(&program(parameter)), b"held", "`{parameter}`");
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
            def apply(f: () -> Nat) -> Nat => f();
            def n: Nat = ${value};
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
