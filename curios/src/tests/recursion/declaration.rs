//! How a recursion is declared: a definition that names itself, two that name each other, a binding in a block, which names neither itself nor what follows it, and two spellings of one recursion read as one function.

use {crate::test_support::*, curios_common::fill};

#[test]
fn two_definitions_that_name_each_other_are_mutually_recursive() {
    let source = r#"
        use /std/{Nat}
        def f(n : Nat) -> Nat => match n | 0 => 0 | p + 1 => g(p) end;
        def g(n : Nat) -> Nat => match n | 0 => 1 | p + 1 => f(p) end;
        /std/print(Nat/to_str(f(3)))
        "#;

    assert_eq!(run(source), b"1");
}

#[test]
fn a_definition_that_names_itself_recurses() {
    let source = r#"
        use /std/{Nat}
        def count(n : Nat) -> Nat => match n | 0 => 0 | p + 1 => count(p) + 1 end;
        /std/print(Nat/to_str(count(3)))
        "#;

    assert_eq!(run(source), b"3");
}

/// A `let` in a block is no recursion, so one whose value or type writes the name it binds is refused at that name, whatever it binds, a function, a value, a pattern's or what a `!` performs, and whether or not the name stands for something outside the block, a parameter or a declaration. The control names it otherwise, and the outer name is what it reads.
#[test]
fn a_binding_that_writes_its_own_name_is_refused_whatever_stands_outside_the_block() {
    let program = |binding: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, Io, print}
            use /std/ops/{Monad}
            def far(k: Nat) -> Nat => k + 40;
            def deed(k: Nat) -> Io(Nat) => Monad/pure(k);
            def f(near: Nat) -> Io({}) =>
                ${binding}
                print("ran");
            f(1)
            "#,
            binding
        )
    };

    for (binding, renamed, name) in [
        (
            "let go(k: Nat) -> Nat => match k | 0 => 0 | p + 1 => go(p) end;",
            "let go(k: Nat) -> Nat => match k | 0 => 0 | p + 1 => far(p) end;",
            "go",
        ),
        ("let near = near + 1;", "let nearer = near + 1;", "near"),
        (
            "let near: Nat = near + 1;",
            "let nearer: Nat = near + 1;",
            "near",
        ),
        (
            "let far(k: Nat) -> Nat => far(k) + 1;",
            "let farther(k: Nat) -> Nat => far(k) + 1;",
            "far",
        ),
        (
            "let near: Eq()(near, near) = Eq/refl();",
            "let same: Eq()(near, near) = Eq/refl();",
            "near",
        ),
        (
            "let (near, _) = (near, 2);",
            "let (nearer, _) = (near, 2);",
            "near",
        ),
        (
            "let near = deed(near)!;",
            "let nearer = deed(near)!;",
            "near",
        ),
        (
            "let near = (() => near + 1)();",
            "let nearer = (() => near + 1)();",
            "near",
        ),
    ] {
        assert_eq!(run(&program(renamed)), b"ran", "{renamed}");
        let report = error(&program(binding));
        assert!(
            report.contains("binding names itself")
                && report.contains(&format!("`{name}` is written in what it is bound to")),
            "{binding}\n{report}"
        );
    }
}

/// A loop in a block that hands on a proof its arm retyped is refused as any other that names itself is, so none is typed at what the block knows alone.
#[test]
fn a_loop_in_a_block_over_what_an_arm_retyped_is_refused() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        def f(n: Nat, p: Holds(n < 1)) -> Holds(n < 1) =>
            match n
            | 0 => let spin(t: Holds(0 < 1)) -> Holds(0 < 1) => spin(t); spin(p)
            | _ + 1 => p
            end;
        /std/print("unreachable")
        "#,
    );

    assert!(
        report.contains("`spin` is written in what it is bound to"),
        "{report}"
    );
}

// A self-reference under a lambda is a knot forced by need, which the erased program ties through a cell: legal, and the shape a lazy stream takes, a family's, since a structure holding itself through a function's result is refused. The family has a case that holds no stream, since a recursion answers a type that has a value, and a stream that never ends is none.
#[test]
fn a_value_that_names_itself_under_a_lambda_is_admitted() {
    let source = r#"
        use /std/{Nat}
        induct Stream : pub Type | cons(head: Nat, tail: () -> Stream) | ended() end
        def ones : Stream = Stream/cons(1, () => ones);
        def head(s : Stream) -> Nat => match s | cons(h, _) => h | ended() => 0 end;
        def rest(s : Stream) -> Stream => match s | cons(_, t) => t() | ended() => s end;
        /std/print(Nat/to_str(head(rest(ones)) + head(ones)))
        "#;

    assert_eq!(run(source), b"2");
}

// Two definitions that write one recursion two ways are one function to both checkers, called and bare: their groups are compared as the binders they are, and neither is unfolded against the other.
#[test]
fn two_spellings_of_one_recursion_are_one_function() {
    let source = r#"
        use /std/{Nat, Eq}
        def f(n : Nat) -> Nat => match n | 0 => 0 | k + 1 => f(k) + 2 end;
        def h(n : Nat) -> Nat => match n | 0 => 0 | k + 1 => 2 + h(k) end;
        def called(n : Nat) -> Eq()(f(n), h(n)) => Eq/refl();
        def bare : Eq()(f, h) = Eq/refl();
        /std/print(Nat/to_str(f(3)))
        "#;

    assert_eq!(run(source), b"6");
}
