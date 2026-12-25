//! A recursion's members as its bodies and what reads it read them, and as the reading that grades the recursion does: by value where it descends, and standing for nothing where it does not. The elaborator settles a recursion once its last body is in, a read of a member waiting until then, and states on it whether it descends; the certifier holds it to the statement before it reads a body.
//!
//! The rule is `curios-cert`'s README, *A group states whether it descends, and is unfolded only where it does*. The certifier's half is `curios_cert`'s `recheck::recursion_tests`, under the same names.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// `b(n)` calls itself at `n`, nothing below it, so it does not descend, and `c`'s body reads `Holds(b(1))` over a `b` that stands for nothing, though `b(0)` is `true`: an equation of a function that need not terminate is no fact, and unfolding `b(1)` would not end. The control's `b` calls itself at the predecessor, so it descends.
#[test]
fn a_recursion_that_does_not_descend_stands_for_nothing_in_what_reads_it() {
    control(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        let b(n: Nat) -> Bool => match n | 0 => true | k + 1 => b(k) end;
        pub let c: Bool = (() =>
            let _: Holds(b(1)) = True/qed();
            false)();

        print("")
        "#,
        b"",
    )
    .refused(&[
        ("| k + 1 => b(k) end", "| _ + 1 => b(n) end"),
    ])
    .by_elaborator_in("/c", |error| {
        matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "/sys/Bool/True" && pinned(expected) == "/sys/Bool/Holds(/b(1))")
    });
}

// A call of a function withheld is a neutral where it is read, a scrutinee included, and so is one under a call of a function that descends: `g` calls nothing but `h`, so `g(n)` is the `h(n)` that stands for nothing. Unfolded, either call would spend the declaration's budget.
#[test]
fn a_call_of_a_recursion_withheld_is_no_redex_where_it_is_read() {
    let alone = r#"
        use /std/{Nat, print}

        let g(k: Nat) -> Nat => g(k);
        pub let f(n: Nat) -> Nat => match g(n) | 0 => 0 | _ + 1 => 1 end;

        print("ok")
        "#;
    assert_eq!(run(alone), b"ok");

    let beside_one_known = r#"
        use /std/{Nat, print}

        let h(k: Nat) -> Nat => h(k);
        let g(k: Nat) -> Nat => h(k);
        pub let f(n: Nat) -> Nat => match g(n) | 0 => 0 | _ + 1 => 1 end;

        print("ok")
        "#;
    assert_eq!(run(beside_one_known), b"ok");
}

// `b` calls itself with nothing below, so it does not descend and nothing unfolds it: `b`, a type, is refused for not descending before `c`'s body would unfold it into a list of itself without end. The control's `b` is a list of `Nat`.
#[test]
fn a_type_listing_itself_is_refused_for_not_descending() {
    control(
        r#"
        use /std/{List, Nat, print}

        pub let b: Type = List(Nat);
        pub let c: b = [];

        print("")
        "#,
        b"",
    )
    .refused(&[("let b: Type = List(Nat);", "let b: Type = List(b);")])
    .by_elaborator_in("/b", |error| {
        matches!(error, Error::PartialInErasedPosition { .. })
    });
}

// `f` and `g` each read the other's value at an argument below their own, so the two are one recursion that descends: each one's reading of the other waits until both bodies are in. The certifier grades the recursion before it types a body, and the run puts the program to it whole.
#[test]
fn two_members_reading_each_other_below_their_arguments_stand() {
    let source = r#"
        use /std/{Nat, Eq, print}

        let f(m: Nat) -> {Nat, Nat} =>
            (m, match m | 0 => 0 | k + 1 => let _: Eq()(g(k).0, k) = Eq/refl(); g(k).1 end);
        let g(m: Nat) -> {Nat, Nat} =>
            (m, match m | 0 => 0 | k + 1 => let _: Eq()(f(k).0, k) = Eq/refl(); f(k).1 end);

        print(Nat/to_str(f(3).1 + 42))
        "#;
    assert_eq!(run(source), b"42");
}

// A function of a block is read as the scope stands where it is unfolded: `g` reads `c`, and in `m`'s `true` arm on `c` it is `7`, so the arm's `Holds(g(3) == 7)` holds by reduction in both checkers.
#[test]
fn a_blocks_function_read_in_an_arm_reads_what_the_arm_bound() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        let f(c: Bool) -> Nat =>
            let g(i: Nat) -> Nat =>
                match c | true => 7 | false => i end;
            let m(_u: {}) -> Nat =>
                match c
                | true =>
                    let _h: Holds(g(3) == 7) = True/qed();
                    0
                | false => 1
                end;
            m(());

        /std/print(Nat/to_str(f(true)))
        "#,
        b"0",
    );
}

/// Whether `refusals` hold `x`'s `T(0)` refused as a mismatch with `f` kept folded: the grader classified `f`, which is then defined with no value, rather than spending its budget on it.
fn f_kept_folded_at_x(refusals: Refusals) {
    refusals
        .by_elaborator_in("/x", |error| matches!(error, Error::TypeMismatch { .. }))
        .folding(|folded| folded.definition == global("/f"));
}

// The reading that grades a group leaves a call of the group where it stands, so a function whose call is read as a scrutinee or an operand is classified `Unfounded` and defined with no value, and `T(0)`, which reads it, is no `Nat`: each was refused as `budget spent` at `f`, its grading unfolding the call it reads. The control's `f` descends on its parameter, so `T(0)` is `Nat`.
#[test]
fn a_call_of_the_group_graded_is_read_as_it_stands() {
    let control = control(
        r#"
        use /std/{Nat, print}

        pub let same(n: Nat) -> Nat => n;
        pub let f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => f(k) end;
        pub let T(n: Nat) -> Type => match f(n) | 0 => Nat | _ + 1 => Nat end;
        pub let x: T(0) = 3;

        print("ok")
        "#,
        b"ok",
    );
    let body = "match n | 0 => 0 | k + 1 => f(k) end";

    for shape in [
        "match f(n) | 0 => 0 | _ + 1 => 1 end",
        "let y = f(n); match y | 0 => 0 | _ + 1 => 1 end",
        "match f(n + 1) | 0 => 0 | _ + 1 => 1 end",
        "match same(f(n)) | 0 => 0 | _ + 1 => 1 end",
        "match f(n) == 0 | true => 0 | false => 1 end",
        "match f(n) + n | 0 => 0 | _ + 1 => 1 end",
        "match (match f(n) | 0 => 0 | _ + 1 => 1 end) | 0 => 0 | _ + 1 => 1 end",
    ] {
        f_kept_folded_at_x(control.refused(&[(body, shape)]));
    }
}

// A field of the group's own call is read as it stands too: `w(n).v` is no size to read, where unfolding `w(n)` to read it built a record holding another such call, until the process was killed for its memory. The control's field descends on `n`.
#[test]
fn a_field_of_a_call_of_the_group_graded_is_read_as_it_stands() {
    control(
        r#"
        use /std/{Nat, print}

        struct R: Type { v: Nat }
        pub let f(n: Nat) -> R => R { v = match n | 0 => 0 | k + 1 => f(k).v end };
        pub let T(n: Nat) -> Type => match f(n).v | 0 => Nat | _ + 1 => Nat end;
        pub let x: T(0) = 3;

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[("match n | 0 => 0 | k + 1 => f(k).v end", "f(f(n).v).v")])
    .by_elaborator_in("/x", |error| matches!(error, Error::TypeMismatch { .. }))
    .folding(|folded| folded.definition == global("/f"));
}

// A call of a function withheld is no size the grader reads: `g` only calls itself, so read as a call's argument or as the scrutinee whose arm makes the call it leaves `f`'s call unread. The control's argument is a redex of the identity, which reads as `k`, below the `n` it matches on.
#[test]
fn a_recursion_withheld_is_no_size_the_grader_reads() {
    let control = control(
        r#"
        use /std/{Nat, print}

        pub let g(j: Nat) -> Nat => match j | 0 => 0 | i + 1 => g(i) end;
        pub let f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => f(((x: Nat) => x)(k)) end;
        pub let T(n: Nat) -> Type => match f(n) | 0 => Nat | _ + 1 => Nat end;
        pub let x: T(0) = 3;

        print("ok")
        "#,
        b"ok",
    );
    let looping = ("match j | 0 => 0 | i + 1 => g(i) end", "g(j)");
    for (written, read) in [
        ("((x: Nat) => x)(k)", "((x: Nat) => g(x))(k)"),
        ("match n | 0", "match ((x: Nat) => g(x))(n) | 0"),
    ] {
        f_kept_folded_at_x(control.refused(&[looping, (written, read)]));
    }
}

// A recursion is typed as written, so a call in it through a `let` around it is typed at the type the `let` states, which may say more than its value's inferred type does: `mk`'s value answers a pair inferred at no field that names another, where `first` takes one whose second field is a proof about the first. The control makes the same call in no recursion.
#[test]
fn a_recursion_reads_a_let_around_its_call_at_the_type_it_states() {
    let program = |f: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            let first(p: {n: Nat, Eq()(n, n)}) -> Nat => p.0;
            ${f}
            /std/print(Nat/to_str(f(4)))
            "#,
            f
        )
    };

    assert_eq!(
        run(&program(
            "let f(m: Nat) -> Nat => let mk(x: Nat) -> {n: Nat, Eq()(n, n)} => (x, Eq/refl()); first(mk(m));"
        )),
        b"4"
    );
    assert_eq!(
        run(&program(
            "let f(i: Nat) -> Nat => let mk(x: Nat) -> {n: Nat, Eq()(n, n)} => (x, Eq/refl()); match i | 0 => 0 | p + 1 => first(mk(p)) + f(p) end;"
        )),
        b"6"
    );
}
