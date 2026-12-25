//! A recursive group's members as its signatures, bodies and tail read them, and as the reading that grades the group does: by value where the group descends, and standing for nothing where it does not. A group is one recursion: bindings joined by `and` that do not need one another are read as if each were written apart. The elaborator settles a group once its last body is in, a read of a member waiting until then, and states on it whether it descends; the certifier holds the group to the statement before it reads a body.
//!
//! The rule is `curios-cert`'s README, *A group states whether it descends, and is unfolded only where it does*. The certifier's half is `curios_cert`'s `recheck::recursion_tests`, under the same names.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// `Flip` names nothing of the group it is written in, so it is the binding it would be alone, and `claimed`, joined to it by `and`, states `Flip(false)` in its own body, which is the `True` the control states as `stated`'s type, where its body is checked. Both run.
#[test]
fn a_member_known_to_terminate_is_read_by_value_in_its_groups_bodies() {
    let read_in_a_body = r#"
        use /std/{Bool, print}
        use /std/Bool/{True, False, Holds}

        pub let outer(_: Bool) -> Holds(true) =>
            let Flip(b: Bool) -> Prop => match b | false => True | true => False end
            and claimed: Holds(true) = (() =>
                let _: Flip(false) = True/qed();
                True/qed())();
            claimed;

        print("ok")
        "#;
    assert_eq!(run(read_in_a_body), b"ok");

    let stated_in_a_signature = r#"
        use /std/{Bool, print}
        use /std/Bool/{True, False, Holds}

        pub let outer(_: Bool) -> Holds(true) =>
            let Flip(b: Bool) -> Prop => match b | false => True | true => False end
            and stated: Flip(false) = True/qed();
            let _ = stated;
            True/qed();

        print("ok")
        "#;
    assert_eq!(run(stated_in_a_signature), b"ok");
}

// `b` and `c` are values, so their group owes no descent, and `b` names nothing of the group, so it is the binding it would be alone: `c`'s body reads `Holds(b)` as the `True` `qed` inhabits.
#[test]
fn a_member_of_a_group_that_owes_no_descent_is_read_once_known_to_terminate() {
    let source = r#"
        use /std/{Bool, print}
        use /std/Bool/{True, Holds}

        pub let outer(_: Bool) -> Bool =>
            let b: Bool = true
            and c: Bool = (() =>
                let _: Holds(b) = True/qed();
                false)();
            c;

        print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// `b(n)` calls itself at `n`, nothing below it, so it does not descend, and `c`'s body reads `Holds(b(0))` over a `b` that stands for nothing, though `b(0)` is `true`: an equation of a member that need not terminate is no fact. The control's `b` calls itself at the predecessor, so it descends.
#[test]
fn a_member_on_a_cycle_that_does_not_descend_stands_for_nothing_in_its_bodies() {
    control(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        pub let outer(_: Nat) -> Bool =>
            let b(n: Nat) -> Bool => match n | 0 => true | k + 1 => b(k) end
            and c: Bool = (() =>
                let _: Holds(b(0)) = True/qed();
                false)();
            c;

        print("")
        "#,
        b"",
    )
    .refused(&[
        ("| k + 1 => b(k) end", "| _ + 1 => b(n) end"),
    ])
    .by_elaborator_in("/outer", |error| {
        matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "/sys/Bool/True" && pinned(expected) == "/sys/Bool/Holds(b(0))")
    });
}

// The tail reads a member as the group's bodies read it: `b(n)` calls itself at `n`, so it does not descend, and the tail's `Holds(b(1))` reads a `b` that stands for nothing, where by its projection out of the group it would unfold `b(1)` without end. The control's `b` descends, so the tail reads `b(1)` as the `true` it is.
#[test]
fn a_member_withheld_stands_for_nothing_in_its_groups_tail() {
    control(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True, Holds}

        pub let outer(_: Nat) -> Bool =>
            let b(n: Nat) -> Bool => match n | 0 => true | k + 1 => b(k) end;
            let _: Holds(b(1)) = True/qed();
            false;

        print("")
        "#,
        b"",
    )
    .refused(&[("| k + 1 => b(k) end", "| _ + 1 => b(n) end")])
    .by_elaborator_in("/outer", |error| {
        matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "/sys/Bool/True" && pinned(expected) == "/sys/Bool/Holds(b(1))")
    });
}

// A call of a member withheld is a neutral in the tail, a scrutinee included, and so is one under a call of a member that descends: `g` calls nothing but `h`, so `g(n)` is the `h(n)` that stands for nothing. Read by its projection out of the group, either call was unfolded until the declaration's budget was spent.
#[test]
fn a_call_of_a_member_withheld_is_no_redex_in_its_groups_tail() {
    let alone = r#"
        use /std/{Nat, print}

        pub let f(n: Nat) -> Nat =>
            let g(k: Nat) -> Nat => g(k);
            match g(n) | 0 => 0 | _ + 1 => 1 end;

        print("ok")
        "#;
    assert_eq!(run(alone), b"ok");

    let beside_one_known = r#"
        use /std/{Nat, print}

        pub let f(n: Nat) -> Nat =>
            let g(k: Nat) -> Nat => h(k)
            and h(k: Nat) -> Nat => h(k);
            match g(n) | 0 => 0 | _ + 1 => 1 end;

        print("ok")
        "#;
    assert_eq!(run(beside_one_known), b"ok");
}

// `b` calls itself with nothing below, so it does not descend and nothing unfolds it: the group, whose `b` is a type, is named for not descending before `c`'s body would unfold `b` into a list of itself without end. The control declares `b` apart, a list of `Nat`.
#[test]
fn a_group_listing_itself_is_refused_for_not_descending() {
    control(
        r#"
        use /std/{List, Nat, print}

        pub let outer(n: Nat) -> Nat =>
            let b: Type = List(Nat);
            let c: b = [];
            n;

        print("")
        "#,
        b"",
    )
    .refused(&[(
        "let b: Type = List(Nat);\n            let c: b = [];",
        "let b: Type = List(b);\n            let c: b = [];",
    )])
    .by_elaborator_in("/outer", |error| {
        matches!(error, Error::PartialInErasedPosition { .. })
    });
}

// `f` and `g` each read the other's value at an argument below their own, so the two are one recursion that descends: each one's reading of the other waits until both bodies are in. The certifier grades the group before it types a body, and the run puts the program to it whole, so this one has no Curios/Core twin.
#[test]
fn two_members_reading_each_other_below_their_arguments_stand() {
    let source = r#"
        use /std/{Nat, Eq, print}

        pub let outer(n: Nat) -> Nat =>
            let T(m: Nat) -> Type => match m | 0 => Nat | k + 1 => T(k) end
            and f(m: Nat) -> {Nat, Nat} => (m, match m | 0 => 0 | k + 1 => let _: Eq()(g(k).0, k) = Eq/refl(); g(k).1 end)
            and g(m: Nat) -> {Nat, Nat} => (m, match m | 0 => 0 | k + 1 => let _: Eq()(f(k).0, k) = Eq/refl(); f(k).1 end);
            f(n).1 + 42;

        print(Nat/to_str(outer(3)))
        "#;
    assert_eq!(run(source), b"42");
}

// A member known to terminate is read as the scope stands where it is unfolded: `g` reads `c`, and in `m`'s `true` arm on `c` it is `7`, so the arm's `Holds(g(3) == 7)` holds by reduction in both checkers. `a_member_read_in_an_arm_reads_what_the_arm_bound` puts the same to the certifier alone.
#[test]
fn a_member_read_in_an_arm_reads_what_the_arm_bound() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        let f(c: Bool) -> Nat =>
            let g(i: Nat) -> Nat =>
                match c | true => 7 | false => i end
            and m(_u: {}) -> Nat =>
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

// A group nested in a member's body is graded with its own members and the enclosing group's standing for nothing: `g` matching on its own call, or on a call of `f`, is classified, and `f`, which encloses it, with it, where grading either unfolded the call. The control's `g` descends.
#[test]
fn a_group_nested_in_a_member_is_graded_standing_for_nothing() {
    let control = control(
        r#"
        use /std/{Nat, print}

        pub let f(n: Nat) -> Nat =>
            let g(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => g(j) end;
            g(n);
        pub let T(n: Nat) -> Type => match f(n) | 0 => Nat | _ + 1 => Nat end;
        pub let x: T(0) = 3;

        print("ok")
        "#,
        b"ok",
    );
    let body = "match k | 0 => 0 | j + 1 => g(j) end";

    for shape in [
        "match g(k) | 0 => 0 | _ + 1 => 1 end",
        "match f(k) | 0 => 0 | _ + 1 => 1 end",
    ] {
        f_kept_folded_at_x(control.refused(&[(body, shape)]));
    }
}

// A group written in a term the grader reads is one nothing has classified yet, so a size is not read through it: a redex whose body declares a `g` that only calls itself, read as a call's argument or as the scrutinee whose arm makes the call, leaves `f`'s call unread, where reading it unfolded `g`. The control's argument is a redex of the identity, which reads as `k`, below the `n` it matches on.
#[test]
fn a_group_written_in_a_term_the_grader_reads_is_not_read() {
    let control = control(
        r#"
        use /std/{Nat, print}

        pub let f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => f(((x: Nat) => x)(k)) end;
        pub let T(n: Nat) -> Type => match f(n) | 0 => Nat | _ + 1 => Nat end;
        pub let x: T(0) = 3;

        print("ok")
        "#,
        b"ok",
    );
    for (written, looping) in [
        (
            "((x: Nat) => x)(k)",
            "((x: Nat) => let g(j: Nat) -> Nat => g(j); g(x))(k)",
        ),
        (
            "match n |",
            "match ((x: Nat) => let g(j: Nat) -> Nat => g(j); g(x))(n) |",
        ),
    ] {
        f_kept_folded_at_x(control.refused(&[(written, looping)]));
    }
}

// A group is typed as written, so a call in it through a `let` around it is typed at the type the `let` states, which may say more than its value's inferred type does: `mk`'s value answers a pair inferred at no field that names another, where `first` takes one whose second field is a proof about the first. The control makes the same call with no group around it, and where the group itself binds `mk`.
#[test]
fn a_group_reads_a_let_around_it_at_the_type_it_states() {
    let mk = "let mk(x: Nat) -> {n: Nat, Eq()(n, n)} => (x, Eq/refl());";
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            let first(p: {n: Nat, Eq()(n, n)}) -> Nat => p.0;
            let f(m: Nat) -> Nat => ${body};
            /std/print(Nat/to_str(f(4)))
            "#,
            body
        )
    };
    let alone = program(&fill!("${mk} first(mk(m))", mk));
    let within = program(&fill!(
        "let go(i: Nat) -> Nat => ${mk} match i | 0 => 0 | p + 1 => first(mk(p)) + go(p) end; go(m)",
        mk
    ));
    let around = program(&fill!(
        "${mk} let go(i: Nat) -> Nat => match i | 0 => 0 | p + 1 => first(mk(p)) + go(p) end; go(m)",
        mk
    ));

    assert_eq!(run(&alone), b"4");
    assert_eq!(run(&within), b"6");
    assert_eq!(run(&around), b"6");
}
