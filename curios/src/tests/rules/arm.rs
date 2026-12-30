//! What an arm is checked at: its own case, and a hypothesis at the instance it was given.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// A recursive call at the predecessor is typed at the predecessor, and the arm's goal at the successor: handed back directly, `bogus(k)` would prove `Eq()(k + 1, 0)` from `Eq()(k, 0)`, so a rule that typed the call at the scrutinee rather than at the peeled index would make every predicate provable by induction. The control builds a vector at each length from the one below, which only the call at the predecessor types.
#[test]
fn a_recursive_call_at_the_predecessor_is_typed_there() {
    control(
        r#"
        use /std/{Nat, List}
        def bogus(n : Nat) -> List/Sized(Nat, n) =>
            match n
            | 0 => List/Sized/nil()
            | k + 1 => List/Sized/cons(k, bogus(k))
            end;
        /std/print(Nat/to_str(List/Sized/get(bogus(3), 0)))
        "#,
        b"2",
    )
    .refused(&[
        ("{Nat, List}", "{Nat, Eq}"),
        ("-> List/Sized(Nat, n) =>", "-> Eq()(n, 0) =>"),
        ("| 0 => List/Sized/nil()", "| 0 => Eq/refl()"),
        ("List/Sized/cons(k, bogus(k))", "bogus(k)"),
        ("Nat/to_str(List/Sized/get(bogus(3), 0))", "\"FORGED\""),
    ])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A natural-number dispatch's default binds nothing and refines no index, so it is checked at the scrutinee's own value: its goal is `Eq()(n, 0)` for an arbitrary `n`, which `Eq/refl()` cannot inhabit. Checked at the `0` arm's instance — the shape a refinement leak would produce — reflexivity would discharge it and every natural would equal zero. The control states what reflexivity proves at every value.
#[test]
fn a_dispatch_default_is_checked_at_its_scrutinee() {
    control(
        r#"
        use /std/{Nat, Eq}
        def bogus(n : Nat) -> Eq()(n, n) =>
            match n
            | 0 => Eq/refl()
            | _ => Eq/refl()
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(n, n) =>", "-> Eq()(n, 0) =>")])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A `Bool` arm is checked at its own case value: the `false` arm's goal is the match's at `false`, so `Eq/refl()` would have to inhabit `Eq()(false, true)`, and an arm rule that refined the scrutinee to the wrong case, or to none, would let every boolean equal `true`. The control's goal reduces at each arm's own case.
#[test]
fn a_boolean_arm_is_checked_at_its_own_case() {
    control(
        r#"
        use /std/{Bool, Eq}
        def bogus(b : Bool) -> Eq()(Bool/not(Bool/not(b)), b) =>
            match b
            | true => Eq/refl()
            | false => Eq/refl()
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "-> Eq()(Bool/not(Bool/not(b)), b) =>",
        "-> Eq()(b, true) =>",
    )])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A dispatch's literal arm is checked at that literal: the `1` arm's goal is the match's at `1`, which `Eq/refl()` cannot inhabit for `Eq()(1, 0)` — the default arm's companion, a literal arm refined to the wrong literal. The control states what reflexivity proves at every value.
#[test]
fn a_dispatch_literal_arm_is_checked_at_that_literal() {
    control(
        r#"
        use /std/{Nat, Eq}
        def bogus(n : Nat) -> Eq()(n, n) =>
            match n
            | 0 => Eq/refl()
            | 1 => Eq/refl()
            | _ => Eq/refl()
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(n, n) =>", "-> Eq()(n, 0) =>")])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A guard's arm learns its own comparison and nothing stronger: `x <= y` at `true` is no `x < y`, which fails at `x = y`. The control states the comparison the arm learns.
#[test]
fn a_guard_at_most_does_not_answer_the_strict_comparison() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True, Holds}

        def strict(x: Nat, y: Nat, h: Holds(x <= y)) -> Holds(x <= y) =>
            match x <= y | true => True/qed() | false => match h end end;

        /std/print(Nat/to_str(0))
        "#,
        b"0",
    )
    .refused(&[("-> Holds(x <= y) =>", "-> Holds(x < y) =>")])
    .by_elaborator_in("/strict", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// What an arm's equation holds one is one as long as the arm: inside the `0` arm `f(h(x))` is `f(0)`, and after the match nothing says `h(x)` is `0`. The control claims after the arm what holds without it.
#[test]
fn what_an_arms_equation_holds_one_is_apart_after_the_arm() {
    control(r#"
        use /std/{Nat, Eq}

        def leak(f: (Nat) -> Nat, h: (Nat) -> Nat, x: Nat) -> Eq()(f(h(x)), f(h(x))) =>
            let warm: Nat = match h(x) | 0 => let seen: Eq()(f(h(x)), f(0)) = Eq/refl(); 0 | k + 1 => 0 end;
            Eq/refl();

        /std/print(Nat/to_str(0))
        "#, b"0")
        .refused(&[("-> Eq()(f(h(x)), f(h(x))) =>", "-> Eq()(f(h(x)), f(0)) =>")])
        .by_elaborator_in("/leak", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What a guard's spelling settled under a split's re-typing answers is the split's: at `c = true` `p` and `q` are units, `h(q, p)` is the `h(p, q)` the arm around it assumes `0`, and the guard is `k(0)`, inside a lambda there as anywhere in the arm, and after the split nothing says so. `curios-cert`'s `scope_tests` hold the certifier to the same terms. The control claims nothing past the split.
#[test]
fn a_guard_settled_in_a_lambda_inside_a_split_answers_nothing_after_the_split() {
    control(r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def leak(c: Bool, h: (F(c), F(c)) -> Nat, k: (Nat) -> Bool, p: F(c), q: F(c), nought: Holds(h(p, q) == 0), guard: Holds(match h(q, p) | 0 => k(0) | _ => k(1) end)) -> True =>
            match h(p, q)
            | _ + 1 => match nought end
            | 0 =>
                match (match h(q, p) | 0 => k(0) | _ => k(1) end)
                | false => match guard end
                | true =>
                    let split: Nat = match c | false => 0 | true => ((settled: Holds(k(0))) => 0)(True/qed()) end;
                    True/qed()
                end
            end;

        /std/print(Nat/to_str(0))
        "#, b"0")
        .refused(&[(") -> True =>\n", ") -> Holds(k(0)) =>\n")])
        .by_elaborator_in("/leak", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The same guard settled in the arm of a split the operands are units in, and asked in the arm where they are numbers. The control claims nothing in the other arm.
#[test]
fn a_guard_settled_in_one_arm_of_a_split_answers_nothing_in_the_other() {
    control(r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | false => {} | true => Nat end;
        def leak(c: Bool, h: (F(c), F(c)) -> Nat, k: (Nat) -> Bool, p: F(c), q: F(c), nought: Holds(h(p, q) == 0), guard: Holds(match h(q, p) | 0 => k(0) | _ => k(1) end)) -> True =>
            match h(p, q)
            | _ + 1 => match nought end
            | 0 =>
                match (match h(q, p) | 0 => k(0) | _ => k(1) end)
                | false => match guard end
                | true =>
                    match c
                    | false => let settled: Holds(k(0)) = True/qed(); True/qed()
                    | true => True/qed()
                    end
                end
            end;

        /std/print(Nat/to_str(0))
        "#, b"0")
        .refused(&[(") -> True =>\n", ") -> Holds(k(0)) =>\n")])
        .by_elaborator_in("/leak", |error| matches!(error, Error::TypeMismatch { .. }));
}

// IEEE's equality, `Flt/eql`, calls the two zeros equal where they are two terms, so a float equality's arm learns the comparison and no equation of its operands. Read as one, `eq_of_eql` would prove `+0.0` and `-0.0` one value, whose bytes differ. The control states the comparison the arm learns, which holds of `+0.0` and `-0.0`.
#[test]
fn a_float_equality_arm_learns_no_equation_of_its_operands() {
    control(
        r#"
        use /std/{Flt, Eq}
        use /std/Bool/{True, Holds}

        def eq_of_eql(a: Flt, b: Flt, h: Holds(Flt/eql(a, b))) -> Holds(Flt/eql(a, b)) =>
            match Flt/eql(a, b) | true => True/qed() | false => match h end end;

        def _same: Holds(Flt/eql(+0.0, -0.0)) = eq_of_eql(+0.0, -0.0, True/qed());

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("-> Holds(Flt/eql(a, b)) =>", "-> Eq()(a, b) =>"),
        ("| true => True/qed()", "| true => Eq/refl()"),
        ("def _same: Holds(Flt/eql(+0.0, -0.0))", "def _forged: Eq()(+0.0, -0.0)"),
    ])
    .by_elaborator_in(
        "/eq_of_eql",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/std/Eq/Eq(Flt)(a, b)"),
    );
}

// No order relates a NaN, so a float comparison that came back false states no mirror: under the false arm of `a < b`, `b <= a` is false wherever `a` is a NaN. Read as its dual, as a total order's is, the arm would hand `mirror` a proof of `1.0 <= +nan.0`, which is `False`. The control compares naturals, a total order, whose false arm states the mirror.
#[test]
fn a_false_float_comparison_arm_learns_no_mirror() {
    control(
        r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{True, Holds}

        def mirror(a: Nat, b: Nat, h: Holds(Bool/not(Nat/lt(a, b)))) -> Holds(Nat/le(b, a)) =>
            match Nat/lt(a, b) | true => match h end | false => prove() end;

        def _mirrored: Holds(Nat/le(1, 2)) = mirror(2, 1, True/qed());

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("{Nat, Bool, prove}", "{Flt, Bool, prove}"),
        (
            "(a: Nat, b: Nat, h: Holds(Bool/not(Nat/lt(a, b)))) -> Holds(Nat/le(b, a))",
            "(a: Flt, b: Flt, h: Holds(Bool/not(Flt/lt(a, b)))) -> Holds(Flt/le(b, a))",
        ),
        ("match Nat/lt(a, b) |", "match Flt/lt(a, b) |"),
        (
            "def _mirrored: Holds(Nat/le(1, 2)) = mirror(2, 1, True/qed());",
            "def _forged: Holds(Flt/le(1.0, +nan.0)) = mirror(+nan.0, 1.0, True/qed());",
        ),
    ])
    .by_elaborator_in(
        "/mirror",
        |error| matches!(error, Error::UndischargedBound { bound, .. } if pinned(bound) == "/std/Bool/Holds(/sys/Flt/le(b, a))"),
    );
}

// A literal dispatch is a `Nat`'s or a `Byte`'s alone. Over a float it would read IEEE's `==`, which takes `-0.0` at the arm `0` while that arm's case states the scrutinee is the literal, `+0.0`: an arm proving `Eq()(f, +0.0)` would prove it of `-0.0`. The control dispatches a `Nat`.
#[test]
fn a_literal_dispatch_reads_no_float() {
    control(
        r#"
        use /std/{Nat}

        def tag(f: Nat) -> Nat => match f | 0 => 1 | _ => 0 end;

        /std/print(Nat/to_str(tag(0)))
        "#,
        b"1",
    )
    .refused(&[
        ("{Nat}", "{Nat, Flt}"),
        ("tag(f: Nat)", "tag(f: Flt)"),
        ("tag(0)))", "tag(-0.0)))"),
    ])
    .by_elaborator_in(
        "/tag",
        |error| matches!(error, Error::MatrixLiteralColumn { scrutinee, .. } if pinned(scrutinee) == "Flt"),
    );
}

// `A` and `B` are one group whose parameters share the name `n`, a `Nat` in one and a `Bool` in the other, and `mkA`'s payload states `n == 1` of its own family's. An `A(0)` holds a `Holds(0 == 1)`, so `forged`'s `qed` would fit only where the case were read at its sibling's parameter, or at another instance's, and `f` would hand it on at `False`. The certifier puts the same proposition as Curios/Core under this name, in `curios-cert`'s `recheck::case_tests`. The control is an `A(1)`, which holds a `Holds(1 == 1)` that `qed` inhabits, and its arm runs.
#[test]
fn a_case_reads_its_own_familys_parameter_in_a_group() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{False, True, Holds}

        induct A(n: Nat): Type
        | mkA(h: Holds(n == 1), other: B(true))
        end
        induct B(n: Bool): Type
        | mkB(h: Holds(n), other: A(0))
        | base()
        end

        def f(x: A(1)) -> Nat => match x | mkA(h, _) => 1 end;

        def forged: Nat = f(A/mkA(True/qed(), B/base()));

        /std/print(Nat/to_str(forged))
        "#,
        b"1",
    )
    .refused(&[
        ("f(x: A(1)) -> Nat", "f(x: A(0)) -> False"),
        ("mkA(h, _) => 1", "mkA(h, _) => h"),
        ("def forged: Nat", "def forged: False"),
        ("Nat/to_str(forged)", "\"FORGED\""),
    ])
    .by_elaborator_in("/forged", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// What a guard's spelling settled inside an arm of a split on an expression answers is that arm's: under `g(c) = true` the operands are units, so the match on a proof that `h(p)` is `h(q)` is its one arm and the guard is `k(0)`, which `one` asks for there, and after the split nothing says so. Nothing before the split names `k`, so the guard is first settled inside it. `curios-cert`'s `recheck::equation_tests` hold the certifier to the same term. The control claims nothing past the split.
#[test]
fn a_guard_settled_under_an_inner_arms_equation_answers_nothing_after_that_arm() {
    control(r#"
        use /std/{Nat, Bool, Eq}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def same(@x: Nat, @y: Nat, e: Eq()(x, y)) -> Bool => match e | refl() => true end;
        def leak(g: (Bool) -> Bool, c: Bool, h: (F(g(c))) -> Nat, k: (Nat) -> Bool, p: F(g(c)), q: F(g(c)), at: Eq()(h(p), h(q))) -> True =>
            match (match same(at) | true => k(0) | false => k(1) end)
            | true =>
                let split: {} = match g(c) | false => () | true => let one: Holds(k(0)) = True/qed(); () end;
                let after: True = True/qed();
                True/qed()
            | false => True/qed()
            end;

        /std/print(Nat/to_str(0))
        "#, b"0")
        .refused(&[("let after: True =", "let after: Holds(k(0)) =")])
        .by_elaborator_in("/leak", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A refused arm is not taken for one no reduction takes on the strength of its sibling's equation: under the `false` arm's `g(e) = false` the guard's proof is `False` and `g(e)` is forced to `false`, and the `true` arm, which hands `True/qed()` on at `False`, is refused. `curios-cert`'s `recheck::equation_tests` hold the certifier to the same program, where a refused arm can be withdrawn. The control states what the `true` arm proves.
#[test]
fn a_refused_arm_is_not_withdrawn_by_its_siblings_equation() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, False, Holds}

        def w(g: (Bool) -> Bool, e: Bool, h: Holds(g(e))) -> Holds(g(e)) =>
            match g(e)
            | false => let k: Holds(g(e) == false) = True/qed(); match h end
            | true => True/qed()
            end;

        /std/print(Nat/to_str(0))
        "#,
        b"0",
    )
    .refused(&[("-> Holds(g(e)) =>", "-> False =>")])
    .by_elaborator_in("/w", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A guard an inner arm restated is settled in that arm and goes with it: at `c = true` the split re-types `p` and `q` at `{}`, where `h(q, p)` is the `h(p, q)` the arm around it assumes `0`, and so the guard is `k(0)`, and settling `inside` asks for the guard's spelling there. The recorded guard steps aside while the split's arm stands, settled nowhere in it, so after the split `after` reads the guard with `c` open, where it is the stuck match and not `k(0)`. Settled inside the arm, the recorded guard's spelling outlived it, and `forged`, closed at `P := (k) => Holds(k(0))`, `c := false` and `k := (n) => n == 1`, stood at `False`. The soundness board's fixed ticket `elimination/2026_10_09_a_guards_reduced_spelling_is_settled_under_one_case_of_a_split_inside_its_arm_and_answers_outside_that_case` holds the same program. The control: inside the split's arm the guard's restatement settles under the arm's re-typing, where `p` and `q` stand at `{}` and the guard is `k(0)`, so `inside` proves `k(0)` there, and after the split `after` claims only what holds anyway.
#[test]
fn a_guard_restated_in_an_inner_arm_is_settled_nowhere_in_it() {
    control(r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, False, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def f(P: ((Nat) -> Bool) -> Prop, c: Bool, h: (F(c), F(c)) -> Nat, k: (Nat) -> Bool, p: F(c), q: F(c), nought: Holds(h(p, q) == 0), into: (Holds(true || k(0))) -> P(k)) -> (Holds(match h(q, p) | 0 => k(0) | _ => k(1) end)) -> P(k) =>
            match h(p, q)
            | _ + 1 => match nought end
            | 0 =>
                match (match h(q, p) | 0 => k(0) | _ => k(1) end)
                | true => (_: Holds(true)) =>
                    let split: {} = match c | false => () | true => let inside: Holds(k(0)) = True/qed(); () end;
                    let after: Holds(true || k(0)) = True/qed();
                    into(after)
                | false => (g: Holds(false)) => match g end
                end
            end;

        let forged = f;

        /std/print(Nat/to_str(0))
        "#, b"0")
        .refused(&[
            ("into: (Holds(true || k(0))) -> P(k)", "into: (Holds(k(0))) -> P(k)"),
            ("let inside: Holds(k(0)) =", "let inside: Holds(true || k(0)) ="),
            ("let after: Holds(true || k(0)) =", "let after: Holds(k(0)) ="),
            ("let forged = f;", "def forged: False = f((k: (Nat) -> Bool) => Holds(k(0)), false, (x: Nat, _y: Nat) => x, (n: Nat) => n == 1, 0, 1, True/qed(), (x: Holds(0 == 1)) => x)(True/qed());"),
        ])
        .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A guard restated in the arm of one split is settled in no arm of a second split nested inside it, and the recorded guard stands aside through both: after the splits `after` reads the guard with `c` open, where it is the stuck match and not `k(0)`. The control claims `k(0)` inside both, where `p` and `q` are units and `h(q, p)` is the `h(p, q)` assumed `0`, and states `after` at `Holds(true || k(0))`, which holds at every value.
#[test]
fn a_guard_restated_in_a_nested_split_is_settled_nowhere_in_either_arm() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def f(P: ((Nat) -> Bool) -> Prop, c: Bool, d: Bool, h: (F(c), F(c)) -> Nat, k: (Nat) -> Bool, p: F(c), q: F(c), nought: Holds(h(p, q) == 0), into: (Holds(true || k(0))) -> P(k)) -> (Holds(match h(q, p) | 0 => k(0) | _ => k(1) end)) -> P(k) =>
            match h(p, q)
            | _ + 1 => match nought end
            | 0 =>
            match (match h(q, p) | 0 => k(0) | _ => k(1) end)
            | true => (_: Holds(true)) =>
                let split: {} = match c | false => () | true => (match d | true => let inside: Holds(k(0)) = True/qed(); () | false => () end) end;
                let after: Holds(true || k(0)) = True/qed();
                into(after)
            | false => (g: Holds(false)) => match g end
            end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("use /std/Bool/{True, Holds}", "use /std/Bool/{True, False, Holds}"),
        ("into: (Holds(true || k(0))) -> P(k)", "into: (Holds(k(0))) -> P(k)"),
        ("let after: Holds(true || k(0))", "let after: Holds(k(0))"),
        (
            "/std/print(\"ok\")",
            "def forged: False = f((k: (Nat) -> Bool) => Holds(k(0)), false, true, (x: Nat, _y: Nat) => x, (n: Nat) => n == 1, 0, 1, True/qed(), (x: Holds(0 == 1)) => x)(True/qed());\n\n        /std/print(\"ok\")",
        ),
    ])
    .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The false arm of `x < y` knows `y <= x` over `Nat`, its guard's negation on a total order, and not over `Flt`, where against a NaN both directions are false: the arm stays typed at `Holds(y <= x)` and `qed` is refused there, where `forged` would be `False` at a NaN. `curios_cert`'s `recheck::equation_tests` puts the module to the certifier under this name. The control is the same program over `Nat`.
#[test]
fn a_float_comparisons_mirror_is_not_read_under_its_false_arm() {
    control(
        r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{True, False, Holds}

        pub def M(b: Bool, x: Nat, y: Nat) -> Prop =>
            match b | true => True | false => Holds(Nat/le(y, x)) end;

        pub def f(x: Nat, y: Nat) -> M(Nat/lt(x, y), x, y) =>
            match Nat/lt(x, y) | true => True/qed() | false => prove() end;

        let forged = f;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("use /std/{Nat, Bool, prove}", "use /std/{Flt, Bool, prove}"),
        ("M(b: Bool, x: Nat, y: Nat)", "M(b: Bool, x: Flt, y: Flt)"),
        ("Holds(Nat/le(y, x))", "Holds(Flt/le(y, x))"),
        (
            "f(x: Nat, y: Nat) -> M(Nat/lt(x, y), x, y)",
            "f(x: Flt, y: Flt) -> M(Flt/lt(x, y), x, y)",
        ),
        ("match Nat/lt(x, y) |", "match Flt/lt(x, y) |"),
        ("let forged = f;", "def forged: False = f(+nan.0, 0.0);"),
    ])
    .by_elaborator_in("/f", |error| {
        matches!(error, Error::UndischargedBound { .. })
    });
}

// A character dispatch reads the code its view projects, and its default binds nothing and refines no code, so it is checked at the scrutinee itself: its goal is `Holds(c == 'a')` for any character, which `qed` cannot inhabit. Checked at the `'a'` arm's instance — the shape a refinement read off the code and leaked to the default would produce — `bogus('b')` would be a proof of `False`. `curios-cert`'s `recheck::case_tests` puts the module to the certifier under this name. The control states what holds of every character.
#[test]
fn a_character_dispatch_default_is_checked_at_its_scrutinee() {
    control(
        r#"
        use /std/{Char}
        use /std/Bool/{True, Holds}

        def bogus(c: Char) -> Holds(true || c == 'a') =>
            match c
            | 'a' => True/qed()
            | _ => True/qed()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Holds(true || c == 'a') =>", "-> Holds(c == 'a') =>")])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A string's arm is checked at every byte it read and at its end: `"a"`'s arm is the string `0x[0x61]`, where `s == "ab"` is `False`, and no prefix of `"ab"` that a longer string reaches too. Read as the run it begins, its `qed` would prove `"a" == "ab"`. `curios-cert`'s `recheck::case_tests` puts a run's cons arm to the certifier at the empty string. The control states what holds of every string.
#[test]
fn a_string_arm_is_checked_at_the_bytes_it_read() {
    control(
        r#"
        use /std/{Str}
        use /std/Bool/{True, Holds}

        def bogus(s: Str, h: Holds(s == s)) -> Holds(s == s) =>
            match s
            | "ab" => True/qed()
            | "a" => True/qed()
            | _ => h
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("h: Holds(s == s)", "h: Holds(s == \"ab\")"),
        ("-> Holds(s == s) =>", "-> Holds(s == \"ab\") =>"),
    ])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// The rows after a guarded arm fall through to its guard's `false` arm and are checked there: where `x == 'a'` failed, `Holds(c == 'a')` is `False`, which `qed` cannot inhabit. Checked where the guard held — the shape a fall-through read under its guard's success would produce — `bogus('b')` would be a proof of `False`. `curios-cert`'s `recheck::case_tests` puts the module to the certifier under this name. The control states what holds of every character.
#[test]
fn a_guards_fall_through_is_checked_where_the_guard_failed() {
    control(
        r#"
        use /std/{Char}
        use /std/Bool/{True, Holds}

        def bogus(c: Char) -> Holds(true || c == 'a') =>
            match c
            | x, x == 'a' => True/qed()
            | _ => True/qed()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Holds(true || c == 'a') =>", "-> Holds(c == 'a') =>")])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A bind guard's string is taken apart by its bytes and fails in more ways than one, so the rows after it are read once, where the guard has not run: there `g(s) == "ok"` is unknown, which `qed` cannot inhabit. Read where the bind guard matched, `bogus("a", (t: Str) => t)` would be a proof of `False`. The control states what holds of every string.
#[test]
fn a_bind_guards_fall_through_is_checked_where_its_string_was_missed() {
    control(
        r#"
        use /std/{Str}
        use /std/Bool/{True, Holds}

        def bogus(s: Str, g: (Str) -> Str) -> Holds(true || g(s) == "ok") =>
            match s
            | x, let "ok" = g(x) => True/qed()
            | _ => True/qed()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "-> Holds(true || g(s) == \"ok\") =>",
        "-> Holds(g(s) == \"ok\") =>",
    )])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A value whose type is `Char` only under an arm's equation is dispatched on the code the certifier reads there, and the default refines nothing: under `g(n) = true` the inner default's goal is `Holds(x == 'a')` for any `x`, which `qed` cannot inhabit. `curios-cert`'s `recheck::case_tests` puts the module to the certifier under this name. The control states what holds of every value.
#[test]
fn a_character_dispatch_on_a_type_an_arm_reduces_is_checked_at_its_scrutinee() {
    control(
        r#"
        use /std/{Bool, Char, Nat}
        use /std/Bool/{True, Holds}

        def T(b: Bool) -> Type => match b | true => Char | false => Nat end;

        def bogus(g: (Nat) -> Bool, n: Nat, x: T(g(n))) -> Holds(match g(n) | true => true || x == 'a' | false => true end) =>
            match g(n)
            | true =>
                match x
                | 'a' => True/qed()
                | _ => True/qed()
                end
            | false => True/qed()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("| true => true || x == 'a' |", "| true => x == 'a' |")])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// What a guard's spelling settled inside an arm of a character dispatch answers is that arm's: the dispatch reads the code `c.0`, an expression, so under the `'a'` arm the operands are units, the match on a proof that `h(p)` is `h(q)` is its one arm and the guard is `k(0)`, which `one` asks for there, and after the dispatch nothing says so. Nothing before the dispatch names `k`, so the guard is first settled inside it. `curios-cert`'s `recheck::equation_tests` hold the certifier to the same term. The control claims nothing past the dispatch.
#[test]
fn a_guard_settled_under_a_character_arm_answers_nothing_after_that_arm() {
    control(r#"
        use /std/{Nat, Bool, Char, Eq}
        use /std/Bool/{True, Holds}

        def F(n: Nat) -> Type => match n | 'a' => {} | _ => Nat end;
        def same(@x: Nat, @y: Nat, e: Eq()(x, y)) -> Bool => match e | refl() => true end;
        def leak(c: Char, h: (F(Char/to_nat(c))) -> Nat, k: (Nat) -> Bool, p: F(Char/to_nat(c)), q: F(Char/to_nat(c)), at: Eq()(h(p), h(q))) -> True =>
            match (match same(at) | true => k(0) | false => k(1) end)
            | true =>
                let split: {} = match c | 'a' => let one: Holds(k(0)) = True/qed(); () | _ => () end;
                let after: True = True/qed();
                True/qed()
            | false => True/qed()
            end;

        /std/print(Nat/to_str(0))
        "#, b"0")
        .refused(&[("let after: True =", "let after: Holds(k(0)) =")])
        .by_elaborator_in("/leak", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What an arm learns of a projection of a `let`-bound scrutinee it learns of the definition's projection too, and only within the arm: under `let p = g(n)`, the arm matching `(3, _)` refines `p.0` and `g(n).0`, and the default arm, where `g(n).0` is anything but `3`, learns neither. The control states the fact in the arm that matched, and in the default only what holds of every `g(n).0`.
#[test]
fn a_projection_refined_through_a_lets_definition_answers_nothing_in_a_sibling_arm() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True, Holds}

        def pair(n: Nat, g: (Nat) -> {Nat, Nat}) -> Nat =>
            let p = g(n);
            match p
            | (3, _) =>
                let _: Holds(g(n).0 == 3) = True/qed();
                0
            | _ =>
                let _: Holds(g(n).0 == 3 || true) = True/qed();
                1
            end;

        /std/print(Nat/to_str(pair(0, (m) => (3, m))))
        "#,
        b"0",
    )
    .refused(&[("Holds(g(n).0 == 3 || true)", "Holds(g(n).0 == 3)")])
    .by_elaborator_in("/pair", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What a scrutinee comes to in an arm that solves one of its variables is what it computes to, and another case an outer arm assumed does not stand for it. `pick(k, x)` is assumed `some(_)` in an arm that makes `k` `0`, where it computes to `none()`: `Eq/refl()` says nothing of the two, and `prove()` reads them off the facts, which contradict. A list is the same.
#[test]
fn a_value_stays_what_it_computes_to_where_an_arm_assumed_another() {
    let program = control(
        r#"
        use /std/{Nat, Option, List, Eq, prove}

        def pick(@A: Type, k: Nat, x: A) -> Option(A) =>
            match k | 0 => Option/none() | _ + 1 => Option/some(x) end;

        def rep(@A: Type, k: Nat, x: A) -> List(A) =>
            match k | 0 => [] | _ + 1 => [x] end;

        def picked(@A: Type, k: Nat, x: A, e: Eq()(k, 0)) -> Eq()(pick(k, x), Option/none()) =>
            match pick(k, x)
            | none() => match e | refl() => Eq/refl() end
            | some(_) => match e | refl() => prove() end
            end;

        def repeated(@A: Type, k: Nat, x: A, e: Eq()(k, 0)) -> Eq()(rep(k, x), []) =>
            match rep(k, x)
            | [] => match e | refl() => Eq/refl() end
            | [_, .._] => match e | refl() => prove() end
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (proved, computed, at) in [
        (
            "| some(_) => match e | refl() => prove() end",
            "| some(_) => match e | refl() => Eq/refl() end",
            "/picked",
        ),
        (
            "| [_, .._] => match e | refl() => prove() end",
            "| [_, .._] => match e | refl() => Eq/refl() end",
            "/repeated",
        ),
    ] {
        program
            .refused(&[(proved, computed)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// What a function reads of a value built in place is what the value holds, in an arm on a call that computes to such a value as above it: `get(some(g(n)))` is `g(n)` under `wrap(g(n))` assumed `some(w)`, and so where the call computes to a structure whose field is the value. The refusals claim another number.
#[test]
fn what_is_read_of_a_value_is_what_it_holds_in_an_arm_as_above_it() {
    let program = control(
        r#"
        use /std/{Nat, Option, Eq}

        struct Held: pub Type { held: Option(Nat), left: Nat }

        def get(o: Option(Nat)) -> Nat => match o | some(x) => x | none() => 0 end;
        def wrap(n: Nat) -> Option(Nat) => Option/some(n);
        def hold(n: Nat) -> Held => Held { held = Option/some(n), left = n };

        def above(g: (Nat) -> Nat, n: Nat) -> Nat =>
            let _: Eq()(get(Option/some(g(n))), g(n)) = Eq/refl();
            1;

        def called(g: (Nat) -> Nat, n: Nat) -> Nat =>
            match wrap(g(n))
            | none() => 0
            | some(w) => let _: Eq()(get(Option/some(g(n))), g(n)) = Eq/refl(); w
            end;

        def field(g: (Nat) -> Nat, n: Nat) -> Nat =>
            match hold(g(n)).held
            | none() => 0
            | some(w) => let _: Eq()(get(Option/some(g(n))), g(n)) = Eq/refl(); w
            end;

        /std/print(Nat/to_str(above((n) => n, 4) + called((n) => n, 4) + field((n) => n, 4)))
        "#,
        b"9",
    );
    for (at, ending) in [
        ("above", "\n            1;"),
        ("called", " w\n            end;\n\n        def field"),
        ("field", " w\n            end;\n\n        /std/print"),
    ] {
        let claim = |other: &str| {
            format!("let _: Eq()(get(Option/some(g(n))), {other}) = Eq/refl();{ending}")
        };
        program
            .refused(&[(&claim("g(n)"), &claim("g(n) + 1"))])
            .by_elaborator_in(&format!("/{at}"), |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
    }
}

// Both checkers read a fact between two matched calls alike. `g(n)` is `u + 1` by one arm and `g(m)` is `v + 1` by another, a proof makes `n` and `m` one, and a match on the first fact, held as a proof, gives `g(m)` for `u + 1`. Were `u + 1` read as `v + 1` by either arm's equation, the certifier would refuse what the elaborator accepts. The refusal claims another number.
#[test]
fn a_fact_between_two_matched_calls_is_read_alike_by_both_checkers() {
    control(
        r#"
        use /std/{Nat, Eq}

        def f(g: (Nat) -> Nat, n: Nat, m: Nat, e: Eq()(n, m)) -> Nat =>
            match g(n)
            | 0 => 0
            | u + 1 =>
                match g(m)
                | 0 => 0
                | v + 1 =>
                    let one: Eq()(g(n), u + 1) = Eq/refl();
                    match e
                    | refl() =>
                        let _: Eq()(g(m), u + 1) = match one | refl() => Eq/refl() end;
                        v
                    end
                end
            end;

        /std/print(Nat/to_str(f((n) => n + 1, 2, 2, Eq/refl())))
        "#,
        b"2",
    )
    .refused(&[("let _: Eq()(g(m), u + 1) =", "let _: Eq()(g(m), u + 2) =")])
    .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
}

// An arm at a literal says what the number is, though an arm around it already read it as a successor: under `k + 1` and then `5`, an `Of(n)` is an `Of(5)`. The refusal takes it for another.
#[test]
fn an_arm_at_a_literal_under_a_successor_gives_a_type_the_literal() {
    control(
        r#"
        use /std/{Nat}

        induct Of: (Nat) -> Type
        | of(n: Nat): (n)
        end

        def five(_: Of(5)) -> Nat => 1;

        def f(n: Nat, at: Of(n)) -> Nat =>
            match n
            | 0 => 0
            | _ + 1 => match n | 5 => five(at) | _ => 0 end
            end;

        /std/print(Nat/to_str(f(5, Of/of(5))))
        "#,
        b"1",
    )
    .refused(&[("match n | 5 => five(at)", "match n | 4 => five(at)")])
    .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
}

// An arm's name for a part of a value is what the value holds by the arm's fact, which a proof reads, and not by computing. Where `k` is `1`, `pick(k, x)` computes to `some(x)` and its arm assumes `some(y)`, so `prove()` has `some(x)` for the claim and `Eq/refl()` does not. The refusals are that, and the claim of another value.
#[test]
fn a_part_an_arm_names_is_the_part_the_value_holds_by_its_fact() {
    let program = control(
        r#"
        use /std/{Nat, Option, Eq, prove}

        def pick(@A: Type, k: Nat, x: A) -> Option(A) =>
            match k | 0 => Option/none() | _ + 1 => Option/some(x) end;

        def picked(@A: Type, k: Nat, x: A, e: Eq()(k, 1)) -> Eq()(pick(k, x), Option/some(x)) =>
            match pick(k, x)
            | none() => match e | refl() => prove() end
            | some(_) => match e | refl() => prove() end
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    program
        .refused(&[(
            "| some(_) => match e | refl() => prove() end",
            "| some(_) => match e | refl() => Eq/refl() end",
        )])
        .by_elaborator_in("/picked", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    program
        .refused(&[(
            "-> Eq()(pick(k, x), Option/some(x)) =>",
            "-> Eq()(pick(k, x), Option/none()) =>",
        )])
        .by_elaborator_in("/picked", |error| {
            matches!(error, Error::UndischargedBound { .. })
        });
}

// Two calls that compute to each other's cases are each what they compute to, in an arm a value reaches. Where `k` is `0`, `f` is `box(@plus(n, m))` and its arm assumes `box(@n + m)`, its index; `g` is the other way round. The two are one value, spelled apart, and neither equation answers it, since each case names `n` and `m`. The refusal claims an index neither has.
#[test]
fn two_calls_that_compute_to_each_others_cases_are_each_what_they_compute_to() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Box: (Nat) -> Type
        | box(@k: Nat): (k)
        end

        def plus(x: Nat, y: Nat) -> Nat => x + y;
        def size(@k: Nat, b: Box(k)) -> Nat => match b | box(@j) => j end;

        def f(n: Nat, m: Nat, k: Nat) -> Box(n + m) =>
            match k | 0 => Box/box(@plus(n, m)) | _ + 1 => Box/box(@n + m) end;

        def g(n: Nat, m: Nat, k: Nat) -> Box(plus(n, m)) =>
            match k | 0 => Box/box(@n + m) | _ + 1 => Box/box(@plus(n, m)) end;

        def traded(n: Nat, m: Nat, k: Nat, e: Eq()(k, 0)) -> Eq()(size(f(n, m, 0)), n + m) =>
            match f(n, m, k)
            | box() =>
                match g(n, m, k)
                | box() => match e | refl() => Eq/refl() end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "-> Eq()(size(f(n, m, 0)), n + m) =>",
        "-> Eq()(size(f(n, m, 0)), n) =>",
    )])
    .by_elaborator_in("/traded", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// What an arm says of a call is found without working out the guards around the arm, whichever stands within the other: `g(n)` is `some(w)`, which is no `true`, no `5`, no `none()` and no `[]`, so no guard at one of these is asked whether it is that value. The guard here takes a hundred million steps, on a budget a small part of that. The refusal claims the other answer.
#[test]
fn a_guard_at_a_case_a_value_could_not_be_is_not_worked_out_for_it() {
    let program = |arms: [&str; 2], claim: &str| {
        let body = arms
            .iter()
            .rev()
            .fold(format!("let _: {claim} = Eq/refl(); 1"), |body, arm| {
                arm.replace("INSIDE", &body)
            });
        fill!(
            r#"
            use /std/{Nat, Bool, Option, List, Eq}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def after(n: Nat, o: Option(Nat)) -> Option(Nat) => match slow(n) | 0 => o | _ + 1 => Option/none() end;
            def past(n: Nat, l: List(Nat)) -> List(Nat) => match slow(n) | 0 => l | _ + 1 => [] end;
            def same(@A: Type, x: A) -> A => x;
            def has(o: Option(Nat)) -> Bool => match o | some(_) => true | none() => false end;
            def f(g: (Nat) -> Option(Nat), n: Nat, o: Option(Nat), l: List(Nat)) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };
    let slow = "100000000";

    for (known, claim, claimed) in [
        (
            "match g(n) | none() => 0 | some(w) => INSIDE end",
            "Eq()(has(g(n)), true)",
            "Eq()(has(g(n)), false)",
        ),
        (
            "match same(g(n)) | none() => 0 | some(w) => INSIDE end",
            "Eq()(has(g(n)), true)",
            "Eq()(has(g(n)), false)",
        ),
    ] {
        for guard in [
            "match slow(SLOW) + n < 10 | false => 0 | true => INSIDE end",
            "match slow(SLOW) + n | 5 => INSIDE | _ => 0 end",
            "match after(SLOW, o) | some(_) => 0 | none() => INSIDE end",
            "match past(SLOW, l) | [_, .._] => 0 | [] => INSIDE end",
        ] {
            let guard = guard.replace("SLOW", slow);
            for arms in [[known, &guard], [&guard, known]] {
                assert_eq!(
                    typecheck_within(200_000, &program(arms, claim)),
                    Ok(()),
                    "{arms:?}"
                );
                let refusal = typecheck_within(200_000, &program(arms, claimed))
                    .expect_err("the claim does not hold");
                assert!(refusal.contains("type mismatch"), "{arms:?}: {refusal}");
            }
        }
    }
}

// Facts that lead round leave a claim beside them as it is: one made of a term outside the circle, which is what another of the circle comes to and is proved from the facts, and one whose circle runs through what a function reads. The refusals claim another number.
#[test]
fn facts_that_lead_round_are_each_answered_once() {
    control(
        r#"
        use /std/{Nat, Eq}

        def pair(n: Nat) -> {Nat, Nat} => (n, 0);
        def strict(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k + 1 end;
        def down(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
        def same(n: Nat) -> Nat => n;

        def beside(
            x: (Nat) -> Nat, g: (Nat) -> Nat, h: (Nat) -> Nat, n: Nat,
            p: {Nat, Nat}, q: {Nat, Nat}, r: {Nat, Nat},
            a: Eq()(p.0, g(n)), b: Eq()(q.0, h(n)), c: Eq()(r.0, g(n)),
            d: Eq()(p, pair(x(n))), e: Eq()(q, pair(g(n))), i: Eq()(r, pair(h(n)))
        ) -> Nat =>
            match a | refl() => match b | refl() => match c | refl() =>
            match d | refl() => match e | refl() => match i | refl() =>
                let _: Eq()(x(n), h(n)) = /std/prove(); 0
            end end end end end end;

        def within(
            g: (Nat) -> Nat, h: (Nat) -> Nat, n: Nat, p: {Nat, Nat}, q: {Nat, Nat},
            a: Eq()(p.0, h(n)), b: Eq()(q.0, strict(g(n))),
            c: Eq()(p, pair(g(n))), d: Eq()(q, pair(h(n)))
        ) -> Nat =>
            match a | refl() => match b | refl() => match c | refl() => match d | refl() =>
                let _: Eq()(down(g(n)), down(same(g(n)))) = Eq/refl(); 0
            end end end end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let _: Eq()(x(n), h(n)) =", "let _: Eq()(x(n), h(n) + 1) =")])
    .by_elaborator_in("/beside", |error| {
        matches!(error, Error::UndischargedBound { .. })
    });
}

// A match whose arms take nothing apart and name nothing reads its scrutinee all the same, checked as the one a name would be bound to is: dropped unread, a name nothing declares, an argument of another type, a field private to its module and a goal would each stand in a program both checkers accept. Beneath a guard the `_` is as bare, so the same scrutinee is checked there too.
#[test]
fn a_scrutinee_no_arm_names_is_checked() {
    let bare = control(
        r#"
        use /std/{Nat, Map}
        def bogus(n : Nat, m : Map(Nat, Nat)) -> Nat =>
            match Map/length(m)
            | _ => n
            end;
        /std/print(Nat/to_str(bogus(3, Map/empty())))
        "#,
        b"3",
    );
    bare.refused(&[("Map/length(m)", "Map/length(n)")])
        .by_elaborator_in("/bogus", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    bare.refused(&[("Map/length(m)", "m.root")])
        .by_elaborator_in("/bogus", |error| {
            matches!(error, Error::PrivateField { .. })
        });
    bare.refused(&[("Map/length(m)", "?")])
        .by_elaborator_in("entry", |error| matches!(error, Error::Goals(_)));
    bare.refused(&[("Map/length(m)", "Map/length(nowhere)")])
        .by_elaborator_in("/bogus", |error| {
            matches!(error, Error::UnboundVariable { .. })
        });

    control(
        r#"
        use /std/{Nat, Map}
        def bogus(n : Nat, m : Map(Nat, Nat)) -> Nat =>
            match Map/length(m)
            | _, 5 < n => 5
            | _ => n
            end;
        /std/print(Nat/to_str(bogus(3, Map/empty())))
        "#,
        b"3",
    )
    .refused(&[("Map/length(m)", "Map/length(n)")])
    .by_elaborator_in("/bogus", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}
