//! A descent through what stands between a call and its argument: a function a parameter binds, a callback and where its callee applies it, a lambda's binder, a let, an expression an arm scrutinizes, a convoy, the library's recursion on a bound, and a member named only in its goal; and what a recursion the argument calls, which is not run, and one a guard calls, which is, say of a size.

use {
    crate::{test_support::*, tests::rules::test_support::*},
    curios_common::fill,
    curios_core::Totality,
};

// The control: the same call through a function no argument holds. `again` is a parameter, so `again(n)` is at most `again` and nothing relates it to `n`, and the group does not descend. A rule that read what a function answers as below what it is handed would accept this, a proof that never reaches its base. Its own control descends on the predecessor where the loop calls `again(n)`.
#[test]
fn a_call_through_a_parameter_bound_function_does_not_descend() {
    control(
        r#"
        use /std/{Nat}

        def loop(P : Prop, n : Nat, again : (m : Nat) -> Nat, base : P) -> P =>
            match n
            | 0 => base
            | k + 1 => loop(P, k, again, base)
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/loop",
        &[("loop(P, k, again, base)", "loop(P, again(n), again, base)")],
    );
}

// The library's recursion along `<` needs no accessibility: `/std/Nat/descend` recurses on a bound its measure fits under, so a proposition recursing along `<` is written once against the library and is total by the successor's descent. The proof is consumed in `List/get`'s erased bound, so nothing about it runs.
#[test]
fn the_library_recursion_on_a_bound_serves_a_proof() {
    let source = r#"
        use /std/{Nat, Str, Char, List, prove}
        use /std/Bool/{Holds}
        def two_more(n: Nat) -> Holds(n < n + 2) =>
            Nat/descend((k: Nat) => k, (k) => Holds(k < k + 2), (k, _) => prove(), n);
        /std/print(Str/of_char(List/get(@Char, ['a', 'b', 'c'], 1, @two_more(1))))
        "#;
    assert_eq!(run(source), b"b");
}

// The same recursion at a family that is a type depending on its argument: `pick(n)` has type `Shape(n)`, the unit type at zero and `Nat` above it. Written in a type, `pick(5)` is reduced by the checkers, through `Nat/descend` and the recursion it calls, on the bound to `4` with no proof read; the running program computes the same value with the bound's proofs erased.
#[test]
fn the_library_recursion_on_a_bound_computes_at_a_dependent_family() {
    let source = r#"
        use /std/{Nat, Eq}
        def Shape(n: Nat) -> Type => match n | 0 => {} | _ + 1 => Nat end;
        def pick(n: Nat) -> Shape(n) =>
            Nat/descend((k: Nat) => k, Shape, (k, _) => match k | 0 => () | kp + 1 => kp end, n);
        def _computed: Eq()(pick(5), 4) = Eq/refl();
        /std/print(Nat/to_str(pick(5)))
        "#;
    assert_eq!(run(source), b"4");
}

// A convoy written by hand around the recursive call: the arm generalizes the witness it descends on and applies the lambda back to it. The analysis grades the redex as its contractum, so `rest` is still read as the payload of `d` and the proof descends.
#[test]
fn a_hand_written_convoy_keeps_its_descent_visible() {
    let source = r#"
        use /std/{Nat, Byte, Bytes, Eq, Str}
        use /std/Str/utf8/{Scan, step}

        induct Utf8: (Scan, Bytes) -> Prop
        | stop(): (Scan/lead(), 0x[])
        | more(c: Byte, st: Scan, t: Bytes, rest: Utf8(step(c, st), t)): (st, 0x[c, ..t])
        end

        def dv(s: Scan, @b: Bytes, d: Utf8(s, b)) -> Eq()(0, 0) =>
            match d
            | stop() => Eq/refl()
            | more(c, st, t, rest) => ((r: Utf8(step(c, st), t)) => dv(step(c, st), r))(rest)
            end;

        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// The same descent through a `let` alias of the payload, which is a redex by another spelling.
#[test]
fn a_let_alias_keeps_its_descent_visible() {
    let source = r#"
        use /std/{Nat, Byte, Bytes, Eq, Str}
        use /std/Str/utf8/{Scan, step}

        induct Utf8: (Scan, Bytes) -> Prop
        | stop(): (Scan/lead(), 0x[])
        | more(c: Byte, st: Scan, t: Bytes, rest: Utf8(step(c, st), t)): (st, 0x[c, ..t])
        end

        def dv(s: Scan, @b: Bytes, d: Utf8(s, b)) -> Eq()(0, 0) =>
            match d
            | stop() => Eq/refl()
            | more(c, st, t, rest) => let r = rest; dv(step(c, st), r)
            end;

        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// A program a synthesized convoy would refuse: the goal's implicit is still a metavariable when the inner match is elaborated, its spine names every local, and a convoy generalizing the hypothesis `d` would hand the walk a lambda-bound copy it cannot read as below the parameter. At the ambient result there is no convoy: `rest` is the payload of `d`, and the proof descends.
#[test]
fn a_proof_over_a_dependent_hypothesis_descends() {
    let source = r#"
        use /std/{Nat, Byte, Bytes, Eq, Str}
        use /std/Str/utf8/{Scan, step}

        induct Utf8: (Scan, Bytes) -> Prop
        | stop(): (Scan/lead(), 0x[])
        | more(c: Byte, st: Scan, t: Bytes, rest: Utf8(step(c, st), t)): (st, 0x[c, ..t])
        end

        def dv(s : Scan, @b : Bytes, d : Utf8(s, b)) -> Eq()(0, 0) =>
            match s
            | lead() => match d | stop() => Eq/refl() | more(c, _, t, rest) => dv(step(c, Scan/lead()), rest) end
            | cont(_, _, _) => match d | more(c, _, _, rest) => dv(step(c, s), rest) end
            | bad() => match d | more(c, _, _, rest) => dv(step(c, Scan/bad()), rest) end
            end;

        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// A member named only in its own goal is a call, at an argument nothing is below. `curios_cert`'s `recheck::recursion_tests` puts the module to the certifier under this name. The control's goal names no member.
#[test]
fn a_member_named_only_in_its_own_goal_is_a_call_its_group_must_descend_on() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        pub def Const(_: True) -> Prop => True;

        pub def g(n: Nat) -> True =>
            let held: Const(True/qed()) =
                match n
                | 0 => True/qed()
                | _ + 1 => True/qed()
                end;
            held;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/g",
        &[("let held: Const(True/qed())", "let held: Const(g(n))")],
    );
}

// A lambda applied on the spot to the caller's own argument, whose binder an arm splits and whose call hands the binder back: `again(x)` is `again(n)`. `curios_cert`'s `recheck::recursion_tests` puts the module to the certifier under this name. The control's arm hands on the predecessor.
#[test]
fn a_call_handing_back_a_lambdas_binder_does_not_descend() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        pub def again(n: Nat) -> True =>
            ((x: Nat) =>
                match x
                | 0 => True/qed()
                | k + 1 => again(k)
                end)(n);

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/again", &[("| k + 1 => again(k)", "| _ + 1 => again(x)")]);
}

// A recursion through a callback a list function applies descends where the function's record files how it applies it: `List/any` applies `pred` to an element below `l`, and `children` is below `t`, so `has_zero(c)` is below `t`, and a type may reach it. The loop hands the callback the tree rebuilt around the same children, which loops wherever there is a child.
#[test]
fn a_call_in_a_callback_descends_where_its_callee_applies_it_below() {
    control(
        r#"
        use /std/{Nat, List, Bool}
        induct Rose : Type
        | node(label : Nat, children : List(Rose))
        end
        def has_zero(t : Rose) -> Bool =>
            match t
            | node(label, children) => label == 0 || List/any(children, (c) => has_zero(c))
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/has_zero",
        &[(
            "(c) => has_zero(c)",
            "(c) => has_zero(Rose/node(label, children))",
        )],
    );
}

// A parameter handed to a definition that applies it as its summary states is applied where that definition applies it, through the call: `any_kept` hands its `pred` to `List/any` over the tail of its list, so its own summary applies `pred` below `l`, and a recursion through a callback handed to `any_kept` descends. The loop has `any_kept` hand `List/any` a list holding a tree built around `l`, where `pred` is applied at something not below.
#[test]
fn a_callback_its_callee_hands_on_is_graded_where_the_callee_applies_it() {
    control(
        r#"
        use /std/{Nat, List, Bool}
        induct Rose : Type
        | node(label : Nat, children : List(Rose))
        end
        def any_kept(l : List(Rose), pred : (Rose) -> Bool) -> Bool =>
            match l
            | [] => false
            | [h, ..t] => pred(h) || List/any(t, pred)
            end;
        def has_zero(t : Rose) -> Bool =>
            match t
            | node(label, children) => label == 0 || any_kept(children, (c) => has_zero(c))
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/has_zero",
        &[("List/any(t, pred)", "List/any([Rose/node(0, l)], pred)")],
    );
}

// A parameter handed on at its own place to a member that takes no parameter there goes to what the member answers, which applies it where no summary of the member's parameters looks: `wrap(n)(f)` hands `f` to the function `wrap` answers, which applies it to `0`, so `hide` publishes nothing for `f`, and a recursion through a callback handed to `hide` is graded as fresh. Read as `wrap`'s parameter, `f` would be summarized by `hide`'s `f(k)` alone, below `n`, and `spin(0)`, which is `spin(0)` again, would be total. The control hands `wrap` a lambda of its own, so `hide` applies `f` below `n` and nowhere else, and `spin` descends.
#[test]
fn a_callback_handed_past_a_members_parameters_is_graded_as_unrelated() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        def hide(n: Nat, f: (Nat) -> True) -> True =>
            match n
            | 0 => wrap(n)((_) => True/qed())
            | k + 1 => f(k)
            end;
        def wrap(m: Nat) -> ((Nat) -> True) -> True =>
            match m
            | 0 => (g) => g(0)
            | k + 1 => (g) => hide(k, g)
            end;

        def spin(n: Nat) -> True => hide(n, (c) => spin(c));

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/spin", &[("wrap(n)((_) => True/qed())", "wrap(n)(f)")]);
}

// Each checker grades a recursion through a `/std` function's callback by its own record of how the function applies it, filed by its own walk over `/std`: `List/find` applies `pred` below `l` in a plain arm, `List/take_while` in a guard of a guarded match, and `List/traverse` under a monad's bind. Each loop hands its callback the tree rebuilt around the same children; a summary one checker's record files and the other's does not shows here as a recursion one checker alone grades as descending.
#[test]
fn a_recursion_through_a_std_callback_is_graded_alike_by_both_checkers() {
    let program = control(
        r#"
        use /std/{Nat, List, Bool, Option}

        induct Rose : Type
        | node(label : Nat, children : List(Rose))
        end

        def via_find(t : Rose) -> Bool =>
            match t
            | node(label, children) =>
                label == 0 || match List/find(children, (c) => via_find(c)) | some(_) => true | none() => false end
            end;

        def via_take_while(t : Rose) -> Nat =>
            match t
            | node(label, children) => label + List/length(List/take_while(children, (c) => via_take_while(c) == 0))
            end;

        def via_traverse(t : Rose) -> Option(Nat) =>
            match t
            | node(label, children) =>
                match List/traverse(children, (c) => via_traverse(c))
                | some(ns) => Option/some(label + List/length(ns))
                | none() => Option/none()
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (at, from, to) in [
        (
            "/via_find",
            "(c) => via_find(c)",
            "(c) => via_find(Rose/node(label, children))",
        ),
        (
            "/via_take_while",
            "(c) => via_take_while(c)",
            "(c) => via_take_while(Rose/node(label, children))",
        ),
        (
            "/via_traverse",
            "(c) => via_traverse(c)",
            "(c) => via_traverse(Rose/node(label, children))",
        ),
    ] {
        program.loops(at, &[(from, to)]);
    }
}

// Zero ruled out of a lambda's binder applied on the spot to the parameter is ruled out of the parameter, so a subtraction past it descends, as it does written over the parameter itself: in a dispatch's default, which enumerating `0` rules zero out of, and in a guard's `false` arm alike. The loops subtract where nothing rules zero out, `chained(0)` and `guarded(0)` being themselves again.
#[test]
fn zero_ruled_out_of_an_applied_lambdas_binder_is_ruled_out_of_what_it_stands_for() {
    let program = control(
        r#"
        use /std/{Nat, Bool}

        def chained(n : Nat) -> Bool =>
            ((x : Nat) => match x | 0 => false | 5 => true | _ => chained(x - 1) end)(n);

        def guarded(n : Nat) -> Bool =>
            ((x : Nat) => match x == 0 | true => false | false => guarded(x - 1) end)(n);

        /std/print("ok")
        "#,
        b"ok",
    );
    for (edit, at) in [
        (
            ("| 0 => false | 5", "| 0 => chained(x - 1) | 5"),
            "/chained",
        ),
        (
            ("| true => false |", "| true => guarded(x - 1) |"),
            "/guarded",
        ),
    ] {
        program.loops(at, &[edit]);
    }
}

// A `let` bound before an arm over a variable the arm's index inversion solves is graded as that variable, as written, since the size order reads nothing an inversion concluded: `hop(u)` is `hop(t)`, as `inlined`'s `step(t)` is, and the cycle through it descends on `j`. The loop hands `hop` the successor, which `j` is no longer below.
#[test]
fn a_let_over_a_variable_an_inversion_solves_is_graded_as_the_variable() {
    control(
        r#"
        use /std/{Nat, Bool}

        induct Q : (Nat) -> Type
        | c(k : Nat) : (k)
        end

        def inlined(t : Nat, q : Q(t)) -> Bool =>
            match q
            | c(k) => step(t)
            end;
        def step(m : Nat) -> Bool =>
            match m
            | 0 => false
            | j + 1 => inlined(j, Q/c(j))
            end;

        def bound(t : Nat, q : Q(t)) -> Bool =>
            let u = t;
            match q
            | c(k) => hop(u)
            end;
        def hop(m : Nat) -> Bool =>
            match m
            | 0 => false
            | j + 1 => bound(j, Q/c(j))
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/bound", &[("| c(k) => hop(u)", "| c(k) => hop(u + 1)")])
    .loops(
        "/inlined",
        &[("| c(k) => step(t)", "| c(k) => step(t + 1)")],
    );
}

// An arm's binders stand below the value of an expression it scrutinizes, read where the match stands, before the arm assumes its case: a redex of the identity, a call of an identity declared at the top level or bound by a `let`, and one over a family of the program's own each reduce to the parameter, so the predecessor or payload the arm opens is below it. `curios_cert`'s `recheck::recursion_tests` puts the redex to the certifier under this name. Each loop hands the parameter itself back.
#[test]
fn a_call_below_what_an_expression_scrutinee_reduces_to_descends() {
    let program = control(
        r#"
        use /std/{Nat, Bool}

        induct U: Type
        | z()
        | s(p: U)
        end

        def same(n : Nat) -> Nat => n;

        def same_u(u : U) -> U => u;

        def redex(n : Nat) -> Bool => match ((x : Nat) => x)(n) | 0 => false | k + 1 => redex(k) end;

        def through(n : Nat) -> Bool => match same(n) | 0 => false | k + 1 => through(k) end;

        def bound(n : Nat) -> Bool =>
            let here = (x : Nat) => x;
            match here(n) | 0 => false | k + 1 => bound(k) end;

        def nominal(u : U) -> Bool => match same_u(u) | z() => false | s(p) => nominal(p) end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (edit, at) in [
        (("redex(k)", "redex(n)"), "/redex"),
        (("through(k)", "through(n)"), "/through"),
        (("bound(k)", "bound(n)"), "/bound"),
        (("nominal(p)", "nominal(u)"), "/nominal"),
    ] {
        program.loops(at, &[edit]);
    }
}

// A case nothing decides stands for each of its arms' answers, so what is taken out of it is below a parameter only where every answer is: with `b` unknown, `s` comes out of `x` or out of `k`, and `x` goes round unchanged. `steps(1, true, x)` at an `x` of 2 is then `(steps(1, true, 2)) -> Empty`, its own negation, at every step taking the arm that is below nothing. The control takes `k` alone apart.
#[test]
fn a_part_of_a_case_nothing_decides_is_below_no_more_than_every_arm_is() {
    control(
        r#"
        use /std/{Nat, Bool}

        induct Empty: Type end

        def steps(n: Nat, b: Bool, x: Nat) -> Type =>
            match n
            | 0 => Nat
            | k + 1 => match k | 0 => Nat | s + 1 => (steps(s, b, x)) -> Empty end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/steps",
        &[(
            "match k |",
            "match (match b | true => x | false => k end) |",
        )],
    );
}

// A parameter is measured by what its type comes to, through the definition that computes it: at a count of zero `r` is a `W`, and the recursion goes down it. The edit hands `r` itself on.
#[test]
fn a_parameter_whose_type_a_definition_computes_is_measured_by_what_it_comes_to() {
    control(
        r#"
        use /std/{Nat}
        induct W: Type | leaf() | node(f: W) end
        def it(n: Nat) -> Type => match n | 0 => W | _ + 1 => {W, W} end;

        def go(n: Nat, r: it(n)) -> Nat =>
            match n
            | 0 => match r | leaf() => 0 | node(f) => go(0, f) + 1 end
            | _ + 1 => 0
            end;

        /std/print(Nat/to_str(go(0, W/node(W/leaf()))))
        "#,
        b"1",
    )
    .loops("/go", &[("go(0, f)", "go(0, r)")]);
}

// The same where the type is computed over a value the body matches, at a count that no case solves: in the arm `v` is `zero()`, so `x` is a `W`, and the recursion goes down it. What the arm knows of `v` and what the type comes to are both needed.
#[test]
fn a_parameter_whose_type_is_computed_over_a_matched_value_is_measured_in_its_arm() {
    control(
        r#"
        use /std/{Nat}
        induct W: Type | leaf() | node(f: W) end
        induct Ix: (Nat) -> Type | zero(): (0) | succ(k: Nat): (k + 1) end
        def at(i: Nat, v: Ix(i)) -> Type => match v | zero() => W | succ(_) => Nat end;

        def go(j: Nat, v: Ix(j + j), x: at(j + j, v)) -> Nat =>
            match v
            | zero() => match x | leaf() => 0 | node(f) => go(0, Ix/zero(), f) + 1 end
            | succ(_) => 0
            end;

        /std/print(Nat/to_str(go(0, Ix/zero(), W/node(W/leaf()))))
        "#,
        b"1",
    )
    .loops("/go", &[("go(0, Ix/zero(), f)", "go(0, Ix/zero(), x)")]);
}

// A datum keeps its size at whatever type it is handed: `x : A` is a `D` where `A` is, and `f`, below it, is handed on at `(False) -> D`, so the recursion ends and concludes that no equation makes the two one. A datum is no part of itself, so that proves nothing false. At a proposition it would refute propositional extensionality, and `x`, whose type names none, has no size.
#[test]
fn a_datum_keeps_its_size_at_the_type_it_is_handed_at_and_a_proof_has_none() {
    for (sort, expected) in [("Type", Totality::Total), ("Prop", Totality::Unfounded)] {
        let source = fill!(
            r#"
            use /std/{Eq}
            use /std/Bool/{False}
            induct D: ${sort} | mk(f: (False) -> D) end
            def con(A: ${sort}, x: A, e: Eq()(A, D), u: Eq()((False) -> D, D), none: False) -> False =>
                match e | refl() => match x | mk(f) => con((False) -> D, f, u, u, none) end end;
            /std/print("ok")
            "#,
            sort
        );
        assert_eq!(recorded(&source, "/con"), [expected; 2], "{sort}");
    }
}

// The same where a definition computes the type and a case nothing decides leaves it waiting: `At(b, A, D)` is measured by the sort that case states, so `x` is a datum at `Type` and has no size at `Prop`, whether the definition writes the sort or leaves it to its caller. Given a size at `Prop`, `con` would end, and refute that `(False) -> D` and `D` are one, which a program that takes two equivalent propositions as equal has a proof of.
#[test]
fn a_type_left_waiting_in_a_definition_is_measured_by_the_sort_its_case_states() {
    for (sort, expected) in [("Type", Totality::Total), ("Prop", Totality::Unfounded)] {
        for stated in [sort, "Sort"] {
            let source = fill!(
                r#"
                use /std/{Bool, Eq}
                use /std/Bool/{False}
                induct D: ${sort} | mk(f: (False) -> D) end
                def At(b: Bool, A: ${stated}, B: ${stated}) -> ${stated} => match b | true => A | false => B end;
                def con(b: Bool, A: ${sort}, x: At(b, A, D), e: Eq()(A, D), u: Eq()((False) -> D, D), none: False) -> False =>
                    match b
                    | true => match e | refl() => match x | mk(f) => con(true, (False) -> D, f, u, u, none) end end
                    | false => match x | mk(f) => con(true, (False) -> D, f, u, u, none) end
                    end;
                /std/print("ok")
                "#,
                sort,
                stated,
            );

            assert_eq!(recorded(&source, "/con"), [expected; 2], "{sort}, {stated}");
        }
    }

    control(
        r#"
        use /std/{Bool, Eq}
        use /std/Bool/{False}
        induct D: Type | mk(f: (False) -> D) end
        def At(b: Bool, A: Sort, B: Sort) -> Sort => match b | true => A | false => B end;
        def con(b: Bool, A: Type, x: At(b, A, D), e: Eq()(A, D), u: Eq()((False) -> D, D)) -> False =>
            match b
            | true => match e | refl() => match x | mk(f) => con(true, (False) -> D, f, u, u) end end
            | false => match x | mk(f) => con(true, (False) -> D, f, u, u) end
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("induct D: Type", "induct D: Prop"), ("A: Type", "A: Prop")])
    .for_no_value("/con");
}

// What a loop hands on is not run to learn its size, so a count the program writes costs the reading nothing. A ball that falls ten steps a turn and one that falls a thousand cost each checker the same, whether its state goes on whole, a part of it is set beside the rest or the steps are taken through a definition and a parameter that stand for the recursion, and so does a list a recursion of the library makes ten long or a thousand. Run, the state is worked out a step at a time, on a ball nothing is known of, and a longer count spends the budget.
#[test]
fn a_written_count_costs_the_reading_of_a_size_nothing() {
    let falling = |goes_on: String| {
        fill!(
            r#"
            use /std/{Nat, Int, Io, print}

            struct Ball: Type { height: Int, speed: Int }

            def fall(b: Ball) -> Ball =>
                match b.height + b.speed < +0
                | true => Ball { height = +0, speed = +0 - b.speed * +9 / +10 }
                | false => Ball { height = b.height + b.speed, speed = b.speed - +1 }
                end;

            def after(steps: Nat, b: Ball) -> Ball =>
                match steps | 0 => b | k + 1 => after(k, fall(b)) end;

            def also: (Nat, Ball) -> Ball = after;

            def through(step: (Nat, Ball) -> Ball, steps: Nat, b: Ball) -> Ball => step(steps, b);

            def play(b: Ball) -> Io({}) =>
                let () = print(Int/to_str(b.height))!;
                play(${goes_on});

            play(Ball { height = +1000, speed = +0 })
            "#,
            goes_on
        )
    };
    let whole = |count: usize| falling(format!("after({count}, b)"));
    let in_parts = |count: usize| falling(format!("Ball {{ ..after({count}, b), speed = +0 }}"));
    let by_another_name = |count: usize| falling(format!("through(also, {count}, b)"));
    let made_by_the_library = |count: usize| {
        fill!(
            r#"
            use /std/{Nat, List, Option, Io, print}

            def next(cells: List(Nat), i: Nat) -> Nat =>
                match List/try_get(cells, i) | some(cell) => cell + 1 | none() => 0 end;

            def live(cells: List(Nat)) -> Io({}) =>
                let () = print("x")!;
                live(List/map(List/range(0, ${count}), (i) => next(cells, i)));

            live([])
            "#,
            count
        )
    };

    let programs: [(&str, &dyn Fn(usize) -> String); 4] = [
        ("whole", &whole),
        ("in parts", &in_parts),
        ("by another name", &by_another_name),
        ("made by the library", &made_by_the_library),
    ];
    for (handed, program) in programs {
        let (elaborator, certifier) = declaration_cost(&program(10));
        let (elaborator_longer, certifier_longer) = declaration_cost(&program(1_000));

        assert_eq!(elaborator.units(), elaborator_longer.units(), "{handed}");
        assert_eq!(certifier.units(), certifier_longer.units(), "{handed}");
    }
}

// A recursion that goes on at what another leaves of a parameter is not shown to end, since the other is not run: `down` takes one off `n` at each step of the count it is handed. It still runs. The control writes the decrease.
#[test]
fn a_recursion_an_argument_calls_is_not_run_to_learn_its_size() {
    control(
        r#"
        use /std/{Nat}

        def down(n: Nat, k: Nat) -> Nat => match k | 0 => n | j + 1 => down(n - 1, j) end;

        def g(n: Nat) -> Nat => match n | 0 => 7 | _ => g(n - 2) end;

        /std/print(Nat/to_str(g(5)))
        "#,
        b"7",
    )
    .loops("/g", &[("g(n - 2)", "g(down(n, 2))")])
    .edited(&[("g(n - 2)", "g(down(n, 2))")], b"7");
}

// A recursion a guard calls is run, zero put for what is taken from: `even(0)` answers `true`, so in the arm where `even(n)` is `false` the decrease `n - 1` is one from a number that is not zero. The loop goes on in the other arm, which zero takes.
#[test]
fn a_recursion_a_guard_calls_is_run_to_rule_zero_out() {
    control(
        r#"
        use /std/{Nat, Bool}

        def even(n: Nat) -> Bool => match n | 0 => true | k + 1 => Bool/not(even(k)) end;

        def h(n: Nat) -> Nat => match even(n) | true => 0 | false => h(n - 1) end;

        /std/print(Nat/to_str(h(3)))
        "#,
        b"0",
    )
    .loops(
        "/h",
        &[(
            "| true => 0 | false => h(n - 1)",
            "| true => h(n - 1) | false => 0",
        )],
    );
}

/// A program over a state of sixteen fields and a step of it taken sixty-four times by `far`, past which each field holds them all: `recursion` is declared over the state, and `begun`, which may name `start`, is the final term.
fn over_sixteen_fields(recursion: &str, begun: &str) -> String {
    const FIELDS: usize = 16;
    let listed =
        |written: &dyn Fn(usize) -> String| (0..FIELDS).map(written).collect::<Vec<_>>().join(", ");

    fill!(
        r#"
        use /std/{Nat, Io, print}

        struct S: Type { ${fields} }

        def step(s: S) -> S => S { ${stepped} };
        def four(s: S) -> S => step(step(step(step(s))));
        def sixteen(s: S) -> S => four(four(four(four(s))));
        def far(s: S) -> S => sixteen(sixteen(sixteen(sixteen(s))));

        def start: S = S { ${started} };

        ${recursion}

        ${begun}
        "#,
        fields = listed(&|at| format!("f{at}: Nat")),
        stepped = listed(&|at| {
            let next = (at + 1) % FIELDS;
            format!("f{at} = (s.f{at} + s.f{next}) % 1000003")
        }),
        started = listed(&|at| format!("f{at} = {at}")),
        recursion,
        begun
    )
}

// A state of many fields is worked out once where a recursion goes on at the whole of it, the sizes of one call being read over what was reduced for the others. The whole state holds what one field of it far enough on does, so it costs about as much; worked out once a field, it would cost several times that.
#[test]
fn a_state_is_worked_out_once_for_all_its_fields() {
    let whole = declaration_cost(&over_sixteen_fields(
        "def turning(s: S) -> Io({}) => let () = print(\"x\")!; turning(far(s));",
        "turning(start)",
    ));
    let one = declaration_cost(&over_sixteen_fields(
        "def turning(s: S, _x: Nat) -> Io({}) => let () = print(\"x\")!; turning(s, far(s).f0);",
        "turning(start, 0)",
    ));

    for (whole, one) in [(whole.0, one.0), (whole.1, one.1)] {
        assert!(
            whole.units() < 2 * one.units(),
            "the whole state costs {}, and one field of it {}",
            whole.units(),
            one.units()
        );
    }
}

// A state every arm of a loop hands on is worked out once, the calls of one walk being read over what was reduced for the ones before them, as an interpreter's are, which steps its state and then goes on at it by whatever comes next. The control hands on the state it was given, so what the two differ by is the working out, and it does not grow with the arms.
#[test]
fn a_state_every_arm_hands_on_is_worked_out_once() {
    let costs = |arms: usize, handed: &str| {
        let arms = (0..arms)
            .map(|at| format!("| {at} => turning({handed}, {at})"))
            .collect::<Vec<_>>()
            .join(" ");
        let (elaborator, certifier) = declaration_cost(&over_sixteen_fields(
            &format!(
                "def turning(s: S, op: Nat) -> Nat => let next = far(s); match op {arms} | _ => next.f0 end;"
            ),
            "print(Nat/to_str(turning(start, 99)))",
        ));

        [elaborator.units(), certifier.units()]
    };
    let worked_out = |arms: usize| {
        let (next, given) = (costs(arms, "next"), costs(arms, "s"));

        [0, 1].map(|checker| next[checker].saturating_sub(given[checker]))
    };

    for (one, many) in worked_out(1).into_iter().zip(worked_out(32)) {
        assert!(
            0 < one && many < 2 * one,
            "one arm works its state out for {one}, and thirty-two for {many}"
        );
    }
}

// An argument that names no parameter is read as any closed term is computed, at no native level an element of a list it is computed over: a level each, three to a step here, would spend the budget on the depth alone.
#[test]
fn a_closed_argument_over_a_long_list_is_read_within_the_budget() {
    let source = fill!(
        r#"
        use /std/{Nat, List}

        def go(k: Nat, seen: Nat) -> Nat =>
            match k
            | 0 => seen
            | j + 1 => go(j, List/fold([${items}], 0, (item, held) => (held * 31 + item) % 1000003))
            end;

        /std/print(Nat/to_str(go(0, 0)))
        "#,
        items = vec!["7"; 20_000].join(", ")
    );

    typecheck(&source).unwrap_or_else(|error| panic!("{error}"));
}

// A parameter at a type that waits on a case is read for how the body applies it, whatever else the definition takes: `use_` applies `p` at `n`, so `rec` handed to it goes on at `k`. Handed `k + 1`, it goes on where it stood.
#[test]
fn a_function_at_a_type_left_waiting_is_read_for_where_it_is_applied() {
    let source = |at: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            def Held(b: Bool) -> Type => match b | true => (Nat) -> Nat | false => Nat end;
            def use_(b: Bool, p: Held(b), n: Nat) -> Nat => match b | true => p(n) | false => 0 end;
            def rec(n: Nat) -> Nat => match n | 0 => 7 | k + 1 => use_(true, rec, ${at}) end;
            /std/print("ok")
            "#,
            at
        )
    };

    assert_eq!(recorded(&source("k"), "/rec"), [Totality::Total; 2]);
    assert_eq!(recorded(&source("k + 1"), "/rec"), [Totality::Unfounded; 2]);
}

// A proof may match on the smaller number the recursion goes on at. What such an arm leaves out is written over the arm's case, a successor of its binder, which is a part of the number matched. The controls go on at the number itself: in a proof, and where the arm of one leaves out what it is of.
#[test]
fn a_recursion_whose_proof_matches_on_the_smaller_number_is_shown_to_end() {
    let program = |at: &str, proof: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            def f(n: Nat) -> Nat =>
                match n | 0 => 1 | m + 1 => let _: Eq()(f(${at}), f(${at})) = ${proof}; 1 end;
            def one: Eq()(f(0), 1) = Eq/refl();
            /std/print("ok")
            "#,
            at,
            proof
        )
    };

    for proof in [
        "Eq/refl()",
        "match m | 0 => Eq/refl() | x + 1 => Eq/refl() end",
        "match m | 0 => Eq/refl() | _ => Eq/refl() end",
        "match m | 0 => Eq/refl() | x + 1 => match x | 0 => Eq/refl() | _ + 1 => Eq/refl() end end",
    ] {
        assert_eq!(typecheck(&program("m", proof)), Ok(()), "{proof}");
    }
    for (at, proof) in [
        ("m", "match f(n) | 0 => Eq/refl() | _ => Eq/refl() end"),
        ("m + 1", "match m | 0 => Eq/refl() | x + 1 => Eq/refl() end"),
    ] {
        let refused = error(&program(at, proof));
        assert!(
            refused.contains("`f` is not shown to end"),
            "{at}, {proof}: {refused}"
        );
    }
}
