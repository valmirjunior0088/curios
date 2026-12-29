//! What a second match says of a recursion: a match on a value another arm, an index or a computation already says the case of is written as its arm, and the names its parts are given are what a call hands on. Whether the recursion is shown to end follows neither from the order of the matches nor from whether an arm that never runs is written.

use {
    crate::{test_support::*, tests::rules::test_support::*},
    curios_common::fill,
};

/// `wrap(k)` is a call, which the size order holds nothing below, so `j` is below `n` only as the `k` the call computes to; and `b` is `a`, which is below `x` where `b` is below `r.y`. With every arm written nothing computes the scrutinee at first, and the recursion is attempted again with it computed.
#[test]
fn a_recursion_past_an_arm_that_never_runs_is_shown_to_end_with_the_arm_written() {
    let program = control(
        r#"
        use /std/{Nat, Option, Eq}

        def wrap(n: Nat) -> Option(Nat) => Option/some(n);
        def g(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match wrap(k) | none() => 0 | some(j) => g(j) + 1 end
            end;

        induct T: Type | leaf() | node(sub: T) end
        struct R(x: T): pub Type { y: T, e: Eq()(x, y) }
        def h(x: T, r: R(x)) -> Nat =>
            let refl() = r.e;
            match x
            | leaf() => 0
            | node(a) => match r.y | leaf() => 0 | node(b) => h(b, R { y = b, e = Eq/refl() }) + 1 end
            end;

        let one = T/node(T/leaf());
        /std/print(Nat/to_str(g(5) + h(one, R { y = one, e = Eq/refl() })))
        "#,
        b"6",
    );

    program.edited(
        &[
            ("| none() => 0 | some(j)", "| some(j)"),
            ("match r.y | leaf() => 0 | node(b)", "match r.y | node(b)"),
        ],
        b"6",
    );
    program.loops("/g", &[("g(j) + 1", "g(k + 1) + 1")]).loops(
        "/h",
        &[("h(b, R { y = b, e = Eq/refl() }) + 1", "h(x, r) + 1")],
    );
}

/// Each match is asked what its scrutinee computes to on an allowance of its own, so one that takes more than it is given stands as it is written and keeps no other from being written otherwise: it does in neither order of the two, and nor does a match in a fact the prover reads on the way to a bound, which is none of the recursion's.
#[test]
fn a_match_too_long_to_compute_decides_nothing_of_the_one_beside_it() {
    let program = |arm: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, Eq}
            use /std/Bool/{Holds}

            def down(n: Nat, sum: Nat) -> Nat => match n | 0 => sum | k + 1 => down(k, sum + n) end;
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def told(s: Nat) -> Bool =>
                s < 5 && (match down(10000, 0) | 0 => false | _ + 1 => s < 9 end);
            def g(n: Nat, s: Nat, p: Holds(told(s))) -> Nat =>
                match n | 0 => 0 | k + 1 => ${arm} end;
            let _(s: Nat, p: Holds(told(s))) -> Eq()(g(0, s, p), 0) => Eq/refl();
            /std/print("")
            "#,
            arm
        )
    };
    let slow = "let a = match down(10000, 0) | 0 => 1 | _ + 1 => 2 end;";
    let fact = "let a = match 0 < s | true => 10 / s | false => 0 end;";

    for beside in [slow, fact] {
        for arm in [
            fill!(
                "${beside} match wrap(k) | none() => 0 | some(j) => g(j, s, p) + a end",
                beside
            ),
            fill!(
                "match wrap(k) | none() => 0 | some(j) => ${beside} g(j, s, p) + a end",
                beside
            ),
        ] {
            typecheck(&program(&arm)).unwrap_or_else(|refusal| panic!("`{arm}`: {refusal}"));
        }
        let looping = fill!(
            "${beside} match wrap(k) | none() => 0 | some(j) => g(j + 1, s, p) + a end",
            beside
        );
        let refusal = error(&program(&looping));
        assert!(
            refusal.contains("`g` is not shown to end"),
            "`{looping}`: {refusal}"
        );
    }
}

/// A scrutinee that takes more to compute than what a recursion is asked for its other ways leaves its match standing: a recursion accepted without them is accepted, and one refused is told with a line that says the budget may have left something out. Control: where the scrutinee is soon computed the same refusal has no such line.
#[test]
fn a_recursion_refused_with_a_way_unasked_says_the_budget_ran_out() {
    let program = |from: &str, answers: &str| {
        fill!(
            r#"
            use /std/{Nat}

            induct Le: (Nat, Nat) -> pub Prop
            | zero(n: Nat): (0, n)
            | succ(m: Nat, n: Nat, Le(m, n)): (m + 1, n + 1)
            end
            def down(n: Nat, sum: Nat) -> Nat => match n | 0 => sum | k + 1 => down(k, sum + n) end;
            def spin(n: Nat) -> ${answers} => match down(${from}, 0) | 0 => spin(n) | _ + 1 => spin(n) end;
            /std/print("")
            "#,
            from,
            answers
        )
    };
    let says = "this report ran out of its budget, and may leave something out";

    typecheck(&program("100000000", "Nat")).expect("a loop at a number has a value");
    for (from, ran_out) in [("100000000", true), ("3", false)] {
        let refusal = error(&program(from, "Le(n, n)"));
        assert!(
            refusal.contains("`spin` is not shown to end") && refusal.contains(says) == ran_out,
            "from {from}: {refusal}"
        );
    }
}

/// `cons` solves `n` to `k + 1`, so the match on `n` inside it is written with `k` for `m` at first, and `k` is below `v` and not below `n`. Written with `m` its own it is below `n`, in either order of the two matches and whether the arm `0`, which no index leaves, is written or not.
#[test]
fn a_recursion_on_a_variable_an_index_solved_is_shown_to_end_in_either_order() {
    let within = "match v
            | nil() => Le/zero(0)
            | cons(k, r) => match n | m + 1 => Le/succ(m, m, low(m, nought(m))) end
            end";
    let program = control(
        r#"
        use /std/{Nat}

        induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
        def nought(n: Nat) -> Vect(n) =>
            match n | 0 => Vect/nil() | k + 1 => Vect/cons(k, nought(k)) end;
        induct Le: (Nat, Nat) -> pub Prop
        | zero(n: Nat): (0, n)
        | succ(m: Nat, n: Nat, Le(m, n)): (m + 1, n + 1)
        end
        def low(n: Nat, v: Vect(n)) -> Le(n, n) =>
            match v
            | nil() => Le/zero(0)
            | cons(k, r) => match n | m + 1 => Le/succ(m, m, low(m, nought(m))) end
            end;

        def told(n: Nat, @_: Le(n, n)) -> Nat => n;
        /std/print(Nat/to_str(told(3, @low(3, nought(3)))))
        "#,
        b"3",
    );

    program.edited(
        &[(
            within,
            "match n
            | 0 => Le/zero(0)
            | m + 1 => match v | cons(k, r) => Le/succ(m, m, low(m, nought(m))) end
            end",
        )],
        b"3",
    );
    program.edited(
        &[(
            "match n | m + 1 =>",
            "match n | 0 => Le/succ(k, k, low(k, r)) | m + 1 =>",
        )],
        b"3",
    );
    program.refused(&[("Le/succ(m, m, low(m, nought(m)))", "low(n, v)")]);
}

/// An index solves a variable to a literal, a list and bytes as it does to a successor, and two functions that call each other descend on each other's names. Each is seen to be shown to end by a type that computes it.
#[test]
fn a_recursion_on_what_an_index_solved_ends_at_every_carrier() {
    control(
        r#"
        use /std/{Nat, List, Bytes, Bool, Eq}

        induct L: (Nat) -> Type | three(): (3) | other(n: Nat): (n) end
        def literal(n: Nat, l: L(n)) -> Nat =>
            match l
            | other(_) => 0
            | three() => match n | 0 => 0 | m + 1 => literal(m, L/other(m)) + 1 end
            end;

        induct C: (List(Nat)) -> Type | one(t: List(Nat)): ([1, ..t]) | any(l: List(Nat)): (l) end
        def list(l: List(Nat), c: C(l)) -> Nat =>
            match c
            | any(_) => 0
            | one(t) => match l | [] => 0 | [h, ..r] => list(r, C/any(r)) + 1 end
            end;

        induct B: (Bytes) -> Type | nought(t: Bytes): (0x[00, ..t]) | some(l: Bytes): (l) end
        def bytes(l: Bytes, c: B(l)) -> Nat =>
            match c
            | some(_) => 0
            | nought(t) => match l | 0x[] => 0 | 0x[h, ..r] => bytes(r, B/some(r)) + 1 end
            end;

        induct P: (Nat) -> Type | z(): (0) | s(q: Nat): (q + 1) end
        def mk(n: Nat) -> P(n) => match n | 0 => P/z() | q + 1 => P/s(q) end;
        def even(n: Nat, p: P(n)) -> Bool =>
            match p | z() => true | s(q) => match n | m + 1 => odd(m, mk(m)) end end;
        def odd(n: Nat, p: P(n)) -> Bool =>
            match p | z() => false | s(q) => match n | m + 1 => even(m, mk(m)) end end;

        let _: Eq()(literal(3, L/three()), 1) = Eq/refl();
        let _: Eq()(list([1, 2], C/one([2])), 1) = Eq/refl();
        let _: Eq()(bytes(0x[00, 02], B/nought(0x[02])), 1) = Eq/refl();
        let _: Eq()(even(5, mk(5)), false) = Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/literal",
        &[
            ("literal(m, L/other(m)) + 1", "literal(n, l) + 1"),
            ("let _: Eq()(literal(3, L/three()), 1) = Eq/refl();", ""),
        ],
    )
    .loops(
        "/list",
        &[
            ("list(r, C/any(r)) + 1", "list(l, c) + 1"),
            ("let _: Eq()(list([1, 2], C/one([2])), 1) = Eq/refl();", ""),
        ],
    )
    .loops(
        "/bytes",
        &[
            ("bytes(r, B/some(r)) + 1", "bytes(l, c) + 1"),
            (
                "let _: Eq()(bytes(0x[00, 02], B/nought(0x[02])), 1) = Eq/refl();",
                "",
            ),
        ],
    )
    .loops(
        "/odd",
        &[
            ("odd(m, mk(m))", "odd(n, mk(n))"),
            ("even(m, mk(m))", "even(n, mk(n))"),
            ("let _: Eq()(even(5, mk(5)), false) = Eq/refl();", ""),
        ],
    );
}

/// A proof makes `y` one with `x`, so under the arm of `x` the match on `y` is written with `a` for `b`, which is below `x` alone. The call hands on `b`, in either order of the matches, and whether the arm that never runs is left out, answers, or calls the function on what it was given.
#[test]
fn a_recursion_on_a_name_a_proof_makes_one_with_another_is_shown_to_end() {
    let program = control(
        r#"
        use /std/{Nat, Eq}

        induct T: Type | leaf() | node(sub: T) end
        struct S(y: T): pub Type { x: T, e: Eq()(x, y) }
        def f(y: T, s: S(y)) -> Nat =>
            let x = s.x;
            let refl() = s.e;
            match x
            | leaf() => 0
            | node(a) => match y | node(b) => f(b, S { x = b, e = Eq/refl() }) + 1 end
            end;

        let one = T/node(T/leaf());
        let _: Eq()(f(one, S { x = one, e = Eq/refl() }), 1) = Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    );

    program.edited(
        &[("match y | node(b)", "match y | leaf() => 0 | node(b)")],
        b"ok",
    );
    program.edited(
        &[("match y | node(b)", "match y | leaf() => f(y, s) | node(b)")],
        b"ok",
    );
    program.edited(
        &[
            ("match x\n", "match y\n"),
            (
                "node(a) => match y | node(b)",
                "node(b) => match x | node(a)",
            ),
        ],
        b"ok",
    );
    program.loops(
        "/f",
        &[
            ("f(b, S { x = b, e = Eq/refl() }) + 1", "f(y, s) + 1"),
            (
                "let _: Eq()(f(one, S { x = one, e = Eq/refl() }), 1) = Eq/refl();",
                "",
            ),
        ],
    );
}

/// A recursion whose first reading is refused in its body, and mended by reading a match at the case it computes to, is then read apart as one accepted at first is: `w` is `m` only as `wrap(m)` computes, and `m` is below `n` only under a name of its own. Its value is then computed in a type, and another number is refused there.
#[test]
fn a_recursion_mended_in_its_body_is_shown_to_end_under_names_of_its_own() {
    control(
        r#"
        use /std/{Nat, Option, Eq}

        induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
        def make(n: Nat) -> Vect(n) => match n | 0 => Vect/nil() | k + 1 => Vect/cons(k, make(k)) end;
        def wrap(n: Nat) -> Option(Nat) => Option/some(n);
        def p(n: Nat, v: Vect(n)) -> Nat =>
            match v
            | nil() => 0
            | cons(_, _) =>
                match n
                | 0 => 0
                | m + 1 =>
                    match wrap(m)
                    | none() => 0
                    | some(w) =>
                        let _: Eq()(w, m) = Eq/refl();
                        p(m, make(m))
                    end
                end
            end;
        def _none: Eq()(p(1, make(1)), 0) = Eq/refl();

        /std/print(Nat/to_str(p(3, make(3))))
        "#,
        b"0",
    )
    .refused(&[("Eq()(p(1, make(1)), 0)", "Eq()(p(1, make(1)), 1)")]);
}

/// A recursion mended in its body that answers what no value is found of is read apart before it is refused for that, since one shown to end needs none: `p` answers a `Q(n)` its caller chooses, which nothing in scope gives at `n`. Where it goes round on `n` itself it is shown to end by no names, and is refused for having no value.
#[test]
fn a_recursion_mended_in_its_body_needs_no_value_where_names_of_its_own_show_it_to_end() {
    control(
        r#"
        use /std/{Nat, Option, Eq}

        induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
        def make(n: Nat) -> Vect(n) => match n | 0 => Vect/nil() | k + 1 => Vect/cons(k, make(k)) end;
        def wrap(n: Nat) -> Option(Nat) => Option/some(n);
        def p(@Q: (Nat) -> Type, z: Q(0), s: (k: Nat, q: Q(k)) -> Q(k + 1), n: Nat, v: Vect(n)) -> Q(n) =>
            match v
            | nil() => z
            | cons(_, _) =>
                match n
                | m + 1 =>
                    match wrap(m)
                    | none() => s(m, p(@Q, z, s, m, make(m)))
                    | some(w) =>
                        let _: Eq()(w, m) = Eq/refl();
                        s(m, p(@Q, z, s, m, make(m)))
                    end
                end
            end;
        def Count(_n: Nat) -> Type => Nat;
        def next(_k: Nat, q: Nat) -> Nat => q + 1;

        /std/print(Nat/to_str(p(@Count, 0, next, 3, make(3))))
        "#,
        b"3",
    )
    .refused(&[(
        "= Eq/refl();\n                        s(m, p(@Q, z, s, m, make(m)))",
        "= Eq/refl();\n                        p(@Q, z, s, n, make(n))",
    )])
    .for_no_value("/p");
}

/// A name lent only once a call is computed is read apart as well: `w` is `n` as `wrap(n)` computes, and `m` is below it only under a name of its own, `k` being below `v` alone. The recursion is accepted either way, and its value is computed in a type only where it is shown to end.
#[test]
fn a_recursion_on_what_a_call_hands_back_is_shown_to_end_under_names_of_its_own() {
    control(
        r#"
        use /std/{Nat, Option, Eq}

        induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
        def make(n: Nat) -> Vect(n) => match n | 0 => Vect/nil() | k + 1 => Vect/cons(k, make(k)) end;
        def wrap(n: Nat) -> Option(Nat) => Option/some(n);
        def p(n: Nat, v: Vect(n)) -> Nat =>
            match v
            | nil() => 0
            | cons(_, _) =>
                match wrap(n)
                | none() => 0
                | some(w) => match w | 0 => 0 | m + 1 => p(m, make(m)) end
                end
            end;
        def _none: Eq()(p(1, make(1)), 0) = Eq/refl();

        /std/print(Nat/to_str(p(3, make(3))))
        "#,
        b"0",
    )
    .refused(&[("Eq()(p(1, make(1)), 0)", "Eq()(p(1, make(1)), 1)")]);
}

/// What a match written under names of its own would lose, and does not, since it is written so only where a recursion is not shown to end without it. Unfolded at `y + z`, `parts` would hold a proof that `y + z` is `k + 1`, which no arm solves, and neither the prover nor the argument `snd` leaves to inference would read past it. `up` is a recursion that is written so, and what is proved of a call of it at a sum reads the call, which no arm of it takes.
#[test]
fn what_is_read_through_a_call_at_a_sum_is_read_past_a_second_match() {
    control(
        r#"
        use /std/{Nat, Bool, Str, prove}
        use /std/Bool/{Holds}

        induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
        def nought(n: Nat) -> Vect(n) =>
            match n | 0 => Vect/nil() | k + 1 => Vect/cons(k, nought(k)) end;
        def snd(@a: Bool, @b: Bool, p: Holds(a && b)) -> Holds(b) =>
            match a | true => p | false => match p end end;

        def parts(n: Nat, v: Vect(n), s: Str, t: Str) -> Bool =>
            (match v | nil() => true | cons(k, r) => match n | m + 1 => m == k end end) && s == t;
        def proved(y: Nat, z: Nat, s: Str, t: Str, v: Vect(y + z), p: Holds(parts(y + z, v, s, t))) -> Holds(s == t) =>
            prove();
        def guarded(y: Nat, z: Nat, s: Str, t: Str, v: Vect(y + z)) -> Nat =>
            match parts(y + z, v, s, t) | true => let _: Holds(s == t) = prove(); 1 | false => 0 end;
        def inferred(y: Nat, z: Nat, s: Str, t: Str, v: Vect(y + z), p: Holds(parts(y + z, v, s, t))) -> Holds(s == t) =>
            snd(p);

        def up(n: Nat, v: Vect(n)) -> Bool =>
            match v | nil() => true | cons(k, r) => match n | m + 1 => up(m, nought(m)) end end;
        def past(y: Nat, z: Nat, s: Str, t: Str, v: Vect(y + z), p: Holds(up(y + z, v) && s == t)) -> Holds(s == t) =>
            snd(p);
        let _: Holds(up(2, nought(2))) = /std/Bool/True/qed();

        /std/print(Nat/to_str(guarded(1, 2, "a", "a", nought(3))))
        "#,
        b"1",
    )
    .refused(&[("v: Vect(y + z), p: Holds(up(y + z, v) && s == t)) -> Holds(s == t) =>\n            snd(p);", "v: Vect(y + z), p: Holds(up(y + z, v) && s == t)) -> Holds(t == s) =>\n            snd(p);")]);
}

/// A match under names of its own is a function applied where it stands, which a call in its arm leaves in tail position: the loop runs five million turns in the stack of one.
#[test]
fn a_call_under_a_match_with_names_of_its_own_is_a_tail_call() {
    control(
        r#"
        use /std/{Nat}

        induct P: (Nat) -> Type | z(): (0) | s(q: Nat): (q + 1) end
        def mk(n: Nat) -> P(n) => match n | 0 => P/z() | q + 1 => P/s(q) end;
        def count(n: Nat, p: P(n), sum: Nat) -> Nat =>
            match p | z() => sum | s(q) => match n | m + 1 => count(m, mk(m), sum + 1) end end;

        /std/print(Nat/to_str(count(5000000, mk(5000000), 0)))
        "#,
        b"5000000",
    );
}
