//! The goal a match is checked at: the expected type with the case in its scrutinee's place, over a variable, an expression and a free monoid, and the sort a goal nothing states is given by its arms.

use {crate::test_support::*, curios_common::fill};

// A `| _ =>` catch-all on an indexed family: the enumerated arms are checked at their own case target indices and the default at the scrutinee's actual ones.
#[test]
fn a_default_arm_is_allowed_on_an_indexed_family() {
    let source = r#"
        use /std/{Nat}
        induct Vec(T : Type) : (n : Nat) -> pub Type
        | nil() : (0)
        | cons(@n : Nat, head : T, tail : Vec(T)(n)) : (n + 1)
        end
        def head_or(@T : Type, @n : Nat, v : Vec(T)(n), fallback : T) -> T =>
            match v
            | cons(@m, x, xs) => x
            | _ => fallback
            end;
        def v : Vec(Nat)(2) = Vec/cons(8, Vec/cons(9, Vec/nil()));
        /std/print(Nat/to_str(head_or(v, 0)))
        "#;

    assert_eq!(run(source), b"8");
}

// === Over a variable =========================================================
//
// A match over a variable scrutinee takes the expected type as its result and checks each arm against it with the scrutinee and its variable indices standing for the arm's case. A hypothesis whose type mentions the scrutinee — `d : Utf8(s, b)` under `match s`, over a state-indexed validity family — therefore needs no convoy: no family is closed over `s`, so nothing has to be typed under a binder that `d`'s type does not name, and nothing hides the shape from the size-change walk as a synthesized convoy would.
#[test]
fn a_hypothesis_typed_by_the_scrutinee_needs_no_convoy() {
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

/// `declared` over families whose cases aim at a type, and at two numbers that are one, in a program that prints `ok`.
fn over_indices(declared: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Eq}
        induct Sep: (A: Type, a: A, b: A) -> pub Type | sep(): (Nat, 0, 0) end
        induct At: (Nat, Nat) -> pub Type | at(k: Nat): (k, k) end
        induct Proof: (Nat, Nat) -> pub Prop | proof(k: Nat): (k, k) end
        induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, r: Vec(k)): (k + 1) end
        induct Beside: (n: Nat, m: Nat, v: Vec(m)) -> pub Type | beside(k: Nat, u: Vec(k)): (k, k, u) end
        ${declared}
        /std/print("ok")
        "#,
        declared
    )
}

// `Sep(g(0), x, y)` against `Sep(Nat, 0, 0)` leaves `x` at `g(0)`, a type no case decides, and `0` is no term of it.
#[test]
fn an_index_whose_target_is_at_another_type_keeps_its_name_in_the_goal() {
    let over = |claim: &str| {
        over_indices(&fill!(
            "def f(g: (Nat) -> Type, x: g(0), y: g(0), z: g(0), e: Sep(g(0), x, y)) -> ${claim} => match e | sep() => Eq/refl() end;",
            claim
        ))
    };

    assert_eq!(run(&over("Eq()(x, x)")), b"ok");

    let error = error(&over("Eq()(x, z)"));
    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

// `x` stays at `g(0)` in the arm and `e` is its case, in the goal as in the type of `h`: a hypothesis that names the value matched answers a goal that names it. One of another value of its type is none.
#[test]
fn a_goal_that_names_the_value_matched_is_answered_by_a_hypothesis_that_names_it() {
    let over = |goal: &str| {
        over_indices(&fill!(
            "def f(g: (Nat) -> Type, x: g(0), e: Sep(g(0), x, x), d: Sep(g(0), x, x), H: (y: g(0), Sep(g(0), y, y)) -> Type, h: H(x, e)) -> ${goal} => match e | sep() => h end;",
            goal
        ))
    };

    assert_eq!(run(&over("H(x, e)")), b"ok");

    let error = error(&over("H(x, d)"));
    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

// The case solves `k` to `g(n)`, and `n` against `g(n)` is solved by nothing: the elaborator writes a match on that equation, a function of `n`, so `h` answers `P(n)`. So it does for an equation, for a proof, and where another index is typed by `n`.
#[test]
fn an_index_its_own_target_holds_stands_for_the_target_in_the_goal() {
    for (scrutinee, arm) in [
        ("At(g(n), n)", "at(_)"),
        ("Eq()(g(n), n)", "refl()"),
        ("Proof(g(n), n)", "proof(_)"),
        ("Beside(g(n), n, x)", "beside(_, _)"),
    ] {
        let over = |hypothesis: &str| {
            over_indices(&fill!(
                "def f(g: (Nat) -> Nat, P: (Nat) -> Type, n: Nat, x: Vec(n), e: ${scrutinee}, h: P(${hypothesis})) -> P(n) => match e | ${arm} => h end;",
                scrutinee,
                hypothesis,
                arm
            ))
        };

        assert_eq!(run(&over("g(n)")), b"ok", "`{scrutinee}`");

        let error = error(&over("0"));
        assert!(
            error.contains("type mismatch"),
            "`{scrutinee}`, unexpected error: {error}"
        );
    }
}

// The first index leaves `n` against `g(n)`, which solves nothing, and the second solves `n` to `k + 1`: the goal is `P(k + 1)`, by the one that solved it and not by the first that names it, and so is what `h` is of. So it is with the two exchanged. A proof of `P(g(n))` is none of it, `g(k + 1)` being `k + 1` by an equation alone.
#[test]
fn a_goal_reads_a_repeated_index_as_the_one_that_solves_it() {
    for case in ["(p, k + 1)", "(k + 1, p)"] {
        let over = |hypothesis: &str| {
            fill!(
                r#"
                use /std/{Nat}
                induct Same(p: Nat): (Nat, Nat) -> pub Type | same(k: Nat): ${case} end
                def f(g: (Nat) -> Nat, P: (Nat) -> Type, n: Nat, e: Same(g(n))(n, n), h: P(${hypothesis})) -> P(n) =>
                    match e | same(_) => h end;
                /std/print("ok")
                "#,
                case,
                hypothesis
            )
        };

        assert_eq!(run(&over("n")), b"ok", "{case}");
        for other in ["g(n)", "0"] {
            let refusal = error(&over(other));
            assert!(
                refusal.starts_with("type mismatch"),
                "{case}, {other}\n{refusal}"
            );
        }
    }
}

// The first index that is `n` says what the case has for it, and there it is `n` itself: that it is `g(n)` as well, by a later index or by two pairs that are one, is a fact of the arm, and the arm answers its goal as it is written.
#[test]
fn an_arm_answers_its_goal_as_it_is_written_where_a_fact_alone_says_more_of_a_variable() {
    for (scrutinee, arm) in [
        ("At(n, g(n))", "at(_)"),
        ("Eq()(n, g(n))", "refl()"),
        ("Proof(n, g(n))", "proof(_)"),
        ("Beside(n, g(n), y)", "beside(_, _)"),
        ("Eq()((k, g(n)), (0, n))", "refl()"),
        ("Eq()((0, n), (k, g(n)))", "refl()"),
        ("Eq()((g(k), g(n)), (k, n))", "refl()"),
    ] {
        let over = |hypothesis: &str| {
            over_indices(&fill!(
                "def f(g: (Nat) -> Nat, P: (Nat) -> Type, k: Nat, n: Nat, y: Vec(g(n)), e: ${scrutinee}, h: P(${hypothesis})) -> P(n) => match e | ${arm} => h end;",
                scrutinee,
                hypothesis,
                arm
            ))
        };

        assert_eq!(run(&over("n")), b"ok", "`{scrutinee}`");

        let error = error(&over("0"));
        assert!(
            error.contains("type mismatch"),
            "`{scrutinee}`, unexpected error: {error}"
        );
    }
}

// The goal names `q` in the type of what it equates, and the case says that `q` is `(q.1, 0)`, so `T((q.1, 0))` is the unit, whose every two values are one. The refusal says less of `q`.
#[test]
fn a_goal_reads_an_index_as_what_its_equation_comes_to() {
    let over = |case: &str| {
        over_indices(&fill!(
            r#"
            def T(q: {Nat, Nat}) -> Type => match q.0 | 0 => {} | _ + 1 => Nat end;
            induct Both: (a: {Nat, Nat}, b: {Nat, Nat}, v: T(a)) -> Type | ${case} end
            def f(q: {Nat, Nat}, y: T((q.1, 0)), z: T((q.1, 0)), e: Both((q.1, 0), q, y)) -> Eq()(y, z) =>
                match e | both(_, _) => Eq/refl() end;
            "#,
            case
        ))
    };

    assert_eq!(run(&over("both(k: {Nat, Nat}, w: T(k)): (k, k, w)")), b"ok");

    let error = error(&over("both(k: {Nat, Nat}, w: T(k)): (k, (k.0, k.0), w)"));
    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

// === Over an expression ======================================================
//
// A match over an expression scrutinee takes its goal as a variable's does: the goal as written, its syntactic occurrences of the expression replaced by the case, and the arm's refinement reducing every occurrence the goal reaches only by unfolding. A family solved by occurrence abstraction would see the goal reduced at its root instead, where an occurrence spelled through a `let` escapes the abstraction while the application the refinement is keyed on has been unfolded away — refusing `classify`'s shape, a defined guard behind a `let` after an earlier guard.
#[test]
fn a_match_over_an_expression_reaches_a_guard_behind_a_let() {
    let source = r#"
        use /std/{Nat, Bool, Byte}
        use /std/Bool/{True, Holds}
        def ladder(c : Byte) -> Bool =>
            let m = Byte/to_nat(c);
            match m < 1 | true => true | false => match Nat/in_range(m, 3, 5) | true => true | false => true end end;
        def climbs(c : Byte) -> Holds(ladder(c)) =>
            match Byte/to_nat(c) < 1
            | true => True/qed()
            | false => match Nat/in_range(Byte/to_nat(c), 3, 5) | true => True/qed() | false => True/qed() end
            end;
        def aliased(n : Nat) -> Bool =>
            let m = n;
            match Nat/in_range(m, 0, 1) | true => true | false => match Nat/in_range(m, 3, 5) | true => true | false => true end end;
        def climbs_aliased(n : Nat) -> Holds(aliased(n)) =>
            match Nat/in_range(n, 0, 1)
            | true => True/qed()
            | false => match Nat/in_range(n, 3, 5) | true => True/qed() | false => True/qed() end
            end;
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// An occurrence the goal reaches only by unfolding a definition is reduced by the arm's refinement, since no spelling shows it to replace.
#[test]
fn a_match_over_an_expression_reaches_an_occurrence_behind_a_definition() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        def below(n : Nat) -> Bool => match n < 5 | true => true | false => n < 10 end;
        def bounded(n : Nat, h : Holds(n < 10)) -> Holds(below(n)) =>
            match n < 5
            | true => True/qed()
            | false => h
            end;
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// A goal that writes the expression is specialized per arm: each arm is checked with the case in the comparison's place.
#[test]
fn a_match_over_an_expression_specializes_a_goal_that_writes_it() {
    let source = r#"
        use /std/{Nat, Bool}
        def pick(n : Nat) -> match n < 5 | true => Nat | false => Bool end =>
            match n < 5
            | true => 3
            | false => true
            end;
        /std/print(Nat/to_str(pick(2)))
        "#;

    assert_eq!(run(source), b"3");
}

// The goal is still the goal: an arm whose goal does not hold at its case is refused.
#[test]
fn a_match_over_an_expression_refuses_an_arm_whose_goal_fails() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}
        def below(n : Nat) -> Bool => match n < 5 | true => true | false => n < 10 end;
        def unbounded(n : Nat) -> Holds(below(n)) =>
            match n < 5
            | true => True/qed()
            | false => True/qed()
            end;
        /std/print("ok")
        "#;

    let error = error(source);
    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

// === Case splits over a free monoid ==========================================
//
// A case split takes its goal as a `Bool` match does: a goal holding a proof about the scrutinee — which a family closed over the scrutinee, and not over the proof, cannot state — needs no convoy.
#[test]
fn a_case_split_whose_goal_holds_a_proof_about_its_scrutinee_needs_no_convoy() {
    let source = r#"
        use /std/{Nat, Bytes, List, Eq, Byte}
        use /std/Bool/{Holds}
        def at_bytes(a : Bytes, i : Nat, q : Holds(i < Bytes/length(a)))
            -> Eq()(Bytes/get(a, i, @q), Bytes/get(a, i, @q)) =>
            match a | 0x[] => Eq/refl() | 0x[_, .._] => Eq/refl() end;
        def at_list(@T : Type, xs : List(T), i : Nat, q : Holds(i < List/length(xs)))
            -> Eq()(List/get(@T, xs, i, @q), List/get(@T, xs, i, @q)) =>
            match xs | [] => Eq/refl() | [_, .._] => Eq/refl() end;
        def byte_of(n : Nat, q : Holds(n < 256)) -> Eq()(Byte/of_nat(n, @q), Byte/of_nat(n, @q)) =>
            match n | 0 => Eq/refl() | p + 1 => Eq/refl() end;
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

/// An arm's goal is the match's goal with the case in its scrutinee's place, an elimination of that scrutinee inside the goal among it: in the `false` arm the goal's own `match` is one on `false`, whose `true` arm holds a proof that rested on its guard. A `match` inside the arm stores that goal as its result, and the certifier types no arm a literal scrutinee never takes. The second program eliminates a call, whose occurrence the goal writes.
#[test]
fn an_arms_goal_that_eliminates_its_scrutinee_is_a_result_a_match_may_store() {
    let variable = r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{True, Holds}
        def g(c : Bool, @ok : Holds(c)) -> Nat => 1;
        def f(c : Bool, k : Nat) -> Holds((match c | true => g(c, @True/qed()) | false => 0 end) <= 1) =>
            match c
            | true => prove()
            | false => match k | 0 => True/qed() | _ + 1 => True/qed() end
            end;
        /std/print("held")
        "#;
    let call = r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{True, Holds}
        def g(c : Bool, @ok : Holds(c)) -> Nat => 1;
        def f(p : (Nat) -> Bool, n : Nat, k : Nat) -> Holds((match p(n) | true => g(p(n), @True/qed()) | false => 0 end) <= 1) =>
            match p(n)
            | true => prove()
            | false => match k | 0 => True/qed() | _ + 1 => True/qed() end
            end;
        /std/print("held")
        "#;

    assert_eq!(run(variable), b"held");
    assert_eq!(run(call), b"held");
}

// === A goal nothing states ===================================================

// A match where nothing is expected takes a metavariable as its goal, and the sort of what it answers is a quality nothing has stated. A proposition of two constructors is matched into a proposition alone, so its arms decide: where they are proofs the result is a proposition and the match stands.
#[test]
fn a_match_nothing_expects_over_a_proposition_is_decided_by_the_proofs_in_its_arms() {
    let source = r#"
        use /std/Bool/{True}
        induct Two: Prop | a() | b() end
        def chosen(t: Two) -> True =>
            let r = match t | a() => True/qed() | b() => True/qed() end;
            r;
        def _chosen : True = chosen(Two/a());
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// Where its arms are data the same match takes a proposition into data, and is refused as that elimination rather than as a mismatch in an arm.
#[test]
fn a_match_nothing_expects_over_a_proposition_is_refused_where_its_arms_are_data() {
    let source = r#"
        use /std/{Nat}
        induct Two: Prop | a() | b() end
        def chosen(t: Two, n: Nat) -> Nat =>
            let r = match t | a() => n | b() => n end;
            r;
        /std/print(Nat/to_str(chosen(Two/a(), 3)))
        "#;

    let report = error(source);
    assert!(
        report.contains("the proposition `Two` is matched, and the match answers data"),
        "{report}"
    );
}

// A goal that is itself a match stating no goal of its own lands in the sort that match's arms decide: a proposition where they are propositions, and data where they are data, which a proposition of two constructors is not matched into.
#[test]
fn a_goal_that_is_a_match_takes_the_sort_its_arms_decide() {
    let declared = r#"
        use /std/{Nat, List, Eq}
        use /std/Bool/{True}
        induct In(@T: Type): (T, List(T)) -> Prop
        | here(@x: T, @l: List(T)): (x, [x, ..l])
        | there(@x: T, @y: T, @l: List(T), rest: In()(x, l)): (x, [y, ..l])
        end
        "#;
    let inversion = fill!(
        r#"${declared}
        def unconsed(@T: Type, @P: Prop, @x: T, @m: List(T), i: In()(x, m))
            -> match m | [] => True | [k, ..r] => (head: (Eq()(x, k)) -> P, tail: (In()(x, r)) -> P) -> P end =>
            match i
            | here() => (head, _) => head(Eq/refl())
            | there(rest) => (_, tail) => tail(rest)
            end;
        /std/print("held")
        "#,
        declared
    );
    let data = fill!(
        r#"${declared}
        def position(@T: Type, @x: T, @m: List(T), i: In()(x, m)) -> match m | [] => Nat | [k, ..r] => Nat end =>
            match i
            | here() => 0
            | there(rest) => 1
            end;
        /std/print("held")
        "#,
        declared
    );

    assert_eq!(run(&inversion), b"held");
    let report = error(&data);
    assert!(
        report.contains("the proposition `In` is matched, and the match answers data"),
        "{report}"
    );
}

// A binder no source names, a hidden payload its pattern leaves out, is named in a goal's scope where a term the report shows mentions it: the printer numbers it from `?⁰` there, which no name a reader binds can be, and its scope line takes that name, so the type that mentions it reads it from the scope.
#[test]
fn an_unnamed_binder_a_shown_term_mentions_is_named_in_the_goals_scope() {
    let report = error(
        r#"
        use /std/{Nat}
        pub induct Vec(T: Type): (Nat) -> pub Type
        | nil(): (0)
        | cons(@m: Nat, x: T, xs: Vec(T)(m)): (m + 1)
        end
        pub def append(@T: Type, @n: Nat, @k: Nat, v: Vec(T)(n), w: Vec(T)(k)) -> Vec(T)(n + k) =>
            match v | nil() => w | cons(x, xs) => ? end;
        /std/print("")
        "#,
    );

    assert!(report.contains("`Vec(T)(?⁰ + 1 + k)` expected"), "{report}");
    assert!(
        report.contains("│  ?⁰ : Nat\n│  x : T\n│  xs : Vec(T)(?⁰)"),
        "{report}"
    );
}

// A tuple label binds only inside its own type, so an author's binder spelled like it keeps its name in a goal's scope where no field after the label reads the binder: `at : Nat` beside `back : {at: Nat, …}`.
#[test]
fn a_binder_spelled_like_a_tuple_label_that_cannot_capture_it_keeps_its_name() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        def user(n: Nat, at: Nat, j: Nat, back: {at: Nat, below: Holds(at <= j)}) -> Holds(0 < n - back.at) => ?;
        /std/print("")
        "#,
    );

    assert!(
        report.contains(
            "│  n : Nat\n│  at : Nat\n│  j : Nat\n│  back : {at: Nat, below: Holds(at <= j)}"
        ),
        "{report}"
    );
}

// A projection out of a tuple is read in a report by the label the tuple's type gives its slot, as its source wrote it, and one out of a tuple with no label by its place.
#[test]
fn a_report_reads_a_tuple_field_by_its_label_and_an_unlabelled_one_by_its_place() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        def labelled(n: Nat, j: Nat, back: {at: Nat, below: Holds(at <= j)}) -> Holds(0 < n - back.at) => ?;
        def placed(p: {Nat, Nat}) -> Holds(0 < p.0) => ?;
        /std/print("")
        "#,
    );

    assert!(
        report.contains("`Holds(0 < n - back.at)` expected"),
        "{report}"
    );
    assert!(report.contains("`Holds(0 < p.0)` expected"), "{report}");
}

// Where a field after a label reads a binder spelled like it, the label would capture the binder, which is the one suffixed: `pick`'s result read at the parameter `frame` names it in the field after the label `frame`.
#[test]
fn a_binder_a_tuple_label_would_capture_is_suffixed() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        def user(frame: Nat, pick: (f: Nat) -> {frame: Nat, next: Holds(f <= frame)}) -> Nat =>
            let r = pick(frame);
            ?;
        /std/print("")
        "#,
    );

    assert!(report.contains("│  frame2 : Nat\n"), "{report}");
    assert!(
        report.contains("│  r : {frame: Nat, next: Holds(frame2 <= frame)}"),
        "{report}"
    );
}

// An arm on an equation is typed at the goal its right side moved, and a report in it says so and names nothing the author did not write: neither the side nor the equation the match is a function of is in its scope, and the equation's own hidden binder has no line, as in any arm. The proof the goal holds, bound again at the side kept, is listed as a proof no source names is, at the type the operation that takes it asks it at.
#[test]
fn a_goal_in_an_arm_on_an_equation_is_asked_at_the_side_kept() {
    let report = error(
        r#"
        use /std/{Nat, Eq}
        def moved(f: (Nat) -> Nat, g: (Nat) -> Nat, F: (Nat) -> Type, n: Nat, e: Eq()(f(n), g(n)), d: F(f(n))) -> F(g(n)) =>
            match e | refl() => ? end;
        /std/print("")
        "#,
    );

    assert!(report.contains("`F(f(n))` expected"), "{report}");
    assert!(
        report.contains("│  e : Eq(@Nat)(f(n), g(n))\n│  d : F(f(n))\n│  ? ≈ d\n"),
        "{report}"
    );

    let report = error(
        r#"
        use /std/{Bytes, Nat, Eq}
        use /std/Bool/{Holds}
        def held(f: (Bytes) -> Bytes, b: Bytes, c: Bytes, n: Nat, P: (Bytes) -> Type, e: Eq()(f(b), f(c)), there: Holds(n <= Bytes/length(f(c)))) -> P(Bytes/slice(f(c), 0, n, @there)) =>
            match e | refl() => ? end;
        /std/print("")
        "#,
    );

    assert!(
        report.contains("`P(Bytes/slice(f(b), 0, n))` expected"),
        "{report}"
    );
    assert!(
        report.contains("│  _ : Holds(0 + n <= Bytes/length(f(b)))\n│\n"),
        "{report}"
    );
}

// A recursion elaborates each of its members under a local, which a report writes as the declaration it is, by the name its reader reaches it by where the goal or the refusal stands: a fit pastes, a type of another module is offered by its path, and a refusal writes a call of one so.
#[test]
fn a_member_of_a_recursion_is_named_as_its_reader_writes_it() {
    let program = |back: &str, here: &str| {
        fill!(
            r#"
        use /std/{Nat}
        pub mod m { pub def g(n: /std/Nat) -> /std/Nat => match n | 0 => 0 | k + 1 => ${back} end; }
        pub def f(n: Nat) -> Nat => match n | 0 => ${here} | k + 1 => m/g(k) end;
        /std/print("ok")
        "#,
            back,
            here
        )
    };

    let report = error(&program("/f(k)", "?"));
    assert_eq!(report.matches("? ≈ m/g(n)\n").count(), 1, "{report}");
    assert!(report.contains("│  m/g : "), "{report}");
    assert!(!report.contains("? ≈ g(n)"), "{report}");
    assert_eq!(run(&program("/f(k)", "m/g(n)")), b"ok");
    assert!(error(&program("/f(k)", "g(n)")).contains("not in scope"));

    let report = error(
        r#"
        use /std/{Nat}
        pub mod m { pub induct B: pub Type | b(x: /A) end }
        pub induct A: pub Type | a(x: m/B, y: ?) | stop() end
        /std/print("ok")
        "#,
    );
    assert!(report.contains("? ≈ m/B\n"), "{report}");

    for asked in [
        "let _u(P: (Nat) -> Type, v: P(0)) -> P(m/g(k)) => v;",
        "let _u: /std/Eq()(m/g(k), 1) = /std/Eq/refl();",
    ] {
        let refused = error(&fill!(
            r#"
            use /std/{Nat}
            pub mod m { pub def g(n: /std/Nat) -> /std/Nat => match n | 0 => 0 | k + 1 => /f(k) end; }
            pub def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => ${asked} m/g(k) end;
            /std/print("ok")
            "#,
            asked
        ));
        assert!(
            refused.contains("m/g(k)") && !refused.contains("`g(k)`"),
            "{refused}"
        );
    }
}

// What a goal offers is pasted where it stands, so a function private to another module is in no fit and has no line, in the goal's recursion or out of it. The control is the function made public, which is offered.
#[test]
fn a_goal_offers_nothing_its_reader_reaches_by_no_name() {
    for back in ["/f(k)", "k"] {
        let report = |visibility: &str| {
            error(&fill!(
                r#"
            use /std/{Nat}
            pub mod m {
                ${visibility}def a(n: /std/Nat) -> /std/Nat => match n | 0 => 0 | k + 1 => ${back} end;
                pub def g(n: /std/Nat) -> /std/Nat => a(n);
            }
            pub def f(n: Nat) -> Nat => match n | 0 => ? | k + 1 => m/g(k) end;
            /std/print("ok")
            "#,
                visibility,
                back
            ))
        };

        let private = report("");
        assert!(private.contains("? ≈ m/g(n)\n"), "{private}");
        assert!(!private.contains("m/a"), "{private}");
        let public = report("pub ");
        assert!(public.contains("? ≈ m/a(n)\n"), "{public}");
    }
}

// A goal's reader stands in the module it is written in, however long the walk over the unit is past it, so a function private to that module is offered there. The control is the same goal outside the module, which is offered none.
#[test]
fn a_goal_offers_what_is_private_to_the_module_it_stands_in() {
    let report = |within: &str, beside: &str| {
        error(&fill!(
            r#"
            use /std/{Nat}
            pub mod m {
                def a(n: /std/Nat) -> /std/Nat => n + 1;
                pub def g(n: /std/Nat) -> /std/Nat => ${within};
            }
            pub def f(n: Nat) -> Nat => ${beside};
            /std/print("ok")
            "#,
            within,
            beside
        ))
    };

    let within = report("?", "n");
    assert!(within.contains("? ≈ a(n)\n"), "{within}");
    let beside = report("a(n)", "?");
    assert!(
        beside.contains("? ≈ m/g(n)\n") && !beside.contains("m/a"),
        "{beside}"
    );
}

// A scrutinee computed ahead of its match is bound under no name: a goal in an arm has no line for it, and a field's type names the expression.
#[test]
fn a_goal_names_a_computed_scrutinee_as_it_is_written() {
    let report = error(
        r#"
        use /std/{Nat, prove}
        use /std/Bool/{Holds}
        def f(n: Nat) -> {k: Nat, Holds(k < 10)} =>
            match n | 0 => (k = 1, prove()) | _ => (k = 2, prove()) end;
        def a(n: Nat) -> Nat => match f(n) | (k, p) => ? end;
        /std/print("")
        "#,
    );

    assert!(
        report.contains("│  n : Nat\n│  k : Nat\n│  p : Holds(f(n).k < 10)\n│  ? ≈ n"),
        "{report}"
    );
}

// A pattern inside a `let`'s pattern is read through each local the lowering bound on the way, so the goal takes the case where it names the expression.
#[test]
fn a_goal_under_a_nested_let_pattern_takes_the_case_of_the_expression() {
    let report = error(
        r#"
        use /std/{Nat}
        induct Wrap: Type | wrap(k: Nat) end
        def f(n: Nat) -> {Wrap, Nat} => (Wrap/wrap(n), n);
        def q(n: Nat, F: (Wrap) -> Type) -> F(f(n).0) => let (wrap(k), _) = f(n); ?;
        /std/print("")
        "#,
    );

    assert!(report.contains("`F(Wrap/wrap(k))` expected"), "{report}");
}

// A binder no source names is no candidate fit, from the facts in scope as from the scope itself: a fit is a paste, and nothing can be written for it. Where nothing else the report shows mentions it, it has no line either.
#[test]
fn an_unnamed_binder_is_offered_as_no_fit() {
    let report = error(
        r#"
        use /std/{Nat}
        pub induct Tagged: Type
        | tagged(@n: Nat, v: Nat)
        end
        pub def value(t: Tagged) -> Nat =>
            match t | tagged(v) => ? end;
        /std/print("")
        "#,
    );

    assert!(
        report.contains("│  t : Tagged\n│  v : Nat\n│  ? ≈ v"),
        "{report}"
    );
    assert!(!report.contains("? ≈ x"), "{report}");
    assert!(!report.contains("? ≈ ?"), "{report}");
}
