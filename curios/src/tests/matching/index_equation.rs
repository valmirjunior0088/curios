//! What an arm proves of its scrutinee's indices: from an equation no case solves, read off the scrutinee named once more above the match, and from the equation of an arm around the match that a case hides, named above it too.

use {
    crate::test_support::*,
    curios_common::{DEFECT_LINE, fill},
};

/// `declared` over the families these tests match on, each indexed by something a call can stand for, in a program that prints nothing.
fn over_families(declared: &str) -> String {
    closing_with(declared, r#"/std/print("")"#)
}

/// [`over_families`], the program closing with `closing`.
fn closing_with(declared: &str, closing: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Option, Eq, List, prove}
        use /std/Bool/{Holds}
        def told(b: Bool, @_: Holds(b)) -> Nat => 1;
        induct Two: pub Type | one() | two() end
        def pick(n: Nat) -> Two => match n | 0 => Two/one() | _ + 1 => Two/two() end;
        induct Vect: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
        induct Pair: (Nat, Nat) -> pub Type | mk(): (0, 1) | ok(n: Nat): (n, n) end
        induct At: (Nat, Two) -> pub Type | at(): (0, Two/two()) | on(n: Nat): (n, pick(n)) end
        induct Ta: (Two, Nat) -> pub Type | at(): (Two/two(), 0) | on(n: Nat): (pick(n), n) end
        induct Tri: (Nat, Nat, Nat) -> pub Type | far(): (1, 2, 4) | sum(a: Nat, b: Nat): (a, b, a + b) end
        induct Tir: (Nat, Nat, Nat) -> pub Type | far(): (4, 1, 2) | sum(a: Nat, b: Nat): (a + b, a, b) end
        induct Same: (Nat, Nat) -> pub Type | same(a: Nat): (a, a) end
        induct Held: (Option(Nat)) -> pub Type | held(k: Nat): (Option/some(k)) | bare(): (Option/none()) end
        induct Five: (Nat) -> pub Type | five(): (5) | any(k: Nat): (k) end
        ${declared}
        ${closing}
        "#,
        declared,
        closing
    )
}

/// Assert that `declared` is accepted, and each of `fails`, the same with one value changed so that it is false, refused as a bound nothing discharged or an arm left out.
fn assert_told_apart(declared: &str, fails: &[&str]) {
    assert_eq!(typecheck(&over_families(declared)), Ok(()), "`{declared}`");
    for declared in fails {
        let refusal = error(&over_families(declared));
        assert!(
            refusal.contains("undischarged bound") || refusal.contains("no arm matches"),
            "`{declared}`: {refusal}"
        );
    }
}

/// An index that is a call leaves its equation standing, and a bound of the arm follows from it: at a number and at a constructor, of a scrutinee that is a variable and of one that is a call.
#[test]
fn an_equation_an_index_leaves_standing_proves_a_bound_of_its_arm() {
    assert_told_apart(
        "def f(xs: List(Nat), v: Vect(List/length(xs))) -> Nat => match v | nil() => 0 | cons(k, _) => List/get(xs, k) end;",
        &[
            "def f(xs: List(Nat), v: Vect(List/length(xs))) -> Nat => match v | nil() => 0 | cons(k, _) => List/get(xs, k + 1) end;",
        ],
    );
    assert_told_apart(
        "def f(xs: List(Nat), h: (Nat) -> Vect(List/length(xs))) -> Nat => match h(0) | nil() => 0 | cons(k, _) => List/get(xs, k) end;",
        &[
            "def f(xs: List(Nat), h: (Nat) -> Vect(List/length(xs))) -> Nat => match h(0) | nil() => 0 | cons(k, _) => List/get(xs, k + 1) end;",
        ],
    );
    assert_told_apart(
        "def f(o: (Nat) -> Option(Nat), v: Held(o(0))) -> Nat => match v | held(k) => let _: Eq()(o(0), Option/some(k)) = prove(); k | bare() => 0 end;",
        &[
            "def f(o: (Nat) -> Option(Nat), v: Held(o(0))) -> Nat => match v | held(k) => let _: Eq()(o(0), Option/some(k + 1)) = prove(); k | bare() => 0 end;",
        ],
    );
    assert_told_apart(
        "def f(o: (Nat) -> Option(Nat), v: Held(o(0))) -> Nat => match v | held(k) => (match o(0) | some(w) => w end) | bare() => 0 end;",
        &[
            "def f(o: (Nat) -> Option(Nat), v: Held(o(0))) -> Nat => match v | held(k) => k | bare() => (match o(0) | some(w) => w end) end;",
        ],
    );
}

/// A bound refused in an arm names values the arm's index equation allows: beside `cons(k, _)` of a list's length the length is one more than `k`, with a guard around the match and with none. Where a guard was told a condition at a time as well, no one search read both, and no value is named.
#[test]
fn a_bound_refused_in_an_arm_names_values_its_index_allows() {
    let refused = |guard: &str, claim: &str| {
        error(&over_families(&format!(
            "def f(xs: List(Nat), x: Nat, v: Vect(List/length(xs))) -> Nat => match {guard} | false => 0 | true => match v | nil() => 0 | cons(k, _) => let _: Holds({claim}) = prove(); 1 end end;"
        )))
    };
    let alone = error(&over_families(
        "def f(xs: List(Nat), v: Vect(List/length(xs))) -> Nat => match v | nil() => 0 | cons(k, _) => let _: Holds(k + 2 <= List/length(xs)) = prove(); 1 end;",
    ));
    assert!(
        alone.contains("the search finds it failing at:\n│    `k = 0`\n│    `List/length(xs) = 1`"),
        "{alone}"
    );
    let guarded = refused("List/length(xs) < 9", "k < 2");
    assert!(
        guarded
            .contains("the search finds it failing at:\n│    `k = 2`\n│    `List/length(xs) = 3`"),
        "{guarded}"
    );
    let told = refused("x != 0 && 10 / x < 4", "k + 2 <= List/length(xs)");
    assert!(
        told.contains("undischarged bound")
            && !told.contains("fails at")
            && !told.contains("failing at"),
        "{told}"
    );
}

/// Two indices whose equations no value answers together rule their case out, whichever of them the family lists first.
#[test]
fn an_arm_no_value_reaches_is_left_out_by_equations_left_standing() {
    assert_told_apart(
        "def f(g: (Nat) -> Nat, n: Nat, e: Pair(g(n), g(n))) -> Nat => match e | ok(m) => m end;",
        &["def f(g: (Nat) -> Nat, n: Nat, e: Pair(g(n), n)) -> Nat => match e | ok(m) => m end;"],
    );
    assert_told_apart(
        "def f(n: Nat, e: At(n, pick(n))) -> Nat => match e | on(m) => m end;",
        &["def f(n: Nat, m: Nat, e: At(n, pick(m))) -> Nat => match e | on(_) => 1 end;"],
    );
    assert_told_apart(
        "def f(n: Nat, e: Ta(pick(n), n)) -> Nat => match e | on(m) => m end;",
        &["def f(n: Nat, m: Nat, e: Ta(pick(m), n)) -> Nat => match e | on(_) => 1 end;"],
    );
    assert_told_apart(
        "def f(p: {Nat, Nat}, e: Tri(p.0, p.1, p.0 + p.1)) -> Nat => match e | sum(a, _) => a end;",
        &[
            "def f(p: {Nat, Nat}, e: Tri(p.0, p.1, p.0 + p.1 + 1)) -> Nat => match e | sum(a, _) => a end;",
        ],
    );
    assert_told_apart(
        "def f(p: {Nat, Nat}, e: Tir(p.0 + p.1, p.0, p.1)) -> Nat => match e | sum(a, _) => a end;",
        &[
            "def f(p: {Nat, Nat}, e: Tir(p.0 + p.1 + 1, p.0, p.1)) -> Nat => match e | sum(a, _) => a end;",
        ],
    );
}

/// What an arm around a match says is kept in an arm inside that would hide it: where the inner case makes two calls one, each of which an arm says something of, and where it says of a call what an outer arm named.
#[test]
fn an_outer_arms_equation_is_kept_where_an_inner_case_hides_it() {
    assert_told_apart(
        "def f(g: (Nat) -> Nat, n: Nat, m: Nat, e: Eq()(n, m)) -> Nat => match g(n) | 0 => 0 | u + 1 => match g(m) | 0 => 0 | v + 1 => match e | refl() => let _: Eq()(g(m), u + 1) = prove(); 1 end end end;",
        &[
            "def f(g: (Nat) -> Nat, n: Nat, m: Nat, e: Eq()(n, m)) -> Nat => match g(n) | 0 => 0 | u + 1 => match g(m) | 0 => 0 | v + 1 => match e | refl() => let _: Eq()(g(m), u + 2) = prove(); 1 end end end;",
        ],
    );
    assert_told_apart(
        "def f(h: (Nat) -> Option(Nat), n: Nat, m: Nat, e: Eq()(n, m)) -> Nat => match h(n) | none() => 0 | some(u) => match h(m) | none() => 0 | some(v) => match e | refl() => let _: Eq()(Option/some(u), Option/some(v)) = prove(); 1 end end end;",
        &[
            "def f(h: (Nat) -> Option(Nat), n: Nat, m: Nat, e: Eq()(n, m)) -> Nat => match h(n) | none() => 0 | some(u) => match h(m) | none() => 0 | some(v) => match e | refl() => let _: Eq()(Option/some(u), Option/some(v + 1)) = prove(); 1 end end end;",
        ],
    );
    assert_told_apart(
        "def f(g: (Nat) -> Nat, n: Nat, h: (Nat) -> Same(g(n), 1)) -> Nat => match g(n) | 0 => 0 | m + 1 => match h(0) | same(a) => let _: Eq()(m, 0) = prove(); 1 end end;",
        &[
            "def f(g: (Nat) -> Nat, n: Nat, h: (Nat) -> Same(g(n), 1)) -> Nat => match g(n) | 0 => 0 | m + 1 => match h(0) | same(a) => let _: Eq()(m, 1) = prove(); 1 end end;",
        ],
    );
}

/// What an arm says is written again above a match on a value of an indexed family, and a refusal tells it by the arm alone: a guard taken or failed, a key passed and a constructor matched. It names no hypothesis there, where the program has none, as it names none where the match is on a list. A hypothesis under `_` is one the program has, and is told.
#[test]
fn a_refusal_names_no_line_a_match_wrote_above_itself() {
    let arms = [
        "match v | nil() => 0 | cons(_, _) => told(List/length(xs) < 4) end",
        "match xs | [] => 0 | [_, .._] => told(List/length(xs) < 4) end",
    ];
    for arm in arms {
        for around in [
            format!("match List/length(xs) < 5 | true => {arm} | false => 0 end"),
            format!("match List/length(xs) < 3 | true => 0 | false => {arm} end"),
            format!("match List/length(xs) | 0 => 0 | 5 => 0 | _ => {arm} end"),
            format!("match o(List/length(xs)) | some(_) => {arm} | none() => 0 end"),
        ] {
            let refusal = |also: &str| {
                error(&over_families(&format!(
                    "def f(xs: List(Nat), v: Vect(List/length(xs)), o: (Nat) -> Option(Nat){also}) -> Nat => {around};"
                )))
            };
            let report = refusal("");
            assert!(
                report.contains("undischarged bound") && !report.contains("a hypothesis"),
                "`{around}`: {report}"
            );
            let report = refusal(", _: Holds(List/length(xs) < 9)");
            assert!(report.contains("a hypothesis: `"), "`{around}`: {report}");
        }
    }
}

/// The names `declared` is elaborated with above its matches, each a `let` its author did not write.
fn names_above(declared: &str) -> usize {
    let text = core_elab(&over_families(declared));
    let (_, after) = text
        .split_once("def /f:")
        .expect("the program declares `f`, and nothing after it");

    after
        .split("let x")
        .skip(1)
        .filter(|rest| rest.starts_with(|next: char| next.is_ascii_digit()))
        .count()
}

/// A match no proof of which reads a name of its scrutinee is elaborated with none: not where a hole of an arm was open with the name in its scope, not where the index is a type, whose equation would be of two types, and not in a recursion on the scrutinee's own part. Where a proof does, the name is there, for a proof found after the match was built as for one found within it.
#[test]
fn a_match_names_its_scrutinee_only_where_a_proof_reads_the_name() {
    let late = |tag: &str| {
        format!(
            "induct Tag: (Nat) -> pub Type | tag(i: Nat): (i) end def any(@i: Nat) -> Tag(i) => Tag/tag(i); def pair(@i: Nat, t: Tag(i), u: Tag(i)) -> Nat => 0; def need(@i: Nat, xs: List(Nat), t: Tag(i), @ok: Holds(i < List/length(xs))) -> Nat => List/get(xs, i); def f(xs: List(Nat), v: Vect(List/length(xs))) -> Nat => let t = any(); let r = match v | nil() => 0 | cons(k, _) => need(xs, t) end; r + pair(t, Tag/tag({tag}));"
        )
    };
    for unread in [
        "def f(n: Nat, v: Vect(n)) -> Nat => match v | nil() => 0 | cons(k, _) => k end;",
        "def f(n: Nat, v: Vect(n)) -> Nat => match v | nil() => 0 | cons(k, _) => List/get([1, 2, 3], 1) end;",
        "def f(n: Nat, v: Vect(n)) -> Nat => match v | nil() => 0 | cons(k, r) => f(k, r) + 1 end;",
        "induct Code: pub Type | code(A: Type) end def El(c: Code) -> Type => match c | code(A) => A end; induct Both: (A: Type, B: Type) -> pub Type | both(c: Code): (Nat, El(c)) end def f(a: Type, x: a, e: Both(a, a)) -> Nat => match e | both(c) => x end;",
    ] {
        assert_eq!(typecheck(&over_families(unread)), Ok(()), "`{unread}`");
        assert_eq!(names_above(unread), 0, "`{unread}`");
    }
    for read in [
        "def f(xs: List(Nat), v: Vect(List/length(xs))) -> Nat => match v | nil() => 0 | cons(k, _) => List/get(xs, k) end;",
        &late("0"),
    ] {
        assert!(names_above(read) > 0, "`{read}`");
    }
    assert_told_apart(&late("0"), &[&late("1")]);
}

// A match at an index its author states says nothing of it where no arm reads it, so it is the one a function of any index holds. An arm that hands on what only the index types is another: it holds what says so, and the function's holds nothing.
#[test]
fn a_match_at_a_stated_index_is_the_one_a_function_of_any_index_holds() {
    let over = |claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
            def head(n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, x, _) => x end;
            def next(n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, x, _) => x + 1 end;
            def length(n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(k, _, r) => length(k, r) + 1 end;
            def cast(P: (Nat) -> Type, x: Nat, y: Nat, e: Eq()(x, y), h: P(x)) -> P(y) => match e | refl() => h end;
            def held(${claim}) => Eq/refl();
            /std/print("ok")
            "#,
            claim
        )
    };
    let one = |call: &str, arm: &str| {
        fill!(
            "k: Nat, v: Vec(k + 1), g: (n: Nat) -> Vec(n + 1)) -> Eq()(${call}, match ${on} | nil() => 0 | cons(k, x, r) => ${arm} end",
            call,
            on = if call.contains("g(k)") { "g(k)" } else { "v" },
            arm
        )
    };

    for (call, arm, other) in [
        ("head(k + 1, v)", "x", "x + 1"),
        ("next(k + 1, v)", "x + 1", "x"),
        ("length(k + 1, v)", "length(k, r) + 1", "length(k, r)"),
        ("head(k + 1, g(k))", "x", "x + 1"),
    ] {
        assert_eq!(run(&over(&one(call, arm))), b"ok", "{call}");
        let refusal = error(&over(&one(call, other)));
        assert!(refusal.starts_with("type mismatch"), "{call}\n{refusal}");
    }

    let moved = |cast_: &str, scope: &str| {
        fill!(
            "P: (Nat) -> Type, k: Nat, m: Nat, ${scope}) -> Eq()(${cast_}, match e | refl() => h end",
            cast_,
            scope
        )
    };
    let scope = "e: Eq()(k + 1, m + 1), h: P(k + 1), o: P(k + 1)";
    assert_eq!(
        run(&over(&moved("cast(P, k + 1, m + 1, e, h)", scope))),
        b"ok"
    );
    let refusal = error(&over(&moved("cast(P, k + 1, m + 1, e, o)", scope)));
    assert!(refusal.starts_with("type mismatch"), "{refusal}");
}

// An arm read again without what stood around it is what is written, and not the arm as it was finished there: the match on `f` states its equation at `(k, k)`, which the match on `e` around it had made `(a + 1, a + 1)`.
#[test]
fn an_arm_written_without_its_steps_says_nothing_they_solved() {
    for written in [
        "match e | refl() => match f | refl() => 0 end end",
        "match f | refl() => match e | refl() => 0 end end",
        "match e | refl() => match f | refl() => match e | refl() => 0 end end end",
        "match e | refl() => match f | refl() => k end end",
        "match e | refl() => match f | refl() => let _: Eq()(b, k) = Eq/refl(); 0 end end",
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Eq}
            def f(k: Nat, a: Nat, b: Nat, e: Eq()((a + 1, b), (k, k)), c: Nat, d: Nat, f: Eq()((c + 1, d), (k, k))) -> Nat => ${written};
            /std/print("ok")
            "#,
            written
        );

        assert_eq!(run(&source), b"ok", "{written}");
    }
}

// Each arm hands on the rest of its vector at the index the next is matched at, which only a step says. A step's proof is a variable where it is matched on, so no arm around holds an equation of it for what stands beneath to be asked of: twelve matches, one in another, were checked for a hundred times what four are.
#[test]
fn matches_that_each_need_a_step_are_checked_one_inside_another() {
    let nested = |depth: usize| {
        let body = (0..depth).rev().fold(format!("v{depth}"), |body, at| {
            fill!(
                "match v${at} | cons(_, _, r) => let v${next}: Vec(k + ${left}) = r; ${body} end",
                at,
                next = at + 1,
                left = depth - at - 1,
                body
            )
        });

        fill!(
            r#"
            use /std/{Nat}
            induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
            pub def f(k: Nat, v0: Vec(k + ${depth})) -> Vec(k + 0) => ${body};
            /std/print("ok")
            "#,
            depth,
            body
        )
    };

    typecheck_within(40_000, &nested(12)).expect("twelve matches fit what four took");
}

/// A function is its own body at any index an author states: what the arm leaves unsaid, the length `length(r)` is asked at, is the payload's own in the one and in the other, whatever the index says that length is.
#[test]
fn a_function_is_its_body_at_an_index_an_author_states() {
    for index in ["k + 1", "k + 2", "3", "g(k) + 1", "2 * k + 1", "j + k + 1"] {
        let over = |stated: &str| {
            fill!(
                r#"
                use /std/{Nat, Eq}
                induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
                def length(@n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, _, r) => length(r) + 1 end;
                def held(g: (Nat) -> Nat, j: Nat, k: Nat, v: Vec(${index})) ->
                    Eq()(length(v), match v | nil() => 0 | cons(_, _, r) => ${stated} end) => Eq/refl();
                /std/print("ok")
                "#,
                index,
                stated
            )
        };

        assert_eq!(run(&over("length(r) + 1")), b"ok", "{index}");
        let refusal = error(&over("length(r) + 2"));
        assert!(refusal.starts_with("type mismatch"), "{index}\n{refusal}");
    }
}

/// As for one length, for two that one equation would make one, and for a match beneath a match.
#[test]
fn a_function_of_two_lengths_is_its_body_too() {
    for (call, body, two) in [
        (
            "add(v, w)",
            "nil() => length(w) | cons(_, x, r) => add(r, w) + x",
            "j + 1",
        ),
        (
            "drop(v)",
            "nil() => 0 | cons(_, _, r) => match r | nil() => 1 | cons(_, _, s) => length(s) + 2 end",
            "k",
        ),
    ] {
        let program = fill!(
            r#"
            use /std/{Nat, Eq}
            induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
            def length(@n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, _, r) => length(r) + 1 end;
            def add(@n: Nat, @m: Nat, v: Vec(n), w: Vec(m)) -> Nat =>
                match v | nil() => length(w) | cons(_, x, r) => add(r, w) + x end;
            def drop(@n: Nat, v: Vec(n)) -> Nat =>
                match v
                | nil() => 0
                | cons(_, _, r) => match r | nil() => 1 | cons(_, _, s) => length(s) + 2 end
                end;
            def held(j: Nat, k: Nat, v: Vec(k + 3), w: Vec(${two})) -> Eq()(${call}, match v | ${body} end) => Eq/refl();
            /std/print("ok")
            "#,
            two,
            call,
            body
        );

        assert_eq!(run(&program), b"ok", "{call}");
    }
}

/// An arm is its function's own whatever part of it is left unsaid, the payload's length being written there as the arm's steps say it: the type of a `let`, a function's domain, a match's goal, a witness, a hidden argument beside one its author states, what a structure's literal and a list are at, and the hidden parameter of a type or field of a structure.
#[test]
fn an_arm_is_its_functions_own_whatever_it_leaves_unsaid() {
    for arm in [
        "let s = r; length(s) + 1",
        "let s = r; let t = s; length(t) + length(s)",
        "let g = (w) => length(w) + 1; g(r)",
        "let s = r; match s | nil() => 1 | cons(_, _, t) => length(t) + 2 end",
        "keep(length(r), match length(r) == 0 | true => Eq/refl() | false => Eq/refl() end)",
        "Str/length(Show/show(r))",
        "tagged(@7, r)",
        "both(r, [r])",
        "within(Held { it = r })",
        "opened(Packed { v = r })",
        "List/length([r, ..[r]])",
        "given(Eq()(r, r), Eq/refl())",
    ] {
        let over = |stated: &str| {
            fill!(
                r#"
                use /std/{Nat, Str, Show, List, Eq}
                induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
                def length(@n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, _, r) => length(r) + 1 end;
                satisfy (@n: Nat) -> Show(Vec(n)) { show(v) => Nat/to_str(length(v)), }
                struct Held(A: Type): Type { it: A }
                struct Packed: Type { @n: Nat, v: Vec(n) }
                def keep(n: Nat, _same: Eq()(n, n)) -> Nat => n;
                def tagged(@m: Nat, @n: Nat, v: Vec(n)) -> Nat => length(v) + m;
                def both(@A: Type, @B: Type, _a: A, _b: B) -> Nat => 2;
                def within(@n: Nat, h: Held(Vec(n))) -> Nat => length(h.it);
                def opened(p: Packed) -> Nat => length(p.v);
                def given(P: Prop, _p: P) -> Nat => 3;
                def own(@n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, _, r) => ${arm} end;
                def held(k: Nat, v: Vec(k + 2)) ->
                    Eq()(own(v), match v | nil() => 0 | cons(_, _, r) => ${stated} end) => Eq/refl();
                /std/print("ok")
                "#,
                arm,
                stated
            )
        };

        assert_eq!(run(&over(arm)), b"ok", "{arm}");
        let refusal = error(&over("length(r) + 3"));
        assert!(refusal.starts_with("type mismatch"), "{arm}\n{refusal}");
    }
}

/// The goal of a match in an arm is no goal the arm's steps said, where the arm is written without them: a proof of a payload's length is a proof of it at the length the arm knows it by.
#[test]
fn a_goal_in_an_arm_is_said_by_what_stands_there() {
    for proof in [
        "match b | true => Eq/refl() | false => Eq/refl() end",
        "match b | true => same(r) | false => same(r) end",
    ] {
        for (index, arm) in [
            ("k + 2", "keep(length(r), ${proof})"),
            ("k + 2", "let e = ${proof}; keep(length(r), e)"),
            ("3", "keep(length(r), ${proof})"),
        ] {
            let program = fill!(
                r#"
                use /std/{Nat, Bool, Eq}
                induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
                def length(@n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, _, r) => length(r) + 1 end;
                def same(@n: Nat, v: Vec(n)) -> Eq()(length(v), length(v)) => Eq/refl();
                def keep(n: Nat, _same: Eq()(n, n)) -> Nat => n;
                pub def f(k: Nat, b: Bool, v: Vec(${index})) -> Nat =>
                    match v | nil() => 0 | cons(_, _, r) => ${arm} end;
                /std/print("ok")
                "#,
                index,
                arm = arm.replace("${proof}", proof)
            );

            assert_eq!(run(&program), b"ok", "{index}: {arm}, {proof}");
        }
    }
}

/// A goal elaboration wrote in an arm is read again where the arm is written without its steps, though no part its author left out holds it: the payload `q` it is the type of was assumed at what a step solved.
#[test]
fn a_goal_a_payload_gives_is_one_where_the_arm_stands() {
    for index in ["3", "k + 1", "k + 2", "h(k) + 1"] {
        for arm in [
            "match (match b | true => q | false => q end) | refl() => 1 end",
            "g(match b | true => q | false => q end)",
        ] {
            let program = fill!(
                r#"
                use /std/{Nat, Bool, Eq}
                induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
                def length(n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(k, _, r) => length(k, r) + 1 end;
                induct Box: (Nat) -> pub Type
                | box(k: Nat, r: Vec(k), q: Eq()(length(k, r), length(k, r)), g: (Eq()(length(k, r), length(k, r))) -> Nat): (k + 1)
                end
                pub def f(h: (Nat) -> Nat, k: Nat, b: Bool, x: Box(${index})) -> Nat =>
                    match x | box(_, _, q, g) => ${arm} end;
                /std/print("ok")
                "#,
                index,
                arm
            );

            assert_eq!(run(&program), b"ok", "{index}: {arm}");
        }
    }
}

/// An arm written without its steps is the arm its author wrote, whatever its type forgets: `Slot` answers by the first of two numbers, so `make((0, 7), 0)` is a `Slot((0, 2))` as well, and `told` at the one answers two where at the other it answers seven.
#[test]
fn an_arm_answers_what_its_author_wrote_whatever_its_type_forgets() {
    for (index, own, called) in [
        ("3", "2", "(n) => n, 1"),
        ("k + 2", "k + 1", "(n) => n, 1"),
        ("h(k) + 1", "h(k)", "(n) => n + 1, 1"),
    ] {
        for arm in [
            "length(r) + told(@(0, ${own}), make((0, 7), 0))",
            "let y: Slot((0, ${own})) = make((0, 7), 0); length(r) + told(y)",
            "let g = (y: Slot((0, ${own}))) => told(y); length(r) + g(make((0, 7), 0))",
        ] {
            let program = fill!(
                r#"
                use /std/{Nat, Bool}
                induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
                def length(@n: Nat, v: Vec(n)) -> Nat => match v | nil() => 0 | cons(_, _, r) => length(r) + 1 end;
                def Slot(p: {Nat, Nat}) -> Type => match p.0 | 0 => Nat | _ + 1 => Bool end;
                def make(p: {Nat, Nat}, s: Slot(p)) -> Slot(p) => s;
                def told(@p: {Nat, Nat}, _s: Slot(p)) -> Nat => p.1;
                def f(h: (Nat) -> Nat, k: Nat, v: Vec(${index})) -> Nat =>
                    match v | nil() => 0 | cons(_, _, r) => ${arm} end;
                /std/print(Nat/to_str(f(${called}, Vec/cons(2, 0, Vec/cons(1, 0, Vec/cons(0, 0, Vec/nil()))))))
                "#,
                index,
                called,
                arm = arm.replace("${own}", own)
            );

            assert_eq!(run(&program), b"4", "{index}: {arm}");
        }
    }
}

/// The type an arm gives a `let` around it is said by what the arm solved, the case's own names being out of its scope.
#[test]
fn a_type_an_arm_gives_is_said_by_what_the_arm_solved() {
    let over = |answer: &str| {
        fill!(
            r#"
            use /std/{Nat}
            induct Vec: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, x: Nat, r: Vec(k)): (k + 1) end
            def f(k: Nat, v: Vec(k + 2)) -> Vec(${answer}) =>
                let rest = (w: Vec(k + 2)) => match w | cons(_, _, r) => r end;
                rest(v);
            /std/print("ok")
            "#,
            answer
        )
    };

    assert_eq!(run(&over("k + 1")), b"ok");
    let refusal = error(&over("k"));
    assert!(refusal.starts_with("type mismatch"), "{refusal}");
}

/// A call and its index name one local, and a payload is of what stands under a constructor there: what a typed interpreter with a substitution in its types writes at every application. The arm holds the call to its case, and what the index says of the payload names no call of it.
#[test]
fn a_payload_is_at_the_type_its_calls_index_says() {
    for (call, answer, other) in [
        ("run(s)", "put(b, s)", "put(a, s)"),
        ("made(a, b, s)", "put(b, s)", "put(a, s)"),
        ("deep(n)", "at(n + 1)", "at(n)"),
        ("of(n, at)", "at(n + 1)", "at(n)"),
        ("closed(n)", "level(n + 1)", "level(n)"),
    ] {
        let over = |answer: &str| {
            fill!(
                r#"
                use /std/{Nat}
                induct Ty: Type | base() | arrow(Ty, Ty) end
                induct Val: (Ty) -> Type | unit(): (Ty/base()) | clo(a: Ty, b: Ty, body: Val(b)): (Ty/arrow(a, b)) end
                def put(t: Ty, s: Ty) -> Ty => match t | base() => s | arrow(a, b) => Ty/arrow(put(a, s), put(b, s)) end;
                def some(t: Ty) -> Val(t) => match t | base() => Val/unit() | arrow(a, b) => Val/clo(a, b, some(b)) end;
                def made(a: Ty, b: Ty, s: Ty) -> Val(put(Ty/arrow(a, b), s)) => some(put(Ty/arrow(a, b), s));
                def of(n: Nat, at: (Nat) -> Ty) -> Val(Ty/arrow(at(n), at(n + 1))) => some(Ty/arrow(at(n), at(n + 1)));
                def level(n: Nat) -> Ty => match n | 0 => Ty/base() | i + 1 => Ty/arrow(Ty/base(), level(i)) end;
                def closed(n: Nat) -> Val(Ty/arrow(level(n), level(n + 1))) => some(Ty/arrow(level(n), level(n + 1)));
                def opened(
                    a: Ty, b: Ty, s: Ty, run: (t: Ty) -> Val(put(Ty/arrow(a, b), t)),
                    n: Nat, at: (Nat) -> Ty, deep: (n: Nat) -> Val(Ty/arrow(at(n), at(n + 1))),
                ) -> Val(${answer}) =>
                    match ${call} | clo(_, _, body) => body end;
                /std/print("ok")
                "#,
                call,
                answer
            )
        };

        assert_eq!(run(&over(answer)), b"ok", "{call}");
        let refusal = error(&over(other));
        assert!(refusal.starts_with("type mismatch"), "{call}\n{refusal}");
    }
}

/// What is known of a call is read in the arm at its case, beside a payload the arm names at the type its index says.
#[test]
fn a_fact_of_a_call_is_read_beside_its_payload() {
    let over = |stated: &str| {
        fill!(
            r#"
            use /std/{Nat}
            induct Ty: pub Type | base() | arrow(a: Ty, b: Ty) end
            induct Tm: (Ty) -> pub Type | lam(a: Ty, b: Ty, body: Tm(b)): (Ty/arrow(a, b)) end
            def opened(
                P: (t: Ty, Tm(t)) -> Type, at: (Nat) -> Ty, g: (n: Nat) -> Tm(Ty/arrow(at(n), at(n + 1))),
                n: Nat, h: P(Ty/arrow(at(n), at(n + 1)), g(n)), used: (Tm(at(n + 1))) -> Nat,
            ) -> Nat =>
                match g(n) | lam(a, b, body) => let _: P(Ty/arrow(a, b), ${stated}) = h; used(body) end;
            /std/print("ok")
            "#,
            stated
        )
    };

    assert_eq!(run(&over("Tm/lam(a, b, body)")), b"ok");
    let refusal = error(&over("g(n + 1)"));
    assert!(refusal.starts_with("type mismatch"), "{refusal}");
}

/// A scrutinee that is a call is called once, whether or not a proof of an arm reads what it was declared at.
#[test]
fn a_call_matched_on_is_made_once() {
    for arm in ["List/get(xs, k)", "k"] {
        let program = closing_with(
            &format!(
                "def f(xs: List(Nat), w: (Nat) -> Vect(List/length(xs))) -> Nat => match w(7) | nil() => 0 | cons(k, _) => {arm} end;"
            ),
            "/std/print(Nat/to_str(f([4], (_) => Vect/cons(0, Vect/nil()))))",
        );
        let program = anf(&program).to_string();

        assert_eq!(program.matches("(7)").count(), 1, "{program}");
    }
}

/// Nothing a proof reads runs: the index is a call the emitted program holds no trace of.
#[test]
fn an_index_a_proof_reads_is_never_computed() {
    let program = |size: &str| {
        closing_with(
            &format!(
                "def dear(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => dear(m) + 1 end; def size(n: Nat, v: Vect(dear(n))) -> Nat => match v | nil() => 0 | cons(k, _) => {size} end;"
            ),
            "/std/print(Nat/to_str(size(1, Vect/cons(0, Vect/nil()))))",
        )
    };
    let stated = anf(&program("let _: Eq()(dear(n), k + 1) = prove(); k + 1")).to_string();
    let computed = anf(&program("dear(n)")).to_string();

    assert!(!stated.contains("dear"), "{stated}");
    assert!(computed.contains("dear"), "{computed}");
}

/// `f(n)` equal to `n` is matched on as `n` equal to `f(n)`, which an arm reads: `refl()` then proves what the lemma says of `f(n)`, at a number and at a type that is none, and nothing of another variable.
#[test]
fn a_match_on_a_lemma_that_undoes_itself_reads_the_call_as_its_argument() {
    for (type_, claim, other) in [
        ("Nat", "Eq()(f(n) + 1, n + 1)", "Eq()(f(n) + 1, m + 1)"),
        (
            "Two",
            "Eq()(Option/some(f(n)), Option/some(n))",
            "Eq()(Option/some(f(n)), Option/some(m))",
        ),
    ] {
        for proof in ["Eq/refl()", "prove()"] {
            let program = |claim: &str| {
                over_families(&format!(
                    "def undone(f: ({type_}) -> {type_}, n: {type_}, m: {type_}, e: Eq()(f(n), n)) -> {claim} => match e | refl() => {proof} end;"
                ))
            };
            assert_eq!(typecheck(&program(claim)), Ok(()), "`{claim}` by `{proof}`");
            assert!(
                typecheck(&program(other)).is_err(),
                "`{other}` by `{proof}`"
            );
        }
    }
}

/// A match whose goal does not name what is replaced stays as it is written: a value at `P(f(n))` is handed back at `P(n)`.
#[test]
fn a_match_on_an_equation_stays_as_it_is_where_the_goal_names_no_call() {
    let program = |to: &str| {
        over_families(&format!(
            "def back(P: (Nat) -> Type, f: (Nat) -> Nat, n: Nat, m: Nat, e: Eq()(f(n), n), h: P(f(n))) -> P({to}) => match e | refl() => h end;"
        ))
    };

    assert_eq!(typecheck(&program("n")), Ok(()));
    assert!(typecheck(&program("m")).is_err());
}

/// An induction reads what it says of the smaller number where it matches on its own call: the proof of the arm names what the call came to, and the match stands on the call as it is written.
#[test]
fn an_induction_matches_on_its_own_call() {
    let same = |claim: &str, first: &str| {
        over_families(&format!(
            "def again(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => again(m) + 1 end; def same(n: Nat) -> Eq()(again(n), {claim}) => match n | 0 => {first} | m + 1 => match same(m) | refl() => prove() end end;"
        ))
    };

    assert_eq!(typecheck(&same("n", "Eq/refl()")), Ok(()));
    assert!(error(&same("n + 1", "prove()")).contains("undischarged bound"));
}

/// A value carried along a lemma that undoes itself is the value alone when the program runs: what the lemma says of `f(n)` is never computed.
#[test]
fn a_value_moved_along_a_lemma_that_undoes_itself_runs_no_call() {
    let program = |moved: &str| {
        closing_with(
            &format!(
                "def dear(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => dear(m) + 1 end; def same(n: Nat) -> Eq()(dear(n), n) => match n | 0 => Eq/refl() | m + 1 => match same(m) | refl() => prove() end end; def moved(P: (Nat) -> Type, n: Nat, h: P(n)) -> P(dear(n)) => match same(n) | refl() => h end; def shown(n: Nat) -> Nat => {moved};"
            ),
            "/std/print(Nat/to_str(shown(3)))",
        )
    };
    let carried = anf(&program("moved((_) => Nat, n, n)")).to_string();
    let computed = anf(&program("dear(n)")).to_string();

    assert!(!carried.contains("dear"), "{carried}");
    assert!(computed.contains("dear"), "{computed}");
}

/// `body` in the arm `cons(k, _)` of a match on `v`, whose index is a call, under `r`, a fact about `v`, and `w`, a value of a type that names it, with `h`, which takes that fact, and `other`, which takes another claim of `v`; `result` is the type the match answers, and `nil` its other arm.
fn beside_a_fact(result: &str, nil: &str, body: &str) -> String {
    over_families(&format!(
        "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, v: Vect(List/length(xs)), r: Eq()(g(xs, v), 0), w: Vect(g(xs, v)), h: (Eq()(g(xs, v), 0)) -> Nat, other: (Eq()(g(xs, v), 1)) -> Nat) -> {result} => match v | nil() => {nil} | cons(k, _) => {body} end;"
    ))
}

/// A value is matched again in an arm on it, whatever its index holds: a type, a call, a quotient, a function, two of them. The second arm's names are the first's, `z` read at either, and a third match reads as the second does. Beside each, the arm that reads its name at another type.
#[test]
fn a_value_is_matched_again_at_an_index_its_constructor_computes() {
    for (payload, given, at) in [
        ("Type", "", "Nat"),
        ("Type", "", "List(Nat)"),
        ("Type", "h: (Nat) -> Type, ", "h(2)"),
        ("Nat", "h: (Nat) -> Nat, ", "h(2)"),
        ("Nat", "n: Nat, ", "n / 2"),
        ("(Nat) -> Nat", "", "(n) => n + 1"),
    ] {
        let source = |claim: &str| {
            fill!(
                r#"
                use /std/{Io, Nat, Eq, List}
                induct Code: pub Type | code(a: ${payload}) end
                induct On: (Code) -> pub Type | on(b: ${payload}): (Code/code(b)) end
                pub def f(${given}x: On(Code/code(${at}))) -> Nat =>
                    match x | on(a) => match x | on(b) => match x | on(c) =>
                        let _: ${claim} = Eq/refl();
                        1
                    end end end;
                Io/pure(())
                "#,
                payload,
                given,
                at,
                claim
            )
        };
        let one = format!("Eq(@{payload})(a, b)");
        let known = format!("Eq(@{payload})(c, {at})");
        for claim in [&one, &known] {
            assert_eq!(typecheck(&source(claim)), Ok(()), "{claim}");
        }
        let refusal = error(&source("Eq()(1, 2)"));
        assert!(refusal.starts_with("type mismatch"), "{refusal}");
    }
}

/// Two families with a payload their index states and one it does not, of one constructor and of two.
const STATED_IN_PART: &str = r#"
    use /std/{Io, Nat, Eq}
    induct Code: pub Type | code(a: Nat) end
    induct On: (Code) -> pub Type | on(b: Nat, w: Nat): (Code/code(b)) end
    induct Two: (Code) -> pub Type
    | one(b: Nat, w: Nat): (Code/code(b))
    | two(c: Nat): (Code/code(c))
    end
"#;

/// What an arm learns of a value is kept where the value is matched again: the parts no index states, that it is of no other case, and, in an arm of another case that its author writes, what that case's index says.
#[test]
fn a_value_matched_again_is_the_case_it_is_known_at() {
    let again = |arms: &str| {
        format!(
            "{STATED_IN_PART}
            pub def f(n: Nat, x: Two(Code/code(n))) -> Nat =>
                match x | two(_) => 0 | one(_, u) => match x {arms} end end;
            Io/pure(())"
        )
    };
    for arms in [
        "| one(_, w) => let _: Eq()(u, w) = Eq/refl(); w",
        "| one(_, w) => w | two(c) => let _: Eq()(c, n) = Eq/refl(); c",
    ] {
        assert_eq!(typecheck(&again(arms)), Ok(()), "{arms}");
    }
    let refusal = error(&again("| one(b, _) => let _: Eq()(u, b) = Eq/refl(); b"));
    assert!(refusal.starts_with("type mismatch"), "{refusal}");
}

/// What the two tests below match over: a recursion no checker unfolds, one shown to end, and a pair an arm of a match on `m` reads a number in.
const LED_BACK: &str = r#"
    use /std/{Io, Nat, Eq}
    induct Wrap: pub Type | wrap(n: Nat) end
    pub def unwrap(w: Wrap) -> Nat => match w | wrap(n) => n end;
    pub def spin(n: Nat) -> Nat => match n | 0 => spin(1) | k + 1 => spin(k) end;
    pub def test(n: Nat) -> Nat => match n | 0 => 5 | k + 1 => k end;
    pub def pred(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
    pub def pick(m: Nat, n: Nat) -> {Nat, Nat} =>
        match m | 0 => (pred(n), 0) | _ => (0, 0) end;
"#;

/// A proof matched on is checked where its author wrote it and nowhere else, however many steps its equation comes to. The first solves `b` to a term that is read back to `b` by what the arm around says of the call, so `Eq/refl()` written again past it would be checked of what `b` came to, and prove nothing. The call names no local in the first program, is one an arm around opened in the second, and in the third the way back shows only once `hidden` is computed. What the second equation says is known in each, and nothing else.
#[test]
fn a_proof_matched_is_checked_where_it_was_written() {
    let closed = |side: &str, claim: &str| {
        format!(
            "{LED_BACK}
            pub def hidden(m: Nat) -> {{Nat, Nat}} =>
                match m | 0 => (pred(spin(3)), 0) | _ => (0, 0) end;
            pub def f(
                m: Nat,
                e: (b: Nat, p: Eq()(spin(3), b + 1)) -> Eq()(({side}, 0), (b, m)),
            ) -> Nat =>
                match spin(3)
                | 0 => 0
                | b + 1 => match e(b, Eq/refl()) | refl() => {claim} 0 end
                end;
            Io/pure(())"
        )
    };
    let opened = |claim: &str| {
        format!(
            "{LED_BACK}
            pub def f(
                g: (Nat) -> Wrap,
                y: Nat,
                m: Nat,
                e: (x: Nat, b: Nat, p: Eq()(test(x), b + 1)) -> Eq()((pick(m, test(x)).0, 0), (b, m)),
            ) -> Nat =>
                match g(y)
                | wrap(x) =>
                    match test(unwrap(g(y)))
                    | 0 => 0
                    | b + 1 => match e(x, b, Eq/refl()) | refl() => {claim} 0 end
                    end
                end;
            Io/pure(())"
        )
    };
    let says = |number: usize| format!("let _: Eq()(m, {number}) = Eq/refl();");

    assert_eq!(typecheck(&closed("hidden(m).0", "")), Ok(()));
    let named_by_nobody = |claim: &str| closed("pick(m, spin(3)).0", claim);
    for program in [&named_by_nobody as &dyn Fn(&str) -> String, &opened] {
        assert_eq!(typecheck(&program(&says(0))), Ok(()));
        let refusal = error(&program(&says(1)));
        assert!(refusal.starts_with("type mismatch"), "{refusal}");
    }
}

/// An arm keeps what it says of a call where the number it named comes to be read through the call: `test(x)` is `b + 1`, `b` is solved to a term that reads `test(z)` in an arm of its own, and then `x` to `z`. So it is where the call names no local, and is one from the start. Neither says that the call is `b`.
#[test]
fn an_arm_keeps_what_it_says_of_a_call_its_number_is_read_through() {
    let later = |claimed: &str| {
        format!(
            "{LED_BACK}
            pub def f(m: Nat, x: Nat, z: Nat, e: (b: Nat) -> Eq()(pick(m, test(z)).0, b), k: Eq()(x, z)) -> Nat =>
                match test(x)
                | 0 => 0
                | b + 1 => match e(b) | refl() => match k | refl() =>
                    let _: Eq()(test(z), {claimed}) = Eq/refl();
                    0
                end end
                end;
            Io/pure(())"
        )
    };
    let closed = |claimed: &str| {
        format!(
            "{LED_BACK}
            pub def f(m: Nat, e: (b: Nat) -> Eq()(pick(m, spin(3)).0, b)) -> Nat =>
                match spin(3)
                | 0 => 0
                | b + 1 => match e(b) | refl() =>
                    let _: Eq()(spin(3), {claimed}) = Eq/refl();
                    0
                end
                end;
            Io/pure(())"
        )
    };

    for program in [&later as &dyn Fn(&str) -> String, &closed] {
        assert_eq!(typecheck(&program("b + 1")), Ok(()));
        let refusal = error(&program("b"));
        assert!(refusal.starts_with("type mismatch"), "{refusal}");
    }
}

/// A match on a value matched already is written as a function told the value's index, and a report of its arm names no equation of that function's, which is one of a term with itself once the arm has solved it. Nor does it name one a step is on, which is handed to a function too. A hypothesis its author names is told as it stands.
#[test]
fn a_report_names_no_equation_a_match_was_told() {
    let source = |given: &str| {
        format!(
            "{STATED_IN_PART}
            use /std/{{prove}}
            pub def f(h: (Nat) -> Nat, g: (Nat) -> Code, {given}x: On(Code/code(h(2)))) -> Nat =>
                match x | on(_, _) => match x | on(b, w) =>
                    let _: Eq()(b, h(3)) = prove();
                    w
                end end;
            Io/pure(())"
        )
    };
    let refusal = error(&source(""));
    assert!(refusal.starts_with("undischarged bound"), "{refusal}");
    assert!(!refusal.contains("not read"), "{refusal}");
    let refusal = error(&source("e: Eq()(Code/code(h(2)), g(1)), "));
    assert!(refusal.contains("a hypothesis, `e`"), "{refusal}");

    for (scope, matched) in [
        ("v: Vect(k + 1)", "match v | cons(j, _) => n / j end"),
        (
            "w: (n: Nat) -> Vect(n + 1)",
            "match w(k) | cons(j, _) => n / j end",
        ),
        (
            "m: Nat, e: Eq()((k, m), (n, k + 1))",
            "match e | refl() => n / k end",
        ),
    ] {
        let refusal = error(&over_families(&format!(
            "def f(k: Nat, n: Nat, {scope}) -> Nat => {matched};"
        )));
        assert!(refusal.starts_with("undischarged bound"), "{refusal}");
        assert!(!refusal.contains("a hypothesis"), "{refusal}");
    }
    let refusal = error(&over_families(
        "def f(k: Nat, m: Nat, e: Eq()(k, m), n: Nat) -> Nat => match e | refl() => n / k end;",
    ));
    assert!(refusal.contains("a hypothesis, `e`"), "{refusal}");
}

/// A goal over the value matched is one over the case in each arm, however the value is known and whatever its index computes: at first, matched already, or equated with a value written out. A proof of it at another part is refused.
#[test]
fn a_goal_over_a_value_is_one_over_its_case_however_the_value_is_known() {
    for index in ["n", "h(2)", "n / 2", "n + 1"] {
        for (known, equated) in [
            ("ARMS", ""),
            ("match x | on(_, _) => ARMS end", ""),
            ("let y = x; match y | on(_, _) => ARMS end", ""),
            (
                "match e | refl() => ARMS end",
                ", e: Eq()(x, On/on(INDEX, 5))",
            ),
        ] {
            let source = |part: &str| {
                let arms = format!("match x | on(b, w) => p(b, {part}) end");
                format!(
                    "{STATED_IN_PART}
                    pub def f(P: (c: Code, On(c)) -> Type,
                              p: (b: Nat, w: Nat) -> P(Code/code(b), On/on(b, w)),
                              h: (Nat) -> Nat, n: Nat, x: On(Code/code(INDEX)){equated})
                        -> P(Code/code(INDEX), x) =>
                        {known};
                    Io/pure(())"
                )
                .replace("ARMS", &arms)
                .replace("INDEX", index)
            };
            assert_eq!(typecheck(&source("w")), Ok(()), "{index}, {known}");
            let refusal = error(&source("w + 1"));
            assert!(refusal.starts_with("type mismatch"), "{refusal}");
        }
    }
}

/// The value a goal is over holds the variables of its own index, and one the case solves is solved in both: `n`, matched again where the other index is the call `h(3)`, which keeps the match standing.
#[test]
fn a_goal_over_a_value_is_met_where_the_case_solves_a_variable_of_it() {
    let source = |part: &str| {
        format!(
            "use /std/{{Io, Nat}}
            induct Pack: (Nat, Nat) -> pub Type | pack(n: Nat, v: Nat, w: Nat): (n, w) end
            pub def f(P: (a: Nat, b: Nat, x: Pack(a, b)) -> Type,
                      p: (k: Nat, v: Nat, w: Nat) -> P(k, w, Pack/pack(k, v, w)),
                      h: (Nat) -> Nat, n: Nat, x: Pack(n, h(3))) -> P(n, h(3), x) =>
                match x | pack(_, _, _) => match x | pack(k, v, w) => p(k, {part}, w) end end;
            Io/pure(())"
        )
    };
    assert_eq!(typecheck(&source("v")), Ok(()));
    let refusal = error(&source("w"));
    assert!(refusal.starts_with("type mismatch"), "{refusal}");
}

/// A recursion whose hidden argument its goal gives is on what its author's goal names, past a match that says what that is: `k`, less than the `k + 1` it was entered at, where `k` is `g(j)`, `j` or `j + 1` by an equation some step reads. The argument written is the same one, and another is of another type.
#[test]
fn a_recursion_is_on_what_its_goal_names_past_a_step() {
    let source = |equated: &str, argument: &str| {
        format!(
            "use /std/{{Io, Nat, Eq}}
            induct Down: (Nat) -> pub Type | none(): (0) | more(k: Nat, d: Down(k)): (k + 1) end
            pub def every(@n: Nat, g: (Nat) -> Nat, j: Nat, h: (k: Nat) -> Eq()({equated})) -> Down(n) =>
                match n
                | 0 => Down/none()
                | k + 1 => Down/more(k, match h(k) | refl() => every({argument}g, j, h) end)
                end;
            Io/pure(())"
        )
    };
    for equated in [
        "(k, 0), (g(j), 0)",
        "(k, 0), (j, 0)",
        "(j, 0), (k, 0)",
        "(k, 0), (j + 1, 0)",
    ] {
        for argument in ["", "@k, "] {
            assert_eq!(typecheck(&source(equated, argument)), Ok(()), "{equated}");
        }
        let refusal = error(&source(equated, "@(k + 1), "));
        assert!(refusal.starts_with("type mismatch"), "{equated}\n{refusal}");
    }
}

/// A call names a local where its match stands and may name none in an arm that solves the local: `mk(m)` is `mk(0)` where `m` is `0`. Its arms are told what their indices say all the same, and a goal over it is one over each case, though one of the two still stands on what `k` is.
#[test]
fn a_call_an_arm_closes_is_matched_as_one_no_arm_does() {
    let source = |zero: &str, more: &str| {
        format!(
            "use /std/{{Io, Nat, Eq}}
            induct Code: pub Type | code(a: Nat) end
            induct At: (Nat, Code) -> pub Type
            | zero(b: Nat): (0, Code/code(b))
            | more(k: Nat, b: Nat): (k + 1, Code/code(b))
            end
            def dbl(n: Nat) -> Nat => match n | 0 => 7 | _ + 1 => 9 end;
            def mk(m: Nat) -> At(m, Code/code(dbl(m))) =>
                match m
                | 0 => At/zero(dbl(0))
                | k + 1 => match k | 0 => At/more(0, dbl(1)) | j + 1 => At/more(j + 1, dbl(j + 2)) end
                end;
            pub def plain(m: Nat) -> Nat =>
                match mk(m)
                | zero(b) => let _: Eq()(b, {zero}) = Eq/refl(); b
                | more(k, b) => let _: Eq()(b, {more}) = Eq/refl(); b + k
                end;
            pub def over(P: (m: Nat, c: Code, At(m, c)) -> Type,
                         z: (b: Nat) -> P(0, Code/code(b), At/zero(b)),
                         s: (k: Nat, b: Nat) -> P(k + 1, Code/code(b), At/more(k, b)), m: Nat)
                -> P(m, Code/code(dbl(m)), mk(m)) =>
                match mk(m) | zero(b) => z(b) | more(k, b) => s(k, b) end;
            Io/pure(())"
        )
    };
    assert_eq!(typecheck(&source("dbl(0)", "dbl(k + 1)")), Ok(()));
    for (zero, more) in [("8", "9"), ("7", "8")] {
        let refusal = error(&source(zero, more));
        assert!(refusal.starts_with("type mismatch"), "{refusal}");
    }
}

/// A fact about the value matched is one in its arm too, though the case is at another type than the value was declared at: named, matched on, handed to a function or turned round, and so is a value of a type that names it. The certifier takes each, and nothing is proved of another value.
#[test]
fn a_fact_about_the_value_matched_is_one_in_its_arm() {
    for body in [
        "let t = r; 0",
        "let t = r; match t | refl() => 0 end",
        "match r | refl() => 0 end",
        "match Eq/sym(r) | refl() => 0 end",
        "h(r)",
        "let t = r; h(t)",
        "let t = w; 0",
        "match w | nil() => 0 | cons(j, _) => j end",
        "match k | 0 => h(r) | _ + 1 => let t = r; h(t) end",
    ] {
        assert_eq!(
            typecheck(&beside_a_fact("Nat", "0", body)),
            Ok(()),
            "`{body}`"
        );
    }
    for body in [
        "other(r)",
        "let t = r; other(t)",
        "other(prove())",
        "match k | 0 => 0 | _ + 1 => let t = r; other(t) end",
    ] {
        assert_eq!(
            typecheck(&beside_a_fact("Nat", "0", &body.replace("other", "h"))),
            Ok(()),
            "`{body}`, of the claim that holds"
        );
        assert!(
            typecheck(&beside_a_fact("Nat", "0", body)).is_err(),
            "`{body}`"
        );
    }
    for proof in [
        "Eq/sym(r)",
        "prove()",
        "match k | 0 => Eq/sym(r) | _ + 1 => prove() end",
    ] {
        let turned = beside_a_fact("Eq()(0, g(xs, v))", "Eq/sym(r)", proof);
        assert_eq!(typecheck(&turned), Ok(()), "`{proof}`");
    }
}

/// A match on such a fact hands a value along it where the goal names the value matched, whichever way round the fact is written. Along one whose other side is a number it is handed towards the call alone, which is what turning the equation round asks for.
#[test]
fn a_match_on_a_fact_about_the_value_matched_hands_a_value_along_it() {
    let program = |fact: &str, from: &str, to: &str| {
        over_families(&format!(
            "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, P: (Nat) -> Type, v: Vect(List/length(xs)), r: Eq()({fact}), z: P({from})) -> P({to}) => match v | nil() => match r | refl() => z end | cons(_, _) => match r | refl() => z end end;"
        ))
    };
    for fact in ["0, g(xs, v)", "g(xs, v), 0"] {
        assert_eq!(
            typecheck(&program(fact, "0", "g(xs, v)")),
            Ok(()),
            "`{fact}`"
        );
        for (from, to) in [
            ("0", "1"),
            ("1", "g(xs, v)"),
            ("g(xs, v)", "1"),
            ("g(xs, v)", "0"),
        ] {
            assert!(
                error(&program(fact, from, to)).starts_with("type mismatch"),
                "`{fact}`, from `{from}` to `{to}`"
            );
        }
    }
}

/// So is a fact that names the value through a `let` above the match, and one made in the arm of what that `let` binds.
#[test]
fn a_fact_that_names_the_value_through_a_let_is_one_in_its_arm() {
    let program = |body: &str| {
        over_families(&format!(
            "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, h: (m: Nat) -> Eq()(m, 0), v: Vect(List/length(xs))) -> Nat => let m = g(xs, v); let r = h(m); match v | nil() => 0 | cons(k, _) => {body} end;"
        ))
    };
    for body in [
        "let t = r; 0",
        "match r | refl() => 0 end",
        "match h(m) | refl() => 0 end",
    ] {
        assert_eq!(typecheck(&program(body)), Ok(()), "`{body}`");
    }
    assert!(typecheck(&program("let t: Eq()(m, 1) = r; 0")).is_err());
}

/// A claim about the value matched is carried along such a fact by `prove()`, to a number, to a variable, whichever way round the fact is written, and to another value of the type. The neighbour is refused, and so is the claim with no fact to carry it.
#[test]
fn a_claim_about_the_value_matched_is_carried_along_a_fact_of_it() {
    let program = |facts: &str, claim: &str| {
        over_families(&format!(
            "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, m: Nat, P: (Nat) -> Prop, Q: (Vect(List/length(xs))) -> Prop, v: Vect(List/length(xs)), w: Vect(List/length(xs)), {facts}) -> Nat => match v | nil() => 0 | cons(_, _) => let _: {claim} = prove(); 0 end;"
        ))
    };
    for (facts, claim) in [
        ("p: P(g(xs, v)), r: Eq()(g(xs, v), 0)", "P(0)"),
        ("p: P(g(xs, v)), r: Eq()(g(xs, v), m)", "P(m)"),
        ("p: P(g(xs, v)), r: Eq()(m, g(xs, v))", "P(m)"),
        ("r: Eq()(g(xs, v), m), p: P(g(xs, v))", "P(m)"),
        ("p: P(g(xs, v)), r: Eq()(g(xs, v), g(xs, w))", "P(g(xs, w))"),
        ("p: Q(v), r: Eq()(v, w)", "Q(w)"),
    ] {
        assert_eq!(
            typecheck(&program(facts, claim)),
            Ok(()),
            "`{claim}` from `{facts}`"
        );
    }
    for (facts, claim) in [
        ("p: P(g(xs, v)), r: Eq()(g(xs, v), 0)", "P(1)"),
        ("p: P(g(xs, v)), r: Eq()(g(xs, v), m)", "P(m + 1)"),
        ("p: P(g(xs, v)), r: Eq()(g(xs, w), m)", "P(m)"),
        ("p: P(g(xs, v))", "P(m)"),
        ("p: Q(v)", "Q(w)"),
    ] {
        let refusal = error(&program(facts, claim));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
            "`{claim}` from `{facts}`: {refusal}"
        );
    }
}

/// The same where another index of the value is solved by its case: the name that keeps the value's declared type is typed again too, and stands ahead of the facts that name it.
#[test]
fn a_claim_about_the_value_matched_is_carried_where_another_index_is_solved() {
    let program = |claim: &str| {
        over_families(&fill!(
            r#"
            induct Grid: (Nat, Nat) -> Type | none(): (0, 0) | some(a: Nat, b: Nat): (a + 1, b + 1) end
            def f(xs: List(Nat), n: Nat, g: (m: Nat, ys: List(Nat), Grid(m, List/length(ys))) -> Nat, P: (Nat) -> Prop, v: Grid(n, List/length(xs)), p: P(g(n, xs, v)), r: Eq()(g(n, xs, v), 0)) -> Nat =>
                match v | none() => let _: ${claim} = prove(); 0 | some(_, _) => 0 end;
            "#,
            claim
        ))
    };
    assert_eq!(typecheck(&program("P(0)")), Ok(()));

    let refusal = error(&program("P(1)"));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
        "{refusal}"
    );
}

/// A match on a fact about the value matched, where a variable or another reading of that value is its other side, would solve a variable by a term that has no type once the case is put for the value. It is refused as a mismatch of types, which is the program's to mend, and not as a fault of the compiler's. The fact carried by `Eq/subst` is the way round it.
#[test]
fn a_match_on_a_fact_no_case_can_be_put_in_is_refused_as_a_mismatch() {
    let program = |fact: &str, body: &str| {
        over_families(&format!(
            "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, m: Nat, P: (Nat) -> Prop, v: Vect(List/length(xs)), p: P(g(xs, v)), q: (P(m)) -> Nat, r: {fact}) -> Nat => match v | nil() => 0 | cons(k, _) => {body} end;"
        ))
    };
    for fact in [
        "Eq()(g(xs, v), m)",
        "Eq()(m, g(xs, v))",
        "Eq()(g(xs, v), g(xs, v))",
    ] {
        let refusal = error(&program(fact, "match r | refl() => 0 end"));
        assert!(
            refusal.contains("type mismatch") && !refusal.contains(DEFECT_LINE),
            "`{fact}`: {refusal}"
        );
    }
    assert_eq!(
        typecheck(&program("Eq()(g(xs, v), m)", "q(Eq/subst(P, r, p))")),
        Ok(())
    );
}

/// What an arm solves is judged once the type of what it solves is known, where a later line gives it: a match that stands then is accepted, as it is with the type written.
#[test]
fn a_solution_whose_type_is_open_is_judged_once_it_is_known() {
    for x in ["x", "x: Nat"] {
        let program = over_families(&fill!(
            r#"
            def pack(@A: Sort, a: A) -> {A: Sort, a: A} => (A, a);
            def f(n: Nat, e: Eq()(pack(n), pack((n, n)))) -> Nat =>
                let no = (${x}, same: Eq()(pack(x), pack((x, x)))) => match same | refl() => 0 end;
                no(n, e);
            "#,
            x
        ));
        assert_eq!(typecheck(&program), Ok(()), "`{x}`");
    }
}

/// A fact an arm does not re-type is one of the arm's still, over what the arm types again: `h` says what `g(s)` is beside the `s` and `g` the arm binds again behind it.
#[test]
fn a_claim_is_proved_from_a_fact_over_values_its_arm_types_again() {
    let program = |at: &str, body: &str| {
        over_families(&fill!(
            r#"
            induct Box: (Nat) -> pub Type | box(n: Nat): (n) end
            def f(n: Nat, s: Box(n), g: (Box(n)) -> Nat, P: (Nat) -> Prop, h: Eq()(g(s), 0), p: P(${at})) -> Nat => ${body};
            "#,
            at,
            body
        ))
    };
    let claimed = "let _: P(g(s)) = prove(); 0";
    let beneath = fill!("match n | 0 => 0 | k + 1 => ${claimed} end", claimed);
    for body in [claimed, beneath.as_str()] {
        assert_eq!(typecheck(&program("0", body)), Ok(()), "{body}");

        let refusal = error(&program("1", body));
        assert!(refusal.contains("undischarged bound"), "{body}: {refusal}");
    }
}

/// A call matched around is its case too, so an equation of it with a variable would solve the variable by a value at another type where its index is a call, and is refused as a mismatch. Where the case is at the type the call is, a variable for the index or a family with none, the match stands.
#[test]
fn a_match_on_an_equation_of_the_call_matched_is_refused_only_where_its_case_is_at_another_type() {
    let program = |binders: &str, on: &str, arms: [&str; 2]| {
        over_families(&format!(
            "def f(n: Nat, xs: List(Nat), {binders}) -> Nat => match {on} | {} => match e | refl() => 0 end | {} => match e | refl() => 0 end end;",
            arms[0], arms[1]
        ))
    };
    let vect = ["nil()", "cons(_, _)"];
    let over_a_length = |equation: &str| {
        format!(
            "f: (ys: List(Nat)) -> Vect(List/length(ys)), h: (ys: List(Nat)) -> Vect(List/length(ys)), w: Vect(List/length(xs)), e: Eq()({equation})"
        )
    };
    // The call may stand under a constructor of both sides, which the case takes apart.
    for equation in [
        "f(xs), w",
        "w, f(xs)",
        "Option/some(f(xs)), Option/some(w)",
        "Option/some(w), Option/some(f(xs))",
    ] {
        let binders = over_a_length(equation);
        assert!(
            error(&program(&binders, "f(xs)", vect)).starts_with("type mismatch"),
            "`{equation}`"
        );
    }
    for (binders, on, arms) in [
        (
            "h: (n: Nat) -> Vect(n), w: Vect(n), e: Eq()(h(n), w)",
            "h(n)",
            vect,
        ),
        (
            "h: (n: Nat) -> Vect(n), w: Vect(n), e: Eq()(Option/some(h(n)), Option/some(w))",
            "h(n)",
            vect,
        ),
        (
            "h: (n: Nat) -> Vect(n), w: Vect(n), e: Eq()(w, h(n))",
            "h(n)",
            vect,
        ),
        (
            "h: (Nat) -> List(Nat), l: List(Nat), e: Eq()(h(n), l)",
            "h(n)",
            ["[]", "[_, .._]"],
        ),
        (
            "h: (Nat) -> Nat, k: Nat, e: Eq()(h(n), k)",
            "h(n)",
            ["0", "_ + 1"],
        ),
    ] {
        assert_eq!(
            typecheck(&program(binders, on, arms)),
            Ok(()),
            "`{binders}`"
        );
    }
    // Two calls, of which one is matched: no variable is solved, and the order of the two sides decides nothing.
    for equation in ["f(xs), h(xs)", "h(xs), f(xs)"] {
        let binders = over_a_length(equation);
        assert_eq!(
            typecheck(&program(&binders, "f(xs)", vect)),
            Ok(()),
            "`{equation}`"
        );
    }
}

/// A proof left to `prove()` in the argument of a call is carried along such a fact too, as `Eq/subst` carries it by hand. One that does not follow is told as a bound nothing discharged, and not as a proof that failed its check.
#[test]
fn a_proof_asked_for_in_an_argument_is_carried_along_a_fact_of_the_value_matched() {
    let program = |claim: &str, body: &str| {
        over_families(&format!(
            "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, P: (Nat) -> Prop, v: Vect(List/length(xs)), p: P(g(xs, v)), q: (P({claim})) -> Nat, r: Eq()(g(xs, v), 0)) -> Nat => match v | nil() => 0 | cons(k, _) => {body} end;"
        ))
    };
    let carried = "q(Eq/subst(P, r, p))";
    for body in ["q(prove())", carried] {
        assert_eq!(typecheck(&program("0", body)), Ok(()), "`{body}`");
    }
    let refusal = error(&program("1", "q(prove())"));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
        "{refusal}"
    );
    assert!(typecheck(&program("1", carried)).is_err());
}

/// What a value in scope says of its indices is a fact where it names the value matched around too, whose case is at another type: it is read over the name that keeps the declared one, whatever other arm stands around. What does not follow from it is told as undischarged and not as a proof that failed its check.
#[test]
fn an_index_that_names_the_value_matched_is_a_fact_in_its_arm() {
    let program = |guarded: bool, within: bool, claim: &str| {
        let body = format!(
            "match a | nil() => 0 | cons(i, _) => match b | nil() => 0 | cons(j, _) => let _: Eq()({claim}) = prove(); 1 end end"
        );
        let body = match within {
            true => format!("match v | nil() => 0 | cons(_, _) => {body} end"),
            false => body,
        };
        let body = match guarded {
            true => format!("match n < 3 | false => 0 | true => {body} end"),
            false => body,
        };
        over_families(&format!(
            "def f(n: Nat, xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, v: Vect(List/length(xs)), a: Vect(g(xs, v)), b: Vect(g(xs, v))) -> Nat => {body};"
        ))
    };
    for guarded in [true, false] {
        for within in [true, false] {
            assert_eq!(
                typecheck(&program(guarded, within, "i, j")),
                Ok(()),
                "guarded: {guarded}, within: {within}"
            );
            let refusal = error(&program(guarded, within, "i, j + 1"));
            assert!(
                refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
                "guarded: {guarded}, within: {within}: {refusal}"
            );
        }
    }
}

#[test]
fn a_statement_that_reads_an_index_is_used_in_an_arm_on_its_value() {
    let program = |entry: &str, body: &str| {
        over_families(&format!(
            "def f(xs: List(Nat), v: Vect(List/length(xs)), r: (match v | nil() => Eq()(0, 0) | cons(k, _) => Eq()(List/get(xs, {entry}), 0) end)) -> Nat => match v | nil() => 0 | cons(k, _) => {body} end;"
        ))
    };
    for body in ["let t = r; 0", "match r | refl() => 0 end"] {
        assert_eq!(typecheck(&program("k", body)), Ok(()), "`{body}`");
        assert!(error(&program("k + 1", body)).contains("undischarged bound"));
    }
}

/// `declared` over data that holds structures, a pair, a call's answer and a family with an index, each with the size of what it holds, in a program that prints nothing.
fn over_structures(declared: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Eq, Str}
        struct S(A: Type): Type { q: Nat, t: A }
        struct D(A: Type): Type { in: S(A), n: Nat }
        induct T: Type | leaf() | one(T) | two(T, T) | node(S(T)) | deep(D(T)) | pair({T, Nat}) | fun((Nat) -> T) end
        induct P(X: Type): Type | end_(X) | more(S(P(X))) end
        induct V: (Nat) -> Type | nil(): (0) | wrap(@n: Nat, v: S(V(n))): (n) end
        struct E: Type { s: S(T), h: Eq()(s.t, T/node(s)) }
        struct G: Type { s: S(T), r: S(T), h: Eq()(s.t, T/node(r)) }
        def size(t: T) -> Nat =>
            match t
            | leaf() => 0
            | one(u) => size(u) + 1
            | two(l, r) => size(l) + size(r) + 1
            | node(s) => size(s.t) + 1
            | deep(d) => size(d.in.t) + 1
            | pair(p) => size(p.0) + 1
            | fun(_) => 0
            end;
        def layers(@X: Type, p: P(X)) -> Nat => match p | end_(_) => 0 | more(s) => layers(s.t) + 1 end;
        def wraps(@n: Nat, v: V(n)) -> Nat => match v | nil() => 0 | wrap(s) => wraps(s.t) + 1 end;
        ${declared}
        /std/print("")
        "#,
        declared
    )
}

/// Facts that put a structure or a tuple inside itself are met by no value, and no rule says so: the arm they rule out is asked for, and left to no arm in a match on the sizes of the two sides, which no number makes one. Each row is the facts, the match that leaves the arm out, the match on the sizes, and what makes the facts ones that a value meets, where the sizes excuse nothing.
#[test]
fn an_arm_whose_facts_put_a_structure_inside_itself_is_left_out_by_its_size() {
    for (facts, bare, sized, from, to) in [
        // A field, and one met in the arms around the match.
        (
            "def f(s: S(T), h: Eq()(s.t, T/node(s))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "(s: S(T), h: Eq()(s.t, T/node(s)))",
            "(s: S(T), r: S(T), h: Eq()(s.t, T/node(r)))",
        ),
        (
            "def f(s: S(T), h: (r: S(T)) -> Eq()(s, r)) -> Nat =>",
            "match s.t | node(r) => match h(r) end | _ => 0 end",
            "match s.t | node(r) => match Eq/cong((r: S(T)) => size(r.t), h(r)) end | _ => 0 end",
            "Eq()(s, r)",
            "Eq()(r, r)",
        ),
        // Two facts that lead to one another, whether or not the first is matched.
        (
            "def f(a: S(T), b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))) -> Nat =>",
            "match h | refl() => match k end end",
            "match h | refl() => match Eq/cong(size, k) end end",
            "b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))",
            "b: S(T), c: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(c))",
        ),
        (
            "def f(a: S(T), b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))) -> Nat =>",
            "match k end",
            "let m = Eq/cong(size, h); match Eq/cong(size, k) end",
            "b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))",
            "b: S(T), c: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(c))",
        ),
        // A pair, a structure within a structure, and the inner one.
        (
            "def f(p: {T, Nat}, h: Eq()(p.0, T/pair(p))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "h: Eq()(p.0, T/pair(p))",
            "r: {T, Nat}, h: Eq()(p.0, T/pair(r))",
        ),
        (
            "def f(d: D(T), h: Eq()(d.in.t, T/deep(d))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "h: Eq()(d.in.t, T/deep(d))",
            "c: D(T), h: Eq()(d.in.t, T/deep(c))",
        ),
        (
            "def f(d: D(T), h: Eq()(d.in.t, T/node(d.in))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "T/node(d.in)",
            "T/node(S { q = d.in.q, t = T/leaf() })",
        ),
        // What a call answers, in a fact read before the one that reads its field, and through a call of a field.
        (
            "def f(g: (Nat) -> S(T), n: Nat, x: T, h: Eq()(x, T/node(g(n))), k: Eq()(g(n).t, T/one(x))) -> Nat =>",
            "match h | refl() => match k end end",
            "match h | refl() => match Eq/cong(size, k) end end",
            "Eq()(g(n).t,",
            "Eq()(g(n + 1).t,",
        ),
        (
            "def f(g: (T) -> S(T), s: S(T), h: Eq()(g(s.t).t, T/one(g(s.t).t))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "T/one(g(s.t).t)",
            "T/one(s.t)",
        ),
        // A field read by a function, of a value and of one a structure holds.
        (
            "def first(s: S(T)) -> T => s.t; def f(s: S(T), h: Eq()(first(s), T/node(s))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "def f(s: S(T), h: Eq()(first(s), T/node(s)))",
            "def f(s: S(T), r: S(T), h: Eq()(first(s), T/node(r)))",
        ),
        (
            "def inner(d: D(T)) -> T => d.in.t; def f(d: D(T), h: Eq()(inner(d), T/deep(d))) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "def f(d: D(T), h: Eq()(inner(d), T/deep(d)))",
            "def f(d: D(T), c: D(T), h: Eq()(inner(d), T/deep(c)))",
        ),
        // Over a parameter, and over an index.
        (
            "def f(@X: Type, s: S(P(X)), h: Eq()(s.t, P/more(s))) -> Nat =>",
            "match h end",
            "match Eq/cong((p: P(X)) => layers(p), h) end",
            "h: Eq()(s.t, P/more(s))",
            "r: S(P(X)), h: Eq()(s.t, P/more(r))",
        ),
        (
            "def f(@n: Nat, s: S(V(n)), h: Eq()(s.t, V/wrap(s))) -> Nat =>",
            "match h end",
            "match Eq/cong((v: V(n)) => wraps(v), h) end",
            "h: Eq()(s.t, V/wrap(s))",
            "r: S(V(n)), h: Eq()(s.t, V/wrap(r))",
        ),
        // A fact between two values of one structure, matched already.
        (
            "def f(a: S(T), b: S(T), n: Nat, h: Eq()(S { q = n, t = T/node(a) }, a), k: Eq()(b.q, n)) -> Nat =>",
            "match h | refl() => match k end end",
            "match Eq/cong((r: S(T)) => size(r.t), h) end",
            "T/node(a) }, a)",
            "T/node(b) }, a)",
        ),
        // Beside facts that the arms around contradict by what a term computes to.
        (
            "def f(a: S(T), b: S(T), p: {T, Nat}, n: Nat, h: Eq()(a.t, T/node(S { q = b.q, t = T/two(b.t, p.0) })), k: Eq()(a, S { q = n, t = T/node(S { q = p.1, t = p.0 }) }), l: Eq()(b, b)) -> Nat =>",
            "match h | refl() => match k | refl() => match l end end end",
            "match h | refl() => match Eq/cong((r: S(T)) => size(r.t), k) end end",
            "T/two(b.t, p.0)",
            "T/two(b.t, b.t)",
        ),
        // By a proof the structure holds itself, and past a value whose module keeps its fields.
        (
            "def f(e: E) -> Nat =>",
            "match e.h end",
            "match Eq/cong(size, e.h) end",
            "def f(e: E)",
            "def f(e: G)",
        ),
        (
            "def f(w: Str, s: S(T), h: Eq()(s.t, T/node(s)), k: Eq()(w, w)) -> Nat =>",
            "match h end",
            "match Eq/cong(size, h) end",
            "h: Eq()(s.t, T/node(s))",
            "r: S(T), h: Eq()(s.t, T/node(r))",
        ),
    ] {
        let of = |facts: &str, arm: &str| over_structures(&format!("{facts} {arm};"));
        assert_eq!(typecheck(&of(facts, sized)), Ok(()), "{facts} {sized}");
        assert_eq!(facts.matches(from).count(), 1, "{facts}");
        for (facts, arm) in [(facts, bare), (&facts.replace(from, to), sized)] {
            let refusal = error(&of(facts, arm));
            assert!(
                refusal.starts_with("missing arm"),
                "{facts} {arm}\n{refusal}"
            );
        }
    }
}

/// Facts that give a field two cases are met by no value, and the arm is left out: the structure is read as its fields, and the two cases as any two are.
#[test]
fn an_arm_whose_facts_give_a_field_two_cases_is_left_out() {
    let of =
        |facts: &str| over_structures(&format!("{facts} match h | refl() => match k end end;"));
    let facts = "def f(a: S(T), x: T, h: Eq()(a.t, T/one(x)), k: Eq()(a, S { q = a.q, t = T/two(x, x) })) -> Nat =>";

    assert_eq!(typecheck(&of(facts)), Ok(()));
    let refusal = error(&of(&facts.replace(
        "x: T, h: Eq()(a.t, T/one(x)), k: Eq()(a, S { q = a.q, t = T/two(x, x) })",
        "x: T, y: T, h: Eq()(a.t, T/one(x)), k: Eq()(a, S { q = a.q, t = T/one(y) })",
    )));
    assert!(refusal.starts_with("missing arm"), "{refusal}");
}

/// A circle through what a function answers is not one of fields, and the arm is asked for: no value reaches it, which a proof by recursion would say.
#[test]
fn an_arm_whose_facts_put_a_function_inside_its_answer_is_asked_for() {
    let refusal = error(&over_structures(
        "def f(g: (Nat) -> T, h: Eq()(g(0), T/fun(g))) -> Nat => match h end;",
    ));
    assert!(refusal.starts_with("missing arm"), "{refusal}");
}

/// A function applied on the spot is compiled where a match in it, typed over a parameter, is read at an argument that names a value whose case is at another type.
#[test]
fn a_function_applied_beside_a_value_matched_is_read_as_it_was_checked() {
    for (body, printed) in [
        (
            "((x: Nat, e: Eq()(x, 0)) => match e | refl() => x + 5 end)(g(xs, s), r)",
            "5",
        ),
        (
            "((x: Nat, e: Eq()(x, m)) => match e | refl() => x + 6 end)(g(xs, s), q)",
            "6",
        ),
        (
            "((x: Nat, b: Option(P(x))) => match b | none() => 8 | some(_) => 7 end)(g(xs, s), w)",
            "7",
        ),
        (
            "((x: Nat, ys: List(P(x))) => match ys | [] => 8 | [_, .._] => 7 end)(g(xs, s), l)",
            "7",
        ),
    ] {
        let program = closing_with(
            &format!(
                "def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, P: (Nat) -> Type, m: Nat, v: Vect(List/length(xs)), r: Eq()(g(xs, v), 0), q: Eq()(g(xs, v), m), w: Option(P(g(xs, v))), l: List(P(g(xs, v)))) -> Nat => let s = v; match v | nil() => 1 | cons(k, _) => {body} end;"
            ),
            "/std/print(Nat/to_str(f([7], (_, _) => 0, (_) => Nat, 0, Vect/cons(0, Vect/nil()), Eq/refl(), Eq/refl(), Option/some(3), [3])))",
        );

        assert_eq!(run(&program), printed.as_bytes(), "`{body}`");
    }
}

/// A function applied to a second list of arguments is typed at what the first was, so its parameter's type is read by the first's value.
#[test]
fn a_function_applied_twice_is_read_at_what_it_was_first_handed() {
    let program = closing_with(
        "def Fam(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => Option(Nat) end;
        def h(n: Nat, v: Fam(n)) -> Nat => ((m: Nat) => (w: Fam(m)) => match m | 0 => Nat/max(w, 0) | _ + 1 => match w | none() => 0 | some(x) => Nat/max(x, 0) end end)(n)(v);",
        "/std/print(Nat/to_str(h(1, Option/some(7))))",
    );

    assert_eq!(run(&program), b"7");
}

/// A type in the arm of a match on an equation is told by what its reader wrote: the constructor's variable as the one the arm solved to it, as the term the arm solved it to where there is one, and by its own name where the pattern gives it one. A name the arm took for another value says nothing of it, and the next that is one with it does.
#[test]
fn an_arm_on_an_equation_is_told_by_the_names_its_reader_wrote() {
    for (equation, arm, told) in [
        ("Eq()(n, m)", "refl() => Eq/refl()", "n"),
        ("Eq()(n, 0)", "refl() => Eq/refl()", "0"),
        ("Eq()(n, g(m))", "refl() => Eq/refl()", "g(m)"),
        ("Eq()(n, m)", "refl(@z) => Eq/refl()", "z"),
        ("Eq()(n, m)", "refl() => let n: Nat = 7; Eq/refl()", "m"),
    ] {
        let report = error(&over_families(&format!(
            "def f(g: (Nat) -> Nat, n: Nat, m: Nat, e: {equation}) -> Eq()(n, 1) => match e | {arm} end;"
        )));
        assert!(
            report.contains(&format!("`{told}` and `1` differ")) && !report.contains("?⁰"),
            "`{equation}`, `{arm}`: {report}"
        );
    }

    let goal = error(&over_families(
        "def f(F: (Nat) -> Type, n: Nat, m: Nat, e: Eq()(n, m)) -> F(m) => match e | refl() => ? end;",
    ));
    assert!(
        goal.contains("`F(n)` expected") && !goal.contains("?⁰"),
        "{goal}"
    );
}

/// A fact that stands behind a case of another value is read in each arm at the type it has there. An arm around has decided it, and the type it had before that arm names the value matched, which is at its case here and no longer at the type the fact is stated over.
#[test]
fn a_fact_an_arm_decided_keeps_the_type_it_has_in_the_next() {
    let program = |body: &str| {
        over_families(&format!(
            "def f(o: Option(Nat), zs: List(Nat), u: Vect(List/length(zs)), xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, v: Vect(List/length(xs)), r: match o | some(_) => Eq()(g(xs, v), 0) | none() => Eq()(0, 0) end) -> Nat => match o | none() => 0 | some(_) => {body} end;"
        ))
    };
    let arm = "match v | nil() => 0 | cons(_, _) => let t = r; 0 end";
    for body in [
        arm.to_string(),
        format!("match u | nil() => 0 | cons(_, _) => {arm} end"),
    ] {
        assert_eq!(typecheck(&program(&body)), Ok(()), "`{body}`");
    }
}

/// The local an arm is on has its case's type in both checkers, though its family has no index, so a later arm that answers its declared type anew says nothing more of it: `v : x.of`, matched as a `Nat`, is no `Bool` where `x` is `y` and `y.of` is `Bool`, facts that no value brings together. A declared type that names neither a local nor a loop is told as it is written.
#[test]
fn a_matched_value_stays_at_its_cases_type_under_a_later_arm() {
    let over = |of: &str, cases: [&str; 2], arms: [&str; 2]| {
        fill!(
            r#"
            use /std/{Bool, Eq, Nat, Option}
            struct Box: pub Type { of: Type }
            def f(x: Box, y: Box, v: x.of, e: Eq()(x.of, ${of}), h: Eq()(x, y), k: Eq()(y.of, Bool)) -> Bool =>
                match e
                | refl() =>
                    match v
                    | ${first} => true
                    | ${second} => match ${outer} | refl() => match ${inner} | refl() => v end end
                    end
                end;
            /std/print("ok")
            "#,
            of,
            first = cases[0],
            second = cases[1],
            outer = arms[0],
            inner = arms[1]
        )
    };
    for (of, cases) in [
        ("Nat", ["0", "_ + 1"]),
        ("Bool", ["true", "false"]),
        ("Option(Nat)", ["none()", "some(_)"]),
    ] {
        // Matched the other way round, the two facts are of one type of `x` and clash, or agree.
        assert_eq!(run(&over(of, cases, ["h", "k"])), b"ok", "{of}");
    }
    assert_eq!(run(&over("Bool", ["true", "false"], ["k", "h"])), b"ok");
    for (of, cases) in [
        ("Nat", ["0", "_ + 1"]),
        ("Option(Nat)", ["none()", "some(_)"]),
    ] {
        let refused = error(&over(of, cases, ["k", "h"]));
        assert!(
            refused.starts_with("type mismatch") && !refused.contains(DEFECT_LINE),
            "{of}: {refused}"
        );
    }

    let written = error(
        "use /std/{Bool, Nat} def Age: Type = Nat; def g(a: Age) -> Bool => match a | 0 => true | _ + 1 => a end; /std/print(\"\")",
    );
    assert!(
        written.starts_with("type mismatch") && written.contains("`Age`"),
        "{written}"
    );

    // A type that names no local is answered anew too, by an arm on a loop it names.
    let looping = |inner: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat}
            def spin(n: Nat) -> Nat => spin(n);
            def same(n: Nat) -> Nat => n;
            def low(n: Nat) -> Nat => match n | 0 => 1 | _ + 1 => 0 end;
            def Fam(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => Bool end;
            def f(v: Fam(low(same(spin(0))))) -> Bool =>
                match low(spin(0)) | 0 => ${inner} | _ + 1 => true end;
            /std/print("ok")
            "#,
            inner
        )
    };
    let later = "match spin(0) | 0 => v | _ + 1 => true end";
    assert_eq!(run(&looping(later)), b"ok");
    let refused = error(&looping(&format!(
        "match v | 0 => true | _ + 1 => {later} end"
    )));
    assert!(
        refused.starts_with("type mismatch") && !refused.contains(DEFECT_LINE),
        "{refused}"
    );
}

/// A variable is solved to no match on a local whose own type names it, since the arm of that match solves what the type names, and so would hold the match being typed: a match on the local, a function of one, and one on a part of it. The equation stands, and the arm is checked beside it. The controls solve the variable: to the same match over a local of another type, and to a number.
#[test]
fn a_variable_is_solved_to_no_match_on_a_local_whose_type_names_it() {
    for binders in [
        "x: Nat, a: Kept(x), e: Eq()(x, match a | kept(k) => k end)",
        "x: (Nat) -> Nat, a: Fun(x), e: Eq()(x, (z: Nat) => match a | fun(k) => k(z) end)",
        "x: Nat, p: {Kept(x), Nat}, e: Eq()(x, match p.0 | kept(k) => k end)",
        "x: Nat, y: Nat, a: Kept(y), e: Eq()(x, match a | kept(k) => k end)",
        "x: Nat, a: Kept(x), e: Eq()(x, 3)",
    ] {
        let declared = fill!(
            r#"
            induct Kept: (Nat) -> Type | kept(k: Nat): (k) end
            induct Fun: ((Nat) -> Nat) -> Type | fun(k: (Nat) -> Nat): (k) end
            def f(${binders}) -> Nat => match e | refl() => 0 end;
            "#,
            binders
        );

        assert_eq!(typecheck(&over_families(&declared)), Ok(()), "`{binders}`");
    }
}

/// A value that takes nothing apart solves a variable that its locals' types name: a field of a structure indexed by the variable, and a call on a pair that holds a value so indexed.
#[test]
fn a_variable_is_solved_to_a_part_of_a_value_whose_type_names_it() {
    let source = r#"
        use /std/{Nat, Eq}
        induct Kept: (Nat) -> Type | kept(k: Nat): (k) end
        struct Is(x: Nat): pub Type { value: Nat, same: Eq()(x, value) }
        def first(@B: Type, p: {Nat, B}) -> Nat => p.0;
        pub def field(x: Nat, s: Is(x)) -> Eq()(x, s.value) => match s.same | refl() => Eq/refl() end;
        pub def called(x: Nat, a: {Nat, Kept(x)}, e: Eq()(x, first(a))) -> Eq()(x, first(a)) => match e | refl() => Eq/refl() end;
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

/// A match on a call at a type leads from no value of that type to what the call came to: under one on a decided equality, the proof its case holds still solves one side to the other, whatever the two sides are values of.
#[test]
fn a_decided_equality_is_used_at_every_type_its_sides_may_have() {
    for (binders, at) in [
        ("n: Nat", "Nat"),
        ("@A: Type", "A"),
        ("@A: Type", "List(A)"),
        ("@A: Type", "{A, Nat}"),
        ("@A: Type", "Pair(A)"),
        ("@A: Type", "(A) -> Nat"),
        ("n: Nat", "Nat/Below(n)"),
        ("F: (Nat) -> Type, n: Nat", "F(n)"),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Eq, List}
            induct Decided(P: Prop): Type | yes(p: P) | no() end
            struct Pair(A: Type): Type { left: A, right: A }
            def told(@R: Type, equal: (x: R, y: R) -> Decided(Eq()(x, y)), x: R, y: R) -> Decided(Eq()(x, y)) => equal(x, y);
            pub def f(${binders}, equal: (x: ${at}, y: ${at}) -> Decided(Eq()(x, y)), h: (${at}) -> Nat, x: ${at}, y: ${at}) -> Nat =>
                match told(equal, x, y)
                | yes(p) => match p | refl() => let _: Eq()(h(x), h(y)) = Eq/refl(); 1 end
                | no() => 0
                end;
            /std/print("ok")
            "#,
            binders,
            at
        );
        assert_eq!(run(&source), b"ok", "{at}");
    }
}

/// A binder nobody typed names nothing until its type is known: an arm solves a variable to a value over one, whether its first use has said what it is by then or a later argument does.
#[test]
fn an_arm_solves_a_variable_to_a_value_over_a_binder_nobody_typed() {
    for (between, handed) in [("", ""), ("_n: Eq()(y, m), ", "Eq/refl(), ")] {
        let declared = fill!(
            r#"
            def f(m: Nat) -> Nat =>
                let no = (x, y, ${between}same: Eq()(x, Option/some(y))) =>
                    match same | refl() => let _: Eq()(x, Option/some(y)) = Eq/refl(); 0 end;
                no(Option/some(m), m, ${handed}Eq/refl());
            "#,
            between,
            handed
        );

        assert_eq!(typecheck(&over_families(&declared)), Ok(()), "`{between}`");
    }
}

/// A match on a value whose type names one matched around it is accepted where an index equation of that one is left standing: `checked : Option(Eq()(sum(names, row), 100))` in the arm `cons` of `row : Row(List/length(names))`, where `sum(names, cons(…))` is no term. In the arm `row` is still no row of another length.
#[test]
fn a_value_whose_type_names_what_was_matched_is_matched_on() {
    let over = |arm: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Option, Eq, print}
            induct Row: (Nat) -> Type | nil(): (0) | cons(n: Nat, cell: Nat, rest: Row(n)): (n + 1) end
            def total(n: Nat, row: Row(n)) -> Nat =>
                match row | nil() => 0 | cons(m, cell, rest) => cell + total(m, rest) end;
            def sum(names: List(Nat), row: Row(List/length(names))) -> Nat => total(List/length(names), row);
            def describe(
                names: List(Nat),
                row: Row(List/length(names)),
                checked: Option(Eq()(sum(names, row), 100)),
            ) -> Nat =>
                match row
                | nil() => 0
                | cons(_, _, _) => match checked | none() => 1 | some(_) => ${arm} end
                end;
            print(Nat/to_str(describe(
                [7, 8],
                Row/cons(1, 40, Row/cons(0, 60, Row/nil())),
                Option/some(Eq/refl()),
            )))
            "#,
            arm
        )
    };
    assert_eq!(run(&over("2")), b"2");

    let refused = error(&over("let _none: Row(0) = row; 2"));
    assert!(refused.starts_with("type mismatch"), "{refused}");
}

/// The number an arm finds under a call may be solved to a value that comes back to that call, and so to itself: `b`, under `spin(3)`, to `pick(m, spin(3)).0`, which at `m = 0` is the number under `spin(3)`. Each solution is followed once where an equation is read, so `c` is solved to `b` and the match is taken. So is one where the equation is of `b + 1` and `c + 1`, a sum being read through the solutions as a whole, one over a call no recursion stands in, `test(unwrap(g(y)))` where `g(y)` is `wrap(x)`, and either program where the call is one of a parameter's, which leads round nowhere.
#[test]
fn a_solution_that_leads_back_to_its_own_variable_is_followed_once() {
    let looping = |parameters: &str, call: &str, above: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            pub def spin(n: Nat) -> Nat => match n | 0 => spin(1) | k + 1 => spin(k) end;
            def pred(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
            def pick(m: Nat, n: Nat) -> {Nat, Nat} => match m | 0 => (pred(n), 0) | _ => (0, 0) end;
            pub def f(${parameters}m: Nat, c: Nat, e: (b: Nat, p: Eq()(${call}, b + 1)) -> Eq()((pick(m, ${call}).0, 0, b${above}), (b, m, c${above}))) -> Nat =>
                match ${call} | 0 => 0 | b + 1 => match e(b, Eq/refl()) | refl() => 0 end end;
            /std/print("ok")
            "#,
            parameters,
            call,
            above
        )
    };
    for above in ["", " + 1"] {
        assert_eq!(run(&looping("", "spin(3)", above)), b"ok", "{above}");
        assert_eq!(
            run(&looping("g: (Nat) -> Nat, n: Nat, ", "g(n)", above)),
            b"ok",
            "{above}"
        );
    }

    let named = |matched: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Wrap: pub Type | wrap(n: Nat) end
            def unwrap(w: Wrap) -> Nat => match w | wrap(n) => n end;
            def test(n: Nat) -> Nat => match n | 0 => 5 | k + 1 => k end;
            def pred(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
            def pick(m: Nat, n: Nat) -> {Nat, Nat} => match m | 0 => (pred(n), 0) | _ => (0, 0) end;
            pub def f(g: (Nat) -> Wrap, y: Nat, m: Nat, c: (Nat) -> Nat, e: (x: Nat, b: Nat, p: Eq()(test(x), b + 1)) -> Eq()((pick(m, test(x)).0, 0, b), (b, m, c(x)))) -> Nat =>
                match g(y)
                | wrap(x) => match ${matched} | 0 => 0 | b + 1 => match e(x, b, Eq/refl()) | refl() => 0 end end
                end;
            /std/print("ok")
            "#,
            matched
        )
    };
    assert_eq!(run(&named("test(unwrap(g(y)))")), b"ok");
    assert_eq!(run(&named("test(x)")), b"ok");
}

/// A field of a variable an earlier part solved is read off its solution, though only reduction names the variable: under `g(x)` at `wrap(k)`, `unwrap(g(x)).0` comes to `k.0`, and `k` is `(a, b)` by then. The answer is one whichever part is read first.
#[test]
fn a_field_reduction_comes_to_is_read_off_a_solution_whichever_part_is_first() {
    let read = |left: &str, right: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Wrap: pub Type | wrap(p: {Nat, Nat}) end
            def unwrap(w: Wrap) -> {Nat, Nat} => match w | wrap(p) => p end;
            pub def f(g: (Nat) -> Wrap, x: Nat, a: Nat, b: Nat, e: (k: {Nat, Nat}) -> Eq()(${left}, ${right})) -> Eq()(a, 3) =>
                match g(x)
                | wrap(k) => match e(k) | refl() => Eq/refl() end
                end;
            /std/print("ok")
            "#,
            left,
            right
        )
    };

    assert_eq!(run(&read("(k, unwrap(g(x)).0)", "((a, b), 3)")), b"ok");
    assert_eq!(run(&read("(unwrap(g(x)).0, k)", "(3, (a, b))")), b"ok");
}

/// An index an arm solves to one its scrutinee's type states is typed there and no more, so what was typed at the scrutinee is not refused in the arm. A value whose type names a match on `q: Eq()(n, n)` in its index, typed with two variables where it is declared, is matched on at one; and so is an equation in an arm that solves `m` to a call holding the matched value at its case. With the call's own argument written at its type, that match is a mismatch, and is told as one.
#[test]
fn an_index_an_arm_solves_is_typed_where_its_scrutinee_is() {
    let at_one = r#"
        use /std/{Nat, Eq, Option}
        def need(k: Nat, j: Nat, _: Eq()(Option/some(k), Option/some(j))) -> Nat => 0;
        def count(x: Nat, y: Nat, e: Eq()(x, y)) -> Nat =>
            match x | 0 => 0 | k + 1 => match y | 0 => 0 | j + 1 => need(k, j, match e | refl() => Eq/refl() end) end end;
        induct Two: (Nat) -> Type | a(n: Nat): (n) | b(n: Nat): (n) end
        def made(x: Nat, y: Nat, e: Eq()(x, y)) -> Two(match x | 0 => 0 | k + 1 => match y | 0 => 0 | j + 1 => need(k, j, match e | refl() => Eq/refl() end) end end) =>
            Two/a(count(x, y, e));
        pub def f(n: Nat, q: Eq()(n, n)) -> Nat => match made(n, n, q) | a(_) => 0 | b(_) => 1 end;
        /std/print("ok")
        "#;
    assert_eq!(run(at_one), b"ok");

    let held = |x: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            induct Vect: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            induct Tag: (Nat, Nat) -> pub Type | tag(a: Nat, b: Nat): (a, b) end
            pub def f(p: Nat, q: Nat, m: Nat, g: (@a: Nat, @b: Nat, Vect(a + b), Tag(a, b)) -> Nat, v: Vect(p + q), e: Eq()(g(v, Tag/tag(p, q)), m)) -> Nat =>
                let no = (${x}, r: Eq()(g(v, x), m)) =>
                    match v | nil() => 0 | cons(_, _) => match r | refl() => 0 end end;
                no(Tag/tag(p, q), e);
            /std/print("ok")
            "#,
            x
        )
    };
    assert_eq!(run(&held("x")), b"ok");
    let report = error(&held("x: Tag(p, q)"));
    assert!(
        report.starts_with("type mismatch") && !report.contains(DEFECT_LINE),
        "{report}"
    );
}

/// A match on a proof is not written again beneath a step that matched on it: there the proof is `refl()` and every variable it solves is solved, so its arm stands in its place. The proofs of the library that two records are one by the field that says all of them are this one.
#[test]
fn a_match_on_a_proof_a_step_took_is_written_once() {
    for (parameters, claim) in [
        ("a: Kept, b: Kept, e: Eq()(a.n, b.n)", "Eq()(a, b)"),
        ("a: Nat, b: Nat, e: Eq()(a, b)", "Eq()(b, a)"),
    ] {
        let program = fill!(
            r#"
            use /std/{Nat, Eq}
            use /std/Bool/{Holds}
            struct Kept: pub Type { n: Nat, @ok: Holds(n < 10) }
            pub def same(${parameters}) -> ${claim} => match e | refl() => Eq/refl() end;
            /std/print("ok")
            "#,
            parameters,
            claim
        );

        assert_eq!(run(&program), b"ok");
        let printed = core_elab(&program);
        assert_eq!(printed.matches("match e\n").count(), 1, "{printed}");
    }
}

/// What an arm says of a field through a condition built by `&&` of another record's is still read once the two records are made one, whichever of the two the condition is written over.
#[test]
fn a_condition_over_a_field_is_read_once_its_record_is_another() {
    let program = |claimed: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            def f(p: {Bool, Nat}, q: {Bool, Nat}, b: Bool, a: Eq()(p.0, match q.0 && b | true => true | false => false end), c: Eq()(p, q)) -> Nat =>
                match a | refl() => match q.0 && b | false => 0 | true => match c | refl() => let _p: Eq()(p.0, ${claimed}) = Eq/refl(); 1 end end end;
            /std/print("")
            "#,
            claimed
        )
    };

    assert_eq!(typecheck(&program("true")), Ok(()));
    let refused = error(&program("false"));
    assert!(refused.starts_with("type mismatch"), "{refused}");
}
