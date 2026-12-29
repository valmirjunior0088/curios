//! What an arm proves of its scrutinee's indices: from an equation no case solves, read off the scrutinee named once more above the match, and from the equation of an arm around the match that a case hides, named above it too.

use {crate::test_support::*, curios_common::fill};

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
        "induct Code: pub Type | code(A: Type) end def El(c: Code) -> Type => match c | code(A) => A end; induct Both: ({A: Type, B: Type}) -> pub Type | both(c: Code): ((Nat, El(c))) end def f(a: Type, x: a, e: Both((a, a))) -> Nat => match e | both(c) => x end;",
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
