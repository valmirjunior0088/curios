//! What a function answers in size-change: no larger than the function, so below whatever holds it, wherever in it the function stands. A fold and an induction over data that holds functions end by it, a type such data describes unfolds, a function taken out of a value and handed that value is refused by its levels, and one that stands beside the value is no part of it.
//!
//! The rule is the totality decision's, *What a function answers is no larger than the function* (`documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md`).

use {super::test_support::*, crate::test_support::*, curios_common::fill};

// A fold of data that holds a question beside what to do with its answer goes down by what that function answers, wherever it stands and whatever it answers the rest of the data in: a case's own payload, a field of a tuple or a structure in it, an element of a list, a type put for a parameter, a pair, an `Option`, or a family declared beside. Each loop builds the node again around what the function answered, which is no smaller than what it came out of. The fold is handed a value of the type it answers, `spare`, which nothing reads, so that the loop is a program too and each checker's verdict of it is read.
#[test]
fn a_fold_goes_down_what_a_function_in_its_data_answers() {
    for (declared, node, onward, again) in [
        (
            "induct T(A: Type): Type | leaf(A) | node((Nat) -> T(A)) end",
            "node(f)",
            "step((k) => fold(f(k), leaf, step, spare))",
            ("fold(f(k), ", "fold(T/node((_) => f(k)), "),
        ),
        (
            "induct T(A: Type): Type | leaf(A) | node({q: Nat, go: (Nat) -> T(A)}) end",
            "node(r)",
            "step((k) => fold(r.go(k), leaf, step, spare))",
            ("fold(r.go(k), ", "fold(T/node((r.q, (_) => r.go(k))), "),
        ),
        (
            "struct Object(S: Type): Type { get: Nat, next: (Nat) -> S }\n        induct T(A: Type): Type | leaf(A) | node(Object(T(A))) end",
            "node(m)",
            "step((k) => fold(m.next(k), leaf, step, spare))",
            (
                "fold(m.next(k), ",
                "fold(T/node(Object { get = 0, next = (_) => m.next(k) }), ",
            ),
        ),
        (
            "induct T(A: Type): Type | leaf(A) | node(List((Nat) -> T(A)), (Nat) -> T(A)) end",
            "node(fs, f)",
            "match 0 < List/length(fs) | true => step((k) => fold(List/get(fs, 0)(k), leaf, step, spare)) | false => step((k) => fold(f(k), leaf, step, spare)) end",
            (
                "fold(List/get(fs, 0)(k), ",
                "fold(T/node(fs, (_) => List/get(fs, 0)(k)), ",
            ),
        ),
        (
            "induct Step(R: Type): Type | step((Nat) -> R) end\n        induct T(A: Type): Type | leaf(A) | node(Step(T(A))) end",
            "node(s)",
            "match s | step(f) => step((k) => fold(f(k), leaf, step, spare)) end",
            ("fold(f(k), ", "fold(T/node(Step/step((_) => f(k))), "),
        ),
        (
            "induct T(A: Type): Type | leaf(A) | node((Nat) -> {Nat, T(A)}) end",
            "node(f)",
            "step((k) => fold(f(k).1, leaf, step, spare))",
            ("fold(f(k).1, ", "fold(T/node((_) => f(k)), "),
        ),
        (
            "induct T(A: Type): Type | leaf(A) | node((Nat) -> Option(T(A)), (Nat) -> T(A)) end",
            "node(f, g)",
            "step((k) => match f(k) | some(t) => fold(t, leaf, step, spare) | none() => fold(g(k), leaf, step, spare) end)",
            ("fold(t, ", "fold(T/node((_) => Option/some(t), g), "),
        ),
        (
            "induct T(A: Type): Type | leaf(A) | node((Nat) -> U(A)) end\n        induct U(A: Type): Type | back((Nat) -> T(A)) end",
            "node(f)",
            "step((k) => match f(k) | back(g) => fold(g(k), leaf, step, spare) end)",
            ("fold(g(k), ", "fold(T/node((_) => U/back(g)), "),
        ),
    ] {
        control(
            &fill!(
                r#"
        use /std/{Nat, List, Option}

        ${declared}

        def fold(@A: Type, @B: Type, t: T(A), leaf: (A) -> B, step: ((Nat) -> B) -> B, spare: B) -> B =>
            match t | leaf(a) => leaf(a) | ${node} => ${onward} end;

        /std/print("ok")
        "#,
                declared,
                node,
                onward
            ),
            b"ok",
        )
        .loops("/fold", &[again]);
    }
}

// Handed no such value, the fold stands by its descent alone: it answers a type its caller chooses, of which no value is found. The refusal goes on at the case it took apart.
#[test]
fn a_fold_of_data_that_holds_functions_answers_a_type_its_caller_chooses() {
    control(
        r#"
        use /std/{Str}

        induct Ask(A: Type): Type | done(A) | ask(Str, (Str) -> Ask(A)) end

        def fold(@A: Type, @B: Type, p: Ask(A), done: (A) -> B, ask: (Str, (Str) -> B) -> B) -> B =>
            match p | done(a) => done(a) | ask(q, go) => ask(q, (s) => fold(go(s), done, ask)) end;

        let name = Ask/ask("name", (s) => Ask/done(s));

        /std/print(fold(name, (s) => s, (q, go) => go(q)))
        "#,
        b"name",
    )
    .refused(&[("fold(go(s), ", "fold(Ask/ask(q, go), ")])
    .for_no_value("/fold");
}

// An induction over such data is a proof: its step is handed a proof for each thing the function answers. Going on at the node itself is no induction, and `P(t)` has no value the compiler finds.
#[test]
fn an_induction_over_data_that_holds_functions_is_a_proof() {
    control(
        r#"
        use /std/{Nat}

        induct T: Type | leaf() | node(f: (Nat) -> T) end

        def ind(P: (T) -> Prop, l: P(T/leaf()), n: (f: (Nat) -> T, (k: Nat) -> P(f(k))) -> P(T/node(f)), t: T) -> P(t) =>
            match t | leaf() => l | node(f) => n(f, (k) => ind(P, l, n, f(k))) end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "n(f, (k) => ind(P, l, n, f(k)))",
        "ind(P, l, n, T/node(f))",
    )])
    .for_no_value("/ind");
}

// A type computed from data that holds functions unfolds, so a family declared over what it computes is read for its own occurrences. Gone round at the case itself, `Decode` stands for nothing, and what it holds of `V` is not known. Read, it is still refused where it puts `V` in a function's domain.
#[test]
fn a_type_described_by_data_that_holds_functions_is_read_for_positivity() {
    let source = r#"
        use /std/{Nat}

        induct Code: Type | one() | pi(A: Type, k: (A) -> Code) end

        def Decode(c: Code, X: Type) -> Type =>
            match c | one() => X | pi(A, k) => (a: A) -> Decode(k(a), X) end;

        induct V(c: Code): Type | intro(Decode(c, V(c))) end

        /std/print("ok")
        "#;
    control(source, b"ok");

    for (read, refused) in [
        ("Decode(k(a), X)", "Decode(Code/pi(A, k), X)"),
        (
            "(a: A) -> Decode(k(a), X)",
            "((a: A) -> Decode(k(a), X)) -> Nat",
        ),
    ] {
        let report = error(&source.replace(read, refused));
        assert!(report.starts_with("not strictly positive"), "{report}");
    }
}

// A function taken out of a value and handed that value would answer something no smaller than itself, `f(C, x)` for an `x` that is `c(f)`, and would have a type that ranges over the family declared with it, which levels refuse. The control hands the same function another type.
#[test]
fn a_function_handed_what_holds_it_is_refused_by_its_levels() {
    let source = r#"
        use /std/{Nat}

        induct C: Type | c(f: (A: Type, A) -> A) end

        def walk(x: C) -> Nat => match x | c(f) => f(Nat, 3) end;

        /std/print("ok")
        "#;
    control(source, b"ok");

    let report = error(
        &source
            .replace("def walk(x: C) -> Nat", "def walk(x: C) -> /std/Bool/False")
            .replace("f(Nat, 3)", "walk(f(C, x))"),
    );
    assert!(report.starts_with("type held in itself"), "{report}");
}

// A function over the types of a higher level may be handed what holds the same function cut down to a lower one's, and may hand it back: `g(C, x)` is `x` where `g` answers what it is given. It is at most `g`, which stands beside `x` and is no part of it, though an equation says that what `x` holds is `g` cut down. The control goes on nowhere.
#[test]
fn a_function_beside_a_value_that_holds_it_cut_down_answers_nothing_below_the_value() {
    control(
        r#"
        use /std/{Eq}
        use /std/Bool/{True}

        induct C: Type | c(f: (A: Type, a: A) -> A) end

        def walk(
            g: (A: Type, a: A) -> A,
            x: C,
            h: Eq()(x, C/c((A, a) => g(A, a))),
            k: Eq()(g(C, C/c((A, a) => g(A, a))), C/c((A, a) => g(A, a))),
        ) -> True => match h | refl() => True/qed() end;

        let _walk = walk;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/walk",
        &[(
            "| refl() => True/qed()",
            "| refl() => walk(g, g(C, C/c((A, a) => g(A, a))), k, k)",
        )],
    );

    // An index states it as an equation does.
    control(
        r#"
        use /std/Bool/{True}

        induct D: ((A: Type, a: A) -> A) -> Type | d(f: (A: Type, a: A) -> A): (f) end

        def walk(g: (A: Type, a: A) -> A, y: D((A, a) => g(A, a))) -> True => match y | d(_) => True/qed() end;

        let _walk = walk;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/walk",
        &[("| d(_) => True/qed()", "| d(_) => walk(g, g(D((A, a) => g(A, a)), y))")],
    );
}

// An equation between two propositions moves the size of no datum: under `e`, `t` is a `D(P)` and a `D(Q)`, and what the function it holds answers is below it at either. The count is proved by computing it. Built again around what the function answered, it is no smaller.
#[test]
fn an_equation_between_two_propositions_moves_the_size_of_no_datum() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{True}

        induct D(P: Prop): Type | z() | d((P) -> D(P)) end

        def walk(@P: Prop, @Q: Prop, p: P, e: Eq()(P, Q), t: D(P)) -> Nat =>
            match t | z() => 0 | d(f) => match e | refl() => walk(@Q, @P, p, Eq/refl(), f(p)) + 1 end end;

        let two: Eq()(walk(@True, @True, True/qed(), Eq/refl(), D/d((_) => D/d((_) => D/z()))), 2) = Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/walk",
        &[
            ("Eq/refl(), f(p))", "Eq/refl(), D/d((_) => f(p)))"),
            ("let two: Eq()(walk(@True, @True, True/qed(), Eq/refl(), D/d((_) => D/d((_) => D/z()))), 2) = Eq/refl();", ""),
        ],
    );
}

// A proof has a size only by name, whatever hands it back: out of a function a datum holds, out of a pair or a structure it answers, out of a function a proof's function answers, or at a type whose `match` is that proposition in one arm, it has none, so a walk that goes on at it is not shown to end. The control's proof is a premise of its own proposition, and the walk goes down by it.
#[test]
fn a_proof_a_function_answers_has_a_size_only_as_a_premise() {
    let walked = control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True}

        induct Truth: Prop | truth() end

        induct Deep: (Nat) -> Prop | deep(@n: Nat, b: Bool, f: (m: Nat) -> Deep(m)): (n) end

        def walk(n: Nat, p: Deep(n)) -> True => match p | deep(b, f) => walk(n, f(n)) end;

        /std/print("ok")
        "#,
        b"ok",
    );

    walked.loops(
        "/walk",
        &[
            (
                "f: (m: Nat) -> Deep(m)",
                "f: (m: Nat) -> match b | true => Deep(m) | false => Truth end",
            ),
            (
                "walk(n, f(n))",
                "match b | true => walk(n, f(n)) | false => True/qed() end",
            ),
        ],
    );
    walked.loops(
        "/walk",
        &[
            ("f: (m: Nat) -> Deep(m)", "f: (Nat) -> (m: Nat) -> Deep(m)"),
            ("walk(n, f(n))", "walk(n, f(0)(n))"),
        ],
    );
    for edits in [
        vec![
            (
                "f: (m: Nat) -> Deep(m)",
                "f: (m: Nat) -> {k: Nat, p: Deep(m)}",
            ),
            ("walk(n, f(n))", "walk(n, f(n).p)"),
        ],
        vec![
            (
                "f: (m: Nat) -> Deep(m)",
                "f: {k: Nat, go: (m: Nat) -> Deep(m)}",
            ),
            ("walk(n, f(n))", "walk(n, f.go(n))"),
        ],
        vec![
            (
                "induct Deep:",
                "induct D: Type | d(go: (m: Nat) -> Deep(m)) end\n\n        induct Deep:",
            ),
            ("f: (m: Nat) -> Deep(m)", "f: D"),
            ("walk(n, f(n))", "match f | d(go) => walk(n, go(n)) end"),
        ],
    ] {
        walked.loops("/walk", &edits);
    }
}
