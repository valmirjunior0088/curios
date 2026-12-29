//! What an arm learns from its scrutinee's payload: the value it carried, kept through arithmetic and a refinement key, and the equations it may not assume.

use {
    crate::{test_support::*, tests::rules::test_support::*},
    curios_common::fill,
    curios_native::test_support::*,
};

// A refinement key is stored at the arm and probed wherever the scrutinee is mentioned again, so the two spellings have to compare equal. A scrutinee carrying an *inferred* metavariable is the hard case: `Pred/test(t, b)` elaborates to `(?w).0(t, b)`, and a second occurrence mints its own `?w'`, so two terms solved to the same witness would key differently and the arm would silently refine nothing. Solved metavariables are materialized into the key, which is what makes the two spellings one.
//
// Three constraints shape the scrutinee, and they pull against each other. It must carry a metavariable, or there is nothing to materialize. It must not reduce away, or the store is never reached — hence a method whose body eliminates the *symbolic* `b`. And its head must be one the certifier's refinement store reads. A concept dispatch is all three at once, and it is what `/std/Str/fold` and `/std/Str/Valid`'s decoder refine on in production — their `rem == 1` guard — rather than a shape invented here.
//
// The materialized key is what meets the second occurrence for one lookup. With the metavariables left standing in it the program still holds, the occurrence being met at the stuck form reduction leaves it as, against the guard's reduced spelling, which materializes them too.
#[test]
fn an_inferred_implicit_does_not_break_a_refinement_key() {
    let source = r#"
        use /std/{Eq, Bool, Nat, Str}

        concept Pred(A : Type) : pub Type {
            test(A, Bool) -> Bool,
        }

        satisfy Pred(Nat) {
            test(n, b) => match b | true => true | false => false end,
        }

        def refined(t : Nat, b : Bool) -> Str =>
            match Pred/test(t, b)
            | true =>
                let p : Eq()(true, Pred/test(t, b)) = Eq/refl();
                "refined"
            | false => "unrefined"
            end;

        /std/print(refined(7, true))
        "#;

    assert_eq!(run(source), b"refined");
}

// An arm is opened at the forced constructor's own payload, so a matched payload reduces to the value that constructor carried. Opening it at projections of the scrutinee instead reduces to the same value but leaves a residual Core cannot type — `Proj` has no rule for an inductive — and the difference is invisible until such a residual reaches conversion as a metavariable solution candidate, where re-validation refuses it as `NotATuple`: a hard verdict that fails the goal outright rather than parking it. A parameterized family is what keeps the projection from reducing away first, and a phantom parameter suffices, so the shape reaches `/std/Option/map` and every container whose operation returns what a match arm bound.
#[test]
fn a_matched_payload_converts_against_the_value_it_carried() {
    let source = r#"
        use /std/{Nat, Option, Eq}

        induct L(V : Type) : Type
        | nil()
        | cons(V, L(V))
        end

        def head_opt(@V : Type, l : L(V)) -> Option(V) =>
            match l | nil() => Option/none() | cons(h, t) => Option/some(h) end;

        def carried : Eq()(head_opt(L/cons(7, L/nil())), Option/some(7)) = Eq/refl();

        /std/print("carried")
        "#;

    assert_eq!(run(source), b"carried");
}

// The companion to the arm binding above: opening an arm at the constructor's payload must not make conversion accept an equation that is merely false.
#[test]
fn a_matched_payload_still_refuses_a_false_equation() {
    let source = r#"
        use /std/{Nat, Option, Eq}

        induct L(V : Type) : Type
        | nil()
        | cons(V, L(V))
        end

        def head_opt(@V : Type, l : L(V)) -> Option(V) =>
            match l | nil() => Option/none() | cons(h, t) => Option/some(h) end;

        def carried : Eq()(head_opt(L/cons(7, L/nil())), Option/some(8)) = Eq/refl();

        /std/print("carried")
        "#;

    let error = error(source);
    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

/// An immediate-encoded arm binds its payload through a read of its own rather than aliasing the scrutinee.
///
/// `stop(Nat)` beside `cons(Nat, L)` takes the `Immediate` family encoding, so `stop`'s payload rides bare. Were its arm's binder the scrutinee itself, `total`'s `acc + z` would demand a raw carrier of the scrutinee; the representation analysis would admit it, since a continuation parameter has no producer to contradict it, and carry the demand back along the loop edge to `build`'s accumulator, where the emitter's cast of a freshly built cell to `(ref i31)` traps for every input above zero — zero alone answers correctly, because the list is then just the bare `stop`.
///
/// The depth is host-tainted deliberately: a closed program folds at compile time and never reaches the emitter, so a closed fixture would pass whatever the emitter did.
#[test]
fn an_immediate_arm_payload_survives_arithmetic_in_a_loop() {
    let (system, io) = MockHost::builder().stdin_lines(["A"]).build();
    run_text(
        r#"
        use /std/{Byte, Bytes, Nat, Option, Str, Io, Proc}

        induct L : Type
        | stop(Nat)
        | cons(Nat, L)
        end

        def build(n : Nat, acc : L) -> L =>
            match n
            | 0 => acc
            | m + 1 => build(m, L/cons(m, acc))
            end;

        def total(c : L, acc : Nat) -> Nat =>
            match c
            | stop(z) => acc + z
            | cons(v, tail) => total(tail, acc + v)
            end;

        def entry() -> /std/Io({}) =>
            let bytes = match Io/Try/run(Io/read(Proc/stdin, 16))!
                | success(bytes(b, @_)) => b
                | success(ended()) => 0x[]
                | failure(_) => 0x[]
                end;
            let n = Nat/sub(Byte/to_nat(Option/unwrap_or(Bytes/try_get(bytes, 0), 0)), 60);
            /std/print(Nat/to_str(total(build(n, L/stop(n)), 0)));
        entry()
        "#,
        system,
    )
    .expect("expected result");

    // `A` is 65, so the depth is 5: the cons cells carry 0..4 and `stop` carries 5.
    assert_eq!(io.output(), b"15");
}

// A refusal in an arm that its facts and those of the arms around it rule out together says that the arm is never taken, whatever the refusal is: a type that differs, and a claim whose two sides go round until the budget is spent. The arm may then be left out. A claim in an arm a value reaches says nothing of it, nor does one beneath a function whose own parameter no value meets, since the arm is taken all the same.
#[test]
fn an_error_in_an_arm_its_facts_rule_out_says_the_arm_may_be_left_out() {
    let over = |arms: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool, Eq}
        struct S(A: Type): Type { q: Nat, t: A }
        induct T: Type | leaf() | node(S(T)) end
        def size(t: T) -> Nat => match t | leaf() => 0 | node(r) => size(r.t) + 1 end;
        ${arms}
        /std/print("")
        "#,
            arms
        )
    };
    let told = "this arm is never taken\n│  no value meets every fact it stands under\n│  the arm may be left out";
    let field = |arm: &str| {
        over(&format!(
            "def f(s: S(T), h: (r: S(T)) -> Eq()(s, r)) -> Nat => match s.t | leaf() => 0 | node(r) => match h(r) {arm} end end;"
        ))
    };
    for (claim, said) in [
        ("Eq()(s.q + 1, 7)", "type mismatch"),
        ("Eq()(size(s.t), 7)", "budget spent"),
    ] {
        let refusal = error(&field(&format!(
            "| refl() => let _: {claim} = Eq/refl(); 1"
        )));
        assert!(refusal.starts_with(said), "{claim}\n{refusal}");
        assert_eq!(refusal.matches(told).count(), 1, "{claim}\n{refusal}");
    }
    assert_eq!(typecheck(&field("")), Ok(()));

    let two = |arm: &str| {
        over(&format!(
            "def f(a: S(T), b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))) -> Nat => match h | refl() => match k {arm} end end;"
        ))
    };
    let refusal = error(&two("| refl() => let _: Eq()(a.q, 7) = Eq/refl(); 1"));
    assert_eq!(refusal.matches(told).count(), 1, "{refusal}");
    assert_eq!(typecheck(&two("")), Ok(()));

    // Where the indices of the innermost arm clash, that is the reason told, and once.
    let clash = error(&over(
        "def f(n: Nat, a: Eq()(n, 3), b: Eq()(n + 1, 9)) -> Nat => match a | refl() => match b | refl() => let _: Eq()(n, 7) = Eq/refl(); 1 end end;",
    ));
    assert_eq!(
        clash.matches("this arm is never taken").count(),
        1,
        "{clash}"
    );

    // The right side of an operator is no arm a reader wrote: one the facts rule out is told as it stands, and one within an arm they rule out is told of that arm.
    let right = error(&over(
        "def f(n: Nat) -> Bool => match n < 3 | true => n > 5 && \"x\" | false => false end;",
    ));
    assert!(!right.contains("never taken"), "{right}");
    let within = error(&two(
        "| refl() => match a.q < 3 && \"x\" | true => 1 | false => 0 end",
    ));
    assert_eq!(within.matches(told).count(), 1, "{within}");

    for taken in [
        "def f(a: S(T), b: S(T), h: Eq()(a.t, T/node(b))) -> Nat => match h | refl() => let _: Eq()(a.q, 7) = Eq/refl(); 1 end;",
        "def f(a: S(T), b: S(T), h: Eq()(a.t, T/node(b))) -> (Eq()(b.t, T/node(b))) -> Nat => match h | refl() => (k) => let _: Eq()(a.q, 7) = Eq/refl(); 1 end;",
    ] {
        let refusal = error(&over(taken));
        assert!(
            refusal.starts_with("type mismatch") && !refusal.contains("never taken"),
            "{taken}\n{refusal}"
        );
    }
}

// A case no arm matches is refused for want of a proof that its facts rule it out, and its report asks that no second time: on another allowance it might find the proof, and say both that the arm is missing and that it may be left out. Whatever the budget, the report says the first alone.
#[test]
fn a_missing_arm_is_never_told_as_one_never_taken() {
    let source = r#"
        use /std/{Nat, Eq}
        struct S(A: Type): Type { q: Nat, t: A }
        induct T: Type | leaf() | node(S(T)) end
        def f(s: S(T), r: S(T), h: Eq()(s.t, T/node(s)), k: Eq()(r.t, T/node(r))) -> Nat => (match h end) + (match k end);
        /std/print("")
        "#;
    let mut missing = 0;
    for budget in (16_000..32_000).step_by(1_000) {
        if let Err(refusal) = typecheck_within(budget, source)
            && refusal.starts_with("missing arm")
        {
            missing += 1;
            assert!(!refusal.contains("never taken"), "{budget}\n{refusal}");
        }
    }
    assert!(missing > 0);
    assert_eq!(typecheck(source), Ok(()));
}

// An arm of several alternatives is typed for each apart, so what the facts refute under one they refute of that alternative, told so, and say nothing of the arm. Of an arm further in, as `refl()` in `f`, nothing is told: under the other alternative a value may take it. Whether the refusal is told where it is met or once the arm has closed is no matter. Beside each stands the arm of that alternative alone, which is told so itself.
#[test]
fn an_error_under_one_of_several_alternatives_tells_of_it_and_not_of_its_arm() {
    let over = |scrutinee: &str, pattern: &str, body: &str| {
        error(&fill!(
            r#"
        use /std/{Nat, Bool, Eq, Option}
        use /std/Bool/{Holds}
        struct S(A: Type): Type { q: Nat, t: A }
        induct T: Type | leaf() | node(S(T)) end
        def told(b: Bool, @_: Holds(b)) -> Nat => 1;
        def pick(s: S(T), a: S(T), i: Nat) -> S(T) => match i | 0 => s | _ => a end;
        def f(s: S(T), a: S(T), n: Nat, k: Nat, h: (i: Nat) -> Eq()(s.t, T/node(pick(s, a, i)))) -> Nat =>
            match ${scrutinee} | ${pattern} => match h(k) | refl() => ${body} end | _ => 0 end;
        def g(n: Nat, k: Nat, h: Holds(1 <= k)) -> Nat => match ${scrutinee} | ${pattern} => "x" | _ => 0 end;
        /std/print("")
        "#,
            scrutinee,
            pattern,
            body
        ))
    };
    let told = "no value meets every fact it stands under";
    for (scrutinee, several, alone) in [
        ("k", "0 | 1", "0"),
        // Each alternative reached at two places, so typed by a walk of its own.
        (
            "(k, n)",
            "(3, 0) => 0 | (0, _) | (1, _)",
            "(3, 0) => 0 | (0, _)",
        ),
    ] {
        for body in [
            "let _: Eq()(n, 7) = Eq/refl(); 1",
            "told(n < 3)",
            "let none = Option/none(); 1",
        ] {
            let refusal = over(scrutinee, several, body);
            assert!(
                refusal.matches(told).count() == 1
                    && refusal.contains(
                        "no value takes this alternative\n│  no value meets every fact it stands under\n│  the alternative may be left out"
                    )
                    && !refusal.contains("this arm is never taken"),
                "{body}
{refusal}"
            );
            let refusal = over(scrutinee, alone, body);
            assert_eq!(
                refusal.matches(told).count(),
                2,
                "{body}
{refusal}"
            );
        }
    }
}

// An error in an arm its scrutinee's indices rule out says the arm is never taken, and that it may be left out. `zero()` is a `Tag(0)` and the scrutinee a `Tag(1)`, so the arm is checked with no index solved and the bound its body needs has nothing behind it: the report keeps what failed and adds the two types that clash. So does the report on an arm that one variable of the indices forced two ways rules out, `Two(n, n)` against `(0, 1)`, whose goal the case would have refined.
#[test]
fn an_error_in_an_arm_the_indices_rule_out_says_the_arm_may_be_left_out() {
    let literal = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds, True}
        induct Tag: (Nat) -> Type
        | zero(): (0)
        | other(n: Nat): (n + 1)
        end
        def w(t: Tag(1)) -> Nat => match t | zero() => let _p: Holds(1 == 0) = True/qed(); 0 | other(_) => 0 end;
        /std/print("unreachable")
        "#,
    );
    assert!(
        literal.contains("type mismatch")
            && literal.contains(
                "this arm is never taken\n│  its case has type `Tag(0)` and its scrutinee has type `Tag(1)`"
            )
            && literal.contains("the arm may be left out"),
        "{literal}"
    );

    let variable = error(
        r#"
        use /std/{Nat, Eq}
        induct Two: (a: Nat, b: Nat) -> Type
        | mk(): (0, 1)
        end
        def f(n: Nat, h: Eq()(n, 7), x: Two(n, n)) -> Eq()(n, 7) => match x | mk() => h end;
        /std/print("unreachable")
        "#,
    );
    assert!(
        variable.contains(
            "this arm is never taken\n│  its case has type `Two(0, 1)` and its scrutinee has type `Two(n, n)`"
        ) && variable.contains("the arm may be left out"),
        "{variable}"
    );

    // A bound in it is proved, by what the indices say of one another, as one is in an arm whose guards contradict each other.
    let bound = |arms: &str| {
        fill!(
            r#"
        use /std/{Nat, print}
        use /std/Bool/{Holds}
        induct Tag: (Nat) -> Type
        | zero(): (0)
        | other(n: Nat): (n + 1)
        end
        def needs_zero(n: Nat, @ok: Holds(n == 0)) -> Nat => 7;
        def w(t: Tag(1)) -> Nat => match t ${arms} end;
        print("ok")
        "#,
            arms
        )
    };
    assert_eq!(
        typecheck(&bound("| zero() => needs_zero(1) | other(_) => 0")),
        Ok(())
    );
    assert!(
        error(&bound("| zero() => 0 | other(_) => needs_zero(1)")).contains("undischarged bound")
    );
}

/// A match on a value whose constructor is known names what the value holds, so its names and the parts are one: a number, a list, an `Option` and an indexed family matched twice, whatever other match stands between the two or after them, a call and a field as a local, a local under another name, one a literal's arm or an index made a number, a payload whose type names another, a constructor written out over a name and over a literal, and a local whose type names the value. The same claim of something else is refused.
#[test]
fn a_match_on_a_known_constructor_names_its_parts() {
    let source = |matched: &str| {
        fill!(
            r#"
            use /std/{Io, Nat, List, Option, Eq}
            induct Vect: (Nat) -> Type
            | nil(): (0)
            | cons(k: Nat, r: Vect(k)): (k + 1)
            end
            induct Pack: Type
            | pack(n: Nat, v: Vect(n))
            end
            induct Is: (o: Option(Nat)) -> Type
            | is(o: Option(Nat)): (o)
            end
            def down(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => m end;
            ${matched}
            Io/pure(())
            "#,
            matched
        )
    };

    for (matched, held, another) in [
        (
            "def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => match k | 0 => 0 | i + 1 => match n | 0 => 0 | m + 1 => CLAIM 1 end end end;",
            "let _: Eq()(m, k) = Eq/refl(); let _: Eq()(m, i + 1) = Eq/refl();",
            "let _: Eq()(m, i) = Eq/refl();",
        ),
        (
            "def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => match n | 0 => 0 | m + 1 => match k | 0 => 0 | i + 1 => CLAIM 1 end end end;",
            "let _: Eq()(m, k) = Eq/refl(); let _: Eq()(m, i + 1) = Eq/refl();",
            "let _: Eq()(m, i) = Eq/refl();",
        ),
        (
            "def f(l: List(Nat)) -> Nat => match l | [] => 0 | [h, ..t] => match t | [] => 0 | [b, ..s] => match l | [] => 0 | [a, ..r] => CLAIM 1 end end end;",
            "let _: Eq()(a, h) = Eq/refl(); let _: Eq()(r, t) = Eq/refl(); let _: Eq()(r, [b, ..s]) = Eq/refl();",
            "let _: Eq()(r, s) = Eq/refl();",
        ),
        (
            "def f(o: Option(Option(Nat))) -> Nat => match o | none() => 0 | some(w) => match w | none() => 0 | some(x) => match o | none() => 0 | some(u) => CLAIM 1 end end end;",
            "let _: Eq()(u, w) = Eq/refl(); let _: Eq()(u, Option/some(x)) = Eq/refl();",
            "let _: Eq()(u, Option/some(x + 1)) = Eq/refl();",
        ),
        (
            "def f(xs: List(Nat)) -> Nat => match List/length(xs) | 0 => 0 | k + 1 => match List/length(xs) | 0 => 0 | j + 1 => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq()(List/length(xs), j + 1) = Eq/refl();",
            "let _: Eq()(j, k + 1) = Eq/refl();",
        ),
        (
            "def f(xs: List(Nat)) -> Nat => match List/length(xs) | 0 => 0 | k + 1 => match k | 0 => 0 | i + 1 => match List/length(xs) | 0 => 0 | j + 1 => CLAIM 1 end end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq()(j, i + 1) = Eq/refl();",
            "let _: Eq()(j, i) = Eq/refl();",
        ),
        (
            "def f(p: {Nat, Nat}) -> Nat => match p.0 | 0 => 0 | k + 1 => match p.0 | 0 => 0 | j + 1 => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl();",
            "let _: Eq()(j, p.1) = Eq/refl();",
        ),
        (
            "def f(g: (Nat) -> List(Nat)) -> Nat => match g(1) | [] => 0 | [h, ..t] => match t | [] => 0 | [b, ..s] => match g(1) | [] => 0 | [a, ..r] => CLAIM 1 end end end;",
            "let _: Eq()(a, h) = Eq/refl(); let _: Eq()(r, t) = Eq/refl();",
            "let _: Eq()(r, s) = Eq/refl();",
        ),
        (
            "def f(g: (Nat) -> Option(Nat)) -> Nat => match g(1) | none() => 0 | some(w) => match g(1) | none() => 0 | some(u) => CLAIM 1 end end;",
            "let _: Eq()(u, w) = Eq/refl();",
            "let _: Eq()(u, w + 1) = Eq/refl();",
        ),
        (
            "def f(g: (Nat) -> Option(Nat)) -> Nat => match g(1) | none() => 0 | some(w) => match g(2) | none() => 0 | some(u) => CLAIM 1 end end;",
            "let _: Eq()(g(2), Option/some(u)) = Eq/refl();",
            "let _: Eq()(u, w) = Eq/refl();",
        ),
        (
            "def f(n: Nat, g: (n: Nat) -> Vect(n)) -> Nat => match g(n) | nil() => 0 | cons(k, r) => match g(n) | nil() => 0 | cons(j, q) => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq(@Vect(k))(q, r) = Eq/refl();",
            "let _: Eq()(j, k + 1) = Eq/refl();",
        ),
        (
            "def f(n: Nat) -> Nat => let x = n; match x | 0 => 0 | k + 1 => match k | 0 => 0 | i + 1 => match n | 0 => 0 | m + 1 => CLAIM 1 end end end;",
            "let _: Eq()(m, k) = Eq/refl();",
            "let _: Eq()(m, i) = Eq/refl();",
        ),
        (
            "def f(x: Nat, y: Nat, e: Eq()(x, y)) -> Nat => match e | refl() => match x | 0 => 0 | k + 1 => match y | 0 => 0 | m + 1 => CLAIM 1 end end end;",
            "let _: Eq()(m, k) = Eq/refl();",
            "let _: Eq()(m, k + 1) = Eq/refl();",
        ),
        (
            "def f(n: Nat) -> Nat => match n | 3 => match n | 0 => 0 | m + 1 => CLAIM 1 end | _ => 0 end;",
            "let _: Eq()(m, 2) = Eq/refl();",
            "let _: Eq()(m, 3) = Eq/refl();",
        ),
        (
            "def f(n: Nat, e: Eq()(n, 3)) -> Nat => match e | refl() => match n | 0 => 0 | m + 1 => CLAIM 1 end end;",
            "let _: Eq()(m, 2) = Eq/refl();",
            "let _: Eq()(m, 3) = Eq/refl();",
        ),
        (
            "def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => match n | 0 => 0 | j + 1 => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq()(n, k + 1) = Eq/refl(); let _: Eq()(down(k + 1), j) = Eq/refl();",
            "let _: Eq()(j, k + 1) = Eq/refl();",
        ),
        (
            "def f(l: List(Nat)) -> Nat => match l | [] => 0 | [h, ..t] => match l | [] => 0 | [g, ..r] => CLAIM 1 end end;",
            "let _: Eq()(g, h) = Eq/refl(); let _: Eq()(r, t) = Eq/refl();",
            "let _: Eq()(g, h + 1) = Eq/refl();",
        ),
        (
            "def f(o: Option(Nat)) -> Nat => match o | none() => 0 | some(w) => match o | none() => 0 | some(u) => CLAIM 1 end end;",
            "let _: Eq()(u, w) = Eq/refl(); let _: Eq()(o, Option/some(u)) = Eq/refl();",
            "let _: Eq()(u, w + 1) = Eq/refl();",
        ),
        (
            "def f(n: Nat, v: Vect(n)) -> Nat => match v | nil() => 0 | cons(k, r) => match v | nil() => 0 | cons(j, q) => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq(@Vect(k))(q, r) = Eq/refl();",
            "let _: Eq()(j, k + 1) = Eq/refl();",
        ),
        (
            "def f(p: Pack) -> Nat => match p | pack(n, v) => match p | pack(m, w) => CLAIM 1 end end;",
            "let _: Eq()(m, n) = Eq/refl(); let _: Eq(@Vect(n))(w, v) = Eq/refl();",
            "let _: Eq()(m, n + 1) = Eq/refl();",
        ),
        (
            "def f(n: Nat) -> Nat => match Option/some(n) | none() => 0 | some(u) => CLAIM 1 end;",
            "let _: Eq()(u, n) = Eq/refl();",
            "let _: Eq()(u, n + 1) = Eq/refl();",
        ),
        (
            "def f() -> Nat => match Option/some(3) | none() => 0 | some(u) => CLAIM 1 end;",
            "let _: Eq()(u, 3) = Eq/refl();",
            "let _: Eq()(u, 4) = Eq/refl();",
        ),
        (
            "def f(x: Option(Nat)) -> Nat => match x | none() => 0 | some(a) => let go(z: Is(x)) -> Is(x) => match x | none() => z | some(b) => CLAIM z end; 1 end;",
            "let _: Eq()(b, a) = Eq/refl();",
            "let _: Eq()(b, a + 1) = Eq/refl();",
        ),
    ] {
        typecheck(&source(&matched.replace("CLAIM", held)))
            .unwrap_or_else(|error| panic!("{matched}: {error}"));
        typecheck(&source(&matched.replace("CLAIM", another)))
            .expect_err("a name is what the value holds and nothing else");
    }
}

/// A part that is an expression leaves its match as it stands, one written so and one a proof made of the first match's name: its name stays a variable, which a match on a second payload that names it solves.
#[test]
fn a_part_that_is_an_expression_keeps_the_name_an_arm_gives_it() {
    let source = |told: &str| {
        fill!(
            r#"
            use /std/{Io, Nat, Eq}
            induct Vect: (Nat) -> Type
            | nil(): (0)
            | cons(k: Nat, r: Vect(k)): (k + 1)
            end
            induct Pack: Type
            | pack(n: Nat, v: Vect(n))
            end
            ${told}
            Io/pure(())
            "#,
            told
        )
    };

    for told in [
        "def told(f: (Nat) -> Nat, k: Nat, v: Vect(f(k))) -> Nat => match Pack/pack(f(k), v) | pack(n, w) => match w | nil() => 0 | cons(m, _) => let _: Eq()(n, CLAIM) = Eq/refl(); m end end;",
        "def told(f: (Nat) -> Nat, k: Nat, p: Pack, e: (n: Nat) -> Eq()(n, f(k))) -> Nat => match p | pack(o, v) => match e(o) | refl() => match p | pack(n, w) => match w | nil() => 0 | cons(m, _) => let _: Eq()(n, CLAIM) = Eq/refl(); m end end end end;",
    ] {
        typecheck(&source(&told.replace("CLAIM", "m + 1")))
            .unwrap_or_else(|error| panic!("{told}: {error}"));
        typecheck(&source(&told.replace("CLAIM", "m + 2")))
            .expect_err("the index is one past the payload");
    }
}

/// A call matched twice is taken apart once as a local is, so a bound on the call is met by a name of either match, whatever is matched between the two.
#[test]
fn a_call_matched_twice_is_taken_apart_once() {
    let source = |between: &str, index: &str| {
        fill!(
            r#"
            use /std/{Nat, List}
            def last(xs: List(Nat), n: Nat) -> Nat =>
                match List/length(xs)
                | 0 => 0
                | k + 1 => match ${between} | 0 => 50 | _ + 1 => match List/length(xs) | 0 => 100 | m + 1 => List/get(xs, ${index}) end end
                end;
            /std/print(Nat/to_str(last([4, 5, 6], 2)))
            "#,
            between,
            index
        )
    };

    for between in ["n", "k"] {
        assert_eq!(run(&source(between, "m")), b"6");
        typecheck(&source(between, "m + 1")).expect_err("one past the last element is no element");
    }
}

/// A type may match a call twice: what is built at the second match's name is at the type, there and where the type is read at a value.
#[test]
fn a_type_that_matches_a_call_twice_is_read_at_its_value() {
    let source = |built: &str, held: &str| {
        fill!(
            r#"
            use /std/{Nat, List}
            def same(xs: List(Nat)) -> List/Sized(Nat, List/length(xs)) =>
                match List/length(xs)
                | 0 => List/Sized/nil()
                | _ + 1 => match List/length(xs) | j + 1 => List/Sized/replicate(${built}, 0) end
                end;
            def T(xs: List(Nat)) -> Type =>
                match List/length(xs)
                | 0 => Nat
                | _ + 1 => match List/length(xs) | 0 => Nat | j + 1 => List/Sized(Nat, j) end
                end;
            def t: T([1, 2]) = List/Sized/replicate(${held}, 0);
            def sum(xs: List(Nat), g: (Nat) -> Nat) -> Nat =>
                match List/length(xs)
                | 0 => 0
                | k + 1 => match List/length(xs) | 0 => 0 | j + 1 => match j | 0 => g(k) | i + 1 => g(i) + k end end
                end;
            /std/print(Nat/to_str(sum([1, 2, 3], (n) => n)))
            "#,
            built,
            held
        )
    };

    assert_eq!(run(&source("j + 1", "1")), b"3");
    typecheck(&source("j", "1")).expect_err("the list is one longer than its predecessor");
    typecheck(&source("j + 1", "2")).expect_err("the predecessor of two is one");
}

/// An arm that a match around its own rules out answers what its match does where it stands, `k + 1` elements and never none, whatever is matched: a variable, a call, and a call at universe levels of its own. It may be left out, which its refusal says beside what the scrutinee is there.
#[test]
fn an_arm_ruled_out_around_its_match_answers_what_the_match_does() {
    for (binders, matched) in [
        ("n: Nat", "n"),
        ("xs: List(Nat)", "len(xs)"),
        ("xs: List(Nat)", "List/length(xs)"),
    ] {
        let source = |dead: &str| {
            fill!(
                r#"
                use /std/{Nat, List, print}
                def len(xs: List(Nat)) -> Nat => List/length(xs);
                def same(${binders}) -> List/Sized(Nat, ${matched}) =>
                    match ${matched}
                    | 0 => List/Sized/nil()
                    | k + 1 => match ${matched} ${dead} | _ + 1 => List/Sized/replicate(k + 1, 0) end
                    end;
                print("ok")
                "#,
                binders,
                matched,
                dead
            )
        };

        assert_eq!(run(&source("")), b"ok");
        assert_eq!(run(&source("| 0 => List/Sized/replicate(k + 1, 0)")), b"ok");

        let report = error(&source("| 0 => List/Sized/nil()"));
        assert!(
            report.contains("type mismatch")
                && report.contains(&format!(
                    "this arm is never taken\n│  its guard `{matched}` is always `k + 1`\n│  the arm may be left out"
                )),
            "{report}"
        );
    }
}

/// Two matches on one call are at levels of their own, and the second takes the first's names only where the two can be one instance. `above` puts `y`'s level over the first's, `t` standing within it, so a match on `y` there keeps its own name. Without the line the second's name is the first's.
#[test]
fn a_call_held_above_the_one_matched_first_keeps_its_own_names() {
    let source = |above: &str, second: &str| {
        fill!(
            r#"
            use /std/{Io, Nat, Eq}
            induct Code: pub Type | code(t: Type) end
            struct At(A: Type, a: A): pub Type { b: A }
            def g(n: Nat) -> Code => match n | 0 => Code/code(Nat) | _ + 1 => Code/code(Nat) end;
            def after(n: Nat) -> Nat =>
                match g(n)
                | code(t) =>
                    let y: Code = g(n);
                    ${above}
                    ${second}
                end;
            Io/pure(())
            "#,
            above,
            second
        )
    };
    let above = "let _: (Eq()(y, Code/code(At(Type, t)))) -> Nat = (_) => 0;";
    let named = "match y | code(s) => let _: Eq()(s, t) = Eq/refl(); 0 end";

    typecheck(&source(above, "match y | code(s) => 0 end")).expect("the name is the second's own");
    typecheck(&source("", named)).expect("the name is the first's");
    typecheck(&source(above, named)).expect_err("the two are apart in their levels");
}

/// The name a second match gives a number's predecessor is below the number wherever the match stands: before or after one on the first match's name, a proof by recursion at it ends, and so does one at the first match's name and at what the match between opened.
#[test]
fn a_recursion_on_a_second_matchs_name_ends_in_either_order() {
    let source = |arms: &str, at: &str| {
        fill!(
            r#"
            use /std/{Io, Nat, prove}
            use /std/Bool/{Holds}
            def low(n: Nat) -> Holds(0 <= n) =>
                match n
                | 0 => prove()
                | k + 1 => ${arms}
                end;
            Io/pure(())
            "#,
            arms = arms.replace("AT", at)
        )
    };

    for arms in [
        "match k | 0 => prove() | i + 1 => match n | 0 => prove() | m + 1 => let _: Holds(0 <= AT) = low(AT); prove() end end",
        "match n | 0 => prove() | m + 1 => match k | 0 => prove() | i + 1 => let _: Holds(0 <= AT) = low(AT); prove() end end",
    ] {
        for at in ["k", "m", "i"] {
            control(&source(arms, at), b"").loops(
                "/low",
                &[(
                    &format!("Holds(0 <= {at}) = low({at})"),
                    "Holds(0 <= n) = low(n)",
                )],
            );
        }
    }
}

/// A match on a value something else than an arm on it says the case of has names of its own, each below the value, so a proof by recursion at one ends: a number an index solved, with a match on what it was solved to around, and with one on the number itself before that; a number a proof made another that is matched; a call two proofs made of a number matched between; a call at a literal's arm; and a field a proof made a list.
#[test]
fn a_recursion_ends_on_a_name_of_a_value_known_otherwise() {
    for (proof, part, whole) in [
        (
            "def f(n: Nat, q: Nat, e: (x: Nat, y: Nat) -> Eq()(x, y)) -> Holds(0 <= n) => match e(n, q + 1) | refl() => match q | 0 => prove() | i + 1 => match n | 0 => prove() | m + 1 => let _: Holds(0 <= AT) = f(AT, q, e); prove() end end end;",
            "m",
            "n",
        ),
        (
            "def f(n: Nat, q: Nat, e: (x: Nat, y: Nat) -> Eq()(x, y)) -> Holds(0 <= n) => match e(n, q + 1) | refl() => match n | 0 => prove() | o + 1 => match q | 0 => prove() | i + 1 => match n | 0 => prove() | m + 1 => let _: Holds(0 <= AT) = f(AT, q, e); prove() end end end end;",
            "m",
            "n",
        ),
        (
            "def f(x: Nat, y: Nat, e: (x: Nat, y: Nat) -> Eq()(x, y)) -> Holds(0 <= y) => match e(x, y) | refl() => match x | 0 => prove() | k + 1 => match k | 0 => prove() | i + 1 => match y | 0 => prove() | m + 1 => let _: Holds(0 <= AT) = f(x, AT, e); prove() end end end end;",
            "m",
            "y",
        ),
        (
            "def same(n: Nat) -> Nat => n; def f(n: Nat, a: Nat, e: (x: Nat, y: Nat) -> Eq()(x, y)) -> Holds(0 <= n) => match same(n) | 0 => prove() | k + 1 => match a | 0 => prove() | p + 1 => match k | 0 => prove() | i + 1 => match e(p, i + 1) | refl() => match same(n) | 0 => prove() | m + 1 => let _: Holds(0 <= AT) = f(AT, a, e); prove() end end end end end;",
            "m",
            "n",
        ),
        (
            "def same(n: Nat) -> Nat => n; def f(n: Nat) -> Holds(0 <= n) => match same(n) | 3 => match same(n) | 0 => prove() | j + 1 => let _: Holds(0 <= AT) = f(AT); prove() end | _ => prove() end;",
            "j",
            "n",
        ),
        (
            "struct Node: Type { kids: List(Node) } def f(t: Node, a: Node, b: List(Node), e: (x: List(Node), y: List(Node)) -> Eq()(x, y)) -> Holds(true) => match e(t.kids, [a, ..b]) | refl() => match t.kids | [] => prove() | [h, ..r] => let _: Holds(true) = f(AT, a, b, e); prove() end end;",
            "h",
            "t",
        ),
    ] {
        let source = |at: &str| {
            fill!(
                r#"
                use /std/{Io, Nat, List, Eq, prove}
                use /std/Bool/{Holds}
                ${proof}
                Io/pure(())
                "#,
                proof = proof.replace("AT", at)
            )
        };

        let called = |at: &str| {
            let call = proof
                .split_once("let _: ")
                .expect("the proof calls itself")
                .1;
            let call = call.split_once(';').expect("the call is a binding").0;
            call.replace("AT", at)
        };
        control(&source(part), b"").loops("/f", &[(&called(part), &called(whole))]);
    }
}

/// What the arm of a second match answers may wait for a type settled past both, as a pair does at a type nothing states: it names the value's parts there as it does where nothing waits.
#[test]
fn a_second_match_answers_a_pair_whose_type_nothing_states() {
    let source = r#"
        use /std/{Nat, List, Str}

        def number(n: Nat) -> Nat =>
            let r = match n | 0 => (0, 0) | k + 1 => match n | 0 => (0, 0) | j + 1 => (j, k) end end;
            r.0 + r.1;
        def list(l: List(Nat)) -> Nat =>
            let r = match l
                | [] => (0, 0)
                | [_, .._] => match l | [] => (0, 0) | [h, ..t] => (h, List/length(t)) end
                end;
            r.0 + r.1;

        /std/print(Str/concat(Nat/to_str(number(4)), Str/concat(" ", Nat/to_str(list([5, 1, 1])))))
        "#;

    assert_eq!(run(source), b"6 7");
}

/// A match in a type is one match, however often the type is copied. Each call hands the type of the one inside it on in a hidden argument, so the third holds a match on a value inside an arm on the same value, and is elaborated again there. It is given back as it was built: written away for what the arm says, it would leave one type spelled two ways, which conversion, assuming no case equation, holds apart. Two calls hold no such match, and a type that does differ is refused.
#[test]
fn a_match_in_a_type_a_call_copies_is_given_back_as_it_was_built() {
    for (type_, first, second) in [
        ("Nat", "0", "k + 1"),
        ("List(Nat)", "[]", "[k, ..r]"),
        ("Option(Nat)", "none()", "some(k)"),
        ("Nat", "3", "_"),
        ("Bool", "false", "true"),
    ] {
        let source = |shown: &str| {
            fill!(
                r#"
                use /std/{Io, Nat, Bool, List, Option}
                def grow(x: ${type_}, @A: Type, a: A) -> match x | ${first} => (A) -> Nat | ${second} => List(A) end =>
                    match x | ${first} => (_) => 0 | ${second} => [a] end;
                def shown(x: ${type_}, n: Nat) -> Nat =>
                    let _ = ${shown};
                    0;
                Io/pure(())
                "#,
                type_,
                first,
                second,
                shown
            )
        };

        for shown in ["grow(x, grow(x, n))", "grow(x, grow(x, grow(x, n)))"] {
            typecheck(&source(shown)).unwrap_or_else(|error| panic!("{type_}: {error}"));
        }
        typecheck(&source("grow(x, grow(x, @Nat, grow(x, n)))"))
            .expect_err("what a call answers is no `Nat`");
    }
}

/// Nor is anything else in such a type spelled by what an arm around it says. The instance a match on a proof states, the element type of a match on a list and the domain of a function each name `n`, stand in an arm on `n` once the call around them is typed, and are left as they were: `k + 1` in their place is `n` in that arm alone. So is a domain that is a match on `n` itself, which that arm would write as the case it takes.
#[test]
fn what_an_arm_says_is_spelled_into_no_type_a_call_copies() {
    for (type_, equal, zero, value) in [
        ("Nat", "Eq()", "0", "match p | refl() => 5 end"),
        ("Nat", "Eq()", "0", "match l | [] => 5 | [_, .._] => 6 end"),
        (
            "(Tag(x)) -> Nat",
            "Eq(@((Tag(x)) -> Nat))",
            "(_) => 0",
            "(t) => 0",
        ),
        (
            "(match x | 0 => Nat | k + 1 => Tag(k) end) -> Nat",
            "Eq(@((match x | 0 => Nat | k + 1 => Tag(k) end) -> Nat))",
            "(_) => 0",
            "(t) => 0",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Io, Nat, Eq, List}
            induct Tag: (Nat) -> Type
            | tag(n: Nat): (n)
            end
            def f(n: Nat, m: Nat, p: Eq()(n, m), l: List(Tag(n)),
                  wrap: (x: Nat, g: ${type_}) -> ${equal}(match x | 0 => ${zero} | _ + 1 => g end, g)) -> Nat =>
                let _ = Eq/sym(wrap(n, ${value}));
                0;
            Io/pure(())
            "#,
            type_,
            equal,
            zero,
            value
        );

        typecheck(&source).unwrap_or_else(|error| panic!("{value}: {error}"));
    }
}

/// A second match in such a type is still its arm where that is the same type to conversion, which may be all that types it. A proof is, whatever it holds: `both` takes an equation between the outer arm's `k` and the inner one's `j`, and `q` says it of `k` alone. So is a match under an arm the program wrote, which is in force around every copy: `Is(k, v)` is a type only where `k` is that arm's `j`.
#[test]
fn a_second_match_in_a_type_a_call_copies_is_its_arm_where_conversion_holds_the_two_one() {
    let proof = r#"
        use /std/{Io, Nat, Eq, Option}
        def both(k: Nat, j: Nat, e: Eq()(Option/some(k), Option/some(j)))
            -> Eq()(Option/some(k), Option/some(j)) => e;
        def f(n: Option(Nat), q: Eq()(n, n),
              keep: (x: Option(Nat), y: Option(Nat), e: Eq()(x, y)) -> Nat,
              said: (x: Option(Nat), y: Option(Nat), e: Eq()(x, y)) ->
                  Eq()(keep(x, y, match x
                      | none() => e
                      | some(k) => match y | none() => e | some(j) => both(k, j, e) end
                      end), 0)) -> Nat =>
            let _ = Eq/sym(said(n, n, q));
            0;
        Io/pure(())
        "#;
    let written = r#"
        use /std/{Io, Nat, List}
        induct Vect: (Nat) -> Type
        | nil(): (0)
        | cons(k: Nat, r: Vect(k)): (k + 1)
        end
        induct Is: (k: Nat, v: Vect(k + 1)) -> Type
        | is(k: Nat, v: Vect(k + 1)): (k, v)
        end
        def at(n: Nat, v: Vect(n)) -> List(match n | 0 => Nat | k + 1 => Is(k, v) end) => [];
        def same(@A: Type, a: A) -> A => a;
        def shown(n: Nat, v: Vect(n)) -> Nat =>
            match v | nil() => 0 | cons(j, r) => let _ = same(at(n, Vect/cons(j, r))); 1 end;
        Io/pure(())
        "#;

    for source in [proof, written] {
        typecheck(source).unwrap_or_else(|error| panic!("{error}"));
    }
}

/// A second match on a value runs as the first one's arm does: it answers what the value holds, and a recursion on its names descends as one on the first match's does.
#[test]
fn a_value_matched_twice_is_taken_apart_once() {
    let source = r#"
        use /std/{Nat, List, Str}

        def sum(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match n | 0 => 100 | j + 1 => k + 1 + sum(j) end
            end;
        def total(l: List(Nat)) -> Nat =>
            match l
            | [] => 0
            | [h, ..t] => match l | [] => 100 | [g, ..r] => h + g + total(r) end
            end;

        /std/print(Str/concat(Nat/to_str(sum(4)), Str/concat(" ", Nat/to_str(total([1, 2, 3])))))
        "#;

    assert_eq!(run(source), b"10 12");
}

fn beside_a_guard(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{Holds}
        induct C: pub Type | a() | b() | c() end
        induct Tag: (Nat) -> Type | zero(): (0) | other(n: Nat): (n + 1) end
        def at(v: C) -> Nat => match v | a() => 0 | b() => 1 | c() => 2 end;
        def needs(n: Nat, @_: Holds(0 < n)) -> Nat => n;
        def f(v: C, w: Bool, n: Nat, t: Tag(1)) -> Nat => ${body};
        /std/print("")
        "#,
        body
    )
}

/// A reason found where one alternative was typed is told of that alternative, which may be left out, and never of its arm, which a value of another takes: a guard around the match that the alternative contradicts, whether it is reached at one place or at two, and its indices. Beside each, the arm of that alternative alone, which is told, and the match without it, which is accepted.
#[test]
fn a_reason_found_under_one_alternative_is_told_of_it_and_not_of_its_arm() {
    let guarded = |inner: &str| {
        beside_a_guard(&format!(
            "match at(v) == 1 | true => 0 | false => {inner} end"
        ))
    };
    let guard = "in it the guard `at(v) == 1` is always `true`";
    for (several, alone, without, reason) in [
        (
            guarded("match v | a() => 1 | b() | c() => \"x\" end"),
            guarded("match v | a() => 1 | b() => \"x\" | c() => 2 end"),
            guarded("match v | a() => 1 | c() => 2 end"),
            guard,
        ),
        (
            guarded(
                "match (w, v) | (true, a()) => 1 | (_, b()) | (_, c()) => \"x\" | (false, a()) => 0 end",
            ),
            guarded(
                "match (w, v) | (true, a()) => 1 | (_, b()) => \"x\" | (_, c()) => 2 | (false, a()) => 0 end",
            ),
            guarded("match (w, v) | (true, a()) => 1 | (_, c()) => 2 | (false, a()) => 0 end"),
            guard,
        ),
        (
            beside_a_guard("match t | zero() | other(_) => \"x\" end"),
            beside_a_guard("match t | zero() => \"x\" | other(_) => 2 end"),
            beside_a_guard("match t | other(_) => 2 end"),
            "its case has type `Tag(0)` and its scrutinee has type `Tag(1)`",
        ),
    ] {
        let refusal = error(&several);
        let told = format!(
            "no value takes this alternative\n│  {reason}\n│  the alternative may be left out"
        );
        assert_eq!(refusal.matches(&told).count(), 1, "{refusal}");
        assert!(!refusal.contains("this arm is never taken"), "{refusal}");

        let refusal = error(&alone);
        let told = format!("this arm is never taken\n│  {reason}\n│  the arm may be left out");
        assert_eq!(refusal.matches(&told).count(), 1, "{refusal}");
        assert_eq!(typecheck(&without), Ok(()));
    }
}

/// Under one alternative of an arm around, nothing is said of leaving out what no value takes, since a value of another may take it: neither an arm in the body nor an alternative of a match there. An arm around the whole match is told as ever, with a bound given up in the body too.
#[test]
fn what_no_value_takes_under_one_alternative_is_not_said_to_be_left_out() {
    for (body, told) in [
        (
            "match v | a() => 1 | b() | c() => match at(v) == 1 | true => 2 | false => \"x\" end end",
            "this arm is never taken",
        ),
        (
            "match n | 0 | 1 => match at(v) == n + 1 | true => 0 | false => match v | a() => 1 | b() | c() => \"x\" end end | _ => 2 end",
            "no value takes this alternative",
        ),
    ] {
        let refusal = error(&beside_a_guard(body));
        assert!(
            refusal.contains(told) && !refusal.contains("may be left out"),
            "{refusal}"
        );
    }

    let around = error(&beside_a_guard(
        "match w | true => match w | true => 0 | false => match v | a() => 1 | b() | c() => needs(0) end end | false => 2 end",
    ));
    assert!(
        around.contains("undischarged bound")
            && around.contains(
                "this arm is never taken\n│  its guard `w` is always `true`\n│  the arm may be left out"
            ),
        "{around}"
    );
}

/// A row reached at several cases is typed once, on its own cases, so what rules out the first case that reached it says nothing of its arm, which a value of another takes.
#[test]
fn a_row_reached_at_several_cases_is_not_told_of_the_first_of_them() {
    for value in ["0", "3"] {
        let refusal = error(&beside_a_guard(&format!(
            "match at(v) == {value} | true => 0 | false => match (v, w) | (a(), true) => 1 | (b(), true) => 2 | (c(), true) => 3 | (_, false) => \"x\" end end"
        )));
        assert!(
            refusal.starts_with("type mismatch") && !refusal.contains("never taken"),
            "{refusal}"
        );
    }
}

/// A refusal names every dead arm around it, innermost first, however deep they nest: they are one wrapper of the refusal, so no walk over it needs room for that depth.
#[test]
fn a_refusal_in_a_nest_of_dead_arms_names_each() {
    const DEPTH: usize = 2_500;

    let nested = (0..DEPTH).fold("true".to_string(), |inner, _| {
        format!("match 0 | 0 => 0 | _ + 1 => {inner} end")
    });
    let error = error(&format!(
        "use /std/{{Nat, print}}\ndef f(x: Nat) -> Nat => {nested};\nprint(\"x\")\n"
    ));

    assert_eq!(error.matches("this arm is never taken").count(), DEPTH);
}

/// The arms around a refusal are told in the order they stand, innermost first, whichever is never taken and whichever is one of several alternatives. That a body is typed for each alternative is said once.
#[test]
fn a_refusal_tells_the_arms_around_it_in_the_order_they_stand() {
    let source = r#"
        use /std/{Nat, print}
        induct Either: Type
        | left(Nat)
        | right(Nat)
        end
        induct Turn: Type
        | first(Nat)
        | second(Nat)
        end
        def next(e: Either, t: Turn) -> Nat =>
            match t
            | first(_) | second(_) =>
                match 0
                | 0 => 0
                | _ + 1 =>
                    match e
                    | left(_) | right(_) => match 1 | 0 => true | _ + 1 => 0 end
                    end
                end
            end;
        print("x")
        "#;

    let error = error(source);
    let told = [
        "its scrutinee is `1`",
        "under the alternative `left(_)`",
        "an arm's body is typed for each alternative",
        "its scrutinee is `0`",
        "under the alternative `first(_)`",
    ]
    .map(|fact| error.find(fact));
    assert!(
        told.iter().all(Option::is_some) && told.is_sorted(),
        "unexpected error: {error}"
    );
    assert_eq!(error.matches("an arm's body is typed").count(), 1);
}
