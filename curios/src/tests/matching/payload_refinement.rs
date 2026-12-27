//! What an arm learns from its scrutinee's payload: the value it carried, kept through arithmetic and a refinement key, and the equations it may not assume.

use {crate::test_support::*, curios_common::fill, curios_native::test_support::*};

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

        let refined(t : Nat, b : Bool) -> Str =>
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

        let head_opt(@V : Type, l : L(V)) -> Option(V) =>
            match l | nil() => Option/none() | cons(h, t) => Option/some(h) end;

        let carried : Eq()(head_opt(L/cons(7, L/nil())), Option/some(7)) = Eq/refl();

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

        let head_opt(@V : Type, l : L(V)) -> Option(V) =>
            match l | nil() => Option/none() | cons(h, t) => Option/some(h) end;

        let carried : Eq()(head_opt(L/cons(7, L/nil())), Option/some(8)) = Eq/refl();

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

        let build(n : Nat, acc : L) -> L =>
            match n
            | 0 => acc
            | m + 1 => build(m, L/cons(m, acc))
            end;

        let total(c : L, acc : Nat) -> Nat =>
            match c
            | stop(z) => acc + z
            | cons(v, tail) => total(tail, acc + v)
            end;

        let entry() -> /std/Io({}) =>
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

// An error in an arm its scrutinee's indices rule out says the arm is never taken, and that it may be left out. `zero()` is a `Tag(0)` and the scrutinee a `Tag(1)`, so the arm is checked with no index solved and the bound its body needs has nothing behind it: the report keeps what failed and adds the two types that clash. So does the report on an arm that one variable of the indices forced two ways rules out, `Two(n, n)` against `(0, 1)`, whose goal the case would have refined.
#[test]
fn an_error_in_an_arm_the_indices_rule_out_says_the_arm_may_be_left_out() {
    let literal = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        induct Tag: (Nat) -> Type
        | zero(): (0)
        | other(n: Nat): (n + 1)
        end
        let needs_zero(n: Nat, @ok: Holds(n == 0)) -> Nat => 7;
        let w(t: Tag(1)) -> Nat => match t | zero() => needs_zero(1) | other(_) => 0 end;
        /std/print("unreachable")
        "#,
    );
    assert!(
        literal.contains("the bound `ok` of `needs_zero` was not discharged")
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
        let f(n: Nat, h: Eq()(n, 7), x: Two(n, n)) -> Eq()(n, 7) => match x | mk() => h end;
        /std/print("unreachable")
        "#,
    );
    assert!(
        variable.contains(
            "this arm is never taken\n│  its case has type `Two(0, 1)` and its scrutinee has type `Two(n, n)`"
        ) && variable.contains("the arm may be left out"),
        "{variable}"
    );
}

/// A match on a value whose constructor is known names what the value holds, so its names and the parts are one: a number, a list, an `Option` and an indexed family matched twice, a payload whose type names another, a constructor written out over a name and over a literal, and a local whose type names the value. The same claim of something else is refused.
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
            let down(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => m end;
            ${matched}
            Io/pure(())
            "#,
            matched
        )
    };

    for (matched, held, another) in [
        (
            "let f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => match n | 0 => 0 | j + 1 => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq()(n, k + 1) = Eq/refl(); let _: Eq()(down(k + 1), j) = Eq/refl();",
            "let _: Eq()(j, k + 1) = Eq/refl();",
        ),
        (
            "let f(l: List(Nat)) -> Nat => match l | [] => 0 | [h, ..t] => match l | [] => 0 | [g, ..r] => CLAIM 1 end end;",
            "let _: Eq()(g, h) = Eq/refl(); let _: Eq()(r, t) = Eq/refl();",
            "let _: Eq()(g, h + 1) = Eq/refl();",
        ),
        (
            "let f(o: Option(Nat)) -> Nat => match o | none() => 0 | some(w) => match o | none() => 0 | some(u) => CLAIM 1 end end;",
            "let _: Eq()(u, w) = Eq/refl(); let _: Eq()(o, Option/some(u)) = Eq/refl();",
            "let _: Eq()(u, w + 1) = Eq/refl();",
        ),
        (
            "let f(n: Nat, v: Vect(n)) -> Nat => match v | nil() => 0 | cons(k, r) => match v | nil() => 0 | cons(j, q) => CLAIM 1 end end;",
            "let _: Eq()(j, k) = Eq/refl(); let _: Eq(@Vect(k))(q, r) = Eq/refl();",
            "let _: Eq()(j, k + 1) = Eq/refl();",
        ),
        (
            "let f(p: Pack) -> Nat => match p | pack(n, v) => match p | pack(m, w) => CLAIM 1 end end;",
            "let _: Eq()(m, n) = Eq/refl(); let _: Eq(@Vect(n))(w, v) = Eq/refl();",
            "let _: Eq()(m, n + 1) = Eq/refl();",
        ),
        (
            "let f(n: Nat) -> Nat => match Option/some(n) | none() => 0 | some(u) => CLAIM 1 end;",
            "let _: Eq()(u, n) = Eq/refl();",
            "let _: Eq()(u, n + 1) = Eq/refl();",
        ),
        (
            "let f() -> Nat => match Option/some(3) | none() => 0 | some(u) => CLAIM 1 end;",
            "let _: Eq()(u, 3) = Eq/refl();",
            "let _: Eq()(u, 4) = Eq/refl();",
        ),
        (
            "let f(x: Option(Nat)) -> Nat => match x | none() => 0 | some(a) => let go(z: Is(x)) -> Is(x) => match x | none() => z | some(b) => CLAIM z end; 1 end;",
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

/// A part that is an expression leaves its match as it stands: its name stays a variable, which a match on a second payload that names it solves.
#[test]
fn a_part_that_is_an_expression_keeps_the_name_an_arm_gives_it() {
    let source = |claim: &str| {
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
            let told(f: (Nat) -> Nat, k: Nat, v: Vect(f(k))) -> Nat =>
                match Pack/pack(f(k), v)
                | pack(n, w) =>
                    match w
                    | nil() => 0
                    | cons(m, _) => let _: Eq()(n, ${claim}) = Eq/refl(); m
                    end
                end;
            Io/pure(())
            "#,
            claim
        )
    };

    typecheck(&source("m + 1")).expect("the index is solved for the name");
    typecheck(&source("m + 2")).expect_err("the index is one past the payload");
}

/// What the arm of a second match answers may wait for a type settled past both, as a pair does at a type nothing states: it names the value's parts there as it does where nothing waits.
#[test]
fn a_second_match_answers_a_pair_whose_type_nothing_states() {
    let source = r#"
        use /std/{Nat, List, Str}

        let number(n: Nat) -> Nat =>
            let r = match n | 0 => (0, 0) | k + 1 => match n | 0 => (0, 0) | j + 1 => (j, k) end end;
            r.0 + r.1;
        let list(l: List(Nat)) -> Nat =>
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
    ] {
        let source = |shown: &str| {
            fill!(
                r#"
                use /std/{Io, Nat, List, Option}
                let grow(x: ${type_}, @A: Type, a: A) -> match x | ${first} => (A) -> Nat | ${second} => List(A) end =>
                    match x | ${first} => (_) => 0 | ${second} => [a] end;
                let shown(x: ${type_}, n: Nat) -> Nat =>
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
            let f(n: Nat, m: Nat, p: Eq()(n, m), l: List(Tag(n)),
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
        let both(k: Nat, j: Nat, e: Eq()(Option/some(k), Option/some(j)))
            -> Eq()(Option/some(k), Option/some(j)) => e;
        let f(n: Option(Nat), q: Eq()(n, n),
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
        let at(n: Nat, v: Vect(n)) -> List(match n | 0 => Nat | k + 1 => Is(k, v) end) => [];
        let same(@A: Type, a: A) -> A => a;
        let shown(n: Nat, v: Vect(n)) -> Nat =>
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

        let sum(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match n | 0 => 100 | j + 1 => k + 1 + sum(j) end
            end;
        let total(l: List(Nat)) -> Nat =>
            match l
            | [] => 0
            | [h, ..t] => match l | [] => 100 | [g, ..r] => h + g + total(r) end
            end;

        /std/print(Str/concat(Nat/to_str(sum(4)), Str/concat(" ", Nat/to_str(total([1, 2, 3])))))
        "#;

    assert_eq!(run(source), b"10 12");
}
