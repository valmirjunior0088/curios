//! What a proposition may be eliminated into: data where no constructor applies, another proposition always, and a cast along a proof that runs none of it.

use {super::test_support::*, crate::test_support::*, curios_elab::Error};

// The large-elimination guard, in the direction that matters for soundness. Every `Box` is definitionally equal to every other by proof irrelevance, so reading a `Nat` back out of one would make 0 and 7 convertible. The control takes the same `Box` apart into a proposition.
#[test]
fn a_multi_constructor_proposition_cannot_be_eliminated_into_data() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        induct Box : pub Prop
        | mk(n : Nat)
        end

        def extract(b : Box) -> True =>
            match b
            | mk(n) => True/qed()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("-> True =>", "-> Nat =>"),
        ("| mk(n) => True/qed()", "| mk(n) => n"),
        ("/std/print(\"ok\")", "extract(Box/mk(7))"),
    ])
    .by_elaborator_in("/extract", |error| {
        matches!(error, Error::LargeElimOfProp { .. })
    });
}

// A proposition that holds proofs alone is no more matched into data than another, and what a program wants of it is one of them, which a match that answers it takes out. So the refusal says that, where there is a proof to take out: not of a proposition that holds a number, nor of a match that names none of what it holds.
#[test]
fn a_proof_a_proposition_holds_is_taken_out_by_a_match_of_its_own() {
    let program = |body: &str| {
        r#"
        use /std/{Nat, List}
        use /std/Bool/{Holds}

        induct Both(P: Prop, Q: Prop): Prop | both(P, Q) end
        induct Some: Prop | some(n: Nat) end

        def f(xs: List(Nat), i: Nat, h: Both(Holds(i < List/length(xs)), Holds(0 < i)), s: Some) -> Nat =>
            BODY;

        /std/print("ok")
        "#
        .replace("BODY", body)
    };
    let way_out = "│  a match that answers one of the proofs it holds is allowed\n│  take out each proof used here by one, in a `let` above";

    // An arm `_` alone takes nothing apart, so nothing is matched there.
    for body in [
        "let inside: Holds(i < List/length(xs)) = match h | both(inside, _) => inside end; List/get(xs, i, @inside)",
        "match h | _ => 0 end",
    ] {
        typecheck(&program(body)).unwrap_or_else(|refusal| panic!("`{body}`: {refusal}"));
    }
    for (body, has_one) in [
        (
            "match h | both(inside, _) => List/get(xs, i, @inside) end",
            true,
        ),
        ("match h | both(_, _) => 0 end", true),
        ("match s | some(n) => n end", false),
    ] {
        let refusal = typecheck(&program(body)).expect_err("a proof is matched into data");
        assert!(
            refusal.contains("proof matched into data") && refusal.contains(way_out) == has_one,
            "`{body}`: {refusal}"
        );
    }
}

// The same guard, in the direction that matters for the language staying usable. A guard that rejected these would be indistinguishable from one that rejected everything, and `ex falso` and transport are both load-bearing: `/std/Eq/subst` in the prelude is the singleton case.
#[test]
fn an_empty_proposition_still_eliminates_into_data() {
    assert_eq!(run(AN_EMPTY_PROPOSITION_STILL_ELIMINATES_INTO_DATA), b"0");
}

#[test]
fn a_proposition_still_eliminates_into_another_proposition() {
    assert_eq!(
        run(A_PROPOSITION_STILL_ELIMINATES_INTO_ANOTHER_PROPOSITION),
        b"1"
    );
}

// The guard's other refusal: one constructor, holding a proof no index pins. Nothing a program computes could tell which proof it was handed, but the arm is handed the proof the match was given, and a recursion along it has a type reduce the lemma that built it. `f` is that recursion on an accessibility proof, the elimination whose conversion Carneiro (*The Type Theory of Lean*, 2019, §3.1) shows no checker decides transitively: two proofs at one recursive call reduce through different eliminations, and nothing reconciles the calls one step further on. The control takes the same proposition apart into a proposition, which is how an accessibility proof is inverted.
#[test]
fn a_proposition_holding_a_proof_cannot_be_eliminated_into_data() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        induct Accessible(@A : Type, R : (A, A) -> Prop) : (A) -> Prop
        | intro(@x : A, below : (y : A, r : R(y, x)) -> Accessible(R)(y)) : (x)
        end

        def R(y : Nat, x : Nat) -> Prop => Holds(x < y);

        def inv(n : Nat, a : Accessible(R)(n)) -> (y : Nat, r : R(y, n)) -> Accessible(R)(y) =>
            (y, r) => match a | intro(@_, below) => below(y, r) end;

        /std/print(Nat/to_str(1))
        "#,
        b"1",
    )
    .refused(&[
        ("def inv(n : Nat, a : Accessible(R)(n)) -> (y : Nat, r : R(y, n)) -> Accessible(R)(y) =>\n            (y, r) => match a | intro(@_, below) => below(y, r) end;", "def f(n : Nat, lt : (k : Nat) -> Holds(k < k + 1), a : Accessible(R)(n)) -> Nat =>\n            match a | intro(@_, below) => f(n + 1, lt, below(n + 1, lt(n))) end;"),
    ])
    .by_elaborator_in("/f", |error| matches!(error, Error::LargeElimOfProp { .. }));
}

// The guard counts the constructors a family declares, in the elaborator as in the certifier. `Side(n, 0)` leaves `left` alone and its payload is the index, so a guard that counted the arms the index left would admit `which`, which the certifier refuses. The refusal is the elaborator's own. The control's `Side` declares `left` alone, whose payload the index pins.
#[test]
fn a_constructor_an_index_rules_out_still_counts() {
    control(
        r#"
        use /std/{Nat}

        induct Side : (Nat, Nat) -> pub Prop
        | left(@a : Nat) : (a, 0)
        end

        def which(@n : Nat, p : Side(n, 0)) -> Nat => match p | left(@a) => a + 1 end;

        /std/print(Nat/to_str(which(Side/left(@41))))
        "#,
        b"42",
    )
    .refused(&[(
        "        | left(@a : Nat) : (a, 0)\n",
        "        | left(@a : Nat) : (a, 0)\n        | right(@a : Nat) : (a, 1)\n",
    )])
    .by_elaborator_in(
        "/which",
        |error| matches!(error, Error::LargeElimOfProp { name, .. } if *name == global("/Side")),
    );
}

// A match that takes a proposition into data fires on its scrutinee's indices, with the proof unreduced. `p` is a hypothesis, so no reduction takes it to `refl`, and conversion already holds `a + b` and `plus(a, b)` one number: the cast along it is its argument.
#[test]
fn a_cast_along_a_hypothesis_conversion_equates_is_its_argument() {
    assert_eq!(
        run(A_CAST_ALONG_A_HYPOTHESIS_CONVERSION_EQUATES_IS_ITS_ARGUMENT),
        b"1"
    );
}

// The match states the instance it eliminates and reads nothing of its scrutinee, so a proof written as a `let` or as a function applied where it stands is read no more than a hypothesis is: a cast along either is the cast along the hypothesis.
#[test]
fn a_cast_along_a_proof_written_as_a_redex_is_its_argument() {
    assert_eq!(
        run(A_CAST_ALONG_A_PROOF_WRITTEN_AS_A_REDEX_IS_ITS_ARGUMENT),
        b"1"
    );
}

// Where conversion does not hold the two ends one, the cast stands, at two variables as at a sum and its operands exchanged. Its statement is true, and proved by matching on `p`; a rule that fired on the shape of the match alone would accept it by reflexivity. The control is the cast along a hypothesis whose ends conversion holds one, where it is its argument.
#[test]
fn a_cast_along_a_hypothesis_whose_ends_differ_stands() {
    let control = control(
        r#"
        use /std/{Eq, Nat}

        def plus(x : Nat, y : Nat) -> Nat => x + y;
        def along(a : Nat, b : Nat, p : Eq()(a + b, plus(a, b)), v : Nat) -> Eq()(Eq/subst((_) => Nat, p, v), v) =>
            Eq/refl();

        /std/print(Nat/to_str(1))
        "#,
        b"1",
    );
    for ends in ["p : Eq()(a, b)", "p : Eq()(a + b, b + a)"] {
        control
            .refused(&[("p : Eq()(a + b, plus(a, b))", ends)])
            .by_elaborator_in("/along", |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
    }
}

// No checker reduces a proof to take it into data. `slow(n)` proves `n = n` by an induction that reads its hypothesis, so at a hundred billion its proof is a hundred billion steps from `refl`, and a cast that reduced it to fire would run out of steps: closed, the cast is its argument outright; open, `slow(n)` is stuck on `n` and the indices are one all the same; and where a closed match's arm names a payload its equations leave open, as `inner`'s does, the closed machine is handed the payload the instance the match states says and evaluates no more of the proof. The running program casts along it too, with the proof erased.
#[test]
fn a_cast_along_a_lemma_runs_none_of_the_lemma() {
    assert_eq!(run(A_CAST_ALONG_A_LEMMA_RUNS_NONE_OF_THE_LEMMA), b"7");
}

// An arm may name the payload its indices pin. Where the arm's equations hold the two one, as in `z_of`, the elaborator writes the name as the index; where they leave it open, as in `inner`, whose two indices `x + 1` and `y + 1` do not unify, the arm keeps the name and reduction binds it to the index. Either way the match fires with its proof unreduced: each scrutinee here is a hypothesis. `boxed` is `inner` over a constructor that takes a level: each `Option/some` written takes one of its own until its declaration closes, and the two instances the indices stand at are held to one where the match fires.
#[test]
fn an_arm_that_names_a_pinned_payload_reads_the_index() {
    assert_eq!(
        run(AN_ARM_THAT_NAMES_A_PINNED_PAYLOAD_READS_THE_INDEX),
        b"42"
    );
}

// **A match that takes a proposition into data states the instance it eliminates, and fires on it.** `read` is `g(b)` wherever it stands, its proof unreduced, so a hypothesis about it is one about `g(b)`; and under a case of `b` it is its arm at that case, by the substitution into the term and by nothing read off what `p` is assumed at. The soundness board's elimination part holds the program that forged `False` where the match read that type instead.
#[test]
fn a_match_on_a_pinned_proof_is_its_arm_at_the_index_under_every_case() {
    assert_eq!(
        run(A_MATCH_ON_A_PINNED_PROOF_IS_ITS_ARM_AT_THE_INDEX_UNDER_EVERY_CASE),
        b"ok"
    );
}

// The row's stated attack shape, answered: "a proposition arrived at by *formation* rather than by declaration, carrying something the guards above only ever check where a declaration is consulted". The large-elimination guard is one of those guards, and it does *not* only check where a declaration is consulted — it asks `sort_of`, which computes formation. So eliminating a two-constructor proposition into an anonymous Σ of `Nat`s is refused exactly as into a bare `Nat`. A proposition eliminated into a proposition needs no condition at all. The control is the same elimination into an anonymous Σ of proofs.
#[test]
fn a_proposition_may_not_be_eliminated_into_a_formed_type() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Two : pub Prop
        | a()
        | b()
        end

        def into_record(t : Two) -> {Eq()(0, 0), Eq()(1, 1)} =>
            match t
            | a() => (Eq/refl(), Eq/refl())
            | b() => (Eq/refl(), Eq/refl())
            end;

        /std/print(Nat/to_str(1))
        "#,
        b"1",
    )
    .refused(&[
        ("{Nat, Eq}", "{Nat}"),
        ("-> {Eq()(0, 0), Eq()(1, 1)} =>", "-> {Nat, Nat} =>"),
        ("| a() => (Eq/refl(), Eq/refl())", "| a() => (0, 0)"),
        ("| b() => (Eq/refl(), Eq/refl())", "| b() => (1, 1)"),
        ("/std/print(Nat/to_str(1))", "/std/Io/pure(())"),
    ])
    .by_elaborator_in("/into_record", |error| {
        matches!(error, Error::LargeElimOfProp { .. })
    });
}
