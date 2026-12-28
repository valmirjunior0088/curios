//! Where irrelevance takes over from comparison: a function into a proposition and a record's proof component, and the relevant parts still compared.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// The composition the row named as unattacked — "eta at a function type whose codomain is a proposition, where the expansion's body lands at a `Prop`-sorted goal and irrelevance discharges it without comparing anything" — and at Π there is nothing to attack, because the shape cannot arise. `turn` tries irrelevance *before* it dispatches on the goal type's shape, and `func_sort` makes a Π into a proposition a proposition whatever it quantifies over, so the goal is discharged whole at the top and eta never opens a binder at all. Any two such functions are equal, which is this accepting rung.
//
// The relevant-codomain pair beside it is what says the discharge is the proposition's doing rather than conversion giving up on function types: the same two binders at `(Nat) -> Nat` are not identified.
#[test]
fn a_function_into_a_proposition_is_discharged_before_eta() {
    assert_eq!(
        run(A_FUNCTION_INTO_A_PROPOSITION_IS_DISCHARGED_BEFORE_ETA),
        b"1"
    );
}

// Its control is the same two binders into a proposition, equated by `Eq`.
#[test]
fn a_function_into_a_type_is_not_discharged_uncompared() {
    control(
        r#"
        use /std/{Eq, Nat}

        def same(g : (Nat) -> Eq()(0, 0), h : (Nat) -> Eq()(0, 0)) -> Eq()(g, h) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "g : (Nat) -> Eq()(0, 0), h : (Nat) -> Eq()(0, 0)",
        "g : (Nat) -> Nat, h : (Nat) -> Nat",
    )])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The same composition where it *is* reachable, which is Σ rather than Π. `tuple_sort` makes a record a proposition only when every component is one, so `{Nat, Eq()(0, 0)}` stays relevant, irrelevance does not preempt eta, and eta is what hands the second component to a `Prop`-sorted goal. Both rules fire in one equation here — eta at Π opens the binder, eta at Σ splits the record — and only the relevant component is ever compared.
//
// The refusal beside it pins that last clause: replace the relevant component with a literal and the equation dies although the proof component still matches, so the acceptance above is not eta declining to look.
#[test]
fn hands_a_records_proof_component_to_irrelevance() {
    assert_eq!(
        run(ETA_HANDS_A_RECORDS_PROOF_COMPONENT_TO_IRRELEVANCE),
        b"1"
    );
}

// Its control is the record's own expansion.
#[test]
fn still_compares_a_records_relevant_component() {
    control(
        r#"
        use /std/{Eq, Nat}

        def same(p : {Nat, Eq()(0, 0)}) -> Eq()(p, (p.0, p.1)) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(p.0, p.1)", "(0, p.1)")])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// **Where the forfeiture ends.** A struct literal's fields and a constructor's payload have a typed context the opaque head's arguments lack: the declaration's own telescope, which eta at the struct reads too. Both checkers compare fields and payloads at the telescope; compared with no type, every proof-carrying value built from a different proof of the same fact would be refused, and `Str/concat` would not associate behind a literal head, whose bytes regroup by computation while the two validity proofs are built apart. The four equations below are those shapes: a field, a payload, a standard-library constructor, and the string law.
#[test]
fn a_proof_field_does_not_distinguish_two_literals() {
    assert_eq!(run(A_PROOF_FIELD_DOES_NOT_DISTINGUISH_TWO_LITERALS), b"1");
}

// **An argument whose type a recursive call makes the unit parts no two calls.** `x.1` takes a `{}` once `Cell(1)` is read as the record it comes to, so `x.0` and `y.0` are one. The certifier read no type for `x.1` and refused what the elaborator accepted. The refusal beside it takes a number.
#[test]
fn a_type_with_one_inhabitant_by_a_recursive_call_does_not_part_two_calls() {
    control(
        r#"
        use /std/{Eq, Nat}

        def Cell(n: Nat) -> Type => match n | 0 => {{}, ({}) -> Nat} | m + 1 => Cell(m) end;

        def same(x: Cell(1), y: Cell(1)) -> Eq()(x.1(x.0), x.1(y.0)) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("{{}, ({}) -> Nat}", "{Nat, (Nat) -> Nat}")])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// **A proposition is one whether its universe is written or computed, and a type is none either way.** `level(1)` comes to `Prop`, so two proofs at a hypothesis of it are one, as are two at a definition declared at it. Where it comes to `Type` the two values stay apart, which is what holds the reading to the universe the call comes to.
#[test]
fn a_proposition_by_a_recursive_call_is_irrelevant_and_a_type_by_one_is_not() {
    control(
        r#"
        use /std/{Nat}

        def level(n: Nat) -> Type => match n | 0 => Prop | m + 1 => level(m) end;

        def moved(P: level(1), p: P, q: P, F: (P) -> Type, x: F(p)) -> F(q) => x;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("| 0 => Prop", "| 0 => Type")])
    .by_elaborator_in("/moved", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });

    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def level(n: Nat) -> Type => match n | 0 => Prop | m + 1 => level(m) end;
        def P(n: Nat) -> level(1) => match n | 0 => Holds(0 < 1) | m + 1 => P(m) end;

        def moved(n: Nat, p: P(n), q: P(n), F: (P(n)) -> Type, x: F(p)) -> F(q) => x;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("| 0 => Prop", "| 0 => Type"), ("Holds(0 < 1)", "Nat")])
    .by_elaborator_in("/moved", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// Whether a binder is a proof is the same whichever question is asked first. `p` is a proof only under the outer arm's equation, which is withheld while `w(m)` is put to it, and `v(p)` is `v(q)` by irrelevance whether that was asked before, after or not at all.
#[test]
fn a_proof_under_an_arm_is_one_whichever_question_is_asked_first() {
    let asked = "let _asked: Eq()(w(m), true) = Eq/refl();";
    let read = "let _read: Eq()(v(p), true) = Eq/refl();";

    for claims in [
        read.to_string(),
        format!("{read} {asked}"),
        format!("{asked} {read}"),
    ] {
        control(
            &fill!(
                r#"
        use /std/{Nat, Bool, Eq}
        use /std/Bool/{Holds}

        def S(c: Bool) -> Type => match c | true => Prop | false => Type end;
        def F(b: Bool, c: Bool) -> S(c) => match c | true => Holds(b) | false => Nat end;

        def one(b: Bool, x: Nat, r: Holds(b), k: (Nat, Holds(b)) -> Nat, w: (Nat) -> Bool, v: (Holds(b)) -> Bool) -> Nat =>
            match w(k(x, r))
            | true =>
                let under(p: F(b, w(k(x, r))), q: F(b, w(k(x, r)))) -> Nat =>
                    match v(q)
                    | true =>
                        let m = k(x, p);
                        ${claims}
                        1
                    | false => 0
                    end;
                2
            | false => 0
            end;

        /std/print("ok")
        "#,
                claims
            ),
            b"ok",
        )
        .refused(&[("Eq()(v(p), true)", "Eq()(v(p), false)")])
        .by_elaborator_in("/one", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}
