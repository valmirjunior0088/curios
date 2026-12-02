//! A type the walk computes or unfolds before it reads an occurrence: an alias, a type-level match decided or stuck and read through its arms, a sort a caller would decide, and a field or payload a type-level `rec` computes.

use {
    super::test_support::*, crate::test_support::*, curios_common::fill, curios_core::Polarity,
    curios_elab::Error,
};

// A `let`-defined alias is unfolded rather than read as an opaque former, so the arrow it hides counts where it stands — once for the negative, twice for the merely positive. The control's alias holds its argument right of the arrow.
#[test]
fn a_negative_occurrence_behind_an_alias_is_rejected() {
    control(
        r#"
        use /std/{Bool};

        let Arrow(X : Type) -> Type => (Bool) -> X;

        induct Bad : pub Type
        | c(Arrow(Bad))
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(Bool) -> X", "(X) -> Bool")])
    .by_elaborator_in("/Bad", |error| {
        matches!(
            error,
            Error::NotStrictlyPositive {
                polarity: Polarity::Neg,
                ..
            }
        )
    });
}

// The same twice over. The control's alias holds its argument right of the arrow.
#[test]
fn a_non_strict_occurrence_behind_an_alias_is_rejected() {
    control(
        r#"
        use /std/{Bool};

        let Arrow(X : Type) -> Type => (Bool) -> X;

        induct Bad : pub Type
        | c(Arrow(Arrow(Bad)))
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(Bool) -> X", "(X) -> Bool")])
    .by_elaborator_in("/Bad", |error| {
        matches!(
            error,
            Error::NotStrictlyPositive {
                polarity: Polarity::Pos,
                ..
            }
        )
    });
}

// The other green row, and the reason the walk forces a head at all: a field type bound by a plain type-level `let` must still be unfolded to the type former it names. A guard that declined to force would take this with it.
#[test]
fn a_field_type_bound_by_a_plain_alias_is_admitted() {
    let source = r#"
        use /std/{Nat, Bool};

        let Pairing : Type = {Nat, Bool};

        struct Row : pub Type { value : Pairing }

        let one : Row = Row { value = (1, true) };

        /std/print("aliased")
        "#;
    assert_eq!(run(source), b"aliased");
}

// A type-level `match` whose scrutinee is decided is unfolded to the arm it takes, so the occurrence is read where that arm puts it. The control decides it at the arm `X`.
#[test]
fn a_negative_occurrence_behind_a_decided_type_level_match_is_rejected() {
    control(
        r#"
        use /std/{Bool};

        let Pick(b : Bool, X : Type) -> Type =>
            match b
            | true => (X) -> Bool
            | false => X
            end;

        induct Bad : pub Type
        | c(Pick(false, Bad))
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Pick(false, Bad)", "Pick(true, Bad)")])
    .by_elaborator_in("/Bad", |error| {
        matches!(
            error,
            Error::NotStrictlyPositive {
                polarity: Polarity::Neg,
                ..
            }
        )
    });
}

// The same `match` stuck on a parameter is read as the arms it reduces to at every instance: both hold the family strictly, so it is admitted whatever `b` is, and `b`, which only selects an arm, is no occurrence. The control puts the family left of an arrow in one arm, which some instance reduces to: strict in one arm and negative in the other, it stands both ways.
#[test]
fn an_occurrence_behind_a_stuck_type_level_match_is_read_where_its_arms_put_it() {
    control(
        r#"
        use /std/{Bool, Nat};

        let Pick(b : Bool, X : Type) -> Type =>
            match b
            | true => {Nat, X}
            | false => X
            end;

        induct Stuck(b : Bool) : pub Type
        | leaf()
        | c(Pick(b, Stuck(b)))
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("{Nat, X}", "(X) -> Nat")])
    .by_elaborator_in("/Stuck", |error| {
        matches!(
            error,
            Error::NotStrictlyPositive {
                polarity: Polarity::Mixed,
                ..
            }
        )
    });
}

// A `Bool` parameter a stuck `match` only selects on reaches no type the declaration holds, so it is read at `Unused`, where it was read at `Mixed` when the walk could not see through the `match`.
#[test]
fn a_parameter_a_stuck_match_only_selects_on_is_unused() {
    let polarities = family_polarities(
        r#"
        use /std/{Bool, Nat};

        let Pick(b : Bool, X : Type) -> Type =>
            match b
            | true => {Nat, X}
            | false => X
            end;

        induct Stuck(b : Bool) : pub Type
        | leaf()
        | c(Pick(b, Nat))
        end

        /std/print("ok")
        "#,
    );
    assert_eq!(polarities["/Stuck"], vec![Polarity::Unused]);
}

// A head that carries a type into the arm that reads it: `D`'s `r` is a list of types the arm puts left of an arrow, so the head is read at `Mixed` and `G`, holding a `D` whose `r` holds `G`, reaches itself both ways. `curios-cert`'s `recheck::positivity_tests` puts the same declarations to the certifier under this name. Rename both or neither. The control holds a `D` at no type.
#[test]
fn a_head_carrying_a_type_into_an_arm_is_read_at_mixed() {
    control(
        r#"
        use /std/{Option};

        induct Void: pub Type
        end

        induct D(r: Option(Type)): pub Type
        | c(f: match r | some(X) => (X) -> Void | none() => {} end)
        end

        induct G: pub Type
        | g(d: D(Option/none()))
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("D(Option/none())", "D(Option/some(G))")])
    .by_elaborator_in(
        "/G",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/G")),
    );
}

// A list `match`'s element type annotates it and stands in no arm's reduct, so a type parameter named only there is no occurrence: `T` is strict in `L` through its list, and `N`, holding an `L` of itself, is admitted. The control names the family itself as the element type, which is read as anywhere: an annotation naming a family is the only witness that a type takes apart a value of it.
#[test]
fn a_list_matchs_element_type_is_read_for_its_declarations_alone() {
    control(
        r#"
        use /std/{Nat, List};

        let Head(@X: Type, l: List(X), Y: Type) -> Type =>
            match l | [] => {} | [_, .._] => Y end;

        struct L(T: Type, Y: Type): pub Type { l: List(T), f: Head(l, Y) }

        induct N: pub Type
        | leaf()
        | n(x: L(N, Nat))
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("n(x: L(N, Nat))", "n(l: List(N), f: Head(@N, l, Nat))")])
    .by_elaborator_in(
        "/N",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/N")),
    );
}

// A recursive occurrence that only a sort left to a caller would uncover. At `Prop` the match on `h` is its arm, an equation between two proofs being one, and the arm holds `Bad` left of an arrow. The entry is decided as it is stated, where the match stands, and the match is read through its arm, so the occurrence is refused whatever a use states. `curios-cert`'s `recheck::sort_tests` puts the same declaration to the certifier under this name. The control's arm holds no occurrence.
#[test]
fn an_occurrence_a_sort_left_to_a_caller_would_uncover_is_refused() {
    control(
        r#"
        use /std/{Eq};
        use /std/Bool/{False};

        induct Bad(@A: Sort, x: A, y: A, h: Eq()(x, y)): pub Type
        | c(f: match h | refl() => (False) -> False end)
        end

        /std/print("")
        "#,
        b"",
    )
    .refused(&[("(False) -> False", "(Bad(x, y, h)) -> False")])
    .by_elaborator_in(
        "/Bad",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/Bad")),
    );
}

// A parameter that only a sort left to a caller would uncover. `F`'s `B` stands in the arm of a match on `h`, which at `Prop` is its arm, an equation between two proofs being one, and holds `B` left of an arrow. `F` is decided as it is stated, where the match stands, and the match is read through its arm, so `B` is negative in `F` and `G`, holding an `F` at `Prop` with itself at `B`, reaches itself negatively. `curios-cert`'s `recheck::assignment_tests` puts the same declarations to the certifier under this name. Rename both or neither. The control's `G` holds an `F` at `{}` in `B`.
#[test]
fn a_parameter_a_sort_left_to_a_caller_would_uncover_is_read_where_the_arm_puts_it() {
    control(
        r#"
        use /std/{Eq};
        use /std/Bool/{True, False};

        induct F(@A: Sort, x: A, y: A, h: Eq()(x, y), B: Type): pub Type
        | mk(f: match h | refl() => (B) -> False end)
        end

        induct G: pub Type
        | g(w: F(True/qed(), True/qed(), Eq/refl(), {}))
        end

        /std/print("")
        "#,
        b"",
    )
    .refused(&[("Eq/refl(), {}))", "Eq/refl(), G))")])
    .by_elaborator_in(
        "/G",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/G")),
    );
}

// A field whose type a self-calling type-level `rec` computes. The walk forces the `rec` head, reads the stuck `match` it exposes through its arms, descends into the arm holding the recursive call, opens that arm against a fresh binder — and forces the same node again, one level deeper, forever. `RecGroup::member_body` substitutes `Term::rec_proj` for every recursive occurrence, so each unfolding hands the walk a structurally identical group; nothing but a guard keyed on that group stops the descent, and `unfolded` cannot be it because an inline group has no name to key on.
#[test]
fn a_field_type_a_self_calling_rec_computes_is_admitted() {
    let source = r#"
        use /std/{Nat, Str};

        induct Labels : pub Type
        | nil()
        | cons(Str, Labels)
        end

        let Count(L : Labels) -> Type =>
            match L
            | nil() => {}
            | cons(l, rest) => {Nat, Count(rest)}
            end;

        struct Row(L : Labels) : pub Type { value : Count(L) }

        let one : Row(Labels/cons("a", Labels/nil())) =
            Row(Labels/cons("a", Labels/nil())) { value = (1, ()) };

        /std/print("computed")
        "#;
    assert_eq!(run(source), b"computed");
}

// The recursive call under another type former rather than in a bare tuple field. Polarity composition walks into `Option`'s parameter, so the forced node is reached by a different route and must be guarded on the same key.
#[test]
fn a_computed_field_type_under_a_parameterized_family_is_admitted() {
    let source = r#"
        use /std/{Str, Option};

        induct Labels : pub Type
        | nil()
        | cons(Str, Labels)
        end

        let Count(L : Labels) -> Type =>
            match L
            | nil() => {}
            | cons(l, rest) => Option(Count(rest))
            end;

        struct Row(L : Labels) : pub Type { value : Count(L) }

        let one : Row(Labels/nil()) = Row(Labels/nil()) { value = () };

        /std/print("optioned")
        "#;
    assert_eq!(run(source), b"optioned");
}

// The arm is the recursive call and nothing else — no former to descend through, no product to open. The shortest program that closes the cycle, and the one that shows the guard is about the `rec` head rather than about what encloses it.
#[test]
fn a_computed_field_type_that_is_a_bare_recursive_call_is_admitted() {
    let source = r#"
        use /std/{Str};

        induct Labels : pub Type
        | nil()
        | cons(Str, Labels)
        end

        let Count(L : Labels) -> Type =>
            match L
            | nil() => {}
            | cons(l, rest) => Count(rest)
            end;

        struct Row(L : Labels) : pub Type { value : Count(L) }

        let one : Row(Labels/nil()) = Row(Labels/nil()) { value = () };

        /std/print("bare")
        "#;
    assert_eq!(run(source), b"bare");
}

// The same shape over an intrinsic carrier: the description the type is computed from is a numeral rather than a declared family, so nothing about the loop depends on the index being inductive.
#[test]
fn a_field_type_computed_by_recursion_over_a_numeral_is_admitted() {
    let source = r#"
        use /std/{Nat, Bool};

        let Rep(n : Nat) -> Type =>
            match n
            | 0 => {}
            | p + 1 => {Bool, Rep(p)}
            end;

        struct Vector(n : Nat) : pub Type { value : Rep(n) }

        let one : Vector(1) = Vector(1) { value = (true, ()) };

        /std/print("counted")
        "#;
    assert_eq!(run(source), b"counted");
}

// A constructor payload rather than a struct field. Both declaration forms are split into parts and walked by the same traversal, so a guard that fixed only one of them would be fixing the caller instead of the walk.
#[test]
fn a_constructor_payload_a_self_calling_rec_computes_is_admitted() {
    let source = r#"
        use /std/{Nat, Str};

        induct Labels : pub Type
        | nil()
        | cons(Str, Labels)
        end

        let Count(L : Labels) -> Type =>
            match L
            | nil() => {}
            | cons(l, rest) => {Nat, Count(rest)}
            end;

        induct Boxed(L : Labels) : pub Type
        | mk(Count(L))
        end

        let boxed : Boxed(Labels/nil()) = Boxed/mk(@Labels/nil(), ());

        match boxed
        | mk(_) => /std/print("boxed")
        end
        "#;
    assert_eq!(run(source), b"boxed");
}

// A user's own refinement over a packed carrier — the shape `/std/Cli` declares, a struct field whose proposition is computed from an earlier field: a self-calling fold applied to it.
//
// The cost is the positivity walk's, not the declaration checker's, and it is spent where the declaration is published, on a budget restored for that walk. Nothing here turns on how much native stack a thread has, and the tree sets none anywhere.
#[test]
fn a_refinement_field_over_a_self_calling_fold_is_admitted() {
    let source = r#"
        use /std/{Bytes, Bool};
        use /std/Bool/{True, False};

        let always(b : Bytes) -> Bool =>
            match b
            | 0x[] => true
            | 0x[h, ..t] => always(t)
            end;

        let Certified(b : Bytes) -> Prop =>
            match always(b) | true => True | false => False end;

        struct Wrapped : Type {
            bytes : Bytes,
            ok : Certified(bytes),
        }

        let w : Wrapped = Wrapped { bytes = 0x[0x61], ok = True/qed() };

        /std/print("certified")
        "#;
    assert_eq!(run(source), b"certified");
}

// A family the analysis cannot finish reading is refused for the budget, whichever checker is short of it. `Wrap` stores its parameter under twelve doubling aliases, strictly, and `Outer` stores itself in that parameter. A checker short of the budget to unfold the aliases read the parameter at `Mixed`, and with that vector filed `Outer` was refused as not strictly positive, by an analysis that ran out of nothing. At each budget of the ladder both checkers take the program, or the elaborator refuses a declaration for its budget and none for its positivity, or the certifier, judging what the elaborator built, refuses `Wrap` for its own, and `Outer`, which holds it, for reading a refused family: never as not positive, which the answer a family with no vector gets would make it.
#[test]
fn a_family_read_under_a_short_budget_is_refused_for_the_budget() {
    let aliases = (1..=12)
        .map(|k| format!("let W{k}(A: Type) -> Type => W{}(W{}(A));\n", k - 1, k - 1))
        .collect::<String>();
    let source = fill!(
        "struct Box(A: Type): pub Type { held: A }\nlet W0(A: Type) -> Type => A;\n${aliases}induct Wrap(A: Type): Type | wrap(Box(W12(A))) end\ninduct Outer: Type | leaf() | node(Wrap(Outer)) end\n/std/print(\"ok\")\n",
        aliases
    );
    let program = control(&source, b"ok");

    let (mut elaborator, mut certifier) = (0, 0);
    for budget in (4..=20).map(|step| step * 2_000) {
        let Some(refusals) = program.refused_within(budget) else {
            continue;
        };
        refusals.not_by_elaborator(|error| {
            !matches!(
                error,
                Error::ReduceExhausted { .. } | Error::ConvertExhausted { .. }
            )
        });
        match refusals.judged() {
            true => {
                refusals
                    .by_certifier_in("/Wrap", |error| {
                        matches!(
                            error,
                            curios_cert::Error::Reduce(curios_core::ReduceError::Exhausted { .. })
                        )
                    })
                    .by_certifier_in("/Outer", |error| {
                        matches!(error, curios_cert::Error::ReadsRefused { family } if *family == global("/Wrap"))
                    })
                    .not_by_certifier(|error| matches!(error, curios_cert::Error::NotPositive { .. }));
                certifier += 1;
            }
            false => elaborator += 1,
        }
    }
    assert!(
        elaborator > 0 && certifier > 0,
        "the ladder holds a budget each checker is short at: {elaborator} and {certifier}"
    );
}
