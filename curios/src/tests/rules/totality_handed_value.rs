//! A proof obtains a proposition only from a value: one the program computes before the proof, never what a function it was handed answers where only the proof applies it.

use {
    super::test_support::*,
    curios_analysis::{Erased, Obtaining, local_root},
    curios_common::fill,
    curios_core::{Free, Subterm, Term},
};

/// A program whose `forged` computes `e` in retained code before a proof takes it apart: the branch that would loop is never taken, so the control prints.
const COMPUTED_FIRST: &str = r#"
    use /std/{Nat, Str, Eq, print}

    let loop(k : Nat) -> Nat => loop(k);

    let same(e : Nat) -> Eq()(Str, Str) => match e | 0 => Eq/refl() | _ => Eq/refl() end;

    let cast(@A : Type, @B : Type, p : Eq()(A, B), a : A) -> B => match p | refl() => a end;

    let forged(n : Nat) -> Str =>
        match n
        | 0 => "computed first"
        | _ =>
            let e = loop(n);
            cast(same(e), "looped")
        end;

    print(forged(0))
    "#;

fn refused_as_reaching_loop(refusals: &Refusals, at: &str) {
    refusals
        .by_elaborator_in(at, |error| {
            matches!(
                error,
                curios_elab::Error::PartialInErasedPosition {
                    erased: Erased::Proof,
                    ..
                }
            )
        })
        .by_certifier_in(at, |error| {
            matches!(
                error,
                curios_cert::Error::NotTotal {
                    erased: Erased::Proof,
                    ..
                }
            )
        });
}

// A `let` of retained code binds what the program computes before its tail, so the proof reads the local by name, a value, and the program loops where `e` is computed. Written in the proof, the application is computed by nothing.
#[test]
fn a_local_a_retained_let_computes_is_a_value() {
    let program = control(COMPUTED_FIRST, b"computed first");
    refused_as_reaching_loop(
        &program.refused(&[(
            "let e = loop(n);\n            cast(same(e), \"looped\")",
            "cast(same(loop(n)), \"looped\")",
        )]),
        "/forged",
    );
}

// A `let` written inside the proof is erased with it, so nothing computes it: the proof's position holds the binding, and reads its value.
#[test]
fn a_let_inside_a_proof_is_read_by_value() {
    let program = control(COMPUTED_FIRST, b"computed first");
    refused_as_reaching_loop(
        &program.refused(&[(
            "let e = loop(n);\n            cast(same(e), \"looped\")",
            "cast(match n | _ => let e = loop(n); same(e) end, \"looped\")",
        )]),
        "/forged",
    );
}

// A function a `let` binds is a value, but its applications are not: the proof applies it, so the local is read as written.
#[test]
fn a_function_a_retained_let_binds_is_read_as_written() {
    let program = control(COMPUTED_FIRST, b"computed first");
    refused_as_reaching_loop(
        &program.refused(&[
            ("let e = loop(n);", "let g = (k : Nat) => loop(k);"),
            ("same(e)", "same(g(n))"),
        ]),
        "/forged",
    );
}

/// [`COMPUTED_FIRST`] with `forged`'s retained branch written as `branch`: what it computes, then its proof.
fn retained_branch(branch: &str) -> String {
    let written = "let e = loop(n);\n            cast(same(e), \"looped\")";
    assert_eq!(
        COMPUTED_FIRST.matches(written).count(),
        1,
        "the branch stands once"
    );
    COMPUTED_FIRST.replacen(written, branch, 1)
}

// A function a `let` binds after a computed local reads that local by name: `g` answers `e`, which the program computed before `g` was bound, so the proof applying `g` reaches nothing, in each checker's reading of the proof and of `g`'s value alike. Answering `loop(n)` itself, `g` reaches it.
#[test]
fn a_function_a_retained_let_binds_reads_a_computed_local_by_name() {
    let program = control(
        &retained_branch(
            "let e = loop(n);\n            let g = (k : Nat) => e;\n            cast(same(g(0)), \"looped\")",
        ),
        b"computed first",
    );
    refused_as_reaching_loop(
        &program.refused(&[("let g = (k : Nat) => e;", "let g = (k : Nat) => loop(n);")]),
        "/forged",
    );
}

// A value a local recursion computes in retained code is a value too: the recursion runs before the proof, never in it, so a proof naming the local reaches nothing, and a function bound after it reads it by name. Written in the proof, or in the function's value, the recursion's call is reached. A type over the local is reduced by the checkers, which read it by value, so a type over it reaches the recursion still (`totality`'s `a_position_reaches_the_local_group_a_bindings_value_applies`).
#[test]
fn a_value_a_local_recursion_computes_is_read_by_name() {
    for (branch, edit) in [
        (
            "let spin(k : Nat) -> Nat => spin(k);\n            let e = spin(n);\n            cast(same(e), \"looped\")",
            ("same(e)", "same(spin(n))"),
        ),
        (
            "let spin(k : Nat) -> Nat => spin(k);\n            let e = spin(n);\n            let g = (k : Nat) => e;\n            cast(same(g(0)), \"looped\")",
            ("let g = (k : Nat) => e;", "let g = (k : Nat) => spin(n);"),
        ),
    ] {
        control(&retained_branch(branch), b"computed first")
            .refused(&[edit])
            .by_elaborator_in("/forged", |error| {
                matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
            })
            .by_certifier_in("/forged", |error| {
                matches!(error, curios_cert::Error::NotTotal { .. })
            });
    }
}

// A lemma is erased whole, so nothing computes a `let` in its body: the lemma reads the binding by value, and reaches `loop`.
#[test]
fn a_let_in_a_lemmas_body_is_read_by_value() {
    let program = control(COMPUTED_FIRST, b"computed first");
    refused_as_reaching_loop(
        &program.refused(&[
            (
                "let same(e : Nat) -> Eq()(Str, Str) => match e | 0 => Eq/refl() | _ => Eq/refl() end;",
                "let same(e : Nat) -> Eq()(Str, Str) => match e | 0 => Eq/refl() | _ => Eq/refl() end;\n\n    let lemma(n : Nat) -> Eq()(Str, Str) =>\n        let e = loop(n);\n        same(e);",
            ),
            (
                "let e = loop(n);\n            cast(same(e), \"looped\")",
                "cast(lemma(n), \"looped\")",
            ),
        ]),
        "/lemma",
    );
}

/// A program whose `forged` is handed a function and computes what it answers in retained code before a proof refutes it. A function at `Empty` that may not return is refused where it is declared, so the control hands it none and prints what it would answer at `0` without calling it.
const HANDED: &str = r#"
    use /std/{Nat, Str, Eq, print}
    use /std/Bool/{False}

    induct Empty : Type end

    let refute(e : Empty) -> False => match e end;

    let cast(@A : Type, @B : Type, p : Eq()(A, B), a : A) -> B => match p | refl() => a end;

    pub let forged(f : (Nat) -> Empty, n : Nat) -> Str =>
        match n
        | 0 => "computed first"
        | _ =>
            let e = f(n);
            cast(match refute(e) end, 5)
        end;

    print("computed first")
    "#;

/// What both checkers refuse of a proof that obtains a proposition from what is no value, at `at`.
fn refused_as_obtaining_from_no_value(refusals: &Refusals, at: &str) {
    refusals
        .by_elaborator_in(at, |error| {
            matches!(error, curios_elab::Error::FromNoValue { .. })
        })
        .by_certifier_in(at, |error| {
            matches!(error, curios_cert::Error::FromNoValue { .. })
        });
}

// Handed what `f` answers, a lemma that takes its argument apart obtains `False` from it: the proof is erased, so the program never computes `f(n)`, and `forged` goes on with what `False` proves. Each checker reads the lemma by what its item filed of it, so the refusal names the lemma, and the match with no arm around it, on a lemma's application, which is a value, obtains nothing.
#[test]
fn a_lemma_handed_what_a_handed_function_answers_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    let by_refute = |obtaining: &Obtaining| obtaining == &Obtaining::Lemma(global("/refute"));
    program
        .refused(&[(
            "let e = f(n);\n            cast(match refute(e) end, 5)",
            "cast(match refute(f(n)) end, 5)",
        )])
        .by_elaborator_in("/forged", |error| {
            matches!(error, curios_elab::Error::FromNoValue { obtaining, .. } if by_refute(obtaining))
        })
        .by_certifier_in("/forged", |error| {
            matches!(error, curios_cert::Error::FromNoValue { found } if by_refute(&found.obtaining))
        });
}

// A lemma handed the function itself takes apart what it answers: a variable is a value, so its caller is accepted, and the lemma's own body is refused, `g` being a function no checker judged.
#[test]
fn a_match_with_no_arm_on_what_a_parameter_answers_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            (
                "let refute(e : Empty) -> False => match e end;",
                "let refute(g : (Nat) -> Empty) -> False => match g(0) end;",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "cast(match refute(f) end, 5)",
            ),
        ]),
        "/refute",
    );
}

// A proof field projected out of what a function answers is obtained from no value: `Never` holds a proof no total term builds.
#[test]
fn a_proof_field_of_what_a_parameter_answers_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            ("use /std/Bool/{False}", "use /std/Bool/{False, Holds}"),
            (
                "let refute(e : Empty) -> False => match e end;",
                "struct Never : Type { n : Nat, ok : Holds(n < 0) }\n\n    let refute(g : (Nat) -> Never) -> False => g(0).ok;\n\n    let never(k : Nat) -> Never => never(k);",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "cast(match refute(never) end, 5)",
            ),
        ]),
        "/refute",
    );
}

// A function applied only inside a library call: `List/map(xs, g)` applies `g` where the proof reads `List/get`'s answer, so no application of `g` stands in the proof, and the proof field projected out of it is obtained from an application of a definition handed what is no value.
#[test]
fn a_proof_field_of_what_a_library_call_builds_from_a_parameter_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            (
                "use /std/{Nat, Str, Eq, print}",
                "use /std/{Nat, Str, Eq, List, print}",
            ),
            ("use /std/Bool/{False}", "use /std/Bool/{False, Holds, True}"),
            (
                "let refute(e : Empty) -> False => match e end;",
                "struct Never : Type { n : Nat, ok : Holds(n < 0) }\n\n    let refute(xs : List(Nat), g : (Nat) -> Never, at : Holds(0 < List/length(List/map(xs, g)))) -> False =>\n        List/get(List/map(xs, g), 0, @at).ok;\n\n    let never(k : Nat) -> Never => never(k);",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "cast(match refute([1], never, True/qed()) end, 5)",
            ),
        ]),
        "/refute",
    );
}

// The same through a recursion the program writes: `mine(xs, g)` applies `g` in its own body, which the proof never unfolds at a list no literal fixes, so the proof field projected out of what it builds is obtained from an application of a definition handed a function no checker judged.
#[test]
fn a_proof_field_of_what_a_programs_recursion_builds_from_a_parameter_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            (
                "use /std/{Nat, Str, Eq, print}",
                "use /std/{Nat, Str, Eq, List, print}",
            ),
            ("use /std/Bool/{False}", "use /std/Bool/{False, Holds, True}"),
            (
                "let refute(e : Empty) -> False => match e end;",
                "struct Never : Type { n : Nat, ok : Holds(n < 0) }\n\n    let mine(xs : List(Nat), g : (Nat) -> Never) -> List(Never) =>\n        match xs | [] => [] | [h, ..t] => [g(h), ..mine(t, g)] end;\n\n    let refute(xs : List(Nat), g : (Nat) -> Never, at : Holds(0 < List/length(mine(xs, g)))) -> False =>\n        List/get(mine(xs, g), 0, @at).ok;\n\n    let never(k : Nat) -> Never => never(k);",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "cast(match refute([1], never, True/qed()) end, 5)",
            ),
        ]),
        "/refute",
    );
}

// A type computed by a fold over a variable stands unreduced, and what it answers is known for no list: `Empty` at every one here, so what a function typed at it answers is no value, the fold answering a type, a family applied to its argument, or the type of what a case holds.
#[test]
fn what_is_typed_by_an_unreduced_fold_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    for refute in [
        "let refute(g : (xs : List(Nat)) -> List/fold(xs, Empty, (_, t) => t)) -> False => match g([]) end;\n\n    let handed(xs : List(Nat)) -> List/fold(xs, Empty, (_, t) => t) => handed(xs);",
        "let refute(g : (xs : List(Nat)) -> List/fold(xs, (_ : Nat) => Empty, (_, t) => t)(0)) -> False => match g([]) end;\n\n    let handed(xs : List(Nat)) -> List/fold(xs, (_ : Nat) => Empty, (_, t) => t)(0) => handed(xs);",
        "induct Held(xs : List(Nat)) : Type\n    | held(p : List/fold(xs, False, (_, t) => t))\n    end\n\n    let refute(g : (xs : List(Nat)) -> Held(xs)) -> False => match g([]) | held(p) => p end;\n\n    let handed(xs : List(Nat)) -> Held(xs) => handed(xs);",
    ] {
        refused_as_obtaining_from_no_value(
            &program.refused(&[
                (
                    "use /std/{Nat, Str, Eq, print}",
                    "use /std/{Nat, Str, List, Eq, print}",
                ),
                ("let refute(e : Empty) -> False => match e end;", refute),
                (
                    "let e = f(n);\n            cast(match refute(e) end, 5)",
                    "cast(match refute(handed) end, 5)",
                ),
            ]),
            "/refute",
        );
    }
}

// A part an arm binds of what a function answers is no value either: `Wrap`'s one case holds what no total term builds, so a match with no arm on the payload obtains `False` from what `g` answers, whether the arm is on the application or on a local a `let` binds to it, and each checker's refusal names `g(0)`, the application the payload is a part of.
#[test]
fn a_payload_of_what_a_parameter_answers_obtains_from_no_value() {
    let program = control(HANDED, b"computed first");
    let applies_g = |applied: &Term| matches!(&**applied, Subterm::Apply(apply) if local_root(&apply.head).and_then(Free::hint) == Some("g"));
    for body in [
        "match g(0) | wrap(e) => match e end end",
        "let w = g(0);\n        match w | wrap(e) => match e end end",
    ] {
        let refute = fill!(
            "induct Wrap : Type\n    | wrap(e : Empty)\n    end\n\n    let refute(g : (Nat) -> Wrap) -> False =>\n        ${body};\n\n    let wrapped(k : Nat) -> Wrap => wrapped(k);",
            body
        );
        program
            .refused(&[
                ("let refute(e : Empty) -> False => match e end;", refute.as_str()),
                (
                    "let e = f(n);\n            cast(match refute(e) end, 5)",
                    "cast(match refute(wrapped) end, 5)",
                ),
            ])
            .by_elaborator_in("/refute", |error| {
                matches!(error, curios_elab::Error::FromNoValue { applied, .. } if applies_g(applied.held()))
            })
            .by_certifier_in("/refute", |error| {
                matches!(error, curios_cert::Error::FromNoValue { found } if applies_g(&found.applied))
            });
    }
}

// A proof stored in a record, kept or handed to a function, is obtained later from a value, the record, so it is held to the rule where it is built: `lemma(f(n))` hands `lemma` no value.
#[test]
fn a_proof_stored_in_a_record_is_held_where_it_is_built() {
    let program = control(HANDED, b"computed first");
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            (
                "let refute(e : Empty) -> False => match e end;",
                "let lemma(e : Empty) -> Eq()(Nat, Str) => match e end;\n\n    struct Kept : Type { n : Nat, ok : Eq()(Nat, Str) }",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "let r = Kept { n = 5, ok = lemma(f(n)) };\n            cast(r.ok, r.n)",
            ),
        ]),
        "/forged",
    );
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            (
                "let refute(e : Empty) -> False => match e end;",
                "let lemma(e : Empty) -> Eq()(Nat, Str) => match e end;\n\n    struct Kept : Type { n : Nat, ok : Eq()(Nat, Str) }\n\n    let use_it(r : Kept) -> Str => cast(r.ok, r.n);",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "use_it(Kept { n = 5, ok = lemma(f(n)) })",
            ),
        ]),
        "/forged",
    );
}

// What a function answers at a type variable, made `Empty` by an equality, is no value either: handed through `cast`, a definition the program computes, it is taken apart by a match with no arm.
#[test]
fn what_a_function_answers_at_a_type_variable_is_no_value() {
    let program = control(HANDED, b"computed first");
    refused_as_obtaining_from_no_value(
        &program.refused(&[
            (
                "let refute(e : Empty) -> False => match e end;",
                "let refute(@A : Type, g : (Nat) -> A, same : Eq()(A, Empty)) -> False => match cast(same, g(0)) end;",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "cast(match refute(f, Eq/refl()) end, 5)",
            ),
        ]),
        "/refute",
    );
}

// A law answering a proposition its declaration binds is a law as one answering a stated proposition is: handed what a function answers, it obtains from no value, and each checker refuses the proof in its own words, the law's type classed under the locals the declaration assumed.
#[test]
fn a_law_answering_a_proposition_its_declaration_binds_obtains_from_what_it_is_handed() {
    let program = control(HANDED, b"computed first");
    program
        .refused(&[
            (
                "let refute(e : Empty) -> False => match e end;",
                "let refute(@P : Prop, law : (e : Empty) -> P, g : (Nat) -> Empty) -> P => law(g(0));",
            ),
            (
                "let e = f(n);\n            cast(match refute(e) end, 5)",
                "cast(match refute(@False, (e) => match e end, f) end, 5)",
            ),
        ])
        .by_elaborator_in("/refute", |error| {
            matches!(error, curios_elab::Error::FromNoValue { obtaining, .. } if **obtaining == Obtaining::Law)
        })
        .by_certifier_in("/refute", |error| {
            matches!(error, curios_cert::Error::FromNoValue { found } if found.obtaining == Obtaining::Law)
        });
}

// A case split with every case standing obtains nothing: whatever `f` answers, a case holds, so a proof may split on a function it was handed.
#[test]
fn a_case_split_with_every_case_standing_on_a_handed_function_is_accepted() {
    control(
        r#"
    use /std/{Nat, Str, Bool, print}
    use /std/Bool/{Holds}

    let spin(k : Nat) -> Bool => spin(k);

    let either(f : (Nat) -> Bool) -> Holds(true) =>
        match f(0)
        | true => /std/Bool/True/qed()
        | false => /std/Bool/True/qed()
        end;

    let kept(f : (Nat) -> Bool) -> Str =>
        let _ = either(f);
        "kept";

    print(kept(spin))
    "#,
        b"kept",
    );
}

// A lemma that obtains nothing from its argument may be handed what a function answers, and a lemma handed its proof, `Eq/sym` over the archived prelude, obtains only from that proof.
#[test]
fn a_lemma_obtaining_nothing_may_be_handed_what_a_function_answers() {
    control(
        r#"
    use /std/{Nat, Str, Eq, print}

    let spin(k : Nat) -> Nat => spin(k);

    let same(n : Nat) -> Eq()(n, n) => Eq/refl();

    let kept(f : (Nat) -> Nat) -> Str =>
        let _ = Eq/sym(same(f(0)));
        "kept";

    print(kept(spin))
    "#,
        b"kept",
    );
}

// A constructor builds a value holding what it is handed and takes nothing apart, so applying one obtains nothing: each checker reads it by what was filed of it when its family's item was accepted, a constructor of the program's own family as much as one of the prelude's.
#[test]
fn a_constructor_of_the_programs_own_family_may_be_handed_what_a_function_answers() {
    control(
        r#"
    use /std/{Nat, Str, print}

    induct Empty : Type end

    induct Wrap : Prop
    | wrap(e : Empty)
    end

    pub let kept(f : (Nat) -> Empty) -> Str =>
        let _ = Wrap/wrap(f(0));
        "kept";

    print("kept")
    "#,
        b"kept",
    );
}

// A member's own call is no function the program handed: its group is judged, and both checkers read the call by what the item files of it, so a proof may project a proof field out of a structural recursion's call of itself.
#[test]
fn a_proof_field_of_a_members_own_call_is_read_by_what_its_item_files() {
    control(
        r#"
    use /std/{Nat, Str, print, prove}
    use /std/Bool/{Holds}

    struct Small : Type { n : Nat, below : Holds(n < 10) }

    let small(k : Nat) -> Small =>
        match k
        | 0 => Small { n = 0, below = prove() }
        | pred + 1 => Small { n = small(pred).n, below = small(pred).below }
        end;

    print(Nat/to_str(small(3).n))
    "#,
        b"0",
    );
}

// A computing definition that drops what it is handed obtains nothing from it: the proof projected out of `packed`'s answer reduces to `Eq/refl()`, whatever `f(n)` and `e(n)` are.
#[test]
fn a_proof_projected_out_of_a_definition_that_drops_what_it_is_handed_obtains_nothing() {
    control(
        r#"
    use /std/{Nat, Str, Eq, print}

    let spin(k : Nat) -> Nat => spin(k);

    let packed(@A : Type, a : A, b : A) -> {T : Type, left : T, proof : Eq(@T)(left, left)} =>
        (A, a, Eq/refl());

    let kept(f : (Nat) -> Nat, e : (Nat) -> Nat, n : Nat) -> Str =>
        let _ = packed(f(n), e(n)).proof;
        "kept";

    print(kept(spin, spin, 0))
    "#,
        b"kept",
    );
}

// A law projected out of a proof whose type a recursive member computes, read where an arm refines its index, is a law: typed at the type the arm restates the proof at, the member's call forced to the tuple it unfolds to, as `/std`'s trie lemmas read `twigs.0.agree` once their list is a cons.
#[test]
fn a_law_read_out_of_a_recursive_familys_refined_proof_is_a_law() {
    control(
        r#"
    use /std/{Nat, Eq, List, print}
    use /std/Bool/{True}

    let Agrees(l : List(Nat)) -> Prop =>
        match l
        | [] => True
        | [_, ..r] => {(k : Nat) -> Eq()(k, k), Agrees(r)}
        end;

    let flipped(l : List(Nat), agrees : Agrees(l)) -> True =>
        match l
        | [] => True/qed()
        | [h, .._] =>
            let _ = Eq/sym(agrees.0(h));
            True/qed()
        end;

    print("agreed")
    "#,
        b"agreed",
    );
}

// A law read out of a record of laws is a law's, whose record is a proof no checker unfolds: `laws.absurd(f, e)` is a value whatever function it is handed, as `refute(f, e)` is by the lemma's name, so the match with no arm on it obtains `False` from a value. Handed what `f` answers, the law obtains from it, as a law handed what is no value does, and each checker refuses the proof.
#[test]
fn a_law_read_out_of_a_record_of_laws_is_a_value_and_obtains_from_what_it_is_handed() {
    control(
        r#"
    use /std/{Nat, Str, print}
    use /std/Bool/{False}

    induct Empty : Type end

    let refute(_ : (Nat) -> Empty, e : Empty) -> False => match e end;

    struct Laws : Prop { absurd : ((Nat) -> Empty, Empty) -> False }

    let laws : Laws = Laws { absurd = refute };

    let by_field(f : (Nat) -> Empty, e : Empty) -> False => match laws.absurd(f, e) end;

    pub let kept(f : (Nat) -> Empty) -> Str =>
        let _ = (e : Empty) => by_field(f, e);
        "read as a law";

    print("read as a law")
    "#,
        b"read as a law",
    )
    .refused(&[(
        "match laws.absurd(f, e) end",
        "match laws.absurd(f, f(0)) end",
    )])
    .by_elaborator_in("/by_field", |error| {
        matches!(error, curios_elab::Error::FromNoValue { obtaining, .. } if **obtaining == Obtaining::Law)
    })
    .by_certifier_in("/by_field", |error| {
        matches!(error, curios_cert::Error::FromNoValue { found } if found.obtaining == Obtaining::Law)
    });
}

/// A program whose proof binds a law read out of a witness and refines an index by it: `Flipped`'s law at `Empty` is the lemma `flip`, which holds its first argument and obtains from its proof alone.
const WITNESSED: &str = r#"
    use /std/{Nat, Eq, print}

    induct Empty : Type end

    let flip(_ : Empty, @n : Nat, @m : Nat, e : Eq()(n, m)) -> Eq()(m, n) => Eq/sym(e);

    concept Flipped(A : Type): Prop {
        flipped(held : A, @n : Nat, @m : Nat, e : Eq()(n, m)) -> Eq()(m, n),
    }

    satisfy Flipped(Empty) {
        flipped = flip,
    }

    let read(f : (Nat) -> Empty, n : Nat, m : Nat, e : Eq()(n, m)) -> Eq()(0, 0) =>
        let refl() = Flipped/flipped(f(0), e);
        Eq/refl();

    print("read as its lemma")
    "#;

// A law read out of a witness is the call its field holds: `Flipped/flipped(f(0), e)` reduces to `flip(f(0), e)`, a lemma's call, which holds what `f(0)` is and obtains from `e` alone, so the match refining an index on it obtains from a value, as it does with the lemma named in the law's place. Where the lemma takes its first argument apart, the law is handed what `f` answers as the lemma is, and each checker refuses by the lemma.
#[test]
fn a_law_read_out_of_a_witness_is_read_as_the_call_its_field_holds() {
    let program = control(WITNESSED, b"read as its lemma");
    let by_flip = |obtaining: &Obtaining| obtaining == &Obtaining::Lemma(global("/flip"));
    program
        .refused(&[(
            "let flip(_ : Empty, @n : Nat, @m : Nat, e : Eq()(n, m)) -> Eq()(m, n) => Eq/sym(e);",
            "let flip(held : Empty, @n : Nat, @m : Nat, _ : Eq()(n, m)) -> Eq()(m, n) => match held end;",
        )])
        .by_elaborator_in("/read", |error| {
            matches!(error, curios_elab::Error::FromNoValue { obtaining, .. } if by_flip(obtaining))
        })
        .by_certifier_in("/read", |error| {
            matches!(error, curios_cert::Error::FromNoValue { found } if by_flip(&found.obtaining))
        });
}

/// A program whose `clashing` carries a lemma's proof along an equation of its decision to `False`: `weaken` is handed how long `f` mapped over a list is, and answers `Holds(b)` at a `b` that reduces to neither of the two.
const CARRIED: &str = r#"
    use /std/{Nat, List, Bool, Eq, print, prove}
    use /std/Bool/{False, Holds}

    induct Empty : Type end

    let Kind(b : Bool) -> Type => match b | true => Nat | false => Empty end;

    let kept(@A : Type, @B : Type, _ : List(A), _ : (A) -> B, @b : Bool, kind : Kind(b)) -> Kind(b) => kind;

    let weaken(n : Nat, k : Nat, p : Holds(n <= k)) -> Holds(n <= k + 1) => prove();

    let clashing(
        @A : Type,
        @B : Type,
        xs : List(A),
        f : (A) -> B,
        k : Nat,
        p : Holds(List/length(List/map(xs, f)) <= k),
        kind : Kind(List/length(List/map(xs, f)) <= k + 1),
        e : Eq()(List/length(List/map(xs, f)) <= k + 1, false),
    ) -> False =>
        match Eq/subst((b : Bool) => Holds(b), e, weaken(List/length(List/map(xs, f)), k, p)) end;

    print("a proof hands nothing on")
    "#;

// A proof handed on is deleted unevaluated whether or not its proposition computes: `weaken`'s answers `Holds(b)`, a proposition at an open `b`, so the transport it is handed to applies no `f` and is a value, and the match with no arm on it obtains `False` from one. Data at a type as open is handed on as data: `kept` answers `Kind(b)`, which no total term is known to inhabit, and may apply the `f` it is handed.
#[test]
fn a_proof_of_a_proposition_that_does_not_compute_hands_nothing_on() {
    let program = control(CARRIED, b"a proof hands nothing on");
    refused_as_obtaining_from_no_value(
        &program.refused(&[(
            "match Eq/subst((b : Bool) => Holds(b), e, weaken(List/length(List/map(xs, f)), k, p)) end;",
            "match Eq/subst((b : Bool) => Kind(b), e, kept(xs, f, kind)) end;",
        )]),
        "/clashing",
    );
}

/// [`CARRIED`]'s refutation with the bound `weaken` is handed bound by a lambda beneath a `let`, so that the lambda is a part of the proof and no parameter of `clashing`.
const CARRIED_UNDER_A_LAMBDA: &str = r#"
    use /std/{Nat, List, Bool, Eq, print, prove}
    use /std/Bool/{False, Holds}

    induct Empty : Type end

    let Kind(b : Bool) -> Type => match b | true => Nat | false => Empty end;

    let kept(@A : Type, @B : Type, _ : List(A), _ : (A) -> B, @b : Bool, kind : Kind(b)) -> Kind(b) => kind;

    let weaken(n : Nat, k : Nat, p : Holds(n <= k)) -> Holds(n <= k + 1) => prove();

    let clashing(
        @A : Type,
        @B : Type,
        xs : List(A),
        f : (A) -> B,
        k : Nat,
        e : Eq()(List/length(List/map(xs, f)) <= k + 1, false),
    ) -> (Holds(List/length(List/map(xs, f)) <= k), Kind(List/length(List/map(xs, f)) <= k + 1)) -> False =>
        let carried = e;
        (p, kind) => match Eq/subst((b : Bool) => Holds(b), carried, weaken(List/length(List/map(xs, f)), k, p)) end;

    print("a proof under a binder hands nothing on")
    "#;

// What a proof hands on is told by its type wherever it stands: `weaken`'s proof names the `p` its lambda binds, and is a proof at every `p`, so the transport it is handed to is a value under the binder as it is beside it. Data handed on there is data still.
#[test]
fn a_proof_handed_on_under_a_binder_is_told_by_its_type() {
    let program = control(
        CARRIED_UNDER_A_LAMBDA,
        b"a proof under a binder hands nothing on",
    );
    refused_as_obtaining_from_no_value(
        &program.refused(&[(
            "match Eq/subst((b : Bool) => Holds(b), carried, weaken(List/length(List/map(xs, f)), k, p)) end;",
            "match Eq/subst((b : Bool) => Kind(b), carried, kept(xs, f, kind)) end;",
        )]),
        "/clashing",
    );
}
