//! What a proof reads of what it is handed: a local the program computes before the proof is read by its name, and a binding the proof holds by its value; and what a function the program hands it answers may be taken apart, since a recursion not shown to end answers a type that has a value.

use {super::test_support::*, curios_analysis::Erased, curios_common::fill};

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

// What a match stands over is computed before its guards are asked, whether or not an arm names it, so a call no guard holds back never ends. Written in the arm the guard lets through, it does. A proof that takes what the call answers apart is what tells the two: it reaches a recursion not known to terminate in the first and none in the second.
#[test]
fn a_call_matched_beside_a_guard_runs_whether_or_not_the_guard_holds() {
    let program = control(
        r#"
    use /std/{Nat, Eq, print}

    let down(n : Nat) -> Nat =>
        match | 0 < n => down(n - 1) * 0 + 1 | _ => 0 end;

    let counted : Eq()(Nat, Nat) = match down(3) | 0 => Eq/refl() | _ => Eq/refl() end;

    print(Nat/to_str(down(3)))
    "#,
        b"1",
    );
    refused_as_reaching_loop(
        &program.refused(&[(
            "match | 0 < n => down(n - 1) * 0 + 1 | _ => 0 end",
            "match down(n - 1) | _, 0 < n => 1 | _ => 0 end",
        )]),
        "/counted",
    );
}

// A proof an arm takes of a scrutinee that computes is a field of a value computed ahead of the arm, so it reaches nothing, as through a `let`. Read off the call where the proof stands, it reaches the recursion.
#[test]
fn a_proof_an_arm_takes_of_a_computed_scrutinee_is_read_by_name() {
    let program = control(
        r#"
    use /std/{Nat, Str, print}
    use /std/Bool/{Holds}

    let low(k : Nat) -> {e : Nat, Holds(e < 10)} => low(k);

    let shown(e : Nat, p : Holds(e < 10)) -> Str => Nat/to_str(e);

    let read(n : Nat) -> Str =>
        match n
        | 0 => "computed first"
        | _ => match low(n) | (e, p) => shown(e, p) end
        end;

    print(read(0))
    "#,
        b"computed first",
    );
    refused_as_reaching_loop(
        &program.refused(&[(
            "match low(n) | (e, p) => shown(e, p) end",
            "shown(low(n).e, low(n).1)",
        )]),
        "/read",
    );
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

/// [`HANDED`]'s refutation, which the edits below write another way.
const REFUTE: &str = "let refute(e : Empty) -> False => match e end;";

/// What [`HANDED`]'s `forged` is handed.
const HANDED_AT: &str = "f : (Nat) -> Empty";

/// [`HANDED`]'s retained branch, which computes what `f` answers before refuting it.
const COMPUTED: &str = "let e = f(n);\n            cast(match refute(e) end, 5)";

// A proof may take apart what a function it was handed answers, which the program never computes: whatever function the program hands returns, a recursion not shown to end answering a type that has a value, and `Empty` has none, so handing `forged` one is refused where it is declared. The proof is `refute` handed `f(n)`, or handed `f` and taking apart what it answers itself; a proof stored in a record, kept or handed to a function; what `f` answers at a type variable an equality makes `Empty`, handed through `cast`, a definition the program computes; and a law answering a proposition its declaration binds.
#[test]
fn a_proof_may_take_apart_what_a_function_it_was_handed_answers() {
    let program = control(HANDED, b"computed first");
    for edits in [
        vec![(COMPUTED, "cast(match refute(f(n)) end, 5)")],
        vec![
            (
                REFUTE,
                "let refute(g : (Nat) -> Empty) -> False => match g(0) end;",
            ),
            (COMPUTED, "cast(match refute(f) end, 5)"),
        ],
        vec![
            (
                REFUTE,
                "let lemma(e : Empty) -> Eq()(Nat, Str) => match e end;\n\n    struct Kept : Type { n : Nat, ok : Eq()(Nat, Str) }",
            ),
            (
                COMPUTED,
                "let r = Kept { n = 5, ok = lemma(f(n)) };\n            cast(r.ok, r.n)",
            ),
        ],
        vec![
            (
                REFUTE,
                "let lemma(e : Empty) -> Eq()(Nat, Str) => match e end;\n\n    struct Kept : Type { n : Nat, ok : Eq()(Nat, Str) }\n\n    let use_it(r : Kept) -> Str => cast(r.ok, r.n);",
            ),
            (COMPUTED, "use_it(Kept { n = 5, ok = lemma(f(n)) })"),
        ],
        vec![
            (
                REFUTE,
                "let refute(@A : Type, g : (Nat) -> A, same : Eq()(A, Empty)) -> False => match cast(same, g(0)) end;",
            ),
            (COMPUTED, "cast(match refute(f, Eq/refl()) end, 5)"),
        ],
        vec![
            (
                REFUTE,
                "let refute(@P : Prop, law : (e : Empty) -> P, g : (Nat) -> Empty) -> P => law(g(0));",
            ),
            (
                COMPUTED,
                "cast(match refute(@False, (e) => match e end, f) end, 5)",
            ),
        ],
    ] {
        program.edited(&edits, b"computed first");
    }
    refused_for_no_value_alone(
        &program.refused(&[(
            "print(\"computed first\")",
            "let spin(k : Nat) -> Empty => spin(k);\n\n    print(forged(spin, 1))",
        )]),
        "/spin",
    );
}

// A law may be handed what a function it was handed answers wherever it may be handed a variable: under `f : (A) -> A` and `x : A`, `law(f(x))` is accepted as `law(x)` is, and a theorem over a concept at `Prop` cites its law at what an operation of a handed `Add` answers, `add_zero(x + y)`.
#[test]
fn a_law_may_be_handed_what_a_handed_function_answers() {
    control(
        r#"
    use /std/{Eq, print}
    use /std/ops/{Add, Number}

    pub let applied(@A : Type, @P : (A) -> Prop, law : (a : A) -> P(a), f : (A) -> A, x : A) -> P(f(x)) => law(f(x));

    pub concept Unital(A : Type, use Add(A), use Number(A)) : Prop { add_zero(x : A) -> Eq()(x + 0, x) }

    pub let summed(@A : Type, use Add(A), use Number(A), use Unital(A), x : A, y : A) -> Eq()(x + y + 0, x + y) =>
        Unital/add_zero(x + y);

    print("cited")
    "#,
        b"cited",
    );
}

/// The certifier alone refused the program, at the recursion `at` for building no value of what it answers: the elaborator, which asks no value of a recursion, refused nothing.
fn refused_for_no_value_alone(refusals: &Refusals, at: &str) {
    refusals
        .by_certifier_in(at, |error| {
            matches!(error, curios_cert::Error::NoValue { .. })
        })
        .not_by_elaborator(|_| true);
}

/// [`HANDED`] made by `edits` into a program whose `forged` refutes a function it is handed, accepted whatever function the program hands; and with `looped` declared, a recursion answering what such a function does, refused at `at` for building no value of what it answers.
fn refuted_of_any_function_handed(edits: &[(&str, &str)], looped: &str, at: &str) {
    let declared = fill!("${looped}\n\n    pub let forged(", looped);
    refused_for_no_value_alone(
        &control(HANDED, b"computed first")
            .edited(edits, b"computed first")
            .refused(&[("pub let forged(", declared.as_str())]),
        at,
    );
}

/// `Never`'s declaration, a structure holding a proof no value builds.
const NEVER: &str = "struct Never : Type { n : Nat, ok : Holds(n < 0) }";

/// A recursion answering a `Never`, which the program could hand a lemma refuting it.
const LOOPED_NEVER: &str = "let never(k : Nat) -> Never => never(k);";

// A proof field projected out of what a function answers may be taken apart: no value builds a `Never`, so no recursion answers one, and the function handed returns.
#[test]
fn a_proof_field_of_what_a_parameter_answers_is_taken_apart() {
    refuted_of_any_function_handed(
        &[
            ("use /std/Bool/{False}", "use /std/Bool/{False, Holds}"),
            (
                REFUTE,
                &fill!(
                    "${never}\n\n    let refute(g : (Nat) -> Never) -> False => g(0).ok;",
                    never = NEVER
                ),
            ),
            (HANDED_AT, "f : (Nat) -> Never"),
            (COMPUTED, "cast(match refute(f) end, 5)"),
        ],
        LOOPED_NEVER,
        "/never",
    );
}

// What a function is applied to inside a call is no more computed than what it answers in the proof itself: `List/map(xs, g)` applies `g` where the proof reads `List/get`'s answer, and `mine(xs, g)`, a recursion the program writes, applies it in its own body, which the proof never unfolds at a list no literal fixes. Either way the proof field projected out of what they build is taken apart, of a function that returns.
#[test]
fn a_proof_field_of_what_a_call_builds_from_a_parameter_is_taken_apart() {
    for (lemmas, built) in [
        ("", "List/map(xs, g)"),
        (
            "let mine(xs : List(Nat), g : (Nat) -> Never) -> List(Never) =>\n        match xs | [] => [] | [h, ..t] => [g(h), ..mine(t, g)] end;\n\n    ",
            "mine(xs, g)",
        ),
    ] {
        let refute = fill!(
            "${never}\n\n    ${lemmas}let refute(xs : List(Nat), g : (Nat) -> Never, at : Holds(0 < List/length(${built}))) -> False =>\n        List/get(${built}, 0, @at).ok;",
            never = NEVER,
            lemmas,
            built
        );
        refuted_of_any_function_handed(
            &[
                (
                    "use /std/{Nat, Str, Eq, print}",
                    "use /std/{Nat, Str, Eq, List, print}",
                ),
                (
                    "use /std/Bool/{False}",
                    "use /std/Bool/{False, Holds, True}",
                ),
                (REFUTE, &refute),
                (HANDED_AT, "f : (Nat) -> Never"),
                (COMPUTED, "cast(match refute([1], f, True/qed()) end, 5)"),
            ],
            LOOPED_NEVER,
            "/never",
        );
    }
}

// A type computed by a fold over a variable stands unreduced, and is `Empty` at every list here: the fold answering a type, a family applied to its argument, or the type of what a case holds. What a function at it answers may be taken apart, since a recursion at it, of which no value is built, is refused where it is declared.
#[test]
fn what_is_typed_by_an_unreduced_fold_is_taken_apart() {
    for (declared, answer, refute) in [
        ("", "List/fold(xs, Empty, (_, t) => t)", "match g([]) end"),
        (
            "",
            "List/fold(xs, (_ : Nat) => Empty, (_, t) => t)(0)",
            "match g([]) end",
        ),
        (
            "induct Held(xs : List(Nat)) : Type\n    | held(p : List/fold(xs, False, (_, t) => t))\n    end\n\n    ",
            "Held(xs)",
            "match g([]) | held(p) => p end",
        ),
    ] {
        let lemma = fill!(
            "${declared}let refute(g : (xs : List(Nat)) -> ${answer}) -> False => ${refute};",
            declared,
            answer,
            refute
        );
        let handed = fill!("f : (xs : List(Nat)) -> ${answer}", answer);
        let looped = fill!(
            "let handed(xs : List(Nat)) -> ${answer} => handed(xs);",
            answer
        );
        refuted_of_any_function_handed(
            &[
                (
                    "use /std/{Nat, Str, Eq, print}",
                    "use /std/{Nat, Str, List, Eq, print}",
                ),
                (REFUTE, &lemma),
                (HANDED_AT, &handed),
                (COMPUTED, "cast(match refute(f) end, 5)"),
            ],
            &looped,
            "/handed",
        );
    }
}

// A part an arm binds of what a function answers may be taken apart too: `Wrap`'s one case holds an `Empty`, so no value of it is built, whether the arm is on the application or on a local a `let` binds to it.
#[test]
fn a_payload_of_what_a_parameter_answers_is_taken_apart() {
    for body in [
        "match g(0) | wrap(e) => match e end end",
        "let w = g(0);\n        match w | wrap(e) => match e end end",
    ] {
        let refute = fill!(
            "induct Wrap : Type\n    | wrap(e : Empty)\n    end\n\n    let refute(g : (Nat) -> Wrap) -> False =>\n        ${body};",
            body
        );
        refuted_of_any_function_handed(
            &[
                (REFUTE, &refute),
                (HANDED_AT, "f : (Nat) -> Wrap"),
                (COMPUTED, "cast(match refute(f) end, 5)"),
            ],
            "let wrapped(k : Nat) -> Wrap => wrapped(k);",
            "/wrapped",
        );
    }
}

// A proof may split on what a function it was handed answers, which the program never computes: handed `spin`, a recursion at `Bool`, a type that has a value, `kept` goes on.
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

// A lemma may be handed what a function answers, and one handed a proof of it, `Eq/sym` over the archived prelude: handed `spin`, a recursion at `Nat`, `kept` goes on.
#[test]
fn a_lemma_may_be_handed_what_a_function_answers() {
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

// A constructor at `Prop` of the program's own family may be handed what a function answers, as one of the prelude's may.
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

// A proof may project a proof field out of a structural recursion's call of itself: the group descends, so the proof reaches nothing not known to terminate.
#[test]
fn a_proof_field_of_a_members_own_call_is_taken_apart() {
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

// A proof may be projected out of what a computing definition answers, handed what functions answer: `packed`'s proof reduces to `Eq/refl()`, whatever `f(n)` and `e(n)` are, and handed `spin`, `kept` goes on.
#[test]
fn a_proof_projected_out_of_a_definition_handed_what_a_function_answers_is_accepted() {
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

// A law projected out of a proof whose type a recursive member computes, read where an arm refines its index, is typed at the type the arm restates the proof at, the member's call forced to the tuple it unfolds to, as `/std`'s trie lemmas read `twigs.0.agree` once their list is a cons.
#[test]
fn a_law_read_out_of_a_recursive_familys_refined_proof_is_typed_where_the_arm_refines_it() {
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

// A law read out of a record of laws, a proof no checker unfolds, may take apart an `Empty` it is handed, and what a function answers alike.
#[test]
fn a_law_read_out_of_a_record_of_laws_may_be_handed_what_a_function_answers() {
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
    .edited(
        &[(
            "match laws.absurd(f, e) end",
            "match laws.absurd(f, f(0)) end",
        )],
        b"read as a law",
    );
}

/// A program whose proof binds a law read out of a witness and refines an index by it: `Flipped`'s law at `Empty` is the lemma `flip`, which holds its first argument and takes its proof apart.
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

// A law read out of a witness is the call its field holds: `Flipped/flipped(f(0), e)` reduces to `flip(f(0), e)`, a lemma's call, which takes its proof apart, or what `f` answers where the lemma takes its first argument apart instead.
#[test]
fn a_law_read_out_of_a_witness_may_take_apart_what_a_function_answers() {
    control(WITNESSED, b"read as its lemma").edited(
        &[(
            "let flip(_ : Empty, @n : Nat, @m : Nat, e : Eq()(n, m)) -> Eq()(m, n) => Eq/sym(e);",
            "let flip(held : Empty, @n : Nat, @m : Nat, _ : Eq()(n, m)) -> Eq()(m, n) => match held end;",
        )],
        b"read as its lemma",
    );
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

// A transport along an equation of a decision to `False` may carry a lemma's proof of how long `f` mapped over a list is, `Holds(b)` at an open `b`, or data at a type as open, `Kind(b)`, which `kept` answers handed `f`: the match with no arm on either takes apart what the program never computes.
#[test]
fn a_transport_may_carry_what_a_definition_handed_a_function_answers() {
    control(CARRIED, b"a proof hands nothing on").edited(
        &[(
            "match Eq/subst((b : Bool) => Holds(b), e, weaken(List/length(List/map(xs, f)), k, p)) end;",
            "match Eq/subst((b : Bool) => Kind(b), e, kept(xs, f, kind)) end;",
        )],
        b"a proof hands nothing on",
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

// The same transport under a binder its lambda writes: `weaken`'s proof names the `p` the lambda binds, and `kept`'s data the `kind` it binds, either carried as it is beside the binder.
#[test]
fn a_transport_under_a_binder_may_carry_what_a_definition_handed_a_function_answers() {
    control(
        CARRIED_UNDER_A_LAMBDA,
        b"a proof under a binder hands nothing on",
    )
    .edited(
        &[(
            "match Eq/subst((b : Bool) => Holds(b), carried, weaken(List/length(List/map(xs, f)), k, p)) end;",
            "match Eq/subst((b : Bool) => Kind(b), carried, kept(xs, f, kind)) end;",
        )],
        b"a proof under a binder hands nothing on",
    );
}

// A goal in the tail of a `let` is typed as the tail is, over the local, so a proof it states reads what the program computed by its name: `r`'s type is the match's goal, and nothing reads the match before `e` is computed. Stating the proof of `loop(n)` itself, the type reaches `loop`.
#[test]
fn a_proof_a_goal_states_reads_a_computed_local_by_name() {
    let program = control(
        r#"
    use /std/{Nat, Bool, Eq, print}

    let loop(k : Nat) -> Nat => loop(k);

    let same(e : Nat) -> Eq()(e, e) => match e | 0 => Eq/refl() | _ => Eq/refl() end;

    struct Held(n : Nat, p : Eq()(n, n)) : pub Type { x : Nat }

    let kept(n : Nat, b : Bool) -> Nat =>
        match n
        | 0 => 1
        | _ =>
            let e = loop(n);
            let r : Held(e, same(e)) = match b | true => Held { x = 2 } | false => Held { x = 3 } end;
            r.x
        end;

    print(Nat/to_str(kept(0, true)))
    "#,
        b"1",
    );
    refused_as_reaching_loop(
        &program.refused(&[("Held(e, same(e))", "Held(e, same(loop(n)))")]),
        "/kept",
    );
}
