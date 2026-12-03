//! A proof releases a proposition only from a value: one the program computes before the proof, never what a function it was handed answers where only the proof applies it.

use {super::test_support::*, curios_analysis::Erased};

/// A program whose `forged` computes `e` in retained code before a proof refutes it: the branch that would loop is never taken, so the control prints.
const COMPUTED_FIRST: &str = r#"
    use /std/{Nat, Str, Eq, print}
    use /std/Bool/{False}

    induct Empty : Type end

    let loop(k : Nat) -> Empty => loop(k);

    let refute(e : Empty) -> False => match e end;

    let cast(@A : Type, @B : Type, p : Eq()(A, B), a : A) -> B => match p | refl() => a end;

    let forged(n : Nat) -> Str =>
        match n
        | 0 => "computed first"
        | _ =>
            let e = loop(n);
            cast(match refute(e) end, 5)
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
            "let e = loop(n);\n            cast(match refute(e) end, 5)",
            "cast(match refute(loop(n)) end, 5)",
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
            "let e = loop(n);\n            cast(match refute(e) end, 5)",
            "cast(match n | _ => let e = loop(n); match refute(e) end end, 5)",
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
            ("refute(e)", "refute(g(n))"),
        ]),
        "/forged",
    );
}

/// [`COMPUTED_FIRST`] with `forged`'s retained branch written as `branch`: what it computes, then its proof.
fn retained_branch(branch: &str) -> String {
    let written = "let e = loop(n);\n            cast(match refute(e) end, 5)";
    assert_eq!(
        COMPUTED_FIRST.matches(written).count(),
        1,
        "the branch stands once"
    );
    COMPUTED_FIRST.replacen(written, branch, 1)
}

// A function a `let` binds after a computed local reads that local by name: `g` answers `e`, which the program computed before `g` was bound, so the proof applying `g` obtains a value, in each checker's reading of the proof and of `g`'s value alike. Answering `loop(n)` itself, `g` reaches it.
#[test]
fn a_function_a_retained_let_binds_reads_a_computed_local_by_name() {
    let program = control(
        &retained_branch(
            "let e = loop(n);\n            let g = (k : Nat) => e;\n            cast(match refute(g(0)) end, 5)",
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
            "let spin(k : Nat) -> Empty => spin(k);\n            let e = spin(n);\n            cast(match refute(e) end, 5)",
            ("refute(e)", "refute(spin(n))"),
        ),
        (
            "let spin(k : Nat) -> Empty => spin(k);\n            let e = spin(n);\n            let g = (k : Nat) => e;\n            cast(match refute(g(0)) end, 5)",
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
                "let refute(e : Empty) -> False => match e end;",
                "let refute(e : Empty) -> False => match e end;\n\n    let lemma(n : Nat) -> False =>\n        let e = loop(n);\n        refute(e);",
            ),
            (
                "let e = loop(n);\n            cast(match refute(e) end, 5)",
                "cast(match lemma(n) end, 5)",
            ),
        ]),
        "/lemma",
    );
}
