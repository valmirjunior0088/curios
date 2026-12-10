//! The chain both checkers run where two operations over neutral operands meet: what it holds one, and the near misses beside them it keeps apart.
//!
//! The chain is `curios-analysis`'s `convert_intrinsics`, and the rule is `documentation/design/soundness/conversion-is-one-relation-in-both-checkers.md`. The certifier's halves share each name in `curios_cert`'s `certifier::convert::tests::structural`.

use {super::test_support::*, curios_elab::Error};

// A truncated difference does not commute where a sum does: at `a := 5`, `b := 3` one side is `2` and the other `0`, so a chain that read `-` as a commutative operation, pairing its operands as it pairs a sum's, would hold the two one and `Eq/subst` would carry `True` to `False`. The control states the sum, whose operands the chain pairs.
#[test]
fn a_difference_does_not_convert_with_its_operands_swapped() {
    control(
        r#"
        use /std/{Nat, Eq}

        let swapped(a: Nat, b: Nat) -> Eq()(a + b, b + a) => Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Eq()(a + b, b + a)", "Eq()(a - b, b - a)"),
    ])
    .by_elaborator_in(
        "/swapped",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/std/Eq/Eq(Nat)(a - b, b - a)"),
    );
}

// A proposition apart by a law of `Bool`'s alone is refused as its author wrote it: a conjunction against its operands swapped agrees at every assignment, but a connective steps as its definition does and no further, the law is `/std`'s to prove, and the refusal states the two sides untouched. The control is a conjunction whose first operand is `false`, which is `false`.
#[test]
fn a_proposition_apart_by_a_law_of_bools_is_refused_as_its_author_wrote_it() {
    control(
        r#"
        use /std/{Bool, Eq}

        let stepped(a: Bool, b: Bool) -> Eq()(false && (a || b), false) => Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("let stepped(", "let commuted("),
        ("Eq()(false && (a || b), false)", "Eq()(a && b, b && a)"),
    ])
    .by_elaborator_in(
        "/commuted",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/std/Eq/Eq(Bool)(a && b, b && a)"),
    );
}

// A connective is one with another term only where its definition, a match on its first operand, steps it to that term: `a && b` and `a || b` part at `a := true`, `b := false`, and their agreeing elsewhere is no step. The control is a conjunction whose first operand is `true`, which is its second.
#[test]
fn a_conjunction_does_not_convert_with_the_disjunction_of_its_operands() {
    control(
        r#"
        use /std/{Bool, Eq}

        let stepped(a: Bool, b: Bool) -> Eq()(true && (a || b), a || b) => Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("let stepped(", "let confused("),
        ("Eq()(true && (a || b), a || b)", "Eq()(a && b, a || b)"),
    ])
    .by_elaborator_in(
        "/confused",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/std/Eq/Eq(Bool)(a && b, a || b)"),
    );
}
