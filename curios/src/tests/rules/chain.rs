//! The chain both checkers run where two operations over neutral operands meet: what it holds one, and the near misses beside them it keeps apart.
//!
//! The chain is `curios-rules`'s `convert_intrinsics`, and the rule is `documentation/design/soundness/conversion-is-one-relation-in-both-checkers.md`. The certifier's halves share each name in `curios_cert`'s `certifier::convert::tests::structural`.

use {super::test_support::*, curios_common::fill, curios_elab::Error};

// No operation converts with its operands exchanged. A chain that read `-` as an operation that commutes would hold two terms one that part at `a := 5`, `b := 3`, where one side is `2` and the other `0`, and `Eq/subst` would carry `True` to `False`; that a sum's and a product's operands stand in either order is a law of theirs, `Nat/add/comm` and `Nat/mul/comm`, which the author cites. The control states each beside itself respelled, whose operands convert each in its place.
#[test]
fn an_operation_does_not_convert_with_its_operands_exchanged() {
    for operator in ["+", "*", "-"] {
        let respelled = fill!("Eq()(a ${operator} b, same(a) ${operator} b)", operator);
        let exchanged = fill!("Eq()(a ${operator} b, b ${operator} a)", operator);
        let refused = fill!(
            "/std/Eq/Eq(Nat)(a ${operator} b, b ${operator} a)",
            operator
        );

        control(
            &fill!(
                r#"
        use /std/{Nat, Eq}

        def same(n: Nat) -> Nat => n;
        def exchanged(a: Nat, b: Nat) -> ${respelled} => Eq/refl();
        /std/print("ok")
        "#,
                respelled = respelled.as_str()
            ),
            b"ok",
        )
        .refused(&[(&respelled, &exchanged)])
        .by_elaborator_in(
            "/exchanged",
            |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == refused),
        );
    }
}

// A proposition apart by a law of `Bool`'s alone is refused as its author wrote it: a conjunction against its operands swapped agrees at every assignment, but a connective steps as its definition does and no further, the law is `/std`'s to prove, and the refusal states the two sides untouched. The control is a conjunction whose first operand is `false`, which is `false`.
#[test]
fn a_proposition_apart_by_a_law_of_bools_is_refused_as_its_author_wrote_it() {
    control(
        r#"
        use /std/{Bool, Eq}

        def stepped(a: Bool, b: Bool) -> Eq()(false && (a || b), false) => Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("def stepped(", "def commuted("),
        ("Eq()(false && (a || b), false)", "Eq()(a && b, b && a)"),
    ])
    .by_elaborator_in(
        "/commuted",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/std/Eq/Eq(Bool)(match a | false => false | true => b end, match b | false => false | true => a end)"),
    );
}

// A connective is one with another term only where its definition, a match on its first operand, steps it to that term: `a && b` and `a || b` part at `a := true`, `b := false`, and their agreeing elsewhere is no step. The control is a conjunction whose first operand is `true`, which is its second.
#[test]
fn a_conjunction_does_not_convert_with_the_disjunction_of_its_operands() {
    control(
        r#"
        use /std/{Bool, Eq}

        def stepped(a: Bool, b: Bool) -> Eq()(true && (a || b), a || b) => Eq/refl();
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("def stepped(", "def confused("),
        ("Eq()(true && (a || b), a || b)", "Eq()(a && b, a || b)"),
    ])
    .by_elaborator_in(
        "/confused",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/std/Eq/Eq(Bool)(match a | false => false | true => b end, match a | false => b | true => true end)"),
    );
}
