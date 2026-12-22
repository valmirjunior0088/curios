//! Compile-time evaluation of an intrinsic, and the traps it must not fold away.

use {
    super::*,
    crate::*,
    curios_num::{Binary, Floating, Natural},
};

#[test]
fn preserves_traps_and_folds_exact_u32_nat_add() {
    assert_eq!(
        evaluate(
            Intrinsic::NatAdd,
            &[
                Atom::Literal(Literal::Nat(Natural::from(20u32))),
                Atom::Literal(Literal::Nat(Natural::from(22u32))),
            ],
        ),
        Some(Literal::Nat(Natural::from(42u32)))
    );
    // The numeric law: the folder computes exactly, past any machine width, and a result past the i31 materializes as a boxed magnitude.
    assert_eq!(
        evaluate(
            Intrinsic::NatAdd,
            &[
                Atom::Literal(Literal::Nat(Natural::from(0x7fff_ffffu32))),
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
            ],
        ),
        Some(Literal::Nat(Natural::from(0x8000_0000u32)))
    );
    assert_eq!(
        evaluate(
            Intrinsic::NatDiv,
            &[
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
            ],
        ),
        None
    );
}

/// A number is held bare and a float boxed whatever its value, where a byte literal is an i31 or a rope by its length, so its test is left to the run.
#[test]
fn a_byte_literal_is_not_said_to_be_held_boxed() {
    let is_immediate = |literal| evaluate(Intrinsic::IsImmediate, &[Atom::Literal(literal)]);
    let answer = |bit: u32| Some(Literal::Nat(Natural::from(bit)));

    assert_eq!(is_immediate(Literal::Nat(Natural::from(3u32))), answer(1));
    assert_eq!(
        is_immediate(Literal::Flt(Floating::from_bits(0))),
        answer(0)
    );
    assert_eq!(is_immediate(Literal::Bytes(Binary::from_bytes([1]))), None);
}
