//! Every `Int` intrinsic's emitted shape: the i31 fast path it computes in, the one result it boxes past it, and a remainder held in a word.

use crate::test_support::*;

// --- Int ------------------------------------------------------------------

#[test]
fn int_add_keeps_an_i31_fast_path_and_grows_past_it() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::IntAdd,
        vec![int(3), int(-4)],
    ));
    assert_contains(&wat, "i32.add");
    assert_contains(&wat, "call $big/of_i64");
    assert_contains(&wat, "call $big/add");
    assert_refuses_nothing(&wat);
}

/// An integer taken to a natural is handed on as it is once it is found not negative, an i31 by its sign and a boxed one by the helper, and refused otherwise by the compiler's own fault.
#[test]
fn int_to_nat_refuses_a_negative_and_boxes_nothing() {
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::IntToNat,
        1,
        vec![],
    ));
    let operate = operate(&wat);

    assert_contains(operate, "i32.lt_s");
    assert_contains(operate, "call $big/cmp");
    assert_contains(operate, "call $refuse/invariant");
    assert_absent(operate, "call $big/of_i64");
}

#[test]
fn int_mul_widens_to_i64_and_grows_past_the_i31() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::IntMul,
        vec![int(3), int(-4)],
    ));
    assert_contains(&wat, "i64.mul");
    assert_contains(&wat, "call $big/mul");
    assert_refuses_nothing(&wat);
}

/// Euclid's quotient is the truncated one stepped toward the divisor's sign where the truncated remainder, `a - q · d`, is below zero, so the fast path divides once and multiplies back. `-2³⁰ / -1` is the one quotient that outgrows its dividend, so it checks its result as a sum does. The only refusal reachable is the magnitude division's zero-divisor guard, which the evidence every division carries makes the compiler's fault.
#[test]
fn int_div_steps_the_truncated_quotient_and_boxes_the_one_past_the_i31() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::IntDiv,
        vec![int(-9), int(3)],
    ));
    assert_contains(&wat, "i32.div_s");
    assert_contains(&wat, "i32.mul");
    assert_contains(&wat, "call $big/of_i64");
    assert_contains(&wat, "call $big/div");
    assert_eq!(
        refusals_besides_the_exit(&wat),
        count(&wat, "call $refuse/invariant")
    );
}

/// Euclid's remainder is the truncated one raised by the divisor's magnitude where it is below zero, which keeps it in the i31.
#[test]
fn int_rem_raises_the_truncated_remainder_by_the_divisor_s_magnitude() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::IntRem,
        vec![int(-9), int(3)],
    ));
    assert_contains(&wat, "i32.rem_s");
    assert_contains(&wat, "i32.xor");
    assert_contains(&wat, "call $big/rem");
    assert_absent(&wat, "call $big/of_i64");
}

// Euclid's quotient by a positive literal `2ᵏ` is the floor, the arithmetic shift by `k`, and the remainder the mask of the `k` low bits, whatever the dividend's sign; past the i31, the division's own helpers. A negative power is divided.
#[test]
fn an_int_division_by_a_positive_power_of_two_is_an_arithmetic_shift_and_a_mask() {
    let div = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::IntDiv,
        1,
        vec![int(16)],
    ));
    assert_contains(&div, "i32.const 4\n");
    assert_contains(&div, "i32.shr_s");
    assert_absent(&div, "i32.div_s");
    assert_contains(&div, "call $big/div");

    let rem = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::IntRem,
        1,
        vec![int(16)],
    ));
    assert_contains(&rem, "i32.const 15\n");
    assert_absent(&rem, "i32.rem_s");
    assert_contains(&rem, "call $big/rem");

    let negative = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::IntDiv,
        1,
        vec![int(-16)],
    ));
    assert_contains(&negative, "i32.div_s");
}

#[test]
fn int_lt_compares_signed() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::IntLt,
        vec![int(-3), int(4)],
    ));
    assert_contains(&wat, "i32.lt_s");
    assert_contains(&wat, "call $big/cmp");
    assert_refuses_nothing(&wat);
}

// An `Int`'s magnitude is the operand or its negation: of an i31 by a machine comparison, the one negation that leaves the i31 boxed as a sum's result is, and of a boxed value by `big/cmp` against zero over `big/add` under its flip. Nothing is refused.
#[test]
fn an_int_s_magnitude_selects_the_operand_or_its_negation_and_boxes_the_one_past_the_i31() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::IntAbs,
        vec![int(-7)],
    ));
    assert_contains(&wat, "i32.sub");
    assert_contains(&wat, "i32.ge_s");
    assert_contains(&wat, "select");
    assert_contains(&wat, "call $big/of_i64");
    assert_contains(&wat, "call $big/add");
    assert_contains(&wat, "call $big/cmp");
    assert_refuses_nothing(&wat);
}

/// A remainder by a small literal lies below it, so the representation analysis holds it in a word: the fast path's `i32` is the value, a helper's answer is narrowed rather than boxed, and the exit reads the word with no narrowing of its own.
#[test]
fn a_remainder_by_a_small_literal_is_held_in_a_word() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::NatRem,
        vec![nat(0x8000_0000), nat(7)],
    ));
    assert_contains(&wat, "i32.rem_u");
    assert_absent(&wat, "call $big/word");
    assert_eq!(
        refusals_besides_the_exit(&wat),
        count(&wat, "call $refuse/invariant")
    );
}
