//! Shift counts cross exactly until they exceed every representable magnitude; only a nonzero left shift past the array's capacity refuses.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_num::{Integer, Natural},
};

/// Counts at both sides of a limb and the unsigned wire boundary preserve zero and the sign, including counts wider than the wire, which saturate beyond every bit the runtime can hold.
#[test]
fn a_count_past_every_representable_bit_preserves_zero_and_the_sign() {
    let rows = [
        "Nat/to_str(Nat/shr(1180591620717411303424 + n, 4294967295 + n))",
        "Nat/to_str(Nat/shr(1180591620717411303424 + n, 4294967296 + n))",
        "Nat/to_str(Nat/shr(1180591620717411303424 + n, 18446744073709551615 + n))",
        "Nat/to_str(Nat/shr(1180591620717411303424 + n, 18446744073709551616 + n))",
        "Int/to_str(Int/shr(Int/sub(i, 1180591620717411303425), 4294967296 + n))",
        "Int/to_str(Int/shr(Int/sub(i, 1180591620717411303425), 18446744073709551616 + n))",
        "Nat/to_str(Nat/shl(n, 4294967296 + n))",
        "Nat/to_str(Nat/shl(n, 18446744073709551615 + n))",
        "Nat/to_str(Nat/shl(n, 18446744073709551616 + n))",
        "Int/to_str(Int/shl(i, 18446744073709551616 + n))",
    ];
    let compiled = compile(&table(&rows, true)).expect("the shift table compiles");
    let expected: &[&[u8]] = &[
        b"0", b"0", b"0", b"0", b"-1", b"-1", b"0", b"0", b"0", b"+0",
    ];
    for (index, expected) in expected.iter().enumerate() {
        assert_eq!(
            run_row(&compiled, index).expect("the shift runs"),
            *expected,
            "wrong value for {}",
            rows[index]
        );
    }
}

/// The maximum array has `2³² - 1` limbs, or that many times 32 bits. Shifting one by that width needs one extra limb and must refuse before allocating; a sign does not change that bound.
#[test]
fn a_nonzero_result_past_the_limb_array_capacity_refuses_before_allocating_the_result() {
    let rows = [
        "Nat/to_str(Nat/shl(1 + n, 137438953440 + n))",
        "Int/to_str(Int/shl(Int/sub(i, 1), 137438953440 + n))",
        "Nat/to_str(Nat/shl(2147483648 + n, 137438953409 + n))",
        "Nat/to_str(Nat/shl(1 + n, 18446744073709551615 + n))",
        "Nat/to_str(Nat/shl(1 + n, 18446744073709551616 + n))",
    ];
    let compiled = compile(&table(&rows, true)).expect("the shift table compiles");
    for (index, row) in rows.iter().enumerate() {
        let error =
            run_row(&compiled, index).expect_err("the magnitude exceeds the array capacity");
        assert!(
            error.contains("panic: a length or a capacity is past the most"),
            "wrong refusal for {row}: {error}"
        );
        assert!(
            error.contains("2^32 - 1 elements"),
            "the refusal names the array's limit: {error}"
        );
    }
}

/// A count is read from the host-tainted table so neither folder can answer it. Each run retains and shifts a half-gibibyte magnitude, reaching both sides of the old saturation boundary.
#[test]
fn a_count_past_one_word_keeps_each_bit_of_the_result() {
    let rows = [
        "Nat/to_str(Nat/shr(Nat/shl(1, 4294967295 + n), 4294967294 + n))",
        "Nat/to_str(Nat/shr(Nat/shl(1, 4294967296 + n), 4294967295 + n))",
        "Nat/to_str(Nat/shr(Nat/shl(1, 4294967295 + n), 4294967296 + n))",
        "Int/to_str(Int/shr(Int/shl(-1, 4294967296 + n), 4294967295 + n))",
        "Int/to_str(Int/shr(Int/shl(+1, 4294967295 + n), 4294967296 + n))",
    ];
    let compiled = compile(&table(&rows, true)).expect("the shift table compiles");
    let expected: &[&[u8]] = &[b"2", b"2", b"0", b"-2", b"+0"];
    for (index, expected) in expected.iter().enumerate() {
        assert_eq!(
            run_row(&compiled, index).expect("the shift runs"),
            *expected,
            "wrong value for {}",
            rows[index]
        );
    }
}

/// A count beside a width answers one way however its answer is come to: at 31 a right shift of an i31 has reached its sign, at 32 a left shift leaves the word the fast path shifts in, and at each multiple of 32 a magnitude moves by whole limbs with no bits left over. A count written in the code is a shift as it stands below those, and takes the general way from them on.
#[test]
fn a_count_beside_a_width_answers_alike_evaluated_and_run_with_either_operand_written() {
    let power = |bits: u32| 1i128 << bits;
    let counts = |past: &[u128]| {
        [0, 1, 29, 30, 31, 32, 33, 62, 63, 64, 65, 96, 128]
            .iter()
            .chain(past)
            .copied()
            .map(Natural::from)
            .collect::<Vec<_>>()
    };
    // A left shift builds what it answers, so only a right shift is given the counts past a word.
    let left = counts(&[]);
    let right = counts(&[1 << 31, 1 << 32, 1 << 64]);
    let integers = [
        0,
        1,
        -1,
        3,
        -3,
        power(30) - 1,
        -power(30),
        power(31) - 1,
        -power(31) - 1,
        power(63) + 1,
        -power(64),
        power(96) - 1,
    ]
    .map(Integer::from);
    let naturals = [
        0u128,
        1,
        3,
        (1 << 30) - 1,
        1 << 31,
        (1 << 32) - 1,
        (1 << 63) + 1,
        (1 << 96) - 1,
    ]
    .map(Natural::from);

    answer_alike(&[
        grid(
            "int_shifted_left",
            &integers,
            &left,
            &[(
                |x, count| format!("Int/shl({x}, {count})"),
                |x, count| {
                    x.shl_within(count, u64::MAX)
                        .expect("an unlimited shift answers")
                },
            )],
        ),
        grid(
            "int_shifted_right",
            &integers,
            &right,
            &[(
                |x, count| format!("Int/shr({x}, {count})"),
                |x, count| x >> count,
            )],
        ),
        grid(
            "nat_shifted_left",
            &naturals,
            &left,
            &[(
                |x, count| format!("Int/of_nat(Nat/shl({x}, {count}))"),
                |x, count| {
                    Integer::from(
                        x.shl_within(count, u64::MAX)
                            .expect("an unlimited shift answers"),
                    )
                },
            )],
        ),
        grid(
            "nat_shifted_right",
            &naturals,
            &right,
            &[(
                |x, count| format!("Int/of_nat(Nat/shr({x}, {count}))"),
                |x, count| Integer::from(x >> count),
            )],
        ),
    ]);
}
