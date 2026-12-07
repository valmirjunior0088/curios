//! The packed carrier's shared vocabulary: the `/sys` fill and pointwise combinations, the `/std` `not` derived over them, and a rotation written over `drop` and `slice`.

use super::test_support::*;

/// **Every row is tainted in an operand, never in a length.** The pointwise operations state `len(a) == len(b)` as a decided bound, so a tainted length would leave the obligation stuck and the row would not compile at all — the taint goes in a *byte* (`Byte/of_nat(Nat/and(60 + n, 255))` is a `Byte` the folder cannot see through) or in a fill's generator, both of which leave the length structural. `replicate`'s own count is safe to taint precisely because a fill carries no bound.
#[test]
fn the_packed_bitwise_operations_agree_between_the_folder_and_the_backend() {
    let outputs = folded_matches_runtime(&[
        "Nat/to_str(Byte/to_nat(Option/unwrap_or(Bytes/try_get(/std/Bytes/and(0x[240, 15], 0x[Byte/of_nat(Nat/and(60 + n, 255)), 255]), 0), 0)))",
        "Nat/to_str(Byte/to_nat(Option/unwrap_or(Bytes/try_get(/std/Bytes/replicate(3 + n, Byte/of_nat(Nat/and(0xA5 + n, 255))), 1), 0)))",
    ]);

    assert_eq!(outputs, [b"48".to_vec(), b"165".to_vec()]);
}

/// The derived vocabulary: `not` over the fill, and a rotation over `drop` and `slice`.
///
/// **The count is tainted here, where the operands were tainted above.** A rotation takes its count modulo the width, so a count the folder cannot read exercises `Nat/rem`'s own bound under a guard rather than over a literal, which is the half of such a definition the constant-folded spelling never reaches; the rotation is a lambda applied to its operand, so the guard reads a width the elaborator does not see as a literal. Whole bytes move: rotating by one toward the high end puts the last byte first.
#[test]
fn the_derived_not_and_a_rotation_agree_between_the_folder_and_the_backend() {
    let outputs = folded_matches_runtime(&[
        "Nat/to_str(Byte/to_nat(Option/unwrap_or(Bytes/try_get(/std/Bytes/not(0x[240, 15]), 0), 0)))",
        "Nat/to_str(Byte/to_nat(Option/unwrap_or(Bytes/try_get(((b: Bytes) => match 0 < Bytes/length(b) | true => let keep = Bytes/length(b) - (1 + n) % Bytes/length(b); 0x[..Bytes/drop(b, keep), ..Bytes/slice(b, 0, keep)] | false => b end)(0x[1, 2, 3]), 0), 0)))",
    ]);

    assert_eq!(outputs, [b"15".to_vec(), b"3".to_vec()]);
}
