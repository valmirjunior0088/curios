//! The closure, the entries erased before it, and the gate over a call graded over other than its caller part's parameters, which no path through a group can be read off: each claims nothing.

use {
    super::test_support::*,
    crate::totality::*,
    curios_core::{CallMatrix, Size},
};

/// A self-call whose matrix is not square was graded short, and a pair of calls that do not compose was too, so neither closes to a cycle that passes: `decide` reads each as `Unfounded`, where reading it as no cycle would accept a recursion the walk found and could not grade.
#[test]
fn a_call_graded_short_claims_nothing() {
    let short = call(0, 0, matrix(&[&[Size::Same, Size::Same]]));
    assert_eq!(decide(vec![short]), Totality::Unfounded);

    let into = call(0, 1, matrix(&[&[Size::Less]]));
    let back = call(1, 0, matrix(&[&[Size::Less], &[Size::Less]]));
    assert_eq!(decide(vec![into, back]), Totality::Unfounded);
}

/// A call of part 0 over eight parameters to itself, its first argument smaller than the first parameter and its `column + 1`th the parameter `handed[column]`, no smaller.
fn permuting(handed: [usize; 7]) -> Call {
    let mut matrix = CallMatrix::unknown(8, 8);
    matrix.set(0, 0, LESS);
    for (column, row) in handed.into_iter().enumerate() {
        matrix.set(row, column + 1, SAME);
    }
    call(0, 0, matrix)
}

/// Two calls that shrink their first argument and permute the seven others, which no call shrinks, close to a matrix for each of the 5040 permutations, past the bound, so the closure of the calls as they were graded claims nothing; `decide` erases the entries among the seven, whose cycles hold no decrease, before it closes, and the first argument's descent is all there is left to close.
#[test]
fn arguments_permuted_without_shrinking_are_erased_before_the_closure() {
    let calls = vec![
        permuting([2, 3, 4, 5, 6, 7, 1]),
        permuting([2, 1, 3, 4, 5, 6, 7]),
    ];

    assert!(close(calls.clone()).is_none());
    assert_eq!(decide(calls), Totality::Total);
}
