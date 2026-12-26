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

    assert_eq!(close(calls.clone()).err(), Some(Unclosed::Outgrown));
    assert_eq!(decide(calls), Totality::Total);
}

/// A call is extended by the calls its callee makes and tried against no other: a member that calls a quarter of a million others, none of which calls any, closes to its own calls at once. Trying each of its calls against every other would take minutes.
#[test]
fn a_call_is_extended_by_its_callees_calls_alone() {
    let calls = (1..=1 << 18)
        .map(|callee| call(0, callee, matrix(&[])))
        .collect::<Vec<_>>();
    let closure = close(calls.clone()).expect("no call follows another");

    assert!(closure.calls() == calls, "the closure is the calls given");
}

/// The places among the calls given of the calls the first call of `calls`' closure that repeats without descending was made of.
fn circuit(calls: Vec<Call>) -> Option<Vec<usize>> {
    let closure = close(calls).ok()?;
    let repeats = repeating(&closure).next()?;
    Some(closure.made_of(repeats))
}

/// A call that hands its parameter on no smaller is a circuit of its own.
#[test]
fn a_call_handing_its_parameter_on_is_a_circuit_alone() {
    assert_eq!(circuit(vec![call(0, 0, matrix(&[&[SAME]]))]), Some(vec![0]));
}

/// Two members calling each other, each handing the other's parameters on swapped, repeat only through both, so the circuit is both calls, in the order they are made.
#[test]
fn a_circuit_through_two_members_is_both_calls_in_order() {
    let swapped = || matrix(&[&[NONE, SAME], &[SAME, NONE]]);
    assert_eq!(
        circuit(vec![call(0, 1, swapped()), call(1, 0, swapped())]),
        Some(vec![0, 1])
    );
}

/// Two calls each smaller in one argument and of no known size in the other repeat as one without descending, though each descends alone: the circuit is both.
#[test]
fn calls_each_descending_alone_are_a_circuit_together() {
    let first = matrix(&[&[LESS, NONE], &[NONE, NONE]]);
    let second = matrix(&[&[NONE, NONE], &[NONE, LESS]]);
    assert_eq!(
        circuit(vec![call(0, 0, first), call(0, 0, second)]),
        Some(vec![0, 1])
    );
}

/// A call that swaps its arguments repeats only once it is taken twice, so its circuit is the call taken twice.
#[test]
fn a_permuting_call_is_a_circuit_taken_as_often_as_it_permutes() {
    let swapped = matrix(&[&[NONE, SAME], &[SAME, NONE]]);
    assert_eq!(circuit(vec![call(0, 0, swapped)]), Some(vec![0, 0]));
}

/// A call graded over fewer parameters than the call it follows hands does not compose with it, and the closure names both.
#[test]
fn calls_that_do_not_compose_are_named() {
    let into = call(0, 1, matrix(&[&[LESS]]));
    let back = call(1, 0, matrix(&[&[LESS], &[LESS]]));
    assert_eq!(
        close(vec![into, back]).err(),
        Some(Unclosed::Unmatched {
            made_of: vec![0],
            by: 1
        })
    );
}
