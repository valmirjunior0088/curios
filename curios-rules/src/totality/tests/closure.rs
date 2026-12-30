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

/// Two calls that do not compose claim nothing on no cycle either, where the paths `decide` closes never meet the two.
#[test]
fn a_call_graded_short_off_every_cycle_claims_nothing() {
    let into = call(0, 1, matrix(&[&[LESS]]));
    let on = call(1, 2, matrix(&[&[LESS], &[LESS]]));

    assert_eq!(decide(vec![into, on]), Totality::Unfounded);
}

/// Every group whose calls each go from one of `pairs` to its other, by none or one of `ways`.
fn groups<'a>(
    pairs: &'a [(usize, usize)],
    ways: &'a [CallMatrix],
) -> impl Iterator<Item = Vec<Call>> + 'a {
    let choices = ways.len() + 1;

    (0..choices.pow(pairs.len() as u32)).map(move |group| {
        pairs
            .iter()
            .enumerate()
            .filter_map(|(place, &(caller, callee))| {
                let way = group / choices.pow(place as u32) % choices;

                Some(call(caller, callee, ways.get(way)?.clone()))
            })
            .collect()
    })
}

/// The paths from the members every cycle passes one of decide what every path does: on each group of three members that call each other, and each of two that call themselves as well, over two parameters handed on smaller, the same or swapped.
#[test]
fn the_paths_from_a_few_members_decide_what_every_path_does() {
    let ways = [
        matrix(&[&[LESS, NONE], &[NONE, NONE]]),
        matrix(&[&[NONE, SAME], &[SAME, NONE]]),
        matrix(&[&[SAME, NONE], &[NONE, LESS]]),
    ];
    let three = [(0, 1), (0, 2), (1, 0), (1, 2), (2, 0), (2, 1)];
    let two = [(0, 0), (0, 1), (1, 0), (1, 1)];

    let (mut total, mut unfounded) = (0, 0);
    for calls in groups(&three, &ways).chain(groups(&two, &ways)) {
        let whole = close(descending(calls.clone())).expect("the closure stays small");
        let (verdict, seen) = match repeating(&whole).next() {
            None => (Totality::Total, &mut total),
            Some(_) => (Totality::Unfounded, &mut unfounded),
        };
        *seen += 1;

        assert_eq!(decide(calls.clone()), verdict, "{calls:?}");
    }
    assert!(
        total > 0 && unfounded > 0,
        "{total} end, {unfounded} do not"
    );
}

/// The bound stops a whole closure where the paths from a few members stay within it, and the verdict is what those paths say. A member hands its six parameters to one sibling swapped and to another rotated, each smaller, and each hands them straight back: the whole closure holds every permutation for each ordered pair of the three. The group ends; with the swap handed on no smaller, going round by the first sibling twice changes nothing.
#[test]
fn a_group_whose_whole_closure_outgrows_its_bound_is_judged_by_the_paths_from_a_few() {
    let handed = |to: [usize; 6], size: Size| {
        let mut handed = CallMatrix::unknown(6, 6);
        for (row, column) in to.into_iter().enumerate() {
            handed.set(row, column, size);
        }
        handed
    };
    for (swap, repeats) in [(LESS, false), (SAME, true)] {
        let calls = descending(vec![
            call(0, 1, handed([1, 0, 2, 3, 4, 5], swap)),
            call(1, 0, handed([0, 1, 2, 3, 4, 5], SAME)),
            call(0, 2, handed([1, 2, 3, 4, 5, 0], LESS)),
            call(2, 0, handed([0, 1, 2, 3, 4, 5], SAME)),
        ]);
        let turned_at = turned_at(&calls);
        let few =
            close_from(&calls, |member| turned_at.contains(&member)).expect("within the bound");

        assert_eq!(close(calls.clone()).err(), Some(Unclosed::Outgrown));
        assert_eq!(repeating(&few).next().is_some(), repeats);
        assert_eq!(decide(calls).is_total(), !repeats);
    }
}

/// Neither the place each member stands at nor a call given twice moves a verdict, where the paths from one member stay within the bound and those from another outgrow it: a member hands its sibling each of its parameters in turn, and is handed the one the sibling takes at each of its places in turn, so the paths that start at it hold a call for every two of its parameters, and those that start at the sibling two for each.
#[test]
fn neither_a_members_place_nor_a_call_given_twice_moves_a_verdict() {
    let group = |wide: usize, narrow: usize, handed: usize| {
        let into = (1..=handed).map(move |row| {
            let mut matrix = CallMatrix::unknown(handed + 1, 2);
            matrix.set(0, 0, LESS);
            matrix.set(row, 1, if row == 1 { LESS } else { SAME });
            call(wide, narrow, matrix)
        });
        let back = (1..=handed).map(move |column| {
            let mut matrix = CallMatrix::unknown(2, handed + 1);
            matrix.set(0, 0, LESS);
            matrix.set(1, column, SAME);
            call(narrow, wide, matrix)
        });

        into.chain(back).collect::<Vec<_>>()
    };

    let mut verdicts = BTreeSet::new();
    for handed in [40, 48] {
        let [first, last] = [group(0, 1, handed), group(1, 0, handed)];
        let verdict = decide(first.clone());
        for calls in [&first, &last] {
            for twice in calls.first().into_iter().chain(calls.last()) {
                let mut given = calls.clone();
                given.push(twice.clone());
                assert_eq!(decide(given), verdict, "{handed} handed, {twice:?} twice");
            }
            assert_eq!(decide(calls.clone()), verdict, "{handed} handed");
        }
        verdicts.insert(verdict.is_total());
    }
    assert_eq!(
        verdicts,
        [false, true].into(),
        "one within the bound, one past it"
    );
}

/// The same verdict over members of one, two and three parameters, one of which calls another twice, held against every path followed by every call until none is new, which shares no table with [`close`].
#[test]
fn the_paths_from_a_few_members_decide_over_members_of_any_arity() {
    let twice = [
        matrix(&[&[LESS, NONE]]),
        matrix(&[&[NONE, SAME]]),
        matrix(&[&[SAME, SAME]]),
    ];
    let ways: [((usize, usize), [CallMatrix; 3]); 6] = [
        ((0, 1), twice.clone()),
        ((0, 1), twice),
        (
            (1, 2),
            [
                matrix(&[&[NONE, LESS, NONE], &[SAME, NONE, NONE]]),
                matrix(&[&[NONE, NONE, SAME], &[NONE, NONE, SAME]]),
                matrix(&[&[NONE, NONE, NONE], &[NONE, LESS, NONE]]),
            ],
        ),
        (
            (2, 0),
            [
                matrix(&[&[SAME], &[NONE], &[NONE]]),
                matrix(&[&[NONE], &[NONE], &[LESS]]),
                matrix(&[&[LESS], &[SAME], &[NONE]]),
            ],
        ),
        (
            (1, 0),
            [
                matrix(&[&[SAME], &[NONE]]),
                matrix(&[&[NONE], &[LESS]]),
                matrix(&[&[LESS], &[SAME]]),
            ],
        ),
        (
            (2, 2),
            [
                matrix(&[
                    &[NONE, SAME, NONE],
                    &[SAME, NONE, NONE],
                    &[NONE, NONE, LESS],
                ]),
                matrix(&[
                    &[NONE, LESS, NONE],
                    &[NONE, NONE, SAME],
                    &[SAME, NONE, NONE],
                ]),
                matrix(&[
                    &[SAME, NONE, NONE],
                    &[NONE, LESS, NONE],
                    &[NONE, NONE, NONE],
                ]),
            ],
        ),
    ];

    let (mut total, mut unfounded) = (0, 0);
    for group in 0..4_usize.pow(6) {
        let calls = ways
            .iter()
            .enumerate()
            .filter_map(|(place, ((caller, callee), ways))| {
                let way = group / 4_usize.pow(place as u32) % 4;

                Some(call(*caller, *callee, ways.get(way)?.clone()))
            })
            .collect::<Vec<_>>();
        let mut paths = calls.clone();
        let mut followed = 0;
        while followed < paths.len() {
            for next in &calls {
                if paths[followed].callee != next.caller {
                    continue;
                }
                let matrix = paths[followed].matrix.compose(&next.matrix);
                let path = call(
                    paths[followed].caller,
                    next.callee,
                    matrix.expect("they compose"),
                );
                if !paths.contains(&path) {
                    paths.push(path);
                }
            }
            followed += 1;
        }
        let repeats = paths.iter().any(|path| {
            path.caller == path.callee && path.matrix.is_idempotent() && !path.matrix.descends()
        });
        match repeats {
            true => unfounded += 1,
            false => total += 1,
        }

        assert_eq!(decide(calls.clone()).is_total(), !repeats, "{calls:?}");
    }
    assert!(
        total > 0 && unfounded > 0,
        "{total} end, {unfounded} do not"
    );
}

/// A member that calls two hundred others, each of which calls it back, closes to a call for each of them and not for each pair, wherever it stands among them.
#[test]
fn a_dispatcher_closes_to_a_call_for_each_member_it_calls() {
    for dispatcher in [0, 100, 200] {
        let calls = (0..=200)
            .filter(|member| *member != dispatcher)
            .flat_map(|member| {
                [
                    call(dispatcher, member, matrix(&[&[LESS]])),
                    call(member, dispatcher, matrix(&[&[SAME]])),
                ]
            })
            .collect::<Vec<_>>();

        let turned_at = turned_at(&calls);
        let closure =
            close_from(&calls, |member| turned_at.contains(&member)).expect("a small closure");
        assert_eq!(turned_at, [dispatcher].into());
        assert_eq!(closure.calls().len(), 201);
        assert_eq!(decide(calls), Totality::Total);
    }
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
