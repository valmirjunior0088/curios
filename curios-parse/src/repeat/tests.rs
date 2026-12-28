//! The recovering repetitions: where they resume among the places they are handed, and where they end.

use {crate::*, curios_common::Source, std::iter};

/// An item failing committed at the end of the input is kept broken once, and the loop ends there: nothing is left to resume at, and the item would break there again.
#[test]
fn a_broken_item_at_the_end_of_the_input_ends_the_loop() {
    let source = Source::inline("");

    let ran = run_parser(&source, |state| {
        recover(|| commit(fail::<()>("an item")), |_| iter::empty()).parse(state)
    })
    .unwrap();

    assert!(
        matches!(ran.value.as_slice(), [Recovered::Broken { .. }]),
        "{:?}",
        ran.value
    );
}

/// The broken item reads over both places before it fails at the `.`: the first holds no item and is passed over, the second holds one and is resumed at.
#[test]
fn a_place_short_of_the_failure_is_resumed_at_only_where_an_item_reads() {
    let source = Source::inline("< y ok.");

    let ran = run_parser(&source, |state| {
        recover(
            || {
                take_exact("ok").or(take_exact("<").and_keep(commit(
                    take_while(|char| char != '.').and_keep(take_exact(";")),
                )))
            },
            |_| [2, 4].into_iter(),
        )
        .parse(state)
    })
    .unwrap();

    let [Recovered::Broken { span, .. }, Recovered::Item { .. }] = ran.value.as_slice() else {
        panic!("a broken item and one read, got {:?}", ran.value);
    };
    assert_eq!((span.start, span.end), (0, 4));
}

/// Text that is neither an item nor the end is kept broken though nothing committed to it, and the items past it are read: the first `?` fails where the end does, and is told of the end.
#[test]
fn a_list_that_runs_to_its_end_keeps_text_that_is_no_item() {
    let source = Source::inline("ok?ok?");

    let ran = run_parser(&source, |state| {
        recover_until(
            || take_exact("ok"),
            take_eof,
            |broke| (broke.began == 2).then_some(3).into_iter(),
        )
        .parse(state)
    })
    .unwrap();

    let [
        Recovered::Item { .. },
        Recovered::Broken { error, .. },
        Recovered::Item { .. },
        Recovered::Broken { span, .. },
    ] = ran.value.as_slice()
    else {
        panic!("each `ok` read and each `?` broken, got {:?}", ran.value);
    };
    assert!(
        error.format().contains("the end of the file"),
        "{}",
        error.format()
    );
    assert_eq!((span.start, span.end), (5, 6));
}
