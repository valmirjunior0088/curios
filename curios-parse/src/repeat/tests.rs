//! The recovering repetition: a broken item resumes where its anchor answers, and the loop ends where nothing is left to resume at.

use {crate::*, curios_common::Source};

/// An item failing committed at the end of the input is kept broken once, and the loop ends there: nothing is left to resume at, and the item would break there again.
#[test]
fn a_broken_item_at_the_end_of_the_input_ends_the_loop() {
    let source = Source::inline("");

    let ran = run_parser(&source, |state| {
        recover(|| commit(fail::<()>("an item")), |_, _| None).parse(state)
    })
    .unwrap();

    assert!(
        matches!(ran.value.as_slice(), [Recovered::Broken { .. }]),
        "{:?}",
        ran.value
    );
}
