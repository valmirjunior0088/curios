//! The look count under a recorder: what the checkers sample of it, declaration by declaration, is part of what a reading around their check reads.

use {
    crate::{test_support::*, *},
    curios_core::{TERM_LOOKS, looks},
    curios_module::RootSource,
    curios_pipeline::{EntryTail, Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Entrypoint,
};

// A reading of the look count takes nothing from another: the checkers' `term::looks` samples, read at every declaration's close while a recorder listens, are parts of the count a reading around the whole check reads, which never falls.
#[test]
fn a_check_s_samples_of_its_looks_are_part_of_a_reading_around_it() {
    let entrypoint = tower(Shape::Chain(Stands::Function), 12)
        .parse::<Entrypoint>()
        .expect("a tower parses");
    let examined = || {
        examine_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
        )
    };
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = examined();

    let capture = Capture::default();
    let before = looks();
    let checked =
        trace(capture.clone(), Recorded::Costs(TALLIES), examined).expect("the tower elaborates");
    let around = looks()
        .checked_sub(before)
        .expect("the look count never falls");
    assert!(
        checked.obligations.is_empty() && checked.verdicts.is_empty(),
        "both checkers accept the tower"
    );

    let timeline = capture.timeline();
    let sampled = [ELABORATOR, CERTIFIER].map(|checker| {
        timeline
            .instants
            .iter()
            .filter(|instant| instant.name == TERM_LOOKS && instant.target.starts_with(checker))
            .map(|instant| {
                instant
                    .field("value")
                    .and_then(|value| value.parse::<u64>().ok())
                    .expect("a sample carries its value")
            })
            .sum::<u64>()
    });
    assert!(
        sampled.iter().all(|looked| *looked > 0),
        "a checker sampled no looks: {sampled:?}"
    );
    let sampled = sampled.iter().sum::<u64>();
    assert!(
        around >= sampled,
        "a reading around the check read {around} looks where its samples read {sampled}"
    );
}
