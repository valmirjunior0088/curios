//! The look count under a recorder: what the checkers sample of it, declaration by declaration, is part of what a reading around their check reads.

use {
    crate::{test_support::*, *},
    curios_core::{TERM_LOOKS, looks},
    curios_module::RootSource,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Entrypoint,
};

// A reading of the look count takes nothing from another: the checkers' `term::looks` samples, read at every declaration's close while a recorder listens, are parts of the count a reading around the whole check reads, which never falls.
#[test]
fn a_check_s_samples_of_its_looks_are_part_of_a_reading_around_it() {
    let entrypoint = tower(Shape::Chain(Stands::Function), 12)
        .parse::<Entrypoint>()
        .expect("a tower parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let capture = Capture::default();
    let before = looks();
    let checked = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    let around = looks()
        .checked_sub(before)
        .expect("the look count never falls");
    assert!(checked.is_ok(), "the tower checks");

    let sampled = capture.timeline().observed(TERM_LOOKS).sum::<u64>();
    assert!(sampled > 0, "the checkers sampled no looks");
    assert!(
        around >= sampled,
        "a reading around the check read {around} looks where its samples read {sampled}"
    );
}
