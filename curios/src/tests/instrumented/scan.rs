//! A stuck form's scan under a recorder: how often each checker passes over the equations in force.

use {
    crate::{test_support::*, *},
    curios_module::RootSource,
    curios_pipeline::{EntryTail, Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Entrypoint,
};

/// A stuck form's scan passes over the equations in force at most once, in both checkers: over a chain of forty guards, each checker makes no more passes than it has forms to put to them. A pass a settlement makes a square of the guards, and each reads them all, a cube. What a pass reads is no part of this count.
#[test]
fn a_scan_passes_over_the_equations_once() {
    let entrypoint = guard_chain(40)
        .parse::<Entrypoint>()
        .expect("a chain parses");
    let capture = Capture::default();
    let examined = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        examine_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
        )
    })
    .expect("the chain elaborates");
    assert!(
        examined.obligations.is_empty() && examined.verdicts.is_empty(),
        "both checkers accept the chain"
    );

    let timeline = capture.timeline();
    let Scanned {
        elaborator,
        certifier,
    } = scanned(|name| timeline.named(name).count() as u64);
    for (checker, Scans { probes, passes }) in
        [("the elaborator", elaborator), ("the certifier", certifier)]
    {
        assert!(passes > 0, "{checker} made no pass, so nothing is held");
        assert!(
            passes <= probes,
            "{checker} made {passes} passes for {probes} stuck forms"
        );
    }
}

/// A question asks no equation of the guard it asks about, and a form is asked of the equation a height adds once however often it was put: a rule asked of sixteen fields makes fewer than five times the scans it makes of eight, in each checker, where doing both again in every question makes between six and seven.
#[test]
fn a_question_reads_the_guard_it_asks_about_as_it_was_settled() {
    let passes = |fields: usize| {
        let entrypoint = fields_checked_in_turn(fields)
            .parse::<Entrypoint>()
            .expect("a row of fields parses");
        let capture = Capture::default();
        let examined = trace(capture.clone(), Recorded::Costs(TALLIES), || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        })
        .expect("the row elaborates");
        assert!(
            examined.obligations.is_empty() && examined.verdicts.is_empty(),
            "both checkers accept the row"
        );
        let timeline = capture.timeline();
        let Scanned {
            elaborator,
            certifier,
        } = scanned(|name| timeline.named(name).count() as u64);

        [elaborator.passes, certifier.passes]
    };
    let (fewer, more) = (passes(8), passes(16));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            0 < fewer && more < fewer * 5,
            "{checker} made {more} passes for sixteen fields and {fewer} for eight"
        );
    }
}
