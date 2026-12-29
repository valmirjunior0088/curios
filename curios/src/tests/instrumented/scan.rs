//! A stuck form's scan under a recorder: how often each checker passes over the equations in force.

use {
    crate::{test_support::*, *},
    curios_common::fill,
    curios_pipeline::{EntryTail, Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::{Entrypoint, RootSource},
};

/// A stuck form's scan passes over the equations in force at most once, in both checkers: over a chain of forty guards, each checker makes no more passes than it has forms to put to them. A pass a settlement makes a square of the guards, and each reads them all, a cube. What a pass reads is no part of this count.
#[test]
fn a_scan_passes_over_the_equations_once() {
    let entrypoint = guard_chain(40)
        .parse::<Entrypoint>()
        .expect("a chain parses");
    let capture = Capture::default();
    let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        examine_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
        )
    })
    .expect("the chain elaborates");
    assert!(refuted.is_empty(), "both checkers accept the chain");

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

/// A guard's reduced spelling is kept past the lines written after it, though its key names a level still open: over a chain of sixteen guards on `n / d`, each of which resolves the operator and pins its levels, the elaborator settles fewer than three times the spellings it settles over eight, where forgetting every one at each pin settles between three and four times as many.
#[test]
fn a_spelling_outlives_the_levels_pinned_after_it() {
    let settled = |guards: usize| {
        let arms = (0..guards)
            .map(|k| fill!("    match n / d != ${k} | false => 0 | true =>\n", k))
            .collect::<String>();
        let ends = " end".repeat(guards);
        let entrypoint = fill!(
            r#"use /std/{Bool, Io, Nat}
use /std/Bool/{Holds}

def _chain(n: Nat, d: Nat, @_: Holds(d != 0)) -> Nat =>
${arms}    1${ends};

Io/pure(())
"#,
            arms,
            ends
        )
        .parse::<Entrypoint>()
        .expect("a chain parses");
        let capture = Capture::default();
        let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        })
        .expect("the chain elaborates");
        assert!(refuted.is_empty(), "both checkers accept the chain");

        capture.timeline().named("reduce::settle").count()
    };
    let (fewer, more) = (settled(8), settled(16));
    assert!(
        0 < fewer && more < fewer * 3,
        "the elaborator settled {more} spellings over sixteen guards and {fewer} over eight"
    );
}

/// A question asks no equation of the guard it asks about, and a form is asked of the equation a height adds once however often it was put: a rule asked of sixteen fields makes fewer than five times the scans it makes of eight, in each checker, where doing both again in every question makes between six and seven.
#[test]
fn a_question_reads_the_guard_it_asks_about_as_it_was_settled() {
    let passes = |fields: usize| {
        let entrypoint = fields_checked_in_turn(fields)
            .parse::<Entrypoint>()
            .expect("a row of fields parses");
        let capture = Capture::default();
        let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        })
        .expect("the row elaborates");
        assert!(refuted.is_empty(), "both checkers accept the row");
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
