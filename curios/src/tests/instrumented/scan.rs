//! A stuck form's scan under a recorder: how often each checker passes over the equations in force.

use {
    crate::{test_support::*, *},
    curios_common::test_support::*,
    curios_module::RootSource,
    curios_pipeline::{EntryTail, Judging, test_support::*},
    curios_profile::{Destination, Perfetto, Recorded, fold_at, trace},
    curios_surface::Entrypoint,
};

/// A stuck form's scan passes over the equations in force at most once, in both checkers: over a chain of forty guards, each checker makes no more passes than it has forms to put to them. A pass a settlement makes a square of the guards, and each reads them all, a cube. What a pass reads is no part of this count.
///
/// Mutation-checked: with a pass made again after each settlement, in either checker, that checker makes more passes than it has forms.
#[test]
fn a_scan_passes_over_the_equations_once() {
    let entrypoint = guard_chain(40)
        .parse::<Entrypoint>()
        .expect("a chain parses");
    let root = Temporary::new("instrumented", "scan");
    let stream = root.join("stream.pftrace");
    let examined = trace(
        Perfetto::new(Destination::File(stream.clone())).expect("the stream opens"),
        Recorded::Costs(TALLIES),
        || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        },
    )
    .expect("the chain elaborates");
    assert!(
        examined.obligations.is_empty() && examined.verdicts.is_empty(),
        "both checkers accept the chain"
    );

    let profile = fold_at(&stream).expect("the stream folds");
    let Scanned {
        elaborator,
        certifier,
    } = scanned(|name| {
        profile
            .summaries
            .iter()
            .filter(|summary| summary.name == name)
            .map(|summary| summary.calls)
            .sum()
    });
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
