//! What a chain of guards asks of each checker's scans, counted.

use {
    crate::{Measure, phase, read},
    curios::{TALLIES, test_support::*},
    curios_module::RootSource,
    curios_pipeline::{EntryTail, Judging, test_support::*},
    curios_surface::Entrypoint,
};

/// How many stuck forms each checker puts to the equations in force, and how many passes it makes over them, over a chain of 20, 40 and 80 guards: `<checker>/probes` and `<checker>/passes`, sized by the guards.
///
/// `cargo xbench measure scan_measurements` takes it. Every figure is a count the compiler decides, and repeats. A pass is counted and what it reads is not.
///
/// # Its records
///
/// `cargo xbench report scan_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn scan_measurements() {
    for guards in [20usize, 40, 80] {
        let entrypoint = guard_chain(guards)
            .parse::<Entrypoint>()
            .expect("a chain parses");
        let examined = phase(TALLIES, || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        });
        let Scanned {
            elaborator,
            certifier,
        } = scanned(|name| {
            examined
                .profile
                .summaries
                .iter()
                .filter(|summary| summary.name == name)
                .map(|summary| summary.calls)
                .sum()
        });
        let examined = examined.answer.expect("a chain elaborates");
        assert!(
            examined.obligations.is_empty() && examined.verdicts.is_empty(),
            "both checkers accept a chain"
        );

        let size = Some(guards as u64);
        for (checker, Scans { probes, passes }) in
            [("elaborator", elaborator), ("certifier", certifier)]
        {
            read(&format!("{checker}/probes"), Measure::Count, size, probes);
            read(&format!("{checker}/passes"), Measure::Count, size, passes);
        }
    }
}
