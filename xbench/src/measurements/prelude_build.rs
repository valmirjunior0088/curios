//! What the prelude's build costs: the work of `curios-prelude`'s build script, taken again as one phase.

use {
    crate::{phase, read_span},
    curios::TALLIES,
    curios_cert::RECHECK_DEFINITIONS,
    curios_common::test_support::*,
    curios_elab::ELABORATE_AND_ZONK_WITH_PRELUDE,
    curios_erase::ERASE_UNIT,
    curios_module::{DOCUMENT, INTO_CORE_UNIT},
    curios_prelude_build::compile,
    std::fs,
};

/// The stages the prelude's build passes, each named as the measurement reads it and found by the span its owner opens over it, both roots in one: the lowering, elaboration, the certifier's walk, erasure and the documentation's records.
const STAGES: [(&str, &str); 5] = [
    ("lower", INTO_CORE_UNIT),
    ("elaborate", ELABORATE_AND_ZONK_WITH_PRELUDE),
    ("certify", RECHECK_DEFINITIONS),
    ("erase", ERASE_UNIT),
    ("document", DOCUMENT),
];

/// What the prelude's build costs: [`compile`] does what `curios-prelude`'s build script does, every root lowered, elaborated, erased and certified, as one phase under the recorder.
///
/// **A measurement is asked, and no build is.** A build script takes no argument, so nothing can ask one for a stream, and one that recorded for carrying its instrumentation would record every build; and a program of the build's own crate would put the recorder in the prelude's image key. The images it builds go to a directory of its own, removed when it is done: the ones the compiler embeds are the build script's.
///
/// # How to take it
///
/// `cargo xbench measure prelude_build_measurements` takes it: `build`, the whole of it, and `lower`, `elaborate`, `certify`, `erase` and `document`, each stage's span over both roots, each with its time, its calls, what it allocated and what its walks looked at.
///
/// `cargo xbench profile prelude_build_measurements <STREAM>` files the stream of its phase, each root's elaboration and its certification a span a declaration, for the questions no figure here answers: `curios profile` summarizes it, and `cargo xtask profile query` asks it one.
///
/// # Its records
///
/// `cargo xbench report prelude_build_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn prelude_build_measurements() {
    let out = Temporary::new("xbench", "prelude");
    fs::create_dir_all(&out).expect("a directory for the images");
    let built = phase(TALLIES, || {
        compile(&out);
    });

    built.read("build", None);
    for (stage, span) in STAGES {
        let summary = built
            .profile
            .summaries
            .iter()
            .find(|summary| summary.name == span && summary.group.is_none())
            .unwrap_or_else(|| panic!("the prelude's build opens no `{span}` span"));
        read_span(stage, summary, None);
    }
}
