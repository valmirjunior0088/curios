//! What the prelude's build costs: the work of `curios-prelude-build`, taken again as one phase, by the walk alone and with helpers.

use {
    crate::{Measure, phase, read, read_span},
    curios::TALLIES,
    curios_cert::VERDICTS_WITHIN,
    curios_common::test_support::*,
    curios_elab::{DEMAND_TAKEN, ELABORATE_AND_ZONK},
    curios_erase::ERASE_UNIT,
    curios_module::{DOCUMENT, INTO_CORE_UNIT},
    curios_prelude_build::compile,
    curios_unit::HELPER,
    std::fs,
};

/// The stages the prelude's build passes, each named as the measurement reads it and found by the span its owner opens over it, both roots in one: the lowering, elaboration, the certifier's walk, erasure and the documentation's records.
const STAGES: [(&str, &str); 5] = [
    ("lower", INTO_CORE_UNIT),
    ("elaborate", ELABORATE_AND_ZONK),
    ("certify", VERDICTS_WITHIN),
    ("erase", ERASE_UNIT),
    ("document", DOCUMENT),
];

/// What the prelude's build costs: [`compile`] does what the program `prelude` does where it makes the images, every root lowered, elaborated, erased and certified, as one phase under the recorder.
///
/// **A measurement is asked, and no build is.** A build script takes no argument, so nothing can ask one for a stream, and one that recorded for carrying its instrumentation would record every build; and a program of the build's own crate would have an edit to the recorder make the prelude's images again. The images it builds go to a directory of its own, removed when it is done: the ones the compiler embeds are the build script's.
///
/// # How to take it
///
/// `cargo xbench measure prelude_build_measurements` takes it: `build`, the whole of it, and `lower`, `elaborate`, `certify`, `erase` and `document`, each stage's span over both roots, each with its time, its calls, what it allocated and what its walks looked at.
///
/// `cargo xbench sit prelude_build_measurements --profile <PATH>` writes the trace of its sitting, each root's elaboration and its certification a span a declaration, for the questions no figure here answers, which `cargo xtask profile query` asks it.
///
/// # Its records
///
/// `cargo xbench report prelude_build_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn prelude_build_measurements() {
    let out = Temporary::new("xbench", "prelude");
    fs::create_dir_all(&out).expect("a directory for the images");
    let built = phase(TALLIES, || {
        compile(&out, 0);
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

/// The numbers of helpers the build is taken with: the walk alone, then every size of a compile's threads that is twice the last, up to the most one takes.
const HELPERS: [usize; 4] = [0, 1, 3, 7];

/// What the prelude's build costs by how many helpers it is given: [`compile`] with each of [`HELPERS`], one after another in one process.
///
/// It judges one figure: with helpers, the walk took some of what they finished. A walk that takes nothing builds the same images in the walk's own time, and nothing else here would say so.
///
/// # How to take it
///
/// `cargo xbench measure helped_build_measurements` takes it, each figure at the number of helpers it is of: `helped build`, the whole of it, with `helped elaborate` and `helped certify`, both roots' elaboration and both roots' certification; `helped build/peak`, the most the process held above where the build began; `helpers`, how long the helpers ran, summed over them, with what they allocated; and `taken`, how many declarations the walk took from them. A machine that gives the process fewer threads than a row asks for measures how they share it.
///
/// # Its records
///
/// `cargo xbench report helped_build_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn helped_build_measurements() {
    for helpers in HELPERS {
        let out = Temporary::new("xbench", "helped");
        fs::create_dir_all(&out).expect("a directory for the images");
        let built = phase(TALLIES, || {
            compile(&out, helpers);
        });
        let size = Some(helpers as u64);
        let span = |name: &str| {
            built
                .profile
                .summaries
                .iter()
                .find(|summary| summary.name == name && summary.group.is_none())
        };

        built.read("helped build", size);
        read_span(
            "helped elaborate",
            span(ELABORATE_AND_ZONK).expect("the prelude's build elaborates its roots"),
            size,
        );
        read_span(
            "helped certify",
            span(VERDICTS_WITHIN).expect("the prelude's build certifies its roots"),
            size,
        );
        read(
            "helped build/peak",
            Measure::Bytes,
            size,
            u64::try_from(built.profile.peak.expect("the taking counts its allocator"))
                .expect("a peak fits"),
        );
        if helpers > 0 {
            read_span(
                "helpers",
                span(HELPER).expect("the prelude's build starts the helpers it is given"),
                size,
            );
            let taken = built
                .profile
                .samples
                .iter()
                .find(|sample| sample.name == DEMAND_TAKEN)
                .expect("the walk took none of what its helpers finished");
            read("taken", Measure::Count, size, taken.count);
        }
    }
}
