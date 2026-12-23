//! What deciding the class of a written site spends of the lint's allowance, counted.

use {
    crate::{Measure, phase, read},
    curios::{TALLIES, test_support::*},
    curios_common::{Source, SourceName},
    curios_elab::{LINT_ALLOWANCE, SITES_CLASSIFY, SITES_COLUMN},
    curios_module::{Overlay, ScopedUnit},
    curios_pipeline::Judging,
    curios_prelude_build::std_source,
    curios_surface::WrittenIn,
    curios_wonder::{Origin, Subject, diagnostics},
    std::fs::read_to_string,
};

/// **Every site the four corpora hold is classified inside [`LINT_ALLOWANCE`]**: the programs under `programs/`, the examples of `documentation/language.md`, and `/std`, its library and its test modules — compiled whole, since a fold handed no cabinet declines the archived unit as a baseline — each asked about as `curios check` asks, all of them one phase whose fold is read. A classification that ran out would answer no class and leave its site unreported, so the allowance is the least power of ten above the largest figure its records hold.
///
/// `cargo xbench measure classification_allowance_measurements` takes it: `<sample>/sites` how many sites a sample observed, and `<sample>/most` the most units one spent. Counted, in units of the elaborator's budget: `classify` is what reducing a site's type to its class spent, `column` what inferring the type of a column a match pattern's `_` stands at spent, the dearer of the two, since a column's type is inferred as the matrix reads it where a site's class reads a type the elaborator already holds.
///
/// # Its records
///
/// `cargo xbench report classification_allowance_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn classification_allowance_measurements() {
    let reference = read_to_string(workspace().join("documentation/language.md"))
        .expect("the reference is readable");
    let mut subjects = programs(&workspace().join("programs"))
        .into_iter()
        .map(|path| Subject::Entry {
            units: Vec::new(),
            origin: Origin::File(path),
            declares: None,
            package: None,
        })
        .collect::<Vec<_>>();
    subjects.extend(
        fenced(&reference, "crs")
            .into_iter()
            .map(|(_, text)| Subject::Entry {
                units: Vec::new(),
                origin: Origin::Text {
                    source: Source::named(SourceName::stdin(), text),
                    written: WrittenIn::Program,
                },
                declares: None,
                package: None,
            }),
    );
    subjects.push(Subject::Unit {
        scoped: ScopedUnit {
            scope: Vec::new(),
            unit: std_source().tested(),
        },
    });

    let report = phase(TALLIES, || {
        for subject in subjects {
            diagnostics(
                &Judging::default(),
                subject,
                &Overlay::default(),
                None,
                &mut |_| {},
            );
        }
    })
    .profile;

    for name in [SITES_CLASSIFY, SITES_COLUMN] {
        let (count, max) = report
            .samples
            .iter()
            .filter(|sample| sample.name == name)
            .fold((0, 0), |(count, max), sample| {
                (count + sample.count, max.max(sample.max))
            });
        read(&format!("{name}/sites"), Measure::Count, None, count);
        read(&format!("{name}/most"), Measure::Count, None, max);
        assert!(
            max < LINT_ALLOWANCE,
            "{name} spent {max} of the allowance {LINT_ALLOWANCE}"
        );
    }
}
