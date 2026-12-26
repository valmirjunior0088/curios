//! What the reader of a certifier's refusal is told: the budget where it ran out, and whose the fault is where the elaborator accepted what was refused.

use {
    crate::program_refusal,
    curios_cert::{Error, Refusal},
    curios_common::DEFECT_LINE,
    curios_core::{Cost, Definitions, ReduceError},
    curios_module::SYNTAX,
};

/// The report of a refusal for `error` of the term a program closes with, which the elaborator accepted where it is `elaborated`.
fn reported(error: Error, elaborated: bool) -> String {
    let refusal = Refusal { name: None, error };

    program_refusal(
        &refusal,
        &Definitions::default(),
        &[],
        &[],
        &SYNTAX,
        elaborated,
    )
    .to_string()
}

/// The certifier's budget running out is told as any stage's is, under the declaration it was certifying, and not as a refusal of what the program says.
#[test]
fn a_budget_the_certifier_spends_is_told_as_a_spent_budget() {
    let report = reported(Error::Reduce(ReduceError::exhausted(30, Cost::STEP)), true);

    assert!(
        report.starts_with(
            "budget spent\n│  certifying: the entrypoint\n│  this takes more than the 30 units of reduction work a declaration may spend\n│  `--budget` allows more\n│  each declaration is certified on a budget of its own\n"
        ),
        "{report}"
    );
}

/// What the elaborator accepted and the certifier refuses is a defect of one of the two, and its report says where to report it. A text of Curios/Core, which no elaborator read, is its author's to mend.
#[test]
fn a_refusal_of_the_certifier_alone_says_where_to_report_it() {
    let accepted = reported(Error::UntypedEntry, true);
    assert!(
        accepted.starts_with(&format!(
            "certifier refusal\n│  refused: the entrypoint\n│  the entrypoint states no type to judge it at\n│  every declaration is checked twice, and the two checks disagree on this one\n│  {DEFECT_LINE}\n"
        )),
        "{accepted}"
    );

    let written = reported(Error::UntypedEntry, false);
    assert!(
        written.starts_with("certifier refusal\n") && !written.contains(DEFECT_LINE),
        "{written}"
    );
}
