//! What the reader of a certifier's refusal is told: the budget where it ran out, and whose the fault is where the elaborator accepted what was refused.

use {
    crate::{Made, program_refusal},
    curios_cert::{Error, Refusal},
    curios_common::DEFECT_LINE,
    curios_core::{Build, Cost, Declarations, ReduceError, Term},
    curios_surface::SYNTAX,
};

/// The report of a refusal for `error` of the term a program closes with, whose terms are `made`.
fn reported(error: Error, made: Made) -> String {
    let refusal = Refusal { name: None, error };

    program_refusal(&refusal, &Declarations::default(), &[], &[], &SYNTAX, made).to_string()
}

/// The certifier's budget running out is told as any stage's is, under the declaration it was certifying, and not as a refusal of what the program says.
#[test]
fn a_budget_the_certifier_spends_is_told_as_a_spent_budget() {
    let report = reported(
        Error::Reduce(ReduceError::exhausted(30, Cost::STEP)),
        Made::Elaborated,
    );

    assert!(
        report.starts_with(
            "budget spent\n│  certifying: the entrypoint\n│  this takes more reduction work than a declaration may spend\n│  the budget is 30 units\n│  `--budget` allows more\n│  each declaration is certified on a budget of its own\n"
        ),
        "{report}"
    );
}

/// What the elaborator accepted and the certifier refuses is a defect of one of the two, and its report says where to report it. A text of Curios/Core, which no elaborator read, is its author's to mend.
#[test]
fn a_refusal_of_the_certifier_alone_says_where_to_report_it() {
    let accepted = reported(Error::UntypedEntry, Made::Elaborated);
    assert!(
        accepted.starts_with(&format!(
            "certifier refusal\n│  refused: the entrypoint\n│  the entrypoint states no type to judge it at\n│  every declaration is checked twice\n│  the two checks disagree on this one\n│  {DEFECT_LINE}\n"
        )),
        "{accepted}"
    );

    let written = reported(Error::UntypedEntry, Made::Written);
    assert!(
        written.starts_with("certifier refusal\n") && !written.contains(DEFECT_LINE),
        "{written}"
    );
}

/// A proof taken at another proposition than the one its size is of is no defect: the elaborator's walk does not compare the two, so what it accepted is the program's to mend, and the report says how.
#[test]
fn a_proof_whose_size_moved_is_the_programs_to_mend() {
    let report = reported(
        Error::SizeMoved {
            proof: Box::new(Term::type_ground()),
            kept: Box::new(Term::prop()),
            taken: Box::new(Term::type_ground()),
        },
        Made::Elaborated,
    );
    assert!(
        report.starts_with(
            "certifier refusal\n│  refused: the entrypoint\n│  `Type` has a size as a proof of `Prop`\n│  here it is taken as a proof of `Type`\n│  so nothing shows that this recursion ends\n│  match `Type`, and hand it on, as a proof of `Prop`\n"
        ) && !report.contains(DEFECT_LINE),
        "{report}"
    );
}
