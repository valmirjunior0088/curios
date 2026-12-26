//! What the reader of a certifier's refusal is told.

use {
    crate::program_refusal,
    curios_cert::{Error, Refusal},
    curios_core::{Cost, Definitions, ReduceError},
    curios_module::SYNTAX,
};

/// The report of a refusal for `error` of the term a program closes with.
fn reported(error: Error) -> String {
    let refusal = Refusal { name: None, error };

    program_refusal(&refusal, &Definitions::default(), &[], &[], &SYNTAX).to_string()
}

/// The certifier's budget running out is told as any stage's is, under the declaration it was certifying, and not as a refusal of what the program says.
#[test]
fn a_budget_the_certifier_spends_is_told_as_a_spent_budget() {
    let report = reported(Error::Reduce(ReduceError::exhausted(30, Cost::STEP)));

    assert!(
        report.starts_with(
            "budget spent\n│  certifying: the entrypoint\n│  this takes more than the 30 units of reduction work a declaration may spend\n│  `--budget` allows more\n│  each declaration is certified on a budget of its own\n"
        ),
        "{report}"
    );
}
