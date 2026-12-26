//! What a judgment concludes of the work it judged.

use {super::*, curios_common::test_support::*};

/// Work an oracle left undecided waits as parked work does, so the judgment of it concludes `blocked`, under whatever located it, where any other refusal is the term refused at the type.
#[test]
fn a_judgment_of_work_an_oracle_left_undecided_concludes_blocked() {
    let context = Context::with_default_budget(SYNTAX);
    let verdict = |error: Error| context.verdict(0, &Err::<(), _>(error));

    assert_eq!(verdict(Error::Undecided), Outcome::Blocked);
    assert_eq!(
        verdict(Error::InDeclaration {
            names: Vec::new(),
            error: Box::new(Error::Undecided),
        }),
        Outcome::Blocked
    );
    assert_eq!(verdict(Error::Poisoned), Outcome::Mismatch);
}
