//! The rule every probe keeps, read off a reduction's result, and what the reader of a spent budget is told.

use {crate::*, curios_common::Said};

fn exhausted() -> ReduceError {
    ReduceError::exhausted(3, Cost::term(8))
}

fn refused() -> ReduceError {
    ReduceError::Universe(UniverseError::OffsetOverflow)
}

#[test]
fn a_probe_keeps_the_value_a_reduction_found() {
    assert_eq!(Ok::<_, ReduceError>(7).probed(), Ok(Some(7)));
}

#[test]
fn a_probe_reads_a_term_with_no_value_as_nothing_to_offer() {
    assert_eq!(Err::<u8, _>(refused()).probed(), Ok(None));
}

#[test]
fn a_probe_propagates_the_budget_it_ran_out_of() {
    assert_eq!(Err::<u8, _>(exhausted()).probed(), Err(exhausted()));
}

#[test]
fn a_probe_reporting_in_reductions_terms_hands_on_the_refusal_alone() {
    assert_eq!(Err::<u8, _>(exhausted()).probed_refusal(), Err(exhausted()));
    assert_eq!(Err::<u8, _>(refused()).probed_refusal(), Ok(None));
}

/// A spent budget states what it was and the flag that allows more. The charge it refused is named where it is past the whole budget, since it alone was too much; one no budget affords is told without the flag, which would not help.
#[test]
fn a_spent_budget_states_what_it_was_and_what_allows_more() {
    let told = |refusal: ReduceError| {
        let mut said = Said::line("budget spent");
        refusal.say_spent(&mut said);

        said.to_string()
    };

    assert_eq!(
        told(ReduceError::exhausted(30, Cost::STEP)),
        "budget spent\n  this takes more reduction work than a declaration may spend\n  the budget is 30 units\n  `--budget` allows more"
    );
    assert_eq!(
        told(ReduceError::exhausted(30, Cost::big_number(6_400))),
        "budget spent\n  this takes more reduction work than a declaration may spend\n  the budget is 30 units\n  one step alone asks 104 units, for big-number limbs\n  `--budget` allows more"
    );
    assert_eq!(
        told(ReduceError::exhausted(
            30,
            Cost::STEP.saturating_mul(u64::MAX)
        )),
        "budget spent\n  this takes more reduction work than a declaration may spend\n  the budget is 30 units\n  one step alone asks more units than any budget holds: reduction steps"
    );
    assert_eq!(told(refused()), "budget spent");
}
