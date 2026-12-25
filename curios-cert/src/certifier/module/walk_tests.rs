//! A declaration's walk: the identities a restored budget opens binders at.

use {super::test_support::*, crate::test_support::*, curios_core::Free};

/// A declaration's binders are opened at identities of its own: the counter the certifier mints them from starts over where the budget is restored, so how many binders the walk opened before a declaration decides nothing of it. The carriers' algebra ranks an atom by a hash that takes a local's identity in, and under a counter that ran on the certifier answered one term two ways by what it had judged before. A binder still open keeps its identity, and the counter starts over past it.
#[test]
fn a_restored_budget_starts_the_identities_over() {
    let mut certifier = certifier();
    certifier.restore_budget();
    let first = certifier.fresh(None);

    // What an earlier declaration opened.
    certifier.fresh(None);
    certifier.fresh(None);
    certifier.restore_budget();
    assert_eq!(certifier.fresh(None), first);

    let held = Free::local(first.index() + 7, Some("held"));
    certifier.assume(&held, &term("#NatType"));
    certifier.restore_budget();
    assert!(certifier.fresh(None).index() > held.index());
}
