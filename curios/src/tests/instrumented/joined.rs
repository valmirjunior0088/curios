//! The proof of a bound of many conjuncts, under a recorder: how many applications the elaborator reads to write it.

use {
    crate::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::{Entrypoint, RootSource},
};

/// How many applications a check elaborates of a program that proves a bound of `conjuncts` conjuncts by one hypothesis.
fn elaborated(conjuncts: usize) -> usize {
    let entrypoint = fill!(
        r#"use /std/{Bool, Io, Nat, prove}
use /std/Bool/{Holds}

def all(n: Nat, b: Bool) -> Bool =>
    match n | 0 => true | k + 1 => b && all(k, b) end;

def _counted(b: Bool, held: Holds(b)) -> Holds(all(${conjuncts}, b)) => prove();

Io/pure(())
"#,
        conjuncts
    )
    .parse::<Entrypoint>()
    .expect("the bound parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let capture = Capture::default();
    let checked = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    assert!(checked.is_ok(), "the bound is proved");

    capture.timeline().named("apply::elaborate_apply").count()
}

/// The proof of each conjunct is read once, however many it is joined with: twice the conjuncts take fewer than three times the applications, where reading each proof again with every conjunct joined to it takes nearly four.
#[test]
fn a_joined_proof_is_read_once() {
    let (fewer, more) = (elaborated(60), elaborated(120));
    assert!(
        0 < fewer && more < fewer * 3,
        "{more} applications elaborated for 120 conjuncts and {fewer} for 60"
    );
}
