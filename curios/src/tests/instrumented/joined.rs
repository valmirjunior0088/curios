//! The proof of a bound of many conditions, or from a fact of many, under a recorder: how many applications the elaborator reads to write it.

use {
    crate::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::{Entrypoint, RootSource},
};

/// How many applications a check elaborates of a program that declares `counted`, which `prove()` proves.
fn elaborated(counted: &str) -> usize {
    let entrypoint = fill!(
        r#"use /std/{Bool, Io, Nat, prove}
use /std/Bool/{Holds}

def all(n: Nat, b: Bool) -> Bool =>
    match n | 0 => true | k + 1 => b && all(k, b) end;

def _counted${counted} => prove();

Io/pure(())
"#,
        counted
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
    let [fewer, more] = [60, 120].map(|count| {
        elaborated(&fill!(
            "(b: Bool, held: Holds(b)) -> Holds(all(${count}, b))",
            count
        ))
    });
    assert!(
        0 < fewer && more < fewer * 3,
        "{more} applications elaborated for 120 conjuncts and {fewer} for 60"
    );
}

/// What is left of a fact of many conditions is read once, however many steps take one of them off: twice the conditions take fewer than three times the applications, where reading what is left at each step takes well over three. The last condition of a chain that all hold, by a law and by the facts the search reads, and a bound each of a chain of alternatives gives.
#[test]
fn what_is_left_of_a_fact_is_read_once() {
    let chain = |count: usize, joined: &str, condition: fn(usize) -> String| {
        (0..count).map(condition).collect::<Vec<_>>().join(joined)
    };
    let opaque = |count: usize| {
        fill!(
            "(p: (Nat) -> Bool, held: Holds(${held})) -> Holds(p(${last}))",
            held = chain(count, " && ", |at| fill!("p(${at})", at)),
            last = count - 1
        )
    };
    let bounds = |count: usize| {
        fill!(
            "(x: Nat, y: Nat, held: Holds(${held} && y <= 3)) -> Holds(y <= 4)",
            held = chain(count, " && ", |at| fill!("x <= ${at}", at))
        )
    };
    let one_of = |count: usize| {
        fill!(
            "(x: Nat, held: Holds(${held})) -> Holds(x < ${count})",
            held = chain(count, " || ", |at| fill!("x == ${at}", at)),
            count
        )
    };

    for program in [&opaque as &dyn Fn(usize) -> String, &bounds, &one_of] {
        let [fewer, more] = [30, 60].map(|count| elaborated(&program(count)));
        assert!(
            0 < fewer && more < fewer * 3,
            "{more} applications elaborated for 60 conditions and {fewer} for 30: {}",
            program(3)
        );
    }
}
