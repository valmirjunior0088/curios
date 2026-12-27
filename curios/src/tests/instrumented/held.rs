//! The levels a recursive group holds, under a recorder: two instances of one group apart in their levels are compared at the levels the group's unfolding holds, which a climb finds, once a judgment for a group naming no local and holding no metavariable.

use {
    crate::*,
    curios_analysis::GROUP_HELD,
    curios_module::RootSource,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::Entrypoint,
};

/// `Eq/cong` under a sum of what `Set/has` answers, with the sum's operands the other way round in the type it is stated at: conversion pairs the operands off by trying one against another, so it opens calls of `Set`'s recursive groups that differ, each at levels its own mention chose, again and again.
const LEMMA_CHAIN: &str = "use /std/{Bool, Eq, Hash, Io, Nat, Set}

let one(held: Bool) -> Nat => match held | true => 1 | false => 0 end;

let _counted(
    @K: Type,
    use Hash/Key(K),
    a: Set(K),
    b: Set(K),
    k: K,
) -> Eq()(
    one(Set/has(Set/intersection(a, b), k)) + one(Set/has(a, k)),
    one(Set/has(a, k)) + one(Set/has(a, k) && Set/has(b, k))
) =>
    Eq/cong((x: Bool) => one(x) + one(Set/has(a, k)), Set/has/of_intersection(a, b, k));

Io/pure(())
";

/// The most climbs the chain may take: twice what it climbs with each group's climb kept, and fewer than it climbs where no climb is kept, over which the chain takes minutes.
const BOUND: u64 = 20;

/// How many times a check of `source` climbs a group's held levels: its `group_held` spans, a climb's own and those of the groups met inside it.
fn climbs(source: &str) -> u64 {
    let entrypoint = source.parse::<Entrypoint>().expect("the chain parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let capture = Capture::default();
    let checked = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    assert!(
        checked.is_ok_and(|checked| checked.obligations.is_empty()),
        "the chain checks"
    );

    capture.timeline().named(GROUP_HELD).count() as u64
}

// A comparison of two instances of a group apart in their levels reads which levels the group's unfolding holds, and a climb finds them. A group that names no local and holds no metavariable is climbed off the definitions alone, so its driver keeps what one climb found for the rest of the judgment, and the chain's many comparisons of a few groups' instances climb each group once, beside the groups a first climb meets inside it.
#[test]
fn a_judgment_climbs_each_group_it_compares_once() {
    let climbed = climbs(LEMMA_CHAIN);
    assert!(
        climbed > 0,
        "the chain compared no instances apart in their levels"
    );
    assert!(
        climbed <= BOUND,
        "{climbed} climbs, where each group the chain compares is climbed once"
    );
}
