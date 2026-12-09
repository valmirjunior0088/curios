//! The levels a recursive group holds, under a recorder: two instances of one group apart in their levels are compared at the levels the group's unfolding holds, which a climb finds, once a judgment for a group naming no local and holding no metavariable.

use {
    crate::*,
    curios_analysis::GROUP_HELD,
    curios_common::test_support::*,
    curios_module::RootSource,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Destination, Perfetto, Recorded, fold_at, trace},
    curios_surface::Entrypoint,
};

/// A chain of `Eq/trans` and `Eq/cong` over what `Set/has` answers, as `/std/Set/tests` writes `_an_intersection_and_a_difference_share_no_element`: each lemma is instantiated at levels of its own, so conversion meets calls of `Set`'s recursive groups at instances apart in their levels alone, again and again.
const LEMMA_CHAIN: &str = "use /std/{Bool, Eq, Hash, Io, Set}

let _disjoint(
    @K: Type,
    use Hash/Key(K),
    a: Set(K),
    b: Set(K),
    k: K,
) -> Eq()(Set/has(Set/intersection(a, b), k) && Set/has(Set/difference(a, b), k), false) =>
    let apart(x: Bool, y: Bool) -> Eq()(x && y && (x && Bool/not(y)), false) =>
        match x
        | true | false => match y | true | false => Eq/refl() end
        end;
    Eq/trans(
        Eq/cong(
            (x: Bool) => x && Set/has(Set/difference(a, b), k),
            Set/has/of_intersection(a, b, k)),
        Eq/trans(
            Eq/cong(
                (y: Bool) => Set/has(a, k) && Set/has(b, k) && y,
                Set/has/of_difference(a, b, k)),
            apart(Set/has(a, k), Set/has(b, k))));

Io/pure(())
";

/// The most climbs the chain may take: twice what it climbs with each group's climb kept, and far below what it climbs where each comparison climbs again.
const BOUND: u64 = 32;

/// How many times a check of `source` climbs a group's held levels: its `group_held` spans, a climb's own and those of the groups met inside it.
fn climbs(source: &str) -> u64 {
    let entrypoint = source.parse::<Entrypoint>().expect("the chain parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let root = Temporary::new("instrumented", "held");
    let stream = root.join("stream.pftrace");
    let checked = trace(
        Perfetto::new(Destination::File(stream.clone())).expect("the stream opens"),
        Recorded::Costs(TALLIES),
        || typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none()),
    );
    assert!(checked.is_ok(), "the chain checks");

    fold_at(&stream)
        .expect("the stream folds")
        .summaries
        .iter()
        .filter(|summary| summary.name == GROUP_HELD)
        .map(|summary| summary.calls)
        .sum()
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
