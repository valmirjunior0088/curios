use super::*;

/// What nothing is stated of.
const NOTHING: Stated = Stated {
    flat: &[],
    past: &[],
};

/// Looks at three sizes growing linearly in every stage, but those `at` names by their labels.
fn looks(at: &[(&str, [Option<u64>; 3])]) -> [[Option<u64>; 3]; 11] {
    for (label, _) in at {
        assert!(
            STAGES.iter().any(|stage| stage.label == *label),
            "`{label}` names no stage"
        );
    }

    STAGES.map(|stage| {
        at.iter()
            .find(|(label, _)| *label == stage.label)
            .map_or([Some(100), Some(200), Some(400)], |(_, sizes)| *sizes)
    })
}

#[test]
fn a_growth_linear_in_every_stage_passes() {
    assert_eq!(
        judged(Growth::Lets, &looks(&[]), &NOTHING),
        Vec::<Failure>::new()
    );
}

#[test]
fn a_counted_stage_no_compile_opened_a_span_of_fails() {
    assert_eq!(
        judged(
            Growth::Lets,
            &looks(&[("elaborate", [Some(100), None, Some(400)])]),
            &NOTHING
        ),
        [Failure::NotFound("elaborate")]
    );
}

#[test]
fn a_stage_no_count_reaches_is_not_judged() {
    let looks = looks(&[
        ("parse", [None; 3]),
        ("explicate", [Some(0); 3]),
        ("binaryen", [Some(1), Some(2), Some(9)]),
    ]);

    assert_eq!(
        judged(Growth::Lets, &looks, &NOTHING),
        Vec::<Failure>::new()
    );
}

#[test]
fn a_counted_stage_that_reads_no_growth_fails_unless_it_is_stated_flat() {
    let looks = looks(&[("certify", [Some(395); 3])]);
    let stated = Stated {
        flat: &[(Growth::Lets, "certify")],
        past: &[],
    };

    assert_eq!(
        judged(Growth::Lets, &looks, &NOTHING),
        [Failure::Flat("certify")]
    );
    assert_eq!(judged(Growth::Lets, &looks, &stated), Vec::<Failure>::new());
}

#[test]
fn a_stage_stated_flat_that_grows_fails() {
    let stated = Stated {
        flat: &[(Growth::Lets, "certify")],
        past: &[],
    };

    assert_eq!(
        judged(Growth::Lets, &looks(&[]), &stated),
        [Failure::Grows("certify", 2.0)]
    );
}

#[test]
fn a_stage_growing_past_the_held_slope_fails() {
    let looks = looks(&[("erase", [Some(100), Some(200), Some(600)])]);

    assert_eq!(
        judged(Growth::Lets, &looks, &NOTHING),
        [Failure::Past("erase", 4.0)]
    );
}

#[test]
fn a_stage_stated_past_the_held_slope_fails_once_it_grows_under_it() {
    let stated = Stated {
        flat: &[],
        past: &[(Growth::Lets, "erase", "its holder")],
    };

    assert_eq!(
        judged(
            Growth::Lets,
            &looks(&[("erase", [Some(100), Some(200), Some(600)])]),
            &stated
        ),
        Vec::<Failure>::new()
    );
    assert_eq!(
        judged(Growth::Lets, &looks(&[]), &stated),
        [Failure::NoLongerPast("erase", "its holder")]
    );
}
