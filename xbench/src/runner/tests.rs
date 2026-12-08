use {
    super::*,
    crate::{Measure, PHASE, phase},
    curios_common::test_support::*,
    curios_profile::fold_at,
};

/// A reading of one figure.
fn reading(name: &str, size: Option<u64>, value: u64) -> Line {
    Line {
        name: name.to_string(),
        measure: Measure::Count,
        size,
        value,
    }
}

/// A sitting whose groups read no figure has nothing to file: it refuses rather than filing a record with no figures.
#[test]
fn a_sitting_that_read_no_figure_files_nothing() {
    assert_eq!(
        grouped(vec![Vec::new(), Vec::new()]).err().as_deref(),
        Some("the measurement read no figure")
    );
}

/// Each invocation is a group of every figure it read, the figures in the order the first invocation read them.
#[test]
fn an_invocation_is_a_group_of_every_figure() {
    let figures = grouped(vec![
        vec![reading("looks", None, 7), reading("units", None, 3)],
        vec![reading("looks", None, 8), reading("units", None, 3)],
    ])
    .unwrap_or_else(|why| panic!("{why}"));

    let read = figures
        .iter()
        .map(|figure| (figure.name.as_str(), figure.readings.clone()))
        .collect::<Vec<_>>();
    assert_eq!(
        read,
        [
            ("looks", vec![vec![7], vec![8]]),
            ("units", vec![vec![3], vec![3]])
        ]
    );
}

/// A figure one invocation read and another did not leaves a group empty, which no span is read over: the sitting refuses rather than filing it.
#[test]
fn a_figure_missing_from_an_invocation_refuses_the_sitting() {
    let refused = grouped(vec![
        vec![reading("looks", None, 7), reading("units", None, 3)],
        vec![reading("looks", None, 8)],
    ]);

    assert!(refused.is_err_and(|why| why.contains("units")));
}

/// A figure read at two sizes is two figures under one name, which no comparison could tell apart.
#[test]
fn a_figure_read_at_two_sizes_refuses_the_sitting() {
    let refused = grouped(vec![
        vec![reading("looks", Some(12), 7)],
        vec![reading("looks", Some(16), 9)],
    ]);

    assert!(refused.is_err_and(|why| why.contains("looks")));
}

/// A measurement of no figure, stated so.
fn stated(spread: Spread) -> Measurement {
    Measurement {
        name: "probe",
        spread,
        take: || {},
    }
}

/// A figure counted in `measure`, read once.
fn counted_in(measure: Measure) -> Figure {
    Figure {
        name: "a figure".to_string(),
        measure,
        size: None,
        readings: vec![vec![1]],
    }
}

/// A measurement stated to repeat may read nothing that moves from run to run, since its two groups are too few to compare a time by.
#[test]
fn a_time_read_by_a_measurement_stated_to_repeat_refuses_the_sitting() {
    assert_eq!(
        spread_held(&stated(Spread::Repeats), &[counted_in(Measure::Count), counted_in(Measure::Microseconds)]),
        Err("probe is stated to repeat, and reads a figure in microseconds, which moves from run to run".to_string())
    );
}

/// A measurement stated to move reads something that does, or its five groups were spent on readings that repeat.
#[test]
fn a_measurement_stated_to_move_that_reads_none_that_moves_refuses_the_sitting() {
    assert_eq!(
        spread_held(&stated(Spread::Moves), &[counted_in(Measure::Bytes)]),
        Err("probe is stated to move, and every figure it reads repeats".to_string())
    );
}

/// A count named `looks`, read as `groups` hold it.
fn looks(groups: &[&[u64]]) -> Figure {
    Figure {
        name: "looks".to_string(),
        measure: Measure::Count,
        size: None,
        readings: groups.iter().map(|group| group.to_vec()).collect(),
    }
}

/// A figure read again inside a group is several things printed under one name, which a report reads as one: a measurement stated to repeat names each thing it reads once.
#[test]
fn a_figure_a_measurement_stated_to_repeat_reads_twice_in_a_group_refuses_the_sitting() {
    assert_eq!(
        spread_held(&stated(Spread::Repeats), &[looks(&[&[1, 1], &[1, 1]])]),
        Err(
            "probe is stated to repeat, and reads looks 2 times in one group, where a figure that repeats is read once"
                .to_string()
        )
    );
}

/// Two groups are what shows a figure repeating, so one that reads otherwise in the second is refused rather than filed with a span of two.
#[test]
fn a_figure_a_measurement_stated_to_repeat_reads_otherwise_in_another_group_refuses_the_sitting() {
    assert_eq!(
        spread_held(&stated(Spread::Repeats), &[looks(&[&[7], &[9]])]),
        Err(
            "probe is stated to repeat, and reads looks as 7 in one group and as 9 in another"
                .to_string()
        )
    );
}

/// Figures that agree with the statement leave the sitting to be filed, either way: a count read alike in each group by a measurement stated to repeat, and beside a time, by one stated to move, a count read however its groups came out.
#[test]
fn figures_a_spread_describes_are_filed() {
    assert_eq!(
        spread_held(&stated(Spread::Repeats), &[looks(&[&[7], &[7]])]),
        Ok(())
    );
    assert_eq!(
        spread_held(
            &stated(Spread::Moves),
            &[
                looks(&[&[7, 8], &[9, 9]]),
                counted_in(Measure::Microseconds)
            ]
        ),
        Ok(())
    );
}

/// A measurement named `phases`, taken by `take`.
fn of_phases(take: fn()) -> Measurement {
    Measurement {
        name: "phases",
        spread: Spread::Moves,
        take,
    }
}

/// A sitting asked for its stream files the stream of the one phase it ran, which folds to the span the harness opened over it.
#[test]
fn a_sitting_of_one_phase_files_the_stream_of_it() {
    let root = Temporary::new("xbench", "one-phase");
    let stream = root.join("stream.pftrace");

    let taken = taken_once(
        &of_phases(|| {
            phase(&[], || ());
        }),
        Some(stream.clone()),
    );

    assert_eq!(taken, Ok(()));
    let filed = fold_at(&stream).expect("the stream filed folds");
    assert_eq!(
        filed
            .summaries
            .iter()
            .map(|summary| summary.name.as_str())
            .collect::<Vec<_>>(),
        [PHASE]
    );
}

/// A stream is one recorder's, so a sitting of two phases asked for its stream is refused, and the stream of its first phase is not left to be read as the measurement's.
#[test]
fn a_sitting_of_two_phases_files_no_stream() {
    let root = Temporary::new("xbench", "two-phases");
    let stream = root.join("stream.pftrace");

    let taken = taken_once(
        &of_phases(|| {
            phase(&[], || ());
            phase(&[], || ());
        }),
        Some(stream.clone()),
    );

    assert_eq!(
        taken,
        Err(format!(
            "phases ran 2 phases, and a stream holds one phase's: nothing is filed at {}",
            stream.display()
        ))
    );
    assert!(!stream.exists(), "the first phase's stream is left filed");
}

/// A sitting that ran no phase recorded nothing, so one asked for its stream is refused rather than answered with no file.
#[test]
fn a_sitting_of_no_phase_files_no_stream() {
    let root = Temporary::new("xbench", "no-phase");
    let stream = root.join("stream.pftrace");

    let taken = taken_once(&of_phases(|| ()), Some(stream.clone()));

    assert_eq!(
        taken,
        Err(format!(
            "phases ran 0 phases, and a stream holds one phase's: nothing is filed at {}",
            stream.display()
        ))
    );
}

/// A sitting asked for no stream files none, however many phases it runs.
#[test]
fn a_sitting_asked_for_no_stream_runs_every_phase_in_memory() {
    let taken = taken_once(
        &of_phases(|| {
            phase(&[], || ());
            phase(&[], || ());
        }),
        None,
    );

    assert_eq!(taken, Ok(()));
}
