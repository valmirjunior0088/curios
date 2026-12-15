//! What every filed record must be: a measurement's the bench takes, filed as its sitting files it, saying what it is of and where it was taken, and holding enough batches to have a span; and a record of the cross-language measurement, its figures named for the workloads and contestants it times, and sized.
//!
//! The bench fails on none of this when a figure moves — a record is a historical fact and cannot be re-run, so there is nothing for it to disagree with. What these hold is that the record is well formed.

use super::*;

/// The fewest groups any measurement's sitting takes, a measurement's whose every figure repeats ([`Spread::groups`]).
const LEAST_GROUPS: usize = 2;

/// Every record of the cross-language measurement filed, each read as the bench reads it.
fn filed() -> Vec<Record> {
    records(CROSS_LANGUAGE).unwrap_or_else(|why| panic!("{why}"))
}

/// A name the bench takes no measurement by has no records: a report of one is refused as a sitting of one is, where it would otherwise say none is filed yet and name a command that refuses it.
#[test]
fn a_name_the_bench_takes_no_measurement_by_has_no_records() {
    assert_eq!(
        records("no_such_measurement").err().as_deref(),
        Some("no measurement of the bench is named no_such_measurement")
    );
}

/// A directory of records is the cross-language measurement's or a measurement's the bench still takes, so no record is embedded that no command reads.
#[test]
fn every_filed_directory_is_a_measurement_s_the_bench_takes() {
    for (measurement, _) in FILED {
        assert_eq!(taken(measurement), Ok(()));
    }
}

/// A record is filed by the sitting that took it, never written by hand: each file is what `measure` files of the record it holds.
#[test]
fn every_record_is_filed_as_its_sitting_files_it() {
    for (measurement, texts) in FILED {
        let filed = records(measurement).unwrap_or_else(|why| panic!("{why}"));
        for (number, (text, record)) in texts.iter().zip(filed).enumerate() {
            assert_eq!(
                record.filed().as_deref(),
                Ok(*text),
                "record {number:02} of {measurement} is not as `measure` files it"
            );
        }
    }
}

#[test]
fn every_cross_language_figure_is_of_a_workload_and_a_contestant_the_bench_names() {
    for (number, record) in filed().iter().enumerate() {
        for figure in &record.figures {
            assert!(
                WORKLOADS.iter().any(|workload| CONTESTANTS
                    .iter()
                    .any(|contestant| figure.name == named(workload.name, contestant.name))),
                "record {number:02} holds {}, which is no contestant on a workload the bench names",
                figure.name
            );
        }
    }
}

/// A figure whose size the record does not state cannot be compared with anything, since the gate has nothing to hold the two records to.
#[test]
fn every_cross_language_figure_states_its_size() {
    for (number, record) in filed().iter().enumerate() {
        for figure in &record.figures {
            assert!(
                figure.size.is_some(),
                "record {number:02} times {} without saying what size it ran at",
                figure.name
            );
        }
    }
}

#[test]
fn every_figure_holds_enough_batches_to_have_a_span() {
    for (measurement, _) in FILED {
        for (number, record) in records(measurement)
            .unwrap_or_else(|why| panic!("{why}"))
            .iter()
            .enumerate()
        {
            for figure in &record.figures {
                assert!(
                    figure.readings.len() >= LEAST_GROUPS,
                    "record {number:02} of {measurement} reads {} in {} batches",
                    figure.name,
                    figure.readings.len()
                );
                assert!(
                    figure.readings.iter().all(|group| !group.is_empty()),
                    "record {number:02} of {measurement} reads {} with an empty batch",
                    figure.name
                );
            }
        }
    }
}

/// What a figure compares across is read off its record, so every measurement's records say it, the cross-language measurement's and the others' alike.
#[test]
fn every_record_says_what_it_is_of_and_where_it_was_taken() {
    for (measurement, _) in FILED {
        for (number, record) in records(measurement)
            .unwrap_or_else(|why| panic!("{why}"))
            .iter()
            .enumerate()
        {
            assert!(
                record
                    .subject
                    .strip_prefix("curios ")
                    .is_some_and(|version| {
                        version.split('.').count() == 3
                            && version.split('.').all(|part| part.parse::<u32>().is_ok())
                    }),
                "record {number:02} of {measurement} names its subject {:?}, which is no version of Curios",
                record.subject,
            );
            assert!(
                !record.platform.machine.is_empty(),
                "record {number:02} of {measurement} names no machine"
            );
            assert!(
                !record.pinned.is_empty(),
                "record {number:02} of {measurement} records no pin"
            );
        }
    }
}
