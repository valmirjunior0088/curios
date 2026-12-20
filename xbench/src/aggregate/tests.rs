use {
    super::*,
    curios_profile::{Recorded, trace},
    std::thread::{self, Thread},
};

/// A record of `mark` on `thread` at `at`, of the span or event `name`, carrying nothing else.
fn marked<'a>(mark: Mark, thread: &'a Thread, at: u64, name: &'static str) -> Record<'a> {
    Record {
        mark,
        thread,
        at,
        name,
        target: "xbench",
        fields: &[],
        flows: &[],
        counts: None,
        tallies: &[],
    }
}

/// The allocator's readings with `allocated` bytes and `allocations` trips taken on the thread, and `peak` bytes the most the process held.
fn counted(allocated: u64, allocations: u64, peak: isize) -> Option<Counts> {
    Some(Counts {
        allocated,
        allocations,
        live: 0,
        peak,
    })
}

/// A thread other than the one the test runs on, as its records name it.
fn other_thread() -> Thread {
    thread::spawn(thread::current)
        .join()
        .expect("the other thread ends")
}

/// The summary of `name`, in no group.
fn row<'a>(profile: &'a Profile, name: &str) -> &'a Summary {
    profile
        .summaries
        .iter()
        .find(|summary| summary.name == name && summary.group.is_none())
        .unwrap_or_else(|| panic!("the span {name} aggregates"))
}

// A span's row adds up its slices, an outer span's extent covering the spans entered inside it, each of which is a row of its own.
#[test]
fn nested_slices_add_up_by_span_each_covering_what_it_entered() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    for (mark, at, name) in [
        (Mark::Begin, 0, "outer"),
        (Mark::Begin, 100, "inner"),
        (Mark::End, 200, "inner"),
        (Mark::Begin, 250, "inner"),
        (Mark::End, 300, "inner"),
        (Mark::End, 400, "outer"),
    ] {
        aggregate.recorded(&marked(mark, &here, at, name));
    }
    let profile = aggregate.profile();

    let outer = row(&profile, "outer");
    let inner = row(&profile, "inner");
    assert_eq!((outer.calls, outer.total), (1, Duration::from_nanos(400)));
    assert_eq!((inner.calls, inner.total), (2, Duration::from_nanos(150)));
    assert_eq!(
        profile
            .summaries
            .iter()
            .map(|summary| summary.name)
            .collect::<Vec<_>>(),
        ["outer", "inner"],
        "the rows run from the greatest total to the least"
    );
}

// A span's group is what its slices aggregate under, so two spans of one name with different groups are two rows rather than an average that hides which item cost the time.
#[test]
fn spans_of_one_name_aggregate_under_their_group() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    for (group, length) in [("first", 10), ("second", 30), ("first", 5)] {
        let fields = [Value {
            name: "group",
            reading: Reading::Text(group.to_string()),
        }];
        aggregate.recorded(&Record {
            fields: &fields,
            ..marked(Mark::Begin, &here, 0, "declaration")
        });
        aggregate.recorded(&marked(Mark::End, &here, length, "declaration"));
    }
    let profile = aggregate.profile();

    let grouped = profile
        .summaries
        .iter()
        .map(|summary| (summary.group.as_deref(), summary.calls, summary.total))
        .collect::<Vec<_>>();
    assert_eq!(
        grouped,
        [
            (Some("second"), 1, Duration::from_nanos(30)),
            (Some("first"), 2, Duration::from_nanos(15)),
        ]
    );
}

// What the allocator counted is the slice's end less its beginning, so a slice reads what its thread took while it was entered; the peak is the greatest any slice carried.
#[test]
fn what_the_allocator_counted_is_differenced_over_each_slice() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    aggregate.recorded(&Record {
        counts: counted(1_000, 10, 4_096),
        ..marked(Mark::Begin, &here, 0, "pass")
    });
    aggregate.recorded(&Record {
        counts: counted(6_000, 13, 9_000),
        ..marked(Mark::End, &here, 10, "pass")
    });
    aggregate.recorded(&Record {
        counts: counted(6_500, 14, 9_000),
        ..marked(Mark::Begin, &here, 20, "pass")
    });
    aggregate.recorded(&Record {
        counts: counted(7_000, 16, 8_000),
        ..marked(Mark::End, &here, 30, "pass")
    });
    let profile = aggregate.profile();

    let memory = row(&profile, "pass").memory.expect("the allocator counted");
    assert_eq!((memory.allocated, memory.allocations), (5_500, 5));
    assert_eq!(profile.peak, Some(9_000));
}

// The peak is read above the baseline the aggregate was made with, what was live where its phase began, so what the process held before the phase is no part of it.
#[test]
fn the_peak_is_read_above_the_baseline_the_aggregate_was_made_with() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(-2_000);
    aggregate.recorded(&Record {
        counts: counted(0, 0, -1_500),
        ..marked(Mark::Begin, &here, 0, "pass")
    });
    aggregate.recorded(&Record {
        counts: counted(4_000, 2, 1_000),
        ..marked(Mark::End, &here, 10, "pass")
    });

    assert_eq!(aggregate.profile().peak, Some(3_000));
}

// A recording whose allocator did not count carries no readings, and its rows read no memory rather than memory of nought, and no peak.
#[test]
fn a_recording_whose_allocator_did_not_count_reads_no_memory_and_no_peak() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    aggregate.recorded(&marked(Mark::Begin, &here, 0, "pass"));
    aggregate.recorded(&marked(Mark::End, &here, 10, "pass"));
    let profile = aggregate.profile();

    assert!(row(&profile, "pass").memory.is_none());
    assert_eq!(profile.peak, None);
}

// A tally is differenced over each slice as the allocator's counts are, and read under the name the recording was handed it by.
#[test]
fn each_tally_is_differenced_over_each_slice_under_its_name() {
    fn never() -> u64 {
        0
    }
    static TALLIES: [Tally; 2] = [
        Tally {
            name: "looks",
            read: never,
        },
        Tally {
            name: "steps",
            read: never,
        },
    ];
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    aggregate.opened(false, &TALLIES);
    aggregate.recorded(&Record {
        tallies: &[5, 100],
        ..marked(Mark::Begin, &here, 0, "check")
    });
    aggregate.recorded(&Record {
        tallies: &[12, 103],
        ..marked(Mark::End, &here, 10, "check")
    });
    let profile = aggregate.profile();

    assert_eq!(
        row(&profile, "check").tallies,
        [
            Tallied {
                name: "looks",
                added: 7,
            },
            Tallied {
                name: "steps",
                added: 3,
            },
        ]
    );
}

// An instant carrying a `value` is one observation of its site, which is the whole reason `sample!` exists beside a span: the count says how often and the sum and the largest say what it was handed; an instant carrying none aggregates nothing.
#[test]
fn an_instant_carrying_a_value_is_an_observation_of_its_site() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    for value in [3, 9, 1] {
        let fields = [Value {
            name: "value",
            reading: Reading::Unsigned(value),
        }];
        aggregate.recorded(&Record {
            fields: &fields,
            ..marked(Mark::Instant, &here, 0, "width")
        });
    }
    aggregate.recorded(&marked(Mark::Instant, &here, 0, "unvalued"));
    let profile = aggregate.profile();

    let observed = profile
        .samples
        .iter()
        .map(|sample| (sample.name, sample.count, sample.total, sample.max))
        .collect::<Vec<_>>();
    assert_eq!(observed, [("width", 3, 13, 9)]);
}

// A `value` recorded as no unsigned number is no magnitude, as an event a dependency's own `tracing` site sends may carry: the site reads no observation, where one summed as nought would count a reading nobody took.
#[test]
fn an_instant_whose_value_is_not_unsigned_is_no_observation() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    for reading in [Reading::Bool(true), Reading::Text("9".to_string())] {
        let fields = [Value {
            name: "value",
            reading,
        }];
        aggregate.recorded(&Record {
            fields: &fields,
            ..marked(Mark::Instant, &here, 0, "width")
        });
    }

    assert!(aggregate.profile().samples.is_empty());
}

// An end its thread holds no beginning for ends a slice the recording does not hold, and nothing is invented for it: the slices it does hold keep their own time.
#[test]
fn an_end_with_nothing_begun_on_its_thread_is_read_as_nothing() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    aggregate.recorded(&marked(Mark::End, &here, 5, "unheld"));
    aggregate.recorded(&marked(Mark::Begin, &here, 10, "held"));
    aggregate.recorded(&marked(Mark::End, &here, 30, "held"));
    let profile = aggregate.profile();

    assert_eq!(
        profile
            .summaries
            .iter()
            .map(|summary| (summary.name, summary.total))
            .collect::<Vec<_>>(),
        [("held", Duration::from_nanos(20))]
    );
}

// A span entered within itself is measured over each extent, a slice each, as an outer stage's row covers what was entered inside it.
#[test]
fn a_span_entered_within_itself_measures_each_extent() {
    let here = thread::current();
    let mut aggregate = Aggregate::above(0);
    for (mark, at) in [
        (Mark::Begin, 0),
        (Mark::Begin, 100),
        (Mark::End, 200),
        (Mark::End, 400),
    ] {
        aggregate.recorded(&marked(mark, &here, at, "recurses"));
    }
    let profile = aggregate.profile();

    let recurses = row(&profile, "recurses");
    assert_eq!(
        (recurses.calls, recurses.total),
        (2, Duration::from_nanos(500))
    );
}

// Two threads keep two stacks: spans that overlap in time without nesting keep their own extents, and an end on one thread ends the slice begun last on it, never the other's.
#[test]
fn two_threads_keep_a_stack_each() {
    let (here, there) = (thread::current(), other_thread());
    let mut aggregate = Aggregate::above(0);
    aggregate.recorded(&marked(Mark::Begin, &here, 0, "first"));
    aggregate.recorded(&marked(Mark::Begin, &there, 100, "second"));
    aggregate.recorded(&marked(Mark::End, &here, 200, "first"));
    aggregate.recorded(&marked(Mark::End, &there, 400, "second"));
    let profile = aggregate.profile();

    assert_eq!(row(&profile, "first").total, Duration::from_nanos(200));
    assert_eq!(row(&profile, "second").total, Duration::from_nanos(300));
}

// What is still entered when the aggregate is read is each thread's stack in the order the threads first recorded, outermost first: the path down to what a recording was inside.
#[test]
fn the_spans_still_entered_read_outermost_first_by_thread() {
    let (here, there) = (thread::current(), other_thread());
    let mut aggregate = Aggregate::above(0);
    aggregate.recorded(&marked(Mark::Begin, &here, 0, "session"));
    aggregate.recorded(&marked(Mark::Begin, &there, 10, "analyst"));
    aggregate.recorded(&marked(Mark::Begin, &here, 20, "check"));
    aggregate.recorded(&marked(Mark::Begin, &there, 30, "texts"));
    aggregate.recorded(&marked(Mark::End, &there, 40, "texts"));

    assert_eq!(aggregate.profile().open, ["session", "check", "analyst"]);
}

// The round trip the bench rests on: a recorder hands its sink every slice a run enters, read as it records and once it has, with no stream between.
#[test]
fn a_recorder_s_spans_aggregate_as_it_records_them() {
    let aggregate = Aggregate::above(0);
    let midway = trace(aggregate.clone(), Recorded::Costs(&[]), || {
        curios_tracing::profile!("outer");
        for _ in 0..2 {
            curios_tracing::profile!("inner");
        }

        aggregate.profile()
    });
    let whole = aggregate.profile();

    assert_eq!(midway.open, ["outer"]);
    assert_eq!(row(&midway, "inner").calls, 2);
    assert!(whole.open.is_empty(), "{:?}", whole.open);
    let (outer, inner) = (row(&whole, "outer"), row(&whole, "inner"));
    assert_eq!((outer.calls, inner.calls), (1, 2));
    assert!(outer.total >= inner.total);
}
