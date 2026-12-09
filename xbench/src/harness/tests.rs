use {
    super::*,
    crate::{Memory, Tallied},
    std::{cell::RefCell, time::Duration},
};

/// A span's figures are its aggregate's: its time to the microsecond, its calls, what its thread took, and what its work added to each tally.
#[test]
fn a_span_reads_as_the_figures_its_aggregate_states() {
    let summary = Summary {
        target: "curios_cps",
        name: "cps_optimize",
        group: None,
        calls: 11,
        total: Duration::from_micros(1_909_334),
        memory: Some(Memory {
            allocated: 1_311_244_288,
            allocations: 16_722_058,
        }),
        tallies: vec![Tallied {
            name: "looks",
            added: 7_340_032,
        }],
    };
    let read = span_lines("cps_optimize", &summary, Some(4))
        .into_iter()
        .map(|line| (line.name, line.measure, line.size, line.value))
        .collect::<Vec<_>>();

    assert_eq!(
        read,
        [
            (
                "cps_optimize".to_string(),
                Measure::Microseconds,
                Some(4),
                1_909_334
            ),
            (
                "cps_optimize/calls".to_string(),
                Measure::Count,
                Some(4),
                11
            ),
            (
                "cps_optimize/allocated".to_string(),
                Measure::Bytes,
                Some(4),
                1_311_244_288
            ),
            (
                "cps_optimize/allocations".to_string(),
                Measure::Allocations,
                Some(4),
                16_722_058
            ),
            (
                "cps_optimize/looks".to_string(),
                Measure::Count,
                Some(4),
                7_340_032
            ),
        ]
    );
}

/// A time reads in whole microseconds, a part of one dropped, and one past what `u64` holds as its largest.
#[test]
fn a_time_reads_as_its_whole_microseconds() {
    assert_eq!(microseconds(Duration::from_nanos(1_999)), 1);
    assert_eq!(microseconds(Duration::from_millis(1_909)), 1_909_000);
    assert_eq!(microseconds(Duration::MAX), u64::MAX);
}

/// A sample's figures are what it observed in total and how many times.
#[test]
fn a_sample_reads_as_its_total_and_its_observations() {
    let sample = SampleSummary {
        target: "curios_cps",
        name: "cps::rounds",
        count: 11,
        total: 40,
        max: 9,
    };
    let read = sample_lines("cps::rounds", &sample, None)
        .into_iter()
        .map(|line| (line.name, line.value))
        .collect::<Vec<_>>();

    assert_eq!(
        read,
        [
            ("cps::rounds".to_string(), 40),
            ("cps::rounds/observations".to_string(), 11),
        ]
    );
}

/// Every contestant runs once untimed, its readings printed by no one, and then a round at a time, each round starting one later: no contestant always runs first.
#[test]
fn contestants_turn_round_robin_after_an_untimed_round() {
    let ran = RefCell::new(Vec::new());
    let mut first = || ran.borrow_mut().push(("first", UNTIMED.with(Cell::get)));
    let mut second = || ran.borrow_mut().push(("second", UNTIMED.with(Cell::get)));
    let mut third = || ran.borrow_mut().push(("third", UNTIMED.with(Cell::get)));
    turn(3, &mut [&mut first, &mut second, &mut third]);

    assert_eq!(
        ran.into_inner(),
        [
            ("first", true),
            ("second", true),
            ("third", true),
            ("first", false),
            ("second", false),
            ("third", false),
            ("second", false),
            ("third", false),
            ("first", false),
            ("third", false),
            ("first", false),
            ("second", false),
        ]
    );
}

/// A taking is one recording, and each phase inside it aggregates what was recorded from its beginning to its end alone: a span entered before it, or between two phases, is no part of it.
#[test]
fn each_phase_of_a_taking_aggregates_only_what_was_recorded_inside_it() {
    const FIRST: &str = "first";
    const BETWEEN: &str = "between";
    const SECOND: &str = "second";
    let (first, second) = taking(&[], None, || {
        let first = phase(&[], || curios_tracing::profile!(FIRST => ()));
        curios_tracing::profile!(BETWEEN => ());
        let second = phase(&[], || curios_tracing::profile!(SECOND => ()));

        (first, second)
    });
    let names = |ran: &Phase<()>| {
        let mut names = ran
            .profile
            .summaries
            .iter()
            .map(|summary| summary.name)
            .collect::<Vec<_>>();
        names.sort_unstable();
        names
    };

    assert_eq!(names(&first), [FIRST, PHASE]);
    assert_eq!(names(&second), [PHASE, SECOND]);
}

/// A phase outside a taking has no recorder to hand it anything, so it is refused rather than read as having recorded nothing.
#[test]
#[should_panic(expected = "a phase runs inside a taking")]
fn a_phase_outside_a_taking_is_refused() {
    phase(&[], || ());
}

/// A phase hands back what its work answered with the aggregate of what it recorded, every span of which closed.
#[test]
fn a_phase_answers_with_the_aggregate_of_what_it_recorded() {
    let ran = taking(&[], None, || {
        phase(&[], || {
            (0..10_000_u64).map(std::hint::black_box).sum::<u64>()
        })
    });

    assert_eq!(ran.answer, 49_995_000);
    assert!(ran.profile.open.is_empty(), "{:?}", ran.profile.open);
}

/// A phase reads as the span it opened around its work, under the name its caller gives it: entered once, and what its work added to each tally it names.
#[test]
fn a_phase_reads_as_its_own_span_under_its_callers_name() {
    static COUNTED: Tally = Tally {
        name: "steps",
        read: steps,
    };
    thread_local! {
        static STEPS: Cell<u64> = const { Cell::new(0) };
    }
    fn steps() -> u64 {
        STEPS.with(Cell::get)
    }

    let ran = taking(std::slice::from_ref(&COUNTED), None, || {
        phase(std::slice::from_ref(&COUNTED), || {
            STEPS.with(|steps| steps.set(steps.get() + 7));
        })
    });
    let read = ran
        .lines("work", Some(3))
        .into_iter()
        .map(|line| (line.name, line.measure, line.size))
        .collect::<Vec<_>>();

    assert_eq!(
        read[0],
        ("work".to_string(), Measure::Microseconds, Some(3))
    );
    let lines = ran.lines("work", Some(3));
    let value = |name: &str, measure: Measure| {
        lines
            .iter()
            .find(|line| line.name == name && line.measure == measure)
            .map(|line| line.value)
    };
    assert_eq!(value("work/calls", Measure::Count), Some(1));
    assert_eq!(value("work/steps", Measure::Count), Some(7));
}

/// A phase reads only the tallies it names, whatever else its taking's recorder hands it, so a measurement's figures are the ones it chose.
#[test]
fn a_phase_reads_only_the_tallies_it_names() {
    static HANDED: Tally = Tally {
        name: "handed",
        read: never,
    };
    fn never() -> u64 {
        0
    }

    let ran = taking(std::slice::from_ref(&HANDED), None, || phase(&[], || ()));

    assert!(
        ran.profile
            .summaries
            .iter()
            .all(|summary| summary.tallies.is_empty()),
        "{:?}",
        ran.profile.summaries
    );
}

/// A phase naming a tally its taking does not hand would read it as never added to, so it is refused.
#[test]
#[should_panic(expected = "a phase reads only tallies its taking hands")]
fn a_phase_naming_a_tally_its_taking_does_not_hand_is_refused() {
    static UNHANDED: Tally = Tally {
        name: "unhanded",
        read: never,
    };
    fn never() -> u64 {
        0
    }

    taking(&[], None, || phase(std::slice::from_ref(&UNHANDED), || ()));
}
