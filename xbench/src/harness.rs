//! The harness a measurement names its figures through: each reading printed as a line of its record ([`read`]), the contestants it compares turned round-robin after an untimed round ([`turn`]), and a phase of it run inside a span of the harness's own, under the one recording its taking is ([`taking`], [`phase`]): the phase is read as its span's figures ([`Phase::read`]), and the spans and samples inside it by [`read_span`] and [`read_sample`]. A time, an allocation and a tally are read off what the recorder handed the phase's [`Aggregate`], and nowhere else.
//!
//! A measurement is a function of the bench's; what it prints is its record's readings, which the runner files, a process a group.

#[cfg(test)]
mod tests;

use {
    crate::{Aggregate, Line, Measure, Profile, SampleSummary, Summary},
    curios_profile::{Perfetto, Record, Recorded, Sink, Tally, peak_from_here, trace},
    curios_tracing::profile,
    std::{cell::Cell, sync::Mutex, time::Duration},
};

/// The taking under way in this process, where one is ([`taking`]).
static TAKING: Mutex<Option<UnderWay>> = Mutex::new(None);

/// A taking under way: whether its allocator counts and the tallies its recorder was handed, which a phase begun inside it hands its aggregate, and the aggregate of the phase under way, where one is.
struct UnderWay {
    counted: bool,
    tallies: &'static [Tally],
    phase: Option<Aggregate>,
}

/// The sink a taking hands its recorder: each record to Perfetto's writer where a trace was asked for, and to the aggregate of the phase under way.
struct Taking(Option<Perfetto>);

impl Sink for Taking {
    fn opened(&mut self, counted: bool, tallies: &'static [Tally]) {
        if let Some(perfetto) = &mut self.0 {
            perfetto.opened(counted, tallies);
        }
        if let Some(open) = TAKING.lock().expect("the taking's lock").as_mut() {
            open.counted = counted;
        }
    }

    fn recorded(&mut self, record: &Record<'_>) {
        if let Some(perfetto) = &mut self.0 {
            perfetto.recorded(record);
        }
        if let Some(UnderWay {
            phase: Some(aggregate),
            ..
        }) = TAKING.lock().expect("the taking's lock").as_mut()
        {
            aggregate.recorded(record);
        }
    }
}

/// Run `take` as one taking of a measurement: under one recorder handed `tallies` from its beginning to its end, which hands each phase begun inside it what it records ([`phase`]), and where `perfetto` is a writer, every record to it, so the trace holds the whole taking, every phase on one clock beside what ran between them, and a taking that does not finish leaves what it recorded.
pub fn taking<T>(
    tallies: &'static [Tally],
    perfetto: Option<Perfetto>,
    take: impl FnOnce() -> T,
) -> T {
    let enclosing = TAKING.lock().expect("the taking's lock").replace(UnderWay {
        counted: false,
        tallies,
        phase: None,
    });
    assert!(enclosing.is_none(), "a taking runs inside no other");
    let taken = trace(Taking(perfetto), Recorded::Costs(tallies), take);
    *TAKING.lock().expect("the taking's lock") = None;

    taken
}

thread_local! {
    /// Whether the round under way is the untimed one [`turn`] opens with, whose readings no record holds.
    static UNTIMED: Cell<bool> = const { Cell::new(false) };
}

/// Print a reading of the figure `name`, counted in `measure`, at `size` where it is taken at one: a line of the record the runner files, or nothing in an untimed round.
pub fn read(name: &str, measure: Measure, size: Option<u64>, value: u64) {
    print(Line {
        name: name.to_string(),
        measure,
        size,
        value,
    });
}

/// Print a reading of the figure `name` as the time `elapsed`, at `size` where it is taken at one: what a measurement times by its own clock, a process it starts and waits for, where no recorder's span is around the work.
pub fn read_time(name: &str, size: Option<u64>, elapsed: Duration) {
    read(name, Measure::Microseconds, size, microseconds(elapsed));
}

/// `elapsed` in whole microseconds, the unit a time is read in: what a microsecond holds past its last whole one is dropped, and a time past what `u64` holds reads as its largest.
fn microseconds(elapsed: Duration) -> u64 {
    u64::try_from(elapsed.as_micros()).unwrap_or(u64::MAX)
}

/// Print `line`, unless the round under way is untimed.
fn print(line: Line) {
    if !UNTIMED.with(Cell::get) {
        println!("{}", line.printed());
    }
}

/// Run each of `contestants` once untimed, then `rounds` times round-robin, each round starting one contestant later than the one before, so no contestant always runs first: the order a group interleaves the contestants it compares in.
pub fn turn(rounds: usize, contestants: &mut [&mut dyn FnMut()]) {
    UNTIMED.with(|untimed| untimed.set(true));
    for contestant in contestants.iter_mut() {
        contestant();
    }
    UNTIMED.with(|untimed| untimed.set(false));

    let count = contestants.len();
    for round in 0..rounds {
        for place in 0..count {
            (contestants[(round + place) % count])();
        }
    }
}

/// What one phase of a measurement gave: what its work answered and what the recorder handed it, aggregated.
pub struct Phase<T> {
    pub answer: T,
    pub profile: Profile,
}

/// The span of the harness's own [`phase`] runs its work inside.
pub const PHASE: &str = "phase";

/// Run `work` as one phase of the taking under way: inside a span of the harness's own, what the taking's recorder hands it from its beginning to its end aggregated as it is recorded, of the tallies it hands those `tallies` names, its peak read above what was live as it began. Refused outside a taking, where no recorder hands it anything, inside another phase, whose records it would take, and naming a tally the taking does not hand, which it would read as never added to.
pub fn phase<T>(tallies: &[Tally], work: impl FnOnce() -> T) -> Phase<T> {
    let aggregate = {
        let mut taking = TAKING.lock().expect("the taking's lock");
        let open = taking.as_mut().expect("a phase runs inside a taking");
        assert!(open.phase.is_none(), "a phase runs inside no other");
        assert!(
            tallies
                .iter()
                .all(|tally| open.tallies.iter().any(|handed| handed.name == tally.name)),
            "a phase reads only tallies its taking hands"
        );
        let mut aggregate = Aggregate::above(peak_from_here());
        aggregate.opened(open.counted, open.tallies);
        open.phase = Some(aggregate.clone());

        aggregate
    };
    let answer = profile!(PHASE => work());
    if let Some(open) = TAKING.lock().expect("the taking's lock").as_mut() {
        open.phase = None;
    }

    // A measurement's figures are the tallies it names: the trace carries every one the taking hands, as a profile of the command line does.
    let mut profile = aggregate.profile();
    for summary in &mut profile.summaries {
        summary
            .tallies
            .retain(|tallied| tallies.iter().any(|tally| tally.name == tallied.name));
    }

    Phase { answer, profile }
}

impl<T> Phase<T> {
    /// Print the phase's figures, each named after `name`: what [`read_span`] reads of the span the phase opened.
    pub fn read(&self, name: &str, size: Option<u64>) {
        self.lines(name, size).into_iter().for_each(print);
    }

    /// The span the phase opened around its work, which [`Phase::read`] reads.
    pub fn span(&self) -> &Summary {
        self.profile
            .summaries
            .iter()
            // The one span this module opens.
            .find(|summary| summary.target == module_path!())
            .expect("a phase's span closes inside its own phase")
    }

    /// The lines [`Phase::read`] prints.
    fn lines(&self, name: &str, size: Option<u64>) -> Vec<Line> {
        span_lines(name, self.span(), size)
    }
}

/// Print a span's figures, each named after `name`: its time in microseconds, how many times it was entered, where the allocator counted, what its thread took, and what its work added to each tally its program handed the recorder — `<name>`, `<name>/calls`, `<name>/allocated`, `<name>/allocations` and `<name>/<tally>`, the looks among them.
pub fn read_span(name: &str, summary: &Summary, size: Option<u64>) {
    span_lines(name, summary, size).into_iter().for_each(print);
}

/// The lines [`read_span`] prints of `summary` under `name`.
fn span_lines(name: &str, summary: &Summary, size: Option<u64>) -> Vec<Line> {
    let line = |suffix: &str, measure, value| Line {
        name: format!("{name}{suffix}"),
        measure,
        size,
        value,
    };
    let mut lines = vec![
        line("", Measure::Microseconds, microseconds(summary.total)),
        line("/calls", Measure::Count, summary.calls),
    ];
    if let Some(memory) = summary.memory {
        lines.push(line("/allocated", Measure::Bytes, memory.allocated));
        lines.push(line(
            "/allocations",
            Measure::Allocations,
            memory.allocations,
        ));
    }
    for tallied in &summary.tallies {
        let suffix = format!("/{}", tallied.name);
        lines.push(line(&suffix, Measure::Count, tallied.added));
    }

    lines
}

/// Print a sample's figures, each named after `name`: the total of what it observed, and how many observations — `<name>` and `<name>/observations`.
pub fn read_sample(name: &str, sample: &SampleSummary, size: Option<u64>) {
    sample_lines(name, sample, size).into_iter().for_each(print);
}

/// The lines [`read_sample`] prints of `sample` under `name`.
fn sample_lines(name: &str, sample: &SampleSummary, size: Option<u64>) -> Vec<Line> {
    vec![
        Line {
            name: name.to_string(),
            measure: Measure::Count,
            size,
            value: sample.total,
        },
        Line {
            name: format!("{name}/observations"),
            measure: Measure::Count,
            size,
            value: sample.count,
        },
    ]
}
