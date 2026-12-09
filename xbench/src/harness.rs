//! The harness a measurement names its figures through: each reading printed as a line of its record ([`read`]), the contestants it compares turned round-robin after an untimed round ([`turn`]), and a phase of it run under the recorder inside a span of the harness's own ([`phase`]): the phase is read as its span's figures ([`Phase::read`]), and the spans and samples inside it by [`read_span`] and [`read_sample`]. A time, an allocation and a tally are read off what the recorder handed the phase's [`Aggregate`], and nowhere else.
//!
//! A measurement is a function of the bench's; what it prints is its record's readings, which the runner files, a process a group.

#[cfg(test)]
mod tests;

use {
    crate::{Aggregate, Line, Measure, Profile, SampleSummary, Summary},
    curios_profile::{Destination, Perfetto, Recorded, Tally, peak_from_here, trace},
    curios_tracing::profile,
    std::{
        cell::Cell,
        path::PathBuf,
        sync::{
            OnceLock,
            atomic::{AtomicUsize, Ordering},
        },
        time::Duration,
    },
};

/// Where the sitting files the stream of its phase, where it was asked to ([`filing`]).
static STREAM: OnceLock<PathBuf> = OnceLock::new();

/// How many phases the sitting has run since it was asked for its stream, which holds the first one's.
static PHASES: AtomicUsize = AtomicUsize::new(0);

/// File the stream of this sitting's phase at `stream`, as Perfetto reads one, beside what the phase aggregates: a sitting that does not finish leaves what it recorded. A stream is one recorder's, so it holds one phase, and [`phases`] says how many the sitting ran.
pub fn filing(stream: PathBuf) {
    STREAM
        .set(stream)
        .expect("a sitting is asked for its stream once");
}

/// How many phases the sitting has run since it was asked for its stream.
pub fn phases() -> usize {
    PHASES.load(Ordering::Relaxed)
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

/// Run `work` as one phase of a measurement: inside a span of the harness's own, under the recorder, handed `tallies`, what it records aggregated as it is recorded, its peak read above what was live as it began, and also written to the file the sitting was asked for ([`filing`]) where it is the sitting's first.
pub fn phase<T>(tallies: &'static [Tally], work: impl FnOnce() -> T) -> Phase<T> {
    let aggregate = Aggregate::above(peak_from_here());
    let recorded = Recorded::Costs(tallies);
    let work = || profile!(PHASE => work());
    let filed = STREAM
        .get()
        .filter(|_| PHASES.fetch_add(1, Ordering::Relaxed) == 0);
    let answer = match filed {
        Some(path) => {
            let perfetto = Perfetto::new(Destination::File(path.clone()))
                .unwrap_or_else(|error| panic!("{}: {error}", path.display()));
            trace((perfetto, aggregate.clone()), recorded, work)
        }
        None => trace(aggregate.clone(), recorded, work),
    };

    Phase {
        answer,
        profile: aggregate.profile(),
    }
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
        span_lines(name, self.span(), None, size)
    }
}

/// Print a span's figures, each named after `name`: its time in microseconds, how many times it was entered, where the allocator counted, what its thread took, and what its work added to each tally its program handed the recorder — `<name>`, `<name>/calls`, `<name>/allocated`, `<name>/allocations` and `<name>/<tally>`, the looks among them.
pub fn read_span(name: &str, summary: &Summary, size: Option<u64>) {
    span_lines(name, summary, None, size)
        .into_iter()
        .for_each(print);
}

/// [`read_span`] of what a recording aggregated past a point at which it had aggregated the span as `earlier`, none where it had not entered it yet: each figure is a sum over the span's slices, so the slices past the point sum to the whole's less what they summed to there.
pub fn read_span_since(name: &str, summary: &Summary, earlier: Option<&Summary>) {
    span_lines(name, summary, earlier, None)
        .into_iter()
        .for_each(print);
}

/// The lines [`read_span`] prints of `summary` under `name`, less what `earlier` summed of the same span.
fn span_lines(
    name: &str,
    summary: &Summary,
    earlier: Option<&Summary>,
    size: Option<u64>,
) -> Vec<Line> {
    let line = |suffix: &str, measure, value| Line {
        name: format!("{name}{suffix}"),
        measure,
        size,
        value,
    };
    let total = summary.total - earlier.map_or(Duration::ZERO, |earlier| earlier.total);
    let calls = summary.calls - earlier.map_or(0, |earlier| earlier.calls);
    let mut lines = vec![
        line("", Measure::Microseconds, microseconds(total)),
        line("/calls", Measure::Count, calls),
    ];
    if let Some(memory) = summary.memory {
        let before = earlier
            .and_then(|earlier| earlier.memory)
            .unwrap_or_default();
        lines.push(line(
            "/allocated",
            Measure::Bytes,
            memory.allocated - before.allocated,
        ));
        lines.push(line(
            "/allocations",
            Measure::Allocations,
            memory.allocations - before.allocations,
        ));
    }
    for tallied in &summary.tallies {
        let before = earlier
            .and_then(|earlier| {
                earlier
                    .tallies
                    .iter()
                    .find(|tally| tally.name == tallied.name)
            })
            .map_or(0, |tally| tally.added);
        let suffix = format!("/{}", tallied.name);
        lines.push(line(&suffix, Measure::Count, tallied.added - before));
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
