//! What a phase recorded, aggregated in the bench's process as the recorder hands it each record ([`Aggregate`]): per span, by its name and group, how many slices, how long, what its thread took of the allocator and what its work added to each tally; per sample site, its observations; the peak the process held; and the spans still entered. No stream stands between the recorder and these figures.
//!
//! **The bench aggregates what its measurements read, and nothing more.** It is the one consumer that aggregates, so a figure here is one a measurement prints, and a question past them — self time, what a span retained, a slice's arguments — is asked of the trace a taking writes (`cargo xbench sit <MEASUREMENT> --profile <PATH>`), by Perfetto's readers.
//!
//! **A thread keeps a stack.** A slice begins and ends on its thread, and the slices of one thread nest, so each thread's records are read against its own stack, whatever other threads record between them. A call is a slice: a span entered twice is two, and one entered within itself is measured over each extent.
//!
//! **What the allocator counted is differenced over the slice.** A slice is charged what its own thread took while it was entered, the recorder's own work left out of the readings; where the allocator did not count, it reads no memory rather than memory of nought.

#[cfg(test)]
mod tests;

use {
    curios_profile::{Counts, Mark, Reading, Record, Sink, Tally, Value},
    std::{
        cmp::Reverse,
        collections::BTreeMap,
        sync::{Arc, Mutex},
        thread::ThreadId,
        time::Duration,
    },
};

/// What one recording aggregated, as it stood when it was read.
#[derive(Debug, Default)]
pub struct Profile {
    /// The spans' figures, ordered from greatest to least total time.
    pub summaries: Vec<Summary>,
    /// Sampled magnitudes ordered from greatest to least total, one entry per `curios_tracing::sample!` site that fired.
    pub samples: Vec<SampleSummary>,
    /// The most the process held above what it held where the phase began: the greatest peak any slice carried, less the baseline its aggregate reads above; `None` where the allocator did not count.
    pub peak: Option<usize>,
    /// The spans entered and not yet left: each thread's in turn, in the order the threads first recorded, and outermost first within each. Empty for a recording whose work returned.
    pub open: Vec<&'static str>,
}

/// What every slice of a span with one target, name and group added up to.
#[derive(Debug)]
pub struct Summary {
    /// The module that owns the span.
    pub target: &'static str,
    /// The span's name.
    pub name: &'static str,
    /// The value of the span's `group` field, for one that declared it.
    pub group: Option<String>,
    /// How many slices the row aggregates: a span entered twice is two.
    pub calls: u64,
    /// Sum of the time for which the spans were entered.
    pub total: Duration,
    /// What the allocator counted while the spans were entered, `None` where it did not count.
    pub memory: Option<Memory>,
    /// What the spans' work added to each tally the recording was handed, in the order it was handed them.
    pub tallies: Vec<Tallied>,
}

/// What a row's spans added to one tally, a count its program keeps for each thread (`Tally`), on their own thread.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Tallied {
    /// The name the tally was handed under.
    pub name: &'static str,
    /// What the spans' own thread added to it while they were entered.
    pub added: u64,
}

/// What the allocator counted over a row's spans, on their own thread.
#[derive(Debug, Clone, Copy, Default)]
pub struct Memory {
    /// Bytes taken while the spans were entered, whether or not later returned.
    pub allocated: u64,
    /// Trips through the allocator while the spans were entered.
    pub allocations: u64,
}

/// The distribution of one `curios_tracing::sample!` site's observations.
#[derive(Debug)]
pub struct SampleSummary {
    /// The module that recorded the observations.
    pub target: &'static str,
    /// The sample site's name.
    pub name: &'static str,
    /// How many observations were recorded.
    pub count: u64,
    /// Their sum, the total magnitude the site saw.
    pub total: u64,
    /// The largest observation.
    pub max: u64,
}

/// The sink a phase hands the recorder, and the handle what it aggregated is read through, while it records and once it has: its clones share one aggregation.
#[derive(Clone)]
pub struct Aggregate(Arc<Mutex<Aggregation>>);

impl Aggregate {
    /// An aggregate reading its peak above `baseline`, what [`peak_from_here`](curios_profile::peak_from_here) answered as its phase began, so the peak it reads is the phase's own.
    pub fn above(baseline: isize) -> Self {
        Self(Arc::new(Mutex::new(Aggregation {
            baseline,
            ..Aggregation::default()
        })))
    }

    /// What was aggregated up to now: every slice ended, every observation, the peak, and the spans entered and not yet left.
    pub fn profile(&self) -> Profile {
        self.0.lock().expect("the aggregation's lock").profile()
    }
}

impl Sink for Aggregate {
    fn opened(&mut self, _counted: bool, tallies: &'static [Tally]) {
        self.0.lock().expect("the aggregation's lock").tallies = tallies;
    }

    fn recorded(&mut self, record: &Record<'_>) {
        self.0
            .lock()
            .expect("the aggregation's lock")
            .recorded(record);
    }
}

/// The aggregation under way: the tallies the recording was handed, each thread's stack in the order the threads first recorded, each row's and each sample site's sums, and the peak, with the baseline it is read above.
#[derive(Default)]
struct Aggregation {
    tallies: &'static [Tally],
    threads: Vec<(ThreadId, Vec<Open>)>,
    spans: BTreeMap<(&'static str, &'static str, Option<String>), Spent>,
    samples: BTreeMap<(&'static str, &'static str), Observed>,
    baseline: isize,
    peak: Option<isize>,
}

/// A slice begun and not yet ended: its span, and when it began and with what readings.
struct Open {
    target: &'static str,
    name: &'static str,
    group: Option<String>,
    at: u64,
    counts: Option<Counts>,
    tallies: Vec<u64>,
}

/// One row's sums: its slices, their nanoseconds, what the allocator counted over them where it counted, and what they added to each tally, in the order the recording was handed them.
#[derive(Default)]
struct Spent {
    calls: u64,
    total: u64,
    memory: Option<Memory>,
    tallies: Vec<u64>,
}

/// One sample site's sums.
#[derive(Default)]
struct Observed {
    count: u64,
    total: u64,
    max: u64,
}

impl Aggregation {
    fn recorded(&mut self, record: &Record<'_>) {
        if let Some(counts) = record.counts {
            self.peak = Some(self.peak.map_or(counts.peak, |peak| peak.max(counts.peak)));
        }
        match record.mark {
            Mark::Begin => self.stack(record).push(Open {
                target: record.target,
                name: record.name,
                group: field(record.fields, "group").map(text),
                at: record.at,
                counts: record.counts,
                tallies: record.tallies.to_vec(),
            }),
            Mark::End => self.end(record),
            Mark::Instant => self.instant(record),
        }
    }

    /// The stack of the thread `record` is of, begun the first time it records.
    fn stack(&mut self, record: &Record<'_>) -> &mut Vec<Open> {
        let thread = record.thread.id();
        let place = match self.threads.iter().position(|(held, _)| *held == thread) {
            Some(place) => place,
            None => {
                self.threads.push((thread, Vec::new()));
                self.threads.len() - 1
            }
        };

        &mut self.threads[place].1
    }

    /// The innermost slice of the thread `record` is of ended: its extent and readings differenced and added to its row. An end with nothing begun on its thread ends a slice the recording does not hold, and is read as nothing.
    fn end(&mut self, record: &Record<'_>) {
        let Some(slice) = self.stack(record).pop() else {
            return;
        };
        let spent = self
            .spans
            .entry((slice.target, slice.name, slice.group))
            .or_default();
        spent.calls += 1;
        spent.total = spent
            .total
            .saturating_add(record.at.saturating_sub(slice.at));
        if let Some((began, ended)) = slice.counts.zip(record.counts) {
            let memory = spent.memory.get_or_insert_default();
            memory.allocated = memory
                .allocated
                .saturating_add(ended.allocated.saturating_sub(began.allocated));
            memory.allocations = memory
                .allocations
                .saturating_add(ended.allocations.saturating_sub(began.allocations));
        }
        spent.tallies.resize(slice.tallies.len(), 0);
        for ((sum, began), ended) in spent
            .tallies
            .iter_mut()
            .zip(&slice.tallies)
            .zip(record.tallies)
        {
            *sum = sum.saturating_add(ended.saturating_sub(*began));
        }
    }

    /// An instant: an observation where it carries a `value`, and nothing aggregated otherwise.
    fn instant(&mut self, record: &Record<'_>) {
        let Some(value) = field(record.fields, "value").and_then(magnitude) else {
            return;
        };
        let observed = self
            .samples
            .entry((record.target, record.name))
            .or_default();
        observed.count += 1;
        observed.total = observed.total.saturating_add(value);
        observed.max = observed.max.max(value);
    }

    fn profile(&self) -> Profile {
        let mut summaries = self
            .spans
            .iter()
            .map(|((target, name, group), spent)| Summary {
                target,
                name,
                group: group.clone(),
                calls: spent.calls,
                total: Duration::from_nanos(spent.total),
                memory: spent.memory,
                tallies: self
                    .tallies
                    .iter()
                    .zip(&spent.tallies)
                    .map(|(tally, &added)| Tallied {
                        name: tally.name,
                        added,
                    })
                    .collect(),
            })
            .collect::<Vec<_>>();
        // Stable, so rows of one total keep the order of their target, name and group.
        summaries.sort_by_key(|summary| Reverse(summary.total));
        let mut samples = self
            .samples
            .iter()
            .map(|(&(target, name), observed)| SampleSummary {
                target,
                name,
                count: observed.count,
                total: observed.total,
                max: observed.max,
            })
            .collect::<Vec<_>>();
        samples.sort_by_key(|sample| Reverse(sample.total));

        Profile {
            summaries,
            samples,
            peak: self.peak.map(|peak| {
                usize::try_from(peak - self.baseline)
                    .expect("a peak stands at or above where it was started over")
            }),
            open: self
                .threads
                .iter()
                .flat_map(|(_, stack)| stack.iter().map(|slice| slice.name))
                .collect(),
        }
    }
}

/// The reading of the field `name` among `fields`, where one is.
fn field<'a>(fields: &'a [Value], name: &str) -> Option<&'a Reading> {
    fields
        .iter()
        .find(|value| value.name == name)
        .map(|value| &value.reading)
}

/// A reading as its text, which a group is aggregated under whatever type it was recorded as.
fn text(reading: &Reading) -> String {
    match reading {
        Reading::Bool(value) => value.to_string(),
        Reading::Unsigned(value) => value.to_string(),
        Reading::Signed(value) => value.to_string(),
        Reading::Text(text) => text.clone(),
    }
}

/// A reading as a magnitude, a count no less than nought, where it is one: a number recorded unsigned, as `curios_tracing::sample!` records every value. A signed reading is none, as a `Bool` and a text are none: one below nought has no magnitude to add.
fn magnitude(reading: &Reading) -> Option<u64> {
    match reading {
        Reading::Unsigned(value) => Some(*value),
        Reading::Signed(_) | Reading::Bool(_) | Reading::Text(_) => None,
    }
}
