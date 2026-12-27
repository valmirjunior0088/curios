//! The record stream: [`trace`] runs a closure under a recorder that hands a [`Sink`] one [`Record`] a span boundary and a sample, as it happens. The recorder keeps what every consumer shares — the values written onto a span, and at each boundary the allocator's and the tallies' readings, its own work left out of them — and the sink keeps what its consumer makes of a record: the [`Perfetto`] writer writes Perfetto's trace, one packet a record, so a run that never returns, or dies, still leaves a whole prefix of what it did on disk, and a measurement's own sink aggregates in its process.
//!
//! Nothing is aggregated here. A packet is what the callback had in hand — a timestamp, the names it interns, a span's fields and the allocator's readings — and every statistic is a consumer's to recompute. `README.md` states why the library emits records and leaves aggregation to a consumer; what follows is what a reader of the file needs to know.
//!
//! **A sequence a thread, as Perfetto's own writer keeps one.** The process's packet sequence describes the process and, where the allocator counts, its two gauges. Each thread opens a sequence of its own the first time it records. Its first packet clears the sequence's state, declares an incremental clock, and states as defaults what every later packet of it shares: its thread's track and the counter tracks its slices read. So every later packet is stamped with the step since the one before it and names neither its track nor its counters. Names and strings are interned on the sequence that uses them. A thread's spans are slices on its track, begun where the span is entered and ended where it is exited, which nest because a thread's spans do. Every packet is written behind one lock, into one stream.
//!
//! **The allocator's readings ride each slice.** Where the counting allocator counts (`CountingAllocator`), each slice's beginning and end carries four readings as extra counter values. Two are its thread's allocated bytes and allocations, counters of the thread written as steps on its sequence, as Perfetto writes a thread's time. The other two are the process's live bytes and peak, gauges every sequence reads, so each is written whole. Where it does not count, no counter track is described and no reading carried.
//!
//! **A count its program hands it rides each slice too.** A program hands the recorder the counts it keeps for each thread, each a [`Tally`] — the look count `curios-core` keeps among them, which this crate cannot name — and each slice carries a reading of each after the allocator's, a counter of the thread written as steps on its sequence as the allocator's two are, whether or not the allocator counts.
//!
//! **No slice is charged the recorder's own work.** Every callback the recorder answers allocates — a span's fields kept, a name interned, a packet built — on the thread of the span it records, inside whatever span that thread has entered. So each callback counts apart what it took, and a slice reads its thread's two counts less what was counted apart: a span is charged what the work inside it took, however many spans and samples the recorder wrote there.
//!
//! **What a span concluded ends its slice.** A value recorded onto a span while a slice of it is open is written on that slice's end, which Perfetto's reader merges into the slice's arguments as it merges its beginning's: so a judgment's outcome, known only once its rule returns, is held by the slice it was reached in. One recorded while no slice of it is open is written on every slice it is entered as after.
//!
//! **A link is a flow.** The flows out of a judgment (`curios_tracing::Held::flow_out`) are no argument: its slice's end opens a flow of each, and the flow a judgment is opened with (`curios_tracing::Opening::flow_in`) is ended where its slice begins, so Perfetto's reader draws each link from the slice it leaves to the one it enters, and its `flow` table holds the pair. A flow leaves a slice only at its end, where every link made inside it is known, and enters one only at its beginning.
//!
//! **A run's costs or one declaration's judgments, never both.** [`Recorded`] says which sites a recorder takes: under [`Recorded::Costs`] every span and sample but a judgment's, the allocator's readings and the tallies riding each slice, and under [`Recorded::Judgments`] the slices holding a question alone, nothing counted. A judgment writes its question, which a cost measured around it would count, and a run's every span would bury one declaration's tree, so neither is recorded into the other's stream.
//!
//! **A stream is a whole prefix of its run.** Each packet is flushed as it is written, so a run that is killed has filed all it did up to its last whole packet; and the first write that fails ends the stream, the run going on, so a disk that filled leaves a file read the same way, never one with packets missing from its middle. What the write failed with is kept for whoever asked for the trace to tell ([`Perfetto::cut`]), since the file alone reads as a killed run's.

use {
    crate::{
        allocator_counts, begin_counting, end_counting, live_bytes, peak_bytes,
        perfetto::{
            BuiltinClock, ClockSnapshot, CounterDescriptor, DebugAnnotation, DebugAnnotationName,
            EventCategory, EventName, InternedData, InternedString, ProcessDescriptor,
            ThreadDescriptor, Trace, TracePacket, TracePacketDefaults, TrackDescriptor, TrackEvent,
            TrackEventDefaults, clock_snapshot, counter_descriptor, debug_annotation, trace_packet,
            track_descriptor, track_event,
        },
        thread_allocated_bytes, thread_allocation_count,
    },
    curios_tracing::{Instrument, Origin, Reading, Value, Values, Written},
    prost::Message,
    std::{
        cell::Cell,
        collections::{HashMap, hash_map::Entry},
        fmt,
        fs::{self, File},
        io::{self, Write},
        mem,
        panic::{self, AssertUnwindSafe},
        path::PathBuf,
        process,
        sync::{Arc, Mutex, OnceLock},
        thread::{self, Thread, ThreadId},
        time::Instant,
    },
};

/// The process's packet sequence; each thread's takes an id after it, in the order the threads first record.
const PROCESS_SEQUENCE: u32 = 1;

/// The process's track, which every other track hangs from.
const PROCESS_TRACK: u64 = 1;

/// The tracks of the process's two gauges.
const LIVE_TRACK: u64 = 2;
const PEAK_TRACK: u64 = 3;

/// The first thread's track. Each thread takes [`TRACKS_A_THREAD`] ids and one for each [`Tally`] its recorder was handed, in the order the threads first record: its own track's, its two counters', then each tally's.
const FIRST_THREAD_TRACK: u64 = 16;
const TRACKS_A_THREAD: u64 = 3;

/// The clock a thread's sequence stamps its packets on, each a step from the one before: an id in the range Perfetto keeps for a sequence's own clocks, 64 to 127.
const STEP_CLOCK: u32 = 64;

/// What a counter track of a stream counts, by the name its descriptor gives it: the one statement of those names, which the reader tells the readings apart by.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Counter {
    /// Bytes a thread took while counting, each reallocation's growth once.
    Allocated,
    /// Trips a thread made through the allocator while counting.
    Allocations,
    /// Bytes the process holds, counted from where counting began.
    Live,
    /// The greatest the process held while counting.
    Peak,
}

impl Counter {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Allocated => "allocated bytes",
            Self::Allocations => "allocations",
            Self::Live => "live bytes",
            Self::Peak => "peak bytes",
        }
    }

    /// The counter's track, `uuid` under `parent`: a thread's counter written as steps, the process's whole.
    fn track(self, uuid: u64, parent: u64) -> TrackDescriptor {
        let unit = match self {
            Self::Allocations => counter_descriptor::Unit::Count,
            Self::Allocated | Self::Live | Self::Peak => counter_descriptor::Unit::SizeBytes,
        };

        TrackDescriptor {
            uuid: Some(uuid),
            parent_uuid: Some(parent),
            static_or_dynamic_name: Some(track_descriptor::StaticOrDynamicName::Name(
                self.name().to_string(),
            )),
            counter: Some(CounterDescriptor {
                unit: Some(unit as i32),
                is_incremental: matches!(self, Self::Allocated | Self::Allocations).then_some(true),
            }),
            ..TrackDescriptor::default()
        }
    }
}

/// A count its program keeps for each thread, handed to the recorder, which reads it at every span boundary as it reads the allocator's: what a span's work added to it is the difference of its slice's two readings.
///
/// The count is its program's because what it counts is a crate this one names nothing of: `curios-core`'s look count is read where a program reaches both, and handed to [`trace`] and [`install`] in [`Recorded::Costs`], an argument at the call site as the sink is.
#[derive(Debug, Clone, Copy)]
pub struct Tally {
    /// What its counter track is named and a reader reads it by: no two tallies a recorder is handed share one, nor any of the allocator's counter tracks.
    pub name: &'static str,
    /// The count as it stands on the calling thread, never decreasing.
    pub read: fn() -> u64,
}

impl Tally {
    /// The tally's track, `uuid` under its thread's `parent`: a count of the thread written as steps.
    fn track(self, uuid: u64, parent: u64) -> TrackDescriptor {
        TrackDescriptor {
            uuid: Some(uuid),
            parent_uuid: Some(parent),
            static_or_dynamic_name: Some(track_descriptor::StaticOrDynamicName::Name(
                self.name.to_string(),
            )),
            counter: Some(CounterDescriptor {
                unit: Some(counter_descriptor::Unit::Count as i32),
                is_incremental: Some(true),
            }),
            ..TrackDescriptor::default()
        }
    }
}

/// Where the [`Perfetto`] writer writes its trace.
pub enum Destination {
    /// A writer its caller holds: standard output, or a buffer a caller decodes in the same process.
    Stream(Box<dyn Write + Send>),
    /// The file at this path, made with the directories that lead to it and started over where one stands.
    File(PathBuf),
}

/// What a recorder records: a run's costs or one declaration's judgments, never both.
#[derive(Clone, Copy)]
pub enum Recorded {
    /// Every span and sample but a judgment's: the allocator's readings ride each slice where it counts, and each of these tallies beside them.
    Costs(&'static [Tally]),
    /// The judgments alone (`curios_tracing::judged!`), nothing counted.
    Judgments,
}

impl Recorded {
    /// Whether the sites of `instrument` are recorded: a judgment's under [`Recorded::Judgments`], every other under [`Recorded::Costs`].
    fn takes(self, instrument: Instrument) -> bool {
        (instrument == Instrument::Judgment) == matches!(self, Recorded::Judgments)
    }

    /// Whether the recording reads what the allocator counts: a run's costs do, a judgment's slice carries no reading.
    fn counts(self) -> bool {
        matches!(self, Recorded::Costs(_))
    }

    /// The tallies each slice carries: those handed with a run's costs, and none with a judgment.
    fn tallies(self) -> &'static [Tally] {
        match self {
            Recorded::Costs(tallies) => tallies,
            Recorded::Judgments => &[],
        }
    }
}

/// Run `operation` with a recorder on the current thread, recording what `recorded` says and handing each record to `sink`.
///
/// Recording a run's costs, the allocator counts for as long as `operation` runs, and stops however it ends: a panic passes on through, once counting has stopped.
pub fn trace<T>(sink: impl Sink + 'static, recorded: Recorded, operation: impl FnOnce() -> T) -> T {
    let recorder = Recorder::begun(Box::new(sink), recorded);
    let ended = panic::catch_unwind(AssertUnwindSafe(|| {
        curios_tracing::heard_by(recorder, operation)
    }));
    if recorded.counts() {
        end_counting();
    }

    match ended {
        Ok(result) => result,
        Err(payload) => panic::resume_unwind(payload),
    }
}

/// Record what `recorded` says of this process, for a binary with no closure to wrap.
///
/// [`trace`] scopes a capture to one operation, which is what the bench and a test want: they measure a compilation they call themselves. A *binary* has no such closure — the work is whatever subcommand the arguments selected — so this installs the same recorder as the process-global default and lets the whole invocation be the scope.
///
/// The two compose rather than compete. A recorder installed for the process is heard only where no recorder is set for the thread, so a [`trace`] on any thread still overrides this for the duration of its closure, and the callers that need a scoped capture keep it.
///
/// Configuration is still in code: the caller's argument decides that this is called at all, and the [`Sink`] and the [`Recorded`] it names decide where it writes and what rides each slice. None is readable from the environment, so there is no second specification to disagree with the first. Once one recording a run's costs is installed, the allocator counts for the rest of the process.
pub fn install(sink: impl Sink + 'static, recorded: Recorded) -> io::Result<()> {
    let recorder = Recorder::begun(Box::new(sink), recorded);
    curios_tracing::install(recorder).map_err(io::Error::other)
}

struct Recorder {
    recorded: Recorded,
    recording: Mutex<Recording>,
}

impl Recorder {
    /// A recorder of `recorded` handing its records to `sink`, the allocator counting from now where the recording reads what it counts.
    fn begun(sink: Box<dyn Sink>, recorded: Recorded) -> Self {
        let counted = recorded.counts() && {
            begin_counting();
            allocator_counts()
        };

        Self::new(sink, recorded, counted)
    }

    /// A recorder of `recorded` handing its records to `sink`, carrying the allocator's readings where `counted`.
    fn new(sink: Box<dyn Sink>, recorded: Recorded, counted: bool) -> Self {
        Self {
            recorded,
            recording: Mutex::new(Recording::opened(sink, counted, recorded.tallies())),
        }
    }

    fn recording(&self) -> std::sync::MutexGuard<'_, Recording> {
        self.recording.lock().expect("profiling recording lock")
    }
}

impl curios_tracing::Recorder for Recorder {
    fn hears(&self, instrument: Instrument) -> bool {
        self.recorded.takes(instrument)
    }

    fn created(&self, id: u64, origin: Origin, values: Values<'_>) {
        let written = values.read();
        self.recording().created(id, origin, written);
    }

    fn recorded(&self, id: u64, values: Values<'_>) {
        let written = values.read();
        self.recording().recorded(id, written);
    }

    fn entered(&self, id: u64) {
        self.recording().boundary(id, Mark::Begin);
    }

    fn exited(&self, id: u64) {
        self.recording().boundary(id, Mark::End);
    }

    fn closed(&self, id: u64) {
        // Read under the lock and stopped on past it: a panic under it would poison it for the slices the unwinding ends.
        let closing = self.recording().closed(id);
        match closing {
            Closing::Written => {}
            Closing::Unwritten(origin) => panic!(
                "what is recorded onto a span is written by a slice of it, open then or begun after: the span `{}` of `{}` closes holding a value or a flow no slice wrote",
                origin.name, origin.target
            ),
            Closing::Unheard => {
                panic!("a span is heard of only between its creation and its close")
            }
        }
    }

    fn sampled(&self, origin: Origin, values: Values<'_>) {
        let written = values.read();
        self.recording().sampled(origin, &written.values);
    }

    fn own<T>(&self, callback: impl FnOnce() -> T) -> T {
        unheard(callback)
    }
}

thread_local! {
    /// Bytes the recorder took for itself on this thread, as its allocator count reads them: what its callbacks allocated. Initialized as a constant with no destructor, as the allocator's own counts are, so reading it never allocates.
    static UNHEARD_ALLOCATED: Cell<u64> = const { Cell::new(0) };
    /// Trips the recorder made through the allocator for itself on this thread.
    static UNHEARD_ALLOCATIONS: Cell<u64> = const { Cell::new(0) };
}

/// Run one of the recorder's callbacks, with what `curios-tracing` keeps for it, counting apart what it takes from the allocator as the recorder's own, which [`Counts::now`] leaves out of every slice's readings.
fn unheard<T>(callback: impl FnOnce() -> T) -> T {
    let bytes = thread_allocated_bytes();
    let trips = thread_allocation_count();
    let answer = callback();
    UNHEARD_ALLOCATED.with(|own| own.set(own.get() + (thread_allocated_bytes() - bytes)));
    UNHEARD_ALLOCATIONS.with(|own| own.set(own.get() + (thread_allocation_count() - trips)));

    answer
}

/// What a span was created with, kept until it closes and written on each slice it is entered as: its site, whose name and target are interned on the sequence of the thread that enters it, its values and the flows its slices end where they begin; how many of its slices are open, what was recorded onto it while one was, which ends the slice, and the flows the next slice's end opens.
struct Created {
    origin: Origin,
    fields: Vec<Value>,
    flows_in: Vec<u64>,
    /// How many of `fields` and `flows_in` no slice has carried yet: those the span was created with or took since its last slice began, which its next one writes.
    unbegun: usize,
    entered: usize,
    ending: Vec<Value>,
    flows_out: Vec<u64>,
}

/// What a recorder hands its sink: one [`Record`] at each span boundary and sample, on the thread recording it, behind the recorder's one lock. Where the records go, and what is made of them, is the sink's; reading them is the recorder's, the same for every sink.
pub trait Sink: Send {
    /// The recording begun, at time nought: the allocator's readings ride each slice after it where `counted`, and a reading of each of `tallies` beside them, in that order.
    fn opened(&mut self, counted: bool, tallies: &'static [Tally]);

    /// One record, handed on the thread it is of.
    fn recorded(&mut self, record: &Record<'_>);
}

/// Two sinks handed every record, the first before the second: what a caller that both writes a stream and reads its own figures sets.
impl<A: Sink, B: Sink> Sink for (A, B) {
    fn opened(&mut self, counted: bool, tallies: &'static [Tally]) {
        self.0.opened(counted, tallies);
        self.1.opened(counted, tallies);
    }

    fn recorded(&mut self, record: &Record<'_>) {
        self.0.recorded(record);
        self.1.recorded(record);
    }
}

/// What a record marks on its thread's track.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mark {
    /// A span entered: a slice begun.
    Begin,
    /// A span exited: the slice begun last on the thread, ended.
    End,
    /// A sample: an instant carrying its magnitude as `curios_tracing::VALUE` (`curios_tracing::sample!`).
    Instant,
}

/// One span boundary or sample, as the recorder read it on the thread it is of.
#[derive(Debug)]
pub struct Record<'a> {
    pub mark: Mark,
    /// The thread it is of, whose track it marks: a thread's records are handed on it, in the order they happened.
    pub thread: &'a Thread,
    /// Nanoseconds since the recording opened, read behind the recorder's lock, so each thread's records are in time order.
    pub at: u64,
    /// The span's or the sample's name, and its target, the module that owns it.
    pub name: &'static str,
    pub target: &'static str,
    /// What a slice's beginning carries: the span's values, with what was recorded onto it while none of its slices was open; what its end carries: what was recorded onto it while this one was, what its work concluded; and a sample's magnitude. The flows are none of them: they are [`Record::flows`].
    pub fields: &'a [Value],
    /// The flows a slice's beginning ends, the one its judgment was opened with, and those its end opens, each drawn out of it since the slice before ended, by their ids; none on an instant.
    pub flows: &'a [u64],
    /// The allocator's readings, where it counts; none on an instant.
    pub counts: Option<Counts>,
    /// A reading of each tally, in the order the recorder was handed them; none on an instant.
    pub tallies: &'a [u64],
}

/// The open recording: when it opened, whether the allocator counts, the tallies it was handed, each live span, and the sink it hands each record.
struct Recording {
    opened: Instant,
    counted: bool,
    tallies: &'static [Tally],
    spans: HashMap<u64, Created>,
    sink: Box<dyn Sink>,
}

/// How a span's close found it.
enum Closing {
    /// Every value and every flow recorded onto it was written by a slice of it.
    Written,
    /// It holds a value or a flow no slice of it wrote: the span's site.
    Unwritten(Origin),
    /// No span of that number is live, where a span is heard of only between its creation and its close.
    Unheard,
}

impl Recording {
    /// A recording opened now, its sink told so.
    fn opened(mut sink: Box<dyn Sink>, counted: bool, tallies: &'static [Tally]) -> Self {
        sink.opened(counted, tallies);

        Self {
            opened: Instant::now(),
            counted,
            tallies,
            spans: HashMap::new(),
            sink,
        }
    }

    /// Nanoseconds since the recording opened: the time of what is recorded now, taken behind the lock so each thread's records are in time order.
    fn now(&self) -> u64 {
        u64::try_from(self.opened.elapsed().as_nanos())
            .expect("a recording ends within 584 years of opening, the nanoseconds a u64 counts")
    }

    fn created(&mut self, id: u64, origin: Origin, written: Written) {
        self.spans.insert(
            id,
            Created {
                origin,
                unbegun: written.values.len() + written.flows_in.len(),
                fields: written.values,
                flows_in: written.flows_in,
                entered: 0,
                ending: Vec::new(),
                flows_out: written.flows_out,
            },
        );
    }

    /// The span numbered `id`, which the recording holds from its creation until it closes: `curios-tracing` tells a recorder of a span only between the two.
    fn span(&mut self, id: u64) -> &mut Created {
        self.spans
            .get_mut(&id)
            .expect("a span is heard of only between its creation and its close")
    }

    /// What was recorded onto a live span after its creation: a value, while a slice of it is open, handed where that slice ends, as what its work concluded, and otherwise on every slice it is entered as from here on; a flow out of it opened where its next slice ends.
    fn recorded(&mut self, id: u64, written: Written) {
        let span = self.span(id);
        span.unbegun += written.flows_in.len();
        match span.entered {
            0 => {
                span.unbegun += written.values.len();
                span.fields.extend(written.values);
            }
            _ => span.ending.extend(written.values),
        }
        span.flows_in.extend(written.flows_in);
        span.flows_out.extend(written.flows_out);
    }

    /// Forget the span numbered `id`, which closes, answering how the close found it.
    fn closed(&mut self, id: u64) -> Closing {
        let Some(span) = self.spans.remove(&id) else {
            return Closing::Unheard;
        };

        match span.unbegun == 0 && span.ending.is_empty() && span.flows_out.is_empty() {
            true => Closing::Written,
            false => Closing::Unwritten(span.origin),
        }
    }

    /// A span entered or exited: a slice begun or ended on the thread's track, the allocator's readings beside it where it counts, and each tally's.
    fn boundary(&mut self, id: u64, mark: Mark) {
        // Read before anything of the record is built: what building it takes is counted apart as the recorder's once this callback returns, so a reading taken after would charge it to the slice.
        let counts = self.counted.then(Counts::now);
        let tallied = self
            .tallies
            .iter()
            .map(|tally| (tally.read)())
            .collect::<Vec<_>>();
        let span = self.span(id);
        let origin = span.origin;
        let (fields, flows) = match mark {
            Mark::Begin => {
                span.entered += 1;
                span.unbegun = 0;
                (span.fields.clone(), span.flows_in.clone())
            }
            _ => {
                span.entered = span
                    .entered
                    .checked_sub(1)
                    .expect("a span is exited only while a slice of it is entered");
                (mem::take(&mut span.ending), mem::take(&mut span.flows_out))
            }
        };
        let at = self.now();
        self.sink.recorded(&Record {
            mark,
            thread: &thread::current(),
            at,
            name: origin.name,
            target: origin.target,
            fields: &fields,
            flows: &flows,
            counts,
            tallies: &tallied,
        });
    }

    /// A sample: an instant on the thread's track, carrying what its site wrote, its magnitude.
    fn sampled(&mut self, origin: Origin, fields: &[Value]) {
        let at = self.now();
        self.sink.recorded(&Record {
            mark: Mark::Instant,
            thread: &thread::current(),
            at,
            name: origin.name,
            target: origin.target,
            fields,
            flows: &[],
            counts: None,
            tallies: &[],
        });
    }
}

/// The allocator's counts as one slice carries them: its thread's bytes taken and trips through the allocator, less what the recorder took for itself on it, and the process's live bytes, counted from where counting began, and their peak, from there or from where it was last started over ([`peak_from_here`](crate::peak_from_here)).
#[derive(Debug, Clone, Copy)]
pub struct Counts {
    pub allocated: u64,
    pub allocations: u64,
    pub live: isize,
    pub peak: isize,
}

impl Counts {
    /// The counts as they stand, the thread's two less what the recorder took for itself on it ([`unheard`]).
    fn now() -> Self {
        Self {
            allocated: thread_allocated_bytes() - UNHEARD_ALLOCATED.with(Cell::get),
            allocations: thread_allocation_count() - UNHEARD_ALLOCATIONS.with(Cell::get),
            live: live_bytes(),
            peak: peak_bytes(),
        }
    }
}

/// The sink writing Perfetto's trace to a [`Destination`], one packet a record, each on disk before the step after it runs: where its packets go, whether the allocator counts, the tallies it was handed, and each thread's sequence.
pub struct Perfetto {
    out: Out,
    /// The process's id as a descriptor holds one, read where the sink opens.
    process: i32,
    counted: bool,
    tallies: &'static [Tally],
    threads: HashMap<ThreadId, Sequence>,
}

impl Perfetto {
    /// A writer of the trace to `destination`, refused where the destination does not open: a file that cannot be made is worth refusing, because a caller asked for a trace and would otherwise get a silent compile. A write that fails *after* that ends the stream rather than raising — a span callback has no caller to return to, and taking a compilation down because a disk filled would be a worse failure than losing the rest of a measurement. Its caller tells of it once the run is over ([`Perfetto::cut`]).
    pub fn new(destination: Destination) -> io::Result<Self> {
        let writer: Box<dyn Write + Send> = match destination {
            Destination::Stream(writer) => writer,
            Destination::File(path) => {
                // The directory is made here rather than by each caller, so a caller naming a path, as `--profile` does, need not know which of its components exist.
                if let Some(parent) = path.parent() {
                    fs::create_dir_all(parent)?;
                }

                Box::new(File::create(&path)?)
            }
        };

        // Read once, here, where a refusal has somewhere to go: an id the system hands out past what a descriptor holds is the machine's doing, and no number stands in for it.
        let process = i32::try_from(process::id()).map_err(|_| {
            io::Error::other(format!(
                "the process's id, {}, is past what a trace's descriptor holds",
                process::id()
            ))
        })?;

        Ok(Self {
            out: Out {
                writer: Some(writer),
                cut: Arc::default(),
            },
            process,
            counted: false,
            tallies: &[],
            threads: HashMap::new(),
        })
    }

    /// What the write that ended the stream failed with, and nothing while every packet is written: taken before the sink is handed to a recorder, and read once the run is over.
    pub fn cut(&self) -> Arc<OnceLock<io::Error>> {
        Arc::clone(&self.out.cut)
    }

    /// The sequence of `thread`, opened the first time it records.
    fn sequence(&mut self, thread: &Thread, now: u64) -> &mut Sequence {
        let index = self.threads.len() as u64;
        match self.threads.entry(thread.id()) {
            Entry::Occupied(open) => open.into_mut(),
            Entry::Vacant(first) => first.insert(Sequence::opened(
                &mut self.out,
                self.process,
                self.counted,
                self.tallies,
                index,
                thread.name(),
                now,
            )),
        }
    }
}

impl Sink for Perfetto {
    /// The process's sequence: a packet clearing its state and describing the process, then the process's gauges where the allocator counts, each stamped whole.
    fn opened(&mut self, counted: bool, tallies: &'static [Tally]) {
        self.counted = counted;
        self.tallies = tallies;
        let process = TrackDescriptor {
            uuid: Some(PROCESS_TRACK),
            process: Some(ProcessDescriptor {
                pid: Some(self.process),
                process_name: None,
            }),
            ..TrackDescriptor::default()
        };
        self.out.put(TracePacket {
            timestamp: Some(0),
            optional_trusted_packet_sequence_id: Some(sequenced(PROCESS_SEQUENCE)),
            first_packet_on_sequence: Some(true),
            sequence_flags: Some(trace_packet::SequenceFlags::SeqIncrementalStateCleared as u32),
            data: Some(trace_packet::Data::TrackDescriptor(process)),
            ..TracePacket::default()
        });

        if counted {
            for (uuid, counter) in [(LIVE_TRACK, Counter::Live), (PEAK_TRACK, Counter::Peak)] {
                self.out.put(TracePacket {
                    timestamp: Some(0),
                    optional_trusted_packet_sequence_id: Some(sequenced(PROCESS_SEQUENCE)),
                    data: Some(trace_packet::Data::TrackDescriptor(
                        counter.track(uuid, PROCESS_TRACK),
                    )),
                    ..TracePacket::default()
                });
            }
        }
    }

    /// A slice begun or ended, or an instant, on the thread's track, its fields as annotations, a slice's readings as extra counter values — the allocator's where it counts, then each tally's — and its flows: those its beginning ends, and those its end opens.
    fn recorded(&mut self, record: &Record<'_>) {
        let kind = match record.mark {
            Mark::Begin => track_event::Type::SliceBegin,
            Mark::End => track_event::Type::SliceEnd,
            Mark::Instant => track_event::Type::Instant,
        };
        let sequence = self.sequence(record.thread, record.at);
        let mut interned = InternedData::default();
        let event = TrackEvent {
            r#type: Some(kind as i32),
            ..sequence.event(record.name, record.target, record.fields, &mut interned)
        };
        let mut extra_counter_values = record
            .counts
            .map_or_else(Vec::new, |counts| sequence.carried(counts));
        extra_counter_values.extend(sequence.tallied(record.tallies));
        let (flow_ids, terminating_flow_ids) = match record.mark {
            Mark::Begin => (Vec::new(), record.flows.to_vec()),
            Mark::End => (record.flows.to_vec(), Vec::new()),
            Mark::Instant => (Vec::new(), Vec::new()),
        };
        let packet = sequence.packet(
            record.at,
            interned,
            trace_packet::Data::TrackEvent(TrackEvent {
                extra_counter_values,
                flow_ids,
                terminating_flow_ids,
                ..event
            }),
        );
        self.out.put(packet);
    }
}

/// A thread's packet sequence: its id, the strings interned on it, the time its last packet was stamped at, and its thread's counts and tallies as its last slice carried them.
struct Sequence {
    id: u32,
    names: Interned,
    categories: Interned,
    annotation_names: Interned,
    strings: Interned,
    stamped: u64,
    allocated: u64,
    allocations: u64,
    /// Each tally, in the order the recorder was handed them.
    tallies: Vec<u64>,
}

impl Sequence {
    /// The sequence of the `index`th thread to record, named `name`. Its first packet clears its state, declares its clock beside the stream's and states its defaults; its track, its counters where the allocator counts, and each tally's counter are described after it.
    fn opened(
        out: &mut Out,
        process: i32,
        counted: bool,
        tallies: &[Tally],
        index: u64,
        name: Option<&str>,
        now: u64,
    ) -> Self {
        let track = FIRST_THREAD_TRACK + index * (TRACKS_A_THREAD + tallies.len() as u64);
        let counters = [
            (track + 1, Counter::Allocated),
            (track + 2, Counter::Allocations),
        ];
        let tallied = (0..tallies.len() as u64)
            .map(|place| track + TRACKS_A_THREAD + place)
            .collect::<Vec<_>>();
        let mut sequence = Self {
            id: PROCESS_SEQUENCE + 1 + thread_number::<u32>(index),
            names: Interned::default(),
            categories: Interned::default(),
            annotation_names: Interned::default(),
            strings: Interned::default(),
            stamped: now,
            allocated: 0,
            allocations: 0,
            tallies: vec![0; tallies.len()],
        };
        let mut read = match counted {
            true => vec![track + 1, track + 2, LIVE_TRACK, PEAK_TRACK],
            false => Vec::new(),
        };
        read.extend(&tallied);
        let stream = BuiltinClock::Boottime as u32;
        out.put(TracePacket {
            timestamp: Some(now),
            timestamp_clock_id: Some(stream),
            optional_trusted_packet_sequence_id: Some(sequenced(sequence.id)),
            first_packet_on_sequence: Some(true),
            sequence_flags: Some(trace_packet::SequenceFlags::SeqIncrementalStateCleared as u32),
            trace_packet_defaults: Some(TracePacketDefaults {
                timestamp_clock_id: Some(STEP_CLOCK),
                track_event_defaults: Some(TrackEventDefaults {
                    track_uuid: Some(track),
                    extra_counter_track_uuids: read,
                }),
            }),
            data: Some(trace_packet::Data::ClockSnapshot(ClockSnapshot {
                clocks: vec![
                    clock_snapshot::Clock {
                        clock_id: Some(stream),
                        timestamp: Some(now),
                        is_incremental: None,
                    },
                    clock_snapshot::Clock {
                        clock_id: Some(STEP_CLOCK),
                        timestamp: Some(now),
                        is_incremental: Some(true),
                    },
                ],
            })),
            ..TracePacket::default()
        });

        let described = TrackDescriptor {
            uuid: Some(track),
            parent_uuid: Some(PROCESS_TRACK),
            thread: Some(ThreadDescriptor {
                pid: Some(process),
                // Numbered by the recorder rather than asked of the system, which names a thread differently on each: a track needs a number no other thread of the stream has.
                tid: Some(thread_number::<i64>(index) + 1),
                thread_name: name.map(str::to_string),
            }),
            ..TrackDescriptor::default()
        };
        out.put(sequence.packet(
            now,
            InternedData::default(),
            trace_packet::Data::TrackDescriptor(described),
        ));
        if counted {
            for (uuid, counter) in counters {
                out.put(sequence.packet(
                    now,
                    InternedData::default(),
                    trace_packet::Data::TrackDescriptor(counter.track(uuid, track)),
                ));
            }
        }
        for (&uuid, tally) in tallied.iter().zip(tallies) {
            out.put(sequence.packet(
                now,
                InternedData::default(),
                trace_packet::Data::TrackDescriptor(tally.track(uuid, track)),
            ));
        }

        sequence
    }

    /// A packet of this sequence stamped `now`, as the step since the one before it, carrying `data` and what was interned for it for the first time.
    fn packet(
        &mut self,
        now: u64,
        interned: InternedData,
        data: trace_packet::Data,
    ) -> TracePacket {
        let step = now - self.stamped;
        self.stamped = now;

        TracePacket {
            timestamp: Some(step),
            optional_trusted_packet_sequence_id: Some(sequenced(self.id)),
            sequence_flags: Some(trace_packet::SequenceFlags::SeqNeedsIncrementalState as u32),
            interned_data: (interned != InternedData::default()).then_some(interned),
            data: Some(data),
            ..TracePacket::default()
        }
    }

    /// An event named `name` of `target` carrying `fields`, its name, target, annotation names and string values interned on this sequence, what is interned for the first time added to `interned`.
    fn event(
        &mut self,
        name: &str,
        target: &str,
        fields: &[Value],
        interned: &mut InternedData,
    ) -> TrackEvent {
        let name = self.names.id(name, |iid, name| {
            interned.event_names.push(EventName {
                iid: Some(iid),
                name: Some(name.to_string()),
            });
        });
        let category = self.categories.id(target, |iid, name| {
            interned.event_categories.push(EventCategory {
                iid: Some(iid),
                name: Some(name.to_string()),
            });
        });
        let debug_annotations = fields
            .iter()
            .map(|field| {
                let name = self.annotation_names.id(field.name, |iid, name| {
                    interned.debug_annotation_names.push(DebugAnnotationName {
                        iid: Some(iid),
                        name: Some(name.to_string()),
                    });
                });
                let value = match &field.reading {
                    Reading::Bool(value) => debug_annotation::Value::BoolValue(*value),
                    Reading::Unsigned(value) => debug_annotation::Value::UintValue(*value),
                    Reading::Text(text) => debug_annotation::Value::StringValueIid(
                        self.strings.id(text, |iid, text| {
                            interned
                                .debug_annotation_string_values
                                .push(InternedString {
                                    iid: Some(iid),
                                    str: Some(text.as_bytes().to_vec()),
                                });
                        }),
                    ),
                };

                DebugAnnotation {
                    name_field: Some(debug_annotation::NameField::NameIid(name)),
                    value: Some(value),
                }
            })
            .collect();

        TrackEvent {
            name_field: Some(track_event::NameField::NameIid(name)),
            category_iids: vec![category],
            debug_annotations,
            ..TrackEvent::default()
        }
    }

    /// `counts` in the order this sequence's defaults name their tracks: the thread's two as steps from what its last slice carried, which only grow, and the process's two whole.
    fn carried(&mut self, counts: Counts) -> Vec<i64> {
        let allocated = counts.allocated - self.allocated;
        let allocations = counts.allocations - self.allocations;
        self.allocated = counts.allocated;
        self.allocations = counts.allocations;

        vec![
            tracked(allocated),
            tracked(allocations),
            tracked(counts.live),
            tracked(counts.peak),
        ]
    }

    /// The tallies read now, in the order the recorder was handed them, as steps from what this sequence's last slice carried, which only grow.
    fn tallied(&mut self, read: &[u64]) -> Vec<i64> {
        self.tallies
            .iter_mut()
            .zip(read)
            .map(|(last, &now)| {
                let step = now - *last;
                *last = now;
                tracked(step)
            })
            .collect()
    }
}

/// `count` as a counter track holds it, an `i64`: what a slice carries is a thread's bytes and trips, the process's bytes and the work a tally numbers, none of which a run takes to 2^63.
fn tracked<T>(count: T) -> i64
where
    i64: TryFrom<T, Error: fmt::Debug>,
{
    i64::try_from(count)
        .expect("a count a slice carries is below 2^63, the most a counter track holds")
}

/// The `index`th thread to record, as the integer `T` a descriptor numbers one by: a recording hears the threads the compiler starts, a handful, and never as many as the narrowest of those integers counts.
fn thread_number<T>(index: u64) -> T
where
    T: TryFrom<u64, Error: fmt::Debug>,
{
    T::try_from(index).expect("a recording's threads are numbered within what a descriptor holds")
}

/// The packet sequence `id` names.
fn sequenced(id: u32) -> trace_packet::OptionalTrustedPacketSequenceId {
    trace_packet::OptionalTrustedPacketSequenceId::TrustedPacketSequenceId(id)
}

/// Where packets go, and what a write to it failed with: nothing is written after the first write that fails.
struct Out {
    /// None once a write failed.
    writer: Option<Box<dyn Write + Send>>,
    cut: Arc<OnceLock<io::Error>>,
}

impl Out {
    /// One packet, written as a `Trace` of that packet alone, which a stream of them concatenates into one `Trace`, and flushed before the step after it runs, since a buffer is lost to anything that ends the process without unwinding — a stack overflow, an abort, a `SIGKILL` — and those are the runs whose last packets are worth the most. The first write that fails drops the writer, and nothing is written after it, so its failure is the one kept.
    fn put(&mut self, packet: TracePacket) {
        let Some(writer) = &mut self.writer else {
            return;
        };
        let bytes = Trace {
            packet: vec![packet],
        }
        .encode_to_vec();
        if let Err(error) = writer.write_all(&bytes).and_then(|()| writer.flush()) {
            self.writer = None;
            let _ = self.cut.set(error);
        }
    }
}

/// Ids a sequence gave the strings it interned of one kind, from one, each written once.
#[derive(Default)]
struct Interned(HashMap<String, u64>);

impl Interned {
    /// The id of `text`, given and handed to `first` the first time it is seen.
    fn id(&mut self, text: &str, first: impl FnOnce(u64, &str)) -> u64 {
        if let Some(&iid) = self.0.get(text) {
            return iid;
        }
        let iid = self.0.len() as u64 + 1;
        self.0.insert(text.to_string(), iid);
        first(iid, text);

        iid
    }
}

#[cfg(test)]
mod tests;
