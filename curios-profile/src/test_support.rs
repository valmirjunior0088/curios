//! What a test reads a recording by, flat, as a [`Timeline`]: every slice and instant it holds as its thread recorded it — the slice it was begun inside, and at each of its boundaries the fields written there, the allocator's counts and each tally's reading — and each flow between two slices, decoded from the bytes Perfetto's writer wrote ([`decoded`], [`decoded_at`]), or kept as they are recorded, in the same process ([`Capture`]). Nothing here aggregates or builds a tree: a test counts what it asks of the records itself, as a query of `trace_processor` asks the file.
//!
//! **A packet is read with what its sequence stated before it.** Each packet sequence keeps its own state: the names and strings interned on it, its defaults — the track its slices are on and the counter tracks its readings are of — and its incremental clock, each timestamp on it a step from the one before. A counter written as steps is added to where its sequence last left it. A packet that clears its sequence's state starts all of it over.
//!
//! **A stream cut short reads up to its last whole packet.** A killed run's file, and one whose writer stopped at a failed write, end on a whole packet or inside one, and the packet cut short is dropped; a slice begun and never ended is one the timeline ended inside, which is what a killed run was inside.
//!
//! **A flow is read as `trace_processor` reads one.** An id a slice's boundary opens is a flow out of that slice, and the boundary that ends it, of a slice recorded after, is where it leads: an id ended with none open, or never ended, is no flow, an id ended twice leads only to the first, and one opened again while open leads to the slice opening it and on out of it, a chain. A flow an instant opens or ends is none.
//!
//! **A packet that names what was never defined is refused.** An interned id, a track, a counter or a clock a packet uses before a packet of the stream defined it is a stream that is not this recorder's, or not whole from its first packet, and reading it as one would invent names; `trace_processor` rests on the same order.

#[cfg(test)]
mod tests;

use {
    crate::{
        Counter, Counts, Mark, Record, Sink, Tally,
        perfetto::{
            BuiltinClock, ClockSnapshot, TracePacket, TrackDescriptor, TrackEvent,
            debug_annotation, trace_packet, track_descriptor, track_event,
        },
    },
    curios_tracing::{Reading, VALUE},
    prost::Message,
    std::{
        collections::HashMap,
        fmt, fs, io,
        path::Path,
        sync::{Arc, Mutex},
        thread::ThreadId,
    },
};

/// Every slice and instant one recording holds.
#[derive(Debug, Clone, Default)]
pub struct Timeline {
    /// Every slice, in the order it began.
    pub slices: Vec<Slice>,
    /// Every instant, in the order it was recorded.
    pub instants: Vec<InstantEvent>,
    /// Every flow, in the order its end was recorded.
    pub flows: Vec<Flow>,
}

impl Timeline {
    /// The slices of the span `name`, in the order they began.
    pub fn named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a Slice> {
        self.slices.iter().filter(move |slice| slice.name == name)
    }

    /// The slices the recording ended inside, each thread's outermost first.
    pub fn open(&self) -> impl Iterator<Item = &Slice> {
        self.slices.iter().filter(|slice| slice.ended.is_none())
    }

    /// The slices begun directly inside the slice at `parent` among [`Timeline::slices`], each with its place there, in the order they began.
    pub fn inside(&self, parent: usize) -> impl Iterator<Item = (usize, &Slice)> {
        self.slices
            .iter()
            .enumerate()
            .filter(move |(_, slice)| slice.parent == Some(parent))
    }

    /// The slices a flow leads to the slice at `slice` out of, by their places among [`Timeline::slices`], in the order those flows ended.
    pub fn led_from(&self, slice: usize) -> impl Iterator<Item = usize> + '_ {
        self.flows
            .iter()
            .filter(move |flow| flow.to == slice)
            .map(|flow| flow.from)
    }

    /// The slices a flow out of the slice at `slice` leads to, by their places among [`Timeline::slices`], in the order those flows ended.
    pub fn led_to(&self, slice: usize) -> impl Iterator<Item = usize> + '_ {
        self.flows
            .iter()
            .filter(move |flow| flow.from == slice)
            .map(|flow| flow.to)
    }

    /// The magnitudes the sample site `name` observed (`curios_tracing::sample!`), in the order they were recorded.
    pub fn observed<'a>(&'a self, name: &'a str) -> impl Iterator<Item = u64> + 'a {
        self.instants
            .iter()
            .filter(move |instant| instant.name == name)
            .filter_map(|instant| instant.field(VALUE)?.parse().ok())
    }
}

/// One slice: a span entered once, on one thread.
#[derive(Debug, Clone)]
pub struct Slice {
    /// The thread it was recorded on: one number for every record of a thread, another for each other thread.
    pub thread: u64,
    /// The module that owns the span.
    pub target: String,
    /// The span's name.
    pub name: String,
    /// The slice it was begun inside on its thread, by its place among [`Timeline::slices`].
    pub parent: Option<usize>,
    /// What its beginning carried.
    pub began: Boundary,
    /// What its end carried: `None` for a slice the recording ended inside.
    pub ended: Option<Boundary>,
}

impl Slice {
    /// The field `name`, where its beginning or its end carried one, the beginning's first.
    pub fn field(&self, name: &str) -> Option<&str> {
        self.began
            .field(name)
            .or_else(|| self.ended.as_ref()?.field(name))
    }

    /// The bytes its thread took while it was entered, where the allocator counted.
    pub fn allocated(&self) -> Option<u64> {
        let began = self.began.counts?;
        let ended = self.ended.as_ref()?.counts?;

        Some(ended.allocated - began.allocated)
    }

    /// What its work added to the tally `name`, its slices' included, where it ended and its recorder was handed the tally.
    pub fn added(&self, name: &str) -> Option<u64> {
        let reading = |boundary: &Boundary| {
            boundary
                .tallies
                .iter()
                .find(|(tally, _)| tally == name)
                .map(|&(_, reading)| reading)
        };

        Some(reading(self.ended.as_ref()?)? - reading(&self.began)?)
    }
}

/// One flow: a link out of one slice's end into another's beginning, each slice by its place among [`Timeline::slices`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Flow {
    pub from: usize,
    pub to: usize,
}

/// What one boundary of a slice carried: when it was, the fields written there, the allocator's counts where it counted, and each tally its program handed the recorder, by name.
#[derive(Debug, Clone)]
pub struct Boundary {
    /// Nanoseconds on the recording's clock.
    pub at: u64,
    /// Each field by name, in the order it was written: a beginning's are the span's own, an end's what was recorded onto it while the slice was open, what its work concluded among them.
    pub fields: Vec<(String, String)>,
    pub counts: Option<Counts>,
    pub tallies: Vec<(String, u64)>,
}

impl Boundary {
    /// The field `name`, where this boundary carried one.
    pub fn field(&self, name: &str) -> Option<&str> {
        field(&self.fields, name)
    }
}

/// One instant: a sample recorded on one thread, a magnitude where it carries `curios_tracing::VALUE`.
#[derive(Debug, Clone)]
pub struct InstantEvent {
    /// The thread it was recorded on, numbered as [`Slice::thread`] numbers it.
    pub thread: u64,
    /// The module that owns the sample.
    pub target: String,
    /// The sample's name.
    pub name: String,
    /// The slice open on its thread as it was recorded, by its place among [`Timeline::slices`].
    pub parent: Option<usize>,
    /// Nanoseconds on the recording's clock.
    pub at: u64,
    /// Each field by name, in the order it was written.
    pub fields: Vec<(String, String)>,
}

impl InstantEvent {
    /// The field `name`, where the instant carried one.
    pub fn field(&self, name: &str) -> Option<&str> {
        field(&self.fields, name)
    }
}

/// The value of the field `name` among `fields`, the first where several share it.
fn field<'a>(fields: &'a [(String, String)], name: &str) -> Option<&'a str> {
    fields
        .iter()
        .find(|(field, _)| field == name)
        .map(|(_, value)| value.as_str())
}

/// The records of each thread laid out as a timeline: the slices open on it, innermost last, and each flow opened and not yet ended, by its id, with the slice it leads out of.
#[derive(Default)]
struct Laid {
    timeline: Timeline,
    stacks: HashMap<u64, Vec<usize>>,
    opened: HashMap<u64, usize>,
}

/// The flows one boundary opens and those it ends, by their ids.
struct Flows<'a> {
    opening: &'a [u64],
    ending: &'a [u64],
}

impl Laid {
    fn begin(
        &mut self,
        thread: u64,
        target: String,
        name: String,
        began: Boundary,
        flows: Flows<'_>,
    ) {
        let slice = self.timeline.slices.len();
        let stack = self.stacks.entry(thread).or_default();
        stack.push(slice);
        self.timeline.slices.push(Slice {
            thread,
            target,
            name,
            parent: stack.len().checked_sub(2).map(|outer| stack[outer]),
            began,
            ended: None,
        });
        self.flowed(slice, flows);
    }

    /// The innermost slice open on `thread`, ended; an end with nothing begun on its thread ends a slice whose beginning the timeline does not hold, and is read as nothing, its flows with it.
    fn end(&mut self, thread: u64, ended: Boundary, flows: Flows<'_>) {
        if let Some(slice) = self.stacks.entry(thread).or_default().pop() {
            self.timeline.slices[slice].ended = Some(ended);
            self.flowed(slice, flows);
        }
    }

    /// A boundary of the slice at `slice` ending and opening `flows`: each it ends that is open leads here, and each it opens leads out of here, on from wherever it was open.
    fn flowed(&mut self, slice: usize, flows: Flows<'_>) {
        for id in flows.ending {
            if let Some(from) = self.opened.remove(id) {
                self.timeline.flows.push(Flow { from, to: slice });
            }
        }
        for &id in flows.opening {
            if let Some(from) = self.opened.insert(id, slice) {
                self.timeline.flows.push(Flow { from, to: slice });
            }
        }
    }

    fn instant(
        &mut self,
        thread: u64,
        target: String,
        name: String,
        at: u64,
        fields: Vec<(String, String)>,
    ) {
        let parent = self
            .stacks
            .get(&thread)
            .and_then(|stack| stack.last().copied());
        self.timeline.instants.push(InstantEvent {
            thread,
            target,
            name,
            parent,
            at,
            fields,
        });
    }
}

/// A sink keeping what a recording hands it as the records a test reads ([`Capture::timeline`]), with no stream between: its clones share what they keep.
#[derive(Clone, Default)]
pub struct Capture(Arc<Mutex<Captured>>);

/// What a capture kept: the tallies its recorder was handed, each thread's number by the order threads first recorded, and the records laid out.
#[derive(Default)]
struct Captured {
    tallies: &'static [Tally],
    threads: Vec<ThreadId>,
    laid: Laid,
}

impl Capture {
    /// What was recorded up to now.
    pub fn timeline(&self) -> Timeline {
        self.0
            .lock()
            .expect("the capture's lock")
            .laid
            .timeline
            .clone()
    }
}

impl Sink for Capture {
    fn opened(&mut self, _counted: bool, tallies: &'static [Tally]) {
        self.0.lock().expect("the capture's lock").tallies = tallies;
    }

    fn recorded(&mut self, record: &Record<'_>) {
        let mut captured = self.0.lock().expect("the capture's lock");
        let id = record.thread.id();
        let thread = match captured.threads.iter().position(|&known| known == id) {
            Some(known) => known,
            None => {
                captured.threads.push(id);
                captured.threads.len() - 1
            }
        } as u64;
        let boundary = Boundary {
            at: record.at,
            fields: record
                .fields
                .iter()
                .map(|value| (value.name.to_string(), read(&value.reading)))
                .collect(),
            counts: record.counts,
            tallies: captured
                .tallies
                .iter()
                .zip(record.tallies)
                .map(|(tally, &reading)| (tally.name.to_string(), reading))
                .collect(),
        };
        let (target, name) = (record.target.to_string(), record.name.to_string());
        // A beginning ends the flows a record holds and an end opens them, as Perfetto's writer writes them.
        match record.mark {
            Mark::Begin => {
                let flows = Flows {
                    opening: &[],
                    ending: record.flows,
                };
                captured.laid.begin(thread, target, name, boundary, flows);
            }
            Mark::End => {
                let flows = Flows {
                    opening: record.flows,
                    ending: &[],
                };
                captured.laid.end(thread, boundary, flows);
            }
            Mark::Instant => {
                captured
                    .laid
                    .instant(thread, target, name, record.at, boundary.fields);
            }
        }
    }
}

/// A field's value as a test reads it: its text, a number written in decimal.
fn read(reading: &Reading) -> String {
    match reading {
        Reading::Bool(value) => value.to_string(),
        Reading::Unsigned(value) => value.to_string(),
        Reading::Text(text) => text.clone(),
    }
}

/// The records of the stream `bytes` hold, as Perfetto's writer wrote them.
///
/// The error is a stream's that is not this recorder's: a packet that is not `Trace`'s, or that names what no packet before it defined. A packet cut short at the end is the normal ending of a killed run or of a writer that stopped, and is dropped.
pub fn decoded(bytes: &[u8]) -> io::Result<Timeline> {
    let mut decoder = Decoder::default();
    for packet in packets(bytes)? {
        decoder.packet(packet)?;
    }

    Ok(decoder.laid.timeline)
}

/// The records of the stream filed at `path`, the path [`Destination::File`](crate::Destination::File) took.
pub fn decoded_at(path: &Path) -> io::Result<Timeline> {
    decoded(&fs::read(path)?)
}

/// The field number and wire type of `Trace.packet`, which frames every packet of a stream.
const PACKET: u64 = (1 << 3) | 2;

/// Each whole packet of `bytes`, as `Trace` frames them; one cut short at the end is dropped.
fn packets(mut bytes: &[u8]) -> io::Result<Vec<TracePacket>> {
    let mut packets = Vec::new();
    while !bytes.is_empty() {
        let Ok(key) = prost::encoding::decode_varint(&mut bytes) else {
            break;
        };
        if key != PACKET {
            return Err(refused(format_args!(
                "a key of {key}, where a trace frames packets"
            )));
        }
        let Ok(length) = prost::encoding::decode_varint(&mut bytes) else {
            break;
        };
        let Some((whole, rest)) = usize::try_from(length)
            .ok()
            .and_then(|length| bytes.split_at_checked(length))
        else {
            break;
        };
        packets
            .push(TracePacket::decode(whole).map_err(|error| {
                refused(format_args!("a packet that does not decode: {error}"))
            })?);
        bytes = rest;
    }

    Ok(packets)
}

/// The reading `value` of the counter named `name`, in the type the recorder counts it by, or the refusal of a stream holding one its writer never packs: a count below nought of bytes taken, of trips or of a tally's work, or a size past what this machine addresses.
fn counted<T: TryFrom<i64>>(name: &str, value: i64) -> io::Result<T> {
    T::try_from(value).map_err(|_| {
        refused(format_args!(
            "a reading of {name} at {value}, which its counter never holds"
        ))
    })
}

/// The reading of `counter` a boundary carried among `read`, in the type the recorder counts it by, or the refusal of a boundary that carried none.
fn carried<T: TryFrom<i64>>(read: &[(Counter, i64)], counter: Counter) -> io::Result<T> {
    let value = read
        .iter()
        .find(|(read, _)| *read == counter)
        .map(|&(_, value)| value)
        .ok_or_else(|| {
            refused(format_args!(
                "a slice carrying no reading of {}",
                counter.name()
            ))
        })?;

    counted(counter.name(), value)
}

/// The refusal of a stream that is not this recorder's, saying what in it was not.
fn refused(what: fmt::Arguments<'_>) -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        format!("not a stream this recorder wrote: {what}"),
    )
}

/// The entry of `table` an id names, or the refusal of a packet that names what was never defined.
fn defined<'a>(table: &'a HashMap<u64, String>, id: u64, what: &str) -> io::Result<&'a String> {
    table
        .get(&id)
        .ok_or_else(|| refused(format_args!("{what} {id}, used before it was defined")))
}

/// What a packet sequence stated for the packets after it: the names and strings interned on it, its defaults, its incremental clock, and each counter it writes as steps as it last stood.
#[derive(Default)]
struct Sequence {
    names: HashMap<u64, String>,
    categories: HashMap<u64, String>,
    annotation_names: HashMap<u64, String>,
    strings: HashMap<u64, String>,
    /// The track its events are on.
    track: Option<u64>,
    /// The counter tracks its events' readings are of, in the order an event carries them.
    counters: Vec<u64>,
    /// The clock its packets are stamped on where a packet names none.
    clock: Option<u32>,
    steps: Option<Steps>,
    stepped: HashMap<u64, i64>,
}

/// A sequence's incremental clock: its id, and where its last packet stood on the stream's clock.
struct Steps {
    clock: u32,
    at: u64,
}

/// The stream's own clock, which a packet stamped on no clock is on.
const STREAM_CLOCK: u32 = BuiltinClock::Boottime as u32;

impl Sequence {
    /// Where a packet stamped `timestamp` on `clock` stands on the stream's clock: a step from the last packet where the clock is this sequence's incremental one, whole where it is the stream's.
    fn at(&mut self, timestamp: Option<u64>, clock: Option<u32>) -> io::Result<Option<u64>> {
        let Some(timestamp) = timestamp else {
            return Ok(None);
        };
        match clock.or(self.clock).unwrap_or(STREAM_CLOCK) {
            STREAM_CLOCK => Ok(Some(timestamp)),
            clock => match &mut self.steps {
                Some(steps) if steps.clock == clock => {
                    steps.at = steps.at.checked_add(timestamp).ok_or_else(|| {
                        refused(format_args!(
                            "clock {clock}, stepped past what a timestamp holds"
                        ))
                    })?;
                    Ok(Some(steps.at))
                }
                _ => Err(refused(format_args!(
                    "clock {clock}, used before it was defined"
                ))),
            },
        }
    }

    /// The incremental clock a snapshot declares, standing where the stream's clock stood when it was taken.
    fn clocked(&mut self, snapshot: &ClockSnapshot) -> io::Result<()> {
        let stream = snapshot
            .clocks
            .iter()
            .find(|clock| clock.clock_id() == STREAM_CLOCK);
        let stepped = snapshot.clocks.iter().find(|clock| clock.is_incremental());
        let (Some(stream), Some(stepped)) = (stream, stepped) else {
            return Err(refused(format_args!(
                "a clock snapshot that relates no incremental clock to the stream's"
            )));
        };
        self.steps = Some(Steps {
            clock: stepped.clock_id(),
            at: stream.timestamp(),
        });

        Ok(())
    }
}

/// A counter track the stream described: what it counts, and whether its values are steps.
struct Described {
    counted: Counted,
    stepped: bool,
}

/// What a counter track counts: one of the allocator's readings, by the one statement of their names, or a tally its program handed the recorder, by the name it handed it under.
enum Counted {
    Allocator(Counter),
    Tally(String),
}

impl Counter {
    /// Every counter, in the order a slice carries their readings: its thread's two, then the process's.
    pub const ALL: [Self; 4] = [Self::Allocated, Self::Allocations, Self::Live, Self::Peak];
}

/// The decoding under way: each sequence's state, the counter tracks described, and the records laid out on the thread tracks described.
#[derive(Default)]
struct Decoder {
    sequences: HashMap<u32, Sequence>,
    counters: HashMap<u64, Described>,
    laid: Laid,
}

impl Decoder {
    /// One packet, read with the state of the sequence it is on.
    fn packet(&mut self, packet: TracePacket) -> io::Result<()> {
        let id = match packet.optional_trusted_packet_sequence_id {
            Some(trace_packet::OptionalTrustedPacketSequenceId::TrustedPacketSequenceId(id)) => id,
            None => 0,
        };
        let mut sequence = self.sequences.remove(&id).unwrap_or_default();
        let read = self.read(&mut sequence, packet);
        self.sequences.insert(id, sequence);

        read
    }

    fn read(&mut self, sequence: &mut Sequence, packet: TracePacket) -> io::Result<()> {
        if packet.sequence_flags() & trace_packet::SequenceFlags::SeqIncrementalStateCleared as u32
            != 0
        {
            *sequence = Sequence::default();
        }
        if let Some(defaults) = &packet.trace_packet_defaults {
            let events = defaults.track_event_defaults.clone().unwrap_or_default();
            sequence.clock = defaults.timestamp_clock_id;
            sequence.track = events.track_uuid;
            sequence.counters = events.extra_counter_track_uuids;
        }
        if let Some(interned) = packet.interned_data {
            for name in interned.event_names {
                sequence.names.insert(name.iid(), name.name().to_string());
            }
            for category in interned.event_categories {
                sequence
                    .categories
                    .insert(category.iid(), category.name().to_string());
            }
            for name in interned.debug_annotation_names {
                sequence
                    .annotation_names
                    .insert(name.iid(), name.name().to_string());
            }
            for text in interned.debug_annotation_string_values {
                sequence
                    .strings
                    .insert(text.iid(), String::from_utf8_lossy(text.str()).into_owned());
            }
        }
        let at = sequence.at(packet.timestamp, packet.timestamp_clock_id)?;

        match packet.data {
            Some(trace_packet::Data::ClockSnapshot(snapshot)) => sequence.clocked(&snapshot),
            Some(trace_packet::Data::TrackDescriptor(track)) => self.described(track),
            Some(trace_packet::Data::TrackEvent(event)) => {
                let at = at.ok_or_else(|| refused(format_args!("an event with no timestamp")))?;
                self.event(sequence, at, event)
            }
            None => Ok(()),
        }
    }

    /// A track described: a thread's, whose records are laid out on it, or a counter's, known by its name.
    fn described(&mut self, track: TrackDescriptor) -> io::Result<()> {
        if track.thread.is_some() {
            self.laid.stacks.entry(track.uuid()).or_default();
        } else if let Some(counter) = &track.counter {
            let name = match &track.static_or_dynamic_name {
                Some(track_descriptor::StaticOrDynamicName::Name(name)) => name.as_str(),
                None => "",
            };
            // A counter the allocator's names do not name is a tally, which the recorder writes as a thread's count, in steps; one written whole is no counter of this recorder's.
            let counted = match Counter::ALL
                .into_iter()
                .find(|counted| counted.name() == name)
            {
                Some(counted) => Counted::Allocator(counted),
                None if counter.is_incremental() => Counted::Tally(name.to_string()),
                None => return Err(refused(format_args!("a counter track named `{name}`"))),
            };
            self.counters.insert(
                track.uuid(),
                Described {
                    counted,
                    stepped: counter.is_incremental(),
                },
            );
        }

        Ok(())
    }

    fn event(&mut self, sequence: &mut Sequence, at: u64, event: TrackEvent) -> io::Result<()> {
        let Some(track) = sequence.track else {
            return Err(refused(format_args!(
                "an event on a sequence that names no track"
            )));
        };
        if !self.laid.stacks.contains_key(&track) {
            return Err(refused(format_args!(
                "track {track}, used before it was described"
            )));
        }
        let Some(track_event::NameField::NameIid(name)) = event.name_field else {
            return Err(refused(format_args!("an event with no interned name")));
        };
        let name = defined(&sequence.names, name, "event name")?.clone();
        let target = match event.category_iids.first() {
            Some(&category) => defined(&sequence.categories, category, "category")?.clone(),
            None => String::new(),
        };
        let boundary = self.boundary(sequence, &event, at)?;
        let flows = Flows {
            opening: &event.flow_ids,
            ending: &event.terminating_flow_ids,
        };

        match event.r#type() {
            track_event::Type::SliceBegin => self.laid.begin(track, target, name, boundary, flows),
            track_event::Type::SliceEnd => self.laid.end(track, boundary, flows),
            track_event::Type::Instant => {
                self.laid.instant(track, target, name, at, boundary.fields);
            }
            _ => {}
        }

        Ok(())
    }

    /// What `event`, at `at`, carries: its annotations, the allocator's four counts, `None` where it carries none, and each tally's reading. Each reading is of the counter track its sequence's defaults name in its place, and a counter's steps are added to where the sequence last left it.
    fn boundary(
        &self,
        sequence: &mut Sequence,
        event: &TrackEvent,
        at: u64,
    ) -> io::Result<Boundary> {
        let fields = annotations(sequence, event)?;
        if event.extra_counter_values.is_empty() {
            return Ok(Boundary {
                at,
                fields,
                counts: None,
                tallies: Vec::new(),
            });
        }
        if event.extra_counter_values.len() != sequence.counters.len() {
            return Err(refused(format_args!(
                "a slice carrying {} readings where its sequence names {} counter tracks",
                event.extra_counter_values.len(),
                sequence.counters.len()
            )));
        }
        let mut read = Vec::with_capacity(sequence.counters.len());
        let mut tallies = Vec::new();
        for (&track, &value) in sequence.counters.iter().zip(&event.extra_counter_values) {
            let Some(described) = self.counters.get(&track) else {
                return Err(refused(format_args!(
                    "counter track {track}, used before it was described"
                )));
            };
            let value = match described.stepped {
                true => {
                    let last = sequence.stepped.entry(track).or_default();
                    *last = last.checked_add(value).ok_or_else(|| {
                        refused(format_args!(
                            "counter track {track}, stepped past what a count holds"
                        ))
                    })?;
                    *last
                }
                false => value,
            };
            match &described.counted {
                Counted::Allocator(counter) => read.push((*counter, value)),
                Counted::Tally(name) => tallies.push((name.clone(), counted(name, value)?)),
            }
        }
        if read.is_empty() {
            return Ok(Boundary {
                at,
                fields,
                counts: None,
                tallies,
            });
        }
        let counts = Counts {
            allocated: carried(&read, Counter::Allocated)?,
            allocations: carried(&read, Counter::Allocations)?,
            live: carried(&read, Counter::Live)?,
            peak: carried(&read, Counter::Peak)?,
        };

        Ok(Boundary {
            at,
            fields,
            counts: Some(counts),
            tallies,
        })
    }
}

/// An event's annotations as names and values, each id read off what its sequence interned, each value written as its text.
fn annotations(sequence: &Sequence, event: &TrackEvent) -> io::Result<Vec<(String, String)>> {
    event
        .debug_annotations
        .iter()
        .map(|annotation| {
            let Some(debug_annotation::NameField::NameIid(name)) = annotation.name_field else {
                return Err(refused(format_args!("an annotation with no interned name")));
            };
            let name = defined(&sequence.annotation_names, name, "annotation name")?.clone();
            let value = match annotation.value {
                Some(debug_annotation::Value::BoolValue(value)) => value.to_string(),
                Some(debug_annotation::Value::UintValue(value)) => value.to_string(),
                Some(debug_annotation::Value::IntValue(value)) => value.to_string(),
                Some(debug_annotation::Value::StringValueIid(text)) => {
                    defined(&sequence.strings, text, "string value")?.clone()
                }
                None => String::new(),
            };

            Ok((name, value))
        })
        .collect()
}
