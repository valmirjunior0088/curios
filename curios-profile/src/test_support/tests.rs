//! What a test reads of a recording: the slices and instants a stream holds, each on its thread's stack, decoded from packets as Perfetto's writer writes them, the two things only a stream can say — what a stream cut short still holds, and what a killed run was inside — each thread's sequence and track kept apart, a stream that is not the recorder's refused, a filed stream read back from its path, a flow read as `trace_processor` reads one, and a capture laying a timeline out as the decoder lays out its stream.

use {
    super::*,
    crate::{
        Destination, Perfetto, Recorded,
        perfetto::{
            CounterDescriptor, DebugAnnotation, DebugAnnotationName, EventCategory, EventName,
            InternedData, InternedString, ThreadDescriptor, Trace, TracePacketDefaults,
            TrackEventDefaults, clock_snapshot,
        },
        trace,
    },
    curios_common::test_support::*,
    curios_tracing::{Outcome, judged, profile, sample},
};

/// The track a synthetic stream's first thread records on, and a second thread's; each thread's two counters take the ids after its track.
const THREAD: u64 = 16;
const OTHER: u64 = 19;

/// The tracks of the process's two gauges.
const LIVE: u64 = 2;
const PEAK: u64 = 3;

/// The incremental clock each thread's sequence is stamped on.
const STEPS: u32 = 64;

/// A field a synthetic slice carries.
enum Field<'a> {
    Text(&'a str),
    Number(u64),
}

/// What a synthetic stream keeps of one thread's sequence as it writes it: its id, the strings interned on it, the time its last packet stood at, and its counters as its last slice carried them.
struct Written {
    id: u32,
    interned: HashMap<(u8, String), u64>,
    stamped: u64,
    allocated: i64,
    allocations: i64,
}

/// A stream written packet by packet as the recorder writes one: the process's gauges described on its own sequence, and each of two threads on a sequence of its own, opened with its defaults and its step clock, its track and its two counters described. Each name and string is interned in the packet that first uses it. A test states its slices' times and readings whole, and the stream writes what the recorder would: each time as a step on its thread's clock, each thread counter as a step from its last reading.
struct Stream {
    packets: Vec<TracePacket>,
    threads: HashMap<u64, Written>,
}

impl Stream {
    fn new() -> Self {
        let mut stream = Self {
            packets: Vec::new(),
            threads: HashMap::new(),
        };
        stream.packets.push(TracePacket {
            optional_trusted_packet_sequence_id: Some(sequenced(1)),
            sequence_flags: Some(trace_packet::SequenceFlags::SeqIncrementalStateCleared as u32),
            ..TracePacket::default()
        });
        for (uuid, counter) in [(LIVE, Counter::Live), (PEAK, Counter::Peak)] {
            stream
                .packets
                .push(described(1, counter_track(uuid, counter, false)));
        }
        for (id, track, name) in [(2, THREAD, "main"), (3, OTHER, "other")] {
            stream.packets.push(TracePacket {
                timestamp: Some(0),
                timestamp_clock_id: Some(STREAM_CLOCK),
                optional_trusted_packet_sequence_id: Some(sequenced(id)),
                sequence_flags: Some(
                    trace_packet::SequenceFlags::SeqIncrementalStateCleared as u32,
                ),
                trace_packet_defaults: Some(TracePacketDefaults {
                    timestamp_clock_id: Some(STEPS),
                    track_event_defaults: Some(TrackEventDefaults {
                        track_uuid: Some(track),
                        extra_counter_track_uuids: vec![track + 1, track + 2, LIVE, PEAK],
                    }),
                }),
                data: Some(trace_packet::Data::ClockSnapshot(ClockSnapshot {
                    clocks: vec![
                        clock_snapshot::Clock {
                            clock_id: Some(STREAM_CLOCK),
                            timestamp: Some(0),
                            is_incremental: None,
                        },
                        clock_snapshot::Clock {
                            clock_id: Some(STEPS),
                            timestamp: Some(0),
                            is_incremental: Some(true),
                        },
                    ],
                })),
                ..TracePacket::default()
            });
            stream.packets.push(described(
                id,
                TrackDescriptor {
                    uuid: Some(track),
                    thread: Some(ThreadDescriptor {
                        thread_name: Some(name.to_string()),
                        ..ThreadDescriptor::default()
                    }),
                    ..TrackDescriptor::default()
                },
            ));
            stream.packets.push(described(
                id,
                counter_track(track + 1, Counter::Allocated, true),
            ));
            stream.packets.push(described(
                id,
                counter_track(track + 2, Counter::Allocations, true),
            ));
            stream.threads.insert(
                track,
                Written {
                    id,
                    interned: HashMap::new(),
                    stamped: 0,
                    allocated: 0,
                    allocations: 0,
                },
            );
        }
        stream
    }

    /// The event of `name` that `track`'s thread writes at `at`: of `kind`, carrying `fields`, and `readings` — live bytes, allocated bytes, allocations and the peak, as the allocator stood — where the allocator counted.
    fn event(
        mut self,
        track: u64,
        at: u64,
        kind: track_event::Type,
        name: &str,
        fields: &[(&str, Field<'_>)],
        readings: Option<[i64; 4]>,
    ) -> Self {
        let thread = self
            .threads
            .get_mut(&track)
            .expect("a thread of the stream");
        let mut interned = InternedData::default();
        let name = thread.iid(&mut interned, 0, name);
        let category = thread.iid(&mut interned, 1, "curios_test");
        let debug_annotations = fields
            .iter()
            .map(|(field, value)| DebugAnnotation {
                name_field: Some(debug_annotation::NameField::NameIid(thread.iid(
                    &mut interned,
                    2,
                    field,
                ))),
                value: Some(match value {
                    Field::Text(text) => {
                        debug_annotation::Value::StringValueIid(thread.iid(&mut interned, 3, text))
                    }
                    Field::Number(number) => debug_annotation::Value::UintValue(*number),
                }),
            })
            .collect();
        let extra_counter_values =
            readings.map_or(Vec::new(), |[live, allocated, allocations, peak]| {
                let steps = vec![
                    allocated - thread.allocated,
                    allocations - thread.allocations,
                    live,
                    peak,
                ];
                thread.allocated = allocated;
                thread.allocations = allocations;
                steps
            });
        let step = at - thread.stamped;
        thread.stamped = at;
        let packet = TracePacket {
            timestamp: Some(step),
            optional_trusted_packet_sequence_id: Some(sequenced(thread.id)),
            interned_data: (interned != InternedData::default()).then_some(interned),
            data: Some(trace_packet::Data::TrackEvent(TrackEvent {
                r#type: Some(kind as i32),
                name_field: Some(track_event::NameField::NameIid(name)),
                category_iids: vec![category],
                debug_annotations,
                extra_counter_values,
                ..TrackEvent::default()
            })),
            ..TracePacket::default()
        };
        self.packets.push(packet);
        self
    }

    /// The event written last, opening the flows `opening` and ending `ending`, by their ids.
    fn flowing(mut self, opening: &[u64], ending: &[u64]) -> Self {
        let Some(TracePacket {
            data: Some(trace_packet::Data::TrackEvent(event)),
            ..
        }) = self.packets.last_mut()
        else {
            panic!("an event written last");
        };
        event.flow_ids = opening.to_vec();
        event.terminating_flow_ids = ending.to_vec();
        self
    }

    fn begin(self, at: u64, name: &str) -> Self {
        self.event(THREAD, at, track_event::Type::SliceBegin, name, &[], None)
    }

    fn end(self, at: u64, name: &str) -> Self {
        self.event(THREAD, at, track_event::Type::SliceEnd, name, &[], None)
    }

    /// One slice of `name` on the first thread, from `at` to `at + elapsed`.
    fn slice(self, at: u64, elapsed: u64, name: &str) -> Self {
        self.begin(at, name).end(at + elapsed, name)
    }

    fn bytes(&self) -> Vec<u8> {
        Trace {
            packet: self.packets.clone(),
        }
        .encode_to_vec()
    }

    fn decoded(&self) -> Timeline {
        decoded(&self.bytes()).expect("the stream decodes")
    }
}

impl Written {
    /// The id of `text` among this sequence's strings of `kind` — an event name, a category, an annotation name, a string value — added to `interned` the first time.
    fn iid(&mut self, interned: &mut InternedData, kind: u8, text: &str) -> u64 {
        if let Some(&iid) = self.interned.get(&(kind, text.to_string())) {
            return iid;
        }
        let iid = self.interned.len() as u64 + 1;
        self.interned.insert((kind, text.to_string()), iid);
        match kind {
            0 => interned.event_names.push(EventName {
                iid: Some(iid),
                name: Some(text.to_string()),
            }),
            1 => interned.event_categories.push(EventCategory {
                iid: Some(iid),
                name: Some(text.to_string()),
            }),
            2 => interned.debug_annotation_names.push(DebugAnnotationName {
                iid: Some(iid),
                name: Some(text.to_string()),
            }),
            _ => interned
                .debug_annotation_string_values
                .push(InternedString {
                    iid: Some(iid),
                    str: Some(text.as_bytes().to_vec()),
                }),
        }

        iid
    }
}

/// The event `stream` wrote last, for a test to set in it what no writer of this recorder would.
fn last_event(stream: &mut Stream) -> &mut TrackEvent {
    let Some(TracePacket {
        data: Some(trace_packet::Data::TrackEvent(event)),
        ..
    }) = stream.packets.last_mut()
    else {
        panic!("an event written last");
    };

    event
}

fn sequenced(id: u32) -> trace_packet::OptionalTrustedPacketSequenceId {
    trace_packet::OptionalTrustedPacketSequenceId::TrustedPacketSequenceId(id)
}

/// A packet of sequence `id` describing `track`.
fn described(id: u32, track: TrackDescriptor) -> TracePacket {
    TracePacket {
        optional_trusted_packet_sequence_id: Some(sequenced(id)),
        data: Some(trace_packet::Data::TrackDescriptor(track)),
        ..TracePacket::default()
    }
}

/// The track of `counter` at `uuid`, its values written as steps where `stepped`.
fn counter_track(uuid: u64, counter: Counter, stepped: bool) -> TrackDescriptor {
    TrackDescriptor {
        uuid: Some(uuid),
        static_or_dynamic_name: Some(track_descriptor::StaticOrDynamicName::Name(
            counter.name().to_string(),
        )),
        counter: Some(CounterDescriptor {
            unit: None,
            is_incremental: stepped.then_some(true),
        }),
        ..TrackDescriptor::default()
    }
}

/// A destination that keeps its bytes in memory, so a test can decode what was written without a file.
#[derive(Clone, Default)]
struct Buffer(Arc<Mutex<Vec<u8>>>);

impl std::io::Write for Buffer {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0.lock().expect("buffer lock").extend_from_slice(bytes);

        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl Buffer {
    fn perfetto(&self) -> Perfetto {
        Perfetto::new(Destination::Stream(Box::new(self.clone())))
            .expect("a stream destination opens")
    }

    fn decoded(&self) -> Timeline {
        decoded(&self.0.lock().expect("buffer lock")).expect("the stream decodes")
    }
}

/// The names of `timeline`'s slices, in the order they began.
fn names(timeline: &Timeline) -> Vec<&str> {
    timeline
        .slices
        .iter()
        .map(|slice| slice.name.as_str())
        .collect()
}

// The round trip the design rests on: a stream written by `trace` decodes back into its slices, each inner one begun inside the outer and ended within its extent, each boundary carrying the allocator's counts.
#[test]
fn a_written_stream_decodes_back_into_its_slices() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        profile!("outer");
        for _ in 0..2 {
            profile!("inner");
        }
    });

    let timeline = buffer.decoded();
    assert_eq!(names(&timeline), ["outer", "inner", "inner"]);
    let outer = &timeline.slices[0];
    let ended = |slice: &Slice| slice.ended.as_ref().expect("every slice ended").at;
    for inner in &timeline.slices[1..] {
        assert_eq!(inner.parent, Some(0));
        assert!(outer.began.at <= inner.began.at && ended(inner) <= ended(outer));
    }
    assert!(outer.began.counts.is_some(), "the suite's allocator counts");
}

// A stream whose recorder's allocator did not count carries no counts on its slices, rather than counts of nought.
#[test]
fn a_stream_with_no_readings_carries_no_counts() {
    let timeline = Stream::new().slice(0, 500, "uncounted").decoded();

    let [slice] = &timeline.slices[..] else {
        panic!("one slice in {timeline:#?}");
    };
    assert!(slice.began.counts.is_none());
    assert!(
        slice
            .ended
            .as_ref()
            .is_some_and(|ended| ended.counts.is_none())
    );
}

// A magnitude site's observations are the values its instants carry, in the order they were recorded.
#[test]
fn an_instant_carrying_a_value_is_an_observation_of_its_site() {
    let mut stream = Stream::new();
    for (at, value) in [(0, 3), (1, 11), (2, 1)] {
        stream = stream.event(
            THREAD,
            at,
            track_event::Type::Instant,
            "universe::finalize_store_len",
            &[("value", Field::Number(value))],
            None,
        );
    }

    let timeline = stream.decoded();
    assert_eq!(
        timeline
            .observed("universe::finalize_store_len")
            .collect::<Vec<_>>(),
        [3, 11, 1]
    );
}

// An end a track holds no beginning for ends a slice the stream does not hold, and nothing is invented for it: the slice the stream does hold keeps its own extent.
#[test]
fn an_end_with_nothing_begun_on_its_track_is_read_as_nothing() {
    let timeline = Stream::new()
        .slice(100, 200, "certifier::convert")
        .end(900, "certifier::convert")
        .decoded();

    let [slice] = &timeline.slices[..] else {
        panic!("one slice in {timeline:#?}");
    };
    assert_eq!(slice.ended.as_ref().map(|ended| ended.at), Some(300));
}

// The case the record stream exists for. A killed run leaves its slices open, and what they name is the stack it was inside, outermost first, each begun inside the one before: the path down to whatever it could not finish.
#[test]
fn the_slices_a_killed_run_left_open_are_the_stack_it_was_inside() {
    let timeline = Stream::new()
        .begin(10, "compile_entrypoint")
        .event(
            THREAD,
            30,
            track_event::Type::SliceBegin,
            "elaborate_module_item",
            &[("group", Field::Text("Nat/add"))],
            None,
        )
        .begin(50, "universe::finalize")
        .decoded();

    let open = timeline
        .open()
        .map(|slice| (slice.name.as_str(), slice.parent))
        .collect::<Vec<_>>();
    assert_eq!(
        open,
        [
            ("compile_entrypoint", None),
            ("elaborate_module_item", Some(0)),
            ("universe::finalize", Some(1)),
        ]
    );
    assert_eq!(timeline.slices[1].field("group"), Some("Nat/add"));
}

// Two threads' spans are slices on two tracks, each its own stack: spans that overlap in time without nesting keep their own extents, and neither is begun inside the other.
#[test]
fn two_threads_read_as_two_tracks_each_with_its_own_stack() {
    let timeline = Stream::new()
        .event(THREAD, 0, track_event::Type::SliceBegin, "first", &[], None)
        .event(
            OTHER,
            100,
            track_event::Type::SliceBegin,
            "second",
            &[],
            None,
        )
        .event(THREAD, 300, track_event::Type::SliceEnd, "first", &[], None)
        .event(OTHER, 500, track_event::Type::SliceEnd, "second", &[], None)
        .decoded();

    let read = timeline
        .slices
        .iter()
        .map(|slice| {
            (
                slice.thread,
                slice.name.as_str(),
                slice.parent,
                slice.began.at,
                slice.ended.as_ref().map(|ended| ended.at),
            )
        })
        .collect::<Vec<_>>();
    assert_eq!(
        read,
        [
            (THREAD, "first", None, 0, Some(300)),
            (OTHER, "second", None, 100, Some(500)),
        ]
    );
}

// Each thread's counters are read as steps on its own sequence, and the process's gauges whole: the other thread's 5,000 bytes, taken while the first slice was entered, are on the second slice's boundaries and not the first's.
#[test]
fn each_thread_s_counters_are_read_as_steps_on_its_own_sequence() {
    let timeline = Stream::new()
        .event(
            THREAD,
            0,
            track_event::Type::SliceBegin,
            "first",
            &[],
            Some([0, 100, 1, 0]),
        )
        .event(
            OTHER,
            10,
            track_event::Type::SliceBegin,
            "second",
            &[],
            Some([0, 0, 0, 0]),
        )
        .event(
            OTHER,
            20,
            track_event::Type::SliceEnd,
            "second",
            &[],
            Some([5000, 5000, 9, 5000]),
        )
        .event(
            THREAD,
            30,
            track_event::Type::SliceEnd,
            "first",
            &[],
            Some([5000, 300, 3, 5000]),
        )
        .decoded();

    let counted = |name: &str| {
        let slice = timeline
            .slices
            .iter()
            .find(|slice| slice.name == name)
            .expect("the slice");
        let ended = slice
            .ended
            .as_ref()
            .and_then(|ended| ended.counts)
            .expect("readings");
        (slice.allocated(), ended.allocations, ended.live, ended.peak)
    };
    assert_eq!(counted("first"), (Some(200), 3, 5000, 5000));
    assert_eq!(counted("second"), (Some(5000), 9, 5000, 5000));
}

// A packet cut short by a kill, or by a writer that stopped, is the normal ending of a stream, not a corruption: it is dropped, and everything before it still decodes.
#[test]
fn a_packet_cut_short_is_dropped() {
    let stream = Stream::new().slice(0, 900, "nat::sum").event(
        THREAD,
        900,
        track_event::Type::Instant,
        "cut",
        &[("value", Field::Number(9))],
        None,
    );
    let mut bytes = stream.bytes();
    bytes.truncate(bytes.len() - 1);

    let timeline = decoded(&bytes).expect("the stream decodes up to its last whole packet");
    assert_eq!(names(&timeline), ["nat::sum"]);
    assert!(timeline.instants.is_empty());
}

// A packet that names what no packet before it defined is from a stream that is not this recorder's, or not whole from its first packet, and is refused rather than read with an invented name.
#[test]
fn a_name_used_before_it_was_defined_is_refused() {
    let mut stream = Stream::new().slice(0, 100, "defined");
    stream.packets.push(TracePacket {
        timestamp: Some(100),
        optional_trusted_packet_sequence_id: Some(sequenced(stream.threads[&THREAD].id)),
        data: Some(trace_packet::Data::TrackEvent(TrackEvent {
            r#type: Some(track_event::Type::SliceBegin as i32),
            name_field: Some(track_event::NameField::NameIid(99)),
            ..TrackEvent::default()
        })),
        ..TracePacket::default()
    });

    let refusal = decoded(&stream.bytes()).expect_err("an undefined name is refused");
    assert_eq!(refusal.kind(), io::ErrorKind::InvalidData);
    assert!(refusal.to_string().contains("event name 99"), "{refusal}");
}

// A thread's counters are packed as steps, which the reader sums: a stream whose steps sum past what a count holds is not this recorder's, and is refused as every other malformed field is.
#[test]
fn a_counter_stepped_past_what_a_count_holds_is_refused() {
    let mut stream = Stream::new()
        .event(
            THREAD,
            0,
            track_event::Type::SliceBegin,
            "first",
            &[],
            Some([0, i64::MAX, 0, 0]),
        )
        .event(
            THREAD,
            1,
            track_event::Type::SliceEnd,
            "first",
            &[],
            Some([0, i64::MAX, 0, 0]),
        );
    last_event(&mut stream).extra_counter_values[0] = 1;

    let refusal = decoded(&stream.bytes()).expect_err("a count stepped past its type is refused");
    assert_eq!(refusal.kind(), io::ErrorKind::InvalidData);
    assert!(
        refusal
            .to_string()
            .contains("stepped past what a count holds"),
        "{refusal}"
    );
}

// A thread's packets are stamped as steps on its own clock, which the reader sums: a stream whose steps sum past what a timestamp holds is not this recorder's, and is refused as every other malformed field is.
#[test]
fn a_clock_stepped_past_what_a_timestamp_holds_is_refused() {
    let mut stream = Stream::new().begin(1, "first").end(1, "first");
    let Some(TracePacket { timestamp, .. }) = stream.packets.last_mut() else {
        panic!("an event written last");
    };
    *timestamp = Some(u64::MAX);

    let refusal = decoded(&stream.bytes()).expect_err("a clock stepped past its type is refused");
    assert_eq!(refusal.kind(), io::ErrorKind::InvalidData);
    assert!(
        refusal
            .to_string()
            .contains("stepped past what a timestamp holds"),
        "{refusal}"
    );
}

// A counter the recorder packs from a count of bytes, of trips or of a tally's work never reads below nought, so a stream holding one is not this recorder's, and is refused rather than read as the count its bits would spell.
#[test]
fn a_count_read_below_nought_is_refused() {
    let stream = Stream::new().event(
        THREAD,
        0,
        track_event::Type::SliceBegin,
        "first",
        &[],
        Some([0, -1, 0, 0]),
    );

    let refusal = decoded(&stream.bytes()).expect_err("a count below nought is refused");
    assert_eq!(refusal.kind(), io::ErrorKind::InvalidData);
    assert!(
        refusal.to_string().contains("allocated bytes at -1"),
        "{refusal}"
    );
}

// A flow leads out of the slice whose end opens its id into the later slice whose beginning ends it, once, as `trace_processor` reads it: an id never ended, one ended with none open, and a second end of one id are no flow.
#[test]
fn a_flow_leads_from_the_slice_opening_its_id_to_the_first_ending_it() {
    let timeline = Stream::new()
        .slice(0, 10, "poser")
        .flowing(&[7, 8], &[])
        .begin(20, "posed")
        .flowing(&[], &[7, 9])
        .end(30, "posed")
        .begin(40, "again")
        .flowing(&[], &[7])
        .end(50, "again")
        .decoded();

    assert_eq!(timeline.flows, [Flow { from: 0, to: 1 }]);
    assert_eq!(timeline.led_from(1).collect::<Vec<_>>(), [0]);
    assert_eq!(timeline.led_to(0).collect::<Vec<_>>(), [1]);
}

// A filed stream is read back from the path it was filed at: the one file is the whole of it.
#[test]
fn a_filed_stream_decodes_from_its_path() {
    let directory = Temporary::new("profile", "filed");
    fs::create_dir_all(&directory).expect("the directory is created");
    let path = directory.join("profile.pftrace");

    fs::write(&path, Stream::new().slice(0, 700, "only").bytes()).expect("the stream is filed");

    let timeline = decoded_at(&path).expect("the file decodes");
    assert_eq!(names(&timeline), ["only"]);
}

// A capture lays a recording out as the decoder lays out the stream the same recording writes: the same slices, each begun inside the same one and carrying the same fields at each boundary, the same instants and the same flows, so a test reads either alike. A run's costs hold the instants, and one declaration's judgments the flows.
#[test]
fn a_capture_lays_a_recording_out_as_its_stream_decodes() {
    let laid = |timeline: &Timeline| {
        let slices = timeline
            .slices
            .iter()
            .map(|slice| {
                (
                    slice.target.clone(),
                    slice.name.clone(),
                    slice.parent,
                    slice.began.fields.clone(),
                    slice.ended.as_ref().map(|ended| ended.fields.clone()),
                )
            })
            .collect::<Vec<_>>();
        let instants = timeline
            .instants
            .iter()
            .map(|instant| (instant.name.clone(), instant.parent, instant.fields.clone()))
            .collect::<Vec<_>>();
        (slices, instants, timeline.flows.clone())
    };
    let recorded = |recorded: Recorded, run: fn()| {
        let buffer = Buffer::default();
        let capture = Capture::default();
        trace((buffer.perfetto(), capture.clone()), recorded, run);

        (laid(&capture.timeline()), laid(&buffer.decoded()))
    };

    let (captured, decoded) = recorded(Recorded::Costs(&[]), || {
        profile!("outer", group = "one");
        for round in 0..2_u64 {
            profile!("inner", round = round);
            sample!("inner::round", round);
        }
    });
    assert_eq!(captured.0.len(), 3, "{captured:#?}");
    assert_eq!(captured.1.len(), 2, "{captured:#?}");
    assert_eq!(captured, decoded);

    let (captured, decoded) = recorded(Recorded::Judgments, || {
        let _outer = judged!("outer", "one");
        for round in 0..2_u64 {
            let inner = judged!("inner", round, flow_in = (round == 1).then_some(5));
            inner.outcome(Outcome::Holds);
            if round == 0 {
                inner.held().flow_out(5);
            }
        }
    });
    assert_eq!(captured.0.len(), 3, "{captured:#?}");
    assert_eq!(captured.2, [Flow { from: 1, to: 2 }]);
    assert_eq!(captured, decoded);
}
