//! What the writer puts in the file: a sequence a thread, opened with its defaults and stamped in steps, a span's slices on its thread's track, a name and a string interned once, the fields a span and a sample carry, what a span concluded written where its slice ends, a link recorded onto it a flow out of that end, the allocator's readings where it counts and a thread's own allocations, a tally its program hands it, a filed stream kept whole and started over, and a stream ended at the first write that fails.

use {
    super::*,
    crate::test_support::*,
    curios_common::test_support::*,
    curios_tracing::{OUTCOME, Outcome, QUESTION, judged, profile, sample},
    std::{
        cell::Cell,
        collections::BTreeSet,
        io::Read,
        sync::{Arc, Mutex},
        time::Duration,
    },
};

thread_local! {
    /// A count a test keeps for its thread, which [`COUNTED`] hands the recorder as a tally.
    static KEPT: Cell<u64> = const { Cell::new(0) };
}

/// The count [`KEPT`] holds on the calling thread.
fn kept() -> u64 {
    KEPT.with(Cell::get)
}

/// [`KEPT`] grown by `by` on the calling thread.
fn keep(by: u64) {
    KEPT.with(|kept| kept.set(kept.get() + by));
}

/// The one tally the tests that read one hand the recorder.
const COUNTED: &[Tally] = &[Tally {
    name: "counted",
    read: kept,
}];

/// A destination that keeps its bytes in memory, so a test can read what was written without a file.
#[derive(Clone, Default)]
struct Buffer(Arc<Mutex<Vec<u8>>>);

impl Buffer {
    fn packets(&self) -> Vec<TracePacket> {
        Trace::decode(self.0.lock().expect("buffer lock").as_slice())
            .expect("a whole stream is a trace")
            .packet
    }

    fn perfetto(&self) -> Perfetto {
        Perfetto::new(Destination::Stream(Box::new(self.clone())))
            .expect("a stream destination opens")
    }

    fn decoded(&self) -> Timeline {
        decoded(&self.0.lock().expect("buffer lock")).expect("the stream decodes")
    }
}

/// The sequence a packet is on.
fn sequence_of(packet: &TracePacket) -> u32 {
    match packet.optional_trusted_packet_sequence_id {
        Some(trace_packet::OptionalTrustedPacketSequenceId::TrustedPacketSequenceId(id)) => id,
        None => panic!("every packet names its sequence"),
    }
}

/// The packets that open a thread's sequence, each with the defaults it states.
fn opened(packets: &[TracePacket]) -> Vec<(u32, &TrackEventDefaults)> {
    packets
        .iter()
        .filter_map(|packet| {
            let defaults = packet.trace_packet_defaults.as_ref()?;
            Some((
                sequence_of(packet),
                defaults
                    .track_event_defaults
                    .as_ref()
                    .expect("a thread's defaults name its track"),
            ))
        })
        .collect()
}

impl Write for Buffer {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0.lock().expect("buffer lock").extend_from_slice(bytes);

        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

fn events(packets: &[TracePacket]) -> Vec<&TrackEvent> {
    packets
        .iter()
        .filter_map(|packet| match &packet.data {
            Some(trace_packet::Data::TrackEvent(event)) => Some(event),
            _ => None,
        })
        .collect()
}

fn tracks(packets: &[TracePacket]) -> Vec<&TrackDescriptor> {
    packets
        .iter()
        .filter_map(|packet| match &packet.data {
            Some(trace_packet::Data::TrackDescriptor(track)) => Some(track),
            _ => None,
        })
        .collect()
}

fn interned(packets: &[TracePacket]) -> InternedData {
    let mut all = InternedData::default();
    for interned in packets
        .iter()
        .filter_map(|packet| packet.interned_data.clone())
    {
        all.event_names.extend(interned.event_names);
        all.event_categories.extend(interned.event_categories);
        all.debug_annotation_names
            .extend(interned.debug_annotation_names);
        all.debug_annotation_string_values
            .extend(interned.debug_annotation_string_values);
    }
    all
}

// One span's life, in the order the file states it: the process's sequence cleared and the process described first, then the thread's sequence opened with its track as its events' default, the span's name interned, and a slice begun and ended on that sequence, which names no track of its own.
#[test]
fn a_span_is_written_as_a_slice_begun_and_ended_on_its_thread_s_track() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        profile!("outer");
    });

    let packets = buffer.packets();
    assert_eq!(
        packets[0].sequence_flags,
        Some(trace_packet::SequenceFlags::SeqIncrementalStateCleared as u32)
    );
    let thread = tracks(&packets)
        .into_iter()
        .find(|track| track.thread.is_some())
        .expect("the thread's track")
        .uuid();
    let [(sequence, defaults)] = opened(&packets)[..] else {
        panic!("one thread's sequence opens");
    };
    assert_eq!(defaults.track_uuid, Some(thread));
    let kinds = packets
        .iter()
        .filter_map(|packet| match &packet.data {
            Some(trace_packet::Data::TrackEvent(event)) => {
                Some((event.r#type(), sequence_of(packet)))
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(
        kinds,
        [
            (track_event::Type::SliceBegin, sequence),
            (track_event::Type::SliceEnd, sequence)
        ]
    );
    assert_eq!(
        interned(&packets)
            .event_names
            .iter()
            .map(|name| name.name())
            .collect::<Vec<_>>(),
        ["outer"]
    );
}

// A name is interned once however many spans it names: every later slice refers to it by its id, which keeps every other packet narrow.
#[test]
fn a_name_is_interned_once_however_many_spans_it_names() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        for _ in 0..3 {
            profile!("repeated");
        }
    });

    let packets = buffer.packets();
    assert_eq!(interned(&packets).event_names.len(), 1);
    assert_eq!(
        events(&packets)
            .iter()
            .filter(|event| event.r#type() == track_event::Type::SliceBegin)
            .count(),
        3
    );
}

// Every field is written, whatever its type and whatever its name, so a field added at a call site cannot be silently discarded; and a magnitude is written as `sample!` writes it, an instant carrying `value`.
#[test]
fn every_field_a_span_or_a_sample_carries_is_written() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        profile!("grouped", group = "Nat/add", extra = 7_u64);
        sample!("magnitude", 42_u64);
    });

    let packets = buffer.packets();
    let interned = interned(&packets);
    let name = |iid: u64| {
        interned
            .debug_annotation_names
            .iter()
            .find(|name| name.iid() == iid)
            .map(|name| name.name().to_string())
            .expect("an interned annotation name")
    };
    let text = |iid: u64| {
        interned
            .debug_annotation_string_values
            .iter()
            .find(|text| text.iid() == iid)
            .map(|text| String::from_utf8_lossy(text.str()).into_owned())
            .expect("an interned string")
    };
    let written = events(&packets)
        .into_iter()
        .filter(|event| event.r#type() != track_event::Type::SliceEnd)
        .flat_map(|event| event.debug_annotations.iter())
        .map(|annotation| {
            let Some(debug_annotation::NameField::NameIid(iid)) = annotation.name_field else {
                panic!("an annotation's name is interned");
            };
            let value = match annotation.value {
                Some(debug_annotation::Value::StringValueIid(iid)) => text(iid),
                Some(debug_annotation::Value::UintValue(value)) => value.to_string(),
                ref other => panic!("an unexpected value {other:?}"),
            };
            (name(iid), value)
        })
        .collect::<Vec<_>>();
    assert_eq!(
        written,
        [
            ("group".to_string(), "Nat/add".to_string()),
            ("extra".to_string(), "7".to_string()),
            ("value".to_string(), "42".to_string()),
        ]
    );
}

// A string value many spans carry is written once, and each slice refers to it by its id: a term a span carries, settled again and again, costs the stream its text once.
#[test]
fn a_string_value_many_spans_carry_is_written_once() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        for _ in 0..3 {
            profile!("settled", key = "the same term");
        }
    });

    let packets = buffer.packets();
    let strings = interned(&packets).debug_annotation_string_values;
    assert_eq!(strings.len(), 1);
    assert_eq!(strings[0].str(), b"the same term");
}

// A slice's beginning and end carry the allocator's four readings, one for each counter track its sequence's defaults name, the thread's two written as steps: the end's step of allocated bytes is what the thread took while the span was entered, its own allocation and none of the recorder's.
#[test]
fn a_slice_carries_the_allocator_readings() {
    const HELD: usize = 4 * 1024 * 1024;

    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        profile!("holds");
        let held = vec![0_u8; HELD];

        drop(held);
    });

    let packets = buffer.packets();
    let counters = tracks(&packets)
        .into_iter()
        .filter(|track| track.counter.is_some())
        .map(|track| track.uuid())
        .collect::<BTreeSet<_>>();
    assert_eq!(counters.len(), Counter::ALL.len());
    let [(_, defaults)] = opened(&packets)[..] else {
        panic!("one thread's sequence opens");
    };
    assert_eq!(
        defaults
            .extra_counter_track_uuids
            .iter()
            .copied()
            .collect::<BTreeSet<_>>(),
        counters
    );
    let ended = events(&packets)
        .into_iter()
        .find(|event| event.r#type() == track_event::Type::SliceEnd)
        .expect("the slice ends");
    assert_eq!(ended.extra_counter_values.len(), Counter::ALL.len());
    assert_eq!(
        ended.extra_counter_values[0] as usize, HELD,
        "the end's step reads what the span allocated: {:?}",
        ended.extra_counter_values
    );
}

// No span is charged the recorder's own work: one whose work allocates nothing, entered around spans and samples whose work allocates nothing either, keeps no byte and no trip through the allocator, whatever the recorder took to write them down.
#[test]
fn a_span_is_charged_nothing_the_recorder_takes() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        profile!("around");
        for round in 0..64_u64 {
            profile!("inside", round = round);
            sample!("inside::round", round);
        }
    });

    let timeline = buffer.decoded();
    for slice in &timeline.slices {
        let (Some(began), Some(ended)) = (
            slice.began.counts,
            slice.ended.as_ref().and_then(|ended| ended.counts),
        ) else {
            panic!("the slice {} carries the allocator's counts", slice.name);
        };
        assert_eq!(
            (
                ended.allocated - began.allocated,
                ended.allocations - began.allocations
            ),
            (0, 0),
            "{}",
            slice.name
        );
    }
}

// A slice carries each tally its program handed the recorder at both its boundaries, so what a span's work added is their difference, its children's within it, and the part of that its own is what is left of it past what the slices begun inside it added: no child's is its own.
#[test]
fn a_span_carries_what_its_work_added_to_each_tally() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(COUNTED), || {
        profile!("outer");
        keep(3);
        for _ in 0..2 {
            profile!("inner");
            keep(5);
        }
    });

    let timeline = buffer.decoded();
    let added = |slice: &Slice| slice.added("counted").expect("the slice carries the tally");
    assert_eq!(
        timeline
            .slices
            .iter()
            .map(|slice| (slice.name.as_str(), added(slice)))
            .collect::<Vec<_>>(),
        [("outer", 13), ("inner", 5), ("inner", 5)]
    );
    let inside = timeline
        .inside(0)
        .map(|(_, inner)| added(inner))
        .sum::<u64>();
    assert_eq!(added(&timeline.slices[0]) - inside, 3);
}

// A span is charged what its own thread took, read back through the stream: another thread's allocation made while it is entered is that thread's span's, and what its thread took before it entered is no part of it.
#[test]
fn a_span_is_charged_what_its_own_thread_allocated() {
    const HELD: usize = 4 * 1024 * 1024;

    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        let there = curios_tracing::heard(|| {
            profile!("there");
            drop(std::hint::black_box(vec![0_u8; HELD]));
        });
        drop(std::hint::black_box(vec![0_u8; 2 * HELD]));
        profile!("here");
        std::thread::scope(|scope| {
            scope.spawn(there);
        });
    });

    let timeline = buffer.decoded();
    let allocated = |name: &str| {
        timeline
            .named(name)
            .map(|slice| {
                slice
                    .allocated()
                    .expect("the slice carries the allocator's counts")
            })
            .sum::<u64>() as usize
    };
    assert!(allocated("there") >= HELD, "{}", allocated("there"));
    assert!(allocated("here") < HELD, "{}", allocated("here"));
}

// A thread's packets are stamped as steps on its sequence's clock, each from the one before: summed from where the sequence's opening packet stands, they reach the time its last packet was written, at least what the run slept and at most what it took.
#[test]
fn a_thread_s_packets_are_stamped_as_steps_from_the_one_before() {
    const SLEPT: Duration = Duration::from_millis(20);

    let buffer = Buffer::default();
    let began = Instant::now();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        for _ in 0..2 {
            profile!("sleeps");
            std::thread::sleep(SLEPT);
        }
    });
    let took = began.elapsed();

    let packets = buffer.packets();
    let [(sequence, _)] = opened(&packets)[..] else {
        panic!("one thread's sequence opens");
    };
    let last = packets
        .iter()
        .filter(|packet| sequence_of(packet) == sequence)
        .map(TracePacket::timestamp)
        .sum::<u64>();
    assert!(Duration::from_nanos(last) >= 2 * SLEPT, "{last}");
    assert!(Duration::from_nanos(last) <= took, "{last} past {took:?}");
}

// A recorder whose allocator does not count describes no counter track and carries no reading, so its stream reads no memory rather than memory of nought.
#[test]
fn a_recorder_whose_allocator_does_not_count_carries_no_reading() {
    let buffer = Buffer::default();
    let recorder = Recorder::new(Box::new(buffer.perfetto()), Recorded::Costs(&[]), false);
    curios_tracing::heard_by(recorder, || {
        profile!("uncounted");
    });

    let packets = buffer.packets();
    assert!(tracks(&packets).iter().all(|track| track.counter.is_none()));
    assert!(
        opened(&packets)
            .iter()
            .all(|(_, defaults)| defaults.extra_counter_track_uuids.is_empty())
    );
    assert!(
        events(&packets)
            .iter()
            .all(|event| event.extra_counter_values.is_empty())
    );
}

// Each thread that records opens a sequence of its own, whose defaults name a track of its own, so the spans of two threads are slices on two tracks, never one stack.
#[test]
fn two_threads_record_on_two_sequences_and_two_tracks() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Costs(&[]), || {
        let there = curios_tracing::heard(|| {
            profile!("there");
        });
        profile!("here");
        std::thread::scope(|scope| {
            scope.spawn(there);
        });
    });

    let packets = buffer.packets();
    let threads = tracks(&packets)
        .iter()
        .filter(|track| track.thread.is_some())
        .map(|track| track.uuid())
        .collect::<BTreeSet<_>>();
    assert_eq!(threads.len(), 2, "{threads:?}");
    let opened = opened(&packets);
    assert_eq!(
        opened
            .iter()
            .filter_map(|(_, defaults)| defaults.track_uuid)
            .collect::<BTreeSet<_>>(),
        threads
    );
    let used = packets
        .iter()
        .filter(|packet| matches!(packet.data, Some(trace_packet::Data::TrackEvent(_))))
        .map(sequence_of)
        .collect::<BTreeSet<_>>();
    assert_eq!(
        used,
        opened
            .iter()
            .map(|(sequence, _)| *sequence)
            .collect::<BTreeSet<_>>()
    );
    assert_eq!(used.len(), 2, "{used:?}");
}

// A filed stream is one file and holds every packet its run wrote, however many: nothing is set aside while the run goes on, so what a reader counts in the file is what happened. The directories that lead to the file are made with it.
#[test]
fn a_filed_stream_keeps_every_packet_its_run_wrote() {
    const SPANS: usize = 2_000;
    let directory = Temporary::new("profile", "whole");
    let path = directory.join("nested").join("profile.pftrace");

    trace(
        Perfetto::new(Destination::File(path.clone())).expect("a file destination opens"),
        Recorded::Costs(&[]),
        || {
            for _ in 0..SPANS {
                profile!("churn");
            }
        },
    );

    let mut bytes = Vec::new();
    File::open(&path)
        .expect("the stream's file")
        .read_to_end(&mut bytes)
        .expect("the stream reads");
    let packets = Trace::decode(bytes.as_slice())
        .expect("a whole stream is a trace")
        .packet;

    assert_eq!(
        events(&packets)
            .iter()
            .filter(|event| event.r#type() == track_event::Type::SliceBegin)
            .count(),
        SPANS
    );
    assert_eq!(
        std::fs::read_dir(path.parent().expect("the file has a directory"))
            .expect("the directory lists")
            .count(),
        1,
        "the stream is the one file"
    );
}

// A file destination starts its stream over: an earlier run's packets left at the path would be read in front of this run's, a certification's ahead of the next one's.
#[test]
fn opening_a_file_destination_starts_the_stream_over() {
    let directory = Temporary::new("profile", "started-over");
    let path = directory.join("profile.pftrace");
    trace(
        Perfetto::new(Destination::File(path.clone())).expect("a file destination opens"),
        Recorded::Costs(&[]),
        || {
            profile!("earlier");
        },
    );

    trace(
        Perfetto::new(Destination::File(path.clone())).expect("a file destination opens"),
        Recorded::Costs(&[]),
        || {
            profile!("later");
        },
    );

    let names = decoded_at(&path)
        .expect("the stream decodes")
        .slices
        .into_iter()
        .map(|slice| slice.name)
        .collect::<Vec<_>>();
    assert_eq!(names, ["later"]);
}

/// A destination with room for `room` bytes: the write that would pass it is refused, as a full disk refuses one, and it counts each write asked of it after that.
#[derive(Clone)]
struct Filling {
    taken: Arc<Mutex<Vec<u8>>>,
    room: usize,
    refused: Arc<Mutex<bool>>,
    after: Arc<Mutex<usize>>,
}

impl Write for Filling {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let mut refused = self.refused.lock().expect("refusal lock");
        if *refused {
            *self.after.lock().expect("count lock") += 1;
        }
        let mut taken = self.taken.lock().expect("buffer lock");
        if !*refused && taken.len() + bytes.len() > self.room {
            *refused = true;
            return Err(io::Error::other("the destination is full"));
        }
        taken.extend_from_slice(bytes);

        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

// The first write that fails ends the stream and the run goes on: nothing is written after it, so the file is a whole prefix of the run, read up to its last whole packet as a killed run's is, never a stream with packets missing from its middle. What the write failed with is kept for whoever asked for the trace. The control is a destination with room for all of it, which keeps nothing.
#[test]
fn a_write_that_fails_ends_the_stream_and_the_run_goes_on() {
    let filling = Filling {
        taken: Arc::default(),
        room: 512,
        refused: Arc::default(),
        after: Arc::default(),
    };
    let perfetto = Perfetto::new(Destination::Stream(Box::new(filling.clone())))
        .expect("a stream destination opens");
    let cut = perfetto.cut();
    let ran = trace(perfetto, Recorded::Costs(&[]), || {
        for _ in 0..200 {
            profile!("fills", group = "the disk");
        }
        "returned"
    });

    assert_eq!(ran, "returned");
    assert!(*filling.refused.lock().expect("refusal lock"));
    assert_eq!(
        *filling.after.lock().expect("count lock"),
        0,
        "written past a failed write"
    );
    Trace::decode(filling.taken.lock().expect("buffer lock").as_slice())
        .expect("what was written is a whole prefix");
    assert_eq!(
        cut.get().map(ToString::to_string).as_deref(),
        Some("the destination is full")
    );

    let whole = Buffer::default().perfetto();
    let cut = whole.cut();
    trace(whole, Recorded::Costs(&[]), || {
        profile!("fills", group = "the disk");
    });
    assert!(cut.get().is_none());
}

// What a judgment concluded is known only once its rule returns, so it is recorded onto the span while the slice is open and written where the slice ends, the question where it begins.
#[test]
fn an_outcome_recorded_while_a_span_is_entered_ends_its_slice() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Judgments, || {
        let judged = judged!("convert", "Nat ≡ Bool");
        judged.outcome(Outcome::Mismatch);
    });

    let packets = buffer.packets();
    let ending = events(&packets)
        .into_iter()
        .find(|event| event.r#type() == track_event::Type::SliceEnd)
        .expect("the slice ends");
    assert_eq!(ending.debug_annotations.len(), 1);
    let timeline = buffer.decoded();
    let [judged] = &timeline.slices[..] else {
        panic!("one judgment in {timeline:#?}");
    };
    assert_eq!(
        (judged.name.as_str(), judged.began.field(QUESTION)),
        ("convert", Some("Nat ≡ Bool"))
    );
    assert_eq!(
        judged.ended.as_ref().and_then(|ended| ended.field(OUTCOME)),
        Some(Outcome::Mismatch.name())
    );
}

// A link is a flow and never an argument: each id recorded onto a span while its slice is open is a flow that slice's end opens, and the id a span is created with is ended where its slice begins, so a judgment leads to each judgment it links to, however many.
#[test]
fn a_link_recorded_onto_a_span_is_a_flow_out_of_its_slice_s_end() {
    let buffer = Buffer::default();
    trace(buffer.perfetto(), Recorded::Judgments, || {
        let poser = judged!("conversion", "(?a, 1) ≡ (1, ?b)");
        poser.held().flow_out(1);
        poser.held().flow_out(2);
        poser.outcome(Outcome::Reduced);
        drop(poser);
        for (flow, question) in [(1_u64, "?a ≡ 1"), (2, "1 ≡ ?b")] {
            judged!("conversion", question, flow_in = Some(flow)).outcome(Outcome::Holds);
        }
    });

    let packets = buffer.packets();
    let flows = events(&packets)
        .into_iter()
        .map(|event| (event.flow_ids.clone(), event.terminating_flow_ids.clone()))
        .filter(|(opening, ending)| !opening.is_empty() || !ending.is_empty())
        .collect::<Vec<_>>();
    assert_eq!(
        flows,
        [(vec![1, 2], vec![]), (vec![], vec![1]), (vec![], vec![2])]
    );
    let timeline = buffer.decoded();
    assert_eq!(
        timeline.flows,
        [Flow { from: 0, to: 1 }, Flow { from: 0, to: 2 }]
    );
}

// A span is heard of only between its creation and its close, and the tracing layer creates each span it closes: a close of a number no live span holds is a defect, and stops naming the rule where a silent one would pass as a span forgotten.
#[test]
#[should_panic(expected = "a span is heard of only between its creation and its close")]
fn a_span_closing_that_was_never_created_stops_naming_the_rule() {
    let recorder = Recorder::new(
        Box::new(Buffer::default().perfetto()),
        Recorded::Costs(&[]),
        false,
    );

    curios_tracing::Recorder::closed(&recorder, 1);
}

// A flow drawn out of a judgment whose slice has ended is opened where its next slice ends, so one drawn out of a judgment entered as no other has no slice to open it: the recorder stops where that span closes, naming its site.
#[test]
#[should_panic(expected = "the span `conversion` of")]
fn a_span_closing_with_a_flow_no_slice_wrote_stops_naming_it() {
    trace(Buffer::default().perfetto(), Recorded::Judgments, || {
        let poser = judged!("conversion", "(?a, 1) ≡ (1, ?b)");
        let held = poser.held();
        poser.outcome(Outcome::Reduced);
        drop(poser);
        held.flow_out(1);
    });
}

// A recorder takes a run's costs or a declaration's judgments, and what one takes the other leaves out: a judgment's slice is never charged as a cost, nor a cost read as a judgment.
#[test]
fn a_recorder_takes_the_costs_or_the_judgments_and_leaves_out_the_other() {
    let recorded = |recorded: Recorded| {
        let buffer = Buffer::default();
        trace(buffer.perfetto(), recorded, || {
            profile!("compiles");
            judged!("convert", "Nat ≡ Nat").outcome(Outcome::Holds);
        });

        buffer
            .decoded()
            .slices
            .into_iter()
            .map(|slice| {
                (
                    slice.name.clone(),
                    slice.field(QUESTION).map(str::to_string),
                )
            })
            .collect::<Vec<_>>()
    };

    assert_eq!(
        recorded(Recorded::Costs(&[])),
        [("compiles".to_string(), None)]
    );
    assert_eq!(
        recorded(Recorded::Judgments),
        [("convert".to_string(), Some("Nat ≡ Nat".to_string()))]
    );
}
