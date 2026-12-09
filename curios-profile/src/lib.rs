//! Programmatic profiling for the Curios workspace: the recorder of what `curios-tracing`'s `profile!`, `sample!` and `judged!` instrument, written as Perfetto's trace.
//!
//! Every build carries the instrumentation, and nothing records unless a caller installs a recorder: a measurement point no recorder listens to costs one relaxed load. This crate implements `tracing`'s subscriber, reached through `curios-tracing` as the macros are:
//!
//! - [`trace()`] and [`install`] are the two scopings of the recorder, which hands each span boundary and event to a [`Sink`] as it happens, one [`Record`] each. `trace` runs one closure under it and leaves the process-global default alone; `install` *is* that default, for a binary whose scope is the whole invocation because it has no closure to wrap. Both take the sink from their caller — the [`Perfetto`] writer, a packet sequence and a track for each thread that records, or a consumer's own — and the [`Tally`]s, the counts their program keeps for each thread, which ride each slice beside the allocator's; they are the only producers.
//! - `test_support`, behind the `test-support` feature, is what a suite reads a recording by: every slice and instant flat, as its thread recorded it, decoded from the packets or kept by a capture sink in the same process. Nothing here summarizes a stream: a question of one is asked of the file, by `trace_processor` or Perfetto's UI.
//! - The counting allocator, [`CountingAllocator`], adds the memory half of a report: a program that reads memory installs it as its `#[global_allocator]`, and it counts only while a recorder listens — `install`'s for the rest of the process, `trace`'s for its closure — or a measurement has asked with [`count_allocations`], so a slice carries what its thread took and what the process held while counting, and no run pays for a count nobody reads.
//!
//! Why profiling is configured in code and never from the environment, why every build carries it, why a third instrument measures magnitude beside time and bytes, why each thread counts what it takes and a program installs the allocator, why a program hands the recorder the counts it keeps, and why the library emits records rather than summaries are `README.md`'s decisions.

mod count;
use count::*;
pub use count::{
    CountingAllocator, allocated_bytes, allocation_count, count_allocations, peak_from_here,
};

mod perfetto;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_profile::test_support::Capture` says at its use site that the caller reached for scaffolding rather than product API.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

mod trace;
#[cfg(any(test, feature = "test-support"))]
use trace::*;
pub use trace::{
    Counts, Destination, Mark, Perfetto, Reading, Record, Recorded, Sink, Tally, Value, install,
    trace,
};
