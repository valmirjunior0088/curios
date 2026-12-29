//! The contract shared across the host/guest boundary: the numeric wire codes of the statuses, open modes, file kinds, stdio wirings, serial parities, flows and operations, and standard streams, the [`ForeignFunction`] every `foreign` declaration is, with its import name and [`WireSignature`], the one no declaration states, which a test program reports through ([`test_report`]), and the [`ForeignStore`] a program's are handed to its embedder in, the table of the host's own operations, and the well-known import namespaces both ends link on (`ffi` for every declaration's row, `sys` for the emitter's `panic` alone).
//!
//! Both ends cite these definitions: `curios-native` when it answers each row the standard library declares with its method from the same table, decodes the operands and encodes the reply, and when it types the `ffi.*` imports, and the compiler when it mints `/sys`'s codes, checks a call's operands, and emits the wasm imports. This crate sits below every compiler stage and both runtimes — its only dependency is the shared foundation `curios-archive` — so the front-end and the runtime both import it without inverting the pipeline's layering. Why the host's table is authored once as typed rows and projected, why `exit` is a row that asks the run to end and returns, why the wire vocabulary nests no list, and why a function is its import name are `README.md`'s decisions.

mod codes;
use codes::*;
pub use codes::{Code, CodeSet, ErrnoCodes, StatusCodes, StdioCodes, code_sets};

mod host;
pub use host::{
    ADVANCE, AfterStatus, Answered, AnyCarrier, ArchivedForeignFunction, ArchivedForeignStore,
    ArchivedNamespace, ArchivedWireLeaf, ArchivedWireReference, ArchivedWireResults,
    ArchivedWireReturn, ArchivedWireScalar, ArchivedWireSignature, ArchivedWireType, Awaited,
    BytesCarrier, Carried, Carrier, ChildExit, ChildHandles, ClockReading, ClosedCode, CommandLine,
    DEADLOCK, DEFECT, ENTRY, ElemsCarrier, Encoded, Ended, ExitAsked, F64Carrier, Failure,
    FileKind, FileStat, FloatsCarrier, ForeignFunction, ForeignStore, Handle, HandleSlot, Held,
    HostFront, HostOp, HostOps, I32Carrier, I64Carrier, LANE_IN, Later, Listing, LongsCarrier,
    Mode, NEVER, Namespace, PANIC, PayloadSlots, Refusal, ReplyShape, ResultShape, RowReply, RunAs,
    SerialFlow, SerialOp, SerialParity, Settled, StdioMode, TEST_REPORT, Termination, Told,
    TreeFailure, TtySize, Waited, WireBool, WireByte, WireBytes, WireFlt, WireHandle, WireInt,
    WireLeaf, WireList, WireNat, WireOperand, WireOption, WirePayload, WireReference, WireReply,
    WireResults, WireReturn, WireScalar, WireShape, WireSignature, WireType, Wired, WordsCarrier,
    host_answers, test_report,
};
