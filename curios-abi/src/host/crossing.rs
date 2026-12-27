//! How each Rust type a host's row is written in crosses the wire — the knowledge the table's rows read off their types rather than spell as columns.
//!
//! An operand type states the [`WireType`] it arrives as ([`WireOperand`]). A payload states the slots a success fills, the values it fills them with, and the padding a reply without it fills them with ([`WirePayload`]). A reply type, built around a payload, states what crosses back, short of the one label its row states, and the values it crosses with ([`WireReply`]): a bare payload crosses as its own slots; `Result<T, Failure>` puts a status ahead of them, as do `Result<Option<T>, Failure>`, a stream whose `None` is its end, and `Option<T>`, a lookup whose `None` is absence; `Result<T, TreeFailure>` puts the entry a walk of a tree stopped at between the two; `Result<T, Refusal>` crosses as its payload, its host free to refuse the call instead; and [`ExitAsked`] crosses nothing, its call returning and the run keeping its code. The generic shapes are disjoint because no `Option` or `Result` is a payload, which coherence holds rather than a comment.
//!
//! A reply crosses as values of its own types, one a slot, with no list between: a lone value, a tuple, or either behind a status ([`AfterStatus`]). The runtime writes them into wasm values, and reads off those same types the wire types it answers the row at, so a payload whose slots state others is refused where its row is linked: this leaf names no wasm value.
//!
//! **A reply may come later.** A row whose host answers it later is written with [`Later`] around its reply, which crosses as that reply does once it has come; [`RowReply`] reads either back as what crosses and when. No reply is a `Later`, which coherence holds as it holds the rest.

use {
    super::{
        ChildExit, ChildHandles, ClockReading, CommandLine, ExitAsked, Failure, FileStat, Handle,
        Held, Mode, Refusal, SerialFlow, SerialOp, SerialParity, StdioMode, TreeFailure, TtySize,
        WireBool, WireByte, WireBytes, WireFlt, WireHandle, WireInt, WireList, WireNat, WireOption,
        WireResults, WireReturn, WireType, Wired,
    },
    crate::StatusCodes,
    std::{
        convert::identity,
        pin::Pin,
        task::{Context, Poll},
    },
};

#[cfg(test)]
mod tests;

/// A type that crosses the wire, as its wire type: a row's operand, a value a reply carries, and what an embedder's answer takes and gives. It names the wire type as a type ([`Wired`]), its constant read off it, so a runtime computes the form the type crosses in from that and from nothing the type states again.
pub trait WireOperand {
    type Wire: Wired;
    const WIRE: WireType = <Self::Wire as Wired>::WIRE;
}

impl WireOperand for Handle {
    type Wire = WireHandle;
}

impl WireOperand for u64 {
    type Wire = WireNat;
}

impl WireOperand for i64 {
    type Wire = WireInt;
}

impl WireOperand for bool {
    type Wire = WireBool;
}

impl WireOperand for u8 {
    type Wire = WireByte;
}

impl WireOperand for f64 {
    type Wire = WireFlt;
}

/// A byte string crosses as a boxed slice, so that no `Vec` is a single value and every `Vec<T>` is a list.
impl WireOperand for Box<[u8]> {
    type Wire = WireBytes;
}

impl WireOperand for Mode {
    type Wire = WireNat;
}

impl WireOperand for StdioMode {
    type Wire = WireNat;
}

impl WireOperand for SerialParity {
    type Wire = WireNat;
}

impl WireOperand for SerialFlow {
    type Wire = WireNat;
}

impl WireOperand for SerialOp {
    type Wire = WireNat;
}

/// A list of a type a list holds ([`Held`]).
impl<T: WireOperand<Wire: Held>> WireOperand for Vec<T> {
    type Wire = WireList<T::Wire>;
}

/// An option of a type an option holds ([`Held`]).
impl<T: WireOperand<Wire: Held>> WireOperand for Option<T> {
    type Wire = WireOption<T::Wire>;
}

/// A handle's slot in a reply: the handle, or null where the reply carries none.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HandleSlot(pub Option<Handle>);

impl WireOperand for HandleSlot {
    type Wire = WireHandle;
}

/// The values of a reply that carries a status: the status, then the payload's.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AfterStatus<V> {
    pub status: u64,
    pub payload: V,
}

/// How a call comes back: with the values of its reply, with an exit asked beside them, whose code the run keeps, or refused by a host that could not answer it.
#[derive(Debug, PartialEq, Eq)]
pub enum Encoded<V> {
    Reply(V),
    Exit(u8, V),
    Refused(String),
}

/// The slots a payload fills, in the order they cross, as its type states them. `L` is what a row states to label them.
pub enum PayloadSlots<L> {
    /// No slot.
    None,
    /// One value. It has no label of its own: alone it crosses bare, and beside a status it crosses under the name read off what its row states.
    Value(WireType, fn(L) -> &'static str),
    /// Several fields, each under its field's name, which is what the guest projects: the first, the second, then the rest.
    Fields(
        (&'static str, WireType),
        (&'static str, WireType),
        Vec<(&'static str, WireType)>,
    ),
}

/// The slot of a status, ahead of whatever a reply carries behind it.
const STATUS: (&str, WireType) = ("status", WireType::Nat);

/// The slot of the entry a walk of a tree stopped at.
const ENTRY_AT: (&str, WireType) = ("entry", <Option<Box<[u8]>>>::WIRE);

fn labelled((label, wire_type): (&'static str, WireType)) -> (String, WireType) {
    (label.to_string(), wire_type)
}

impl<L> PayloadSlots<L> {
    /// The results a reply of the payload alone crosses as.
    fn alone(self) -> WireResults {
        match self {
            PayloadSlots::None => WireResults::none(),
            PayloadSlots::Value(wire_type, _) => WireResults::single(wire_type),
            PayloadSlots::Fields(first, second, rest) => WireResults::record(
                labelled(first),
                labelled(second),
                rest.into_iter().map(labelled).collect(),
            ),
        }
    }

    /// The slots behind a status, a lone value under the name `label` gives it.
    fn behind_a_status(self, label: L) -> Vec<(String, WireType)> {
        match self {
            PayloadSlots::None => Vec::new(),
            PayloadSlots::Value(wire_type, name) => vec![labelled((name(label), wire_type))],
            PayloadSlots::Fields(first, second, rest) => [first, second]
                .into_iter()
                .chain(rest)
                .map(labelled)
                .collect(),
        }
    }

    /// The results a reply crosses as that carries a status: the status first, alone where the payload has no slot, then the payload's slots.
    fn after_status(self, label: L) -> WireResults {
        let mut slots = self.behind_a_status(label).into_iter();

        match slots.next() {
            None => WireResults::single(STATUS.1),
            Some(first) => WireResults::record(labelled(STATUS), first, slots.collect()),
        }
    }

    /// The results a reply crosses as that says where a walk of a tree stopped: the status, the entry, then the payload's slots.
    fn after_entry(self, label: L) -> WireResults {
        WireResults::record(
            labelled(STATUS),
            labelled(ENTRY_AT),
            self.behind_a_status(label),
        )
    }
}

/// What a successful call carries: the slots it fills, the values it fills them with, and what a reply without it fills them with.
pub trait WirePayload: Sized {
    /// What a row states for every slot to have a label where one is read: a name for a lone value, and nothing for a payload of no slot or of fields that name themselves.
    type Label;

    fn slots() -> PayloadSlots<Self::Label>;

    /// What fills the slots, in order: nothing, one value, or a tuple of one a field.
    type Values;

    fn values(self) -> Self::Values;

    /// What fills the slots of a reply that carries no payload — a failure, an end of stream or an absence. The values are inert: the guest reads the status first and never projects them.
    fn padding() -> Self::Values;
}

impl WirePayload for () {
    type Label = ();
    type Values = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::None
    }

    fn values(self) {}

    fn padding() {}
}

impl WirePayload for u64 {
    type Label = &'static str;
    type Values = Self;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn values(self) -> Self::Values {
        self
    }

    fn padding() -> Self::Values {
        0
    }
}

impl WirePayload for Box<[u8]> {
    type Label = &'static str;
    type Values = Self;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn values(self) -> Self::Values {
        self
    }

    fn padding() -> Self::Values {
        Box::default()
    }
}

/// A handle pads as null, which is no handle, so a successful one is never its padding.
impl WirePayload for Handle {
    type Label = &'static str;
    type Values = HandleSlot;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn values(self) -> Self::Values {
        HandleSlot(Some(self))
    }

    fn padding() -> Self::Values {
        HandleSlot(None)
    }
}

impl WirePayload for Vec<u64> {
    type Label = &'static str;
    type Values = Self;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn values(self) -> Self::Values {
        self
    }

    fn padding() -> Self::Values {
        Vec::new()
    }
}

impl WirePayload for Vec<Box<[u8]>> {
    type Label = &'static str;
    type Values = Self;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn values(self) -> Self::Values {
        self
    }

    fn padding() -> Self::Values {
        Vec::new()
    }
}

impl WirePayload for ClockReading {
    type Label = ();
    type Values = (i64, u64);

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("secs", WireType::Int),
            ("nanos", WireType::Nat),
            Vec::new(),
        )
    }

    fn values(self) -> Self::Values {
        (self.secs, self.nanos)
    }

    fn padding() -> Self::Values {
        (0, 0)
    }
}

impl WirePayload for TtySize {
    type Label = ();
    type Values = (u64, u64);

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(("cols", WireType::Nat), ("rows", WireType::Nat), Vec::new())
    }

    fn values(self) -> Self::Values {
        (self.cols, self.rows)
    }

    fn padding() -> Self::Values {
        (0, 0)
    }
}

/// The kind crosses as its `FileKindCodes` code.
impl WirePayload for FileStat {
    type Label = ();
    type Values = (u64, u64, i64, u64);

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("kind", WireType::Nat),
            ("size", WireType::Nat),
            vec![
                ("mtime_secs", WireType::Int),
                ("mtime_nanos", WireType::Nat),
            ],
        )
    }

    fn values(self) -> Self::Values {
        (
            self.kind.code(),
            self.size,
            self.mtime_secs,
            self.mtime_nanos,
        )
    }

    fn padding() -> Self::Values {
        (0, 0, 0, 0)
    }
}

/// An exit crosses as the pair `(code, signal)`, the field that does not apply zero: `signal` is nonzero exactly when a signal ended the child. The code crosses as the byte it is, the status every host hands a parent whole.
impl WirePayload for ChildExit {
    type Label = ();
    type Values = (u8, u64);

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("code", WireType::Byte),
            ("signal", WireType::Nat),
            Vec::new(),
        )
    }

    fn values(self) -> Self::Values {
        match self {
            ChildExit::Code(code) => (code, 0),
            ChildExit::Signal(signal) => (0, u64::from(signal.get())),
        }
    }

    fn padding() -> Self::Values {
        (0, 0)
    }
}

/// A stream the call did not pipe crosses as null, the padding a failure fills every slot with: which streams a success holds is the call's to say.
impl WirePayload for ChildHandles {
    type Label = ();
    type Values = (HandleSlot, HandleSlot, HandleSlot, HandleSlot);

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("child", WireType::Handle),
            ("stdin", WireType::Handle),
            vec![("stdout", WireType::Handle), ("stderr", WireType::Handle)],
        )
    }

    fn values(self) -> Self::Values {
        (
            HandleSlot(Some(self.child)),
            HandleSlot(self.stdin),
            HandleSlot(self.stdout),
            HandleSlot(self.stderr),
        )
    }

    fn padding() -> Self::Values {
        (
            HandleSlot(None),
            HandleSlot(None),
            HandleSlot(None),
            HandleSlot(None),
        )
    }
}

/// The name crosses beside the list of the arguments, a slot of its own.
impl WirePayload for CommandLine {
    type Label = ();
    type Values = (Box<[u8]>, Vec<Box<[u8]>>);

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("program", <Box<[u8]>>::WIRE),
            ("arguments", <Vec<Box<[u8]>>>::WIRE),
            Vec::new(),
        )
    }

    fn values(self) -> Self::Values {
        (self.program, self.arguments)
    }

    fn padding() -> Self::Values {
        (Box::default(), Vec::new())
    }
}

/// What a reply's type states of what crosses back, short of the label a row states for it. `L` is that label.
pub enum ReplyShape<L> {
    /// A payload's slots alone.
    Alone(WireResults),
    /// A status, then a payload's slots.
    AfterStatus(PayloadSlots<L>),
    /// A status, the entry a walk of a tree stopped at, then a payload's slots.
    AfterEntry(PayloadSlots<L>),
}

impl<L> ReplyShape<L> {
    /// What the call comes back with, under the label its row states.
    pub fn returns(self, label: L) -> WireReturn {
        match self {
            ReplyShape::Alone(results) => WireReturn::Answers(results),
            ReplyShape::AfterStatus(slots) => WireReturn::Answers(slots.after_status(label)),
            ReplyShape::AfterEntry(slots) => WireReturn::Answers(slots.after_entry(label)),
        }
    }
}

/// A row's whole reply: what its call comes back with, and the values it crosses with.
pub trait WireReply: Sized {
    /// What a row states beside the reply's type, in its `yields` clause: the name of a lone value that crosses beside a status, and nothing for every other reply. A row that states a label its reply has no slot for, or none where it has one, hands [`ReplyShape::returns`] the wrong type and does not compile.
    type Label;

    /// A payload's own slots, a status ahead of them where the reply carries one, or nothing ever for a reply that ends the instance.
    fn shape() -> ReplyShape<Self::Label>;

    /// What crosses back, a value a slot.
    type Values;

    fn encode(self) -> Encoded<Self::Values>;
}

/// A status, then either the payload's values or its padding.
fn with_payload<T: WirePayload>(
    status: u64,
    payload: Option<T>,
) -> Encoded<AfterStatus<T::Values>> {
    Encoded::Reply(AfterStatus {
        status,
        payload: match payload {
            Some(value) => value.values(),
            None => T::padding(),
        },
    })
}

impl<T: WirePayload> WireReply for T {
    type Label = ();
    type Values = T::Values;

    fn shape() -> ReplyShape<()> {
        ReplyShape::Alone(T::slots().alone())
    }

    fn encode(self) -> Encoded<Self::Values> {
        Encoded::Reply(self.values())
    }
}

impl<T: WirePayload> WireReply for Result<T, Failure> {
    type Label = T::Label;
    type Values = AfterStatus<T::Values>;

    fn shape() -> ReplyShape<T::Label> {
        ReplyShape::AfterStatus(T::slots())
    }

    fn encode(self) -> Encoded<Self::Values> {
        match self {
            Ok(value) => with_payload(StatusCodes::OK, Some(value)),
            Err(failure) => with_payload::<T>(failure.code(), None),
        }
    }
}

/// The end of the stream crosses as `EOF` beside the payload's padding.
impl<T: WirePayload> WireReply for Result<Option<T>, Failure> {
    type Label = T::Label;
    type Values = AfterStatus<T::Values>;

    fn shape() -> ReplyShape<T::Label> {
        ReplyShape::AfterStatus(T::slots())
    }

    fn encode(self) -> Encoded<Self::Values> {
        match self {
            Ok(Some(value)) => with_payload(StatusCodes::OK, Some(value)),
            Ok(None) => with_payload::<T>(StatusCodes::EOF, None),
            Err(failure) => with_payload::<T>(failure.code(), None),
        }
    }
}

/// Absence crosses as `NOT_FOUND` beside the payload's padding.
impl<T: WirePayload> WireReply for Option<T> {
    type Label = T::Label;
    type Values = AfterStatus<T::Values>;

    fn shape() -> ReplyShape<T::Label> {
        ReplyShape::AfterStatus(T::slots())
    }

    fn encode(self) -> Encoded<Self::Values> {
        match self {
            Some(value) => with_payload(StatusCodes::OK, Some(value)),
            None => with_payload::<T>(Failure::NotFound.code(), None),
        }
    }
}

/// A walk's status, the entry it stopped at, which is none where it stopped at none, and the payload's values or its padding.
fn walked<T: WirePayload>(reply: Result<T, TreeFailure>) -> (u64, Option<Box<[u8]>>, T::Values) {
    match reply {
        Ok(value) => (StatusCodes::OK, None, value.values()),
        Err(TreeFailure { failure, entry }) => (failure.code(), entry, T::padding()),
    }
}

/// The removal of a tree: a status, and the entry it stopped at.
impl WireReply for Result<(), TreeFailure> {
    type Label = ();
    type Values = AfterStatus<Option<Box<[u8]>>>;

    fn shape() -> ReplyShape<()> {
        ReplyShape::AfterEntry(<() as WirePayload>::slots())
    }

    fn encode(self) -> Encoded<Self::Values> {
        let (status, payload, ()) = walked(self);

        Encoded::Reply(AfterStatus { status, payload })
    }
}

/// The listing of a tree: a status, the entry it stopped at, and the names.
impl WireReply for Result<Vec<Box<[u8]>>, TreeFailure> {
    type Label = &'static str;
    type Values = AfterStatus<(Option<Box<[u8]>>, Vec<Box<[u8]>>)>;

    fn shape() -> ReplyShape<&'static str> {
        ReplyShape::AfterEntry(<Vec<Box<[u8]>> as WirePayload>::slots())
    }

    fn encode(self) -> Encoded<Self::Values> {
        let (status, entry, names) = walked(self);

        Encoded::Reply(AfterStatus {
            status,
            payload: (entry, names),
        })
    }
}

/// A value, or a refusal: a row with no failure lane whose host could not answer is refused rather than answered with something the host does not have. The refusal never crosses, so the row returns exactly as its payload does.
impl<T: WirePayload> WireReply for Result<T, Refusal> {
    type Label = ();
    type Values = T::Values;

    fn shape() -> ReplyShape<()> {
        ReplyShape::Alone(T::slots().alone())
    }

    fn encode(self) -> Encoded<Self::Values> {
        match self {
            Ok(value) => Encoded::Reply(value.values()),
            Err(Refusal(sentence)) => Encoded::Refused(sentence),
        }
    }
}

/// An exit asked crosses nothing back: the call returns, and the run keeps the code.
impl WireReply for ExitAsked {
    type Label = ();
    type Values = ();

    fn shape() -> ReplyShape<()> {
        ReplyShape::Alone(<() as WirePayload>::slots().alone())
    }

    fn encode(self) -> Encoded<Self::Values> {
        Encoded::Exit(self.0, ())
    }
}

/// A reply that comes later: what a row's host answers where the reply is not there yet. The host files it and polls it between a program's turns, the call that asked suspending meanwhile on the handle it is filed under ([`HostOps::later`](super::HostOps::later)), and it crosses as `R` does once it has come.
pub struct Later<R>(Pin<Box<dyn Future<Output = R> + Send>>);

impl<R> Later<R> {
    /// The reply `future` comes to.
    pub fn new(future: impl Future<Output = R> + Send + 'static) -> Self {
        Self(Box::pin(future))
    }
}

impl<R> Future for Later<R> {
    type Output = R;

    fn poll(mut self: Pin<&mut Self>, context: &mut Context<'_>) -> Poll<R> {
        self.0.as_mut().poll(context)
    }
}

/// A row's reply as its host gives it.
pub enum Answered<R> {
    /// The reply, there at once.
    Now(R),
    /// The reply, to come.
    Later(Later<R>),
}

/// What a host's method for a row comes back with: a reply, given at once, or a [`Later`] one. Either crosses as its reply does, which is what the table reads a row's results off.
pub trait RowReply {
    type Reply: WireReply;

    fn answered(self) -> Answered<Self::Reply>;
}

impl<R: WireReply> RowReply for R {
    type Reply = R;

    fn answered(self) -> Answered<R> {
        Answered::Now(self)
    }
}

impl<R: WireReply> RowReply for Later<R> {
    type Reply = R;

    fn answered(self) -> Answered<R> {
        Answered::Later(self)
    }
}
