//! How each Rust type a host's row is written in crosses the wire — the knowledge the table's rows read off their types rather than spell as columns.
//!
//! An operand type states the [`WireType`] it arrives as ([`WireOperand`]). A payload states the slots a success fills, how it fills them, and the padding a reply without it fills them with ([`WirePayload`]). A reply type, built around a payload, states what crosses back, short of the one label its row states, and encodes the whole reply ([`WireReply`]): a bare payload crosses as its own slots; `Result<T, Failure>` puts a status ahead of them, as do `Result<Option<T>, Failure>`, a stream whose `None` is its end, and `Option<T>`, a lookup whose `None` is absence; `Result<T, Refusal>` crosses as its payload, its host free to refuse the call instead; and [`Termination`] crosses nothing, its row one that does not return. The generic shapes are disjoint because no `Option` or `Result` is a payload, which coherence holds rather than a comment.
//!
//! A reply hands on each [`WireValue`] it crosses with as it encodes it, in slot order and with no list between, and says how it ended ([`Encoded`]). The runtime writes each into a wasm value as it takes it, and fails with an error of its own: this leaf names no wasm value, and the table's types agree with the bindings built from them by construction, since both are read off the same row.
//!
//! **A reply may come later.** A row whose host answers it later is written with [`Later`] around its reply, which crosses as that reply does once it has come; [`RowReply`] reads either back as what crosses and when. No reply is a `Later`, which coherence holds as it holds the rest.

use {
    super::{
        ChildExit, ChildHandles, ClockReading, CommandLine, Failure, FileStat, Handle, Held, Mode,
        Refusal, SerialFlow, SerialOp, SerialParity, StdioMode, Termination, TtySize, WireBool,
        WireByte, WireBytes, WireFlt, WireHandle, WireInt, WireList, WireNat, WireOption,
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

/// One value a reply crosses with, in the vocabulary a row's results are written in.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WireValue {
    Nat(u64),
    Int(i64),
    Byte(u8),
    Bytes(Box<[u8]>),
    /// A handle, or null where the reply carries none.
    Handle(Option<Handle>),
    NatList(Vec<u64>),
    BytesList(Vec<Box<[u8]>>),
}

/// How a reply was encoded: every value of it handed on, or none, where it is the termination a diverging reply is or the refusal of a call its host could not answer.
#[derive(Debug, PartialEq, Eq)]
pub enum Encoded {
    Reply,
    Terminate(u8),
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

    /// The results a reply crosses as that carries a status: the status first, alone where the payload has no slot, then the payload's slots, a lone value under the name `label` gives it.
    fn after_status(self, label: L) -> WireResults {
        let status = ("status".to_string(), WireType::Nat);

        match self {
            PayloadSlots::None => WireResults::single(status.1),
            PayloadSlots::Value(wire_type, name) => {
                WireResults::record(status, labelled((name(label), wire_type)), Vec::new())
            }
            PayloadSlots::Fields(first, second, rest) => WireResults::record(
                status,
                labelled(first),
                [second].into_iter().chain(rest).map(labelled).collect(),
            ),
        }
    }

    /// The wire type of each slot, in order.
    fn types(&self) -> Vec<WireType> {
        match self {
            PayloadSlots::None => Vec::new(),
            PayloadSlots::Value(wire_type, _) => vec![*wire_type],
            PayloadSlots::Fields(first, second, rest) => [first, second]
                .into_iter()
                .chain(rest)
                .map(|(_, wire_type)| *wire_type)
                .collect(),
        }
    }
}

/// What a successful call carries: the slots it fills, how it fills them, and what a reply without it fills them with.
pub trait WirePayload: Sized {
    /// What a row states for every slot to have a label where one is read: a name for a lone value, and nothing for a payload of no slot or of fields that name themselves.
    type Label;

    fn slots() -> PayloadSlots<Self::Label>;

    /// Hand each slot's value to `write`, in order, stopping at the first it fails on.
    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E>;

    /// Fill the slots of a reply that carries no payload — a failure, an end of stream or an absence. The values are inert: the guest reads the status first and never projects them.
    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E>;
}

impl WirePayload for () {
    type Label = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::None
    }

    fn encode<E>(self, _: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        Ok(())
    }

    fn pad<E>(_: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        Ok(())
    }
}

impl WirePayload for u64 {
    type Label = &'static str;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Nat(self))
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Nat(0))
    }
}

impl WirePayload for Box<[u8]> {
    type Label = &'static str;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Bytes(self))
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Bytes(Box::default()))
    }
}

/// A handle pads as null, which is no handle, so a successful one is never its padding.
impl WirePayload for Handle {
    type Label = &'static str;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Handle(Some(self)))
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Handle(None))
    }
}

impl WirePayload for Vec<u64> {
    type Label = &'static str;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::NatList(self))
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::NatList(Vec::new()))
    }
}

impl WirePayload for Vec<Box<[u8]>> {
    type Label = &'static str;

    fn slots() -> PayloadSlots<&'static str> {
        PayloadSlots::Value(Self::WIRE, identity)
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::BytesList(self))
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::BytesList(Vec::new()))
    }
}

impl WirePayload for ClockReading {
    type Label = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("secs", WireType::Int),
            ("nanos", WireType::Nat),
            Vec::new(),
        )
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [WireValue::Int(self.secs), WireValue::Nat(self.nanos)]
            .into_iter()
            .try_for_each(write)
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [WireValue::Int(0), WireValue::Nat(0)]
            .into_iter()
            .try_for_each(write)
    }
}

impl WirePayload for TtySize {
    type Label = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(("cols", WireType::Nat), ("rows", WireType::Nat), Vec::new())
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [WireValue::Nat(self.cols), WireValue::Nat(self.rows)]
            .into_iter()
            .try_for_each(write)
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [WireValue::Nat(0), WireValue::Nat(0)]
            .into_iter()
            .try_for_each(write)
    }
}

/// The kind crosses as its `FileKindCodes` code.
impl WirePayload for FileStat {
    type Label = ();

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

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [
            WireValue::Nat(self.kind.code()),
            WireValue::Nat(self.size),
            WireValue::Int(self.mtime_secs),
            WireValue::Nat(self.mtime_nanos),
        ]
        .into_iter()
        .try_for_each(write)
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [
            WireValue::Nat(0),
            WireValue::Nat(0),
            WireValue::Int(0),
            WireValue::Nat(0),
        ]
        .into_iter()
        .try_for_each(write)
    }
}

/// An exit crosses as the pair `(code, signal)`, the field that does not apply zero: `signal` is nonzero exactly when a signal ended the child. The code crosses as the byte it is, the status every host hands a parent whole.
impl WirePayload for ChildExit {
    type Label = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("code", WireType::Byte),
            ("signal", WireType::Nat),
            Vec::new(),
        )
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        let (code, signal) = match self {
            ChildExit::Code(code) => (code, 0),
            ChildExit::Signal(signal) => (0, u64::from(signal.get())),
        };

        [WireValue::Byte(code), WireValue::Nat(signal)]
            .into_iter()
            .try_for_each(write)
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [WireValue::Byte(0), WireValue::Nat(0)]
            .into_iter()
            .try_for_each(write)
    }
}

/// A stream the call did not pipe crosses as null, the padding a failure fills every slot with: which streams a success holds is the call's to say.
impl WirePayload for ChildHandles {
    type Label = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("child", WireType::Handle),
            ("stdin", WireType::Handle),
            vec![("stdout", WireType::Handle), ("stderr", WireType::Handle)],
        )
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        write(WireValue::Handle(Some(self.child)))?;
        [self.stdin, self.stdout, self.stderr]
            .map(WireValue::Handle)
            .into_iter()
            .try_for_each(write)
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [(); 4]
            .map(|()| WireValue::Handle(None))
            .into_iter()
            .try_for_each(write)
    }
}

/// The name crosses beside the list of the arguments, a slot of its own.
impl WirePayload for CommandLine {
    type Label = ();

    fn slots() -> PayloadSlots<()> {
        PayloadSlots::Fields(
            ("program", <Box<[u8]>>::WIRE),
            ("arguments", <Vec<Box<[u8]>>>::WIRE),
            Vec::new(),
        )
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [
            WireValue::Bytes(self.program),
            WireValue::BytesList(self.arguments),
        ]
        .into_iter()
        .try_for_each(write)
    }

    fn pad<E>(write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<(), E> {
        [
            WireValue::Bytes(Box::default()),
            WireValue::BytesList(Vec::new()),
        ]
        .into_iter()
        .try_for_each(write)
    }
}

/// What a reply's type states of what crosses back, short of the label a row states for it. `L` is that label.
pub enum ReplyShape<L> {
    /// Nothing, ever: the reply ends the instance.
    Never,
    /// A payload's slots alone.
    Alone(WireResults),
    /// A status, then a payload's slots.
    AfterStatus(PayloadSlots<L>),
}

impl<L> ReplyShape<L> {
    /// What the call comes back with, under the label its row states.
    pub fn returns(self, label: L) -> WireReturn {
        match self {
            ReplyShape::Never => WireReturn::Never,
            ReplyShape::Alone(results) => WireReturn::Answers(results),
            ReplyShape::AfterStatus(slots) => WireReturn::Answers(slots.after_status(label)),
        }
    }

    /// The wire types that cross back, in order, which no label changes.
    pub fn types(&self) -> Vec<WireType> {
        match self {
            ReplyShape::Never => Vec::new(),
            ReplyShape::Alone(results) => results.types(),
            ReplyShape::AfterStatus(slots) => {
                [WireType::Nat].into_iter().chain(slots.types()).collect()
            }
        }
    }
}

/// A row's whole reply: what its call comes back with, and its encoding.
pub trait WireReply: Sized {
    /// What a row states beside the reply's type, in its `yields` clause: the name of a lone value that crosses beside a status, and nothing for every other reply. A row that states a label its reply has no slot for, or none where it has one, hands [`ReplyShape::returns`] the wrong type and does not compile.
    type Label;

    /// A payload's own slots, a status ahead of them where the reply carries one, or nothing ever for a reply that ends the instance.
    fn shape() -> ReplyShape<Self::Label>;

    /// Hand each value of the reply to `write`, in slot order, and say how the reply was encoded, or what `write` failed with.
    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E>;
}

/// A status, then either the payload or its padding.
fn with_payload<T: WirePayload, E>(
    status: u64,
    payload: Option<T>,
    write: &mut impl FnMut(WireValue) -> Result<(), E>,
) -> Result<Encoded, E> {
    write(WireValue::Nat(status))?;

    match payload {
        Some(value) => value.encode(write)?,
        None => T::pad(write)?,
    }

    Ok(Encoded::Reply)
}

impl<T: WirePayload> WireReply for T {
    type Label = ();

    fn shape() -> ReplyShape<()> {
        ReplyShape::Alone(T::slots().alone())
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E> {
        WirePayload::encode(self, write)?;

        Ok(Encoded::Reply)
    }
}

impl<T: WirePayload> WireReply for Result<T, Failure> {
    type Label = T::Label;

    fn shape() -> ReplyShape<T::Label> {
        ReplyShape::AfterStatus(T::slots())
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E> {
        match self {
            Ok(value) => with_payload(StatusCodes::OK, Some(value), write),
            Err(failure) => with_payload::<T, E>(failure.code(), None, write),
        }
    }
}

/// The end of the stream crosses as `EOF` beside the payload's padding.
impl<T: WirePayload> WireReply for Result<Option<T>, Failure> {
    type Label = T::Label;

    fn shape() -> ReplyShape<T::Label> {
        ReplyShape::AfterStatus(T::slots())
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E> {
        match self {
            Ok(Some(value)) => with_payload(StatusCodes::OK, Some(value), write),
            Ok(None) => with_payload::<T, E>(StatusCodes::EOF, None, write),
            Err(failure) => with_payload::<T, E>(failure.code(), None, write),
        }
    }
}

/// Absence crosses as `NOT_FOUND` beside the payload's padding.
impl<T: WirePayload> WireReply for Option<T> {
    type Label = T::Label;

    fn shape() -> ReplyShape<T::Label> {
        ReplyShape::AfterStatus(T::slots())
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E> {
        match self {
            Some(value) => with_payload(StatusCodes::OK, Some(value), write),
            None => with_payload::<T, E>(Failure::NotFound.code(), None, write),
        }
    }
}

/// A value, or a refusal: a row with no failure lane whose host could not answer is refused rather than answered with something the host does not have. The refusal never crosses, so the row returns exactly as its payload does.
impl<T: WirePayload> WireReply for Result<T, Refusal> {
    type Label = ();

    fn shape() -> ReplyShape<()> {
        ReplyShape::Alone(T::slots().alone())
    }

    fn encode<E>(self, write: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E> {
        match self {
            Ok(value) => WireReply::encode(value, write),
            Err(Refusal(sentence)) => Ok(Encoded::Refused(sentence)),
        }
    }
}

/// A diverging call crosses nothing back: its reply ends the instance.
impl WireReply for Termination {
    type Label = ();

    fn shape() -> ReplyShape<()> {
        ReplyShape::Never
    }

    fn encode<E>(self, _: &mut impl FnMut(WireValue) -> Result<(), E>) -> Result<Encoded, E> {
        Ok(Encoded::Terminate(self.0))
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
