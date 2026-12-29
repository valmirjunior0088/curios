//! The foreign-function store — the generic description of a host call, from which each consumer derives its own view of the boundary.
//!
//! A [`ForeignFunction`] is one host call as its `foreign` declaration states it: the fully qualified name it is declared under, which is its wasm import name in the `ffi` namespace — the wire-level ABI contract between the wasm emitter and whatever links the program — and a [`WireSignature`] that names the results and gives each operand and result a [`WireType`]. Every host call is effectful, so reducing one at the type level is always an error — the effect cannot happen at compile time. The erased nodes carry the function as an `Arc`, so every stage from there on reads what it needs through the node instead of keeping an independently hand-written spelling in lockstep:
//!
//! - the `foreign` declaration itself (surface parameter types and the named result record the guest projects),
//! - the type the declaration has, off which the row is read again where a call of it is built (`curios-surface`'s `wire`),
//! - the wasm emitter's `ffi.*` import types and call-site operand loads,
//! - the runtime linker's `wasmtime::FuncType`s.
//!
//! A [`ForeignStore`] is the set of foreign functions a program reaches, which a compilation hands its embedder. A function says nothing of who answers it: a host's own operations are declarations of the standard library, as a package's are its own, and whether a name is answered by a module, an embedder or the host is decided where the program is linked.

use std::{
    fmt::{self, Display, Formatter},
    hash::{Hash, Hasher},
    marker::PhantomData,
    sync::Arc,
};

/// The element type of a wire [`WireType::List`] or [`WireType::Option`] — the same vocabulary minus `List` and `Option` themselves, so a list of lists, an option of a list or a list of options is unrepresentable rather than merely unchecked; `README.md` states why one level is all the boundary handles.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WireLeaf {
    Nat,
    Int,
    Bool,
    Flt,
    Bytes,
    Handle,
}

/// The type of one value crossing the host boundary — a closed *subset of guest types*, not a vocabulary of wire shapes. Each variant is spelled the way its guest type is, which `curios-surface`'s `wire_term` builds of it.
///
/// The scalar cases matter to codegen: a `Bool` or a `Byte` crosses as its raw wasm `i32` word, and a `Nat` or `Int` is narrowed to a raw wasm `i64` — an i31 read signed and widened, and a boxed magnitude the `i64` cannot hold refused, the one place either narrows by refusing. An `Flt` is read out of its boxed `f64` and crosses as a raw wasm `f64`, every bit kept by the native runtime; a JavaScript host receives a `Number`, and the WebAssembly JavaScript interface leaves a NaN's sign and payload to the engine in both directions, so a NaN's bits are guaranteed only against the native runtime. A scalar result comes back the same way, as the raw number, and the guest boxes it ([`WireScalar`] says why). A `Byte` is a word below 256 in both directions and is not a list element: `List(Byte)` is the `Bytes` a row already spells.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WireType {
    Nat,
    Int,
    Bool,
    Byte,
    Flt,
    Bytes,
    Handle,
    List(WireLeaf),
    Option(WireLeaf),
}

// A leaf is a wire type in its own right — the widening every projection over `List` takes to read its element, stated here once instead of in each of them.
impl From<WireLeaf> for WireType {
    fn from(leaf: WireLeaf) -> Self {
        match leaf {
            WireLeaf::Nat => WireType::Nat,
            WireLeaf::Int => WireType::Int,
            WireLeaf::Bool => WireType::Bool,
            WireLeaf::Flt => WireType::Flt,
            WireLeaf::Bytes => WireType::Bytes,
            WireLeaf::Handle => WireType::Handle,
        }
    }
}

/// A wire type that crosses as a raw wasm value rather than a reference.
///
/// **Every scalar re-enters raw, and the guest boxes it.** `Nat` and `Int` cross as `i64`, `Bool` and `Byte` as `i32` and `Flt` as `f64`, in both directions. Every box is a layout `curios-emit` defines — an `Flt`'s struct, and a `Nat` or `Int` past the i31 a boxed magnitude — so a host that allocated one would be a second crate needing to know it, and a host that minted only the i31 would have to refuse a result past it. The guest doing the reinterpretation is the discipline `FltOfLeBytes` already keeps, where a float arriving as eight bytes is decoded on the guest side and never crosses as one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WireScalar {
    Nat,
    Int,
    Bool,
    Byte,
    Flt,
}

/// A wire type that crosses as a reference: a flat payload the guest forces on the way out and embeds back into a rope on the way in, or, for a handle, the reference it is, which the guest does neither to. An option of either crosses as it does, or as null.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WireReference {
    Bytes,
    Handle,
    List(WireLeaf),
    Option(WireLeaf),
}

/// A wire type by how it crosses: the two halves of [`WireType`], which every consumer that lowers or lifts a value tells apart.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum WireShape {
    Scalar(WireScalar),
    Reference(WireReference),
}

/// A carrier as a type: what [`Wired::Carrier`] names, for a runtime to give each its raw form, which a value's crossing is then computed from.
pub trait Carried {
    const CARRIER: Carrier;
}

/// The carriers, each a variant of [`Carrier`] and a type of its own ([`Carried`]), written once.
macro_rules! carriers {
    ($(#[$meta:meta])* enum { $($(#[$doc:meta])* $variant:ident as $carrier:ident),+ $(,)? }) => {
        $(#[$meta])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub enum Carrier {
            $($(#[$doc])* $variant),+
        }

        $(
            #[doc = concat!("[`Carrier::", stringify!($variant), "`] as a type.")]
            pub struct $carrier;

            impl Carried for $carrier {
                const CARRIER: Carrier = Carrier::$variant;
            }
        )+
    };
}

carriers! {
    /// What a wire type crosses the boundary as at the Wasm level, in either direction: the one statement the emitter types an import by and a runtime answers it by, so the two ends have no mapping of their own to keep alike.
    ///
    /// A scalar is the number it is. A reference is a flat payload, an array the guest forces a value to on the way out and embeds back on the way in: bytes for a packed run, and for a list one element a value, a scalar as a lone one crosses, a byte string as its own payload and a handle as itself. A handle has no payload: it crosses as the reference it is, or as null where a reply carries none. An option of a reference, a byte string or a handle, crosses as that reference, and an option of a scalar, which has no null, as its element's list would, holding the one value `some` holds; `none` crosses as null either way ([`WireType::admits_null`]). So `none` costs nothing to cross, and `some` crosses by a path its value or a list already has.
    enum {
        /// A raw `i64`: a `Nat` or an `Int`.
        I64 as I64Carrier,
        /// A raw `i32`: a `Bool` or a `Byte`.
        I32 as I32Carrier,
        /// A raw `f64`: an `Flt`.
        F64 as F64Carrier,
        /// An array of `i8`: a `Bytes`, or an option of one.
        Bytes as BytesCarrier,
        /// An array of `i64`: a list or an option of `Nat` or of `Int`.
        Longs as LongsCarrier,
        /// An array of `i32`: a list or an option of `Bool`.
        Words as WordsCarrier,
        /// An array of `f64`: a list or an option of `Flt`.
        Floats as FloatsCarrier,
        /// An array of references, each what its element crosses as: a list of `Bytes`, its payloads, or of `Handle`, the handles themselves.
        Elems as ElemsCarrier,
        /// An `anyref`, which admits null: a `Handle`, or an option of one.
        Any as AnyCarrier,
    }
}

/// A wire type as a type: the [`WireType`] it is and what carries it, which is how a Rust type that crosses names its wire type ([`WireOperand`](crate::WireOperand)) and how a runtime computes the form it crosses in.
pub trait Wired {
    const WIRE: WireType;
    type Carrier: Carried;
}

/// A wire type a list or an option holds, as a type: its [`WireLeaf`], and what carries a list of it and an option of it.
pub trait Held: Wired {
    const LEAF: WireLeaf;
    type List: Carried;
    type One: Carried;
}

/// The one table of what carries each wire type, and, for each that a list or an option holds, what carries a list and an option of it: it makes [`WireType::carrier`], whose match names every variant of [`WireType`] and of [`WireLeaf`], so a variant the table leaves out does not compile, and a type for each wire type ([`Wired`], [`Held`]).
macro_rules! wire_table {
    ($($wire:ident as $marker:ident: $carrier:ident $(, held: list $list:ident, option $one:ident)?;)+) => {
        impl WireType {
            /// What this type crosses the boundary as.
            pub fn carrier(self) -> Carrier {
                match self {
                    $(
                        WireType::$wire => <$carrier as Carried>::CARRIER,
                        $(
                            WireType::List(WireLeaf::$wire) => <$list as Carried>::CARRIER,
                            WireType::Option(WireLeaf::$wire) => <$one as Carried>::CARRIER,
                        )?
                    )+
                }
            }
        }

        $(
            #[doc = concat!("[`WireType::", stringify!($wire), "`] as a type.")]
            pub struct $marker;

            impl Wired for $marker {
                const WIRE: WireType = WireType::$wire;
                type Carrier = $carrier;
            }

            $(
                impl Held for $marker {
                    const LEAF: WireLeaf = WireLeaf::$wire;
                    type List = $list;
                    type One = $one;
                }
            )?
        )+
    };
}

wire_table! {
    Nat as WireNat: I64Carrier, held: list LongsCarrier, option LongsCarrier;
    Int as WireInt: I64Carrier, held: list LongsCarrier, option LongsCarrier;
    Bool as WireBool: I32Carrier, held: list WordsCarrier, option WordsCarrier;
    Byte as WireByte: I32Carrier;
    Flt as WireFlt: F64Carrier, held: list FloatsCarrier, option FloatsCarrier;
    Bytes as WireBytes: BytesCarrier, held: list ElemsCarrier, option BytesCarrier;
    Handle as WireHandle: AnyCarrier, held: list ElemsCarrier, option AnyCarrier;
}

/// [`WireType::List`] of the wire type `L` as a type.
pub struct WireList<L>(PhantomData<L>);

impl<L: Held> Wired for WireList<L> {
    const WIRE: WireType = WireType::List(L::LEAF);
    type Carrier = L::List;
}

/// [`WireType::Option`] of the wire type `L` as a type.
pub struct WireOption<L>(PhantomData<L>);

impl<L: Held> Wired for WireOption<L> {
    const WIRE: WireType = WireType::Option(L::LEAF);
    type Carrier = L::One;
}

impl WireType {
    /// Whether this type is an option, whose carrier admits null, which is how `none` crosses. A payload is never absent, and a handle's carrier admits null of its own ([`Carrier::Any`]), which says nothing a program reads.
    pub fn admits_null(self) -> bool {
        matches!(self, WireType::Option(_))
    }

    /// How this type crosses the boundary.
    pub fn shape(self) -> WireShape {
        match self {
            WireType::Nat => WireShape::Scalar(WireScalar::Nat),
            WireType::Int => WireShape::Scalar(WireScalar::Int),
            WireType::Bool => WireShape::Scalar(WireScalar::Bool),
            WireType::Byte => WireShape::Scalar(WireScalar::Byte),
            WireType::Flt => WireShape::Scalar(WireScalar::Flt),
            WireType::Bytes => WireShape::Reference(WireReference::Bytes),
            WireType::Handle => WireShape::Reference(WireReference::Handle),
            WireType::List(leaf) => WireShape::Reference(WireReference::List(leaf)),
            WireType::Option(leaf) => WireShape::Reference(WireReference::Option(leaf)),
        }
    }
}

/// The word a row that does not return is written with where its result stands.
pub const NEVER: &str = "Never";

impl WireType {
    /// The wire types a word spells alone, taking no element.
    const BARE: [WireType; 7] = [
        WireType::Nat,
        WireType::Int,
        WireType::Bool,
        WireType::Byte,
        WireType::Flt,
        WireType::Bytes,
        WireType::Handle,
    ];

    /// The wire types that take an element, by the variant that wraps it.
    const ELEMENTED: [fn(WireLeaf) -> WireType; 2] = [WireType::List, WireType::Option];

    /// The word a `foreign` declaration writes this type with, its element following in parentheses where it takes one: what [`Display`] writes and the surface parser reads ([`WireType::read`], [`WireType::elemented`]).
    pub fn word(&self) -> &'static str {
        match self {
            WireType::Nat => "Nat",
            WireType::Int => "Int",
            WireType::Bool => "Bool",
            WireType::Byte => "Byte",
            WireType::Flt => "Flt",
            WireType::Bytes => "Bytes",
            WireType::Handle => "Handle",
            WireType::List(_) => "List",
            WireType::Option(_) => "Option",
        }
    }

    /// The wire type `word` spells alone, where it spells one that takes no element.
    pub fn read(word: &str) -> Option<WireType> {
        Self::BARE.into_iter().find(|type_| type_.word() == word)
    }

    /// The variant that wraps an element in the wire type `word` spells, where it spells one that takes an element: `List` or `Option`.
    pub fn elemented(word: &str) -> Option<fn(WireLeaf) -> WireType> {
        Self::ELEMENTED
            .into_iter()
            .find(|wrap| wrap(WireLeaf::Nat).word() == word)
    }

    /// Every word of the wire grammar a type is written with, those taking no element first.
    pub fn words() -> impl Iterator<Item = &'static str> {
        Self::BARE.into_iter().map(|type_| type_.word()).chain(
            Self::ELEMENTED
                .into_iter()
                .map(|wrap| wrap(WireLeaf::Nat).word()),
        )
    }
}

impl WireLeaf {
    /// Every element type, in declaration order.
    pub const ALL: [WireLeaf; 6] = [
        WireLeaf::Nat,
        WireLeaf::Int,
        WireLeaf::Bool,
        WireLeaf::Flt,
        WireLeaf::Bytes,
        WireLeaf::Handle,
    ];

    /// The element type `word` spells, where it spells one.
    pub fn read(word: &str) -> Option<WireLeaf> {
        Self::ALL
            .into_iter()
            .find(|leaf| WireType::from(*leaf).word() == word)
    }
}

/// A wire type as a `foreign` declaration spells it — `Nat`, `List(Bool)`, `Option(Handle)` — the one spelling the printer and every description of a row handed to an embedder read.
impl Display for WireType {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            WireType::List(leaf) | WireType::Option(leaf) => {
                write!(formatter, "{}({})", self.word(), WireType::from(*leaf))
            }
            _ => formatter.write_str(self.word()),
        }
    }
}

impl From<WireScalar> for WireType {
    fn from(scalar: WireScalar) -> Self {
        match scalar {
            WireScalar::Nat => WireType::Nat,
            WireScalar::Int => WireType::Int,
            WireScalar::Bool => WireType::Bool,
            WireScalar::Byte => WireType::Byte,
            WireScalar::Flt => WireType::Flt,
        }
    }
}

impl From<WireReference> for WireType {
    fn from(reference: WireReference) -> Self {
        match reference {
            WireReference::Bytes => WireType::Bytes,
            WireReference::Handle => WireType::Handle,
            WireReference::List(leaf) => WireType::List(leaf),
            WireReference::Option(leaf) => WireType::Option(leaf),
        }
    }
}

/// The results of one foreign function, in the order they cross, a scalar or a reference in whatever slot the row gives it.
///
/// The count fixes the guest-facing shape, as [`ResultShape`] states, and a result is labelled only where that shape reads a label: the fields of a record. One result crosses bare, so a name for it is nothing the wire carries, and a declaration writes none. Each shape has its own constructor, so no label is given where none is kept and a record cannot be built of fewer than two fields. Where a reference stands is no constraint on anyone: the guest waits a row's results out in locals and embeds each reference where it stands, and the runtime lowers each result into its own slot; `README.md` states the decision and what it rejected.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WireResults {
    slots: Slots,
}

/// The results as their count shapes them, so no label stands where nothing reads one.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
enum Slots {
    None,
    Single(WireType),
    Record(Vec<(String, WireType)>),
}

impl WireResults {
    /// No results: the unit value.
    pub fn none() -> Self {
        Self { slots: Slots::None }
    }

    /// One result of any wire type, forwarded through as itself — a user `foreign` declaration's bare result, well-formed whatever the type.
    pub fn single(wire_type: WireType) -> Self {
        Self {
            slots: Slots::Single(wire_type),
        }
    }

    /// The record of the fields named, in the order they cross: `first`, `second`, then `rest`. Two at least, since one result crosses bare and keeps no label.
    pub fn record(
        first: (String, WireType),
        second: (String, WireType),
        rest: Vec<(String, WireType)>,
    ) -> Self {
        Self {
            slots: Slots::Record([first, second].into_iter().chain(rest).collect()),
        }
    }

    /// Every result's wire type, in the order they cross.
    pub fn types(&self) -> Vec<WireType> {
        match &self.slots {
            Slots::None => Vec::new(),
            Slots::Single(wire_type) => vec![*wire_type],
            Slots::Record(fields) => fields.iter().map(|(_, wire_type)| *wire_type).collect(),
        }
    }

    /// The shape the guest sees these results in — the one statement of the arity rule a declaration's type is made by.
    pub fn shape(&self) -> ResultShape<'_> {
        match &self.slots {
            Slots::None => ResultShape::Unit,
            Slots::Single(wire_type) => ResultShape::Single(*wire_type),
            Slots::Record(fields) => ResultShape::Record(
                fields
                    .iter()
                    .map(|(label, wire_type)| (label.as_str(), *wire_type))
                    .collect(),
            ),
        }
    }
}

/// How a row's results reach the guest: no result is the unit value, one is the bare value forwarded through, two or more a record of the named fields — whose labels are load-bearing, since the standard library projects `.status`, `.bytes`, `.secs`, `.nanos`, … in reading a row's reply.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResultShape<'a> {
    Unit,
    Single(WireType),
    Record(Vec<(&'a str, WireType)>),
}

/// What a call of a row comes back with: the results it answers, or nothing ever. A row that answers no result still returns, and a row that does not return answers none because no call of it ends, so the two are different rows: a declaration writes `{}` for the one and `Never` for the other.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WireReturn {
    /// The call returns, with these results.
    Answers(WireResults),
    /// The call does not return.
    Never,
}

impl WireReturn {
    /// The wire types that cross back, in order: what the row's import is typed as answering. A call that does not return crosses none.
    pub fn types(&self) -> Vec<WireType> {
        match self {
            WireReturn::Answers(results) => results.types(),
            WireReturn::Never => Vec::new(),
        }
    }
}

/// The signature of one foreign function: what crosses. Each operand is its wire type, in order, and what comes back is a [`WireReturn`]. An operand has no name here: a declaration's operands are positions.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WireSignature {
    pub params: Vec<WireType>,
    pub returns: WireReturn,
}

/// The lane a row that returns carries beside what its declaration states, on every import alike, so no answerer's nature changes what crosses. It comes in as two operands: the token of a call still pending, `none` on a first call, and whether the guest cuts it rather than asks for its answer. It goes out as one result: the token of a call still pending, `none` where it answered, or where it was cut and what it asked for has ended. Whoever answers a row decides whether its answer may come later; nothing a program declares says so.
///
/// A first call is `(none, false)`, asking again `(some(h), false)` and cutting `(some(h), true)`. A cut whose call answers its token again waits on it as any call does, and asks again. Once a token is given the operands are not read, so a guest sends fillers in their place.
pub const LANE_IN: [WireType; 2] = [WireType::Option(WireLeaf::Handle), WireType::Bool];

/// The lane's one result: see [`LANE_IN`].
pub const LANE_OUT: WireType = WireType::Option(WireLeaf::Handle);

impl WireSignature {
    /// What the row's import takes: its operands, then [`LANE_IN`] where the row returns.
    pub fn imported_params(&self) -> Vec<WireType> {
        let lane = match self.returns {
            WireReturn::Answers(_) => LANE_IN.as_slice(),
            WireReturn::Never => &[],
        };

        self.params.iter().chain(lane).copied().collect()
    }

    /// What the row's import answers: its results, then `LANE_OUT` where the row returns, and nothing where it does not.
    pub fn imported_results(&self) -> Vec<WireType> {
        match &self.returns {
            WireReturn::Answers(results) => results.types().into_iter().chain([LANE_OUT]).collect(),
            WireReturn::Never => Vec::new(),
        }
    }
}

/// The wasm import namespaces — the closed pair both ends agree on. `Ffi` holds every foreign function, under the name its declaration has, the standard library's among them, and [`TEST_REPORT`], which no declaration states; `Sys` holds [`PANIC`] alone.
///
/// Two variants rather than a `&'static str`, so the namespaces that exist are exactly the namespaces that can be written — `README.md`'s decision.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Namespace {
    Sys,
    Ffi,
}

/// The one `sys` import, which no store row describes: the emitter's own refusal. `panic` takes a byte string and traps rather than returns, so no [`WireSignature`] describes it; no `/sys` declaration names it either, since no program can spell it — `curios-emit` calls it wherever it refuses a computation, with one constant sentence per refusal class, and both runtimes render what arrives as `panic: …`. Only the name is wire.
pub const PANIC: &str = "panic";

/// The one export both ends link on: the entrypoint the emitter exports and the runtime looks up to run a program. It spells the entry function's own name under the compiler's naming scheme, so a module dump reads as it links — but the name is a contract stated here, not a consequence of that scheme or of the hint the entry happens to carry, so no debug name decides a wire string.
///
/// The entry takes nothing and hands back what the program's description yields, as one reference: the unit, which every program yields and no host reads. A program that can suspend answers its first turn here instead, as [`ADVANCE`] states.
pub const ENTRY: &str = "func/main";

/// The name of [`test_report`], the row a test program's runner answers. No declaration has it, each being imported under its path, which leads with a `/`, so nothing a program declares is answered by its runner.
pub const TEST_REPORT: &str = "report";

/// The row a test program's runner answers, and nothing else: handed each check the test found failed, one record a call, as the text `/std/Test`'s `Spell` writes of a failure, which the runner reads back as Curios. No declaration states it: the compiler hands a test program's tail the call, so this is its one statement, which the tail is typed by and the call is made from.
pub fn test_report() -> ForeignFunction {
    ForeignFunction {
        name: TEST_REPORT.to_string(),
        signature: WireSignature {
            params: vec![WireType::Bytes],
            returns: WireReturn::Answers(WireResults::none()),
        },
    }
}

/// What a program is run as, which decides the rows its run answers itself beside the host's: a program's run answers none, and a test program's answers [`TEST_REPORT`] — natively the engine's test run, in a browser the test page's loader. What a link holds a program's rows to beside [`host_answers`](crate::host_answers).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RunAs {
    Program,
    Test,
}

impl RunAs {
    /// Whether a run of this kind answers the row declared as `name` itself.
    pub fn answers(self, name: &str) -> bool {
        match self {
            RunAs::Program => false,
            RunAs::Test => name == TEST_REPORT,
        }
    }
}

/// The export a program that can suspend is advanced through, beside [`ENTRY`]: it takes a description the host was handed — a suspension's rest or its cancel — forces it, and answers the next turn.
///
/// A program that can suspend answers turns at both: five values, whether it suspended (an `i32`, `1` when it did), what the program yielded (null when it suspended), the handles it waits on as the flat payload a `List(Handle)` crosses the boundary as, the description cancelling it and the description resuming it (the last three null when it did not suspend). A program that cannot exports [`ENTRY`] alone, answering one reference as it always has.
pub const ADVANCE: &str = "func/advance";

/// What a host reports on standard error when a program that can suspend suspends on no handle at the top — on nothing, or only on cells, which nothing but the program fills — once it has run the suspension's cancel to its end. The run then ends with code `1`.
pub const DEADLOCK: &str = "deadlock: the program waits on no handle, and nothing can wake it\n";

/// What closes a stop only a defect of Curios's own brings about, on every host: whose it is, and where it is reported, the workspace's repository as its manifest states it. A host cannot tell the program the compiler wrote from itself as the side at fault, so it names neither.
pub const DEFECT: &str = concat!(
    "a bug in Curios: report it at ",
    env!("CARGO_PKG_REPOSITORY"),
    "/issues"
);

impl Namespace {
    /// The wasm import string: what the emitter stamps on the import and the runtime linker matches.
    pub const fn as_str(self) -> &'static str {
        match self {
            Namespace::Sys => "sys",
            Namespace::Ffi => "ffi",
        }
    }
}

impl Display for Namespace {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.as_str())
    }
}

/// One foreign function, as its `foreign` declaration states it: the fully qualified name it is declared under, which is the name it imports under in the `ffi` namespace (leading `/`), and the signature it declared. [`test_report`] alone has no declaration. It has that one name: what a report or a dump spells it by is read off its declaration. The pair `(ffi, name)` is the wire ABI the wasm emitter and the runtime linker share. Nothing here says who answers the call — a module, an embedder or the host — which is decided where the program is linked.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct ForeignFunction {
    pub name: String,
    pub signature: WireSignature,
}

// A function's identity is its import name: a [`ForeignStore`] never holds two with one name (`register` enforces it), and qualified names are unique per compilation, so the name determines the whole row. Equality and hashing stay O(1) rather than walking the signature.
impl PartialEq for ForeignFunction {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
    }
}

impl Eq for ForeignFunction {}

impl Hash for ForeignFunction {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.name.hash(state);
    }
}

impl ForeignFunction {
    /// The wasm import name: the declaration's fully qualified name, or [`TEST_REPORT`].
    pub fn name(&self) -> &str {
        &self.name
    }

    /// Whether a call never returns: the declaration states `Never`.
    pub fn diverges(&self) -> bool {
        matches!(self.signature.returns, WireReturn::Never)
    }

    /// The operands and results the declaration states.
    pub fn signature(&self) -> &WireSignature {
        &self.signature
    }
}

/// The foreign functions a program reaches. Rows are `Arc`ed so the IR nodes share them; cloning a store is a handful of reference bumps.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct ForeignStore {
    functions: Vec<Arc<ForeignFunction>>,
}

impl ForeignStore {
    /// An empty store, ready for [`register`](Self::register) calls.
    pub fn new() -> Self {
        Self::default()
    }

    /// Record a function. The import name is the identity every stage links on, so registering a duplicate is a construction bug and panics.
    pub fn register(&mut self, function: ForeignFunction) {
        assert!(
            self.get(function.name()).is_none(),
            "foreign function '{}' is already registered",
            function.name()
        );

        self.functions.push(Arc::new(function));
    }

    /// The row registered under `name` — the wasm import string, the identity every stage links on. Linear scan; stores hold a few dozen rows at most.
    pub fn get(&self, name: &str) -> Option<&Arc<ForeignFunction>> {
        self.functions
            .iter()
            .find(|function| function.name() == name)
    }

    /// The rows in registration order.
    pub fn iter(&self) -> impl Iterator<Item = &Arc<ForeignFunction>> {
        self.functions.iter()
    }
}
