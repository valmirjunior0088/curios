//! What the graph is made of: the identities, the operands, and the nodes that bind a value or transfer control.

use {
    super::{Intrinsic, Module, Repr, WindowFamily},
    curios_abi::ForeignFunction,
    curios_common::{Lineage, id},
    curios_num::{Binary, Floating, Integer, Natural},
    std::{
        collections::{BTreeMap, BTreeSet},
        fmt,
        sync::Arc,
    },
};

/// How many value bits a small `Nat` or `Int` holds — the width of an `i31ref`'s payload, read signed, and the one width in the whole pipeline that is a fact about the target rather than about the language.
///
/// A `Nat` and an `Int` share one runtime form, and it is a reference: an i31 when the value lies in `[-2³⁰, 2³⁰)`, and a boxed magnitude otherwise, never both. This width is where the two meet, so it bounds the fast path every arithmetic lowering keeps inline and nothing else — no value refuses at it. Above this crate nothing knows the number: `curios-core` computes unbounded and `curios-anf`'s constants carry whatever the theory produced.
pub const ENVELOPE_BITS: i32 = 31;

/// Whether `value` is a `Nat` the i31 holds: below `2³⁰`, since the i31 is read signed for both carriers.
///
/// Stated here beside the width because two readers ask it — the emitter, which spells a small constant as an i31 and any other as a boxed magnitude, and the representation analysis, which lets only a small literal ride a machine word.
pub fn nat_is_small(value: &Natural) -> bool {
    u32::try_from(value)
        .ok()
        .is_some_and(|value| value >> (ENVELOPE_BITS - 1) == 0)
}

/// Whether `value` is an `Int` the i31 holds: in range exactly when the bit below the sign agrees with it.
pub fn int_is_small(value: &Integer) -> bool {
    i32::try_from(value)
        .ok()
        .is_some_and(|value| value >> (ENVELOPE_BITS - 1) == value >> ENVELOPE_BITS)
}

// Sigils follow the naming scheme shared with `curios-anf` and `curios-wasm` — see `documentation/design/tooling/a-printer-states-each-fact-once-where-it-is-bound.md`.
id!(NodeId, "~n");
id!(ValueId, "~v");
id!(FunctionId, "~f");
id!(ContinuationId, "~k");
id!(RowId, "~r");
id!(MemberId, "~m");

impl FunctionId {
    pub fn from_index(index: usize) -> Self {
        Self(index as u32)
    }
}

/// A literal operand. `Flt` holds the bitwise [`Floating`] rather than an `f64` so that the derived equality is identity on the bit pattern: under IEEE equality a NaN literal is unequal to itself, and a pass comparing an edge it rebuilt against the edge it read would report a change on every round, running the fixpoint to its backstop on any module carrying a `NaN` through a jump.
#[derive(Debug, Clone, PartialEq)]
pub enum Literal {
    Nat(Natural),
    Int(Integer),
    Flt(Floating),
    Bytes(Binary),
}

#[derive(Debug, Clone, PartialEq)]
pub enum Atom {
    Value(ValueId),
    Fun(FunctionId),
    Literal(Literal),
    /// No value: what a slot holds that no construction of that width writes, and what a transfer hands a parameter nothing reads. It stands in a slot of a row or a tuple and in what a call, a jump or a return hands on, and at no operand a node reads ([`operands`]), which the verifier holds. It travels as null, which every reference position admits. A row's register slot is padded with its zero literal instead, since a register has no null; [`Module::pad`](super::Module::pad) chooses between the two.
    ///
    /// The register the *parameter* is held at is decided by `represent` during backend lowering, from the uses of the parameter it feeds — strictly after the passes that create fillers — so a filler reaching a register-held parameter is the emitter's to materialise as that register's zero.
    Filler,
}

#[derive(Debug, Clone)]
pub enum ValueExpr {
    Literal(Literal),
    List(Vec<Atom>),
    Tuple(Vec<Atom>),
    /// A construction of a *nominal* row — a variant family or a product schema — at that row's full width, padded with [`Atom::Filler`] wherever the constructor building it is narrower than the row. A family's slot zero is its tag; a product has none. Explication is the only mint and pads every construction, so a row value's arity is a fact of the row rather than of the site that built it — which is what lets the emitter key one final heap type per row and read it with an exact cast instead of the structural roster cascade.
    Row(RowId, Vec<Atom>),
    /// A [`ValueExpr::Row`] built in the memory of `of`, a value of that row proved unshared and dead here: each listed slot, an index into the row's full width, is written, every other keeps what `of` holds, and the result is `of` itself. It is minted after the optimizer, so no pass that moves or merges a computation meets it; the one pass after it, [`bound_frames`](crate::bound_frames), copies a function whole into the twin that runs in its place and moves no read past it, so the conditions the rebuild was proved under hold in the twin. The verifier holds `of` to a value of the row and to no use after the rebuild. `of` is an operand like the slots', so whatever reads a node's operands reads it.
    Rebuilt {
        of: Atom,
        row: RowId,
        slots: Vec<(usize, Atom)>,
    },
}

impl ValueExpr {
    /// Every operand the value reads, in order.
    pub fn atoms(&self) -> Vec<&Atom> {
        match self {
            ValueExpr::Literal(_) => Vec::new(),
            ValueExpr::List(values) | ValueExpr::Tuple(values) | ValueExpr::Row(_, values) => {
                values.iter().collect()
            }
            ValueExpr::Rebuilt { of, slots, .. } => std::iter::once(of)
                .chain(slots.iter().map(|(_, atom)| atom))
                .collect(),
        }
    }
}

#[derive(Debug, Clone)]
pub enum Callee {
    Known(FunctionId),
    Closure(ValueId),
}

#[derive(Debug, Clone)]
pub struct Edge {
    pub target: ContinuationId,
    pub args: Vec<Atom>,
}

/// Write-once cell storage, shared by guest coordination and compiler-generated knots.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CellOp {
    /// Allocate an empty slot.
    Reserve,
    /// Fill an empty cell, returning whether the value was accepted.
    Fill,
    /// Return presence (zero or one) and the stored payload; the absent payload is a filler.
    Poll,
}

impl CellOp {
    pub fn operand_arity(self) -> usize {
        match self {
            Self::Reserve => 0,
            Self::Poll => 1,
            Self::Fill => 2,
        }
    }

    pub fn result_arity(self) -> usize {
        match self {
            Self::Reserve | Self::Fill => 1,
            Self::Poll => 2,
        }
    }
}

/// Box storage, shared by guest state and compiler-generated knots: a box always holds one value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BoxOp {
    /// Make a box holding the operand.
    New,
    /// Return the value the box holds.
    Get,
    /// Make the box hold the second operand from then on.
    Set,
}

impl BoxOp {
    pub fn operand_arity(self) -> usize {
        match self {
            Self::New | Self::Get => 1,
            Self::Set => 2,
        }
    }

    pub fn result_arity(self) -> usize {
        match self {
            Self::New | Self::Get => 1,
            Self::Set => 0,
        }
    }
}

/// A call-like intrinsic. `ListMap` takes the list then the mapper — the carrier-first order of the whole sequence row, matched by the erased representation so explication transcribes without reordering — and runs the mapper once per element, in order.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IntrinsicCall {
    ListMap,
    /// An operation on the module's frame budget ([`bound_frames`](crate::bound_frames)). It takes no operand.
    Frame(FrameOp),
    /// `(closure, argument…, k)`: the call of `closure` on the arguments run on the heap, its answer handed to the closure `k`. A closure whose function has a twin ([`Module::twin`](crate::Module::twin)) enters the twin; any other is called natively and hands its answer to `k`. It answers what `k` does, as a closure call does.
    HeapApply,
}

impl IntrinsicCall {
    /// How many values the continuation it resumes takes.
    pub fn result_arity(self) -> usize {
        match self {
            IntrinsicCall::ListMap | IntrinsicCall::HeapApply => 1,
            IntrinsicCall::Frame(op) => op.result_arity(),
        }
    }
}

/// An operation on the module's frame budget, each over the weight of one native frame.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameOp {
    /// Whether a native call of a frame that weighs `weight` fits the budget, taking the weight from it where it fits: `1` to call natively, `0` to run on the heap.
    Enter { weight: u32 },
    /// Hand back the weight a native call took from the budget once it returns. It resumes with nothing.
    Leave { weight: u32 },
}

impl FrameOp {
    /// How many values the continuation it resumes takes.
    pub fn result_arity(self) -> usize {
        match self {
            FrameOp::Enter { .. } => 1,
            FrameOp::Leave { .. } => 0,
        }
    }
}

#[derive(Debug, Clone)]
pub enum Node {
    LetValue {
        result: ValueId,
        value: ValueExpr,
        next: NodeId,
    },
    LetIntrinsic {
        result: ValueId,
        op: Intrinsic,
        args: Vec<Atom>,
        next: NodeId,
    },
    LetFun {
        functions: Vec<FunctionId>,
        body: NodeId,
    },
    LetCont {
        continuations: Vec<ContinuationId>,
        body: NodeId,
    },
    ApplyFun {
        callee: Callee,
        args: Vec<Atom>,
        return_to: ContinuationId,
    },
    ApplyCont(Edge),
    Switch {
        scrutinee: Atom,
        cases: BTreeMap<u32, Edge>,
        default: Option<Edge>,
    },
    Foreign {
        function: Arc<ForeignFunction>,
        args: Vec<Atom>,
        return_to: ContinuationId,
    },
    Cell {
        op: CellOp,
        args: Vec<Atom>,
        return_to: ContinuationId,
    },
    Box {
        op: BoxOp,
        args: Vec<Atom>,
        return_to: ContinuationId,
    },
    Intrinsic {
        op: IntrinsicCall,
        args: Vec<Atom>,
        return_to: ContinuationId,
    },
    /// A call to a row that diverges — a program's own declared `-> Never`, which its embedder answers by ending the instance — with its wire operands. Terminal like [`Node::Panic`]: it has no continuation, so no pass can give one to it, and the emitter writes nothing a return could reach.
    Halt {
        function: Arc<ForeignFunction>,
        args: Vec<Atom>,
    },
    /// A deliberate runtime failure of the given class: the block ends by reporting it and never continues. Explication seats one where the program can reach a state it has to refuse — the one such state is the knot's forcing state, a member read while its own initializer runs — and the emitter renders every class as its sentence through the `sys.panic` import. Distinct from [`Node::Unreachable`], which marks an arm the theory proved impossible: reaching a `Panic` is the program's doing, reaching an `Unreachable` is the compiler's.
    Panic(Panic),
    /// An arm the theory proved impossible. Never reached by a sound compilation; the emitter renders it as [`Panic::Invariant`]'s sentence so that a compiler bug says so.
    Unreachable,
}

impl Node {
    /// The one node a binding goes on to: a `let`'s next, or what a `LetFun` or `LetCont` scopes over. A transfer has none.
    pub fn successor(&self) -> Option<NodeId> {
        match self {
            Self::LetValue { next, .. } | Self::LetIntrinsic { next, .. } => Some(*next),
            Self::LetFun { body, .. } | Self::LetCont { body, .. } => Some(*body),
            _ => None,
        }
    }

    /// The slot holding [`Node::successor`], to point the binding at another node.
    pub fn successor_mut(&mut self) -> Option<&mut NodeId> {
        match self {
            Self::LetValue { next, .. } | Self::LetIntrinsic { next, .. } => Some(next),
            Self::LetFun { body, .. } | Self::LetCont { body, .. } => Some(body),
            _ => None,
        }
    }

    /// What this node weighs in a copy's allowance: an intrinsic's [`Intrinsic::weight`], and one for every other node, the sixteen instructions or so such a node emits on average being the unit an intrinsic is weighed in.
    pub fn weight(&self) -> usize {
        match self {
            Self::LetIntrinsic { op, .. } => op.weight(),
            _ => 1,
        }
    }
}

/// A call of a known function, as the check that found it read its node: a step that selected the node for being one reads these parts, and writes the node whole from them ([`KnownCall::into_node`]), never the arena again. It is the node as its check found it, read only until the plan that checked it writes: a rewrite may give another node at the same id ([`Module::known_call`] checks again).
#[derive(Debug, Clone)]
pub struct KnownCall {
    pub id: NodeId,
    pub callee: FunctionId,
    pub args: Vec<Atom>,
    pub return_to: ContinuationId,
}

impl KnownCall {
    /// The node, built from these parts.
    pub fn into_node(self) -> Node {
        Node::ApplyFun {
            callee: Callee::Known(self.callee),
            args: self.args,
            return_to: self.return_to,
        }
    }
}

/// A `LetFun`, as the check that found it read its node: the functions it introduces and the body they scope over, read as [`KnownCall`] is.
#[derive(Debug, Clone)]
pub struct FunctionIntroduction {
    pub id: NodeId,
    pub functions: Vec<FunctionId>,
    pub body: NodeId,
}

impl FunctionIntroduction {
    /// The node, built from these parts.
    pub fn into_node(self) -> Node {
        Node::LetFun {
            functions: self.functions,
            body: self.body,
        }
    }
}

/// A `LetCont`, as the check that found it read its node: the continuations it introduces and the body they scope over, read as [`KnownCall`] is.
#[derive(Debug, Clone)]
pub struct ContinuationIntroduction {
    pub id: NodeId,
    pub continuations: Vec<ContinuationId>,
    pub body: NodeId,
}

impl ContinuationIntroduction {
    /// The node, built from these parts.
    pub fn into_node(self) -> Node {
        Node::LetCont {
            continuations: self.continuations,
            body: self.body,
        }
    }
}

/// A `LetIntrinsic`, as the check that found it read its node: its result, operation, operands and successor, read as [`KnownCall`] is.
#[derive(Debug, Clone)]
pub struct IntrinsicBinding {
    pub id: NodeId,
    pub result: ValueId,
    pub op: Intrinsic,
    pub args: Vec<Atom>,
    pub next: NodeId,
}

impl IntrinsicBinding {
    /// The node, built from these parts.
    pub fn into_node(self) -> Node {
        Node::LetIntrinsic {
            result: self.result,
            op: self.op,
            args: self.args,
            next: self.next,
        }
    }
}

/// A `Switch`, as the check that found it read its node: what it dispatches on, its cases and its default, read as [`KnownCall`] is.
#[derive(Debug, Clone)]
pub struct Switch {
    pub id: NodeId,
    pub scrutinee: Atom,
    pub cases: BTreeMap<u32, Edge>,
    pub default: Option<Edge>,
}

impl Switch {
    /// The node, built from these parts.
    pub fn into_node(self) -> Node {
        Node::Switch {
            scrutinee: self.scrutinee,
            cases: self.cases,
            default: self.default,
        }
    }
}

/// A node that transfers by edges, a jump or a switch, as the check that found it read its node: read as [`KnownCall`] is.
#[derive(Debug, Clone)]
pub enum Transfer {
    Jump { id: NodeId, edge: Edge },
    Switch(Switch),
}

impl Transfer {
    pub fn id(&self) -> NodeId {
        match self {
            Self::Jump { id, .. } | Self::Switch(Switch { id, .. }) => *id,
        }
    }

    /// Its edges: a jump's one, or a switch's cases and then its default.
    pub fn edges(&self) -> impl Iterator<Item = &Edge> {
        let (one, cases, default) = match self {
            Self::Jump { edge, .. } => (Some(edge), None, None),
            Self::Switch(Switch { cases, default, .. }) => (None, Some(cases), default.as_ref()),
        };
        one.into_iter()
            .chain(cases.into_iter().flat_map(BTreeMap::values))
            .chain(default)
    }

    /// Its edges, to rewrite before the node is written whole.
    pub fn edges_mut(&mut self) -> impl Iterator<Item = &mut Edge> {
        let (one, cases, default) = match self {
            Self::Jump { edge, .. } => (Some(edge), None, None),
            Self::Switch(Switch { cases, default, .. }) => (None, Some(cases), default.as_mut()),
        };
        one.into_iter()
            .chain(cases.into_iter().flat_map(BTreeMap::values_mut))
            .chain(default)
    }

    /// The node, built from these parts.
    pub fn into_node(self) -> Node {
        match self {
            Self::Jump { edge, .. } => Node::ApplyCont(edge),
            Self::Switch(switch) => switch.into_node(),
        }
    }
}

/// The classes of failure a compiled program can stop with, each rendered by the emitter as one sentence naming the rule, the carrier and the remedy. A `Node::Panic` carries one; the emitter's own checks — a narrowing to the host wire, a read past the end, a `Flt` decode — reach for the same classes as instruction sequences, since they are decided while lowering an intrinsic rather than as nodes. The sentences themselves are the emitter's (`curios-emit`'s `refusal.rs`), so what the IR states is the vocabulary and what the emitter states is the text.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Panic {
    /// A `Nat` argument to a foreign function the wire's unsigned `i64` cannot carry. The wire is bounded; the number inside the program is unbounded.
    NatWire,
    /// An `Int` argument to a foreign function the wire's `i64` cannot carry.
    IntWire,
    /// A value whose logical length or storage capacity exceeds the runtime's 32-bit bound.
    Capacity,
    /// A packed or list read, or a window, past the end of its value.
    OutOfBounds,
    /// A `Flt` decoded from a byte string that is not eight bytes long.
    FltDecode,
    /// A recursive value read while its own initializer is still running — a cycle the eager verifier could not see through a closure, met by forcing. It holds the member whose initializer the guard stands at, where that member has a name, so the sentence says which value it is.
    Cycle(Option<MemberId>),
    /// An arm the theory proved impossible was taken: a compiler bug, never the program's.
    Invariant,
}

/// The class's spelling, a named cycle's with its member's place after it: what the emitter names a refusal's helper and its sentence's segment by.
impl fmt::Display for Panic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Panic::NatWire => "nat_wire",
            Panic::IntWire => "int_wire",
            Panic::Capacity => "capacity",
            Panic::OutOfBounds => "bounds",
            Panic::FltDecode => "flt",
            Panic::Cycle(None) => "cycle",
            Panic::Cycle(Some(member)) => return write!(f, "cycle/{}", member.index()),
            Panic::Invariant => "invariant",
        })
    }
}

#[derive(Debug, Clone)]
pub struct ValueDef {
    pub debug_name: Option<String>,
    /// What the value's type says of every value it holds, stated by erasure where its producer names no carrier and carried in by explication. `None` states nothing: a copy carries the definition whole, and a binder a pass mints states nothing.
    pub shape: Option<BinderShape>,
}

/// What a binder's type says of every value it holds, true in every run that reaches the binder's scope: the register a reference holds the population of, or the rope it is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinderShape {
    Word,
    Float,
    /// A packed text, an i31 while it is short and a rope past that, its length read off either.
    Bytes,
    /// A list rope.
    List,
}

impl BinderShape {
    /// The register a value stating this may feed ([`Register`]), or `None` for a rope, which is held as a reference.
    pub fn register(self) -> Option<Register> {
        match self {
            Self::Word => Some(Register::Word),
            Self::Float => Some(Register::Float),
            Self::Bytes | Self::List => None,
        }
    }

    /// The row of the rope a value stating this is ([`WindowFamily`]), or `None` for a register's population, which is no rope.
    pub(crate) fn rope(self) -> Option<WindowFamily> {
        match self {
            Self::Bytes => Some(WindowFamily::Bytes),
            Self::List => Some(WindowFamily::List),
            Self::Word | Self::Float => None,
        }
    }
}

/// The register a reference's type says it holds the population of: an i31 holding a word, or a `Flt` box holding a float. A value stating one may feed that register, unboxed once where it does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Register {
    Word,
    Float,
}

impl Register {
    /// The carrier this register holds.
    pub fn repr(self) -> Repr {
        match self {
            Self::Word => Repr::Nat,
            Self::Float => Repr::Flt,
        }
    }
}

#[derive(Debug, Clone)]
pub struct Function {
    /// The function of a declaration's text this one was made of, explicated from the erased function's and kept by every copy ([`Lineage`]). `None` for one of no declaration's text, a pass's or the runtime's.
    pub lineage: Option<Lineage>,
    pub debug_name: Option<String>,
    pub params: Vec<ValueId>,
    pub return_cont: ContinuationId,
    pub body: NodeId,
    /// Whether a call of this function whose result nothing reads may simply not happen: it terminates, and running it a second time — or not at all — is not an event a program can observe. See [`Droppable`].
    ///
    /// **A conclusion, not a fact this stage could reach.** Termination is the size-change engine's, decided above Core and carried down; freedom from effects is the erased stage's interprocedural summary. Both are in hand at explication, which builds this, and only their conjunction crosses, so nothing here needs a lattice or a notion of purity of its own. A trap or a divergence is *not* excluded by it — an occurrence that already ran is what licenses dropping a later one, and a dead call has no dominating occurrence, so this must mean total.
    ///
    /// [`Droppable::Never`] is the safe reading: a function this could not be filled from is kept.
    pub droppable: Droppable,
    /// Whether every call of this function returns, given that each function among its parameters and its captures does: the checkers' termination verdict, carried down from the source as [`Droppable`]'s half is, and handed to the loop contification makes of it ([`Continuation::terminates`]). `false` is the safe reading, and a pass that cannot keep it may drop it, since only its presence is ever relied on, as LLVM's `mustprogress` is. A function that takes in the body of one without it loses it, at each pass that moves a body, `shrink`, the inliner, contification and the collapse of a nest, or where uncurrying has it run the function it handed back: a call that body makes may be what closes a cycle through the function, which no verdict covers.
    pub terminates: bool,
}

/// What a call of a function must hand it for the call, its result unread, to go: the conclusion [`Function::droppable`] carries.
///
/// A function applying what it is handed does what that does, so the erased stage's summary names those values rather than calling the function unknown: a fold is droppable given its stepper. A call decides it from its arguments ([`Module::may_drop_call`]), and a copy or a substitution that puts a function in place of one of the values discharges it there ([`Droppable::mapped`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Droppable {
    /// Every call is kept.
    Never,
    /// A call may go where each value named is a parameter of the function and the call hands it a function droppable whatever it is handed. Of no values, the function is droppable at every call.
    Given(BTreeSet<ValueId>),
}

impl Droppable {
    /// Droppable at every call, whatever it hands.
    pub const ALWAYS: Self = Self::Given(BTreeSet::new());

    /// Whether every call may go, whatever it hands.
    pub fn always(&self) -> bool {
        matches!(self, Self::Given(values) if values.is_empty())
    }

    /// The claim of a function that applies `atoms` and does nothing observable besides: a value is one a call must hand it, a function droppable at every call is discharged, and anything else is nothing a call can hand, so the function is kept. A literal is applied only in an arm no run takes.
    pub fn applying(module: &Module, atoms: impl IntoIterator<Item = Atom>) -> Self {
        let mut given = BTreeSet::new();
        for atom in atoms {
            match atom {
                Atom::Value(value) => {
                    given.insert(value);
                }
                Atom::Fun(function)
                    if module
                        .function(function)
                        .is_some_and(|definition| definition.droppable.always()) => {}
                Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => return Self::Never,
            }
        }
        Self::Given(given)
    }

    /// The same claim over a copy, which renames what this names or hands a function for it ([`Droppable::applying`]).
    pub fn mapped(&self, module: &Module, atom: impl Fn(ValueId) -> Atom) -> Self {
        match self {
            Self::Never => Self::Never,
            Self::Given(values) => Self::applying(module, values.iter().map(|&value| atom(value))),
        }
    }
}

#[derive(Debug, Clone)]
pub struct Continuation {
    /// The function of a declaration's text this continuation's code was made of: explication gives each continuation it makes the lineage of the function it explicates, contification moves a function's onto the loop it makes of it, and every copy keeps it, so a continuation standing in another function's body says what was inlined there ([`Lineage`]). `None` for one a pass makes.
    pub lineage: Option<Lineage>,
    pub debug_name: Option<String>,
    pub params: Vec<ValueId>,
    pub body: NodeId,
    /// Whether every run entering this continuation leaves it: set on the loop contification makes of a function that still carries its termination ([`Function::terminates`]), and `false` on every other, the safe reading. A loop so marked whose result nothing reads goes where its body does nothing a run observes (`eliminate_dead_loops`), which no claim stated at the function could say once its calls are jumps.
    pub terminates: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum UseTarget {
    Value(ValueId),
    Fun(FunctionId),
    Cont(ContinuationId),
}

pub fn atoms(node: &Node) -> Vec<&Atom> {
    let mut output = Vec::new();
    match node {
        Node::LetValue { value, .. } => output.extend(value.atoms()),
        Node::LetIntrinsic { args, .. }
        | Node::ApplyFun { args, .. }
        | Node::Foreign { args, .. }
        | Node::Halt { args, .. }
        | Node::Cell { args, .. }
        | Node::Box { args, .. }
        | Node::Intrinsic { args, .. } => output.extend(args),
        Node::ApplyCont(edge) => output.extend(&edge.args),
        Node::Switch {
            scrutinee,
            cases,
            default,
        } => {
            output.push(scrutinee);
            for edge in cases.values() {
                output.extend(&edge.args);
            }
            if let Some(edge) = default {
                output.extend(&edge.args);
            }
        }
        Node::LetFun { .. } | Node::LetCont { .. } | Node::Panic(_) | Node::Unreachable => {}
    }
    output
}

/// The atoms `node` itself reads, among those [`atoms`] lists: not what it stores in a slot of a row or a tuple, nor what it hands a call, a jump or a return, which are the places an [`Atom::Filler`] may stand.
pub fn operands(node: &Node) -> Vec<&Atom> {
    match node {
        Node::LetValue { value, .. } => match value {
            ValueExpr::List(elements) => elements.iter().collect(),
            ValueExpr::Rebuilt { of, .. } => vec![of],
            ValueExpr::Literal(_) | ValueExpr::Tuple(_) | ValueExpr::Row(..) => Vec::new(),
        },
        Node::LetIntrinsic { args, .. }
        | Node::Foreign { args, .. }
        | Node::Halt { args, .. }
        | Node::Cell { args, .. }
        | Node::Box { args, .. }
        | Node::Intrinsic {
            op: IntrinsicCall::ListMap,
            args,
            ..
        } => args.iter().collect(),
        // The closure alone: what follows it is handed on, as a call's arguments are.
        Node::Intrinsic {
            op: IntrinsicCall::HeapApply,
            args,
            ..
        } => args.first().into_iter().collect(),
        Node::Switch { scrutinee, .. } => vec![scrutinee],
        Node::Intrinsic {
            op: IntrinsicCall::Frame(_),
            ..
        }
        | Node::ApplyFun { .. }
        | Node::ApplyCont(_)
        | Node::LetFun { .. }
        | Node::LetCont { .. }
        | Node::Panic(_)
        | Node::Unreachable => Vec::new(),
    }
}

pub fn visit_atoms_mut(node: &mut Node, visitor: &mut impl FnMut(&mut Atom)) {
    match node {
        Node::LetValue { value, .. } => match value {
            ValueExpr::Literal(_) => {}
            ValueExpr::List(values) | ValueExpr::Tuple(values) | ValueExpr::Row(_, values) => {
                values.iter_mut().for_each(visitor)
            }
            ValueExpr::Rebuilt { of, slots, .. } => {
                visitor(of);
                slots.iter_mut().for_each(|(_, atom)| visitor(atom));
            }
        },
        Node::LetIntrinsic { args, .. }
        | Node::ApplyFun { args, .. }
        | Node::Foreign { args, .. }
        | Node::Halt { args, .. }
        | Node::Cell { args, .. }
        | Node::Box { args, .. }
        | Node::Intrinsic { args, .. } => args.iter_mut().for_each(visitor),
        Node::ApplyCont(edge) => edge.args.iter_mut().for_each(visitor),
        Node::Switch {
            scrutinee,
            cases,
            default,
        } => {
            visitor(scrutinee);
            for edge in cases.values_mut() {
                edge.args.iter_mut().for_each(&mut *visitor);
            }
            if let Some(edge) = default {
                edge.args.iter_mut().for_each(visitor);
            }
        }
        Node::LetFun { .. } | Node::LetCont { .. } | Node::Panic(_) | Node::Unreachable => {}
    }
}
