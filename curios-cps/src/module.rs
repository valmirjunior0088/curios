//! Arena-backed high CPS.
//!
//! The surface of this module is intentionally small: explication constructs a [`Module`], the optimizer mutates that graph through its checked mutation API, and `curios-emit`'s lowering to WebAssembly consumes it. Stable integer identities, tombstoned arena entries, and deterministic traversal are representation invariants rather than optimizer conventions. Use information is derived on demand (see [`Module::value_use_counts`]) rather than maintained as a shadow arena, and what a pass reads off the module whole is filed with the generation it was read at, which every write through the module's one door advances, so it is handed again only to a reader of the module it was read off.

mod readings;
use readings::*;

mod written;
use written::*;

use {
    super::{
        Atom, Callee, Continuation, ContinuationId, ContinuationIntroduction, Droppable, Edge,
        Function, FunctionId, FunctionIntroduction, Intrinsic, IntrinsicBinding, KnownCall,
        Literal, MemberId, Node, NodeId, Refused, Repr, RowId, Switch, Transfer, UseTarget,
        ValueDef, ValueExpr, ValueId, atoms, nodes_from, visit_atoms_mut,
    },
    curios_common::{Arena, ArenaId},
    curios_num::{Floating, Natural},
    std::{
        collections::{BTreeMap, BTreeSet},
        ops::{Index, IndexMut},
    },
};

/// The recorded fields representation: `width` consecutive parameters of a continuation, starting at `start`, that *are* the fields of one former aggregate parameter.
///
/// The record is what makes a split a fact of the program rather than a convention between passes: [`Module::verify`] holds every group to its continuation's parameter list the way it already holds arities, so a pass that reshapes a recorded parameter list without maintaining the record fails loudly instead of silently disagreeing with the split.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FieldGroup {
    pub start: usize,
    pub width: usize,
}

/// How many values each function live where it was read hands back to its caller ([`Module::return_arities`]).
#[derive(Debug)]
pub struct ReturnArities(BTreeMap<FunctionId, usize>);

impl ReturnArities {
    /// How many values `function` hands back.
    pub fn of(&self, function: FunctionId) -> usize {
        *self
            .0
            .get(&function)
            .unwrap_or_else(|| panic!("{function} was not live where the return arities were read"))
    }

    /// Each function with how many values it hands back.
    pub fn iter(&self) -> impl Iterator<Item = (FunctionId, usize)> + '_ {
        self.0.iter().map(|(&function, &arity)| (function, arity))
    }
}

/// The production CPS representation. Arena slots never move or get reused; deletion writes `None` and deterministic compaction is explicit. Every write passes one door, `Written::write`, which counts it, so what is read off a module can be filed with the generation it was read at.
#[derive(Debug, Clone, Default)]
pub struct Module {
    graph: Written<Graph>,
    /// What passes asked of the module, at the generation it was read at.
    readings: Readings,
}

/// What a [`Module`] holds, reached for writing through its one door.
#[derive(Debug, Clone, Default)]
struct Graph {
    nodes: Arena<NodeId, Node>,
    values: Arena<ValueId, ValueDef>,
    functions: Arena<FunctionId, Function>,
    continuations: Arena<ContinuationId, Continuation>,
    field_groups: BTreeMap<ContinuationId, Vec<FieldGroup>>,
    /// The nominal rows this module's [`ValueExpr::Row`]s belong to, appended by explication and never removed — a row that loses its last construction is simply an unreferenced entry, so the ids stay stable without tombstones.
    rows: Vec<Option<Row>>,
    /// The row a forced description's suspension is built as, registered by explication at the first suspension operation it explicates. This identity survives optimization independently of whether the entry can return a suspension; `entry_suspension` answers that from the current graph.
    suspension: Option<RowId>,
    /// The names of the computed members a [`Panic::Cycle`](crate::Panic::Cycle) states, appended by explication and never removed, so a guard keeps its member's name whatever the optimizer does to the function it was written in.
    members: Vec<String>,
    /// The functions no pass copies into a caller — not the inliner, contification or specialization — so a call of one stays a call. What a caller reaches only on a path it rarely takes belongs here: the path it does take stays small enough for the caller itself to be copied where it is called.
    out_of_line: BTreeSet<FunctionId>,
    /// Each function [`bound_frames`](crate::bound_frames) wrote a twin for, with the twin: what a closure of the function enters where [`IntrinsicCall::HeapApply`](crate::IntrinsicCall::HeapApply) calls it.
    twins: BTreeMap<FunctionId, FunctionId>,
    /// Each construction and list update that had a value to be written into and stays a copy, by its result, which a heap twin of its function shares, with what refused the write.
    refused: BTreeMap<ValueId, Refused>,
    entry: Option<FunctionId>,
}

/// One nominal row — a variant family or a product schema: its debug name, and the carrier of every slot of its heap type. A family carries its tag at slot zero and a product does not; either way this is the width every [`ValueExpr::Row`] naming it is padded to.
#[derive(Debug, Clone)]
pub struct Row {
    pub debug_name: Option<String>,
    pub slots: Vec<Slot>,
}

impl Row {
    /// The arity every construction of this row carries.
    pub fn width(&self) -> usize {
        self.slots.len()
    }
}

/// What one slot of a row's heap type holds.
///
/// Explication decides this from the erased shape recorded on each constructor's fields, and it is the whole point of keying a heap type by row: an arity-keyed type is shared by every constructor of that arity module-wide, so the join over any slot's stores is the top type and nothing can be said about it. A row's slots are written by that row alone, so a slot whose every writer agrees names a carrier — a register for the scalars, a declared heap type for the shapes — and the emitter declares the wasm field at it.
///
/// Slots are assigned by carrier rather than by field position, which is what keeps a family from widening: a constructor's fields are distributed into the slot range their carrier owns, so two constructors sharing a carrier share its slots and only a disagreement costs width. Positional assignment would be free and type almost nothing, since a slot shared by disagreeing constructors joins to the top type, while a disjoint range per constructor would widen every row for little more typing.
///
/// A shape stays [`Slot::Opaque`] when no single heap type names its population: a `Nat` or `Int` is an i31 or a boxed magnitude, a packed carrier an immediate inside the envelope and a rope past it, and a value of a family whose one bare constructor rides the i31 is a row struct only on its other paths. A family-typed field names its row only where explication finds that costs the row no width.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Slot {
    /// A variant family's discriminant, at slot zero, as wide as constructors are counted; a product row carries none.
    Tag,
    /// A raw unsigned machine-word payload — a `Bool`, a `Byte`, or a constructor of a family that carries nothing, riding its number. Never a `Nat` or `Int`, which is a reference and takes [`Slot::Opaque`].
    Nat,
    /// A raw binary64 payload — the one slot that deletes an allocation rather than a coercion, since the boxed `Flt` it replaces is a heap object of its own.
    Flt,
    /// A list rope, read at its base with no test of its shape, where a uniform reference enters the base by testing each final shape.
    List,
    /// A closure of the given arity. Its environment base is *not* final — it is the supertype of every per-closure environment of that arity — so this is a slot that deletes an `is_subtype` libcall rather than an inline check.
    Closure(usize),
    /// A value of the named nominal row. A row's heap type is final, so this is the slot whose read needs no cast at all once Binaryen has the static type.
    Row(RowId),
    /// The uniform reference: a polymorphic payload, or one whose shape names no single heap type.
    Opaque,
}

impl Slot {
    /// The representation a read of this slot produces.
    pub fn repr(self) -> Repr {
        match self {
            Slot::Tag | Slot::Nat => Repr::Nat,
            Slot::Flt => Repr::Flt,
            Slot::List => Repr::List,
            Slot::Closure(_) | Slot::Row(_) | Slot::Opaque => Repr::Ref,
        }
    }
}

impl Module {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn entry(&self) -> Option<FunctionId> {
        self.graph.entry
    }

    /// Keep `function` out of line: no pass copies its body into a caller.
    pub fn keep_out_of_line(&mut self, function: FunctionId) {
        self.graph.write().out_of_line.insert(function);
    }

    /// Whether `function` is kept out of line.
    pub fn is_out_of_line(&self, function: FunctionId) -> bool {
        self.graph.out_of_line.contains(&function)
    }

    /// Record `twin` as the function that runs `original` on the heap.
    pub(crate) fn record_twin(&mut self, original: FunctionId, twin: FunctionId) {
        self.graph.write().twins.insert(original, twin);
    }

    /// Record that what builds `result` stays a copy, and what refused it the value it would have been written into.
    pub(crate) fn record_refused_write(&mut self, result: ValueId, refused: Refused) {
        self.graph.write().refused.insert(result, refused);
    }

    /// What refused the write of what builds `result`, where one was refused.
    pub(crate) fn refused_write(&self, result: ValueId) -> Option<&Refused> {
        self.graph.refused.get(&result)
    }

    /// Forget each twin whose function or twin is not among `live`.
    pub(crate) fn retain_twins(&mut self, live: &BTreeSet<FunctionId>) {
        let kept = |original: &FunctionId, twin: &FunctionId| {
            live.contains(original) && live.contains(twin)
        };
        if !self
            .graph
            .twins
            .iter()
            .all(|(original, twin)| kept(original, twin))
        {
            self.graph
                .write()
                .twins
                .retain(|original, twin| kept(original, twin));
        }
    }

    /// The function that runs `function` on the heap, taking its parameters and then the continuation its answer goes to, where one was written.
    pub fn twin(&self, function: FunctionId) -> Option<FunctionId> {
        self.graph.twins.get(&function).copied()
    }

    /// The registered suspension representation, independent of the entry capability [`Self::entry_suspension`] derives.
    pub fn suspension(&self) -> Option<RowId> {
        self.graph.suspension
    }

    /// The suspension's row, registered on first use: the handles and the cells waited on, the cancel, what runs first on resuming and the frames, in that order.
    ///
    /// The handles, the cells and the frames are lists, so their slots name the rope base the readers take. The other two stay uniform: what runs first is a description or a nested suspension, and nothing on the suspended path is hot enough to pay for typing the cancel.
    pub fn suspension_row(&mut self) -> RowId {
        if let Some(row) = self.graph.suspension {
            return row;
        }
        let row = self.add_row(Row {
            debug_name: Some("suspension".to_string()),
            slots: vec![
                Slot::List,
                Slot::List,
                Slot::Opaque,
                Slot::Opaque,
                Slot::List,
            ],
        });
        self.graph.write().suspension = Some(row);
        row
    }

    /// The recorded fields representations, by continuation.
    pub fn field_groups(&self) -> &BTreeMap<ContinuationId, Vec<FieldGroup>> {
        &self.graph.field_groups
    }

    /// Register a nominal row and hand back its identity. Explication is the only caller; see [`ValueExpr::Row`].
    pub fn add_row(&mut self, row: Row) -> RowId {
        let id = self.reserve_row();
        self.define_row(id, row);
        id
    }

    /// Claim an identity before the row it names is known.
    ///
    /// A row's slots may name other rows, and a self-referential declaration names its own — so the identity has to exist before the slots are computed, or computing them would not terminate. An undefined row is a compiler bug, and [`Module::row`] says so rather than carrying an `Option` every caller would unwrap.
    pub fn reserve_row(&mut self) -> RowId {
        let id = RowId::from_index(self.graph.write().rows.len());
        self.graph.write().rows.push(None);
        id
    }

    pub fn define_row(&mut self, id: RowId, row: Row) {
        self.graph.write().rows[id.index()] = Some(row);
    }

    pub fn row(&self, id: RowId) -> &Row {
        self.graph.rows[id.index()]
            .as_ref()
            .unwrap_or_else(|| panic!("{id} was reserved and never defined"))
    }

    /// The row at `id`, where one was defined. [`Module::row`] is the reading of everything that trusts the module; this is the verifier's and the printer's, which meet a module that may name a row nothing defined.
    pub(crate) fn defined_row(&self, id: RowId) -> Option<&Row> {
        self.graph.rows.get(id.index()).and_then(Option::as_ref)
    }

    /// What a transfer hands a slot its construction never wrote: what the constructed row's field holds there — zero for a register slot, since a register has no null, and null, as [`Atom::Filler`], for a reference. `None` is a tuple, whose every field is a reference.
    pub fn pad(&self, row: Option<RowId>, index: usize) -> Atom {
        match row.map(|row| self.row(row).slots[index]) {
            Some(Slot::Tag | Slot::Nat) => Atom::Literal(Literal::Nat(Natural::zero())),
            Some(Slot::Flt) => Atom::Literal(Literal::Flt(Floating::zero(false))),
            Some(Slot::List | Slot::Closure(_) | Slot::Row(_) | Slot::Opaque) | None => {
                Atom::Filler
            }
        }
    }

    /// The representation a read of `row`'s slot at `index` produces. The one result representation that is a fact of the module rather than of the operation, which is why [`Intrinsic::result_repr`] cannot answer it alone.
    pub fn slot_repr(&self, row: RowId, index: usize) -> Repr {
        self.row(row).slots[index].repr()
    }

    /// The representation `op` produces, resolving a row read against this module's slot carriers.
    pub fn result_repr(&self, op: &Intrinsic) -> Repr {
        match op {
            Intrinsic::RowGet(row, index) => self.slot_repr(*row, *index),
            _ => op.result_repr(),
        }
    }

    /// Register the name of a computed member and hand back its identity. Explication is the only caller; see [`Panic::Cycle`](crate::Panic::Cycle).
    pub fn add_member(&mut self, name: String) -> MemberId {
        let id = MemberId::from_index(self.graph.write().members.len());
        self.graph.write().members.push(name);
        id
    }

    /// The names of the computed members, each at its identity's place.
    pub fn members(&self) -> &[String] {
        &self.graph.members
    }

    pub fn rows(&self) -> impl Iterator<Item = (RowId, &Row)> {
        (0..self.graph.rows.len())
            .map(RowId::from_index)
            .map(|id| (id, self.row(id)))
    }

    /// Record that `continuation`'s parameter at `start` was spliced into `width` fields: the new group, *and* every group past it shifted by the parameters the splice added.
    ///
    /// Recording and shifting are one operation because they are one fact: a caller recording without shifting would leave stale starts, reachable as soon as two parameters of one continuation are split in the same pass. Groups are kept sorted by start; [`Module::verify`] holds them to the parameter list.
    pub fn record_split(&mut self, continuation: ContinuationId, start: usize, width: usize) {
        let groups = self
            .graph
            .write()
            .field_groups
            .entry(continuation)
            .or_default();
        for group in groups.iter_mut() {
            if group.start > start {
                group.start += width - 1;
            }
        }
        groups.push(FieldGroup { start, width });
        groups.sort_by_key(|group| group.start);
    }

    /// Maintain the record across a parameter removal: shift groups past each removed index down, shrink groups losing a member, and drop groups emptied entirely. The caller removes the parameters; this keeps the record telling the truth about what remains.
    pub fn remove_params_from_record(
        &mut self,
        continuation: ContinuationId,
        removed: &BTreeSet<usize>,
    ) {
        let Some(groups) = self.graph.write().field_groups.get_mut(&continuation) else {
            return;
        };
        for group in groups.iter_mut() {
            let inside = removed
                .iter()
                .filter(|&&index| index >= group.start && index < group.start + group.width)
                .count();
            let before = removed.iter().filter(|&&index| index < group.start).count();
            group.start -= before;
            group.width -= inside;
        }
        groups.retain(|group| group.width > 0);
        if groups.is_empty() {
            self.graph.write().field_groups.remove(&continuation);
        }
    }

    pub fn set_entry(&mut self, entry: FunctionId) {
        self.graph.write().entry = Some(entry);
    }

    pub fn nodes(&self) -> &[Option<Node>] {
        self.graph.nodes.slots()
    }

    pub fn values(&self) -> &[Option<ValueDef>] {
        self.graph.values.slots()
    }

    pub fn functions(&self) -> &[Option<Function>] {
        self.graph.functions.slots()
    }

    pub fn continuations(&self) -> &[Option<Continuation>] {
        self.graph.continuations.slots()
    }

    pub fn node(&self, id: NodeId) -> Option<&Node> {
        self.graph.nodes.get(id)
    }

    /// The call `id` holds, where it is a live call of a known function.
    pub fn known_call(&self, id: NodeId) -> Option<KnownCall> {
        match self.node(id)? {
            Node::ApplyFun {
                callee: Callee::Known(callee),
                args,
                return_to,
            } => Some(KnownCall {
                id,
                callee: *callee,
                args: args.clone(),
                return_to: *return_to,
            }),
            _ => None,
        }
    }

    /// The introduction `id` holds, where it is a live `LetFun`.
    pub fn function_introduction(&self, id: NodeId) -> Option<FunctionIntroduction> {
        match self.node(id)? {
            Node::LetFun { functions, body } => Some(FunctionIntroduction {
                id,
                functions: functions.clone(),
                body: *body,
            }),
            _ => None,
        }
    }

    /// The introduction `id` holds, where it is a live `LetCont`.
    pub fn continuation_introduction(&self, id: NodeId) -> Option<ContinuationIntroduction> {
        match self.node(id)? {
            Node::LetCont {
                continuations,
                body,
            } => Some(ContinuationIntroduction {
                id,
                continuations: continuations.clone(),
                body: *body,
            }),
            _ => None,
        }
    }

    /// The transfer `id` holds, where it is a live jump or switch.
    pub fn transfer(&self, id: NodeId) -> Option<Transfer> {
        match self.node(id)? {
            Node::ApplyCont(edge) => Some(Transfer::Jump {
                id,
                edge: edge.clone(),
            }),
            Node::Switch {
                scrutinee,
                cases,
                default,
            } => Some(Transfer::Switch(Switch {
                id,
                scrutinee: scrutinee.clone(),
                cases: cases.clone(),
                default: default.clone(),
            })),
            _ => None,
        }
    }

    /// The binding `id` holds, where it is a live `LetIntrinsic`.
    pub fn intrinsic_binding(&self, id: NodeId) -> Option<IntrinsicBinding> {
        match self.node(id)? {
            Node::LetIntrinsic {
                result,
                op,
                args,
                next,
            } => Some(IntrinsicBinding {
                id,
                result: *result,
                op: *op,
                args: args.clone(),
                next: *next,
            }),
            _ => None,
        }
    }

    pub fn function(&self, id: FunctionId) -> Option<&Function> {
        self.graph.functions.get(id)
    }

    /// Whether a call of `callee` handing `arguments`, its result unread, may simply not happen: [`Function::droppable`] names what it must be handed, each a parameter handed a function droppable at every call. A value named that is no parameter is one this call cannot hand, so the call is kept: a name a pass renamed without the claim, or a capture no copy or substitution has put a function in place of yet.
    pub fn may_drop_call(&self, callee: FunctionId, arguments: &[Atom]) -> bool {
        let Some(function) = self.function(callee) else {
            return false;
        };
        let Droppable::Given(values) = &function.droppable else {
            return false;
        };
        values.iter().all(|value| {
            function
                .params
                .iter()
                .position(|param| param == value)
                .and_then(|position| arguments.get(position))
                .is_some_and(|argument| match argument {
                    Atom::Fun(handed) => self
                        .function(*handed)
                        .is_some_and(|definition| definition.droppable.always()),
                    Atom::Value(_) | Atom::Literal(_) | Atom::Filler => false,
                })
        })
    }

    /// Map every claim naming a value `known` replaces, as [`Droppable::mapped`] maps a copy's, answering whether one changed: a claim follows a substitution of what it names, as each site naming the value does, or it would go on naming a value no call can hand.
    pub(crate) fn substitute_claims(&mut self, known: &BTreeMap<ValueId, Atom>) -> bool {
        let mapped = self
            .live_functions()
            .filter_map(|(id, function)| match &function.droppable {
                Droppable::Given(values)
                    if values.iter().any(|value| known.contains_key(value)) =>
                {
                    let droppable = function.droppable.mapped(self, |value| {
                        known.get(&value).cloned().unwrap_or(Atom::Value(value))
                    });
                    Some((id, droppable))
                }
                Droppable::Given(_) | Droppable::Never => None,
            })
            .collect::<Vec<_>>();
        let changed = !mapped.is_empty();
        for (id, droppable) in mapped {
            self[id].droppable = droppable;
        }
        changed
    }

    /// Whether a closure call passing `arguments` may become a known call of `function`: it takes that many parameters.
    ///
    /// A closure is called with as many arguments as its function takes, so a call whose closure is known to be a function of another arity stands where no run arrives. Such a call is written wherever a value decides a result's type: the result is a thunk in one arm and a function in another, one continuation applies it either way, and a copy of that continuation specialized to one arm keeps the other arm's application. The pass that learns the closure makes that call [`Node::Unreachable`] rather than a known call, which the verifier refuses and every reader of a known callee's parameters would misread. A function not defined yet is not judged.
    pub(crate) fn applies(&self, function: FunctionId, arguments: usize) -> bool {
        self.function(function)
            .is_none_or(|definition| definition.params.len() == arguments)
    }

    pub fn continuation(&self, id: ContinuationId) -> Option<&Continuation> {
        self.graph.continuations.get(id)
    }

    pub fn value(&self, id: ValueId) -> Option<&ValueDef> {
        self.graph.values.get(id)
    }

    /// The live nodes, in identity order.
    pub fn live_nodes(&self) -> impl Iterator<Item = (NodeId, &Node)> {
        self.graph.nodes.iter_live()
    }

    /// The live functions, in identity order.
    pub fn live_functions(&self) -> impl Iterator<Item = (FunctionId, &Function)> {
        self.graph.functions.iter_live()
    }

    /// The live continuations, in identity order.
    pub fn live_continuations(&self) -> impl Iterator<Item = (ContinuationId, &Continuation)> {
        self.graph.continuations.iter_live()
    }

    pub fn node_ids(&self) -> impl Iterator<Item = NodeId> {
        self.graph.nodes.live_ids()
    }

    pub fn value_ids(&self) -> impl Iterator<Item = ValueId> {
        self.graph.values.live_ids()
    }

    pub fn function_ids(&self) -> impl Iterator<Item = FunctionId> {
        self.graph.functions.live_ids()
    }

    pub fn continuation_ids(&self) -> impl Iterator<Item = ContinuationId> {
        self.graph.continuations.live_ids()
    }

    /// The values that may be constant data: a literal, and a construction every slot of which is a literal, a filler, a function or such a value. Every binding `curios-emit` hoists into a global is one, interned structurally so equal constants share it, and a value named by many uses whatever reads it; a closure some construction holds counts whatever it captures, which only widens the set.
    pub fn constant_data(&self) -> BTreeSet<ValueId> {
        let mut constant = BTreeSet::new();
        // Constructions are visited until nothing joins, since one may name a constant bound later in identity order.
        loop {
            let before = constant.len();
            for (_, node) in self.graph.nodes.iter_live() {
                let Node::LetValue { result, value, .. } = node else {
                    continue;
                };
                let holds = |atom: &Atom| match atom {
                    Atom::Literal(_) | Atom::Filler | Atom::Fun(_) => true,
                    Atom::Value(value) => constant.contains(value),
                };
                let is = match value {
                    ValueExpr::Literal(_) => true,
                    ValueExpr::List(atoms) | ValueExpr::Tuple(atoms) | ValueExpr::Row(_, atoms) => {
                        atoms.iter().all(holds)
                    }
                    ValueExpr::Rebuilt { .. } => false,
                };
                if is {
                    constant.insert(*result);
                }
            }
            if constant.len() == before {
                return constant;
            }
        }
    }

    /// Count, per value, how many times it is referenced across the module. A value's use sites are its operand occurrences plus its use as an indirect callee; definitions (`LetValue`/`LetIntrinsic` results, parameters) are not uses, so an unreferenced value is absent from the map. Derived on demand rather than maintained incrementally.
    pub(crate) fn value_use_counts(&self) -> BTreeMap<ValueId, usize> {
        let mut counts = BTreeMap::new();
        for (_, node) in self.graph.nodes.iter_live() {
            for atom in atoms(node) {
                if let Atom::Value(value) = atom {
                    *counts.entry(*value).or_insert(0) += 1;
                }
            }
            if let Node::ApplyFun {
                callee: Callee::Closure(value),
                ..
            } = node
            {
                *counts.entry(*value).or_insert(0) += 1;
            }
        }
        counts
    }

    /// The functions some node names as a value rather than calling by name. Each becomes a closure, entered through its arity's uniform `clsr/N` signature by the wrapper `curios-emit` builds for it, so nothing about its own parameters or results may be re-keyed.
    ///
    /// Read over every node of the arena rather than those a live body reaches, because the wrapper set and the representation decided around it must be the same set: a function one counted as escaping and the other did not would be tail-called by a wrapper at a signature it no longer has.
    pub fn escaping_functions(&self) -> BTreeSet<FunctionId> {
        let mut escaping = BTreeSet::new();
        for node in self.graph.nodes.slots().iter().flatten() {
            for atom in atoms(node) {
                if let Atom::Fun(function) = atom {
                    escaping.insert(*function);
                }
            }
        }
        escaping
    }

    /// How many values each live function hands back to its caller, one count for every function live here.
    ///
    /// A function's returns are its edges to its own return sentinel, so the arity those edges carry *is* its result count — nothing declares it, and adding a field to say so would mean restating it at every construction site rather than reading it off the one place that already knows. A function with no such edge returns through some tail position instead: a foreign call, a cell operation, or a `ListMap` hands back what that operation produces, a closure call hands back the one value its shared type carries, and a tail call to a known function hands back whatever *that* function does — which is why the last of those is resolved by propagation rather than locally. A function with none of those neither returns nor is called for a result, and takes the one value every function returns unless a protocol widened it.
    ///
    /// Where a function has both a return edge and a constrained tail position, the edge is taken and the disagreement is left to [`Module::verify`], whose business it is to report rather than to paper over.
    pub fn return_arities(&self) -> ReturnArities {
        let mut settled = BTreeMap::<FunctionId, usize>::new();
        let mut inherits = BTreeMap::<FunctionId, BTreeSet<FunctionId>>::new();

        for (function, definition) in self.graph.functions.iter_live() {
            let sentinel = definition.return_cont;
            let mut edges = None;
            let mut operation = None;
            let mut tail_calls = BTreeSet::new();

            for node_id in nodes_from(self, definition.body) {
                let mut returning = |edge: &Edge| {
                    if edge.target == sentinel {
                        edges.get_or_insert(edge.args.len());
                    }
                };
                match &self[node_id] {
                    Node::ApplyCont(edge) => returning(edge),
                    Node::Switch { cases, default, .. } => {
                        cases.values().chain(default.as_ref()).for_each(returning);
                    }
                    Node::ApplyFun {
                        callee,
                        return_to: to,
                        ..
                    } if *to == sentinel => match callee {
                        Callee::Known(callee) => {
                            tail_calls.insert(*callee);
                        }
                        Callee::Closure(_) => operation = operation.or(Some(1)),
                    },
                    Node::Foreign {
                        function,
                        return_to,
                        ..
                    } if *return_to == sentinel => {
                        operation =
                            operation.or(Some(function.signature().imported_results().len()));
                    }
                    Node::Cell { op, return_to, .. } if *return_to == sentinel => {
                        operation = operation.or(Some(op.result_arity()));
                    }
                    Node::Box { op, return_to, .. } if *return_to == sentinel => {
                        operation = operation.or(Some(op.result_arity()));
                    }
                    Node::Intrinsic { op, return_to, .. } if *return_to == sentinel => {
                        operation = operation.or(Some(op.result_arity()));
                    }
                    _ => {}
                }
            }

            match edges.or(operation) {
                Some(arity) => {
                    settled.insert(function, arity);
                }
                None => {
                    inherits.insert(function, tail_calls);
                }
            }
        }

        // Propagate along tail calls until nothing more resolves. Whatever is left over is mutually tail-recursive with nothing that ever returns, so no edge constrains it.
        while inherits
            .values()
            .flatten()
            .any(|to| settled.contains_key(to))
        {
            for (function, tail_calls) in &inherits {
                if let Some(arity) = tail_calls.iter().find_map(|to| settled.get(to)).copied() {
                    settled.insert(*function, arity);
                }
            }
            inherits.retain(|function, _| !settled.contains_key(function));
        }
        for function in inherits.into_keys() {
            settled.insert(function, 1);
        }
        ReturnArities(settled)
    }

    pub fn reserve_node(&mut self) -> NodeId {
        self.graph.write().nodes.reserve()
    }

    pub fn add_node(&mut self, node: Node) -> NodeId {
        let id = self.reserve_node();
        self.define_node(id, node);
        id
    }

    pub fn define_node(&mut self, id: NodeId, node: Node) {
        self.graph.write().nodes.define(id, node);
    }

    pub fn add_value(&mut self, debug_name: Option<String>) -> ValueId {
        self.add_value_def(ValueDef {
            debug_name,
            shape: None,
        })
    }

    /// Mint a value from a whole definition: a copy of another value carries everything that value states, and explication states what erasure recorded.
    pub fn add_value_def(&mut self, definition: ValueDef) -> ValueId {
        self.graph.write().values.mint(definition)
    }

    pub fn reserve_function(&mut self) -> FunctionId {
        self.graph.write().functions.reserve()
    }

    pub fn define_function(&mut self, id: FunctionId, function: Function) {
        self.graph.write().functions.define(id, function);
    }

    pub fn add_function(&mut self, function: Function) -> FunctionId {
        self.graph.write().functions.mint(function)
    }

    pub fn reserve_continuation(&mut self) -> ContinuationId {
        self.graph.write().continuations.reserve()
    }

    pub fn define_continuation(&mut self, id: ContinuationId, continuation: Continuation) {
        self.graph.write().continuations.define(id, continuation);
    }

    pub fn add_continuation(&mut self, continuation: Continuation) -> ContinuationId {
        self.graph.write().continuations.mint(continuation)
    }

    pub fn remove_node(&mut self, id: NodeId) -> Option<Node> {
        self.graph.write().nodes.remove(id)
    }

    /// Replace a live node in place, where [`Module::define_node`] fills a reserved one.
    pub(crate) fn set_node(&mut self, id: NodeId, node: Node) {
        self.graph.write().nodes.set(id, node);
    }

    pub(crate) fn node_mut(&mut self, id: NodeId) -> Option<&mut Node> {
        self.graph.write().nodes.get_mut(id)
    }

    pub(crate) fn live_nodes_mut(&mut self) -> impl Iterator<Item = (NodeId, &mut Node)> {
        self.graph.write().nodes.iter_live_mut()
    }

    pub(crate) fn live_functions_mut(
        &mut self,
    ) -> impl Iterator<Item = (FunctionId, &mut Function)> {
        self.graph.write().functions.iter_live_mut()
    }

    pub(crate) fn live_continuations_mut(
        &mut self,
    ) -> impl Iterator<Item = (ContinuationId, &mut Continuation)> {
        self.graph.write().continuations.iter_live_mut()
    }

    pub(crate) fn remove_value(&mut self, id: ValueId) {
        self.graph.write().values.remove(id);
    }

    pub(crate) fn remove_function(&mut self, id: FunctionId) {
        self.graph.write().functions.remove(id);
    }

    /// Tombstone a continuation, and with it the fields record of its parameters, which describes nothing once they are gone.
    pub(crate) fn remove_continuation(&mut self, id: ContinuationId) {
        self.graph.write().continuations.remove(id);
        self.graph.write().field_groups.remove(&id);
    }

    pub(crate) fn retain_nodes(&mut self, keep: &BTreeSet<NodeId>) {
        if !self.node_ids().all(|id| keep.contains(&id)) {
            self.graph.write().nodes.retain(keep);
        }
    }

    pub(crate) fn retain_values(&mut self, keep: &BTreeSet<ValueId>) {
        if !self.value_ids().all(|id| keep.contains(&id)) {
            self.graph.write().values.retain(keep);
        }
    }

    pub(crate) fn retain_functions(&mut self, keep: &BTreeSet<FunctionId>) {
        if !self.function_ids().all(|id| keep.contains(&id)) {
            self.graph.write().functions.retain(keep);
        }
    }

    /// Tombstone every continuation outside `keep`, and drop the fields record of each one that goes.
    pub(crate) fn retain_continuations(&mut self, keep: &BTreeSet<ContinuationId>) {
        if !self.continuation_ids().all(|id| keep.contains(&id)) {
            self.graph.write().continuations.retain(keep);
        }
        if !self.graph.field_groups.keys().all(|id| keep.contains(id)) {
            self.graph
                .write()
                .field_groups
                .retain(|continuation, _| keep.contains(continuation));
        }
    }

    pub fn replace_atom(&mut self, from: UseTarget, replacement: Atom) {
        for (_, node) in self.graph.write().nodes.iter_live_mut() {
            visit_atoms_mut(node, &mut |atom| {
                let matches = match (&from, &*atom) {
                    (UseTarget::Value(a), Atom::Value(b)) => a == b,
                    (UseTarget::Fun(a), Atom::Fun(b)) => a == b,
                    _ => false,
                };
                if matches {
                    *atom = replacement.clone();
                }
            });
        }
    }

    /// [`Module::replace_atom`] for every value `replacements` names, in one walk of the live nodes.
    pub fn replace_values(&mut self, replacements: &BTreeMap<ValueId, Atom>) {
        if replacements.is_empty() {
            return;
        }
        for (_, node) in self.graph.write().nodes.iter_live_mut() {
            visit_atoms_mut(node, &mut |atom| {
                if let Atom::Value(value) = atom
                    && let Some(replacement) = replacements.get(value)
                {
                    *atom = replacement.clone();
                }
            });
        }
    }

    pub fn tombstones(&self) -> (usize, usize, usize, usize) {
        let return_continuations = self
            .graph
            .functions
            .iter_live()
            .map(|(_, function)| function.return_cont)
            .collect::<BTreeSet<_>>();
        (
            self.graph.nodes.tombstone_count(),
            self.graph.values.tombstone_count(),
            self.graph.functions.tombstone_count(),
            self.graph
                .continuations
                .slots()
                .iter()
                .enumerate()
                .filter(|(index, slot)| {
                    slot.is_none() && !return_continuations.contains(&ContinuationId(*index as u32))
                })
                .count(),
        )
    }
}

/// A node read by an id the reader holds from a live part of the module, which the arena states to be live ([`Arena`]'s `Index`): [`Module::node`] asks whether it is.
impl Index<NodeId> for Module {
    type Output = Node;

    #[track_caller]
    fn index(&self, id: NodeId) -> &Node {
        &self.graph.nodes[id]
    }
}

impl IndexMut<NodeId> for Module {
    #[track_caller]
    fn index_mut(&mut self, id: NodeId) -> &mut Node {
        &mut self.graph.write().nodes[id]
    }
}

/// A function read by an id the reader holds from a live part of the module, as a node is.
impl Index<FunctionId> for Module {
    type Output = Function;

    #[track_caller]
    fn index(&self, id: FunctionId) -> &Function {
        &self.graph.functions[id]
    }
}

impl IndexMut<FunctionId> for Module {
    #[track_caller]
    fn index_mut(&mut self, id: FunctionId) -> &mut Function {
        &mut self.graph.write().functions[id]
    }
}

/// A continuation read by an id the reader holds from a live part of the module, as a node is.
impl Index<ContinuationId> for Module {
    type Output = Continuation;

    #[track_caller]
    fn index(&self, id: ContinuationId) -> &Continuation {
        &self.graph.continuations[id]
    }
}

impl IndexMut<ContinuationId> for Module {
    #[track_caller]
    fn index_mut(&mut self, id: ContinuationId) -> &mut Continuation {
        &mut self.graph.write().continuations[id]
    }
}

/// A value read by an id the reader holds from a live part of the module, as a node is.
impl Index<ValueId> for Module {
    type Output = ValueDef;

    #[track_caller]
    fn index(&self, id: ValueId) -> &ValueDef {
        &self.graph.values[id]
    }
}
