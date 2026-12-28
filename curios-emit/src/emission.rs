//! The private emission model: the structured program `machine` produces and the emitters consume — bodies of bindings, the labeled join blocks their jumps enter, and the one transfer that ends each.

use {
    super::{EmissionBlockName, EmissionClosureName, EmissionFunctionName, EmissionValueName},
    curios_abi::ForeignFunction,
    curios_num::{Binary, Integer, Natural},
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        sync::Arc,
    },
};

/// A constructed value: the scalar immediates, packed `Bytes`, `List`/`Tuple` aggregates, a nominal `Row`, and `Closure` naming its definition plus the captures filling its environment. Aggregates are flat — an element is the name of an already-bound value, or, in a row's or a tuple's slot, a filler, never nested `EmissionData` — so constructing one is a single allocation. `EmissionData` is also the payload of module consts, where codegen materialises it into a wasm global.
#[derive(Debug, Clone)]
pub enum EmissionData {
    Nat(Natural),
    Int(Integer),
    Flt(f64),
    Bytes(Binary),
    List(Vec<EmissionValueName>),
    Tuple(Vec<EmissionArg>),
    /// A nominal row's construction, at that row's full width. Emitted as the row's own final struct type rather than an arity-keyed `$tuple/N`, which is what makes every read of it an exact cast.
    Row(curios_cps::RowId, Vec<EmissionArg>),
    Closure(EmissionClosureName, Vec<EmissionValueName>),
}

/// One computation over already-bound values: every variant produces exactly one value and has no effect a reader can see, anything stateful being an [`EmissionTail`]. A rebuild writes, into memory nothing but it reads from there on, so it is ordered where it stands like every binding and never interned.
#[derive(Debug, Clone)]
pub enum EmissionCode {
    /// One [`curios_cps::Intrinsic`] over its operands, in the order and arity the op fixes — verified at the CPS boundary, so codegen indexes the vector directly. The scalar rows (`Nat*`/`Int*`/`Flt*`) compute inline on an i31 or an `f64` and call a shared helper past it; the `Bytes*`/`List*` rows are rope operations, inline where an immediate or a leaf answers and a shared helper otherwise.
    Intrinsic(curios_cps::Intrinsic, Vec<EmissionValueName>),
    /// The list-map runtime helper call: list first, mapper second, into a fresh list of the same length, through the shared `$list/map` rope helper. Not an [`Intrinsic`](Self::Intrinsic) member because it is no [`curios_cps::Intrinsic`] upstream — it runs a closure, so CPS carries it as the call-shaped `curios_cps::IntrinsicCall` with a return continuation, and only structurization collapses it to a pure helper call.
    ListMap(EmissionValueName, EmissionValueName),
    /// `of`, a value of `row`, with each of `slots` written with the value beside it: [`curios_cps::ValueExpr::Rebuilt`].
    Rebuild {
        row: curios_cps::RowId,
        of: EmissionValueName,
        slots: Vec<usize>,
        values: Vec<EmissionArg>,
    },
}

/// The right-hand side of one binding in the emission body.
#[derive(Debug, Clone)]
pub enum EmissionValue {
    Pure(EmissionData),
    Eval(EmissionCode),
}

/// A labeled join point inside a region: `params` are its block parameters — the SSA replacement for φ-nodes, bound afresh on every entry from a [`EmissionJumpTarget`] — and `region` its body. Blocks are also how calls continue: a call's `resume` names the block that receives its result, and a backward jump to a loop header block is how the loops contification leaves behind close.
#[derive(Debug, Clone)]
pub struct EmissionBlock {
    pub params: Vec<EmissionValueName>,
    pub region: EmissionBody,
}

/// One branch edge: the destination block plus the arguments feeding its parameters, positionally. This is the IR's φ-mechanism — a block parameter's value is whatever the taken edge passed for it.
#[derive(Debug, Clone)]
pub struct EmissionJumpTarget {
    pub target: EmissionBlockName,
    pub params: Vec<EmissionArg>,
}

/// What one edge passes for one block parameter, or one slot of a row or a tuple holds.
///
/// A named value in every ordinary case. [`EmissionArg::Filler`] is absence: null wherever the destination is a reference, and, where the destination is a parameter the representation analysis holds in a register, that register's zero — the one case a null cannot land, decided here because the carrier is decided after the filler was written.
#[derive(Debug, Clone)]
pub enum EmissionArg {
    Value(EmissionValueName),
    /// No value: a slot no construction of that width writes, or an argument nothing reads.
    Filler,
}

/// A multi-way branch on a scalar: `operand` is read as an unsigned `u32` (a constructor tag or nat), each case maps one value to its edge, and `default` catches the rest — `None` means the cases are exhaustive, and a match with no cases and no default is emitted as a refusal. Codegen picks the dispatch shape (a `br_table` for dense-from-zero tags, an `if` for two-way, a binary search otherwise); the IR just states the table.
#[derive(Debug, Clone)]
pub struct EmissionMatchTarget {
    pub operand: EmissionValueName,
    pub cases: BTreeMap<u32, EmissionJumpTarget>,
    pub default: Option<EmissionJumpTarget>,
}

/// A user-code call in tail position: `Direct` names a known function, `Indirect` invokes a closure value through the shared closure type of its arity (`call_indirect` through the module's closure table), and `Heap` invokes the closure's heap entry, its `params` the closure's arguments and then the continuation its answer goes to, through the heap table beside its arity's ([`curios_cps::IntrinsicCall::HeapApply`]). Each names the `resume` block, which receives the callee's results as its parameters — one for a closure call, the callee's result count for a direct one — except when `resume` is the enclosing body's return sentinel, where the call is a genuine tail call and codegen emits `return_call`/`return_call_indirect` instead of branching.
#[derive(Debug, Clone)]
pub enum EmissionCallTarget {
    Direct {
        target: EmissionFunctionName,
        params: Vec<EmissionArg>,
        resume: EmissionBlockName,
    },
    Indirect {
        target: EmissionValueName,
        params: Vec<EmissionArg>,
        resume: EmissionBlockName,
    },
    Heap {
        target: EmissionValueName,
        params: Vec<EmissionArg>,
        resume: EmissionBlockName,
    },
}

/// A host-provided intrinsic in tail position. Returning foreign calls carry the block that receives their results; a diverging one does not. Purity analysis treats any `EmissionTail::Host` as the impure boundary of its enclosing region tree.
#[derive(Debug, Clone)]
pub enum EmissionHostTarget {
    /// A store-described host call: `function`'s `WireSignature` fixes the operand order/types and the resume shape — `resume` takes one block parameter per result the import hands back, the signature's and then the lane's token, so a multi-result record arrives as parallel block parameters.
    Foreign {
        function: Arc<ForeignFunction>,
        operands: Vec<EmissionValueName>,
        resume: EmissionBlockName,
    },
    /// A call to a host row that diverges: `function`'s signature fixes the operands, and nothing resumes after it.
    Halt {
        function: Arc<ForeignFunction>,
        operands: Vec<EmissionValueName>,
    },
}

/// A guest write-once cell op in tail position. Same `resume` discipline as `EmissionHostTarget`, but serviced inline in codegen (no host import). Purity analysis treats any `EmissionTail::Cell` as an impure boundary, like `Host`.
#[derive(Debug, Clone)]
pub enum EmissionCellTarget {
    /// An empty cell, represented by a null field.
    Reserve { resume: EmissionBlockName },
    Fill {
        cell: EmissionValueName,
        value: EmissionValueName,
        resume: EmissionBlockName,
    },
    Poll {
        cell: EmissionValueName,
        resume: EmissionBlockName,
    },
}

impl EmissionCellTarget {
    pub fn resume(&self) -> &EmissionBlockName {
        match self {
            EmissionCellTarget::Reserve { resume }
            | EmissionCellTarget::Fill { resume, .. }
            | EmissionCellTarget::Poll { resume, .. } => resume,
        }
    }
}

/// A frame-budget operation, performed inline on the module's budget global and delivering its results to `resume`: [`curios_cps::FrameOp::Enter`] answers whether a native call fits, [`curios_cps::FrameOp::Leave`] answers nothing.
#[derive(Debug, Clone)]
pub struct EmissionFrameTarget {
    pub op: curios_cps::FrameOp,
    pub resume: EmissionBlockName,
}

/// A box operation, performed inline and delivering its results to `resume`.
#[derive(Debug, Clone)]
pub struct EmissionBoxTarget {
    pub op: curios_cps::BoxOp,
    pub args: Vec<EmissionValueName>,
    pub resume: EmissionBlockName,
}

/// The sole control transfer out of a region — a region never falls through. `Jump` and `Match` stay within the body; `Call` transfers to user code; `Host` and `Cell` are the effectful intrinsics; `Panic` reports a failure of its class and stops; `Unreachable` refuses as the compiler's fault, marking a path that cannot be taken (an absurd match).
#[derive(Debug, Clone)]
pub enum EmissionTail {
    Jump(EmissionJumpTarget),
    Match(EmissionMatchTarget),
    Call(EmissionCallTarget),
    Host(EmissionHostTarget),
    Cell(EmissionCellTarget),
    Box(EmissionBoxTarget),
    Frame(EmissionFrameTarget),
    Panic(curios_cps::Panic),
    Unreachable,
}

impl EmissionTail {
    /// The blocks this tail transfers to directly, in source order — not reaching into any nested region.
    pub fn targets(&self) -> Vec<&EmissionBlockName> {
        match self {
            EmissionTail::Jump(target) => vec![&target.target],
            EmissionTail::Match(target) => target
                .cases
                .values()
                .map(|jump| &jump.target)
                .chain(target.default.as_ref().map(|jump| &jump.target))
                .collect(),
            EmissionTail::Call(
                EmissionCallTarget::Direct { resume, .. }
                | EmissionCallTarget::Indirect { resume, .. }
                | EmissionCallTarget::Heap { resume, .. },
            ) => vec![resume],
            EmissionTail::Host(EmissionHostTarget::Foreign { resume, .. }) => vec![resume],
            EmissionTail::Host(EmissionHostTarget::Halt { .. }) => vec![],
            EmissionTail::Cell(cell) => vec![cell.resume()],
            EmissionTail::Box(target) => vec![&target.resume],
            EmissionTail::Frame(frame) => vec![&frame.resume],
            EmissionTail::Panic(_) | EmissionTail::Unreachable => vec![],
        }
    }
}

/// One straight-line body fragment and the sub-structure hanging off it: bindings evaluated in order, the labeled join blocks its jumps enter, and the single [`EmissionTail`] transfer that ends it. All control flow in a body lives in its region tree — an [`EmissionValue`] binding never branches.
#[derive(Debug, Clone)]
pub struct EmissionBody {
    values: Vec<(EmissionValueName, EmissionValue)>,
    blocks: Vec<(EmissionBlockName, EmissionBlock)>,
    tail: EmissionTail,
    /// The blocks this region's tail and every region nested in it branch to, other than its own: what the region it sits in reads its sibling edges off ([`EmissionBody::escapes`]).
    escapes: HashSet<EmissionBlockName>,
}

impl EmissionBody {
    /// A region of `values`, `blocks` and `tail`, its escaping branches read off its tail and its blocks' own records.
    ///
    /// **A region is read once, where it is built.** Its blocks are built before it, so what they branch to is in hand, and a region nested n deep is not walked again by each of the n regions it sits in to find its edges — the square of a nesting.
    pub fn new(
        values: Vec<(EmissionValueName, EmissionValue)>,
        blocks: Vec<(EmissionBlockName, EmissionBlock)>,
        tail: EmissionTail,
    ) -> Self {
        let mut escapes = tail.targets().into_iter().cloned().collect::<HashSet<_>>();
        for (_, block) in &blocks {
            escapes.extend(block.region.escapes.iter().cloned());
        }
        for (name, _) in &blocks {
            escapes.remove(name);
        }

        Self {
            values,
            blocks,
            tail,
            escapes,
        }
    }

    /// The blocks this region branches to, at any depth, other than its own.
    pub fn escapes(&self) -> &HashSet<EmissionBlockName> {
        &self.escapes
    }

    /// The region's bindings, in the order they are evaluated.
    pub fn values(&self) -> &[(EmissionValueName, EmissionValue)] {
        &self.values
    }

    /// The labeled join blocks the region's jumps enter.
    pub fn blocks(&self) -> &[(EmissionBlockName, EmissionBlock)] {
        &self.blocks
    }

    /// The transfer that ends the region.
    pub fn tail(&self) -> &EmissionTail {
        &self.tail
    }

    /// Read each value `renames` names under the name it maps to, here and in every region nested in this one, dropping the bindings it renames away. A value is renamed and never a block, so what the region escapes to stands; and a block's parameters are its own, bound where an edge enters it, so none is a binding `renames` names.
    pub fn rename_values(&mut self, renames: &HashMap<EmissionValueName, EmissionValueName>) {
        self.values.retain(|(name, _)| !renames.contains_key(name));
        for (_, value) in &mut self.values {
            value.rename(renames);
        }
        self.tail.rename(renames);
        for (_, block) in &mut self.blocks {
            block.region.rename_values(renames);
        }
    }

    /// Each value a closure construction binds in this region and every region nested in it, with the closure it builds.
    fn collect_closure_constructions<'a>(
        &'a self,
        out: &mut HashMap<&'a EmissionValueName, &'a EmissionClosureName>,
    ) {
        for (name, value) in &self.values {
            if let EmissionValue::Pure(EmissionData::Closure(closure, _)) = value {
                out.insert(name, closure);
            }
        }
        for (_, block) in &self.blocks {
            block.region.collect_closure_constructions(out);
        }
    }

    fn collect_number_literals<'a>(
        &'a self,
        out: &mut HashMap<&'a EmissionValueName, &'a EmissionData>,
    ) {
        for (name, value) in &self.values {
            if let EmissionValue::Pure(literal @ (EmissionData::Nat(_) | EmissionData::Int(_))) =
                value
            {
                out.insert(name, literal);
            }
        }
        for (_, block) in &self.blocks {
            block.region.collect_number_literals(out);
        }
    }

    /// Collect the arity of every *indirect* call site in this region (and its nested blocks). A closure of that arity is invoked here even when the optimizer has specialized its definition away (a higher-order function's argument inlined, dropping the only closure of that arity while a `call_indirect` in its body survives), so a closure type for the arity is needed even though no closure of it is defined.
    ///
    /// A heap call of a closure of `n` arguments reads its closure at arity `n`, dispatches at `n + 1` through the heap table, and, where the closure has no twin, hands the answer on at one.
    ///
    /// A list map calls its mapper on one element from a helper, so a region that binds one counts arity one, whatever closures the module holds.
    fn collect_indirect_arities(&self, out: &mut BTreeSet<usize>) {
        if self
            .values
            .iter()
            .any(|(_, value)| matches!(value, EmissionValue::Eval(EmissionCode::ListMap(..))))
        {
            out.insert(1);
        }
        match &self.tail {
            EmissionTail::Call(EmissionCallTarget::Indirect { params, .. }) => {
                out.insert(params.len());
            }
            EmissionTail::Call(EmissionCallTarget::Heap { params, .. }) => {
                out.extend([params.len() - 1, params.len(), 1]);
            }
            _ => {}
        }

        for (_, block) in &self.blocks {
            block.region.collect_indirect_arities(out);
        }
    }

    /// Collect the arity of the closure every heap call site in this region and its nested blocks calls: the arities a heap table is needed for.
    fn collect_heap_arities(&self, out: &mut BTreeSet<usize>) {
        if let EmissionTail::Call(EmissionCallTarget::Heap { params, .. }) = &self.tail {
            out.insert(params.len() - 1);
        }

        for (_, block) in &self.blocks {
            block.region.collect_heap_arities(out);
        }
    }
}

/// A function or closure argument in the private emission model.
#[derive(Debug, Clone)]
pub struct EmissionBinder {
    pub name: EmissionValueName,
}

impl From<EmissionValueName> for EmissionBinder {
    fn from(name: EmissionValueName) -> Self {
        Self { name }
    }
}

/// A closure definition: `fields` is the captured environment — filled where a `EmissionData::Closure` names this definition, read inside the body like extra bindings — and `params` the call arguments. `resume` is the return sentinel, exactly as on [`EmissionFunction`]. Codegen gives each definition its own environment struct type but files its function under the shared closure type for its arity, which is what lets a [`EmissionCallTarget::Indirect`] call any closure of matching arity.
#[derive(Debug, Clone)]
pub struct EmissionClosure {
    pub fields: Vec<EmissionBinder>,
    pub params: Vec<EmissionBinder>,
    pub resume: EmissionBlockName,
    pub region: EmissionBody,
}

/// A top-level function: parameters, body, and its `resume` sentinel — the block name that means "return": a jump to `resume` *is* the function's return, so a call whose resume block is the enclosing sentinel is a tail call by construction (codegen emits `return_call`), no separate tail-position analysis needed.
#[derive(Debug, Clone)]
pub struct EmissionFunction {
    pub params: Vec<EmissionBinder>,
    /// What this function hands back, one carrier a value — a register's, or `None` for a reference: one value unless a return protocol delivers a constructor as its fields, each held as the representation decided for its result slot — which is why the wasm type is keyed on the carriers rather than on the parameter count alone.
    pub results: Vec<Option<curios_cps::Repr>>,
    pub resume: EmissionBlockName,
    pub region: EmissionBody,
}

/// One whole program in the emission model: module-level consts (hoisted literals), the closure and function definitions, and the blessed entrypoint. Bodies reference consts and each other by name, and definition order is preserved end-to-end: it is the wasm emission order. The collections are private to this module: structurization grows a module through the `add_*` methods, and the hoister rewrites its bodies in place through [`EmissionModule::regions_mut`].
#[derive(Debug, Default, Clone)]
pub struct EmissionModule {
    consts: Vec<(EmissionValueName, EmissionData)>,
    clsrs: Vec<(EmissionClosureName, EmissionClosure)>,
    /// The heap entry of each closure whose function has a twin, under the closure's own name: a body reading the closure's environment as the closure does, taking its arguments and then the continuation its answer goes to, and entering the twin.
    heap_clsrs: Vec<(EmissionClosureName, EmissionClosure)>,
    funcs: Vec<(EmissionFunctionName, EmissionFunction)>,
    entry: Option<EmissionFunctionName>,
    /// The nominal rows this module constructs and reads, each with its debug name and slot carriers. See [`EmissionData::Row`].
    rows: Vec<(curios_cps::RowId, curios_cps::Row)>,
    /// The names of the computed members a cycle's refusal states, each at its identity's place.
    members: Vec<String>,
    /// The suspension row only when the residual entry may return it: what selects turn exports and their dispatch requirements.
    entry_suspension: Option<curios_cps::RowId>,
    /// The slots of each row some rebuild writes.
    rebuilt: BTreeMap<curios_cps::RowId, BTreeSet<usize>>,
    /// The values structurization minted that a register holds, at their carriers: the block it adds for a call or an operation to resume into takes the results as parameters of its own, each held as the callee hands that result back.
    minted_registers: Vec<(EmissionValueName, curios_cps::Repr)>,
}

impl EmissionModule {
    /// An empty module: no definitions, no entrypoint.
    pub fn new() -> Self {
        Self::default()
    }

    pub fn rows(&self) -> &[(curios_cps::RowId, curios_cps::Row)] {
        &self.rows
    }

    pub fn set_rows(&mut self, rows: Vec<(curios_cps::RowId, curios_cps::Row)>) {
        self.rows = rows;
    }

    pub fn members(&self) -> &[String] {
        &self.members
    }

    pub fn set_members(&mut self, members: Vec<String>) {
        self.members = members;
    }

    pub fn entry_suspension(&self) -> Option<curios_cps::RowId> {
        self.entry_suspension
    }

    pub fn set_entry_suspension(&mut self, entry_suspension: Option<curios_cps::RowId>) {
        self.entry_suspension = entry_suspension;
    }

    pub fn rebuilt(&self) -> &BTreeMap<curios_cps::RowId, BTreeSet<usize>> {
        &self.rebuilt
    }

    pub fn set_rebuilt(&mut self, rebuilt: BTreeMap<curios_cps::RowId, BTreeSet<usize>>) {
        self.rebuilt = rebuilt;
    }

    pub fn consts(&self) -> &[(EmissionValueName, EmissionData)] {
        &self.consts
    }

    /// The values structurization minted that a register holds, at their carriers.
    pub fn minted_registers(
        &self,
    ) -> impl Iterator<Item = (EmissionValueName, curios_cps::Repr)> + '_ {
        self.minted_registers.iter().cloned()
    }

    /// Record that `name`, a value structurization minted, is held in a register at `carrier`.
    pub fn add_minted_register(&mut self, name: EmissionValueName, carrier: curios_cps::Repr) {
        self.minted_registers.push((name, carrier));
    }

    pub fn set_consts(&mut self, consts: Vec<(EmissionValueName, EmissionData)>) {
        self.consts = consts;
    }

    /// The closure definitions, in insertion order.
    pub fn clsrs(&self) -> &[(EmissionClosureName, EmissionClosure)] {
        &self.clsrs
    }

    /// Every value a `Nat` or an `Int` literal binds, in a body or hoisted to a const, with the literal: what an operation reads a literal operand's value through where a literal answers it with other instructions.
    pub fn number_literals(&self) -> HashMap<&EmissionValueName, &EmissionData> {
        let mut literals = HashMap::new();
        for (_, func) in &self.funcs {
            func.region.collect_number_literals(&mut literals);
        }
        for (_, clsr) in &self.clsrs {
            clsr.region.collect_number_literals(&mut literals);
        }
        for (name, data) in &self.consts {
            if let EmissionData::Nat(_) | EmissionData::Int(_) = data {
                literals.insert(name, data);
            }
        }
        literals
    }

    /// Every value a closure construction binds, in a body or hoisted to a const, with the closure it builds.
    pub fn closure_constructions(&self) -> HashMap<&EmissionValueName, &EmissionClosureName> {
        let mut constructions = HashMap::new();
        for (_, func) in &self.funcs {
            func.region
                .collect_closure_constructions(&mut constructions);
        }
        for (_, clsr) in &self.clsrs {
            clsr.region
                .collect_closure_constructions(&mut constructions);
        }
        for (name, data) in &self.consts {
            if let EmissionData::Closure(closure, _) = data {
                constructions.insert(name, closure);
            }
        }
        constructions
    }

    /// Append a closure definition under its name; `EmissionData::Closure` values cite that name to instantiate it.
    pub fn add_clsr(&mut self, clsr_name: EmissionClosureName, clsr: EmissionClosure) {
        self.clsrs.push((clsr_name, clsr));
    }

    /// The heap entries of the closures whose functions have twins, each under its closure's name, in insertion order.
    pub fn heap_clsrs(&self) -> &[(EmissionClosureName, EmissionClosure)] {
        &self.heap_clsrs
    }

    /// Append the heap entry of the closure `clsr_name`, a closure already added.
    pub fn add_heap_clsr(&mut self, clsr_name: EmissionClosureName, clsr: EmissionClosure) {
        self.heap_clsrs.push((clsr_name, clsr));
    }

    /// The arities of the closures some heap call calls, each the arity of a heap table.
    pub fn heap_arities(&self) -> BTreeSet<usize> {
        let mut arities = BTreeSet::new();
        for (_, clsr) in &self.clsrs {
            clsr.region.collect_heap_arities(&mut arities);
        }
        for (_, func) in &self.funcs {
            func.region.collect_heap_arities(&mut arities);
        }
        arities
    }

    /// The function definitions, in insertion order — the order they emit in.
    pub fn funcs(&self) -> &[(EmissionFunctionName, EmissionFunction)] {
        &self.funcs
    }

    /// Append a function definition under its name; the position it lands in is the position it keeps.
    pub fn add_func(&mut self, func_name: EmissionFunctionName, func: EmissionFunction) {
        self.funcs.push((func_name, func));
    }

    /// Every definition's body, the closures', their heap entries' and the functions', each in insertion order — what a pass rewriting bodies in place walks.
    pub fn regions_mut(&mut self) -> impl Iterator<Item = &mut EmissionBody> {
        self.clsrs
            .iter_mut()
            .chain(self.heap_clsrs.iter_mut())
            .map(|(_, clsr)| &mut clsr.region)
            .chain(self.funcs.iter_mut().map(|(_, func)| &mut func.region))
    }

    /// Every closure arity the module needs closure types for: the arities of the surviving closure definitions, unioned with the arities of indirect call sites (whose target definition may have been inlined away). Sizing closure types from definitions alone misses the latter, leaving a surviving `call_indirect` with no declared type for its arity.
    pub fn clsr_arities(&self) -> BTreeSet<usize> {
        let mut arities = BTreeSet::new();

        // A row slot declared at a closure arity names that arity's environment type, so the roster has to reach it whether or not the module ever builds a closure of that arity.
        for (_, row) in &self.rows {
            for slot in &row.slots {
                if let curios_cps::Slot::Closure(arity) = slot {
                    arities.insert(*arity);
                }
            }
        }

        // A program that can suspend is advanced by forcing a description the host hands back, which dispatches at no arguments whatever the module's own calls do.
        if self.entry_suspension.is_some() {
            arities.insert(0);
        }

        for (_, clsr) in &self.clsrs {
            arities.insert(clsr.params.len());
            clsr.region.collect_indirect_arities(&mut arities);
        }

        for (_, func) in &self.funcs {
            func.region.collect_indirect_arities(&mut arities);
        }

        arities
    }

    /// The entrypoint function — the program's sole root, which the host enters, through the turns where the program can suspend. Recorded here so passes consult the module instead of re-deriving a blessed name.
    pub fn entry(&self) -> Option<&EmissionFunctionName> {
        self.entry.as_ref()
    }

    /// Bless `func_name` as the entrypoint. Set once by `structurize` (always `main`); the module does not check the function exists — the structurizer adds it separately.
    pub fn set_entry(&mut self, func_name: EmissionFunctionName) {
        self.entry = Some(func_name);
    }
}

fn rename_name(
    name: &mut EmissionValueName,
    renames: &HashMap<EmissionValueName, EmissionValueName>,
) {
    if let Some(interned) = renames.get(name) {
        *name = interned.clone();
    }
}

fn rename_names(
    names: &mut [EmissionValueName],
    renames: &HashMap<EmissionValueName, EmissionValueName>,
) {
    for name in names {
        rename_name(name, renames);
    }
}

fn rename_jump_args(
    args: &mut [EmissionArg],
    renames: &HashMap<EmissionValueName, EmissionValueName>,
) {
    for arg in args {
        // A filler names nothing, so there is nothing to intern it against.
        if let EmissionArg::Value(name) = arg {
            rename_name(name, renames);
        }
    }
}

impl EmissionValue {
    /// Read each value `renames` names under the name it maps to.
    fn rename(&mut self, renames: &HashMap<EmissionValueName, EmissionValueName>) {
        match self {
            EmissionValue::Pure(data) => match data {
                EmissionData::Nat(_)
                | EmissionData::Int(_)
                | EmissionData::Flt(_)
                | EmissionData::Bytes(_) => {}
                EmissionData::List(elems) => rename_names(elems, renames),
                EmissionData::Tuple(slots) | EmissionData::Row(_, slots) => {
                    rename_jump_args(slots, renames)
                }
                EmissionData::Closure(_, fields) => rename_names(fields, renames),
            },
            EmissionValue::Eval(code) => match code {
                EmissionCode::Intrinsic(_, args) => rename_names(args, renames),
                EmissionCode::ListMap(list, mapper) => {
                    rename_name(list, renames);
                    rename_name(mapper, renames);
                }
                EmissionCode::Rebuild { of, values, .. } => {
                    rename_name(of, renames);
                    rename_jump_args(values, renames);
                }
            },
        }
    }
}

impl EmissionTail {
    /// Read each value `renames` names under the name it maps to; the blocks it branches to stand.
    fn rename(&mut self, renames: &HashMap<EmissionValueName, EmissionValueName>) {
        match self {
            EmissionTail::Jump(target) => rename_jump_args(&mut target.params, renames),
            EmissionTail::Match(target) => {
                rename_name(&mut target.operand, renames);
                for target in target.cases.values_mut().chain(target.default.iter_mut()) {
                    rename_jump_args(&mut target.params, renames);
                }
            }
            EmissionTail::Call(EmissionCallTarget::Direct { params, .. }) => {
                rename_jump_args(params, renames)
            }
            EmissionTail::Call(
                EmissionCallTarget::Indirect { target, params, .. }
                | EmissionCallTarget::Heap { target, params, .. },
            ) => {
                rename_name(target, renames);
                rename_jump_args(params, renames);
            }
            EmissionTail::Host(
                EmissionHostTarget::Foreign { operands, .. }
                | EmissionHostTarget::Halt { operands, .. },
            ) => rename_names(operands, renames),
            EmissionTail::Box(target) => {
                for arg in &mut target.args {
                    rename_name(arg, renames);
                }
            }
            EmissionTail::Cell(EmissionCellTarget::Reserve { .. }) => {}
            EmissionTail::Cell(EmissionCellTarget::Fill { cell, value, .. }) => {
                rename_name(cell, renames);
                rename_name(value, renames);
            }
            EmissionTail::Cell(EmissionCellTarget::Poll { cell, .. }) => rename_name(cell, renames),
            EmissionTail::Frame(_) | EmissionTail::Panic(_) | EmissionTail::Unreachable => {}
        }
    }
}
