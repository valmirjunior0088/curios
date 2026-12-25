//! Private closed control-flow graph produced after Curios/CPS is optimized.
//!
//! Functions have explicit blocks and block parameters. The CPS return continuation never becomes a block: a jump to the current function's bodyless sentinel is translated directly to [`MachineTerminator::Return`], and a switch's edge to it lands in a block of its own that returns what the edge hands it.

use {
    curios_abi::ForeignFunction,
    curios_common::{Entropy, id},
    std::{
        collections::{BTreeMap, BTreeSet, VecDeque},
        fmt,
        sync::Arc,
    },
};

mod structurize;
pub use structurize::*;

// Sigils follow the naming scheme shared with `curios-anf` and `curios-wasm` — see `documentation/design/tooling/a-printer-states-each-fact-once-where-it-is-bound.md`.
id!(MachineBlockId, "~b", mint);
id!(MachineValueId, "~v", mint);

#[derive(Debug, Clone)]
pub enum MachineOperand {
    Value(MachineValueId),
    Literal(curios_cps::Literal),
}

/// What a slot of a row or a tuple or a transfer's argument holds: an operand, or a filler.
#[derive(Debug, Clone)]
pub enum MachineArg {
    Operand(MachineOperand),
    /// [`curios_cps::Atom::Filler`] carried through unchanged: null, unless the destination is a register-held parameter or a typed slot, whose zero it is then.
    Filler,
}

#[derive(Debug, Clone)]
pub enum MachineConstruct {
    Literal(curios_cps::Literal),
    List(Vec<MachineOperand>),
    Tuple(Vec<MachineArg>),
    Row(curios_cps::RowId, Vec<MachineArg>),
}

#[derive(Debug, Clone)]
pub enum MachineInstruction {
    Construct {
        result: MachineValueId,
        value: MachineConstruct,
    },
    Intrinsic {
        result: MachineValueId,
        op: curios_cps::Intrinsic,
        args: Vec<MachineOperand>,
    },
    /// A row built in the memory of `of`: each listed slot written, the result `of` itself. Never a [`MachineInstruction::Construct`], so nothing interns it as a constant or moves it past the reads of `of` before it.
    Rebuild {
        result: MachineValueId,
        row: curios_cps::RowId,
        of: MachineOperand,
        slots: Vec<usize>,
        values: Vec<MachineArg>,
    },
    /// A closure over `function`: a wrapper that unpacks these captures and tail-calls its direct code.
    MakeClosure {
        result: MachineValueId,
        function: curios_cps::FunctionId,
        captures: Vec<MachineOperand>,
    },
}

#[derive(Debug, Clone)]
pub struct MachineEdge {
    target: MachineBlockId,
    args: Vec<MachineArg>,
}

#[derive(Debug, Clone)]
pub enum MachineTerminator {
    /// Hand every operand back to the caller. The vector is the return continuation's argument list, which the CPS verifier does not constrain to one — so a protocol delivering a constructor as its fields needs no widening here, only a producer that builds more than one.
    Return(Vec<MachineArg>),
    Jump(MachineEdge),
    Switch {
        scrutinee: MachineOperand,
        cases: BTreeMap<u32, MachineEdge>,
        default: Option<MachineEdge>,
    },
    DirectCall {
        function: curios_cps::FunctionId,
        args: Vec<MachineArg>,
        resume: MachineBlockId,
    },
    TailDirectCall {
        function: curios_cps::FunctionId,
        args: Vec<MachineArg>,
    },
    IndirectCall {
        closure: MachineValueId,
        args: Vec<MachineArg>,
        resume: MachineBlockId,
    },
    TailIndirectCall {
        closure: MachineValueId,
        args: Vec<MachineArg>,
    },
    Foreign {
        function: Arc<ForeignFunction>,
        args: Vec<MachineOperand>,
        resume: MachineBlockId,
    },
    ForeignReturn {
        function: Arc<ForeignFunction>,
        args: Vec<MachineOperand>,
    },
    Cell {
        op: curios_cps::CellOp,
        args: Vec<MachineOperand>,
        resume: MachineBlockId,
    },
    CellReturn {
        op: curios_cps::CellOp,
        args: Vec<MachineOperand>,
    },
    Box {
        op: curios_cps::BoxOp,
        args: Vec<MachineOperand>,
        resume: MachineBlockId,
    },
    BoxReturn {
        op: curios_cps::BoxOp,
        args: Vec<MachineOperand>,
    },
    /// [`curios_cps::IntrinsicCall::ListMap`]: `mapper` run on each element of `list`.
    ListMap {
        list: MachineOperand,
        mapper: MachineOperand,
        resume: MachineBlockId,
    },
    ListMapReturn {
        list: MachineOperand,
        mapper: MachineOperand,
    },
    /// An operation on the frame budget, which takes no operand.
    Frame {
        op: curios_cps::FrameOp,
        resume: MachineBlockId,
    },
    FrameReturn {
        op: curios_cps::FrameOp,
    },
    /// [`curios_cps::IntrinsicCall::HeapApply`]: the call of `closure`'s heap entry, `args` its arguments and then the continuation.
    HeapApply {
        closure: MachineValueId,
        args: Vec<MachineArg>,
        resume: MachineBlockId,
    },
    HeapApplyReturn {
        closure: MachineValueId,
        args: Vec<MachineArg>,
    },
    /// A call to a host row that diverges; see [`curios_cps::Node::Halt`].
    Halt {
        function: Arc<ForeignFunction>,
        args: Vec<MachineOperand>,
    },
    /// A deliberate failure of the given class; see [`curios_cps::Node::Panic`].
    Panic(curios_cps::Panic),
    Unreachable,
}

#[derive(Debug, Clone)]
pub struct MachineBlock {
    params: Vec<MachineValueId>,
    instructions: Vec<MachineInstruction>,
    terminator: MachineTerminator,
}

#[derive(Debug, Clone)]
pub struct MachineFunction {
    free_values: Vec<MachineValueId>,
    params: Vec<MachineValueId>,
    /// What every `Return` in this function carries, one carrier a value — a register's, or `None` for a reference — read off the representation decided over the CPS module rather than recounted here: a caller has to know it to size the block that resumes the call and to receive each value as it is held, and a block cannot be sized from a terminator it has not reached yet.
    results: Vec<Option<curios_cps::Repr>>,
    entry: MachineBlockId,
    blocks: BTreeMap<MachineBlockId, MachineBlock>,
    block_scopes: BTreeMap<MachineBlockId, Vec<MachineBlockId>>,
}

#[derive(Debug, Clone)]
pub struct MachineWrapper {
    function: curios_cps::FunctionId,
    captures: Vec<MachineValueId>,
    arity: usize,
    /// The function's twin, which the closure's heap entry enters with the captures it needs, each one the closure holds, its arguments and the continuation.
    twin: Option<curios_cps::FunctionId>,
}

#[derive(Debug, Clone)]
pub struct MachineModule {
    functions: BTreeMap<curios_cps::FunctionId, MachineFunction>,
    wrappers: BTreeMap<curios_cps::FunctionId, MachineWrapper>,
    entry: curios_cps::FunctionId,
    /// Each function's source hint, carried from the CPS module so emission names can spell a function's origin (`func/{index}$hint`). A hint never affects identity — the `curios_cps::FunctionId` index does — so a missing entry only omits the hint.
    function_hints: BTreeMap<curios_cps::FunctionId, String>,
    /// Every nominal row the CPS module declared, with its debug name and slot carriers — carried whole rather than collected from constructions, so a row whose constructions were all optimized away still declares a type for the projections that may outlive them.
    rows: Vec<(curios_cps::RowId, curios_cps::Row)>,
    /// The names of the computed members a cycle's refusal states, as the CPS module holds them.
    members: Vec<String>,
    /// The suspension row only when CPS's residual return flow admits it at the entry; the complete row roster is independent.
    entry_suspension: Option<curios_cps::RowId>,
}

impl MachineModule {
    /// The source hint of a function, if it carries one.
    pub fn function_hint(&self, id: curios_cps::FunctionId) -> Option<&str> {
        self.function_hints.get(&id).map(String::as_str)
    }

    pub fn rows(&self) -> &[(curios_cps::RowId, curios_cps::Row)] {
        &self.rows
    }

    pub fn members(&self) -> &[String] {
        &self.members
    }

    pub fn entry_suspension(&self) -> Option<curios_cps::RowId> {
        self.entry_suspension
    }
}

#[derive(Debug)]
pub struct MachineVerifyError(String);

impl fmt::Display for MachineVerifyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

/// Lower `source` to the closed machine CFG, each function handing back its results at the storage `results` decided for them, its entry exporting the turns `turns` says it can return ([`into_wasm`](crate::into_wasm())).
pub fn lower(
    source: &curios_cps::Module,
    results: &BTreeMap<curios_cps::FunctionId, Vec<curios_cps::Storage>>,
    turns: Option<curios_cps::RowId>,
) -> MachineModule {
    // Its rebuilds were held to the value flow before the frame bound, whose twins keep them.
    source
        .verify_but_rebuilds()
        .expect("invalid high CPS at machine boundary");
    let defined = source
        .functions()
        .iter()
        .enumerate()
        .filter_map(|(index, function)| {
            function.as_ref()?;
            Some(curios_cps::FunctionId::from_index(index))
        })
        .collect::<Vec<_>>();
    let owned_values = defined
        .iter()
        .map(|function| (*function, owned_runtime_values(source, *function)))
        .collect::<BTreeMap<_, _>>();
    let dependencies = defined
        .iter()
        .map(|function| (*function, referenced_functions(source, *function)))
        .collect::<BTreeMap<_, _>>();
    let constants = constant_definitions(source);
    // A constant a function reads is bound again at its entry where every closure its data holds takes nothing in: that closure is then constant data too, built once in a global, where one capturing a runtime value would be built at every entry. Leaving a constant out grows what the functions reading its closure need, so the set is narrowed until it holds.
    let mut rebound = constants.keys().copied().collect::<BTreeSet<_>>();
    let free_values = loop {
        let free_values = required_values(source, &owned_values, &dependencies, &rebound);
        let closed = rebound
            .iter()
            .copied()
            .filter(|value| {
                constants[value].atoms().into_iter().all(|atom| match atom {
                    curios_cps::Atom::Fun(function) => free_values[function].is_empty(),
                    curios_cps::Atom::Value(named) => rebound.contains(named),
                    curios_cps::Atom::Literal(_) | curios_cps::Atom::Filler => true,
                })
            })
            .collect::<BTreeSet<_>>();
        if closed.len() == rebound.len() {
            break free_values;
        }
        rebound = closed;
    };
    let constants = constants
        .into_iter()
        .filter(|(value, _)| rebound.contains(value))
        .collect::<BTreeMap<_, _>>();
    let escaping = source.escaping_functions();
    let wrappers = escaping
        .iter()
        .map(|function| {
            let definition = &source[*function];
            (
                *function,
                MachineWrapper {
                    function: *function,
                    captures: free_values[function].clone(),
                    arity: definition.params.len(),
                    twin: source.twin(*function),
                },
            )
        })
        .collect();

    // One counter for the whole module: a value the lowering mints is named past every CPS value and every other minted one, so an emission name identifies one value module-wide.
    let value_entropy = Entropy::new();
    value_entropy.seed(source.values().len() as u64);
    let mut functions = BTreeMap::new();
    for (index, function) in source.functions().iter().enumerate() {
        let Some(function) = function else { continue };
        let id = curios_cps::FunctionId::from_index(index);
        let results = results
            .get(&id)
            .unwrap_or_else(|| panic!("{id} is live and its results have no storage"))
            .iter()
            .map(|slot| slot.raw_carrier())
            .collect();
        let lowered = MachineFunctionLowerer::new(
            source,
            id,
            function,
            &free_values,
            &constants,
            results,
            &value_entropy,
        )
        .lower();
        functions.insert(id, lowered);
    }
    let function_hints = source
        .functions()
        .iter()
        .enumerate()
        .filter_map(|(index, function)| {
            let name = function.as_ref()?.debug_name.clone()?;
            Some((curios_cps::FunctionId::from_index(index), name))
        })
        .collect();
    let rows = source.rows().map(|(id, row)| (id, row.clone())).collect();
    let module = MachineModule {
        functions,
        wrappers,
        entry: source.entry().expect("a verified module names its entry"),
        function_hints,
        rows,
        members: source.members().to_vec(),
        entry_suspension: turns,
    };
    module.verify().expect("invalid closed machine CFG");
    module
}

/// Each value [`curios_cps::Module::constant_data`] states, by the `LetValue` that binds it.
fn constant_definitions(
    source: &curios_cps::Module,
) -> BTreeMap<curios_cps::ValueId, &curios_cps::ValueExpr> {
    let constant = source.constant_data();
    source
        .live_nodes()
        .filter_map(|(_, node)| match node {
            curios_cps::Node::LetValue { result, value, .. } if constant.contains(result) => {
                Some((*result, value))
            }
            _ => None,
        })
        .collect()
}

/// What each function is handed beside its parameters: what it reads and what each function it reaches needs, less what it binds itself and the constants of `rebound`, which it binds again ([`MachineFunctionLowerer::bind_constants_again`]).
fn required_values(
    source: &curios_cps::Module,
    owned_values: &BTreeMap<curios_cps::FunctionId, BTreeSet<MachineValueId>>,
    dependencies: &BTreeMap<curios_cps::FunctionId, BTreeSet<curios_cps::FunctionId>>,
    rebound: &BTreeSet<curios_cps::ValueId>,
) -> BTreeMap<curios_cps::FunctionId, Vec<MachineValueId>> {
    let rebound = rebound
        .iter()
        .map(|value| value_id(*value))
        .collect::<BTreeSet<_>>();
    let mut free_values = owned_values
        .keys()
        .map(|function| {
            let mut free = free_runtime_values(source, *function);
            free.retain(|value| !rebound.contains(value));
            (*function, free)
        })
        .collect::<BTreeMap<_, _>>();
    // A function needs what it reads and what each function it reaches needs, less what it binds itself, to a least fixpoint taken a function at a time: one is asked again only where what a function it reaches needs has grown. Asked whole until a round changes nothing, a nesting of n functions, each reaching the one inside it, would take n rounds over every function.
    let mut dependents = BTreeMap::<curios_cps::FunctionId, Vec<curios_cps::FunctionId>>::new();
    for (function, reached) in dependencies {
        for dependency in reached {
            dependents.entry(*dependency).or_default().push(*function);
        }
    }
    let mut pending = free_values.keys().copied().collect::<VecDeque<_>>();
    let mut queued = pending.iter().copied().collect::<BTreeSet<_>>();
    while let Some(function) = pending.pop_front() {
        queued.remove(&function);
        let mut required = free_values[&function]
            .iter()
            .copied()
            .collect::<BTreeSet<_>>();
        for dependency in &dependencies[&function] {
            required.extend(free_values[dependency].iter().copied());
        }
        required.retain(|value| !owned_values[&function].contains(value));
        let required = required.into_iter().collect::<Vec<_>>();
        if required == free_values[&function] {
            continue;
        }
        free_values.insert(function, required);
        for dependent in dependents.get(&function).into_iter().flatten() {
            if queued.insert(*dependent) {
                pending.push_back(*dependent);
            }
        }
    }
    free_values
}

fn free_runtime_values(
    source: &curios_cps::Module,
    function: curios_cps::FunctionId,
) -> Vec<MachineValueId> {
    let definition = &source[function];
    let mut bound = definition
        .params
        .iter()
        .map(|id| value_id(*id))
        .collect::<BTreeSet<_>>();
    let mut used = BTreeSet::new();
    let mut work = vec![definition.body];
    let mut visited = BTreeSet::new();
    while let Some(node_id) = work.pop() {
        if !visited.insert(node_id) {
            continue;
        }
        let node = &source[node_id];
        for atom in curios_cps::atoms(node) {
            if let curios_cps::Atom::Value(value) = atom {
                used.insert(value_id(*value));
            }
        }
        if let curios_cps::Node::ApplyFun {
            callee: curios_cps::Callee::Closure(value),
            ..
        } = node
        {
            used.insert(value_id(*value));
        }
        match node {
            curios_cps::Node::LetValue { result, next, .. }
            | curios_cps::Node::LetIntrinsic { result, next, .. } => {
                bound.insert(value_id(*result));
                work.push(*next);
            }
            curios_cps::Node::LetFun { body, .. } => work.push(*body),
            curios_cps::Node::LetCont {
                continuations,
                body,
            } => {
                work.push(*body);
                for continuation in continuations {
                    let continuation = &source[*continuation];
                    bound.extend(continuation.params.iter().map(|id| value_id(*id)));
                    work.push(continuation.body);
                }
            }
            _ => {}
        }
    }
    used.difference(&bound).copied().collect()
}

fn owned_runtime_values(
    source: &curios_cps::Module,
    function: curios_cps::FunctionId,
) -> BTreeSet<MachineValueId> {
    let definition = &source[function];
    let mut owned = definition
        .params
        .iter()
        .map(|id| value_id(*id))
        .collect::<BTreeSet<_>>();
    for node_id in function_nodes(source, function) {
        match &source[node_id] {
            curios_cps::Node::LetValue { result, .. }
            | curios_cps::Node::LetIntrinsic { result, .. } => {
                owned.insert(value_id(*result));
            }
            curios_cps::Node::LetCont { continuations, .. } => {
                for continuation in continuations {
                    owned.extend(source[*continuation].params.iter().map(|id| value_id(*id)));
                }
            }
            _ => {}
        }
    }
    owned
}

fn referenced_functions(
    source: &curios_cps::Module,
    function: curios_cps::FunctionId,
) -> BTreeSet<curios_cps::FunctionId> {
    let mut dependencies = BTreeSet::new();
    for node_id in function_nodes(source, function) {
        let node = &source[node_id];
        if let curios_cps::Node::ApplyFun {
            callee: curios_cps::Callee::Known(function),
            ..
        } = node
        {
            dependencies.insert(*function);
        }
        for atom in curios_cps::atoms(node) {
            if let curios_cps::Atom::Fun(function) = atom {
                dependencies.insert(*function);
            }
        }
    }
    dependencies
}

fn function_nodes(
    source: &curios_cps::Module,
    function: curios_cps::FunctionId,
) -> Vec<curios_cps::NodeId> {
    let mut nodes = Vec::new();
    let mut work = vec![source[function].body];
    let mut visited = BTreeSet::new();
    while let Some(node_id) = work.pop() {
        if !visited.insert(node_id) {
            continue;
        }
        nodes.push(node_id);
        match &source[node_id] {
            curios_cps::Node::LetValue { next, .. }
            | curios_cps::Node::LetIntrinsic { next, .. } => work.push(*next),
            curios_cps::Node::LetFun { body, .. } => work.push(*body),
            curios_cps::Node::LetCont {
                continuations,
                body,
            } => {
                work.push(*body);
                for continuation in continuations {
                    work.push(source[*continuation].body);
                }
            }
            _ => {}
        }
    }
    nodes
}

/// What lowering one node gives its block: a binding goes on to the node after it, and a terminator ends the block.
enum Lowered {
    Next(curios_cps::NodeId),
    End(MachineTerminator),
}

pub struct MachineFunctionLowerer<'a> {
    source: &'a curios_cps::Module,
    id: curios_cps::FunctionId,
    function: &'a curios_cps::Function,
    free_values: &'a BTreeMap<curios_cps::FunctionId, Vec<MachineValueId>>,
    /// The constants a function binds again rather than being handed, each with the data it is bound to.
    constants: &'a BTreeMap<curios_cps::ValueId, &'a curios_cps::ValueExpr>,
    results: Vec<Option<curios_cps::Repr>>,
    blocks: BTreeMap<MachineBlockId, MachineBlock>,
    block_scopes: BTreeMap<MachineBlockId, Vec<MachineBlockId>>,
    continuation_blocks: BTreeMap<curios_cps::ContinuationId, MachineBlockId>,
    materialized_closures: BTreeMap<curios_cps::FunctionId, MachineValueId>,
    work: VecDeque<(MachineBlockId, curios_cps::NodeId, Vec<MachineValueId>)>,
    block_entropy: Entropy<MachineBlockId>,
    value_entropy: &'a Entropy<MachineValueId>,
}

impl<'a> MachineFunctionLowerer<'a> {
    fn new(
        source: &'a curios_cps::Module,
        id: curios_cps::FunctionId,
        function: &'a curios_cps::Function,
        free_values: &'a BTreeMap<curios_cps::FunctionId, Vec<MachineValueId>>,
        constants: &'a BTreeMap<curios_cps::ValueId, &'a curios_cps::ValueExpr>,
        results: Vec<Option<curios_cps::Repr>>,
        value_entropy: &'a Entropy<MachineValueId>,
    ) -> Self {
        let block_entropy = Entropy::new();
        block_entropy.seed(1);
        Self {
            source,
            id,
            function,
            free_values,
            constants,
            results,
            blocks: BTreeMap::new(),
            block_scopes: BTreeMap::new(),
            continuation_blocks: BTreeMap::new(),
            materialized_closures: BTreeMap::new(),
            work: VecDeque::new(),
            block_entropy,
            value_entropy,
        }
    }

    fn lower(mut self) -> MachineFunction {
        let entry = MachineBlockId(0);
        let mut again = self.bind_constants_again();
        self.work.push_back((entry, self.function.body, vec![]));
        while let Some((block, node, params)) = self.work.pop_front() {
            if self.blocks.contains_key(&block) {
                continue;
            }
            let mut block_body = self.lower_block(block, node, params);
            if block == entry {
                block_body.instructions.splice(0..0, again.drain(..));
            }
            self.blocks.insert(block, block_body);
        }
        MachineFunction {
            free_values: self.free_values[&self.id].clone(),
            params: self
                .function
                .params
                .iter()
                .map(|id| value_id(*id))
                .collect(),
            results: self.results,
            entry,
            blocks: self.blocks,
            block_scopes: self.block_scopes,
        }
    }

    fn lower_block(
        &mut self,
        block: MachineBlockId,
        mut node_id: curios_cps::NodeId,
        params: Vec<MachineValueId>,
    ) -> MachineBlock {
        // Closure materializations are reused only within the block that defines them: cross-block values flow through explicit block parameters, so a materialized closure is in scope only for the rest of its own block.
        self.materialized_closures.clear();
        let mut instructions = Vec::new();
        loop {
            match self.lower_node(block, node_id, &mut instructions) {
                Lowered::Next(next) => node_id = next,
                Lowered::End(terminator) => {
                    return MachineBlock {
                        params,
                        instructions,
                        terminator,
                    };
                }
            }
        }
    }

    fn queue_continuation(&mut self, continuation: curios_cps::ContinuationId) -> MachineBlockId {
        if let Some(block) = self.continuation_blocks.get(&continuation) {
            return *block;
        }
        let block = self.block_entropy.fresh();
        self.continuation_blocks.insert(continuation, block);
        let continuation = &self.source[continuation];
        self.work.push_back((
            block,
            continuation.body,
            continuation.params.iter().map(|id| value_id(*id)).collect(),
        ));
        block
    }

    fn lower_edge(
        &mut self,
        edge: &curios_cps::Edge,
        instructions: &mut Vec<MachineInstruction>,
    ) -> MachineEdge {
        MachineEdge {
            target: self.queue_continuation(edge.target),
            args: self.lower_args(&edge.args, instructions),
        }
    }

    /// A switch's edge: a block for a continuation, and for the function's return a block of its own, nested under the switch's `block`, that returns what the edge hands it, since the return has no body for a branch to land in.
    fn lower_branch(
        &mut self,
        block: MachineBlockId,
        edge: &curios_cps::Edge,
        instructions: &mut Vec<MachineInstruction>,
    ) -> MachineEdge {
        if edge.target != self.function.return_cont {
            return self.lower_edge(edge, instructions);
        }
        let returned = self.block_entropy.fresh();
        let operands = self.lower_args(&edge.args, instructions);
        self.blocks.insert(
            returned,
            MachineBlock {
                params: vec![],
                instructions: vec![],
                terminator: MachineTerminator::Return(operands),
            },
        );
        self.block_scopes.entry(block).or_default().push(returned);
        MachineEdge {
            target: returned,
            args: vec![],
        }
    }

    /// `node`'s part of `block`: a binding's instructions, going on to what follows it, or the terminator that ends the block.
    fn lower_node(
        &mut self,
        block: MachineBlockId,
        node: curios_cps::NodeId,
        instructions: &mut Vec<MachineInstruction>,
    ) -> Lowered {
        let terminator = match &self.source[node] {
            curios_cps::Node::LetValue {
                result,
                value,
                next,
            } => {
                let bound = self.bind_value(*result, value, instructions);
                instructions.push(bound);
                return Lowered::Next(*next);
            }
            curios_cps::Node::LetIntrinsic {
                result,
                op,
                args,
                next,
            } => {
                let args = self.lower_atoms(args, instructions);
                instructions.push(MachineInstruction::Intrinsic {
                    result: value_id(*result),
                    op: *op,
                    args,
                });
                return Lowered::Next(*next);
            }
            curios_cps::Node::LetFun { body, .. } => return Lowered::Next(*body),
            curios_cps::Node::LetCont {
                continuations,
                body,
            } => {
                let members = continuations
                    .iter()
                    .map(|continuation| self.queue_continuation(*continuation))
                    .collect::<Vec<_>>();
                let scope = self.block_entropy.fresh();
                self.work.push_back((scope, *body, vec![]));
                self.block_scopes.entry(block).or_default().push(scope);
                self.block_scopes.entry(scope).or_default().extend(members);
                MachineTerminator::Jump(MachineEdge {
                    target: scope,
                    args: vec![],
                })
            }
            curios_cps::Node::ApplyCont(edge) if edge.target == self.function.return_cont => {
                MachineTerminator::Return(self.lower_args(&edge.args, instructions))
            }
            curios_cps::Node::ApplyCont(edge) => {
                MachineTerminator::Jump(self.lower_edge(edge, instructions))
            }
            curios_cps::Node::Switch {
                scrutinee,
                cases,
                default,
            } => MachineTerminator::Switch {
                scrutinee: self.lower_atom(scrutinee, instructions),
                cases: cases
                    .iter()
                    .map(|(tag, edge)| (*tag, self.lower_branch(block, edge, instructions)))
                    .collect(),
                default: default
                    .as_ref()
                    .map(|edge| self.lower_branch(block, edge, instructions)),
            },
            curios_cps::Node::ApplyFun {
                callee,
                args,
                return_to,
            } => {
                let returns = *return_to == self.function.return_cont;
                match callee {
                    curios_cps::Callee::Known(function) => {
                        let mut lowered = self.free_values[function]
                            .iter()
                            .copied()
                            .map(|value| MachineArg::Operand(MachineOperand::Value(value)))
                            .collect::<Vec<_>>();
                        lowered.extend(self.lower_args(args, instructions));
                        if returns {
                            MachineTerminator::TailDirectCall {
                                function: *function,
                                args: lowered,
                            }
                        } else {
                            MachineTerminator::DirectCall {
                                function: *function,
                                args: lowered,
                                resume: self.queue_continuation(*return_to),
                            }
                        }
                    }
                    curios_cps::Callee::Closure(closure) => {
                        let args = self.lower_args(args, instructions);
                        if returns {
                            MachineTerminator::TailIndirectCall {
                                closure: value_id(*closure),
                                args,
                            }
                        } else {
                            MachineTerminator::IndirectCall {
                                closure: value_id(*closure),
                                args,
                                resume: self.queue_continuation(*return_to),
                            }
                        }
                    }
                }
            }
            curios_cps::Node::Foreign {
                function,
                args,
                return_to,
            } => {
                let args = self.lower_atoms(args, instructions);
                if *return_to == self.function.return_cont {
                    MachineTerminator::ForeignReturn {
                        function: function.clone(),
                        args,
                    }
                } else {
                    MachineTerminator::Foreign {
                        function: function.clone(),
                        args,
                        resume: self.queue_continuation(*return_to),
                    }
                }
            }
            curios_cps::Node::Cell {
                op,
                args,
                return_to,
            } => {
                let args = self.lower_atoms(args, instructions);
                if *return_to == self.function.return_cont {
                    MachineTerminator::CellReturn { op: *op, args }
                } else {
                    MachineTerminator::Cell {
                        op: *op,
                        args,
                        resume: self.queue_continuation(*return_to),
                    }
                }
            }
            curios_cps::Node::Box {
                op,
                args,
                return_to,
            } => {
                let args = self.lower_atoms(args, instructions);
                if *return_to == self.function.return_cont {
                    MachineTerminator::BoxReturn { op: *op, args }
                } else {
                    MachineTerminator::Box {
                        op: *op,
                        args,
                        resume: self.queue_continuation(*return_to),
                    }
                }
            }
            curios_cps::Node::Intrinsic {
                op: curios_cps::IntrinsicCall::ListMap,
                args,
                return_to,
            } => {
                let [list, mapper] = args.as_slice() else {
                    unreachable!("the verifier admits a list map of a list and a mapper")
                };
                let list = self.lower_atom(list, instructions);
                let mapper = self.lower_atom(mapper, instructions);
                if *return_to == self.function.return_cont {
                    MachineTerminator::ListMapReturn { list, mapper }
                } else {
                    MachineTerminator::ListMap {
                        list,
                        mapper,
                        resume: self.queue_continuation(*return_to),
                    }
                }
            }
            curios_cps::Node::Intrinsic {
                op: curios_cps::IntrinsicCall::Frame(op),
                return_to,
                ..
            } => {
                if *return_to == self.function.return_cont {
                    MachineTerminator::FrameReturn { op: *op }
                } else {
                    MachineTerminator::Frame {
                        op: *op,
                        resume: self.queue_continuation(*return_to),
                    }
                }
            }
            curios_cps::Node::Intrinsic {
                op: curios_cps::IntrinsicCall::HeapApply,
                args,
                return_to,
            } => {
                let closure = match args.first() {
                    Some(curios_cps::Atom::Value(closure)) => value_id(*closure),
                    Some(curios_cps::Atom::Fun(function)) => {
                        self.materialize(*function, instructions)
                    }
                    Some(curios_cps::Atom::Literal(_) | curios_cps::Atom::Filler) | None => {
                        unreachable!(
                            "the verifier admits a heap call whose first operand is a value or a function"
                        )
                    }
                };
                let args = self.lower_args(&args[1..], instructions);
                if *return_to == self.function.return_cont {
                    MachineTerminator::HeapApplyReturn { closure, args }
                } else {
                    MachineTerminator::HeapApply {
                        closure,
                        args,
                        resume: self.queue_continuation(*return_to),
                    }
                }
            }
            curios_cps::Node::Halt { function, args } => MachineTerminator::Halt {
                function: function.clone(),
                args: self.lower_atoms(args, instructions),
            },
            curios_cps::Node::Panic(panic) => MachineTerminator::Panic(*panic),
            curios_cps::Node::Unreachable => MachineTerminator::Unreachable,
        };
        Lowered::End(terminator)
    }

    /// The instruction binding `result` to `value`, its operands lowered into `instructions`: a construction, or a rebuild, which writes where it stands.
    fn bind_value(
        &mut self,
        result: curios_cps::ValueId,
        value: &curios_cps::ValueExpr,
        instructions: &mut Vec<MachineInstruction>,
    ) -> MachineInstruction {
        let value = match value {
            curios_cps::ValueExpr::Literal(literal) => MachineConstruct::Literal(literal.clone()),
            curios_cps::ValueExpr::List(values) => {
                MachineConstruct::List(self.lower_atoms(values, instructions))
            }
            curios_cps::ValueExpr::Tuple(values) => {
                MachineConstruct::Tuple(self.lower_args(values, instructions))
            }
            curios_cps::ValueExpr::Row(row, values) => {
                MachineConstruct::Row(*row, self.lower_args(values, instructions))
            }
            curios_cps::ValueExpr::Rebuilt { of, row, slots } => {
                let of = self.lower_atom(of, instructions);
                let values = slots
                    .iter()
                    .map(|(_, atom)| self.lower_arg(atom, instructions))
                    .collect();
                return MachineInstruction::Rebuild {
                    result: value_id(result),
                    row: *row,
                    of,
                    slots: slots.iter().map(|(slot, _)| *slot).collect(),
                    values,
                };
            }
        };
        MachineInstruction::Construct {
            result: value_id(result),
            value,
        }
    }

    /// Bind again, at the function's entry, each constant it reads and binds nowhere in itself, under its own name and after the constants its data names: a constant is one value wherever it is bound, so its name keeps the carrier the representation gave it, and hoisting interns every binding of equal data into one global, which the function reads rather than being handed the constant at every call ([`hoist_consts`](crate::hoist_consts)).
    fn bind_constants_again(&mut self) -> Vec<MachineInstruction> {
        let owned = owned_runtime_values(self.source, self.id);
        let mut pending = Vec::new();
        for node in function_nodes(self.source, self.id) {
            let node = &self.source[node];
            for atom in curios_cps::atoms(node) {
                if let curios_cps::Atom::Value(value) = atom {
                    pending.push((*value, false));
                }
            }
            if let curios_cps::Node::ApplyFun {
                callee: curios_cps::Callee::Closure(value),
                ..
            } = node
            {
                pending.push((*value, false));
            }
        }
        // After what it names, in a walk of its own: a constant's data names only constants bound before it, so the walk meets no cycle, and a long chain of them deepens no stack.
        let mut seen = BTreeSet::new();
        let mut instructions = Vec::new();
        while let Some((value, named_first)) = pending.pop() {
            let Some(&data) = self.constants.get(&value) else {
                continue;
            };
            if named_first {
                let bound = self.bind_value(value, data, &mut instructions);
                instructions.push(bound);
                continue;
            }
            if owned.contains(&value_id(value)) || !seen.insert(value) {
                continue;
            }
            pending.push((value, true));
            for atom in data.atoms() {
                if let curios_cps::Atom::Value(named) = atom {
                    pending.push((*named, false));
                }
            }
        }
        instructions
    }

    fn lower_atoms(
        &mut self,
        atoms: &[curios_cps::Atom],
        instructions: &mut Vec<MachineInstruction>,
    ) -> Vec<MachineOperand> {
        atoms
            .iter()
            .map(|atom| self.lower_atom(atom, instructions))
            .collect()
    }

    fn lower_args(
        &mut self,
        atoms: &[curios_cps::Atom],
        instructions: &mut Vec<MachineInstruction>,
    ) -> Vec<MachineArg> {
        atoms
            .iter()
            .map(|atom| self.lower_arg(atom, instructions))
            .collect()
    }

    /// `atom` where it is a slot of a row or a tuple or a transfer's argument, the places a filler stands.
    fn lower_arg(
        &mut self,
        atom: &curios_cps::Atom,
        instructions: &mut Vec<MachineInstruction>,
    ) -> MachineArg {
        match atom {
            curios_cps::Atom::Filler => MachineArg::Filler,
            atom => MachineArg::Operand(self.lower_atom(atom, instructions)),
        }
    }

    fn lower_atom(
        &mut self,
        atom: &curios_cps::Atom,
        instructions: &mut Vec<MachineInstruction>,
    ) -> MachineOperand {
        match atom {
            curios_cps::Atom::Value(value) => MachineOperand::Value(value_id(*value)),
            curios_cps::Atom::Literal(literal) => MachineOperand::Literal(literal.clone()),
            curios_cps::Atom::Filler => {
                unreachable!(
                    "the verifier admits a filler in a slot or a transfer's argument alone"
                )
            }
            curios_cps::Atom::Fun(function) => {
                MachineOperand::Value(self.materialize(*function, instructions))
            }
        }
    }

    /// The closure of `function`, made once a block and read again after.
    fn materialize(
        &mut self,
        function: curios_cps::FunctionId,
        instructions: &mut Vec<MachineInstruction>,
    ) -> MachineValueId {
        if let Some(existing) = self.materialized_closures.get(&function) {
            return *existing;
        }
        let result = self.value_entropy.fresh();
        let captures = self.free_values[&function]
            .iter()
            .copied()
            .map(MachineOperand::Value)
            .collect();
        instructions.push(MachineInstruction::MakeClosure {
            result,
            function,
            captures,
        });
        self.materialized_closures.insert(function, result);
        result
    }
}

pub fn value_id(value: curios_cps::ValueId) -> MachineValueId {
    MachineValueId(value.index() as u32)
}

impl MachineModule {
    pub fn verify(&self) -> Result<(), MachineVerifyError> {
        let entry = self
            .functions
            .get(&self.entry)
            .ok_or_else(|| MachineVerifyError("machine entry function is undefined".into()))?;
        if !entry.params.is_empty() || !entry.free_values.is_empty() {
            return Err(MachineVerifyError(
                "machine entry function must be closed and nullary".into(),
            ));
        }
        for (id, function) in &self.functions {
            if !function.blocks.contains_key(&function.entry) {
                return Err(MachineVerifyError(format!("{id} has no entry block")));
            }
            Self::verify_block_scopes(*id, function)?;
            self.verify_closure_construction(*id, function)?;
            for block in function.blocks.values() {
                self.verify_block(*id, function, block)?;
            }
        }
        for (function, wrapper) in &self.wrappers {
            if function != &wrapper.function || !self.functions.contains_key(function) {
                return Err(MachineVerifyError(
                    "closure wrapper targets an undefined function".into(),
                ));
            }
            let definition = &self.functions[function];
            if wrapper.captures != definition.free_values
                || wrapper.arity != definition.params.len()
            {
                return Err(MachineVerifyError(
                    "closure wrapper ABI does not match direct code".into(),
                ));
            }
            // A twin is a copy of its function's body, so what it needs is what the function needs, and the closure's environment holds all of it.
            if let Some(twin) = wrapper.twin {
                let twin = self.functions.get(&twin).ok_or_else(|| {
                    MachineVerifyError(format!("{function}'s heap entry enters an undefined twin"))
                })?;
                if twin.params.len() != wrapper.arity + 1
                    || !twin
                        .free_values
                        .iter()
                        .all(|value| wrapper.captures.contains(value))
                {
                    return Err(MachineVerifyError(format!(
                        "{function}'s twin needs what its closure does not hold"
                    )));
                }
            }
        }
        Ok(())
    }

    fn verify_block_scopes(
        owner: curios_cps::FunctionId,
        function: &MachineFunction,
    ) -> Result<(), MachineVerifyError> {
        let mut parents = BTreeMap::new();
        for (parent, children) in &function.block_scopes {
            if !function.blocks.contains_key(parent) {
                return Err(MachineVerifyError(format!(
                    "{owner} block scope parent {parent} is undefined"
                )));
            }
            for child in children {
                if !function.blocks.contains_key(child) {
                    return Err(MachineVerifyError(format!(
                        "{owner} block scope child {child} is undefined"
                    )));
                }
                if let Some(previous) = parents.insert(*child, *parent) {
                    return Err(MachineVerifyError(format!(
                        "{owner} block {child} belongs to both {previous} and {parent}"
                    )));
                }
            }
        }
        if parents.contains_key(&function.entry) {
            return Err(MachineVerifyError(format!(
                "{owner} entry block cannot belong to a nested scope"
            )));
        }
        // Each block is followed to the entry once: a chain is walked until it meets a block already known to reach it, and every block on the way is then known to as well. Followed from every block afresh, blocks nested n deep would walk the square of the nesting.
        let mut rooted = BTreeSet::from([function.entry]);
        for block in function.blocks.keys().copied() {
            if block != function.entry && !parents.contains_key(&block) {
                return Err(MachineVerifyError(format!(
                    "{owner} non-entry block {block} has no lexical owner"
                )));
            }
            let mut path = Vec::new();
            let mut on_path = BTreeSet::new();
            let mut current = block;
            while !rooted.contains(&current) {
                if !on_path.insert(current) {
                    return Err(MachineVerifyError(format!(
                        "{owner} block scopes contain a cycle at {current}"
                    )));
                }
                path.push(current);
                current = match parents.get(&current) {
                    Some(parent) => *parent,
                    None => {
                        return Err(MachineVerifyError(format!(
                            "{owner} block {block} is not nested under the entry block"
                        )));
                    }
                };
            }
            rooted.extend(path);
        }
        Ok(())
    }

    fn verify_closure_construction(
        &self,
        owner: curios_cps::FunctionId,
        function: &MachineFunction,
    ) -> Result<(), MachineVerifyError> {
        for instruction in function
            .blocks
            .values()
            .flat_map(|block| &block.instructions)
        {
            if let MachineInstruction::MakeClosure {
                function, captures, ..
            } = instruction
            {
                let definition = self.functions.get(function).ok_or_else(|| {
                    MachineVerifyError(format!("{owner} constructs undefined {function}"))
                })?;
                if !self.wrappers.contains_key(function)
                    || captures.len() != definition.free_values.len()
                {
                    return Err(MachineVerifyError(format!(
                        "{owner} closure construction for {function} has an invalid environment"
                    )));
                }
            }
        }
        Ok(())
    }

    fn verify_block(
        &self,
        owner: curios_cps::FunctionId,
        function: &MachineFunction,
        block: &MachineBlock,
    ) -> Result<(), MachineVerifyError> {
        for instruction in &block.instructions {
            match instruction {
                MachineInstruction::Intrinsic { op, args, .. } if args.len() != op.arity() => {
                    return Err(MachineVerifyError(format!(
                        "{owner} machine intrinsic {op:?} has wrong arity"
                    )));
                }
                MachineInstruction::MakeClosure { function, .. }
                    if !self.functions.contains_key(function) =>
                {
                    return Err(MachineVerifyError(format!(
                        "{owner} constructs undefined function {function}"
                    )));
                }
                _ => {}
            }
        }
        match &block.terminator {
            MachineTerminator::Return(operands) if operands.len() != function.results.len() => {
                return Err(MachineVerifyError(format!(
                    "{owner} returns {} values while its function returns {}",
                    operands.len(),
                    function.results.len()
                )));
            }
            MachineTerminator::Return(_) => {}
            MachineTerminator::Jump(edge) => verify_edge(function, edge)?,
            MachineTerminator::Switch { cases, default, .. } => {
                for edge in cases.values().chain(default.iter()) {
                    verify_edge(function, edge)?;
                }
            }
            MachineTerminator::DirectCall {
                function: callee,
                args,
                resume,
            } => {
                let callee = self.functions.get(callee).ok_or_else(|| {
                    MachineVerifyError(format!("{owner} directly calls an undefined function"))
                })?;
                if args.len() != callee.free_values.len() + callee.params.len() {
                    return Err(MachineVerifyError(format!(
                        "{owner} direct call argument count does not match closed signature"
                    )));
                }
                verify_block_resume(function, *resume, callee.results.len())?;
            }
            MachineTerminator::TailDirectCall {
                function: callee,
                args,
            } => {
                let callee = self.functions.get(callee).ok_or_else(|| {
                    MachineVerifyError(format!("{owner} tail-calls an undefined function"))
                })?;
                if args.len() != callee.free_values.len() + callee.params.len() {
                    return Err(MachineVerifyError(format!(
                        "{owner} tail-call argument count does not match closed signature"
                    )));
                }
                // A tail call is emitted as `return_call`, which hands the callee's results straight out of this function — so the two signatures must agree on results, each at one carrier, as well as on arguments.
                if callee.results != function.results {
                    return Err(MachineVerifyError(format!(
                        "{owner} tail-calls a function returning {:?} while returning {:?}",
                        callee.results, function.results
                    )));
                }
            }
            MachineTerminator::IndirectCall { resume, .. } => {
                verify_block_resume(function, *resume, 1)?
            }
            MachineTerminator::ListMap { resume, .. } => {
                verify_block_resume(function, *resume, 1)?;
            }
            MachineTerminator::Frame { op, resume } => {
                verify_block_resume(function, *resume, op.result_arity())?;
            }
            MachineTerminator::HeapApply { args, resume, .. } => {
                heap_operands(owner, args)?;
                verify_block_resume(function, *resume, 1)?;
            }
            MachineTerminator::HeapApplyReturn { args, .. } => {
                heap_operands(owner, args)?;
                tail_returns(owner, function, 1)?;
            }
            // Every tail position hands its own results straight out of the function, as a tail direct call does, so each is held to the function's result count: a closure call and a `ListMap` produce one, a host or cell operation what its row says.
            MachineTerminator::TailIndirectCall { .. } => tail_returns(owner, function, 1)?,
            MachineTerminator::ListMapReturn { .. } => tail_returns(owner, function, 1)?,
            MachineTerminator::FrameReturn { op } => {
                tail_returns(owner, function, op.result_arity())?
            }
            MachineTerminator::Foreign {
                function: foreign,
                args,
                resume,
                ..
            } => {
                if args.len() != foreign.signature().imported_params().len() {
                    return Err(MachineVerifyError(format!(
                        "{owner} foreign call argument count does not match its ABI"
                    )));
                }
                verify_block_resume(
                    function,
                    *resume,
                    foreign.signature().imported_results().len(),
                )?;
            }
            MachineTerminator::ForeignReturn {
                function: foreign,
                args,
            } => {
                if args.len() != foreign.signature().imported_params().len() {
                    return Err(MachineVerifyError(format!(
                        "{owner} foreign tail call argument count does not match its ABI"
                    )));
                }
                tail_returns(
                    owner,
                    function,
                    foreign.signature().imported_results().len(),
                )?;
            }
            MachineTerminator::Cell { op, args, resume } => {
                if args.len() != op.operand_arity() {
                    return Err(MachineVerifyError(format!(
                        "{owner} cell operation has the wrong operand count"
                    )));
                }
                verify_block_resume(function, *resume, op.result_arity())?
            }
            MachineTerminator::CellReturn { op, args } => {
                if args.len() != op.operand_arity() {
                    return Err(MachineVerifyError(format!(
                        "{owner} cell return has the wrong operand count"
                    )));
                }
                tail_returns(owner, function, op.result_arity())?;
            }
            MachineTerminator::Box { op, args, resume } => {
                if args.len() != op.operand_arity() {
                    return Err(MachineVerifyError(format!(
                        "{owner} box operation has the wrong operand count"
                    )));
                }
                verify_block_resume(function, *resume, op.result_arity())?
            }
            MachineTerminator::BoxReturn { op, args } => {
                if args.len() != op.operand_arity() {
                    return Err(MachineVerifyError(format!(
                        "{owner} box return has the wrong operand count"
                    )));
                }
                tail_returns(owner, function, op.result_arity())?;
            }
            MachineTerminator::Halt {
                function: foreign,
                args,
            } => {
                if args.len() != foreign.signature().imported_params().len() {
                    return Err(MachineVerifyError(format!(
                        "{owner} halting call argument count does not match its ABI"
                    )));
                }
            }
            MachineTerminator::Panic(_) | MachineTerminator::Unreachable => {}
        }
        Ok(())
    }
}

/// A tail position produces `results` references straight out of `function`, so the function must hand back that many, each a reference — the check `TailDirectCall` makes against its callee, stated once for the positions an operation fixes rather than a callee. The representation leaves such a function's class boxed; a raw result here is that decision broken.
fn tail_returns(
    owner: curios_cps::FunctionId,
    function: &MachineFunction,
    results: usize,
) -> Result<(), MachineVerifyError> {
    if results != function.results.len() || function.results.iter().any(Option::is_some) {
        return Err(MachineVerifyError(format!(
            "{owner} returns {results} references from a tail position while its function returns {:?}",
            function.results
        )));
    }
    Ok(())
}

/// A heap call's operands after its closure: its arguments and then the continuation.
fn heap_operands(
    owner: curios_cps::FunctionId,
    args: &[MachineArg],
) -> Result<(), MachineVerifyError> {
    match args.is_empty() {
        true => Err(MachineVerifyError(format!(
            "{owner} HeapApply takes its closure's arguments and then a continuation"
        ))),
        false => Ok(()),
    }
}

fn verify_edge(function: &MachineFunction, edge: &MachineEdge) -> Result<(), MachineVerifyError> {
    let target = function
        .blocks
        .get(&edge.target)
        .ok_or_else(|| MachineVerifyError(format!("jump targets undefined {}", edge.target)))?;
    if edge.args.len() != target.params.len() {
        return Err(MachineVerifyError(format!(
            "jump to {} carries {} values; expected {}",
            edge.target,
            edge.args.len(),
            target.params.len()
        )));
    }
    Ok(())
}

fn verify_block_resume(
    function: &MachineFunction,
    target: MachineBlockId,
    arity: usize,
) -> Result<(), MachineVerifyError> {
    let params = function
        .blocks
        .get(&target)
        .ok_or_else(|| MachineVerifyError(format!("resume targets undefined {target}")))?
        .params
        .len();
    if params != arity {
        return Err(MachineVerifyError(format!(
            "resume {target} expects {params} values, operation returns {arity}"
        )));
    }
    Ok(())
}

#[cfg(test)]
mod tests;
