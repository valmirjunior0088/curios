//! A recursion's frames kept on the heap: the rule that a recursion is as deep as the heap allows ([`documentation/design/compilation/a-recursion-is-as-deep-as-the-heap-allows.md`](../../documentation/design/compilation/a-recursion-is-as-deep-as-the-heap-allows.md)).
//!
//! **Only a cycle grows the stack with the input.** A chain of calls on no cycle of the call graph is as deep as the program text allows, so the calls [`bound_frames`] guards are the calls that may close a cycle, a strongly connected component, through the function making them, other than by a tail call. The graph is the known calls and, for a call through a closure or a list map, an edge to every function its callee or its mapper may be ([`ValueFlow`]), every function some atom names that takes as many parameters where that may be any. Twins copy calls at fresh identities, and each copy answers by the site it was copied from. A tail call keeps no frame and is left alone; a list map keeps its helper's frame under every element, so it is guarded wherever it stands.
//!
//! **A guarded call asks the frame budget first.** [`FrameOp::Enter`] takes the callee's weight from one budget the whole program shares, where it fits, and the call runs natively as it is written, handing the weight back by [`FrameOp::Leave`] once it returns; where it does not fit, the call goes to the heap with a continuation that hands the answer straight back, so everything deeper runs on the heap inside that one native call. The native code is the code as the optimizer left it, the guard aside. A known callee's heap is its twin; a closure's is the entry [`IntrinsicCall::HeapApply`] reaches, which the emitter dispatches beside the closure's own; a list map's is a loop of those ([`heap_map`]).
//!
//! **A twin runs its function on the heap.** It is a copy of the function's own body taking one more parameter, the continuation `k` its answer goes to, and a return becomes a tail call of `k`. A call in it that may close the cycle goes to the heap, handing over the rest of the body as a closure, and a tail call does where what it may reach has a twin, handing `k` on; a call that closes no cycle stays native, its frame popped before the twin goes on. A continuation such a call resumes is lifted to a function bound where its `LetCont` stood, and so is each one such a function's body reaches outside itself, so the rest of the body after the call is a function, its scope the scope the continuation had, and a jump to it becomes a tail call; every other continuation stays one, a loop's among them. [`Module::twin`] names each function's twin, which is what a closure's heap entry enters.
//!
//! **A twin shares what its function defines.** The copy is of the body's own nodes, at fresh nodes and continuations and under the values the function binds, and it names each function the body defines where the body did: a function defined within a member is one function however deep it stands, entered natively or through its own twin whichever of the two made its closure, so a module's twins weigh what their functions' own bodies do. The emitter hands a closure its captures by name (`lower_atom`, `curios-emit/src/machine.rs`), and a twin binds every name its function does, where its function does.
//!
//! **It runs after the rebuild in place.** A twin is a copy of a body the rebuild has proved, and a call runs it or its original, never both; the heap path moves no read past another and adds no reader of any value, a value live across a call held by the continuation it hands on, which runs once, where the native frame held it. So every rebuild keeps the conditions it was proved under on the native code, where the proof is exact.
//!
//! **A frame's weight is a stand-in for its bytes.** No stage reads an engine's frame size, so a call weighs a fixed overhead plus one for each value its callee's body binds, the slots its locals are allocated from ([`frame_weight`]); a call that may reach several weighs the heaviest. The budget is an assumption about the engines a module runs on, stated with its margin in the decision this module implements: where an engine's stack holds less than the budget's frames, a recursion stops on the engine's own trap. The heap path stands in for a fresh stack segment, which a module will switch to once the engines it runs on switch stacks.

#[cfg(test)]
mod tests;

use {
    super::{
        Atom, CallAnalysis, Callee, Continuation, ContinuationId, Droppable, Edge, FrameOp,
        Function, FunctionId, Intrinsic, IntrinsicCall, Literal, Mapping, MayBe, Module, Node,
        NodeId, ReturnArities, ValueExpr, ValueFlow, ValueId, analyze_sccs, clone_node,
        function_nodes, prune_unreachable,
    },
    curios_num::Natural,
    std::collections::{BTreeMap, BTreeSet},
};

/// What the native frames of the calls the budget admits may weigh at once across the whole program, a frame weighing a fixed overhead and one for each value its function's body binds: a small part of a page's stack for the code with the fattest frames a module runs as, the module Binaryen has not optimized, by the protocol and the figures of [A recursion is as deep as the heap allows](../../documentation/design/compilation/a-recursion-is-as-deep-as-the-heap-allows.md).
pub const FRAME_BUDGET: u32 = 4_096;

/// What a frame weighs before the values its body binds.
const FRAME_OVERHEAD: u32 = 20;

/// What a call may reach: the function it names, or what the callee of the closure call or the mapper of the list map at the node may be ([`Cycles::closure`]).
#[derive(Debug, Clone, Copy)]
enum Reach {
    Known(FunctionId),
    Closure(usize, NodeId),
    Map(NodeId),
}

/// A call, as its node holds it: the parts both its native form and its heap form are built of.
#[derive(Debug, Clone)]
enum Call {
    Known { callee: FunctionId, args: Vec<Atom> },
    Closure { closure: ValueId, args: Vec<Atom> },
    Map { list: Atom, mapper: Atom },
}

impl Call {
    /// The call `node` makes and the continuation it resumes, where it is a call.
    fn of(node: &Node) -> Option<(Self, ContinuationId)> {
        match node {
            Node::ApplyFun {
                callee,
                args,
                return_to,
            } => Some((Call::applying(callee.clone(), args.clone()), *return_to)),
            Node::Intrinsic {
                op: IntrinsicCall::ListMap,
                args,
                return_to,
            } => Some((Call::mapping(args.clone()), *return_to)),
            _ => None,
        }
    }

    /// The application of `callee` to `args`.
    fn applying(callee: Callee, args: Vec<Atom>) -> Self {
        match callee {
            Callee::Known(callee) => Call::Known { callee, args },
            Callee::Closure(closure) => Call::Closure { closure, args },
        }
    }

    /// The list map of `args`, the list then the mapper.
    fn mapping(args: Vec<Atom>) -> Self {
        let [list, mapper] = <[Atom; 2]>::try_from(args)
            .expect("the verifier admits a list map of a list and a mapper");
        Call::Map { list, mapper }
    }

    /// What the call at `id` may reach.
    fn reach(&self, id: NodeId) -> Reach {
        match self {
            Call::Known { callee, .. } => Reach::Known(*callee),
            Call::Closure { args, .. } => Reach::Closure(args.len(), id),
            Call::Map { .. } => Reach::Map(id),
        }
    }

    /// The call, resuming `to`.
    fn resuming(self, to: ContinuationId) -> Node {
        match self {
            Call::Known { callee, args } => Node::ApplyFun {
                callee: Callee::Known(callee),
                args,
                return_to: to,
            },
            Call::Closure { closure, args } => Node::ApplyFun {
                callee: Callee::Closure(closure),
                args,
                return_to: to,
            },
            Call::Map { list, mapper } => Node::Intrinsic {
                op: IntrinsicCall::ListMap,
                args: vec![list, mapper],
                return_to: to,
            },
        }
    }
}

/// A call that may close a cycle, at the node it stands at.
struct Site {
    node: NodeId,
    call: Call,
    return_to: ContinuationId,
}

/// The cycles of the call graph, read off the module before any twin is written.
struct Cycles {
    component_of: BTreeMap<FunctionId, usize>,
    members: Vec<Vec<FunctionId>>,
    /// The functions a closure of each number of parameters may hold: every function an atom names.
    held: BTreeMap<usize, BTreeSet<FunctionId>>,
    /// What the callee of each closure call and the mapper of each list map may be, read before anything is copied.
    callees: BTreeMap<NodeId, MayBe<FunctionId>>,
    /// The site each call minted at a fresh identity stands for: a copy of a body's, the native call a guard reissues, a twin's call resumed through a thin continuation.
    origin: BTreeMap<NodeId, NodeId>,
}

impl Cycles {
    fn of(module: &Module, calls: &CallAnalysis, flow: &ValueFlow) -> Self {
        let mut held: BTreeMap<usize, BTreeSet<FunctionId>> = BTreeMap::new();
        for &function in &calls.escaping {
            if let Some(definition) = module.function(function) {
                held.entry(definition.params.len())
                    .or_default()
                    .insert(function);
            }
        }
        let callees = module
            .live_nodes()
            .filter_map(|(id, node)| {
                let callee = match node {
                    Node::ApplyFun {
                        callee: Callee::Closure(closure),
                        ..
                    } => Atom::Value(*closure),
                    Node::Intrinsic {
                        op: IntrinsicCall::ListMap,
                        args,
                        ..
                    } => args[1].clone(),
                    _ => return None,
                };
                Some((id, flow.functions(&callee)))
            })
            .collect();
        let mut cycles = Self {
            component_of: BTreeMap::new(),
            members: Vec::new(),
            held,
            callees,
            origin: BTreeMap::new(),
        };
        let mut graph = calls.call_graph.clone();
        for (owner, _) in module.live_functions() {
            for node in function_nodes(module, owner) {
                if let Some((call, _)) = Call::of(module.node(node).unwrap())
                    && let reach @ (Reach::Closure(..) | Reach::Map(_)) = call.reach(node)
                {
                    let reached = cycles.reached(reach);
                    graph.entry(owner).or_default().extend(reached);
                }
            }
        }
        let sccs = analyze_sccs(&graph);
        cycles.component_of = sccs.component_of;
        cycles.members = sccs.members;
        cycles
    }

    /// The functions a closure call of `arity` parameters at `site` may reach: what its callee may be, or every function some atom names that takes as many where that is any. A site no analysis read and no copy names answers as any.
    fn closure(&self, arity: usize, site: NodeId) -> Vec<FunctionId> {
        let held = self.held.get(&arity);
        let site = self.origin.get(&site).copied().unwrap_or(site);
        match self.callees.get(&site) {
            Some(MayBe::Of(functions)) => functions
                .iter()
                .copied()
                .filter(|function| held.is_some_and(|held| held.contains(function)))
                .collect(),
            Some(MayBe::Any) | None => held.into_iter().flatten().copied().collect(),
        }
    }

    /// Record that the call at `copy` stands for the site the call at `original` stands for.
    fn copied_node(&mut self, original: NodeId, copy: NodeId) {
        let origin = self.origin.get(&original).copied().unwrap_or(original);
        self.origin.insert(copy, origin);
    }

    /// Every function a call that may reach `reach` may call.
    fn reached(&self, reach: Reach) -> Vec<FunctionId> {
        match reach {
            Reach::Known(callee) => vec![callee],
            Reach::Closure(arity, site) => self.closure(arity, site),
            Reach::Map(site) => self.closure(1, site),
        }
    }

    /// Whether a call from `owner` that may reach `reach` may close a cycle through `owner`: whether it may call a member of `owner`'s component, `owner` itself among them.
    fn within(&self, owner: FunctionId, reach: Reach) -> bool {
        let Some(component) = self.component_of.get(&owner) else {
            return false;
        };
        self.reached(reach)
            .into_iter()
            .any(|callee| self.component_of.get(&callee) == Some(component))
    }

    /// The members of `function`'s component.
    fn component(&self, function: FunctionId) -> &[FunctionId] {
        self.component_of
            .get(&function)
            .map_or(&[], |&id| &self.members[id])
    }
}

/// Bound the native frames a recursion holds: guard each call that may close a cycle of the call graph without being a tail call, native while the frame budget admits it and to the callee's twin past it, and give every member of a guarded cycle its twin. The callees a closure call may reach are read off the value flow of the module as it is handed over.
pub fn bound_frames(module: &mut Module) {
    let calls = module.calls();
    let flow = module.value_flow();
    let mut cycles = Cycles::of(module, &calls, &flow);

    // The components a call may close other than by a tail call, read off the module as the optimizer left it.
    let components: Vec<Vec<FunctionId>> = module
        .live_functions()
        .map(|(owner, _)| owner)
        .filter(|&owner| !closing_sites(module, &cycles, owner).is_empty())
        .map(|owner| cycles.component(owner).to_vec())
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect();
    if components.is_empty() {
        return;
    }
    let arities = module.return_arities();
    let weights: BTreeMap<FunctionId, u32> = components
        .iter()
        .flatten()
        .map(|&member| (member, frame_weight(module, member)))
        .collect();
    // Read once: a twin joins the group its function is bound in, and no rewrite below moves a group.
    let binders = binders(module);

    let mut twins: BTreeMap<FunctionId, FunctionId> = BTreeMap::new();
    for component in &components {
        bound_component(
            module,
            &mut cycles,
            &mut twins,
            &weights,
            &arities,
            &binders,
            component,
        );
    }

    // A twin nothing calls is reached from nowhere; one only a closure's heap entry enters is reached through its function, which the prune follows.
    for (function, twin) in twins {
        module.record_twin(function, twin);
    }
    prune_unreachable(module);
}

/// Twin and guard the members of `component`, all copied before any is lowered or guarded, so no twin carries a guard of its own cycle.
fn bound_component(
    module: &mut Module,
    cycles: &mut Cycles,
    twins: &mut BTreeMap<FunctionId, FunctionId>,
    weights: &BTreeMap<FunctionId, u32>,
    arities: &ReturnArities,
    binders: &BTreeMap<FunctionId, NodeId>,
    component: &[FunctionId],
) {
    for &function in component {
        let binder = binders
            .get(&function)
            .expect("a function on a cycle is bound by a group");
        let (twin, copies) = copy_alone(module, function, *binder);
        for (original, copy) in copies {
            cycles.copied_node(original, copy);
        }
        twins.insert(function, twin);
    }
    for &original in component {
        let mut moved = Vec::new();
        Twin {
            module,
            original,
            twins,
            arities,
            cycles,
            moved: &mut moved,
        }
        .lower(twins[&original]);
        for (original, copy) in moved {
            cycles.copied_node(original, copy);
        }
    }
    for &function in component {
        for site in closing_sites(module, cycles, function) {
            let reach = site.call.reach(site.node);
            // A call that may reach several members weighs the heaviest, and a map its helper's frame besides.
            let weight = cycles
                .reached(reach)
                .into_iter()
                .filter_map(|callee| weights.get(&callee).copied())
                .max()
                .expect("a call that closes a cycle may reach a member of it, and each is weighed");
            let weight = match reach {
                Reach::Map(_) => weight.saturating_add(FRAME_OVERHEAD),
                Reach::Known(_) | Reach::Closure(..) => weight,
            };
            let returns = match reach {
                Reach::Known(callee) => arities.of(callee),
                Reach::Closure(..) | Reach::Map(_) => 1,
            };
            let node = site.node;
            let native = guard(module, site, twins, weight.min(FRAME_BUDGET / 4), returns);
            cycles.copied_node(node, native);
        }
    }
}

/// The calls of `owner`'s body that may close its cycle other than by a tail call, each with what it may reach; a list map keeps its helper's frame in tail position too.
fn closing_sites(module: &Module, cycles: &Cycles, owner: FunctionId) -> Vec<Site> {
    let sentinel = module.function(owner).unwrap().return_cont;
    function_nodes(module, owner)
        .into_iter()
        .filter_map(|node| {
            let (call, return_to) = Call::of(module.node(node).unwrap())?;
            let reach = call.reach(node);
            ((return_to != sentinel || matches!(reach, Reach::Map(_)))
                && cycles.within(owner, reach))
            .then_some(Site {
                node,
                call,
                return_to,
            })
        })
        .collect()
}

/// The group each function is bound in. A twin is bound beside its original, which every member is but the entry, and nothing calls the entry, so it closes no cycle.
fn binders(module: &Module) -> BTreeMap<FunctionId, NodeId> {
    module
        .live_nodes()
        .filter_map(|(node, definition)| match definition {
            Node::LetFun { functions, .. } => Some((node, functions.clone())),
            _ => None,
        })
        .flat_map(|(node, functions)| functions.into_iter().map(move |function| (function, node)))
        .collect()
}

/// A copy of `function`'s own body, at fresh nodes and continuations and under the values the function binds, bound in the group `function` is bound in, beside the copy of each node by the node it was made of. What the function defines is no part of the copy, which goes on past a group of functions to what follows it and names each of them where the body did. A call of `function` in it names `function` and not the copy, and [`Twin`] rewrites it into its twin's.
fn copy_alone(
    module: &mut Module,
    function: FunctionId,
    binder: NodeId,
) -> (FunctionId, BTreeMap<NodeId, NodeId>) {
    let definition = module.function(function).unwrap().clone();
    let mut joins: BTreeMap<ContinuationId, ContinuationId> = BTreeMap::new();
    let mut nodes: BTreeMap<NodeId, NodeId> = BTreeMap::new();
    for node in function_nodes(module, function) {
        let bound = match module.node(node).unwrap() {
            Node::LetFun { .. } => continue,
            Node::LetCont { continuations, .. } => continuations.clone(),
            _ => Vec::new(),
        };
        for continuation in bound {
            joins.insert(continuation, module.reserve_continuation());
        }
        nodes.insert(node, module.reserve_node());
    }
    let returned = module.reserve_continuation();

    let (body, copied, rejoined) = {
        // The copy of the node a run reaches at `node`: past each group of functions, which the copy leaves where it stands.
        let standing = |mut node: NodeId| {
            while let Some(Node::LetFun { body, .. }) = module.node(node) {
                node = *body;
            }
            nodes[&node]
        };
        let map = Mapping {
            value: &|value| value,
            atom: &|atom| atom.clone(),
            cont: &|continuation| match continuation == definition.return_cont {
                true => returned,
                false => joins.get(&continuation).copied().unwrap_or(continuation),
            },
            callee: &|callee| callee.clone(),
            function: &|function| function,
            node: &standing,
        };
        let copied: Vec<(NodeId, Node)> = nodes
            .iter()
            .map(|(&original, &copy)| (copy, clone_node(module.node(original).unwrap(), &map)))
            .collect();
        let rejoined: Vec<(ContinuationId, Continuation)> = joins
            .iter()
            .map(|(&original, &copy)| {
                let continuation = module.continuation(original).unwrap().clone();
                (
                    copy,
                    Continuation {
                        body: standing(continuation.body),
                        ..continuation
                    },
                )
            })
            .collect();
        (standing(definition.body), copied, rejoined)
    };
    for (id, node) in copied {
        module.define_node(id, node);
    }
    for (id, continuation) in rejoined {
        module.define_continuation(id, continuation);
    }
    let copy = module.add_function(Function {
        return_cont: returned,
        body,
        ..definition
    });
    if let Some(Node::LetFun { functions, .. }) = module.node_mut(binder) {
        functions.push(copy);
    }

    (copy, nodes)
}

/// Guard the call `site` holds, which answers `returns` values, its frame weighing `weight`: native as it is written where the budget admits it, handing the weight back once it returns, and otherwise on the heap with a continuation that hands its answer back. Answers the node the native call is reissued at.
///
/// A site is the call as [`closing_sites`] found it: guarding one rewrites its own node alone, so the sites of a function hold while each is guarded in turn.
fn guard(
    module: &mut Module,
    site: Site,
    twins: &BTreeMap<FunctionId, FunctionId>,
    weight: u32,
    returns: usize,
) -> NodeId {
    let Site {
        node,
        call,
        return_to,
    } = site;

    // Native: the call as it was, resuming where the weight is handed back.
    let answers: Vec<ValueId> = (0..returns).map(|_| module.add_value(None)).collect();
    let resume = module.add_node(Node::ApplyCont(Edge {
        target: return_to,
        args: answers.iter().copied().map(Atom::Value).collect(),
    }));
    let back = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: Vec::new(),
        body: resume,
        terminates: false,
    });
    let leave_call = module.add_node(Node::Intrinsic {
        op: IntrinsicCall::Frame(FrameOp::Leave { weight }),
        args: Vec::new(),
        return_to: back,
    });
    let leave_body = module.add_node(Node::LetCont {
        continuations: vec![back],
        body: leave_call,
    });
    let leave = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: answers,
        body: leave_body,
        terminates: false,
    });
    let native_call = module.add_node(call.clone().resuming(leave));
    let native = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: Vec::new(),
        body: native_call,
        terminates: false,
    });

    // Heap: handed a continuation that answers what the call would have.
    let (handed, resumed) = handing_back(module, return_to, returns);
    let heap_call = on_heap(module, call, twins, Atom::Fun(handed), resumed);
    let heap_call = module.add_node(heap_call);
    let heap_call = match resumed == return_to {
        true => heap_call,
        false => module.add_node(Node::LetCont {
            continuations: vec![resumed],
            body: heap_call,
        }),
    };
    let heap_body = module.add_node(Node::LetFun {
        functions: vec![handed],
        body: heap_call,
    });
    let heap = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: Vec::new(),
        body: heap_body,
        terminates: false,
    });

    // The choice between them, read off the budget.
    let admitted = module.add_value(Some("admitted".to_string()));
    let choose = module.add_node(Node::Switch {
        scrutinee: Atom::Value(admitted),
        cases: BTreeMap::from([(
            1,
            Edge {
                target: native,
                args: Vec::new(),
            },
        )]),
        default: Some(Edge {
            target: heap,
            args: Vec::new(),
        }),
    });
    let chosen = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![admitted],
        body: choose,
        terminates: false,
    });
    let enter = module.add_node(Node::Intrinsic {
        op: IntrinsicCall::Frame(FrameOp::Enter { weight }),
        args: Vec::new(),
        return_to: chosen,
    });
    module.set_node(
        node,
        Node::LetCont {
            continuations: vec![chosen, native, leave, heap],
            body: enter,
        },
    );
    native_call
}

/// What a native call of `function` takes from the frame budget: a fixed overhead and one for each value its body binds, its parameters, every `let` and every continuation's parameters, never more than a quarter of the budget.
fn frame_weight(module: &Module, function: FunctionId) -> u32 {
    let definition = module.function(function).unwrap();
    let mut values = definition.params.len();
    for node in function_nodes(module, function) {
        match module.node(node).unwrap() {
            Node::LetValue { .. } | Node::LetIntrinsic { .. } => values += 1,
            Node::LetCont { continuations, .. } => {
                for continuation in continuations {
                    if let Some(continuation) = module.continuation(*continuation) {
                        values += continuation.params.len();
                    }
                }
            }
            _ => {}
        }
    }

    let weight = FRAME_OVERHEAD.saturating_add(u32::try_from(values).unwrap_or(u32::MAX));
    weight.min(FRAME_BUDGET / 4)
}

/// The hint a function of the heap path carries, `heap/` ahead of the name it was copied or lifted from, so a reader of the emitted module tells a heap body from the entry it is entered by.
fn heap_named(name: Option<&str>) -> String {
    format!("heap/{}", name.unwrap_or_default())
}

/// The walk of one twin's body: where it stands and what it has lifted so far.
struct Walk {
    /// The continuation the twin's body returns through.
    returned: ContinuationId,
    /// The continuation the twin is handed, which a return calls.
    k: ValueId,
    /// How many values the original returns.
    returns: usize,
    /// The continuations that must become functions ([`Twin::liftings`]).
    lifting: BTreeSet<ContinuationId>,
    /// Each continuation lifted so far, with the function bound in its place.
    lifted: BTreeMap<ContinuationId, FunctionId>,
    /// The nodes left to lower, each with the return of the function it stands in.
    work: Vec<(NodeId, ContinuationId)>,
}

impl Walk {
    /// Whether a transfer to `target` leaves the body as it was written: a return, or a jump to a lifted continuation.
    fn moved(&self, target: ContinuationId) -> bool {
        target == self.returned || self.lifted.contains_key(&target)
    }

    /// The transfer of `args` to `target` from the function whose return is `current`: a call of `k` for a return, a call of the function a lifted continuation became, and the jump as it was otherwise.
    fn to(&self, target: ContinuationId, args: Vec<Atom>, current: ContinuationId) -> Node {
        match (target == self.returned, self.lifted.get(&target)) {
            (true, _) => Node::ApplyFun {
                callee: Callee::Closure(self.k),
                args,
                return_to: current,
            },
            (false, Some(&function)) => Node::ApplyFun {
                callee: Callee::Known(function),
                args,
                return_to: current,
            },
            (false, None) => Node::ApplyCont(Edge { target, args }),
        }
    }
}

/// The rewrite of one function's copy into its twin.
struct Twin<'a> {
    module: &'a mut Module,
    /// The function the copy was made of.
    original: FunctionId,
    twins: &'a BTreeMap<FunctionId, FunctionId>,
    arities: &'a ReturnArities,
    cycles: &'a Cycles,
    /// Each call the rewrite reissues at a fresh node, by the node it stood at, so [`Cycles`] answers it by its site.
    moved: &'a mut Vec<(NodeId, NodeId)>,
}

impl Twin<'_> {
    /// Whether a call that may reach `reach` closes the cycle through [`Twin::original`], and so goes to the heap: it may reach a member of the cycle, each of which has its twin by the time one is lowered.
    fn closes(&self, reach: Reach) -> bool {
        self.cycles.within(self.original, reach)
    }

    /// Rewrite `twin`, a copy of [`Twin::original`], into the twin that runs it on the heap.
    fn lower(mut self, twin: FunctionId) {
        let k = self.module.add_value(Some("k".to_string()));
        let (sentinel, body) = {
            let definition = self.module.function_mut(twin).unwrap();
            definition.params.push(k);
            definition.droppable = Droppable::Never;
            definition.debug_name = Some(heap_named(definition.debug_name.as_deref()));
            (definition.return_cont, definition.body)
        };
        let returns = self.arities.of(self.original);
        let lifting = self.liftings(body, sentinel);

        // Each continuation that must be a function, lifted to the function bound in its place; the rest stay continuations.
        let mut walk = Walk {
            returned: sentinel,
            k,
            returns,
            lifting,
            lifted: BTreeMap::new(),
            work: vec![(body, sentinel)],
        };
        let mut seen = BTreeSet::new();
        while let Some((node, current)) = walk.work.pop() {
            if !seen.insert(node) {
                continue;
            }
            let owned = self.module.node(node).unwrap().clone();
            self.step(node, owned, current, &mut walk);
        }

        // The lifted continuations are bound nowhere now, and the rewrite read their arity until it was done.
        for continuation in walk.lifted.into_keys() {
            self.module.remove_continuation(continuation);
        }
    }

    /// The continuations of the twin's body that must become functions: each one a call that may close the cycle resumes, since the heap hands it on as a closure, and each one a function's body reaches from inside it while it is bound outside, since a function jumps to no continuation but its own. Everything else stays a continuation, a loop's among them.
    fn liftings(&self, body: NodeId, returned: ContinuationId) -> BTreeSet<ContinuationId> {
        let mut lifting = BTreeSet::new();
        loop {
            let before = lifting.len();
            // Where each continuation is bound and every node is: the twin's own body, or the lifted continuation whose body holds it.
            let mut bound_in: BTreeMap<ContinuationId, Option<ContinuationId>> = BTreeMap::new();
            let mut reached: Vec<(Option<ContinuationId>, ContinuationId)> = Vec::new();
            let mut work = vec![(body, None)];
            while let Some((node, region)) = work.pop() {
                match self.module.node(node).unwrap() {
                    Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => {
                        work.push((*next, region));
                    }
                    Node::LetFun { body, .. } => work.push((*body, region)),
                    Node::LetCont {
                        continuations,
                        body,
                    } => {
                        for &continuation in continuations {
                            bound_in.insert(continuation, region);
                            let inner = match lifting.contains(&continuation) {
                                true => Some(continuation),
                                false => region,
                            };
                            work.push((
                                self.module.continuation(continuation).unwrap().body,
                                inner,
                            ));
                        }
                        work.push((*body, region));
                    }
                    terminator => {
                        if let Some((call, return_to)) = Call::of(terminator)
                            && return_to != returned
                            && self.closes(call.reach(node))
                        {
                            lifting.insert(return_to);
                        }
                        reached.extend(
                            resumed(terminator)
                                .into_iter()
                                .filter(|&target| target != returned)
                                .map(|target| (region, target)),
                        );
                    }
                }
            }
            for (region, target) in reached {
                if bound_in.get(&target).is_some_and(|&bound| bound != region) {
                    lifting.insert(target);
                }
            }
            if lifting.len() == before {
                return lifting;
            }
        }
    }

    /// Lower `node`, standing at `id` of the twin's body in the function whose return is `current`. A binding goes on to what it binds over, and a group of continuations binds those [`Walk::lifting`] holds as functions. A terminator is rewritten in place: a jump to a lifted continuation calls its function, a return calls `k`, a call that may close a cycle goes to the heap, anything resuming a lifted continuation or the return resumes a thin one that does either, and anything else stays as it is.
    fn step(&mut self, id: NodeId, node: Node, current: ContinuationId, walk: &mut Walk) {
        let rewritten = match node {
            Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => {
                walk.work.push((next, current));
                return;
            }
            Node::LetFun { body, .. } => {
                walk.work.push((body, current));
                return;
            }
            Node::LetCont {
                continuations,
                body,
            } => {
                let (lift, keep): (Vec<ContinuationId>, Vec<ContinuationId>) = continuations
                    .iter()
                    .partition(|continuation| walk.lifting.contains(continuation));
                for &kept in &keep {
                    walk.work
                        .push((self.module.continuation(kept).unwrap().body, current));
                }
                walk.work.push((body, current));
                if lift.is_empty() {
                    return;
                }
                let functions = lift
                    .iter()
                    .map(|&lifting| {
                        let continuation = self.module.continuation(lifting).unwrap().clone();
                        let return_cont = self.module.reserve_continuation();
                        let function = self.module.add_function(Function {
                            lineage: continuation.lineage,
                            debug_name: Some(heap_named(continuation.debug_name.as_deref())),
                            params: continuation.params.clone(),
                            return_cont,
                            body: continuation.body,
                            droppable: Droppable::Never,
                            terminates: false,
                        });
                        walk.lifted.insert(lifting, function);
                        walk.work.push((continuation.body, return_cont));
                        function
                    })
                    .collect();
                // A lifted function reaches no continuation bound beside it, so the ones kept are bound inside the group, where the body and they themselves call the functions.
                let body = match keep.is_empty() {
                    true => body,
                    false => self.module.add_node(Node::LetCont {
                        continuations: keep,
                        body,
                    }),
                };
                Node::LetFun { functions, body }
            }
            Node::ApplyCont(Edge { target, args }) => walk.to(target, args, current),
            Node::Switch {
                scrutinee,
                cases,
                default,
            } => {
                let mut thins = Vec::new();
                let mut thin_edge = |edge: Edge| {
                    if !walk.moved(edge.target) {
                        return edge;
                    }
                    let params: Vec<ValueId> = edge
                        .args
                        .iter()
                        .map(|_| self.module.add_value(None))
                        .collect();
                    let body = self.module.add_node(walk.to(
                        edge.target,
                        params.iter().copied().map(Atom::Value).collect(),
                        current,
                    ));
                    let thin = self.module.add_continuation(Continuation {
                        lineage: None,
                        debug_name: None,
                        params,
                        body,
                        terminates: false,
                    });
                    thins.push(thin);
                    Edge {
                        target: thin,
                        args: edge.args,
                    }
                };
                let cases = cases
                    .into_iter()
                    .map(|(tag, edge)| (tag, thin_edge(edge)))
                    .collect();
                let default = default.map(&mut thin_edge);
                let switch = Node::Switch {
                    scrutinee,
                    cases,
                    default,
                };
                match thins.is_empty() {
                    true => switch,
                    false => Node::LetCont {
                        continuations: thins,
                        body: self.module.add_node(switch),
                    },
                }
            }
            Node::ApplyFun {
                callee,
                args,
                return_to,
            } => self.call(id, Call::applying(callee, args), return_to, current, walk),
            Node::Intrinsic {
                op: IntrinsicCall::ListMap,
                args,
                return_to,
            } => self.call(id, Call::mapping(args), return_to, current, walk),
            Node::Foreign { return_to, .. }
            | Node::Cell { return_to, .. }
            | Node::Box { return_to, .. }
            | Node::Intrinsic { return_to, .. }
                if !walk.moved(return_to) =>
            {
                node
            }
            Node::Foreign {
                ref function,
                return_to,
                ..
            } => {
                let arity = function.signature().imported_results().len();
                self.thin(id, node, return_to, arity, walk, current)
            }
            Node::Cell { op, return_to, .. } => {
                self.thin(id, node, return_to, op.result_arity(), walk, current)
            }
            Node::Box { op, return_to, .. } => {
                self.thin(id, node, return_to, op.result_arity(), walk, current)
            }
            Node::Intrinsic { return_to, .. } => self.thin(id, node, return_to, 1, walk, current),
            other @ (Node::Halt { .. } | Node::Panic(_) | Node::Unreachable) => other,
        };
        self.module.set_node(id, rewritten);
    }

    /// The call at `id`, which resumes `return_to`, rewritten as [`Twin::step`] rewrites a terminator.
    fn call(
        &mut self,
        id: NodeId,
        call: Call,
        return_to: ContinuationId,
        current: ContinuationId,
        walk: &Walk,
    ) -> Node {
        let reach = call.reach(id);
        let tail = return_to == walk.returned;
        // A tail call hands its own continuation on wherever what it may reach has a twin; any other call goes to the heap where it may close the cycle through this twin's original, handing on the rest of the body as the function its continuation was lifted to.
        let heap = match (tail, reach) {
            (true, Reach::Known(callee)) => self.twins.contains_key(&callee),
            (true, _) => self
                .cycles
                .reached(reach)
                .into_iter()
                .any(|callee| self.twins.contains_key(&callee)),
            (false, _) => self.closes(reach),
        };
        if heap {
            let then = match tail {
                true => Atom::Value(walk.k),
                false => Atom::Fun(walk.lifted[&return_to]),
            };
            return on_heap(self.module, call, self.twins, then, current);
        }
        let arity = match (&call, tail) {
            (_, true) => walk.returns,
            (Call::Map { .. }, false) => 1,
            (_, false) => self
                .module
                .continuation(return_to)
                .expect("a call that is no tail call resumes a live continuation")
                .params
                .len(),
        };
        let node = call.resuming(return_to);
        if !walk.moved(return_to) {
            return node;
        }
        self.thin(id, node, return_to, arity, walk, current)
    }

    /// `node`, which resumes `return_to` with `arity` values, made to resume a thin continuation instead that hands them where [`Walk::to`] sends `return_to`'s from the function whose return is `current`.
    fn thin(
        &mut self,
        id: NodeId,
        node: Node,
        return_to: ContinuationId,
        arity: usize,
        walk: &Walk,
        current: ContinuationId,
    ) -> Node {
        let params: Vec<ValueId> = (0..arity).map(|_| self.module.add_value(None)).collect();
        let body = self.module.add_node(walk.to(
            return_to,
            params.iter().copied().map(Atom::Value).collect(),
            current,
        ));
        let thin = self.module.add_continuation(Continuation {
            lineage: None,
            debug_name: None,
            params,
            body,
            terminates: false,
        });
        let body = self.module.add_node(resuming(node, thin));
        self.moved.push((id, body));
        Node::LetCont {
            continuations: vec![thin],
            body,
        }
    }
}

/// Every continuation the terminator `node` transfers to: what it jumps to, each edge of a switch, or what a call or an operation resumes.
fn resumed(node: &Node) -> Vec<ContinuationId> {
    match node {
        Node::ApplyCont(edge) => vec![edge.target],
        Node::Switch { cases, default, .. } => cases
            .values()
            .chain(default)
            .map(|edge| edge.target)
            .collect(),
        Node::ApplyFun { return_to, .. }
        | Node::Foreign { return_to, .. }
        | Node::Cell { return_to, .. }
        | Node::Box { return_to, .. }
        | Node::Intrinsic { return_to, .. } => vec![*return_to],
        Node::Halt { .. }
        | Node::Panic(_)
        | Node::Unreachable
        | Node::LetValue { .. }
        | Node::LetIntrinsic { .. }
        | Node::LetFun { .. }
        | Node::LetCont { .. } => Vec::new(),
    }
}

/// `node`, a call or an operation, resuming `to` in place of its own continuation.
fn resuming(node: Node, to: ContinuationId) -> Node {
    match node {
        Node::ApplyFun { callee, args, .. } => Node::ApplyFun {
            callee,
            args,
            return_to: to,
        },
        Node::Foreign { function, args, .. } => Node::Foreign {
            function,
            args,
            return_to: to,
        },
        Node::Cell { op, args, .. } => Node::Cell {
            op,
            args,
            return_to: to,
        },
        Node::Box { op, args, .. } => Node::Box {
            op,
            args,
            return_to: to,
        },
        Node::Intrinsic { op, args, .. } => Node::Intrinsic {
            op,
            args,
            return_to: to,
        },
        other => other,
    }
}

/// What runs `call` on the heap, handing its answer to `then` and resuming `to`: the callee's twin, the closure's heap entry, or a map's loop.
fn on_heap(
    module: &mut Module,
    call: Call,
    twins: &BTreeMap<FunctionId, FunctionId>,
    then: Atom,
    to: ContinuationId,
) -> Node {
    match call {
        Call::Known { callee, mut args } => {
            args.push(then);
            Node::ApplyFun {
                callee: Callee::Known(twins[&callee]),
                args,
                return_to: to,
            }
        }
        Call::Closure { closure, args } => Node::Intrinsic {
            op: IntrinsicCall::HeapApply,
            args: std::iter::once(Atom::Value(closure))
                .chain(args)
                .chain([then])
                .collect(),
            return_to: to,
        },
        Call::Map { list, mapper } => heap_map(module, list, mapper, then, to),
    }
}

/// A list map run on the heap: a loop over the list's positions handing each element to the mapper's heap entry, the rest of the loop as its continuation, and the mapped list to `then` once every element is mapped. The loop resumes `to`.
fn heap_map(module: &mut Module, list: Atom, mapper: Atom, then: Atom, to: ContinuationId) -> Node {
    let looping = module.reserve_function();
    let position = module.add_value(Some("position".to_string()));
    let mapped = module.add_value(Some("mapped".to_string()));
    let k = module.add_value(Some("k".to_string()));
    let returned = module.reserve_continuation();

    // Past the last element: the mapped list, to the continuation.
    let done_body = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(k),
        args: vec![Atom::Value(mapped)],
        return_to: returned,
    });
    let done = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: Vec::new(),
        body: done_body,
        terminates: false,
    });

    // At an element: its image, to a closure that appends it and loops on.
    let image = module.add_value(None);
    let longer = module.add_value(None);
    let next = module.add_value(None);
    let resumed = module.reserve_continuation();
    let again = module.add_node(Node::ApplyFun {
        callee: Callee::Known(looping),
        args: vec![Atom::Value(next), Atom::Value(longer), Atom::Value(k)],
        return_to: resumed,
    });
    let step = module.add_node(Node::LetIntrinsic {
        result: next,
        op: Intrinsic::NatAdd,
        args: vec![
            Atom::Value(position),
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
        ],
        next: again,
    });
    let append = module.add_node(Node::LetIntrinsic {
        result: longer,
        op: Intrinsic::ListAppend,
        args: vec![Atom::Value(mapped), Atom::Value(image)],
        next: step,
    });
    let resume = module.add_function(Function {
        lineage: None,
        debug_name: Some(heap_named(Some("map/resume"))),
        params: vec![image],
        return_cont: resumed,
        body: append,
        droppable: Droppable::Never,
        terminates: false,
    });
    let element = module.add_value(None);
    let apply = module.add_node(Node::Intrinsic {
        op: IntrinsicCall::HeapApply,
        args: vec![mapper, Atom::Value(element), Atom::Fun(resume)],
        return_to: returned,
    });
    let bound = module.add_node(Node::LetFun {
        functions: vec![resume],
        body: apply,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: element,
        op: Intrinsic::ListGet,
        args: vec![list.clone(), Atom::Value(position)],
        next: bound,
    });
    let more = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: Vec::new(),
        body: read,
        terminates: false,
    });

    let length = module.add_value(None);
    let below = module.add_value(None);
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(below),
        cases: BTreeMap::from([(
            1,
            Edge {
                target: more,
                args: Vec::new(),
            },
        )]),
        default: Some(Edge {
            target: done,
            args: Vec::new(),
        }),
    });
    let branch = module.add_node(Node::LetCont {
        continuations: vec![more, done],
        body: switch,
    });
    let compare = module.add_node(Node::LetIntrinsic {
        result: below,
        op: Intrinsic::NatLt,
        args: vec![Atom::Value(position), Atom::Value(length)],
        next: branch,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: length,
        op: Intrinsic::ListLen,
        args: vec![list],
        next: compare,
    });
    module.define_function(
        looping,
        Function {
            lineage: None,
            debug_name: Some(heap_named(Some("map"))),
            params: vec![position, mapped, k],
            return_cont: returned,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let empty = module.add_value(None);
    let start = module.add_node(Node::ApplyFun {
        callee: Callee::Known(looping),
        args: vec![
            Atom::Literal(Literal::Nat(Natural::zero())),
            Atom::Value(empty),
            then,
        ],
        return_to: to,
    });
    let start = module.add_node(Node::LetValue {
        result: empty,
        value: ValueExpr::List(Vec::new()),
        next: start,
    });
    Node::LetFun {
        functions: vec![looping],
        body: start,
    }
}

/// The continuation closure a native call hands a twin, and the continuation the call resumes: the closure answers its `returns` values as the one value a closure answers, a tuple of them unless there is one, and the continuation takes that tuple apart into `return_to`.
fn handing_back(
    module: &mut Module,
    return_to: ContinuationId,
    returns: usize,
) -> (FunctionId, ContinuationId) {
    let params: Vec<ValueId> = (0..returns).map(|_| module.add_value(None)).collect();
    let return_cont = module.reserve_continuation();
    let body = match returns {
        1 => module.add_node(Node::ApplyCont(Edge {
            target: return_cont,
            args: vec![Atom::Value(params[0])],
        })),
        _ => {
            let packed = module.add_value(None);
            let answer = module.add_node(Node::ApplyCont(Edge {
                target: return_cont,
                args: vec![Atom::Value(packed)],
            }));
            module.add_node(Node::LetValue {
                result: packed,
                value: ValueExpr::Tuple(params.iter().copied().map(Atom::Value).collect()),
                next: answer,
            })
        }
    };
    let handed = module.add_function(Function {
        lineage: None,
        debug_name: Some(heap_named(Some("answer"))),
        params,
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates: false,
    });
    if returns == 1 {
        return (handed, return_to);
    }

    let packed = module.add_value(None);
    let fields: Vec<ValueId> = (0..returns).map(|_| module.add_value(None)).collect();
    let mut next = module.add_node(Node::ApplyCont(Edge {
        target: return_to,
        args: fields.iter().copied().map(Atom::Value).collect(),
    }));
    for (index, field) in fields.iter().enumerate().rev() {
        next = module.add_node(Node::LetIntrinsic {
            result: *field,
            op: Intrinsic::TupleGet(index),
            args: vec![Atom::Value(packed)],
            next,
        });
    }
    let unpacked = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![packed],
        body: next,
        terminates: false,
    });
    (handed, unpacked)
}
