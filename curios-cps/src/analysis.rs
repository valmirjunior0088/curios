use {
    super::{
        Atom, Callee, ContinuationId, Edge, FunctionId, InScope, Knowledge, KnownCall, Module,
        Node, NodeId, Solver, ValueExpr, ValueId, atoms, invariant_fixpoint, merge_inputs,
        record_known_literals, scc_invariant_knowns,
    },
    std::{
        cell::OnceCell,
        collections::{BTreeMap, BTreeSet},
    },
};

#[derive(Default)]
pub struct CallAnalysis {
    /// Each live function's known calls, as the walk read each call's node.
    pub call_sites: BTreeMap<FunctionId, Vec<KnownCall>>,
    pub call_graph: BTreeMap<FunctionId, BTreeSet<FunctionId>>,
    /// The function whose body holds each known call and each `LetFun`: the nodes contification, the inliner, the frame bound and the scopes ask the owner of, and no other.
    pub node_owners: BTreeMap<NodeId, FunctionId>,
    pub escaping: BTreeSet<FunctionId>,
    /// On a cycle of the call graph closed under definition — a callee inherits the calls of every function nested within it — which is the inliner's question, and the specializer's of a component no member calls directly (`eligible_sccs`): see `analyze_calls`.
    pub recursive: BTreeSet<FunctionId>,
    pub sccs: SccAnalysis,
}
/// Strongly-connected components of a graph, the known-callee call graph's by default, computed at an explicit phase boundary. `SccId` is a dense index into `members`; each component lists its nodes in their order.
pub type SccId = usize;
pub struct SccAnalysis<K = FunctionId> {
    pub component_of: BTreeMap<K, SccId>,
    pub members: Vec<Vec<K>>,
}

impl<K> Default for SccAnalysis<K> {
    fn default() -> Self {
        Self {
            component_of: BTreeMap::new(),
            members: Vec::new(),
        }
    }
}

/// Deterministic iterative Tarjan over `call_graph`. Uses an explicit frame stack rather than recursion so it stays within the default test-thread stack on deep call graphs. Components are numbered in the order their roots pop, and members are sorted, so the output is a pure function of the graph.
pub fn analyze_sccs<K: Ord + Copy>(call_graph: &BTreeMap<K, BTreeSet<K>>) -> SccAnalysis<K> {
    let mut analysis = SccAnalysis::default();
    let mut index_of: BTreeMap<K, u32> = BTreeMap::new();
    let mut lowlink: BTreeMap<K, u32> = BTreeMap::new();
    let mut on_stack: BTreeSet<K> = BTreeSet::new();
    let mut stack: Vec<K> = Vec::new();
    let mut next_index: u32 = 0;

    let successors = |function: K| -> Vec<K> {
        call_graph
            .get(&function)
            .map(|edges| edges.iter().copied().collect())
            .unwrap_or_default()
    };

    for &root in call_graph.keys() {
        if index_of.contains_key(&root) {
            continue;
        }
        index_of.insert(root, next_index);
        lowlink.insert(root, next_index);
        next_index += 1;
        stack.push(root);
        on_stack.insert(root);
        let mut work: Vec<(K, Vec<K>, usize)> = vec![(root, successors(root), 0)];

        while let Some(&(node, _, _)) = work.last() {
            let position = work.last().unwrap().2;
            if position < work.last().unwrap().1.len() {
                let successor = work.last().unwrap().1[position];
                work.last_mut().unwrap().2 += 1;
                let visited = index_of.contains_key(&successor);
                if !visited {
                    index_of.insert(successor, next_index);
                    lowlink.insert(successor, next_index);
                    next_index += 1;
                    stack.push(successor);
                    on_stack.insert(successor);
                    let edges = successors(successor);
                    work.push((successor, edges, 0));
                } else if on_stack.contains(&successor) {
                    let reached = index_of[&successor];
                    let link = lowlink.get_mut(&node).unwrap();
                    *link = (*link).min(reached);
                }
            } else {
                work.pop();
                if lowlink[&node] == index_of[&node] {
                    let mut component = Vec::new();
                    loop {
                        let popped = stack.pop().unwrap();
                        on_stack.remove(&popped);
                        component.push(popped);
                        if popped == node {
                            break;
                        }
                    }
                    component.sort();
                    let id = analysis.members.len();
                    for &function in &component {
                        analysis.component_of.insert(function, id);
                    }
                    analysis.members.push(component);
                }
                if let Some(&(parent, _, _)) = work.last() {
                    let child = lowlink[&node];
                    let link = lowlink.get_mut(&parent).unwrap();
                    *link = (*link).min(child);
                }
            }
        }
    }
    analysis
}
/// A node of the graph the recursion verdict is read on ([`analyze_calls`]): a function, or the definitions it heads — itself and every function defined within it, transitively.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Within {
    Function(FunctionId),
    Definitions(FunctionId),
}

/// The functions the body of some live function names as a value: [`CallAnalysis::escaping`] alone, read off the same owning bodies, for a reader that asks the analysis nothing else. A node no live function's body reaches, one a round left orphaned, names nothing here as it names nothing there, where [`Module::escaping_functions`] reads every node of the arena.
pub fn escaping_in_bodies(module: &Module) -> BTreeSet<FunctionId> {
    module
        .function_ids()
        .flat_map(|owner| function_nodes(module, owner))
        .flat_map(|node| named_functions(module.node(node).unwrap()))
        .collect()
}

/// The functions `node` names as a value.
fn named_functions(node: &Node) -> impl Iterator<Item = FunctionId> + '_ {
    atoms(node).into_iter().filter_map(|atom| match atom {
        Atom::Fun(function) => Some(*function),
        _ => None,
    })
}

pub fn analyze_calls(module: &Module) -> CallAnalysis {
    let mut analysis = CallAnalysis::default();
    for (function, _) in module.live_functions() {
        analysis.call_sites.entry(function).or_default();
        analysis.call_graph.entry(function).or_default();
    }

    // The function references each body names, collected beside `escaping` off the same atoms, and which bodies hold a closure callee at all. The recursion verdict below needs both; the body-only `call_graph` must carry neither, since a reference is not a call site.
    let mut named_in: BTreeMap<FunctionId, BTreeSet<FunctionId>> = BTreeMap::new();
    let mut applies_a_closure: BTreeSet<FunctionId> = BTreeSet::new();
    for owner in module.function_ids().collect::<Vec<_>>() {
        for node_id in function_nodes(module, owner) {
            let node = module.node(node_id).unwrap();
            match node {
                Node::ApplyFun {
                    callee: Callee::Known(callee),
                    args,
                    return_to,
                } => {
                    analysis.node_owners.insert(node_id, owner);
                    analysis
                        .call_sites
                        .entry(*callee)
                        .or_default()
                        .push(KnownCall {
                            id: node_id,
                            callee: *callee,
                            args: args.clone(),
                            return_to: *return_to,
                        });
                    analysis
                        .call_graph
                        .entry(owner)
                        .or_default()
                        .insert(*callee);
                }
                Node::ApplyFun {
                    callee: Callee::Closure(_),
                    ..
                } => {
                    applies_a_closure.insert(owner);
                }
                Node::LetFun { .. } => {
                    analysis.node_owners.insert(node_id, owner);
                }
                _ => {}
            }
            for function in named_functions(node) {
                analysis.escaping.insert(function);
                named_in.entry(owner).or_default().insert(function);
            }
        }
    }

    // A function is recursive, for the inliner, when it lies on a cycle of what an inline *copies*. A callee's extent carries every function defined lexically within it (`CopyPlan`), so a call one of those makes is reproduced by each copy as surely as a call the callee's own body makes — and a copy that reaches back to the caller is a call the next sweep meets again, with nothing but the size limits to end it. That is how a by-need knot's forcing function, its initializer and the closure the initializer builds — three small functions, none calling itself, each reaching the next through a call or a definition — would inline one another without bound. So the verdict is taken over the call graph closed under definition: an owner inherits the calls of every function nested within it, transitively.
    //
    // A body that *names* a function can reach it the same way, and this is the second half of the closure rather than a separate rule. `map_atom` carries a `Atom::Fun` through a copy unchanged, and substituting one into a closure callee is what turns it into a known call, so a reference such a body reproduces is a call it reproduces. Without that edge two functions handing each other's reference back and forth are a knot the verdict cannot see: `a(p) = p(b)` and `b(q) = q(a)`, called as `a(b)`, oscillate with period four under the sweep — each round devirtualizes to the other, neither ever closes a cycle of `Known` callees, the node count never moves, and so no size limit ever applies.
    //
    // The edge is conditional on the naming body *applying* a closure, because that is precisely what the rewrite needs: `map_callee` turns a reference into a call only where a substituted parameter stood in a `Callee::Closure`. A body that merely hands a reference onward — an initializer returning the closure it built, which is the shape beside this one — cannot devirtualize anything, and reading its reference as a call would make the closure it defines recursive on a cycle no inline can travel.
    //
    // The body-only graph and its components stay what specialization and contification read, since to them a nested closure is a function of its own, and folding it into its definer's component would let an escaping closure disqualify a component it merely sits in. That is why the reference edges are seeded into `reaches` alone and never into `call_graph`.
    let mut nested_in: BTreeMap<FunctionId, Vec<FunctionId>> = BTreeMap::new();
    for (&node_id, &owner) in &analysis.node_owners {
        if let Some(Node::LetFun { functions, .. }) = module.node(node_id) {
            nested_in
                .entry(owner)
                .or_default()
                .extend(functions.iter().copied());
        }
    }
    //
    // The closed graph is read without being built. Closed outright, an owner holds the calls of every function nested in it, which is the square of a nesting in size. Instead the definitions a function heads are a node of their own ([`Within`]): the function reaches them, and they reach what each function defined among them calls or names and the definitions nested in them. A path from a function through its definitions to a callee is an edge of the closed graph and nothing else is, so a function lies on a cycle of the closed graph exactly where it lies on a cycle here, and a self-edge of the closed graph is a cycle of two nodes.
    let mut reaches: BTreeMap<Within, BTreeSet<Within>> = module
        .function_ids()
        .map(|function| {
            (
                Within::Function(function),
                BTreeSet::from([Within::Definitions(function)]),
            )
        })
        .collect();
    for (owner, callees) in &analysis.call_graph {
        reaches
            .entry(Within::Definitions(*owner))
            .or_default()
            .extend(callees.iter().copied().map(Within::Function));
    }
    for (owner, referenced) in &named_in {
        if applies_a_closure.contains(owner) {
            reaches
                .entry(Within::Definitions(*owner))
                .or_default()
                .extend(referenced.iter().copied().map(Within::Function));
        }
    }
    for (owner, nested) in &nested_in {
        reaches
            .entry(Within::Definitions(*owner))
            .or_default()
            .extend(nested.iter().copied().map(Within::Definitions));
    }
    let closed_sccs = analyze_sccs(&reaches);
    for (node, &component) in &closed_sccs.component_of {
        if let Within::Function(function) = node
            && closed_sccs.members[component].len() > 1
        {
            analysis.recursive.insert(*function);
        }
    }
    analysis.sccs = analyze_sccs(&analysis.call_graph);
    analysis
}

/// The functions a body may name, each function's and each continuation's, and the values a continuation's may, read off the one walk `verify_lexical_scopes` performs rather than restated here: what a pass that forwards a function reference or a value into a body asks, known-value propagation and component specialization alone, so it is built where one of them first meets a function a call hands or a value a loop is handed, and by no other reader of the call analysis.
#[derive(Default)]
pub struct Scopes {
    /// Each function's: its own `LetFun` group, every group enclosing it, and every group bound before it along the chain from the entry. Where the walk does not reach a live function, the entry is the owner-chain subset instead, which refuses more than the rule does and never less.
    pub functions: BTreeMap<FunctionId, InScope<FunctionId>>,
    /// Each continuation's: those in scope where its `LetCont` binds it. A continuation the walk does not reach is absent.
    pub continuations: BTreeMap<ContinuationId, InScope<FunctionId>>,
    /// The values each continuation's body may name from outside it: those in scope where its `LetCont` binds it. A continuation the walk does not reach is absent.
    pub continuation_values: BTreeMap<ContinuationId, InScope<ValueId>>,
}

impl Scopes {
    /// `module`'s scopes, a function the walk does not reach placed by the owners `calls` read.
    pub fn of(module: &Module, calls: &CallAnalysis) -> Self {
        // Reading a function's scope off the `LetFun` nodes alone — a member's own group, then everything its owner's group holds, up to the entry — would miss the third of the three things `scope_step` admits: a group bound *earlier along the same body chain*. Every group the lowering emits is a singleton, so that is precisely a body's siblings, which is nearly every function reference a program makes.
        let mut scopes = module.scope_walk();

        // A function the walk did not reach keeps the owner-chain answer, which is a subset of what it may name. This runs mid-round, where the module is transiently unscoped by design, so a walk from the entry can miss a live function; and the set is read to *refuse* a forward, so answering with less than the truth costs an optimization where answering with more would forward a reference the body cannot legally name.
        let mut group_of: BTreeMap<FunctionId, (FunctionId, Vec<FunctionId>)> = BTreeMap::new();
        for (&node_id, &owner) in &calls.node_owners {
            if let Some(Node::LetFun {
                functions: members, ..
            }) = module.node(node_id)
            {
                for &member in members {
                    group_of.insert(member, (owner, members.clone()));
                }
            }
        }
        for function in module.function_ids() {
            if scopes.functions.contains_key(&function) {
                continue;
            }
            let mut scope = InScope::default();
            let mut visited = BTreeSet::new();
            let mut current = function;
            while visited.insert(current) {
                match group_of.get(&current) {
                    Some((owner, members)) => {
                        scope.extend(members.iter().copied());
                        current = *owner;
                    }
                    None => {
                        scope.insert(current);
                        break;
                    }
                }
            }
            scopes.functions.insert(function, scope);
        }
        scopes
    }
}

/// The functions that hand their results back alike. A call whose return continuation is its function's own sentinel lowers to `return_call`, which requires the callee's results to match the caller's exactly, and agreement is symmetric: a function is decided together with everything it tail-calls and with everything that tail-calls it, however the edges point, so the classes are the undirected connected components of the tail-call graph.
///
/// **A class whose results something else fixes is fixed.** A member ending in a tail call through a closure returns at the closure type's one uniform result; one ending in a tail foreign call, cell or box operation or call-shaped intrinsic falls through to the return with what that operation produces; the entry answers the host, and is pinned explicitly because, having no call sites of its own, it would otherwise inherit a class's decision through a tail call; and an escaping member is reached by its closure wrapper's tail call at the shared `clsr/{arity}` type. Nothing deciding a result may re-key such a class.
pub struct TailClasses {
    /// Each class's members in `FunctionId` order, the classes in the order their first member is met.
    pub members: Vec<Vec<FunctionId>>,
    /// The class each live function belongs to.
    pub class_of: BTreeMap<FunctionId, usize>,
    /// The classes whose results something outside their own return edges fixes.
    pub fixed: BTreeSet<usize>,
}

impl TailClasses {
    /// The tail-call classes of `module`'s live functions, a class holding a member of `escaping` among the fixed.
    pub fn of(module: &Module, escaping: &BTreeSet<FunctionId>) -> Self {
        let mut tail_calls = BTreeMap::<FunctionId, BTreeSet<FunctionId>>::new();
        let mut fixing = BTreeSet::<FunctionId>::new();

        for owner in module.function_ids().collect::<Vec<_>>() {
            let sentinel = module.function(owner).unwrap().return_cont;
            tail_calls.entry(owner).or_default();
            if module.entry() == Some(owner) || escaping.contains(&owner) {
                fixing.insert(owner);
            }

            for node_id in function_nodes(module, owner) {
                match module.node(node_id).unwrap() {
                    Node::ApplyFun {
                        callee: Callee::Known(callee),
                        return_to,
                        ..
                    } if *return_to == sentinel => {
                        tail_calls.entry(owner).or_default().insert(*callee);
                        tail_calls.entry(*callee).or_default().insert(owner);
                    }
                    Node::ApplyFun {
                        callee: Callee::Closure(_),
                        return_to,
                        ..
                    }
                    | Node::Foreign { return_to, .. }
                    | Node::Cell { return_to, .. }
                    | Node::Box { return_to, .. }
                    | Node::Intrinsic { return_to, .. }
                        if *return_to == sentinel =>
                    {
                        fixing.insert(owner);
                    }
                    _ => {}
                }
            }
        }

        let members = components(&tail_calls);
        let class_of = members
            .iter()
            .enumerate()
            .flat_map(|(class, members)| members.iter().map(move |&member| (member, class)))
            .collect();
        let fixed = members
            .iter()
            .enumerate()
            .filter(|(_, members)| members.iter().any(|member| fixing.contains(member)))
            .map(|(class, _)| class)
            .collect();

        Self {
            members,
            class_of,
            fixed,
        }
    }
}

/// The connected components of an undirected graph given as its adjacency, each listed in `FunctionId` order.
fn components(edges: &BTreeMap<FunctionId, BTreeSet<FunctionId>>) -> Vec<Vec<FunctionId>> {
    let mut seen = BTreeSet::new();
    let mut output = Vec::new();

    for &root in edges.keys() {
        if !seen.insert(root) {
            continue;
        }
        let mut members = vec![root];
        let mut work = vec![root];
        while let Some(function) = work.pop() {
            for &next in edges.get(&function).into_iter().flatten() {
                if seen.insert(next) {
                    members.push(next);
                    work.push(next);
                }
            }
        }
        members.sort();
        output.push(members);
    }
    output
}

/// The edges of `node` that transfer to `sentinel` — a function's returns, whether it jumps to one or switches into several.
pub fn return_edges(node: &Node, sentinel: ContinuationId) -> Vec<&Edge> {
    let edges: Vec<&Edge> = match node {
        Node::ApplyCont(edge) => vec![edge],
        Node::Switch { cases, default, .. } => cases.values().chain(default.as_ref()).collect(),
        _ => vec![],
    };
    edges
        .into_iter()
        .filter(|edge| edge.target == sentinel)
        .collect()
}

/// What transfers into each continuation: the known function whose call resumes there, or `None` for an entry that is anything else — a call through a closure, an operation delivering its result, a jump.
///
/// Read by every pass that changes what a continuation's parameter holds, because the change is right only where it is right for every entry. `split_returns` widens a resume to several results only when each entry is a call it rewrites, and `uncurry_returns` has a resume expect an applied answer rather than a closure on the same condition. Judging a resume by the one call being rewritten would miss the joins a `match` lowers to — one parser called, another jumped in as a closure — rewriting them for the call and feeding the jumped closure to code reading an answer.
pub fn continuation_entries(module: &Module) -> BTreeMap<ContinuationId, Vec<Option<FunctionId>>> {
    let mut output = BTreeMap::<ContinuationId, Vec<Option<FunctionId>>>::new();
    for (_, node) in module.live_nodes() {
        match node {
            Node::ApplyFun {
                callee, return_to, ..
            } => {
                let from = match callee {
                    Callee::Known(callee) => Some(*callee),
                    Callee::Closure(_) => None,
                };
                output.entry(*return_to).or_default().push(from);
            }
            Node::Foreign { return_to, .. }
            | Node::Cell { return_to, .. }
            | Node::Box { return_to, .. }
            | Node::Intrinsic { return_to, .. } => {
                output.entry(*return_to).or_default().push(None);
            }
            Node::ApplyCont(edge) => output.entry(edge.target).or_default().push(None),
            Node::Switch { cases, default, .. } => {
                for edge in cases.values().chain(default.as_ref()) {
                    output.entry(edge.target).or_default().push(None);
                }
            }
            _ => {}
        }
    }
    output
}

/// Every node in `function`'s own body, stopping at each nested function's boundary: [`nodes_from`] enters a `LetFun`'s body and not its members. That suits a caller asking about this body alone, and is wrong for one about to *remove* a binding, which must cover the whole region that loses it — a value referenced only inside a function defined within this one is not among what these nodes read.
pub fn function_nodes(module: &Module, function: FunctionId) -> Vec<NodeId> {
    nodes_from(module, module.function(function).unwrap().body)
}
/// The nodes `body` reaches, ascending. A body reaches each node once, as the verifier holds ([`Module::node_owners`]), so the walk keeps no record of where it has been and sorts what it met: a node met twice is answered once, and a walk meeting more nodes than the module holds, which only links that loop can make, walks again keeping its record.
pub fn nodes_from(module: &Module, body: NodeId) -> Vec<NodeId> {
    let bound = module.nodes().len();
    let mut found = Vec::new();
    let mut work = vec![body];
    while let Some(node_id) = work.pop() {
        if found.len() > bound {
            return nodes_from_recorded(module, body);
        }
        found.push(node_id);
        successors(module, node_id, &mut work);
    }
    found.sort_unstable();
    found.dedup();
    found
}

/// [`nodes_from`], recording each node it meets so that it meets none again.
fn nodes_from_recorded(module: &Module, body: NodeId) -> Vec<NodeId> {
    let mut found = BTreeSet::new();
    let mut work = vec![body];
    while let Some(node_id) = work.pop() {
        if found.insert(node_id) {
            successors(module, node_id, &mut work);
        }
    }
    found.into_iter().collect()
}

/// Queue on `work` the nodes `node_id` leads to within its body.
fn successors(module: &Module, node_id: NodeId, work: &mut Vec<NodeId>) {
    match module.node(node_id).unwrap() {
        Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => work.push(*next),
        Node::LetFun { body, .. } => work.push(*body),
        Node::LetCont {
            continuations,
            body,
        } => {
            work.push(*body);
            for continuation in continuations.iter().rev() {
                // Tolerate a tombstoned continuation: an inline sweep can leave a `LetCont` transiently referencing an inlined-away continuation until its sweep-ending prune. That continuation's body is dead, so skipping it is correct.
                if let Some(continuation) = module.continuation(*continuation) {
                    work.push(continuation.body);
                }
            }
        }
        Node::ApplyFun { .. }
        | Node::ApplyCont(_)
        | Node::Switch { .. }
        | Node::Foreign { .. }
        | Node::Cell { .. }
        | Node::Box { .. }
        | Node::Intrinsic { .. }
        | Node::Halt { .. }
        | Node::Panic(_)
        | Node::Unreachable => {}
    }
}
pub fn known_values(module: &Module) -> BTreeMap<ValueId, Atom> {
    let mut known = BTreeMap::new();

    for (_, node) in module.live_nodes() {
        if let Node::LetValue {
            result,
            value: ValueExpr::Literal(literal),
            ..
        } = node
        {
            known.insert(*result, Atom::Literal(literal.clone()));
        }
    }

    let analysis = module.calls();
    let recursive_functions = &analysis.recursive;
    // Read only where a call hands a function, so built only there.
    let scopes = OnceCell::new();

    let mut function_inputs = BTreeMap::<FunctionId, Vec<Knowledge>>::new();
    for (function, definition) in module.live_functions() {
        function_inputs.insert(function, vec![Knowledge::Unknown; definition.params.len()]);
    }

    for (_, node) in module.live_nodes() {
        if let Node::ApplyFun {
            callee: Callee::Known(function),
            args,
            ..
        } = node
            && let Some(inputs) = function_inputs.get_mut(function)
        {
            merge_inputs(inputs, Some(args));
        }

        for atom in atoms(node) {
            if let Atom::Fun(function) = atom
                && let Some(inputs) = function_inputs.get_mut(function)
            {
                merge_inputs(inputs, None);
            }
        }
    }

    for (function, inputs) in function_inputs {
        if recursive_functions.contains(&function) {
            continue;
        }
        let params = &module.function(function).unwrap().params;
        record_known_literals(params, &inputs, &mut known);
        // A function every call hands one function is substituted where its body may name it, so its call through the parameter becomes a known call, and a recursive callee it hands the parameter on to receives one function at every entry, which `scc_invariant_knowns` then substitutes.
        let scope = || {
            scopes
                .get_or_init(|| module.scopes())
                .functions
                .get(&function)
        };
        for (&param, input) in params.iter().zip(&inputs) {
            if let Knowledge::Known(Atom::Fun(passed)) = input
                && scope().is_some_and(|scope| scope.contains(passed))
            {
                known.insert(param, Atom::Fun(*passed));
            }
        }
    }

    // A continuation parameter is known the same way a function's is: every transfer hands it the same literal. Edges carry their arguments; an operation delivering into its `return_to` hands a runtime value, which is the `None` that forces `Conflict`. A join point whose every jump passes one tag — the clone `specialize_jump_patterns` or `split_parameters` leaves once the other tag's jumps are gone — keeps a switch on that parameter and the arm it can never take, and a read in that dead arm of a value minted in the live arm's vocabulary is exactly what `verify_rows` refuses once a later pass substitutes the construction into it.
    let mut continuation_inputs = BTreeMap::<ContinuationId, Vec<Knowledge>>::new();
    for (continuation, definition) in module.live_continuations() {
        continuation_inputs.insert(
            continuation,
            vec![Knowledge::Unknown; definition.params.len()],
        );
    }
    for (_, node) in module.live_nodes() {
        let mut edge = |edge: &Edge| {
            if let Some(inputs) = continuation_inputs.get_mut(&edge.target) {
                merge_inputs(inputs, Some(&edge.args));
            }
        };
        match node {
            Node::ApplyCont(target) => edge(target),
            Node::Switch { cases, default, .. } => {
                cases.values().chain(default.iter()).for_each(edge);
            }
            Node::ApplyFun { return_to, .. }
            | Node::Foreign { return_to, .. }
            | Node::Cell { return_to, .. }
            | Node::Box { return_to, .. }
            | Node::Intrinsic { return_to, .. } => {
                if let Some(inputs) = continuation_inputs.get_mut(return_to) {
                    merge_inputs(inputs, None);
                }
            }
            Node::LetValue { .. }
            | Node::LetIntrinsic { .. }
            | Node::LetFun { .. }
            | Node::LetCont { .. }
            | Node::Halt { .. }
            | Node::Panic(_)
            | Node::Unreachable => {}
        }
    }
    for (continuation, inputs) in continuation_inputs {
        let params = &module.continuation(continuation).unwrap().params;
        record_known_literals(params, &inputs, &mut known);
    }

    // A loop's parameter is forwarded by its own back edges, which the flat join above reads as a conflict, so a function or a value its entry hands it and every back edge passes on is recovered by the fixpoint the recursive members' parameters take below, over every transfer into a continuation: an edge hands its arguments, and an operation delivering into its `return_to` a value nothing sees, which is a conflict. A function or a value is taken from it where the continuation's body may name it, so a loop over a combinator a caller hands its step calls the step directly, and one handed a value it hands on unchanged reads that value where it is bound, as the trivial φ of Braun et al. is that value; what it finds of literals the flat join already answers where it may.
    let mut continuation_params = BTreeMap::<ContinuationId, Vec<ValueId>>::new();
    for (continuation, definition) in module.live_continuations() {
        continuation_params.insert(continuation, definition.params.clone());
    }
    let mut transfers = Vec::<(ContinuationId, Vec<Atom>)>::new();
    for (_, node) in module.live_nodes() {
        match node {
            Node::ApplyCont(edge) => transfers.push((edge.target, edge.args.clone())),
            Node::Switch { cases, default, .. } => transfers.extend(
                cases
                    .values()
                    .chain(default.iter())
                    .map(|edge| (edge.target, edge.args.clone())),
            ),
            Node::ApplyFun { return_to, .. }
            | Node::Foreign { return_to, .. }
            | Node::Cell { return_to, .. }
            | Node::Box { return_to, .. }
            | Node::Intrinsic { return_to, .. } => {
                if let Some(params) = continuation_params.get(return_to) {
                    transfers.push((*return_to, vec![Atom::Filler; params.len()]));
                }
            }
            _ => {}
        }
    }
    let owner_of_param = continuation_params
        .iter()
        .flat_map(|(continuation, params)| params.iter().map(move |param| (*param, *continuation)))
        .collect::<BTreeMap<_, _>>();
    for (param, knowledge) in invariant_fixpoint(&continuation_params, &transfers, &known) {
        let Knowledge::Known(atom) = knowledge else {
            continue;
        };
        let owner = owner_of_param[&param];
        let named = match &atom {
            Atom::Fun(passed) => scopes
                .get_or_init(|| module.scopes())
                .continuations
                .get(&owner)
                .is_some_and(|scope| scope.contains(passed)),
            Atom::Value(passed) => scopes
                .get_or_init(|| module.scopes())
                .continuation_values
                .get(&owner)
                .is_some_and(|scope| scope.contains(passed)),
            Atom::Literal(_) | Atom::Filler => false,
        };
        if named {
            known.insert(param, atom);
        }
    }

    // Recursive members are skipped above because a self-forwarded argument pollutes the flat per-call join. Recover their provably-invariant known parameters with a dedicated SCC fixpoint and fold them in.
    let invariant = scc_invariant_knowns(module, &analysis, &scopes, &known);
    known.extend(invariant);

    // Collapse deterministic substitution chains once at the phase boundary.
    let keys = known.keys().copied().collect::<Vec<_>>();
    for key in keys {
        let mut value = known[&key].clone();
        let mut seen = BTreeSet::new();
        while let Atom::Value(next) = value {
            if !seen.insert(next) {
                break;
            }
            let Some(replacement) = known.get(&next) else {
                break;
            };
            value = replacement.clone();
        }
        known.insert(key, value);
    }
    known
}
/// Resolve an argument atom to its lattice value: literals and function references are known; a value is a forwarded parameter of the fixpoint's domain (its current class), a caller constant (`known_literals`), or otherwise itself, one value from outside the domain every transfer that hands it agrees on, which a reader takes only where the receiving body may name it.
pub fn resolve_atom(
    atom: &Atom,
    class: &Solver<Knowledge>,
    known_literals: &BTreeMap<ValueId, Atom>,
) -> Knowledge {
    match atom {
        Atom::Literal(literal) => Knowledge::Known(Atom::Literal(literal.clone())),
        Atom::Fun(function) => Knowledge::Known(Atom::Fun(*function)),
        // A filler is unobservable rather than known: propagating it would substitute "no value" into a position that reads one.
        Atom::Filler => Knowledge::Conflict,
        Atom::Value(value) => {
            if let Some(knowledge) = class.fact(value) {
                knowledge.clone()
            } else if let Some(atom @ (Atom::Literal(_) | Atom::Fun(_))) = known_literals.get(value)
            {
                Knowledge::Known(atom.clone())
            } else {
                Knowledge::Known(Atom::Value(*value))
            }
        }
    }
}

#[cfg(test)]
mod tests;
