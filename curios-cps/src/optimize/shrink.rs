//! Shrinking reductions, taken to their normal form in one pass.
//!
//! Each rewrite here leaves the graph smaller and reads only the nodes around it: a binding nothing names is dropped, an intrinsic over literals is folded, a projection or a row test of a visible construction is answered, an identity law is applied, a switch on a literal takes its edge, a continuation with one jump is put in its place, a function with one call that names it nowhere else is moved into the call, and a continuation or a function nothing reaches is dropped with its body. What one exposes is another's occasion — a folded switch leaves its join one jump, the join put in place hands the next switch its construction — so each is reduced where it is exposed, before the pass ends, rather than by the optimizer's next round: a chain of n such links costs n reductions, where a round apiece would cost n walks of the module.
//!
//! **The census is the pass's own.** What names each value, jumps to each continuation, calls or names each function, binds each entity, and refers to each node is read once off the module where the pass begins, kept exact by every rewrite the pass makes, and dropped where it ends; no use information outlives the pass ([`Module`]'s rule). A rewrite that changes what a node refers to queues every entity whose count moved, and the node itself.
//!
//! **A rewrite pays for what it changes.** A substitution rewrites each site where it stands and moves only the substituted value's entry, so a construction of n operands that n continuations each hand one is not filed again at every one; and a group keeps naming a member the pass took out of it until the pass ends, when each such group is rewritten once, so a match of n arms dropped an arm at a time is not rewritten at every arm.
//!
//! A worked-through reference is Appel and Jim's imperative algorithm (*Shrinking lambda expressions in linear time*, JFP 1997), which reduces from a set of redexes instead of rounds of census and reduction; Benton, Kennedy, Lindley and Russo implement it in SML.NET (*Shrinking reductions in SML.NET*, 2004).

#[cfg(test)]
mod tests;

use {
    crate::{
        Atom, Callee, Continuation, ContinuationId, Droppable, Edge, FunctionId, Intrinsic, Kind,
        Literal, Module, Node, NodeId, RowId, ValueExpr, ValueId, atoms, collect_control_targets,
        droppable_result, eliminate_dead_bindings, evaluate, function_nodes, operands,
        visit_atoms_mut,
    },
    curios_num::{Integer, Natural},
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet, VecDeque},
};

/// Take out the work nothing reads, then reduce every shrinking redex in `module`, and every one a reduction exposes, answering whether anything changed.
///
/// A read of a filler ends its block, which is right only of a read in an arm no run takes. Work nothing reads may stand over a filler in code that runs, whichever pass wrote it, so it goes first ([`eliminate_dead_bindings`]), and no reduction brings the two together again.
pub fn shrink(module: &mut Module) -> bool {
    let cleared = profile!(
        "cps::eliminate_dead_bindings" => eliminate_dead_bindings(module)
    );
    let mut pass = Shrink::new(module);
    while let Some(redex) = pass.pending.pop() {
        match redex {
            Redex::Node(id) => pass.reduce_node(id),
            Redex::Value(value) => {
                if let Some(&definer) = pass.census.defined.get(&value) {
                    pass.reduce_node(definer);
                }
            }
            Redex::Continuation(continuation) => pass.reduce_continuation(continuation),
            Redex::Function(function) => pass.reduce_function(function),
        }
    }
    pass.finish();
    cleared | pass.changed
}

/// Something whose rewrite a count or a content change may have made possible.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Redex {
    Node(NodeId),
    Value(ValueId),
    Continuation(ContinuationId),
    Function(FunctionId),
}

/// The redexes to look at again, first in first out, each queued once at a time.
#[derive(Default)]
struct Pending {
    order: VecDeque<Redex>,
    queued: BTreeSet<Redex>,
}

impl Pending {
    fn push(&mut self, redex: Redex) {
        if self.queued.insert(redex) {
            self.order.push_back(redex);
        }
    }

    fn pop(&mut self) -> Option<Redex> {
        let redex = self.order.pop_front()?;
        self.queued.remove(&redex);
        Some(redex)
    }
}

/// What refers to a node: the node it follows, or the continuation or function whose body it is.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Referrer {
    Node(NodeId),
    Continuation(ContinuationId),
    Function(FunctionId),
}

/// Who refers to what, by node.
///
/// **A parameter is replaced where it is named.** A continuation's parameters are bound over its body and the functions nested in it, and a substitution walking that region whole walks every continuation nested inside it, so putting a nesting of n of them in place would cost its square. The sites a value is named at are what a substitution rewrites.
#[derive(Default)]
struct Census {
    /// The nodes naming each value: an operand, or a closure call's callee.
    uses: BTreeMap<ValueId, BTreeSet<NodeId>>,
    /// The nodes transferring to each continuation, a function's return sentinel among them.
    transfers: BTreeMap<ContinuationId, BTreeSet<NodeId>>,
    /// The nodes calling each function by name.
    calls: BTreeMap<FunctionId, BTreeSet<NodeId>>,
    /// The nodes naming each function as a value.
    names: BTreeMap<FunctionId, BTreeSet<NodeId>>,
    /// The node binding each value a node computes.
    defined: BTreeMap<ValueId, NodeId>,
    /// The `LetFun` binding each function.
    bound: BTreeMap<FunctionId, NodeId>,
    /// The `LetCont` binding each continuation.
    held: BTreeMap<ContinuationId, NodeId>,
    parent: BTreeMap<NodeId, Referrer>,
    /// The functions whose claims name each value ([`Droppable::Given`]), which a substitution of the value maps as it rewrites its sites.
    claims: BTreeMap<ValueId, BTreeSet<FunctionId>>,
}

/// Everything one node refers to, which the census files under the node.
#[derive(Default)]
struct Refers {
    values: Vec<ValueId>,
    targets: BTreeSet<ContinuationId>,
    callee: Option<FunctionId>,
    functions: Vec<FunctionId>,
    defines: Option<ValueId>,
    binds: Vec<FunctionId>,
    holds: Vec<ContinuationId>,
    child: Option<NodeId>,
}

fn refers(node: &Node) -> Refers {
    let mut refers = Refers::default();
    for atom in atoms(node) {
        match atom {
            Atom::Value(value) => refers.values.push(*value),
            Atom::Fun(function) => refers.functions.push(*function),
            Atom::Literal(_) | Atom::Filler => {}
        }
    }
    collect_control_targets(node, &mut refers.targets);
    refers.child = node.successor();
    match node {
        Node::ApplyFun {
            callee: Callee::Known(function),
            ..
        } => refers.callee = Some(*function),
        Node::ApplyFun {
            callee: Callee::Closure(value),
            ..
        } => refers.values.push(*value),
        Node::LetValue { result, .. } | Node::LetIntrinsic { result, .. } => {
            refers.defines = Some(*result);
        }
        Node::LetFun { functions, .. } => refers.binds = functions.clone(),
        Node::LetCont { continuations, .. } => refers.holds = continuations.clone(),
        _ => {}
    }
    refers
}

impl Census {
    /// File `node` under `id`, queueing it and everything whose count it raises.
    fn note(&mut self, id: NodeId, node: &Node, pending: &mut Pending) {
        let refers = refers(node);
        for value in refers.values {
            self.uses.entry(value).or_default().insert(id);
            pending.push(Redex::Value(value));
        }
        for target in refers.targets {
            self.transfers.entry(target).or_default().insert(id);
            pending.push(Redex::Continuation(target));
        }
        for function in refers.callee.into_iter() {
            self.calls.entry(function).or_default().insert(id);
            pending.push(Redex::Function(function));
        }
        for function in refers.functions {
            self.names.entry(function).or_default().insert(id);
            pending.push(Redex::Function(function));
        }
        if let Some(value) = refers.defines {
            self.defined.insert(value, id);
        }
        for function in refers.binds {
            self.bound.insert(function, id);
        }
        for continuation in refers.holds {
            self.held.insert(continuation, id);
        }
        if let Some(child) = refers.child {
            self.parent.insert(child, Referrer::Node(id));
        }
        pending.push(Redex::Node(id));
    }

    /// Withdraw `node` from under `id`, queueing everything whose count it lowers.
    fn forget(&mut self, id: NodeId, node: &Node, pending: &mut Pending) {
        let refers = refers(node);
        for value in refers.values {
            withdraw(&mut self.uses, value, id);
            pending.push(Redex::Value(value));
        }
        for target in refers.targets {
            withdraw(&mut self.transfers, target, id);
            pending.push(Redex::Continuation(target));
        }
        for function in refers.callee.into_iter() {
            withdraw(&mut self.calls, function, id);
            pending.push(Redex::Function(function));
        }
        for function in refers.functions {
            withdraw(&mut self.names, function, id);
            pending.push(Redex::Function(function));
        }
        if let Some(value) = refers.defines
            && self.defined.get(&value) == Some(&id)
        {
            self.defined.remove(&value);
        }
        for function in refers.binds {
            if self.bound.get(&function) == Some(&id) {
                self.bound.remove(&function);
            }
        }
        for continuation in refers.holds {
            if self.held.get(&continuation) == Some(&id) {
                self.held.remove(&continuation);
            }
        }
        if let Some(child) = refers.child
            && self.parent.get(&child) == Some(&Referrer::Node(id))
        {
            self.parent.remove(&child);
        }
    }

    fn count<K: Ord>(sites: &BTreeMap<K, BTreeSet<NodeId>>, key: &K) -> usize {
        sites.get(key).map_or(0, BTreeSet::len)
    }
}

fn withdraw<K: Ord>(sites: &mut BTreeMap<K, BTreeSet<NodeId>>, key: K, id: NodeId) {
    if let Some(nodes) = sites.get_mut(&key) {
        nodes.remove(&id);
        if nodes.is_empty() {
            sites.remove(&key);
        }
    }
}

/// One node's rewrite, read before anything changes.
enum Rewrite {
    /// Hand a literal binding's literal to every reader, then drop the binding nothing reads.
    Propagate(ValueId, Atom),
    /// Drop a binding nothing reads.
    Unbind(ValueId),
    /// Pin an intrinsic to the literal it computes.
    Fold(ValueId, Literal, NodeId),
    /// Name an operand wherever an intrinsic's result is named, and drop the intrinsic.
    Forward(ValueId, Replacement),
    /// Take an empty group out of its chain.
    Splice,
    /// Take a switch's edge.
    Take(Edge),
    /// Point a switch's edges that no run takes, each for what it hands its target, at a block that ends there.
    Sever,
    /// End the block where no run arrives, dropping what the node binds and everything after it.
    Impossible(Option<(ValueId, NodeId)>),
}

/// What a construction in view was built as: a structural tuple or a nominal row, with its fields, a row written over another's memory, or a list.
enum Built<'m> {
    Tuple(&'m [Atom]),
    Row(RowId, &'m [Atom]),
    Rebuilt(RowId),
    List,
}

/// What names a value in its place, as [`Shrink::substitutable`] admits it at every site naming that value.
enum Replacement {
    /// Another value, which a closure call of the replaced one calls in turn.
    Value(ValueId),
    /// A function, which a closure call of the replaced value calls by name.
    Function(FunctionId),
    /// A literal or a filler, admitted only where no site calls the value it replaces.
    Constant(Atom),
}

impl Replacement {
    fn atom(&self) -> Atom {
        match self {
            Self::Value(value) => Atom::Value(*value),
            Self::Function(function) => Atom::Fun(*function),
            Self::Constant(constant) => constant.clone(),
        }
    }

    /// The callee a closure call of the replaced value becomes: a constant replaces none.
    fn callee(&self) -> Option<Callee> {
        match self {
            Self::Value(value) => Some(Callee::Closure(*value)),
            Self::Function(function) => Some(Callee::Known(*function)),
            Self::Constant(_) => None,
        }
    }
}

/// Where a jump to a continuation stands relative to that continuation's own body.
enum Standing {
    Outside,
    Within,
    Unknown,
}

/// One pass: the module, its census, and what is left to look at.
struct Shrink<'m> {
    module: &'m mut Module,
    census: Census,
    pending: Pending,
    /// The functions on a cycle of the call graph closed under definition where the pass begins ([`analyze_calls`](crate::analyze_calls)). None is moved: its body may hold its own call.
    recursive: BTreeSet<FunctionId>,
    /// The functions on a cycle of that graph with every reference read as a call, where the pass begins ([`CallAnalysis::recursive_by_name`](crate::CallAnalysis::recursive_by_name)). A closure call comes to call a function by name only where a body supplied a reference to it, so where such a call closes a cycle, the function it calls is on one here.
    recursive_by_name: BTreeSet<FunctionId>,
    /// The functions a closure call came to call by name in this pass. Such a call may close a cycle [`Shrink::recursive`] does not hold: `walk`, which hands `step` to a `hand` that applies it, calls `step` once `hand` is moved into it, and `step` may call `walk`. So one of these on a cycle of references waits for the next pass, whose analysis reads the call, and no function is moved into itself. One called by name from the start is not held, though a later reduction may close a cycle through it. The rest are moved as they are met, a nest of lambdas each returning the next among them.
    newly_called: BTreeSet<FunctionId>,
    /// The function holding each node of the functions marked terminating where the pass begins ([`Function::terminates`](crate::Function::terminates)). A reduction rewrites a node where it stands or moves it within its function, and a switch [`Shrink::sever`] stands anew is entered beside the one it was, so only a move of the function changes the answer, which [`Shrink::moved`] follows.
    marked: BTreeMap<NodeId, FunctionId>,
    /// The function each function moved into a marked one went to.
    moved: BTreeMap<FunctionId, FunctionId>,
    /// The continuations a jump from within their own body may enter, where the pass begins. Put in place at a jump within its own body, a continuation would hold itself, so one of these is put in place only once its one jump is found outside it.
    looping: BTreeSet<ContinuationId>,
    /// The groups, by their first member, one of whose members was put in place: a member put in place within a sibling's body brings its jumps to that sibling inside it, so every member of such a group is read as [`Shrink::looping`] is. A group's list holds still for the pass, since a member taken out of it leaves it at [`Shrink::finish`].
    looping_groups: BTreeSet<ContinuationId>,
    /// The continuations and functions the pass dropped or put in place, whose groups [`Shrink::finish`] takes them out of. Taken out one at a time, a group of n members would be rewritten n times.
    unbound: Vec<Unbound>,
    changed: bool,
}

/// A member a group no longer binds.
enum Unbound {
    Continuation(ContinuationId),
    Function(FunctionId),
}

impl<'m> Shrink<'m> {
    fn new(module: &'m mut Module) -> Self {
        let mut pending = Pending::default();
        let mut census = Census::default();
        for (id, node) in module.live_nodes() {
            census.note(id, node, &mut pending);
        }
        for (continuation, definition) in module.live_continuations() {
            census
                .parent
                .insert(definition.body, Referrer::Continuation(continuation));
            pending.push(Redex::Continuation(continuation));
        }
        for (function, definition) in module.live_functions() {
            census
                .parent
                .insert(definition.body, Referrer::Function(function));
            pending.push(Redex::Function(function));
            if let Droppable::Given(values) = &definition.droppable {
                for &value in values {
                    census.claims.entry(value).or_default().insert(function);
                }
            }
        }
        let calls = module.calls();
        let (recursive, recursive_by_name) =
            (calls.recursive.clone(), calls.recursive_by_name.clone());
        let looping = looping_continuations(module);
        let mut marked = BTreeMap::new();
        for (function, definition) in module.live_functions() {
            if definition.terminates {
                let nodes = function_nodes(module, function);
                marked.extend(nodes.into_iter().map(|node| (node, function)));
            }
        }
        Self {
            module,
            census,
            pending,
            recursive,
            recursive_by_name,
            newly_called: BTreeSet::new(),
            marked,
            moved: BTreeMap::new(),
            looping,
            looping_groups: BTreeSet::new(),
            unbound: Vec::new(),
            changed: false,
        }
    }

    /// Take every member the pass unbound out of its group, once a group, and the groups left empty out of their chains.
    fn finish(&mut self) {
        let binders = self
            .unbound
            .iter()
            .filter_map(|member| match member {
                Unbound::Continuation(continuation) => self.census.held.get(continuation),
                Unbound::Function(function) => self.census.bound.get(function),
            })
            .copied()
            .collect::<BTreeSet<_>>();
        for binder in binders {
            let empty = match self.module.node(binder) {
                Some(Node::LetCont { continuations, .. }) => {
                    let live = continuations
                        .iter()
                        .copied()
                        .filter(|member| self.module.continuation(*member).is_some())
                        .collect::<Vec<_>>();
                    let empty = live.is_empty();
                    if let Some(Node::LetCont { continuations, .. }) = self.module.node_mut(binder)
                    {
                        *continuations = live;
                    }
                    empty
                }
                Some(Node::LetFun { functions, .. }) => {
                    let live = functions
                        .iter()
                        .copied()
                        .filter(|member| self.module.function(*member).is_some())
                        .collect::<Vec<_>>();
                    let empty = live.is_empty();
                    if let Some(Node::LetFun { functions, .. }) = self.module.node_mut(binder) {
                        *functions = live;
                    }
                    empty
                }
                _ => false,
            };
            if empty {
                self.splice(binder);
            }
        }
    }

    /// Replace the node at `id`, keeping the census exact.
    fn set(&mut self, id: NodeId, node: Node) {
        let old = std::mem::replace(&mut self.module[id], node);
        self.census.forget(id, &old, &mut self.pending);
        let new = &self.module[id];
        self.census.note(id, new, &mut self.pending);
    }

    /// Tombstone the node at `id` and hand back what it held.
    fn remove(&mut self, id: NodeId) -> Node {
        let node = self.module.remove_node(id).expect("a node removed is live");
        self.census.forget(id, &node, &mut self.pending);
        self.census.parent.remove(&id);
        node
    }

    /// Point `referrer` at `child`.
    fn link(&mut self, referrer: Referrer, child: NodeId) {
        match referrer {
            Referrer::Node(parent) => {
                *self
                    .module
                    .node_mut(parent)
                    .and_then(Node::successor_mut)
                    .expect("the census holds a node by the binding it succeeds") = child;
            }
            Referrer::Continuation(continuation) => {
                self.module[continuation].body = child;
            }
            Referrer::Function(function) => {
                self.module[function].body = child;
            }
        }
        self.census.parent.insert(child, referrer);
    }

    /// Take the binding at `id` out of its chain, its successor taking its place.
    fn splice(&mut self, id: NodeId) {
        let referrer = self.census.parent.get(&id).copied();
        let child = self
            .remove(id)
            .successor()
            .expect("only a binding is spliced");
        if let Some(referrer) = referrer {
            self.link(referrer, child);
        }
    }

    /// Drop the value binding at `id`, which nothing names.
    fn unbind(&mut self, id: NodeId, result: ValueId) {
        self.splice(id);
        self.module.remove_value(result);
        self.changed = true;
    }

    /// `atom` as what names `value` in its place, where every site naming `value` can name it instead: a closure call's callee can be a value or a function, never a literal or a filler.
    fn substitutable(&self, value: ValueId, atom: &Atom) -> Option<Replacement> {
        match atom {
            Atom::Value(replacement) => Some(Replacement::Value(*replacement)),
            Atom::Fun(function) => Some(Replacement::Function(*function)),
            Atom::Literal(_) | Atom::Filler => {
                let called = self.census.uses.get(&value).is_some_and(|sites| {
                    sites.iter().any(|site| {
                        matches!(
                            self.module.node(*site),
                            Some(Node::ApplyFun { callee: Callee::Closure(callee), .. }) if *callee == value
                        )
                    })
                });
                (!called).then(|| Replacement::Constant(atom.clone()))
            }
        }
    }

    /// Name `replacement` wherever `value` is named, where each site stands: the census moves the site from `value` to what replaces it, and nothing else about the site changes. A closure call whose callee becomes a function is a call of it, or stands where no run arrives when the function takes another number of arguments ([`Module::applies`]).
    fn substitute(&mut self, value: ValueId, replacement: &Replacement) {
        let atom = replacement.atom();
        self.substitute_claims(value, &atom);
        let Some(sites) = self.census.uses.remove(&value) else {
            return;
        };
        self.pending.push(Redex::Value(value));
        for site in sites {
            let unreachable = matches!(
                (self.module.node(site), replacement),
                (
                    Some(Node::ApplyFun { callee: Callee::Closure(callee), args, .. }),
                    Replacement::Function(function),
                ) if *callee == value && !self.module.applies(*function, args.len())
            );
            if unreachable {
                self.set(site, Node::Unreachable);
                continue;
            }
            let node = &mut self.module[site];
            let mut named = false;
            visit_atoms_mut(node, &mut |atom| {
                if *atom == Atom::Value(value) {
                    *atom = replacement.atom();
                    named = true;
                }
            });
            let mut called = false;
            if let Some(replaced) = replacement.callee()
                && let Node::ApplyFun { callee, .. } = node
                && let Callee::Closure(callee_value) = *callee
                && callee_value == value
            {
                called = true;
                *callee = replaced;
            }
            match replacement {
                Replacement::Value(replacement) => {
                    self.census
                        .uses
                        .entry(*replacement)
                        .or_default()
                        .insert(site);
                    self.pending.push(Redex::Value(*replacement));
                }
                Replacement::Function(function) => {
                    if named {
                        self.census.names.entry(*function).or_default().insert(site);
                    }
                    if called {
                        self.census.calls.entry(*function).or_default().insert(site);
                        self.newly_called.insert(*function);
                    }
                    self.pending.push(Redex::Function(*function));
                }
                Replacement::Constant(_) => {}
            }
            self.pending.push(Redex::Node(site));
        }
    }

    /// Map the claims naming `value` as its sites are, keeping the census of what each claim names exact.
    fn substitute_claims(&mut self, value: ValueId, replacement: &Atom) {
        let Some(claimants) = self.census.claims.remove(&value) else {
            return;
        };
        for function in claimants {
            let Some(claim) = self
                .module
                .function(function)
                .map(|definition| definition.droppable.clone())
            else {
                continue;
            };
            let droppable = claim.mapped(self.module, |named| match named == value {
                true => replacement.clone(),
                false => Atom::Value(named),
            });
            if let Droppable::Given(values) = &droppable {
                for &named in values {
                    self.census
                        .claims
                        .entry(named)
                        .or_default()
                        .insert(function);
                }
            }
            self.module[function].droppable = droppable;
        }
    }

    /// Replace each of `params` by its argument, unless one cannot be.
    fn bind_params(&mut self, params: &[ValueId], args: &[Atom]) -> bool {
        let Some(replacements) = params
            .iter()
            .zip(args)
            .map(|(param, arg)| self.substitutable(*param, arg))
            .collect::<Option<Vec<_>>>()
        else {
            return false;
        };
        for (param, replacement) in params.iter().zip(&replacements) {
            self.substitute(*param, replacement);
        }
        true
    }

    /// Drop the subtree rooted at `root` and everything bound in it.
    fn clean(&mut self, root: NodeId) {
        let mut work = vec![root];
        while let Some(id) = work.pop() {
            if self.module.node(id).is_none() {
                continue;
            }
            match self.remove(id) {
                Node::LetValue { result, next, .. } | Node::LetIntrinsic { result, next, .. } => {
                    self.module.remove_value(result);
                    work.push(next);
                }
                Node::LetFun { functions, body } => {
                    for function in functions {
                        if let Some(definition) = self.module.function(function).cloned() {
                            work.push(definition.body);
                            self.drop_definition_of_function(function, &definition.params);
                        }
                    }
                    work.push(body);
                }
                Node::LetCont {
                    continuations,
                    body,
                } => {
                    for continuation in continuations {
                        if let Some(definition) = self.module.continuation(continuation).cloned() {
                            work.push(definition.body);
                            self.drop_definition_of_continuation(continuation, &definition.params);
                        }
                    }
                    work.push(body);
                }
                _ => {}
            }
        }
    }

    fn drop_definition_of_function(&mut self, function: FunctionId, params: &[ValueId]) {
        self.module.remove_function(function);
        for param in params {
            self.module.remove_value(*param);
        }
    }

    fn drop_definition_of_continuation(
        &mut self,
        continuation: ContinuationId,
        params: &[ValueId],
    ) {
        self.module.remove_continuation(continuation);
        for param in params {
            self.module.remove_value(*param);
        }
    }

    /// The first member of the group binding `continuation`, which names the group for the pass.
    fn group(&self, continuation: ContinuationId) -> Option<ContinuationId> {
        let binder = self.census.held.get(&continuation)?;
        match self.module.node(*binder)? {
            Node::LetCont { continuations, .. } => continuations.first().copied(),
            _ => None,
        }
    }

    /// Whether a jump from within `continuation`'s own body may enter it.
    fn may_loop(&self, continuation: ContinuationId) -> bool {
        self.looping.contains(&continuation)
            || self
                .group(continuation)
                .is_some_and(|group| self.looping_groups.contains(&group))
    }

    /// What rewriting the node at `id` would do, read without changing anything: a node is read in place, so a switch or a group a rewrite leaves alone costs nothing to look at.
    fn rewrite(&self, id: NodeId) -> Option<Rewrite> {
        let node = self.module.node(id)?;
        let unnamed = |result: &ValueId| Census::count(&self.census.uses, result) == 0;
        if let Some(result) = droppable_result(node).filter(unnamed) {
            return Some(Rewrite::Unbind(result));
        }
        match node {
            Node::LetValue {
                result,
                value: ValueExpr::Literal(literal),
                ..
            } => Some(Rewrite::Propagate(*result, Atom::Literal(literal.clone()))),
            Node::LetValue { result, next, .. } => self
                .misread(node)
                .then_some(Rewrite::Impossible(Some((*result, *next)))),
            Node::LetIntrinsic {
                result,
                op,
                args,
                next,
            } => {
                if let Some(literal) = evaluate(*op, args) {
                    return Some(Rewrite::Fold(*result, literal, *next));
                }
                match self
                    .forwarded(*op, args)
                    .or_else(|| identity_fold(*op, args))
                {
                    Some(Fold::Operand(operand)) => {
                        if let Some(replacement) = self.substitutable(*result, &operand) {
                            return Some(Rewrite::Forward(*result, replacement));
                        }
                    }
                    Some(Fold::Literal(literal)) => {
                        return Some(Rewrite::Fold(*result, literal, *next));
                    }
                    None => {}
                }
                self.misread(node)
                    .then_some(Rewrite::Impossible(Some((*result, *next))))
            }
            Node::LetFun { functions, .. } if functions.is_empty() => Some(Rewrite::Splice),
            Node::LetCont { continuations, .. } if continuations.is_empty() => {
                Some(Rewrite::Splice)
            }
            Node::Switch {
                scrutinee: Atom::Literal(Literal::Nat(tag)),
                cases,
                default,
            } => u32::try_from(tag)
                .ok()
                .and_then(|tag| cases.get(&tag))
                .or(default.as_ref())
                .cloned()
                // No run arrives at a switch on a number none of its edges answers.
                .map_or(Some(Rewrite::Impossible(None)), |edge| {
                    Some(Rewrite::Take(edge))
                }),
            Node::Switch { cases, default, .. }
                if !self.misread(node)
                    && cases
                        .values()
                        .chain(default)
                        .any(|edge| self.mishands(edge)) =>
            {
                Some(Rewrite::Sever)
            }
            _ => self.misread(node).then_some(Rewrite::Impossible(None)),
        }
    }

    fn reduce_node(&mut self, id: NodeId) {
        let Some(rewrite) = self.rewrite(id) else {
            return;
        };
        match rewrite {
            Rewrite::Propagate(result, literal) => {
                if let Some(replacement) = self.substitutable(result, &literal) {
                    self.substitute(result, &replacement);
                }
                if Census::count(&self.census.uses, &result) == 0 {
                    self.unbind(id, result);
                }
            }
            Rewrite::Unbind(result) => self.unbind(id, result),
            Rewrite::Fold(result, literal, next) => self.fold(id, result, literal, next),
            Rewrite::Forward(result, replacement) => {
                self.substitute(result, &replacement);
                self.unbind(id, result);
            }
            Rewrite::Splice => {
                self.splice(id);
                self.changed = true;
            }
            Rewrite::Take(edge) => {
                self.set(id, Node::ApplyCont(edge));
                self.changed = true;
            }
            Rewrite::Sever => self.sever(id),
            Rewrite::Impossible(bound) => {
                self.set(id, Node::Unreachable);
                if let Some((result, next)) = bound {
                    self.module.remove_value(result);
                    self.clean(next);
                }
                self.changed = true;
            }
        }
    }

    /// Pin the intrinsic at `id` to the literal it computes, which the binding then hands every reader.
    fn fold(&mut self, id: NodeId, result: ValueId, literal: Literal, next: NodeId) {
        self.set(
            id,
            Node::LetValue {
                result,
                value: ValueExpr::Literal(literal),
                next,
            },
        );
        self.changed = true;
    }

    /// The construction `atom` was built by, where it is in view.
    fn built(&self, atom: &Atom) -> Option<Built<'_>> {
        let Atom::Value(aggregate) = atom else {
            return None;
        };
        let definer = self.census.defined.get(aggregate)?;
        let Some(Node::LetValue { value, .. }) = self.module.node(*definer) else {
            return None;
        };
        match value {
            ValueExpr::Tuple(fields) => Some(Built::Tuple(fields)),
            ValueExpr::Row(row, fields) => Some(Built::Row(*row, fields)),
            ValueExpr::Rebuilt { row, .. } => Some(Built::Rebuilt(*row)),
            ValueExpr::List(_) => Some(Built::List),
            ValueExpr::Literal(_) => None,
        }
    }

    /// How many bytes `atom` is, where what makes it is in view and always makes as many: a float's eight, and a chunk's one an operand.
    fn stated_length(&self, atom: &Atom) -> Option<Natural> {
        let Atom::Value(bytes) = atom else {
            return None;
        };
        let definer = self.census.defined.get(bytes)?;
        match self.module.node(*definer)? {
            Node::LetIntrinsic {
                op: Intrinsic::FltToLeBytes,
                ..
            } => Some(Natural::from(8u32)),
            Node::LetIntrinsic {
                op: Intrinsic::BytesChunk(width),
                ..
            } => Some(Natural::from(*width)),
            _ => None,
        }
    }

    /// The field a projection of a visible construction reads, the answer a row test of one gives, or a length its maker states.
    fn forwarded(&self, op: Intrinsic, args: &[Atom]) -> Option<Fold> {
        let [read] = args else {
            return None;
        };
        if op == Intrinsic::BytesLen {
            return self
                .stated_length(read)
                .map(|length| Fold::Literal(Literal::Nat(length)));
        }
        match (op, self.built(read)?) {
            (Intrinsic::TupleGet(field), Built::Tuple(fields)) => {
                fields.get(field).cloned().map(Fold::Operand)
            }
            (Intrinsic::RowGet(row, field), Built::Row(built, fields)) if built == row => {
                fields.get(field).cloned().map(Fold::Operand)
            }
            (Intrinsic::IsRow(asked), built) => {
                let is = matches!(built, Built::Row(row, _) | Built::Rebuilt(row) if row == asked);
                Some(Fold::Literal(Literal::Nat(Natural::from(u32::from(is)))))
            }
            _ => None,
        }
    }

    /// Whether `node` holds a value in view where it cannot stand ([`Module::misplaced`]), or reads an [`Atom::Filler`], which is no value, at any of its [`operands`].
    ///
    /// No run arrives at one. The program is well typed, so a value is read as what it was built as; but a type may be decided by a value, and a body inlined under an arm that decides that value keeps its arm for the other, which then reads, stores or hands on a value of a type it never has. A filler is read in the same way: the slot a narrower construction left unwritten is read under the arm of a wider one, and no other read of one is left, work nothing reads being taken out as the pass begins ([`eliminate_dead_bindings`]). The arm is dead, and the block ends at the node, before anything folds the switch above it ([A read is no evidence of what its operand is](../../../documentation/design/compilation/a-read-is-no-evidence-of-what-its-operand-is.md)).
    fn misread(&self, node: &Node) -> bool {
        operands(node)
            .iter()
            .any(|atom| matches!(atom, Atom::Filler))
            || self
                .module
                .misplaced(node, &|value| self.kind(value))
                .is_some()
    }

    /// Whether `edge` hands its target a value in view that the parameter cannot hold, which is asked of a switch's edges alone: the others run.
    fn mishands(&self, edge: &Edge) -> bool {
        self.module
            .misplaced_on(edge, &|value| self.kind(value))
            .is_some()
    }

    /// What `value` was built as, where that is in view.
    fn kind(&self, value: ValueId) -> Option<Kind> {
        match self.module.node(*self.census.defined.get(&value)?)? {
            Node::LetValue { value, .. } => Some(Kind::of(value)),
            _ => None,
        }
    }

    /// Point each edge of the switch at `id` that [`Shrink::mishands`] at one block that ends as unreachable. The case stays, so a tag that took it would stop there and never take the default.
    fn sever(&mut self, id: NodeId) {
        let Some(Node::Switch {
            scrutinee,
            mut cases,
            mut default,
        }) = self.module.node(id).cloned()
        else {
            return;
        };
        let body = self.module.add_node(Node::Unreachable);
        let ended = self.module.add_continuation(Continuation {
            lineage: None,
            debug_name: None,
            params: Vec::new(),
            body,
            terminates: false,
        });
        self.census
            .parent
            .insert(body, Referrer::Continuation(ended));
        for edge in cases.values_mut().chain(default.iter_mut()) {
            if self.mishands(edge) {
                *edge = Edge {
                    target: ended,
                    args: Vec::new(),
                };
            }
        }
        let switch = self.module.add_node(Node::Switch {
            scrutinee,
            cases,
            default,
        });
        // The switch stands in the function it stood in ([`Shrink::marked`]).
        if let Some(&function) = self.marked.get(&id) {
            self.marked.insert(switch, function);
        }
        let node = &self.module[switch];
        self.census.note(switch, node, &mut self.pending);
        self.set(
            id,
            Node::LetCont {
                continuations: vec![ended],
                body: switch,
            },
        );
        self.changed = true;
    }

    fn reduce_continuation(&mut self, continuation: ContinuationId) {
        let Some(definition) = self.module.continuation(continuation) else {
            return;
        };
        let params = definition.params.len();
        let Some(jumps) = self.census.transfers.get(&continuation) else {
            self.drop_continuation(continuation);
            return;
        };
        let (1, Some(&jump)) = (jumps.len(), jumps.first()) else {
            return;
        };
        let Some(Node::ApplyCont(Edge { target, args })) = self.module.node(jump) else {
            return;
        };
        if *target != continuation || args.len() != params {
            return;
        }
        let args = args.clone();
        if self.may_loop(continuation) {
            match self.standing(jump, continuation) {
                Standing::Outside => {}
                // Entered from nowhere but itself, it is entered from nowhere.
                Standing::Within => {
                    self.drop_continuation(continuation);
                    return;
                }
                Standing::Unknown => return,
            }
        }
        self.put_continuation(continuation, jump, &args);
    }

    /// Where `jump` stands relative to `continuation`'s body, read up the referrers from the jump to the group binding the continuation.
    fn standing(&self, jump: NodeId, continuation: ContinuationId) -> Standing {
        let Some(&binder) = self.census.held.get(&continuation) else {
            return Standing::Unknown;
        };
        let mut at = jump;
        loop {
            if at == binder {
                return Standing::Outside;
            }
            match self.census.parent.get(&at) {
                Some(Referrer::Node(parent)) => at = *parent,
                Some(Referrer::Continuation(enclosing)) => {
                    if *enclosing == continuation {
                        return Standing::Within;
                    }
                    let Some(&enclosing_binder) = self.census.held.get(enclosing) else {
                        return Standing::Unknown;
                    };
                    at = enclosing_binder;
                }
                Some(Referrer::Function(_)) | None => return Standing::Unknown,
            }
        }
    }

    /// Put `continuation`'s body in place of `jump`, its one transfer, each parameter replaced by its argument.
    fn put_continuation(&mut self, continuation: ContinuationId, jump: NodeId, args: &[Atom]) {
        let definition = self.module[continuation].clone();
        if !self.bind_params(&definition.params, args) {
            return;
        }
        if let Some(group) = self.group(continuation) {
            self.looping_groups.insert(group);
        }
        let body = self.remove(definition.body);
        self.set(jump, body);
        self.unbound.push(Unbound::Continuation(continuation));
        self.drop_definition_of_continuation(continuation, &definition.params);
        self.changed = true;
    }

    fn drop_continuation(&mut self, continuation: ContinuationId) {
        let definition = self.module[continuation].clone();
        self.unbound.push(Unbound::Continuation(continuation));
        self.clean(definition.body);
        self.drop_definition_of_continuation(continuation, &definition.params);
        self.changed = true;
    }

    /// Whether `function` may lie on a cycle of calls as the module stands: one the analysis found, or one a call this pass made may have closed.
    fn may_recur(&self, function: FunctionId) -> bool {
        self.recursive.contains(&function)
            || (self.newly_called.contains(&function) && self.recursive_by_name.contains(&function))
    }

    fn reduce_function(&mut self, function: FunctionId) {
        if self.module.entry() == Some(function) || self.module.function(function).is_none() {
            return;
        }
        let calls = Census::count(&self.census.calls, &function);
        let names = Census::count(&self.census.names, &function);
        match (calls, names) {
            (0, 0) => self.drop_function(function),
            (1, 0) if !self.may_recur(function) && !self.module.is_out_of_line(function) => {
                let call = *self.census.calls[&function].first().expect("one call");
                let Some(Node::ApplyFun {
                    callee: Callee::Known(callee),
                    args,
                    return_to,
                }) = self.module.node(call).cloned()
                else {
                    return;
                };
                if callee == function && self.module.applies(function, args.len()) {
                    self.move_function(function, call, &args, return_to);
                }
            }
            _ => {}
        }
    }

    /// Take the termination from the function holding `call`, where it carries one that `function`, whose body moves there, does not ([`Function::terminates`](crate::Function::terminates)).
    fn take_in(&mut self, function: FunctionId, call: NodeId) {
        let Some(&(mut owner)) = self.marked.get(&call) else {
            return;
        };
        while let Some(&into) = self.moved.get(&owner) {
            owner = into;
        }
        self.moved.insert(function, owner);
        // One that went into a function without a termination is gone, and has none to lose.
        if self.module.function(owner).is_some() && !self.module[function].terminates {
            self.module[owner].terminates = false;
        }
    }

    /// Move `function`'s body into `call`, its one call: each parameter replaced by its argument, and each return made a jump to where the call returns.
    fn move_function(
        &mut self,
        function: FunctionId,
        call: NodeId,
        args: &[Atom],
        return_to: ContinuationId,
    ) {
        let definition = self.module[function].clone();
        if !self.bind_params(&definition.params, args) {
            return;
        }
        self.take_in(function, call);
        let returns = self
            .census
            .transfers
            .get(&definition.return_cont)
            .cloned()
            .unwrap_or_default();
        for site in returns {
            let mut node = self.module[site].clone();
            retarget_transfers(&mut node, definition.return_cont, return_to);
            self.set(site, node);
        }
        let body = self.remove(definition.body);
        self.set(call, body);
        self.unbound.push(Unbound::Function(function));
        self.drop_definition_of_function(function, &definition.params);
        self.changed = true;
    }

    fn drop_function(&mut self, function: FunctionId) {
        let definition = self.module[function].clone();
        self.unbound.push(Unbound::Function(function));
        self.clean(definition.body);
        self.drop_definition_of_function(function, &definition.params);
        self.changed = true;
    }
}

/// Make every transfer of `node` to `from` a transfer to `to`.
pub fn retarget_transfers(node: &mut Node, from: ContinuationId, to: ContinuationId) {
    let mut edge = |edge: &mut Edge| {
        if edge.target == from {
            edge.target = to;
        }
    };
    match node {
        Node::ApplyCont(target) => edge(target),
        Node::Switch { cases, default, .. } => {
            cases.values_mut().for_each(&mut edge);
            default.iter_mut().for_each(edge);
        }
        Node::ApplyFun { return_to, .. }
        | Node::Foreign { return_to, .. }
        | Node::Cell { return_to, .. }
        | Node::Box { return_to, .. }
        | Node::Intrinsic { return_to, .. } => {
            if *return_to == from {
                *return_to = to;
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

/// The continuations entered from within their own body, read in one walk of each function with the continuations whose bodies it stands in.
fn looping_continuations(module: &Module) -> BTreeSet<ContinuationId> {
    enum Step {
        Enter(NodeId),
        Open(ContinuationId),
        Close(ContinuationId),
    }

    let mut looping = BTreeSet::new();
    let mut open = BTreeSet::new();
    let mut targets = BTreeSet::new();
    for (_, function) in module.live_functions() {
        let mut work = vec![Step::Enter(function.body)];
        while let Some(step) = work.pop() {
            let id = match step {
                Step::Enter(id) => id,
                Step::Open(continuation) => {
                    open.insert(continuation);
                    if let Some(definition) = module.continuation(continuation) {
                        work.push(Step::Enter(definition.body));
                    }
                    continue;
                }
                Step::Close(continuation) => {
                    open.remove(&continuation);
                    continue;
                }
            };
            let Some(node) = module.node(id) else {
                continue;
            };
            targets.clear();
            collect_control_targets(node, &mut targets);
            looping.extend(targets.iter().filter(|target| open.contains(*target)));
            match node {
                Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => {
                    work.push(Step::Enter(*next));
                }
                Node::LetFun { body, .. } => work.push(Step::Enter(*body)),
                Node::LetCont {
                    continuations,
                    body,
                } => {
                    work.push(Step::Enter(*body));
                    for continuation in continuations {
                        work.push(Step::Close(*continuation));
                        work.push(Step::Open(*continuation));
                    }
                }
                _ => {}
            }
        }
    }
    looping
}

/// The two rewrite shapes an identity law or a read of a construction produces: forward an operand, or pin a literal.
enum Fold {
    Operand(Atom),
    Literal(Literal),
}

/// Match one `Nat`/`Int` identity or absorption law on a binary intrinsic with a literal neutral or absorbing operand: `x + 0`, `x - 0`, `x * 1`, `x * 0`, `x / 1`, `x % 1`, `x & 0`, `x | 0`, `x ^ 0`, and shifts by zero.
///
/// Trap discipline: `Nat` and `Int` arithmetic is unbounded and `nat_sub` is monus, so the only trap among these operations is a zero divisor, which a `/ 1` or `% 1` can never be. Every fold here returns either an operand that is already a live value or a literal, so no trap is added or dropped. `Flt` deliberately has no laws here: `x + 0.0` is not the identity on `-0.0`.
fn identity_fold(op: Intrinsic, args: &[Atom]) -> Option<Fold> {
    let [left, right] = args else { return None };
    // The carriers are unbounded, so a law tests a literal against a value rather than reading a machine scalar out of it.
    let nat = |atom: &Atom, expected: u32| matches!(atom, Atom::Literal(Literal::Nat(value)) if *value == Natural::from(expected));
    let int = |atom: &Atom, expected: i32| matches!(atom, Atom::Literal(Literal::Int(value)) if *value == Integer::from(expected));
    let operand = |atom: &Atom| Some(Fold::Operand(atom.clone()));

    match op {
        Intrinsic::NatAdd | Intrinsic::NatOr | Intrinsic::NatXor => {
            if nat(right, 0) {
                operand(left)
            } else if nat(left, 0) {
                operand(right)
            } else {
                None
            }
        }
        Intrinsic::IntAdd | Intrinsic::IntOr | Intrinsic::IntXor => {
            if int(right, 0) {
                operand(left)
            } else if int(left, 0) {
                operand(right)
            } else {
                None
            }
        }
        // A shift count is a `Nat` on both carriers.
        Intrinsic::NatSub
        | Intrinsic::NatShl
        | Intrinsic::NatShr
        | Intrinsic::IntShl
        | Intrinsic::IntShr => (nat(right, 0)).then(|| operand(left)).flatten(),
        Intrinsic::IntSub => (int(right, 0)).then(|| operand(left)).flatten(),
        Intrinsic::NatMul => {
            if nat(right, 1) {
                operand(left)
            } else if nat(left, 1) {
                operand(right)
            } else if nat(right, 0) || nat(left, 0) {
                Some(Fold::Literal(Literal::Nat(Natural::zero())))
            } else {
                None
            }
        }
        Intrinsic::IntMul => {
            if int(right, 1) {
                operand(left)
            } else if int(left, 1) {
                operand(right)
            } else if int(right, 0) || int(left, 0) {
                Some(Fold::Literal(Literal::Int(Integer::from(0u32))))
            } else {
                None
            }
        }
        Intrinsic::NatDiv => (nat(right, 1)).then(|| operand(left)).flatten(),
        Intrinsic::IntDiv => (int(right, 1)).then(|| operand(left)).flatten(),
        Intrinsic::NatRem => {
            (nat(right, 1)).then_some(Fold::Literal(Literal::Nat(Natural::zero())))
        }
        Intrinsic::IntRem => {
            (int(right, 1)).then_some(Fold::Literal(Literal::Nat(Natural::zero())))
        }
        Intrinsic::NatAnd => {
            (nat(right, 0) || nat(left, 0)).then_some(Fold::Literal(Literal::Nat(Natural::zero())))
        }
        Intrinsic::IntAnd => (int(right, 0) || int(left, 0))
            .then_some(Fold::Literal(Literal::Int(Integer::from(0u32)))),
        _ => None,
    }
}
