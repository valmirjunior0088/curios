//! Placement: a computation the program may drop where nothing reads it runs only where something does.
//!
//! **The licence is the dead call's.** A construction, an intrinsic, a group of functions that carries one and a call [`Module::may_drop_call`](crate::Module::may_drop_call) admits are each work a path that never reads it need not do, by the rule [`eliminate_dead_calls`](super::eliminate_dead_calls) already applies to a call no path reads. A trap is not an event that keeps such work in place; an effect, a divergence and a mutable allocation are, and none of these nodes has one.
//!
//! **A binding's scope is its dominance region** (`cse.rs` states why), so the latest point every reader still follows is the innermost continuation holding them all: no dominator tree is built, and the work moves there, at the head of that continuation's body, where some run that does the work leaves the function without entering it. Where every run enters it, the work is read on every path and stays: moving it would save nothing, and would take a continuation that only hands values on away from the forwarding that threads its jumps through it. A reader inside a function defined below the work reads it where that function is bound, since a closure may run any number of times; and a continuation on a cycle that does not pass through the work's own continuation is never a destination, since the work would run once a turn of a loop it ran once before.
//!
//! **A continuation that takes nothing is bound where every jump to it stands**, at the head of the innermost one that holds them all, before anything is placed (`Sink::nest`); the head of a loop alone stays, a jump coming back to it from what it leads to. Binding one runs nothing, and beside the one it is entered from, as an arm is explicated, it would hide that whatever both read has that one in common: the second condition of `a && b && c` is reached from the first alone. None is bound inside a loop it stood out of: what follows a loop would then be part of it, for every pass that asks what the loop observes and how large it is.
//!
//! **An edge's argument has a landing of its own.** An argument of one switch edge is read only on that edge, so work it alone reads is moved into a continuation made for the edge, a landing, which is made only where work moves into it.
//!
//! **The branches an inlined call becomes move as the call would.** `Bool/not` of a comparison is a call before inlining and a switch after it, every path of which hands one value to one continuation: that code computes what the continuation takes, so where it observes nothing and leaves no other way ([`Unobserved`]) it moves whole, and a second operand of `&&` is run only where the first holds whatever it is made of.
//!
//! **Work that may trap crosses no effect.** It moves only along transfers no call stands on — switch edges and jumps from the chain holding each continuation it enters — so it runs after no effect it ran before. A construction, a group of functions and an intrinsic that does not trap move past a call. Such an intrinsic may still be refused for its size, and then later than it is written, but behind nothing a program shows: what follows a host call is a function, kept for an answer that may come later, and what a function reads is placed by where the function is bound.
//!
//! **A read moves past nothing that may be written into what it reads.** A construction of a row may be made into a value of that row which nothing reads afterwards, and an update of a list into the list ([the decision](../../README.md#a-construction-beside-a-dying-value-of-its-row-is-rebuilt-in-place)). Moved below one, a read of a field, of an element or of a length would keep the old value for the arm that reads it, and every path would pay a copy to spare some of them a load. A length cannot fail and crosses no call all the same, which may be handed the list to write into. The branches an inlined call becomes are held to it for the reads they make, unless they hold a call or a loop. Those are let past, as a call is, though one handed the old value whole costs the same copy: what a path skips with it may be more.
//!
//! **Work that may not enter that point goes as far towards it as it may.** A call or a write it may not cross, or a loop it would run in once a turn, may stand between an arm and the readers inside it, and the arm is one that some run never enters all the same. So the work moves to the innermost continuation on the way that none of them closes to it.
//!
//! **A moved call returns where its result went on.** Moved to a continuation whose body only hands the call's results on, the call returns to where they are handed, so a call into a branch that returns its answer is a tail call, and a recursion closed by a conjunction a loop that ends at the first operand that decides it.
//!
//! **A reader's place is read off the census, never climbed.** The census files each node's owning function and its chain, and each chain's continuation or function, kept exact through every move — a node moved or added takes the chain it joins, and a landing that takes a whole body hands that chain to the landing. A reader's site then climbs only the functions it is defined in, a node's container is a lookup, and the innermost continuation holding a computation's readers is read off the continuations between them, each once: the first reader's climbed to the computation's chain, every other's until it meets one already climbed, as [Every stage but reduction costs the graph it is handed](../../../documentation/design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) has a read visit a node once. The pass's tests hold the index to the chains where a placement ends.

#[cfg(test)]
mod tests;

use {
    super::simplify::{Unobserved, only_chooses},
    crate::{
        Atom, Callee, Continuation, ContinuationId, Edge, FunctionId, Intrinsic, KnownCall, Module,
        Node, NodeId, RowId, Switch, ValueExpr, ValueId, atoms, collect_control_targets,
        function_nodes,
    },
    curios_common::strongly_connected,
    std::{
        collections::{BTreeMap, BTreeSet},
        iter,
    },
};

/// Move every droppable computation to where it is read, answering whether anything moved.
pub fn sink_computations(module: &mut Module) -> bool {
    Sink::placed(module).changed
}

/// What holds a node, a continuation or a function in the lexical tree.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Holder {
    Node(NodeId),
    Continuation(ContinuationId),
    Function(FunctionId),
}

/// A chain of the lexical tree: the nodes from a continuation's or a function's body to the node ending it, each following the one before.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Chain(u32);

/// A computation that may move, read off the node computing it.
enum Work {
    /// A construction, an intrinsic or a group of functions, bound by `node`.
    Binding { node: NodeId, trapping: bool },
    /// A droppable call, whose results arrive in the continuation it returns to, which nothing else enters.
    Call(KnownCall),
    /// What follows the binding `node` of the continuation `result`, and computes nothing but what `result` takes, as the branches an inlined call becomes do.
    Region {
        node: NodeId,
        result: ContinuationId,
    },
}

/// A read out of what something may be written into.
#[derive(Debug, Clone, Copy)]
enum Read {
    /// A field of a value of the row.
    Field(RowId),
    /// An element of the list, or its length.
    Element(ValueId),
}

impl Read {
    /// The one `node` makes, where it makes one.
    fn made_by(node: &Node) -> Option<Self> {
        match node {
            Node::LetIntrinsic {
                op: Intrinsic::RowGet(row, _),
                ..
            } => Some(Self::Field(*row)),
            Node::LetIntrinsic {
                op: Intrinsic::ListGet | Intrinsic::ListLen,
                args,
                ..
            } => match args.first() {
                Some(Atom::Value(list)) => Some(Self::Element(*list)),
                _ => None,
            },
            _ => None,
        }
    }

    /// Whether `node` may be written into what this reads: a construction of its row, or what makes a list of its list, an update, an append, a join or a list laid flat. A slice and a rest are let past, though they share the list's storage too: a walk reads its head beside its rest, so holding the read above one would load it on every path of a walk, for a list hardly ever updated afterwards.
    fn written_over_by(self, node: &Node) -> bool {
        match (self, node) {
            (
                Self::Field(read),
                Node::LetValue {
                    value: ValueExpr::Row(built, _),
                    ..
                },
            ) => *built == read,
            (Self::Element(list), Node::LetIntrinsic { op, args, .. }) => match op {
                Intrinsic::ListSet | Intrinsic::ListAppend | Intrinsic::ListSettle => {
                    args.first() == Some(&Atom::Value(list))
                }
                Intrinsic::ListConcat(_) | Intrinsic::ListFlat(_) => {
                    args.contains(&Atom::Value(list))
                }
                _ => false,
            },
            _ => false,
        }
    }
}

/// What work may not move past.
#[derive(Debug, Default)]
struct Bars {
    /// A call, where the work may trap, or reads what the call may be handed to write into.
    trapping: bool,
    /// What may be written into what one of these reads.
    reads: Vec<Read>,
}

/// Where a computation's readers place it.
enum Destination {
    /// The innermost continuation below the computation holding every reader.
    Into(ContinuationId),
    /// The one reader is an argument of the switch, on the edge of the given case, or the default; the innermost continuation below the computation holding it, where one is between them.
    Edge(Switch, Option<u32>, Option<ContinuationId>),
}

/// What [`Sink::nest`] has bound of a function: its body first, and then each continuation as it is entered, so that whatever holds one stands before it.
struct Nest {
    bound: Vec<Bound>,
    /// Where each continuation stands in `bound`.
    at: BTreeMap<ContinuationId, usize>,
}

/// One of a [`Nest`], which names the others by where they stand.
struct Bound {
    holder: Holder,
    /// What binds it.
    within: usize,
    /// How many bind it, one inside another.
    depth: usize,
    /// One further out, how far decided by its depth alone, so that a climb over any number takes as many steps as that number has digits.
    far: usize,
    /// The innermost, itself or around it, that does more than choose ([`only_chooses`]).
    takes: usize,
    /// The innermost around it that does not turn in the innermost loop it turns in.
    outside: usize,
}

impl Nest {
    fn of(body: Holder) -> Self {
        Self {
            bound: vec![Bound {
                holder: body,
                within: 0,
                depth: 0,
                far: 0,
                takes: 0,
                outside: 0,
            }],
            at: BTreeMap::new(),
        }
    }

    /// Where `holder` stands, where it is bound already.
    fn place(&self, holder: Holder) -> Option<usize> {
        match holder {
            Holder::Function(_) => Some(0),
            Holder::Continuation(continuation) => self.at.get(&continuation).copied(),
            Holder::Node(_) => None,
        }
    }

    /// The innermost holding both `one` and `other`.
    fn holding(&self, mut one: usize, mut other: usize) -> usize {
        while one != other {
            let (left, right) = (&self.bound[one], &self.bound[other]);
            if left.depth < right.depth {
                (one, other) = (other, one);
            } else if left.depth > right.depth {
                one = match self.bound[left.far].depth >= right.depth {
                    true => left.far,
                    false => left.within,
                };
            } else if left.far != right.far {
                (one, other) = (left.far, right.far);
            } else {
                (one, other) = (left.within, right.within);
            }
        }
        one
    }

    /// Bind `continuation` in `within`, `outside` being the innermost that does not turn in its loop.
    fn bind(&mut self, continuation: ContinuationId, within: usize, chooses: bool, outside: usize) {
        let place = self.bound.len();
        let holding = &self.bound[within];
        let far = &self.bound[holding.far];
        let evenly = holding.depth - far.depth == far.depth - self.bound[far.far].depth;
        let bound = Bound {
            holder: Holder::Continuation(continuation),
            within,
            depth: holding.depth + 1,
            far: match evenly {
                true => far.far,
                false => within,
            },
            takes: match chooses {
                true => holding.takes,
                false => place,
            },
            outside,
        };
        self.bound.push(bound);
        self.at.insert(continuation, place);
    }
}

/// The pass: the module, a census it keeps exact through its own moves, and the loops of the function it is placing in.
struct Sink<'m> {
    module: &'m mut Module,
    /// What each node follows, or the continuation or function whose body it is.
    parent: BTreeMap<NodeId, Holder>,
    /// The `LetCont` binding each continuation.
    held: BTreeMap<ContinuationId, NodeId>,
    /// The `LetFun` binding each function defined inside another.
    bound: BTreeMap<FunctionId, NodeId>,
    /// The function whose own body holds each node, its continuations' bodies included: fixed through the pass, since every move stays within the function being placed and every node the pass adds is added there.
    owner: BTreeMap<NodeId, FunctionId>,
    /// The function being placed in, which owns every node the pass adds.
    placing: Option<FunctionId>,
    /// The chain each node stands in, kept through every move: what [`Sink::container`] reads, so a node's container is found without climbing the chain before it.
    chain: BTreeMap<NodeId, Chain>,
    /// The continuation or function whose body each chain is.
    contains: BTreeMap<Chain, Holder>,
    /// The chains handed out, the next one's identity.
    chains: u32,
    /// What binds each value: the node computing it, or the continuation or function whose parameter it is.
    binder: BTreeMap<ValueId, Holder>,
    /// The nodes naming each value, a closure call's callee among them.
    uses: BTreeMap<ValueId, BTreeSet<NodeId>>,
    /// The nodes naming or calling each function.
    references: BTreeMap<FunctionId, BTreeSet<NodeId>>,
    /// The nodes transferring to each continuation.
    transfers: BTreeMap<ContinuationId, BTreeSet<NodeId>>,
    /// The innermost loop each continuation of the function being placed in turns in, where it turns in one.
    turns: BTreeMap<ContinuationId, usize>,
    /// The loop each loop stands in, where it stands in one.
    around: Vec<Option<usize>>,
    /// The `LetFun`s of the function being placed in whose members read a value another computation there binds: the groups whose place is that value's to follow.
    carriers: BTreeSet<NodeId>,
    changed: bool,
}

impl<'m> Sink<'m> {
    fn new(module: &'m mut Module) -> Self {
        let mut pass = Self {
            module,
            parent: BTreeMap::new(),
            held: BTreeMap::new(),
            bound: BTreeMap::new(),
            owner: BTreeMap::new(),
            placing: None,
            chain: BTreeMap::new(),
            contains: BTreeMap::new(),
            chains: 0,
            binder: BTreeMap::new(),
            uses: BTreeMap::new(),
            references: BTreeMap::new(),
            transfers: BTreeMap::new(),
            turns: BTreeMap::new(),
            around: Vec::new(),
            carriers: BTreeSet::new(),
            changed: false,
        };
        let nodes = pass
            .module
            .live_nodes()
            .map(|(id, _)| id)
            .collect::<Vec<_>>();
        for id in nodes {
            pass.file(id);
        }
        let continuations = pass
            .module
            .live_continuations()
            .map(|(id, definition)| (id, definition.body, definition.params.clone()))
            .collect::<Vec<_>>();
        for (id, body, params) in continuations {
            pass.parent.insert(body, Holder::Continuation(id));
            pass.thread(Holder::Continuation(id), body);
            for param in params {
                pass.binder.insert(param, Holder::Continuation(id));
            }
        }
        let functions = pass
            .module
            .live_functions()
            .map(|(id, definition)| (id, definition.body, definition.params.clone()))
            .collect::<Vec<_>>();
        for (id, body, params) in functions {
            for node in function_nodes(pass.module, id) {
                pass.owner.insert(node, id);
            }
            pass.parent.insert(body, Holder::Function(id));
            pass.thread(Holder::Function(id), body);
            for param in params {
                pass.binder.insert(param, Holder::Function(id));
            }
        }
        pass
    }

    /// The pass over `module` once every live function's computations are placed.
    fn placed(module: &'m mut Module) -> Self {
        let mut pass = Sink::new(module);
        let functions = pass
            .module
            .live_functions()
            .map(|(id, _)| id)
            .collect::<Vec<_>>();
        for function in functions {
            pass.place_in(function);
        }

        pass
    }

    /// File what the node at `id` names, transfers to, binds and is followed by.
    fn file(&mut self, id: NodeId) {
        let Some(node) = self.module.node(id) else {
            return;
        };
        let mut targets = BTreeSet::new();
        collect_control_targets(node, &mut targets);
        let mut named_values = Vec::new();
        let mut named_functions = Vec::new();
        for atom in atoms(node) {
            match atom {
                Atom::Value(value) => named_values.push(*value),
                Atom::Fun(function) => named_functions.push(*function),
                Atom::Literal(_) | Atom::Filler => {}
            }
        }
        match node {
            Node::ApplyFun {
                callee: Callee::Closure(value),
                ..
            } => named_values.push(*value),
            Node::ApplyFun {
                callee: Callee::Known(function),
                ..
            } => named_functions.push(*function),
            _ => {}
        }
        let (child, bound, held, defines) = match node {
            Node::LetValue { result, next, .. } | Node::LetIntrinsic { result, next, .. } => {
                (Some(*next), Vec::new(), Vec::new(), Some(*result))
            }
            Node::LetFun { functions, body } => (Some(*body), functions.clone(), Vec::new(), None),
            Node::LetCont {
                continuations,
                body,
            } => (Some(*body), Vec::new(), continuations.clone(), None),
            _ => (None, Vec::new(), Vec::new(), None),
        };
        for value in named_values {
            self.uses.entry(value).or_default().insert(id);
        }
        for function in named_functions {
            self.references.entry(function).or_default().insert(id);
        }
        for target in targets {
            self.transfers.entry(target).or_default().insert(id);
        }
        if let Some(child) = child {
            self.parent.insert(child, Holder::Node(id));
        }
        for function in bound {
            self.bound.insert(function, id);
        }
        for continuation in held {
            self.held.insert(continuation, id);
        }
        if let Some(value) = defines {
            self.binder.insert(value, Holder::Node(id));
        }
    }

    /// Withdraw what the node at `id` names and transfers to, before it is rewritten or dropped.
    fn unfile(&mut self, id: NodeId) {
        let Some(node) = self.module.node(id) else {
            return;
        };
        let mut targets = BTreeSet::new();
        collect_control_targets(node, &mut targets);
        let mut values = Vec::new();
        let mut functions = Vec::new();
        for atom in atoms(node) {
            match atom {
                Atom::Value(value) => values.push(*value),
                Atom::Fun(function) => functions.push(*function),
                Atom::Literal(_) | Atom::Filler => {}
            }
        }
        match node {
            Node::ApplyFun {
                callee: Callee::Closure(value),
                ..
            } => values.push(*value),
            Node::ApplyFun {
                callee: Callee::Known(function),
                ..
            } => functions.push(*function),
            _ => {}
        }
        for value in values {
            if let Some(sites) = self.uses.get_mut(&value) {
                sites.remove(&id);
            }
        }
        for function in functions {
            if let Some(sites) = self.references.get_mut(&function) {
                sites.remove(&id);
            }
        }
        for target in targets {
            if let Some(sources) = self.transfers.get_mut(&target) {
                sources.remove(&id);
            }
        }
    }

    /// Replace the node at `id`, keeping the census exact.
    fn set(&mut self, id: NodeId, node: Node) {
        self.unfile(id);
        self.module[id] = node;
        self.file(id);
    }

    /// Add `node`, filed.
    fn add(&mut self, node: Node) -> NodeId {
        let id = self.module.add_node(node);
        self.file(id);
        let placing = self
            .placing
            .expect("a node is added while a function is placed");
        self.owner.insert(id, placing);
        id
    }

    /// Point `holder` at `child` as what follows it, or as its body.
    fn link(&mut self, holder: Holder, child: NodeId) {
        match holder {
            Holder::Node(parent) => {
                *self
                    .module
                    .node_mut(parent)
                    .and_then(Node::successor_mut)
                    .expect("a node holds what follows it by the binding it is") = child;
            }
            Holder::Continuation(continuation) => {
                self.module[continuation].body = child;
            }
            Holder::Function(function) => {
                self.module[function].body = child;
            }
        }
        self.parent.insert(child, holder);
    }

    /// A chain of its own for the body of `holder`.
    fn fresh_chain(&mut self, holder: Holder) -> Chain {
        let chain = Chain(self.chains);
        self.chains += 1;
        self.contains.insert(chain, holder);
        chain
    }

    /// File the chain from `head`, the body of `holder`, as a chain of its own.
    fn thread(&mut self, holder: Holder, head: NodeId) {
        let chain = self.fresh_chain(holder);
        let mut at = Some(head);
        while let Some(node) = at {
            self.chain.insert(node, chain);
            at = self.successor(node);
        }
    }

    /// The node following `node` along its chain, where it is a binding.
    fn successor(&self, node: NodeId) -> Option<NodeId> {
        self.module.node(node)?.successor()
    }

    /// What holds `holder` in turn: a node what it follows, a continuation its `LetCont`, a function its `LetFun`; nothing above a function defined at the top.
    fn above(&self, holder: Holder) -> Option<Holder> {
        match holder {
            Holder::Node(node) => self.parent.get(&node).copied(),
            Holder::Continuation(continuation) => {
                self.held.get(&continuation).map(|&node| Holder::Node(node))
            }
            Holder::Function(function) => self.bound.get(&function).map(|&node| Holder::Node(node)),
        }
    }

    /// Whether `ancestor` holds `holder`, reading up through functions too.
    fn holds(&self, ancestor: Holder, holder: Holder) -> bool {
        let mut at = Some(holder);
        while let Some(current) = at {
            if current == ancestor {
                return true;
            }
            at = self.above(current);
        }
        false
    }

    /// The continuation or function whose body chain holds the node at `node`, read off its chain.
    fn container(&self, node: NodeId) -> Option<Holder> {
        self.contains.get(self.chain.get(&node)?).copied()
    }

    /// Where the node at `node` reads within `function`'s own body: itself, or the `LetFun` binding the outermost function defined in that body that holds it, found by the functions it is defined in and not by the chain before it.
    fn site_in(&self, node: NodeId, function: FunctionId) -> Option<NodeId> {
        let mut site = node;
        let mut owner = *self.owner.get(&node)?;
        while owner != function {
            site = *self.bound.get(&owner)?;
            owner = *self.owner.get(&site)?;
        }
        Some(site)
    }

    /// The block a climb from below `region` ends at: the chain holding the computation at `region`, or the continuation whose parameters are what a call computes.
    fn stop(&self, region: Holder) -> Option<Holder> {
        match region {
            Holder::Node(node) => self.container(node),
            holder => Some(holder),
        }
    }

    /// The innermost continuation below `stop` holding `site`, or `None` where `site` stands in `stop`'s own chain. A reader stands below what it reads, so its chain's continuation is the one, read off its chain.
    fn below(&self, stop: Holder, site: NodeId) -> Option<Option<ContinuationId>> {
        match self.container(site)? {
            holder if holder == stop => Some(None),
            Holder::Continuation(continuation) => Some(Some(continuation)),
            Holder::Node(_) | Holder::Function(_) => None,
        }
    }

    /// The innermost continuation below `stop` holding every one of `sites`, or `None` where none does or a site stands where `stop` does not hold it within one function. The first site's continuations are climbed to `stop`, each marked with how many continuations the climb shares from `stop` down to it; every other site's are climbed only until they meet a marked one, and are marked with what they share, so each continuation between `stop` and the sites is read once.
    fn innermost_holding(&self, stop: Holder, sites: &BTreeSet<NodeId>) -> Option<ContinuationId> {
        let mut sites = sites.iter();
        let first = *sites.next()?;
        let mut climbed = Vec::new();
        let mut at = self.container(first)?;
        while at != stop {
            let Holder::Continuation(continuation) = at else {
                return None;
            };
            climbed.push(continuation);
            at = self.container(*self.held.get(&continuation)?)?;
        }
        climbed.reverse();
        let mut shares = climbed
            .iter()
            .enumerate()
            .map(|(depth, continuation)| (*continuation, depth + 1))
            .collect::<BTreeMap<_, _>>();
        let mut shared = climbed.len();
        for &site in sites {
            let mut met = Vec::new();
            let mut at = self.container(site)?;
            let joined = loop {
                if at == stop {
                    break 0;
                }
                let Holder::Continuation(continuation) = at else {
                    return None;
                };
                if let Some(&depth) = shares.get(&continuation) {
                    break depth;
                }
                met.push(continuation);
                at = self.container(*self.held.get(&continuation)?)?;
            };
            for continuation in met {
                shares.insert(continuation, joined);
            }
            shared = shared.min(joined);
        }
        shared.checked_sub(1).map(|depth| climbed[depth])
    }

    /// The node ending the chain that begins at `node`.
    fn terminator(&self, mut node: NodeId) -> NodeId {
        loop {
            match self.module.node(node) {
                Some(
                    Node::LetValue { next, .. }
                    | Node::LetIntrinsic { next, .. }
                    | Node::LetFun { body: next, .. }
                    | Node::LetCont { body: next, .. },
                ) => node = *next,
                _ => return node,
            }
        }
    }

    /// The continuations the chain that begins at `body` transfers to.
    fn leads_to(&self, body: NodeId) -> BTreeSet<ContinuationId> {
        let mut targets = BTreeSet::new();
        if let Some(node) = self.module.node(self.terminator(body)) {
            collect_control_targets(node, &mut targets);
        }
        targets
    }

    /// The continuations the chain of `continuation`'s body transfers to.
    fn successors(&self, continuation: ContinuationId) -> BTreeSet<ContinuationId> {
        self.module
            .continuation(continuation)
            .map(|definition| self.leads_to(definition.body))
            .unwrap_or_default()
    }

    /// The continuations the code from `body` may enter, each behind the ones that enter it but where a loop closes: the reverse of the order in which a walk along the transfers leaves them.
    fn entered(&self, body: NodeId) -> Vec<ContinuationId> {
        let mut left = Vec::new();
        let mut seen = BTreeSet::new();
        let mut work = self
            .leads_to(body)
            .into_iter()
            .map(|next| (next, false))
            .collect::<Vec<_>>();
        while let Some((continuation, walked)) = work.pop() {
            if walked {
                left.push(continuation);
                continue;
            }
            if self.module.continuation(continuation).is_none() || !seen.insert(continuation) {
                continue;
            }
            work.push((continuation, true));
            work.extend(
                self.successors(continuation)
                    .into_iter()
                    .map(|next| (next, false)),
            );
        }
        left.reverse();
        left
    }

    /// Bind each continuation of `function`'s own body that takes nothing at the head of the innermost one holding every jump to it, `entered` naming them in the order they are entered, so that those that enter one are bound before it and one sweep settles them all.
    ///
    /// One that takes what it is handed stays beside the code that computes it, which moves whole to where the value is read ([`Work::Region`]). None is bound in one that only chooses ([`only_chooses`]): its arms stay beside it, and the two passes would undo each other for ever. And none is bound inside a loop it stood out of ([`Sink::repeats`]). Where either closes the innermost to it, it goes to the nearest around that one that neither does.
    ///
    /// Each is read once and each `LetCont` is written once, whatever leaves it, so a match of many cases, each tested where the one before it fails, costs its cases.
    fn nest(&mut self, function: FunctionId, entered: &[ContinuationId]) {
        let mut nest = Nest::of(Holder::Function(function));
        let mut leaving = BTreeMap::<NodeId, BTreeSet<ContinuationId>>::new();
        let mut taken = BTreeMap::<ContinuationId, Vec<ContinuationId>>::new();
        for &continuation in entered {
            let binder = self.held[&continuation];
            let held = self
                .container(binder)
                .and_then(|holder| nest.place(holder))
                .expect("what holds a continuation is entered before it");
            let within = self.bound_within(&nest, continuation, held);
            if let Holder::Continuation(holding) = nest.bound[within].holder
                && within != held
            {
                leaving.entry(binder).or_default().insert(continuation);
                taken.entry(holding).or_default().push(continuation);
            }

            let mut outside = within;
            while self.turns.contains_key(&continuation)
                && !self.repeats(continuation, nest.bound[outside].holder)
            {
                outside = nest.bound[outside].outside;
            }
            let chooses = only_chooses(self.module, &self.module[continuation]);
            nest.bind(continuation, within, chooses, outside);
        }

        self.changed |= !leaving.is_empty();
        for (binder, left) in leaving {
            self.unbind(binder, &left);
        }
        for (holding, continuations) in taken {
            self.bind_in(continuations, holding);
        }
    }

    /// Where [`Sink::nest`] binds `continuation`, which `held` binds now: `held` again where it takes something, where a jump comes back to it from what it leads to, or where nothing further in may hold it.
    fn bound_within(&self, nest: &Nest, continuation: ContinuationId, held: usize) -> usize {
        if !self.module[continuation].params.is_empty() {
            return held;
        }
        let jumps = self.transfers.get(&continuation).into_iter().flatten();
        let innermost = jumps
            .map(|jump| nest.place(self.container(*jump)?))
            .reduce(|one, other| Some(nest.holding(one?, other?)));
        let Some(Some(innermost)) = innermost else {
            return held;
        };

        let holds = &nest.bound[held];
        let mut within = nest.bound[innermost].takes;
        while let Bound {
            holder: Holder::Continuation(holding),
            depth,
            outside,
            ..
        } = &nest.bound[within]
            && *depth > holds.depth
        {
            if !self.repeats(*holding, holds.holder) {
                return within;
            }
            within = nest.bound[*outside].takes;
        }
        held
    }

    /// Take the continuations `left` out of the `LetCont` at `binder`, and it with them where it binds no other.
    fn unbind(&mut self, binder: NodeId, left: &BTreeSet<ContinuationId>) {
        let Some(Node::LetCont {
            continuations,
            body,
        }) = self.module.node(binder).cloned()
        else {
            panic!("a continuation is bound by a `LetCont`");
        };
        let beside = continuations
            .into_iter()
            .filter(|continuation| !left.contains(continuation))
            .collect::<Vec<_>>();
        if !beside.is_empty() {
            self.set(
                binder,
                Node::LetCont {
                    continuations: beside,
                    body,
                },
            );
            return;
        }
        let holder = self.parent[&binder];
        self.link(holder, body);
        self.unfile(binder);
        self.module.remove_node(binder);
        self.parent.remove(&binder);
        self.chain.remove(&binder);
        self.owner.remove(&binder);
    }

    /// Bind `continuations`, which nothing binds, at the head of `holding`'s body.
    fn bind_in(&mut self, continuations: Vec<ContinuationId>, holding: ContinuationId) {
        let head = self.module[holding].body;
        let hold = self.add(Node::LetCont {
            continuations,
            body: head,
        });
        self.link(Holder::Continuation(holding), hold);
        let chain = self.chain[&head];
        self.chain.insert(hold, chain);
    }

    /// Place every computation in `function`'s own body, the last first, so that what a computation feeds has moved before it is placed.
    fn place_in(&mut self, function: FunctionId) {
        self.placing = Some(function);
        let Some(definition) = self.module.function(function) else {
            return;
        };
        let entered = self.entered(definition.body);
        self.find_loops(&entered);
        self.nest(function, &entered);
        let mut order = Vec::new();
        let mut work = vec![self.module[function].body];
        while let Some(id) = work.pop() {
            order.push(id);
            match self.module.node(id) {
                Some(Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. }) => {
                    work.push(*next)
                }
                Some(Node::LetFun { body, .. }) => work.push(*body),
                Some(Node::LetCont {
                    continuations,
                    body,
                }) => {
                    let bound = continuations
                        .iter()
                        .filter_map(|continuation| self.module.continuation(*continuation));
                    work.extend(bound.map(|definition| definition.body));
                    work.push(*body);
                }
                _ => {}
            }
        }
        // A group's definition emits nothing, a closure being made where a member is named, so a group moves only to carry what its members read: a value a computation of this body binds, which cannot move below the group without it.
        self.carriers.clear();
        for id in &order {
            if let Some(Node::LetValue { result, .. } | Node::LetIntrinsic { result, .. }) =
                self.module.node(*id)
            {
                let readers = self.uses.get(result).cloned().unwrap_or_default();
                for reader in readers {
                    if let Some(site) = self.site_in(reader, function)
                        && site != reader
                    {
                        self.carriers.insert(site);
                    }
                }
            }
        }
        for id in order.into_iter().rev() {
            if let Some(work) = self.work(id) {
                self.place(function, work);
            }
        }
    }

    /// Read the loops of the continuations `entered`, named in the order they are entered: a loop is a component of the transfers that holds a cycle, and the loops inside it are those of what it holds beside its head, the first of it entered.
    fn find_loops(&mut self, entered: &[ContinuationId]) {
        self.turns.clear();
        self.around.clear();
        let place = entered
            .iter()
            .copied()
            .zip(0..)
            .collect::<BTreeMap<_, usize>>();
        let after = entered
            .iter()
            .map(|&continuation| (continuation, self.successors(continuation)))
            .collect::<BTreeMap<_, _>>();
        let mut work = vec![(entered.to_vec(), None)];
        while let Some((held, around)) = work.pop() {
            let within = &held.iter().copied().collect::<BTreeSet<_>>();
            let components = strongly_connected(held.iter().copied(), |continuation| {
                after[&continuation]
                    .iter()
                    .copied()
                    .filter(move |next| within.contains(next))
            });
            for mut component in components {
                if component.len() == 1 && !after[&component[0]].contains(&component[0]) {
                    continue;
                }
                let found = self.around.len();
                self.around.push(around);
                // What stands in a loop inside this one is told so when that one is read, after it.
                self.turns
                    .extend(component.iter().map(|&continuation| (continuation, found)));
                component.sort_by_key(|continuation| place[continuation]);
                work.push((component.split_off(1), Some(found)));
            }
        }
    }

    /// Have a continuation the pass made turn in the loops of the continuation or function whose chain it was carved from: it lies on no cycle that one does not, so work is at worst kept out of it.
    fn carved(&mut self, continuation: ContinuationId, from: Option<Holder>) {
        match from.and_then(|from| self.innermost_loop(from)) {
            Some(turns) => self.turns.insert(continuation, turns),
            None => self.turns.remove(&continuation),
        };
    }

    /// The innermost loop `holder` turns in, a function's body turning in none.
    fn innermost_loop(&self, holder: Holder) -> Option<usize> {
        match holder {
            Holder::Continuation(continuation) => self.turns.get(&continuation).copied(),
            Holder::Node(_) | Holder::Function(_) => None,
        }
    }

    /// Whether entering `target` may repeat between two runs of `origin`, which holds it: whether `target` lies on a cycle that does not pass through it.
    ///
    /// It does where `target` turns in a loop `origin` does not, and the innermost speaks for them all, standing in every other. Where `origin` turns in it too, no cycle avoids it: a cycle holds the head of a loop both are in, the first of that loop entered, which `origin` therefore does not hold, and the way from there to `target` passes whatever holds `target`.
    fn repeats(&self, target: ContinuationId, origin: Holder) -> bool {
        let Some(innermost) = self.turns.get(&target) else {
            return false;
        };
        iter::successors(self.innermost_loop(origin), |inner| self.around[*inner])
            .all(|turned| turned != *innermost)
    }

    /// Whether some path from the chain holding `from` leaves the function without entering `target`: a return, a tail call or a halt reached around it. Where none does, every run that does the work enters `target`, and moving the work there saves nothing. An arm the theory proved impossible and a refusal are no way a run goes on, so a path ending in one saves no run anything.
    fn avoidable(&self, from: NodeId, target: ContinuationId) -> bool {
        let mut seen = BTreeSet::new();
        let mut work = vec![self.terminator(from)];
        while let Some(terminator) = work.pop() {
            let mut targets = BTreeSet::new();
            match self.module.node(terminator) {
                Some(Node::Halt { .. }) => return true,
                Some(node) => collect_control_targets(node, &mut targets),
                None => {}
            }
            for next in targets {
                if next == target || !seen.insert(next) {
                    continue;
                }
                match self.module.continuation(next) {
                    // A target with no definition is a function's return.
                    None => return true,
                    Some(definition) => work.push(self.terminator(definition.body)),
                }
            }
        }
        false
    }

    /// The innermost continuation, from `innermost` up to the chain `region` stands in, that work of `origin` may move to: one it would not repeat in ([`Sink::repeats`]) and that none of its `bars` stands before. Work that may trap crosses no call, so it is reached from that chain along switch edges and jumps alone; and a read passes nothing that may be written into what it reads.
    fn admitted(
        &self,
        region: Holder,
        innermost: ContinuationId,
        origin: Holder,
        bars: &Bars,
    ) -> Option<ContinuationId> {
        let stop = self.stop(region)?;
        // Those nothing closes, the innermost first: a bar closes the continuation it stands before and all inside it.
        let mut open = Vec::new();
        let mut at = Holder::Continuation(innermost);
        while at != stop {
            let Holder::Continuation(continuation) = at else {
                return None;
            };
            let holding = self.container(*self.held.get(&continuation)?)?;
            let called = bars.trapping && !self.entered_along(continuation, holding);
            match called || self.writes_over(&bars.reads, self.past(region, holding)) {
                true => open.clear(),
                false => open.push(continuation),
            }
            at = holding;
        }

        open.into_iter()
            .find(|continuation| !self.repeats(*continuation, origin))
    }

    /// The first node that work of `region` passes in the chain of `holding`: what follows it where it stands in that chain, and the head of the body where it comes from further out.
    fn past(&self, region: Holder, holding: Holder) -> Option<NodeId> {
        match (region, holding) {
            (Holder::Node(node), _) if self.container(node) == Some(holding) => {
                self.successor(node)
            }
            (_, Holder::Continuation(continuation)) => {
                Some(self.module.continuation(continuation)?.body)
            }
            (_, Holder::Node(_) | Holder::Function(_)) => None,
        }
    }

    /// Whether the chain from `first` on holds what may be written into what one of `reads` reads ([`Read::written_over_by`]).
    fn writes_over(&self, reads: &[Read], first: Option<NodeId>) -> bool {
        !reads.is_empty()
            && iter::successors(first, |node| self.successor(*node))
                .filter_map(|node| self.module.node(node))
                .any(|node| reads.iter().any(|read| read.written_over_by(node)))
    }

    /// Whether `continuation` is entered, and only by switch edges and jumps from the chain of `holding`, which holds it.
    fn entered_along(&self, continuation: ContinuationId, holding: Holder) -> bool {
        self.transfers.get(&continuation).is_some_and(|sources| {
            sources.iter().all(|source| {
                matches!(
                    self.module.node(*source),
                    Some(Node::Switch { .. } | Node::ApplyCont(_))
                ) && self.container(*source) == Some(holding)
            })
        })
    }

    /// The work the node at `id` computes, where it may move.
    fn work(&self, id: NodeId) -> Option<Work> {
        match self.module.node(id)? {
            Node::LetValue {
                value: ValueExpr::List(_) | ValueExpr::Tuple(_) | ValueExpr::Row(..),
                ..
            } => Some(Work::Binding {
                node: id,
                trapping: false,
            }),
            Node::LetFun { .. } if self.carriers.contains(&id) => Some(Work::Binding {
                node: id,
                trapping: false,
            }),
            // The window guard's trap is kept at the slice's own evaluation point, which is its whole contract.
            Node::LetIntrinsic { op, .. } if *op != Intrinsic::WindowExtent => {
                Some(Work::Binding {
                    node: id,
                    trapping: op.may_trap(),
                })
            }
            Node::LetCont { continuations, .. } => {
                let [result] = continuations.as_slice() else {
                    return None;
                };
                (!self.module.continuation(*result)?.params.is_empty()
                    && !self.module.field_groups().contains_key(result))
                .then_some(Work::Region {
                    node: id,
                    result: *result,
                })
            }
            Node::ApplyFun {
                callee: Callee::Known(callee),
                args,
                return_to,
            } => {
                let droppable = self.module.may_drop_call(*callee, args);
                let resume = self.module.continuation(*return_to)?;
                let entered_once = self
                    .transfers
                    .get(return_to)
                    .is_some_and(|sources| sources.len() == 1);
                (droppable
                    && entered_once
                    && !resume.params.is_empty()
                    && !self.module.field_groups().contains_key(return_to))
                .then(|| {
                    Work::Call(KnownCall {
                        id,
                        callee: *callee,
                        args: args.clone(),
                        return_to: *return_to,
                    })
                })
            }
            _ => None,
        }
    }

    /// The nodes reading what `work` computes.
    fn readers(&self, work: &Work) -> BTreeSet<NodeId> {
        match work {
            Work::Binding { node, .. } => match self.module.node(*node) {
                Some(Node::LetValue { result, .. } | Node::LetIntrinsic { result, .. }) => {
                    self.uses.get(result).cloned().unwrap_or_default()
                }
                Some(Node::LetFun { functions, .. }) => functions
                    .iter()
                    .flat_map(|function| self.references.get(function).into_iter().flatten())
                    .copied()
                    .collect(),
                _ => BTreeSet::new(),
            },
            Work::Call(KnownCall {
                return_to: result, ..
            })
            | Work::Region { result, .. } => self
                .module
                .continuation(*result)
                .map(|definition| {
                    definition
                        .params
                        .iter()
                        .flat_map(|param| self.uses.get(param).into_iter().flatten())
                        .copied()
                        .collect()
                })
                .unwrap_or_default(),
        }
    }

    /// The one value `work` computes, where it computes one.
    fn single_value(&self, work: &Work) -> Option<ValueId> {
        match work {
            Work::Binding { node, .. } => match self.module.node(*node)? {
                Node::LetValue { result, .. } | Node::LetIntrinsic { result, .. } => Some(*result),
                _ => None,
            },
            Work::Call(KnownCall {
                return_to: result, ..
            })
            | Work::Region { result, .. } => {
                match self.module.continuation(*result)?.params.as_slice() {
                    [param] => Some(*param),
                    _ => None,
                }
            }
        }
    }

    /// Where `work`'s readers place it within `function`, or nowhere it may move: read off the continuations between `region` and the readers, each once.
    fn destination(
        &self,
        function: FunctionId,
        work: &Work,
        region: Holder,
    ) -> Option<Destination> {
        let readers = self.readers(work);
        let own = match work {
            Work::Binding { node, .. } => Some(*node),
            Work::Call(_) | Work::Region { .. } => None,
        };
        let mut sites = BTreeSet::new();
        for reader in &readers {
            let site = self.site_in(*reader, function)?;
            // A function of a group naming its own group reads it from inside the work itself.
            if Some(site) != own {
                sites.insert(site);
            }
        }
        let stop = self.stop(region)?;
        let listed = sites.iter().copied().collect::<Vec<_>>();
        if let ([site], Some(value)) = (listed.as_slice(), self.single_value(work))
            && readers.len() == 1
            && readers.contains(site)
        {
            let innermost = self.below(stop, *site)?;
            match self.module.node(*site)? {
                Node::Switch {
                    scrutinee,
                    cases,
                    default,
                } if *scrutinee != Atom::Value(value) => {
                    let names = |edge: &Edge| edge.args.contains(&Atom::Value(value));
                    let mut naming = cases
                        .iter()
                        .filter(|(_, edge)| names(edge))
                        .map(|(case, _)| Some(*case))
                        .chain(default.iter().filter(|edge| names(edge)).map(|_| None));
                    if let (Some(case), None) = (naming.next(), naming.next()) {
                        let switch = Switch {
                            id: *site,
                            scrutinee: scrutinee.clone(),
                            cases: cases.clone(),
                            default: default.clone(),
                        };
                        return Some(Destination::Edge(switch, case, innermost));
                    }
                }
                _ => {}
            }
        }
        self.innermost_holding(stop, &sites).map(Destination::Into)
    }

    /// Move `work` to where its readers place it, or as far towards it as it may go ([`Sink::admitted`]), where some run does not reach that.
    fn place(&mut self, function: FunctionId, work: Work) {
        let (region, at) = match &work {
            Work::Binding { node, .. } => (Holder::Node(*node), *node),
            Work::Call(call) => (Holder::Continuation(call.return_to), call.id),
            Work::Region { node, result } => (Holder::Continuation(*result), *node),
        };
        let Some(origin) = self.container(at) else {
            return;
        };
        let Some(destination) = self.destination(function, &work, region) else {
            return;
        };
        let innermost = match &destination {
            Destination::Into(target) => Some(*target),
            Destination::Edge(_, _, innermost) => *innermost,
        };
        if innermost.is_some_and(|innermost| {
            self.admitted(region, innermost, origin, &Bars::default())
                .is_none()
        }) {
            return;
        }
        let bars = match &work {
            Work::Binding { node, trapping } => {
                let read = self.module.node(*node).and_then(Read::made_by);

                Bars {
                    trapping: *trapping || read.is_some(),
                    reads: read.into_iter().collect(),
                }
            }
            Work::Call(_) => Bars {
                trapping: true,
                reads: Vec::new(),
            },
            // Read only once a place is found, so that what stays is not walked.
            Work::Region { node, result } => match self.computed(*node, *result) {
                Some(bars) => bars,
                None => return,
            },
        };
        let destination = match innermost {
            None => destination,
            Some(innermost) => match self.admitted(region, innermost, origin, &bars) {
                None => return,
                Some(target) if target == innermost => destination,
                Some(target) => Destination::Into(target),
            },
        };
        // A landing stands past the whole of the chain its switch ends.
        let destination = match destination {
            Destination::Edge(switch, case, innermost) => {
                let holding = innermost
                    .map(Holder::Continuation)
                    .or_else(|| self.stop(region));
                let first = holding.and_then(|holding| self.past(region, holding));
                match (self.writes_over(&bars.reads, first), innermost) {
                    (false, _) => Destination::Edge(switch, case, innermost),
                    (true, Some(target)) => Destination::Into(target),
                    (true, None) => return,
                }
            }
            destination => destination,
        };
        // A branch and a landing are entered on one outcome alone; a continuation is worth moving into only where some run that does the work does not reach it.
        if let Destination::Into(target) = &destination {
            let from = match &work {
                Work::Binding { node, .. } => *node,
                Work::Call(KnownCall {
                    return_to: result, ..
                })
                | Work::Region { result, .. } => match self.module.continuation(*result) {
                    Some(definition) => definition.body,
                    None => return,
                },
            };
            if !self.avoidable(from, *target) {
                return;
            }
        }
        // Read before a branch or a landing is made, so that nothing is made for work that stays: one made at a reader holds what holds the reader.
        let lands_at = match &destination {
            Destination::Into(target) => Holder::Continuation(*target),
            Destination::Edge(switch, ..) => Holder::Node(switch.id),
        };
        if !self.in_scope_at(&work, lands_at) {
            return;
        }
        let target = match destination {
            Destination::Into(target) => target,
            Destination::Edge(switch, case, _) => self.land(switch, case),
        };
        match work {
            Work::Binding { node, .. } => self.move_binding(node, target),
            Work::Call(call) => self.move_call(call, target),
            Work::Region { node, result } => self.move_region(node, result, target),
        }
        self.changed = true;
    }

    /// Whether what follows the binding `node` of `result` computes what `result` takes and nothing else: code that observes nothing, every way out of which enters `result`, and nothing else does; and what it may not move past, its reads among it unless it holds a call or a loop. The window guard and a construction in another's memory keep the point they are evaluated at.
    fn computed(&self, node: NodeId, result: ContinuationId) -> Option<Bars> {
        let code = Unobserved::from(self.module, self.successor(node)?)?;
        let entered_by_it = self
            .transfers
            .get(&result)
            .is_some_and(|sources| sources.is_subset(code.region()));
        if code.exit() != result || !entered_by_it {
            return None;
        }
        let mut bars = Bars::default();
        let mut spares_more = false;
        for &id in code.region() {
            let node = self.module.node(id)?;
            match node {
                Node::LetIntrinsic {
                    op: Intrinsic::WindowExtent,
                    ..
                }
                | Node::LetValue {
                    value: ValueExpr::Rebuilt { .. },
                    ..
                } => return None,
                Node::LetIntrinsic { op, .. } => {
                    let read = Read::made_by(node);
                    bars.trapping |= op.may_trap() || read.is_some();
                    bars.reads.extend(read);
                }
                Node::ApplyFun { .. } => {
                    bars.trapping = true;
                    spares_more = true;
                }
                Node::Panic(_) => bars.trapping = true,
                // Code that observes nothing turns in no loop but one marked so.
                Node::LetCont { continuations, .. } => {
                    spares_more |= continuations
                        .iter()
                        .any(|continuation| self.module[*continuation].terminates);
                }
                _ => {}
            }
        }
        if spares_more {
            bars.reads.clear();
        }
        Some(bars)
    }

    /// Whether what `work` names is in scope at `place`: always for a binding and for a region, which move only below what they name, and for a call each operand's binder and a function defined in another holding `place`.
    fn in_scope_at(&self, work: &Work, place: Holder) -> bool {
        let Work::Call(call) = work else {
            return true;
        };
        let function_in_scope = |function: &FunctionId| {
            self.bound
                .get(function)
                .is_none_or(|binding| self.holds(Holder::Node(*binding), place))
        };
        function_in_scope(&call.callee)
            && call.args.iter().all(|arg| match arg {
                Atom::Value(value) => self
                    .binder
                    .get(value)
                    .is_some_and(|binder| self.holds(*binder, place)),
                Atom::Fun(function) => function_in_scope(function),
                Atom::Literal(_) | Atom::Filler => true,
            })
    }

    /// Give the edge of the switch at `site` for `case`, or its default, a landing of its own that takes the edge on, made here, and answer it.
    fn land(&mut self, switch: Switch, case: Option<u32>) -> ContinuationId {
        let Switch {
            id: site,
            scrutinee,
            mut cases,
            mut default,
        } = switch;
        let from = self.container(site);
        let slot = match case {
            Some(case) => cases.get_mut(&case),
            None => default.as_mut(),
        }
        .expect("the edge named is the switch's");
        let landing = self.module.reserve_continuation();
        let edge = std::mem::replace(
            slot,
            Edge {
                target: landing,
                args: Vec::new(),
            },
        );
        let handed = self.add(Node::ApplyCont(edge));
        self.module.define_continuation(
            landing,
            Continuation {
                lineage: None,
                debug_name: Some("arm".into()),
                params: Vec::new(),
                body: handed,
                terminates: false,
            },
        );
        self.parent.insert(handed, Holder::Continuation(landing));
        let chain = self.fresh_chain(Holder::Continuation(landing));
        self.chain.insert(handed, chain);
        self.carved(landing, from);
        let holder = *self.parent.get(&site).expect("a switch is held");
        self.set(
            site,
            Node::Switch {
                scrutinee,
                cases,
                default,
            },
        );
        let hold = self.add(Node::LetCont {
            continuations: vec![landing],
            body: site,
        });
        self.link(holder, hold);
        let chain = self.chain[&site];
        self.chain.insert(hold, chain);
        landing
    }

    /// Where the node at `node` hands `values` on unchanged, where that is all it does: the continuation its jump enters with exactly those arguments, which then has no field groups to keep.
    fn forwarded(&self, node: NodeId, values: &[ValueId]) -> Option<ContinuationId> {
        let Some(Node::ApplyCont(Edge { target, args })) = self.module.node(node) else {
            return None;
        };
        let forwards = args.len() == values.len()
            && args
                .iter()
                .zip(values)
                .all(|(arg, value)| *arg == Atom::Value(*value));
        let named_elsewhere = values.iter().any(|value| {
            self.uses
                .get(value)
                .is_some_and(|sites| sites.iter().any(|site| *site != node))
        });
        (forwards && !named_elsewhere && !self.module.field_groups().contains_key(target))
            .then_some(*target)
    }

    /// Move the binding at `node` to the head of `target`'s body.
    fn move_binding(&mut self, node: NodeId, target: ContinuationId) {
        let holder = *self.parent.get(&node).expect("a binding is held");
        let next = self.successor(node).expect("only a binding moves");
        self.link(holder, next);
        let body = self.module[target].body;
        self.link(Holder::Node(node), body);
        self.link(Holder::Continuation(target), node);
        let joined = self.chain[&body];
        self.chain.insert(node, joined);
    }

    /// Move the call at `node` to the head of `target`'s body, its results arriving where that body hands them on or in a continuation made there: where it stood, a jump enters `resume`, which no longer binds them.
    fn move_call(&mut self, call: KnownCall, target: ContinuationId) {
        let (node, resume) = (call.id, call.return_to);
        let holder = *self.parent.get(&node).expect("a call is held");
        let results = std::mem::take(&mut self.module[resume].params);
        let enter = self.add(Node::ApplyCont(Edge {
            target: resume,
            args: Vec::new(),
        }));
        self.link(holder, enter);
        let left = self.chain[&node];
        self.chain.insert(enter, left);
        let body = self.module[target].body;
        let returns_to = match self.forwarded(body, &results) {
            Some(onward) => {
                let headed = self.chain[&body];
                self.chain.insert(node, headed);
                self.unfile(body);
                self.module.remove_node(body);
                self.parent.remove(&body);
                self.chain.remove(&body);
                for result in &results {
                    self.module.remove_value(*result);
                    self.binder.remove(result);
                }
                self.link(Holder::Continuation(target), node);
                onward
            }
            None => {
                // The landing stands in for the resume it takes the place of, and is made of what that was made of.
                let replaced = &self.module[resume];
                let (debug_name, lineage) = (replaced.debug_name.clone(), replaced.lineage);
                let landed = self.module.add_continuation(Continuation {
                    lineage,
                    debug_name,
                    params: results.clone(),
                    body,
                    terminates: false,
                });
                self.parent.insert(body, Holder::Continuation(landed));
                let taken = self.chain[&body];
                self.contains.insert(taken, Holder::Continuation(landed));
                for result in &results {
                    self.binder.insert(*result, Holder::Continuation(landed));
                }
                self.carved(landed, Some(Holder::Continuation(target)));
                let hold = self.add(Node::LetCont {
                    continuations: vec![landed],
                    body: node,
                });
                self.link(Holder::Continuation(target), hold);
                let chain = self.fresh_chain(Holder::Continuation(target));
                self.chain.insert(hold, chain);
                self.chain.insert(node, chain);
                landed
            }
        };
        self.set(
            node,
            KnownCall {
                return_to: returns_to,
                ..call
            }
            .into_node(),
        );
    }

    /// Move what follows `node`, which computes what `result` takes, to the head of `target`'s body, where `result` takes it: where it stood, a jump enters a continuation made to hold what `result` led to.
    fn move_region(&mut self, node: NodeId, result: ContinuationId, target: ContinuationId) {
        let computes = self.successor(node).expect("a binding is followed");
        let Continuation {
            lineage,
            debug_name,
            body: led_to,
            ..
        } = self.module[result].clone();
        let rest = self.module.add_continuation(Continuation {
            lineage,
            debug_name,
            params: Vec::new(),
            body: led_to,
            terminates: false,
        });
        self.parent.insert(led_to, Holder::Continuation(rest));
        let led = self.chain[&led_to];
        self.contains.insert(led, Holder::Continuation(rest));
        self.carved(rest, Some(Holder::Continuation(result)));
        let enter = self.add(Node::ApplyCont(Edge {
            target: rest,
            args: Vec::new(),
        }));
        let left = self.chain[&node];
        self.chain.insert(enter, left);
        self.set(
            node,
            Node::LetCont {
                continuations: vec![rest],
                body: enter,
            },
        );

        let body = self.module[target].body;
        self.link(Holder::Continuation(result), body);
        let taken = self.chain[&body];
        self.contains.insert(taken, Holder::Continuation(result));
        self.carved(result, Some(Holder::Continuation(target)));
        let hold = self.add(Node::LetCont {
            continuations: vec![result],
            body: computes,
        });
        self.link(Holder::Continuation(target), hold);
        self.thread(Holder::Continuation(target), hold);
    }
}
