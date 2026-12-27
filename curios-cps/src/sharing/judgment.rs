//! The judgment of the writes in place: it walks each function carrying where each name may stand ([`places`](super::places)), and refuses what could reach an object something else holds.
//!
//! **Objects and places.** An object is a row, a tuple or a list, and stands at one place: a root, or a slot, a field or an element of another. It goes from one to another in one way. It is lifted, which leaves a hole where a slot held it, and then set down. What is known of it goes along: the names at it and below it, and the holes and the marks below it. So a name of what was written over, or of what a part of it held, is lost however it was come by, and no way of coming by a name needs a rule of its own.
//!
//! **The acts.** A node uses, lends, shares, lifts and gives what it names, one act after another and nothing set down until all is lifted. A lift needs one sure place, no mark there or above and no lent root over it; what is lent, shared or given is whole, with no hole in it; a lost name is used by nothing. A write lifts what it writes into and loses every name of it.
//!
//! **Why it holds.** After every node, a name not lost stands at one of its places or is a constant; a slot still pointing at what was lifted out of it is a hole; what something else holds is marked, or its name or its slot is shared; and only lost names point at what was given or written over. A lift asks for one sure place and no mark there or above, so nothing else holds what it takes; and a join keeps every place, hole and mark of each path, and a name lost on one is lost.
//!
//! **What is stated is only checked.** How each parameter takes what it is handed, what each result is, which constructions and which slots are shared and which writes are made are [`Stated`], by whoever proposes them. A refusal names what it weakens ([`Ask`]), [`settle`] weakens it by one step and judges again what reads it, and what stands is each function's last judgment, which refused nothing. With everything shared and nothing written there is nothing to refuse, so it ends.
//!
//! **Believed beside it**: which values may be objects, which constants may reach a value, the tests of a tag around a node, and the reads that show a slot kept.

use {
    super::{
        Block, Constants, Constructor, Def, Handling, InPlace, Index, Known, Name, Place, Rebuild,
        Receiver, Root, Shape, SlotKey, State, Step, World, clear_of_constants, guard, slot_read,
        tagged, written, written_constructor,
    },
    crate::{
        Atom, Callee, ContinuationId, Copies, Edge, FunctionId, Intrinsic, Module, Node, NodeId,
        ReturnArities, RowId, ValueExpr, ValueId,
    },
    curios_common::strongly_connected,
    std::{
        collections::{BTreeMap, BTreeSet, btree_map},
        mem, slice,
    },
};

/// How a parameter takes what it is handed, from what asks least of the caller's value to what asks most.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Takes {
    /// It reads what its holder keeps, and owns it where that is refused.
    Lent,
    /// It is given the object.
    Owned,
    /// It reads what its holder keeps, and what would lift it is refused.
    LentForGood,
    /// Something else may hold it.
    Shared,
}

impl Takes {
    fn weaker(self) -> Option<Self> {
        match self {
            Takes::Lent => Some(Takes::Owned),
            Takes::Owned => Some(Takes::LentForGood),
            Takes::LentForGood => Some(Takes::Shared),
            Takes::Shared => None,
        }
    }
}

/// What a function hands back at one position.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HandedBack {
    /// What a read of one of the slots of a lent parameter answers.
    Read {
        param: usize,
        slots: BTreeSet<SlotKey>,
    },
    Owned,
    Shared,
}

/// What is stated of a module, and only checked here.
#[derive(Debug, Clone, Default)]
pub struct Stated {
    /// How each parameter that may be handed an object takes it, a function's and a continuation's.
    pub params: BTreeMap<Receiver, Takes>,
    pub results: BTreeMap<(FunctionId, usize), HandedBack>,
    /// The constructions and the lists something else may hold.
    pub shared: BTreeSet<ValueId>,
    /// The slots, each under one constructor, whose objects something else may hold.
    pub slots: BTreeSet<SlotKey>,
    /// What each construction may be written into, the first being what is stated and the others what is next proposed.
    pub rows: BTreeMap<NodeId, Vec<Rebuild>>,
    pub lists: BTreeSet<NodeId>,
    /// What refused each construction the value first proposed for it, and each update its list.
    pub refused: BTreeMap<NodeId, Refused>,
}

/// What asked for an object of its own, and so what a refusal weakens. A result is weakened before the parameters it may be read out of, which weaken it too.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Ask {
    Result(FunctionId, usize),
    Param(Receiver),
    Made(ValueId),
    Slot(SlotKey),
    Write(NodeId),
    /// The parameter of a version, by a call of it.
    Callee(World, FunctionId, usize),
    /// The call, which reaches a reuse version.
    Route(NodeId),
}

pub type Asks = BTreeSet<Ask>;

impl Stated {
    /// The writes stated.
    pub fn writes(self) -> InPlace {
        let mut refused = self.refused;
        refused.retain(|node, _| !self.rows.contains_key(node));
        InPlace {
            refused,
            rows: self
                .rows
                .into_values()
                .map(|mut into| into.remove(0))
                .collect(),
            lists: self.lists.into_iter().collect(),
        }
    }

    /// This of the copies `copies` made of what it is stated of. What was not copied goes by its own name, and the slots, which no copy changes, are left out.
    pub fn renamed(&self, copies: &Copies) -> Stated {
        let function =
            |function: &FunctionId| copies.functions.get(function).copied().unwrap_or(*function);
        let value = |value: &ValueId| copies.values.get(value).copied().unwrap_or(*value);
        Stated {
            params: self
                .params
                .iter()
                .map(|(receiver, takes)| {
                    let copy = match receiver {
                        Receiver::Param(of, index) => Receiver::Param(function(of), *index),
                        Receiver::ContParam(of, index) => {
                            Receiver::ContParam(copies.continuations[of], *index)
                        }
                    };
                    (copy, *takes)
                })
                .collect(),
            results: self
                .results
                .iter()
                .map(|((of, index), result)| ((function(of), *index), result.clone()))
                .collect(),
            shared: self.shared.iter().map(value).collect(),
            ..Stated::default()
        }
    }

    /// Keep why the write at `node` is refused, where nothing refused it before.
    fn keep(&mut self, module: &Module, node: NodeId, refusal: &Refusal) {
        let into = match self.rows.get(&node) {
            Some(into) => into[0].of,
            None => match &module[node] {
                Node::LetIntrinsic { args, .. } if let Atom::Value(list) = args[0] => list,
                other => panic!("{other:?} at {node} was stated as no write"),
            },
        };
        self.refused.entry(node).or_insert(Refused {
            into,
            reason: refusal.reason,
            of: refusal.of,
        });
    }

    /// Weaken what `ask` names by one step.
    fn weaken(&mut self, ask: Ask) {
        let weakened = match ask {
            Ask::Param(receiver) => {
                let taken = self.params[&receiver];
                if let (Takes::Lent, Receiver::Param(function, index)) = (taken, receiver) {
                    // What it hands back is read out of what it no longer only reads.
                    for (_, result) in self
                        .results
                        .range_mut((function, 0)..=(function, usize::MAX))
                    {
                        if matches!(result, HandedBack::Read { param, .. } if *param == index) {
                            *result = HandedBack::Owned;
                        }
                    }
                }
                taken
                    .weaker()
                    .map(|weaker| self.params.insert(receiver, weaker))
                    .is_some()
            }
            Ask::Result(function, index) => {
                let weaker = match self.results[&(function, index)] {
                    HandedBack::Read { .. } => Some(HandedBack::Owned),
                    HandedBack::Owned => Some(HandedBack::Shared),
                    HandedBack::Shared => None,
                };
                weaker
                    .map(|weaker| self.results.insert((function, index), weaker))
                    .is_some()
            }
            Ask::Made(value) => self.shared.insert(value),
            Ask::Slot(slot) => self.slots.insert(slot),
            Ask::Write(node) => {
                if let Some(mut into) = self.rows.remove(&node) {
                    into.remove(0);
                    if !into.is_empty() {
                        let stated = self.rows.values().map(|into| into[0].of);
                        let taken = stated.collect::<BTreeSet<_>>();
                        into.retain(|rebuild| !taken.contains(&rebuild.of));
                    }
                    if !into.is_empty() {
                        self.rows.insert(node, into);
                    }
                    true
                } else {
                    self.lists.remove(&node)
                }
            }
            Ask::Callee(..) | Ask::Route(_) => panic!("{ask:?} is weakened where the versions are"),
        };
        assert!(weakened, "{ask:?} was refused at its last step");
    }
}

/// What is stated of both versions of every function.
#[derive(Debug, Clone, Default)]
pub struct Versions {
    pub base: Stated,
    pub reuse: Stated,
    /// The calls that reach a reuse version, each in the version of the function it stands in.
    pub reused: BTreeSet<(NodeId, World)>,
}

impl Versions {
    pub fn of(&self, world: World) -> &Stated {
        match world {
            World::Base => &self.base,
            World::Reuse => &self.reuse,
        }
    }

    fn weaken(&mut self, world: World, ask: Ask) {
        match (world, ask) {
            (_, Ask::Slot(_)) => {
                self.base.weaken(ask);
                self.reuse.weaken(ask);
            }
            (_, Ask::Route(node)) => {
                let reached = self.reused.remove(&(node, world));
                assert!(
                    reached,
                    "{node} is refused a reuse version it does not reach"
                );
            }
            (world, _) => self.of_mut(world).weaken(ask),
        }
    }

    fn of_mut(&mut self, world: World) -> &mut Stated {
        match world {
            World::Base => &mut self.base,
            World::Reuse => &mut self.reuse,
        }
    }

    /// The versions a run may enter: what is called from outside the module's sight, and the version each call of a reached one reaches. A cycle of functions nothing else calls is entered at its first.
    pub fn reached(&self, believed: &Believed<'_>) -> BTreeSet<(FunctionId, World)> {
        let functions = || {
            believed
                .module
                .live_functions()
                .map(|(function, _)| function)
        };
        let called = |function: &FunctionId| {
            !believed.shape.open.contains(function) && believed.callers.contains_key(function)
        };
        let mut reached = BTreeSet::new();
        for root in functions()
            .filter(|function| !called(function))
            .chain(functions())
        {
            if [World::Base, World::Reuse]
                .iter()
                .any(|world| reached.contains(&(root, *world)))
            {
                continue;
            }
            let mut work = vec![(root, World::Base)];
            while let Some((function, world)) = work.pop() {
                if reached.insert((function, world)) {
                    let calls = believed.calls.get(&function).into_iter().flatten();
                    work.extend(calls.map(|(node, callee)| {
                        match self.reused.contains(&(*node, world)) {
                            true => (*callee, World::Reuse),
                            false => (*callee, World::Base),
                        }
                    }));
                }
            }
        }
        reached
    }
}

/// Why an act was refused.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Reason {
    /// The name may be of what was given away or written over, or of a part lifted out.
    Lost,
    /// A part of it was lifted out and nothing put in its place.
    NotWhole,
    /// It stands under what the function was only lent.
    Lent,
    /// Something else may hold it.
    Held,
    /// It may stand at more than one place.
    Unsure,
    /// This node has already taken it for another use.
    Twice,
    /// Something else may hold a part of it.
    PartHeld,
    /// It may be a constant.
    Constant,
    /// A slot the write leaves is not shown to hold what the construction holds there.
    NotKept,
    /// It is not bound by the read its result is stated to be.
    NotRead,
}

/// Why a write was refused: the value it would have been into, and the reason, of the value refused where that has a name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Refused {
    pub into: ValueId,
    pub reason: Reason,
    pub of: Option<ValueId>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refusal {
    pub node: NodeId,
    pub reason: Reason,
    /// The value refused, where it has a name.
    pub of: Option<ValueId>,
    pub asks: Asks,
}

/// What the judgment believes of a module, read once.
pub struct Believed<'a> {
    pub module: &'a Module,
    pub shape: &'a Shape,
    pub aggregates: &'a BTreeSet<ValueId>,
    pub tags: &'a BTreeMap<ValueId, Constants>,
    pub arities: ReturnArities,
    /// The values some element is read or written at.
    pub indexes: BTreeSet<ValueId>,
    /// The constructors each row is known by: those a literal tag writes, and those a test around a read names.
    pub constructors: BTreeMap<RowId, BTreeSet<u32>>,
    /// The functions that call each function.
    pub callers: BTreeMap<FunctionId, BTreeSet<FunctionId>>,
    /// The calls of a known function each function makes.
    pub calls: BTreeMap<FunctionId, Vec<(NodeId, FunctionId)>>,
    /// The functions that build each row or read a slot of it, by themselves or by a call of an accessor.
    pub handlers: BTreeMap<RowId, BTreeSet<FunctionId>>,
    /// Each function's blocks in the order a run first meets them, every block before those it leads to but for the ways back of a loop.
    pub order: BTreeMap<Block, usize>,
    /// The blocks a run may come back to.
    pub rounds: BTreeSet<Block>,
}

impl<'a> Believed<'a> {
    pub fn of(
        module: &'a Module,
        shape: &'a Shape,
        aggregates: &'a BTreeSet<ValueId>,
        tags: &'a BTreeMap<ValueId, Constants>,
    ) -> Self {
        let mut believed = Believed {
            module,
            shape,
            aggregates,
            tags,
            arities: module.return_arities(),
            indexes: BTreeSet::new(),
            constructors: BTreeMap::new(),
            callers: BTreeMap::new(),
            calls: BTreeMap::new(),
            handlers: BTreeMap::new(),
            order: BTreeMap::new(),
            rounds: BTreeSet::new(),
        };
        for (node, (block, _)) in &shape.place {
            let function = shape.owner[block];
            match &module[*node] {
                Node::LetValue {
                    value: ValueExpr::Row(row, atoms),
                    ..
                } => {
                    believed.handlers.entry(*row).or_default().insert(function);
                    if let Constructor::Tagged(tag) = written_constructor(module, *row, atoms) {
                        believed.constructors.entry(*row).or_default().insert(tag);
                    }
                }
                Node::LetIntrinsic { op, args, .. } => match op {
                    Intrinsic::RowGet(row, _) => {
                        believed.handlers.entry(*row).or_default().insert(function);
                        if let Atom::Value(of) = args[0]
                            && let Some((_, Some(tag), _)) = slot_read(module, shape, of, *node)
                        {
                            believed.constructors.entry(*row).or_default().insert(tag);
                        }
                    }
                    Intrinsic::ListGet | Intrinsic::ListSet => {
                        if let Index::Value(index) = Index::of(&args[1]) {
                            believed.indexes.insert(index);
                        }
                    }
                    _ => {}
                },
                Node::ApplyFun {
                    callee: Callee::Known(callee),
                    ..
                } => {
                    believed
                        .callers
                        .entry(*callee)
                        .or_default()
                        .insert(function);
                    let calls = believed.calls.entry(function).or_default();
                    calls.push((*node, *callee));
                    let read = shape.accessors.range((*callee, 0)..=(*callee, usize::MAX));
                    for (row, _, _) in read.flat_map(|(_, (_, slots))| slots) {
                        believed.handlers.entry(*row).or_default().insert(function);
                    }
                }
                _ => {}
            }
        }
        let after = |block: &Block| shape.successors.get(block).into_iter().flatten().copied();
        for component in strongly_connected(shape.owner.keys().copied(), |block| after(&block)) {
            if component.len() > 1
                || component
                    .iter()
                    .any(|block| after(block).any(|next| next == *block))
            {
                believed.rounds.extend(component);
            }
        }
        for (function, _) in module.live_functions() {
            for block in blocks_in_order(shape, function) {
                believed.order.insert(block, believed.order.len());
            }
        }
        believed
    }

    /// The payload slots on the way down `steps` that are not stated shared, under each constructor the slot may be of: what is shared through one of them is lost with nothing.
    fn payloads<'s>(
        &'s self,
        stated: &'s Stated,
        steps: &'s [Step],
    ) -> impl Iterator<Item = Ask> + 's {
        steps
            .iter()
            .filter_map(|step| match step {
                Step::Slot(row, index) => Some((*row, *index)),
                Step::Field(_) | Step::At(_) => None,
            })
            .flat_map(|(row, index)| {
                let tags = match tagged(self.module, row) {
                    true => self
                        .constructors
                        .get(&row)
                        .into_iter()
                        .flatten()
                        .map(|tag| Some(*tag))
                        .collect(),
                    false => vec![None],
                };
                tags.into_iter().map(move |tag| (row, tag, index))
            })
            .filter(|slot| self.shape.payload.contains(slot) && !stated.slots.contains(slot))
            .map(Ask::Slot)
    }

    /// What of `stated` is of each function itself, but for the slots, which are of no function.
    pub fn by_function(&self, stated: &Stated) -> BTreeMap<FunctionId, Stated> {
        let (module, shape) = (self.module, self.shape);
        let mut of = module
            .live_functions()
            .map(|(function, _)| (function, Stated::default()))
            .collect::<BTreeMap<_, _>>();
        let node_of = |node: &NodeId| shape.owner[&shape.place[node].0];
        for (receiver, takes) in &stated.params {
            let function = match receiver {
                Receiver::Param(function, _) => *function,
                Receiver::ContParam(continuation, _) => shape.owner[&Block::Cont(*continuation)],
            };
            own(&mut of, function).params.insert(*receiver, *takes);
        }
        for (result, handed) in &stated.results {
            own(&mut of, result.0)
                .results
                .insert(*result, handed.clone());
        }
        for value in &stated.shared {
            own(&mut of, shape.home[value]).shared.insert(*value);
        }
        for (node, into) in &stated.rows {
            own(&mut of, node_of(node)).rows.insert(*node, into.clone());
        }
        for node in &stated.lists {
            own(&mut of, node_of(node)).lists.insert(*node);
        }
        for (node, refused) in &stated.refused {
            own(&mut of, node_of(node)).refused.insert(*node, *refused);
        }
        of
    }

    /// Judge one version of `function` once, as `versions` has it.
    pub fn judge(&self, versions: &Versions, function: FunctionId, world: World) -> Vec<Refusal> {
        let stated = versions.of(world);
        let rows = self.shape.writes.get(&function).into_iter().flatten();
        let written = rows
            .filter_map(|node| Some(stated.rows.get(node)?[0].of))
            .collect();
        let mut judge = Judge {
            believed: self,
            versions,
            world,
            stated,
            written,
            function,
            node: self.module[function].body,
            again: false,
            apart: 0,
            refusals: Vec::new(),
        };
        judge.function();
        judge.refusals
    }
}

/// What is stated of `function` itself, among what is of each.
fn own(of: &mut BTreeMap<FunctionId, Stated>, function: FunctionId) -> &mut Stated {
    of.get_mut(&function)
        .expect("what is stated is of a live function")
}

/// The blocks of `function` in reverse postorder.
fn blocks_in_order(shape: &Shape, function: FunctionId) -> Vec<Block> {
    let mut met = BTreeSet::new();
    let mut left = Vec::new();
    let mut work = vec![(Block::Body(function), false)];
    while let Some((block, done)) = work.pop() {
        if done {
            left.push(block);
        } else if met.insert(block) {
            work.push((block, true));
            work.extend(
                shape
                    .successors
                    .get(&block)
                    .into_iter()
                    .flatten()
                    .map(|next| (*next, false)),
            );
        }
    }
    left.reverse();
    left
}

/// What of `versions` stands: judge each version some call reaches, weaken what is refused, and judge again what reads it, until nothing is refused. Nothing is judged of a version no call reached, whose statements stand for nothing.
pub fn settle(believed: &Believed<'_>, mut versions: Versions) -> Versions {
    let shape = believed.shape;
    // What a closure's caller hands it is followed by nothing.
    for (receiver, takes) in &mut versions.base.params {
        if matches!(receiver, Receiver::Param(function, _) if shape.open.contains(function)) {
            *takes = Takes::Shared;
        }
    }
    let mut judged = versions.reached(believed);
    let mut work = judged.clone();
    while !work.is_empty() {
        let refusals = mem::take(&mut work)
            .into_iter()
            .flat_map(|(function, world)| {
                let refused = believed.judge(&versions, function, world);
                refused.into_iter().map(move |refusal| (world, refusal))
            })
            .collect::<Vec<_>>();
        for (world, refusal) in &refusals {
            for ask in &refusal.asks {
                if let Ask::Write(node) = ask {
                    versions
                        .of_mut(*world)
                        .keep(believed.module, *node, refusal);
                }
            }
        }
        let asks = refusals
            .into_iter()
            .flat_map(|(world, refusal)| {
                refusal.asks.into_iter().map(move |ask| match ask {
                    Ask::Callee(met, callee, index) => {
                        (met, Ask::Param(Receiver::Param(callee, index)))
                    }
                    // Both versions read one slot, and share it as one.
                    Ask::Slot(_) => (World::Base, ask),
                    ask => (world, ask),
                })
            })
            .collect::<BTreeSet<_>>();
        let reused = versions.reused.len();
        for (world, ask) in asks {
            versions.weaken(world, ask);
            let everywhere = |functions: &BTreeSet<FunctionId>| {
                let both =
                    |function: &FunctionId| [(*function, World::Base), (*function, World::Reuse)];
                functions
                    .iter()
                    .flat_map(both)
                    .filter(|version| judged.contains(version))
                    .collect::<Vec<_>>()
            };
            work.extend(match ask {
                Ask::Param(Receiver::Param(function, _)) | Ask::Result(function, _) => {
                    let callers = believed.callers.get(&function).map(everywhere);
                    callers
                        .into_iter()
                        .flatten()
                        .chain([(function, world)])
                        .collect()
                }
                Ask::Param(Receiver::ContParam(continuation, _)) => {
                    vec![(shape.owner[&Block::Cont(continuation)], world)]
                }
                Ask::Made(value) => vec![(shape.home[&value], world)],
                Ask::Slot((row, _, _)) => everywhere(&believed.handlers[&row]),
                Ask::Write(node) | Ask::Route(node) => {
                    vec![(shape.owner[&shape.place[&node].0], world)]
                }
                Ask::Callee(..) => panic!("a call's ask is of the version it reaches"),
            });
        }
        // A call sent to a base version may be the first to reach it.
        if versions.reused.len() < reused {
            let reached = versions.reached(believed);
            work.extend(reached.difference(&judged));
            judged.extend(reached);
        }
    }
    versions
}

/// How a slot is stated, as far as its constructor is known.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Held {
    Owned,
    Shared,
    /// Shared under one constructor it may be of and owned under another.
    Either,
}

struct Judge<'a> {
    believed: &'a Believed<'a>,
    versions: &'a Versions,
    world: World,
    /// What is stated of the version being judged.
    stated: &'a Stated,
    /// What some write is made into, whose name is carried while the write may be ahead, though nothing reads it.
    written: BTreeSet<ValueId>,
    function: FunctionId,
    node: NodeId,
    /// Whether a run may come back to the block being walked.
    again: bool,
    /// How many objects the node has set apart.
    apart: usize,
    refusals: Vec<Refusal>,
}

/// The ways out of a block, each with what is known on it.
type Out = Vec<(ContinuationId, State)>;

impl<'a> Judge<'a> {
    fn refuse(&mut self, reason: Reason, name: Name, asks: Asks) {
        let of = match name {
            Name::Of(value) => Some(value),
            Name::Answer(_) | Name::Handed(_) => None,
        };
        assert!(
            !asks.is_empty(),
            "{reason:?} of {name:?} at {} names nothing to weaken",
            self.node
        );
        self.refusals.push(Refusal {
            node: self.node,
            reason,
            of,
            asks,
        });
    }

    /// Where `name` may stand. A constant and what is no object stand nowhere, and a value of another function's is one this function captured.
    fn known(&self, state: &State, name: Name) -> Known {
        let shape = self.believed.shape;
        if let Name::Of(value) = name {
            if !self.believed.aggregates.contains(&value) || shape.constant.contains(&value) {
                return Known::no_object();
            }
            if shape.home[&value] != self.function {
                return Known::shared();
            }
        }
        state
            .names
            .get(&name)
            .unwrap_or_else(|| {
                panic!(
                    "{name:?} is named at {} and nothing is known of it",
                    self.node
                )
            })
            .clone()
    }

    /// The first act of every other: `name` is not lost.
    fn used(&mut self, state: &State, name: Name) -> (bool, BTreeSet<Place>) {
        match self.known(state, name) {
            Known::At { shared, places } => (shared, places),
            Known::Lost(asks) => {
                self.refuse(Reason::Lost, name, asks);
                (false, BTreeSet::new())
            }
        }
    }

    fn uses(&mut self, state: &State, atoms: &[Atom]) {
        for name in atoms.iter().filter_map(Name::of) {
            self.used(state, name);
        }
    }

    /// The places of `name`, which is whole; nothing where it was refused.
    fn lend(&mut self, state: &State, name: Name) -> BTreeSet<Place> {
        let (_, places) = self.used(state, name);
        let asks = places
            .iter()
            .flat_map(|place| state.holes_where(place.root, |hole| place.overlaps(hole)))
            .collect::<Asks>();
        if asks.is_empty() {
            return places;
        }
        self.refuse(Reason::NotWhole, name, asks);
        BTreeSet::new()
    }

    /// Whether some of `places` is under what was lent to the function, which is refused: to the parameter, or, where it is lent for good, to `lifter`.
    fn refuse_lent(&mut self, name: Name, places: &BTreeSet<Place>, lifter: Option<Ask>) -> bool {
        let asks = places
            .iter()
            .filter_map(|place| match place.root {
                Root::Lent(index) => Some(Receiver::Param(self.function, index)),
                _ => None,
            })
            .map(|lent| match (self.stated.params[&lent], lifter) {
                (Takes::LentForGood, Some(lifter)) => lifter,
                _ => Ask::Param(lent),
            })
            .collect::<Asks>();
        let lent = !asks.is_empty();
        if lent {
            self.refuse(Reason::Lent, name, asks);
        }
        lent
    }

    fn share(&mut self, state: &mut State, name: Name) {
        let places = self.lend(state, name);
        if !self.refuse_lent(name, &places, None) {
            state.marks.extend(places);
        }
    }

    fn share_atom(&mut self, state: &mut State, atom: &Atom) {
        if let Some(name) = Name::of(atom) {
            self.share(state, name);
        }
    }

    /// The continuation's lent parameter `name` is, or is read out of: the join that may have brought its places together. None where something goes on to use whole what the parameter is handed ([`Shape::used_whole_past`]): made its owner, it would take the object from there, and what lifts it would be had at that use's cost.
    fn joined(&self, name: Name) -> Option<Ask> {
        let Name::Of(mut value) = name else {
            return None;
        };
        loop {
            match self.believed.shape.defs.get(&value)? {
                Def::ContParam(continuation, index) => {
                    let receiver = Receiver::ContParam(*continuation, *index);
                    let shape = self.believed.shape;
                    return (self.stated.params.get(&receiver) == Some(&Takes::Lent)
                        && !shape.used_whole_past(*continuation, *index))
                    .then_some(Ask::Param(receiver));
                }
                Def::Field(of) | Def::Element(of) => value = *of,
                Def::Param(..) | Def::Construction | Def::Holding | Def::Other => return None,
            }
        }
    }

    /// Set `name` apart for `ask`: the root it now stands under, and nothing where it is no object or was refused.
    fn lift(&mut self, state: &mut State, name: Name, ask: Ask) -> Option<Root> {
        let (shared, places) = self.used(state, name);
        if self.refuse_lent(name, &places, Some(ask)) {
            return None;
        }
        if shared {
            self.refuse(Reason::Held, name, Asks::from([ask]));
            return None;
        }
        let place = match (places.len(), places.first()) {
            (_, None) => return None,
            (1, Some(place)) if place.sure() => place.clone(),
            _ => {
                let asks = Asks::from([self.joined(name).unwrap_or(ask)]);
                self.refuse(Reason::Unsure, name, asks);
                return None;
            }
        };
        if matches!(place.root, Root::Apart(_)) && place.steps.is_empty() {
            self.refuse(Reason::Twice, name, Asks::from([ask]));
            return None;
        }
        if state.marks_under(place.root).any(|mark| place.under(mark)) {
            self.refuse(Reason::Held, name, Asks::from([ask]));
            return None;
        }
        let root = Root::Apart(self.apart);
        self.apart += 1;
        state.lift(&place, root);
        if !place.steps.is_empty() {
            state.holes.entry(place).or_default().insert(ask);
        }
        Some(root)
    }

    fn lift_atom(&mut self, state: &mut State, atom: &Atom, ask: Ask) -> Option<Root> {
        Name::of(atom).and_then(|name| self.lift(state, name, ask))
    }

    /// Hand `name` over whole for `ask`: every name of it or of a part of it is lost.
    fn give(&mut self, state: &mut State, name: Name, ask: Ask) {
        let Some(root) = self.lift(state, name, ask) else {
            return;
        };
        let (believed, stated) = (self.believed, self.stated);
        // A part something else holds, or still names, is a payload's own to share where it stands in one.
        let slots_or_ask = |steps: &[Step]| {
            let slots = believed.payloads(stated, steps).collect::<Asks>();
            match slots.is_empty() {
                true => Asks::from([ask]),
                false => slots,
            }
        };
        let holes = state.holes_where(root, |_| true);
        if !holes.is_empty() {
            self.refuse(Reason::NotWhole, name, holes);
        }
        let marks = state
            .marks_under(root)
            .flat_map(|mark| slots_or_ask(&mark.steps))
            .collect::<Asks>();
        if !marks.is_empty() {
            self.refuse(Reason::PartHeld, name, marks);
        }
        state.lose_whole(root, slots_or_ask);
    }

    /// A run binds `value` again: what stood at it as an index may stand at any.
    fn bind(&self, state: &mut State, value: ValueId, again: bool) {
        if !again || !self.believed.indexes.contains(&value) {
            return;
        }
        let bound = Step::At(Index::Value(value));
        state.every(|place| {
            place.steps.contains(&bound).then(|| {
                let steps = place.steps.iter().map(|step| match *step == bound {
                    true => Step::At(Index::Any),
                    false => *step,
                });
                vec![Place {
                    root: place.root,
                    steps: steps.collect(),
                    deep: place.deep,
                }]
            })
        });
    }

    /// `result` is what the node made, over what stands under `over` where it was made of it.
    fn born(&mut self, state: &mut State, result: ValueId, over: Option<Root>) {
        let made = Root::Made(self.node);
        if self.again {
            state.set_aside(made);
        }
        if let Some(root) = over {
            state.set_down(root, &Place::of(made));
        }
        // Refused as one nothing else holds, it is judged shared from here on, which its next judgment will state.
        let mut here = self
            .refusals
            .iter()
            .rev()
            .take_while(|refusal| refusal.node == self.node);
        let refused = here.any(|refusal| refusal.asks.contains(&Ask::Made(result)));
        let known = match refused {
            true => Known::shared(),
            false => Known::at(made),
        };
        state.names.insert(Name::Of(result), known);
    }

    /// `result` was made of its own and something else holds it.
    fn share_made(&mut self, state: &mut State, result: ValueId) {
        self.share(state, Name::Of(result));
        state.names.insert(Name::Of(result), Known::shared());
    }

    /// How the slot `index` of `row` is stated under `tag`, or, where none is known, under every constructor of the row. A constructor only a computed tag writes has no statement of its own, and holds what one stored that knew none.
    ///
    /// It is the one place where what is stated of a slot decides an answer, so a function that asks is one [`settle`] judges again when that changes.
    fn held(&self, row: RowId, tag: Option<u32>, index: usize) -> Held {
        let handlers = self.believed.handlers.get(&row);
        assert!(
            handlers.is_some_and(|handlers| handlers.contains(&self.function)),
            "{} reads how {row} is stated, and is not judged again with it",
            self.function
        );
        let shared = |tag: Option<u32>| self.stated.slots.contains(&(row, tag, index));
        let of = |shared: bool| match shared {
            true => Held::Shared,
            false => Held::Owned,
        };
        if !tagged(self.believed.module, row) {
            assert_eq!(tag, None, "{row} has one constructor, which no tag names");
            return of(shared(None));
        }
        let known = self.believed.constructors.get(&row);
        if let Some(tag) = tag
            && known.is_some_and(|known| known.contains(&tag))
        {
            return of(shared(Some(tag)));
        }
        let tags = known.into_iter().flatten();
        let stated = tags.map(|tag| shared(Some(*tag))).collect::<BTreeSet<_>>();
        match (stated.contains(&true), stated.contains(&false)) {
            (true, true) => Held::Either,
            (shared, _) => of(shared),
        }
    }

    /// What a read of `step` out of `places` answers.
    fn read(
        &self,
        state: &State,
        (shared, places): (bool, &BTreeSet<Place>),
        step: Step,
        held: Held,
    ) -> Known {
        let read = places
            .iter()
            .map(|place| place.then(step))
            .collect::<BTreeSet<_>>();
        let lifters = read
            .iter()
            .flat_map(|place| state.holes_where(place.root, |hole| place.under(hole)))
            .collect::<Asks>();
        if !lifters.is_empty() {
            let slots = self
                .believed
                .payloads(self.stated, &[step])
                .collect::<Asks>();
            return Known::Lost(match slots.is_empty() {
                true => lifters,
                false => slots,
            });
        }
        Known::At {
            shared: shared || held != Held::Owned && !read.is_empty(),
            places: match held {
                Held::Shared => BTreeSet::new(),
                Held::Owned | Held::Either => read,
            },
        }
    }

    fn row(&mut self, state: &mut State, result: ValueId, row: RowId, atoms: &[Atom]) {
        let Believed {
            module,
            shape,
            tags,
            ..
        } = *self.believed;
        let node = self.node;
        let shared = self.stated.shared.contains(&result);
        let write = self.stated.rows.get(&node).map(|into| &into[0]);
        if shared && write.is_none() {
            return self.all_shared(state, result, atoms);
        }

        let tag = match written_constructor(module, row, atoms) {
            Constructor::Tagged(tag) => Some(tag),
            Constructor::Only | Constructor::Computed => None,
        };
        let mut into = None;
        let mut kept = BTreeSet::new();
        let mut was = None;
        if let Some(rebuild) = write {
            let (of, ask) = (Name::Of(rebuild.of), Asks::from([Ask::Write(node)]));
            if !clear_of_constants(module, shape, tags, rebuild.of, Some(row), node) {
                self.refuse(Reason::Constant, of, ask.clone());
            }
            was = guard(module, shape, row, rebuild.of, node);
            kept.extend(0..atoms.len());
            for (slot, _) in &rebuild.slots {
                kept.remove(slot);
            }
            if written(module, shape, rebuild.of, row, atoms, was)
                .iter()
                .any(|(slot, _)| kept.contains(slot))
            {
                self.refuse(Reason::NotKept, of, ask.clone());
            }
            into = match self.known(state, of) {
                // Nothing but the write names the value here, so where a call, a jump or a store has taken it by now, the write goes and what took it stays. Where another write has, that one is given up first: it may be one no run may make, as on the way back to the read of a loop, and this one stands without it.
                Known::Lost(took) => {
                    let writes = took
                        .into_iter()
                        .filter(|took| matches!(took, Ask::Write(_)))
                        .collect::<Asks>();
                    let given_up = match writes.is_empty() {
                        true => ask.clone(),
                        false => writes,
                    };
                    self.refuse(Reason::Lost, of, given_up);
                    None
                }
                Known::At { .. } => self.lift(state, of, Ask::Write(node)),
            };
            if let Some(root) = into {
                state.lose(root, &ask);
            }
        }

        // Every value is lifted before any is set down, since the two may be one object.
        let mut put = Vec::new();
        for (index, atom) in atoms.iter().enumerate() {
            if kept.contains(&index) {
                continue;
            }
            let held = self.held(row, tag, index);
            if shared || held != Held::Owned {
                self.share_atom(state, atom);
                put.push((index, None, held == Held::Either));
                continue;
            }
            let slot = (row, tag, index);
            let ask = match shape.payload.contains(&slot) {
                true => Ask::Slot(slot),
                false => Ask::Made(result),
            };
            put.push((index, self.lift_atom(state, atom, ask), false));
        }
        if let Some(root) = into {
            for (index, _, _) in &put {
                let slot = Place::of(root).then(Step::Slot(row, *index));
                state.put_out(&slot, Root::PutOut(node, *index));
            }
        }
        self.born(state, result, into);
        let slot = |index: usize| Place::of(Root::Made(node)).then(Step::Slot(row, index));
        for (index, root, marked) in put {
            if let Some(root) = root {
                state.set_down(root, &slot(index));
            }
            if marked {
                state.marks.insert(slot(index));
            }
        }
        if into.is_some() {
            for index in kept {
                let now = self.held(row, tag, index);
                if now == Held::Either || now != self.held(row, was, index) {
                    state.marks.insert(slot(index));
                }
            }
        }
        if shared {
            self.share_made(state, result);
        }
    }

    /// `result` is made of `atoms` and something else holds it, so something else holds each of them.
    fn all_shared(&mut self, state: &mut State, result: ValueId, atoms: &[Atom]) {
        for atom in atoms {
            self.share_atom(state, atom);
        }
        state.names.insert(Name::Of(result), Known::shared());
    }

    /// A tuple or a list of `atoms`, each at the step `at` answers for its place.
    fn holding(
        &mut self,
        state: &mut State,
        result: ValueId,
        atoms: &[Atom],
        at: impl Fn(usize) -> Step,
    ) {
        if self.stated.shared.contains(&result) {
            return self.all_shared(state, result, atoms);
        }
        let put = atoms
            .iter()
            .map(|atom| self.lift_atom(state, atom, Ask::Made(result)))
            .collect::<Vec<_>>();
        self.born(state, result, None);
        for (index, root) in put.into_iter().enumerate() {
            if let Some(root) = root {
                state.set_down(root, &Place::of(Root::Made(self.node)).then(at(index)));
            }
        }
    }

    /// Lift the list `atom` for an operation made of it, which may answer its storage: every name of the list itself is lost.
    fn lift_list(&mut self, state: &mut State, atom: &Atom, ask: Ask) -> Option<Root> {
        let root = self.lift_atom(state, atom, ask);
        if let Some(root) = root {
            state.lose(root, &Asks::from([ask]));
        }
        root
    }

    fn list(&mut self, state: &mut State, result: ValueId, op: Intrinsic, args: &[Atom]) {
        let Believed {
            module,
            shape,
            tags,
            ..
        } = *self.believed;
        let node = self.node;
        let shared = self.stated.shared.contains(&result);
        let write = self.stated.lists.contains(&node);
        if shared && !write {
            return self.all_shared(state, result, args);
        }

        let ask = match write {
            true => Ask::Write(node),
            false => Ask::Made(result),
        };
        let made = Place::of(Root::Made(node));
        match op {
            Intrinsic::ListSet => {
                if let (true, Atom::Value(list)) = (write, &args[0])
                    && !clear_of_constants(module, shape, tags, *list, None, node)
                {
                    self.refuse(Reason::Constant, Name::Of(*list), Asks::from([ask]));
                }
                let list = self.lift_list(state, &args[0], ask);
                let element = match shared {
                    true => {
                        self.share_atom(state, &args[2]);
                        None
                    }
                    false => self.lift_atom(state, &args[2], Ask::Made(result)),
                };
                let at = Step::At(Index::of(&args[1]));
                if let Some(root) = list {
                    state.put_out(&Place::of(root).then(at), Root::PutOut(node, 0));
                }
                self.born(state, result, list);
                if let Some(root) = element {
                    state.set_down(root, &made.then(at));
                }
            }
            Intrinsic::ListAppend => {
                let list = self.lift_list(state, &args[0], ask);
                let element = self.lift_atom(state, &args[1], ask);
                self.born(state, result, list);
                if let Some(root) = element {
                    state.set_down(root, &made.then(Step::At(Index::Any)));
                }
            }
            Intrinsic::ListSettle => {
                let list = self.lift_list(state, &args[0], ask);
                self.born(state, result, list);
            }
            Intrinsic::ListSlice | Intrinsic::ListRest => {
                let list = self.lift_list(state, &args[0], ask);
                if let Some(root) = list {
                    self.drop_elements(state, root, Index::of(&args[1]));
                }
                self.born(state, result, list);
            }
            Intrinsic::ListConcat(_) | Intrinsic::ListFlat(_) => {
                let lists = args
                    .iter()
                    .filter_map(|atom| self.lift_list(state, atom, ask))
                    .collect::<BTreeSet<_>>();
                self.born(state, result, None);
                for list in lists {
                    state.every_under(list, |place| {
                        let below = place.steps.iter().skip(1).copied();
                        let element = place.steps.first().map(|_| Step::At(Index::Any));
                        Some(vec![Place {
                            root: made.root,
                            steps: element.into_iter().chain(below).collect(),
                            deep: place.deep,
                        }])
                    });
                }
            }
            other => panic!(
                "{other:?} at {node} is no operation that answers a list before writes are placed"
            ),
        }
        if shared {
            self.share_made(state, result);
        }
    }

    /// The list at `root` loses its elements before `start`: each that may be one of them stands in what the operation put out, at the index it had there, and each that may be past them at an index not known.
    fn drop_elements(&self, state: &mut State, root: Root, start: Index) {
        let out = Root::PutOut(self.node, 0);
        if self.again {
            state.set_aside(out);
        }
        state.every_under(root, |place| {
            if place.steps.is_empty() && !place.deep {
                return None;
            }
            let dropped = Place {
                root: out,
                ..place.clone()
            };
            let mut kept = place.clone();
            if let Some(first) = kept.steps.first_mut() {
                *first = Step::At(Index::Any);
            }
            Some(match (place.steps.first(), start) {
                (Some(Step::At(Index::Literal(at))), Index::Literal(start)) if *at < start => {
                    vec![dropped]
                }
                _ => vec![kept, dropped],
            })
        });
    }

    /// Enter `target` with `args`, one for each of its parameters and nothing for what is no value.
    fn jump(&mut self, mut state: State, target: ContinuationId, args: &[Option<Name>]) -> State {
        let params = &self.believed.module[target].params;
        let taken = |index: usize| {
            self.stated
                .params
                .get(&Receiver::ContParam(target, index))
                .copied()
        };
        let mut given = Vec::new();
        for (index, name) in args.iter().enumerate() {
            if let (Some(Takes::Owned), Some(name)) = (taken(index), name) {
                let ask = Ask::Param(Receiver::ContParam(target, index));
                given.push((index, self.lift(&mut state, *name, ask)));
            }
        }
        for (index, name) in args.iter().enumerate() {
            let known = match (taken(index), name) {
                (Some(Takes::Shared), Some(name)) => {
                    self.share(&mut state, *name);
                    Known::shared()
                }
                (Some(Takes::Shared), None) => Known::shared(),
                (Some(Takes::Lent | Takes::LentForGood), Some(name)) => self.known(&state, *name),
                (Some(Takes::Owned | Takes::Lent | Takes::LentForGood), None) => Known::no_object(),
                (Some(Takes::Owned), Some(_)) | (None, _) => continue,
            };
            state.names.insert(Name::Handed(index), known);
        }
        // The parameters' last round is set aside before anything of this one is set down.
        let again = self.believed.rounds.contains(&Block::Cont(target));
        if again {
            for (index, param) in params.iter().enumerate() {
                state.set_aside(Root::Entered(target, index));
                self.bind(&mut state, *param, again);
            }
        }
        for (index, root) in given {
            let entered = Root::Entered(target, index);
            let known = match root {
                Some(root) => {
                    state.set_down(root, &Place::of(entered));
                    Known::at(entered)
                }
                None => Known::no_object(),
            };
            state.names.insert(Name::Handed(index), known);
        }

        let live = &self.believed.shape.live_in[&Block::Cont(target)];
        let names = mem::take(&mut state.names);
        state.names = names.renamed(|name| match name {
            Name::Of(value) => ((live.contains(&value) || self.written.contains(&value))
                && !params.contains(&value))
            .then_some(name),
            Name::Handed(index) => Some(Name::Of(params[index])),
            Name::Answer(_) => None,
        });
        state.entered()
    }

    /// Hand `args` back to the function's caller.
    fn hand_back(&mut self, mut state: State, args: &[Option<Name>]) {
        let named = args
            .iter()
            .enumerate()
            .filter_map(|(index, name)| name.map(|name| (index, name)));
        for (index, name) in named.clone() {
            let ask = Ask::Result(self.function, index);
            match &self.stated.results[&(self.function, index)] {
                HandedBack::Owned => self.give(&mut state, name, ask),
                HandedBack::Read { param, slots } => {
                    self.used(&state, name);
                    if !self.is_read(name, *param, slots) {
                        self.refuse(Reason::NotRead, name, Asks::from([ask]));
                    }
                }
                HandedBack::Shared => {}
            }
        }
        for (index, name) in named {
            if self.stated.results[&(self.function, index)] == HandedBack::Shared {
                self.share(&mut state, name);
            }
        }
    }

    /// Whether `name` is bound by a read of one of `slots` off the parameter at `param` itself.
    fn is_read(&self, name: Name, param: usize, slots: &BTreeSet<SlotKey>) -> bool {
        let Believed { module, shape, .. } = self.believed;
        let Name::Of(value) = name else {
            return false;
        };
        let of = module[self.function].params[param];
        matches!(shape.defs[&value], Def::Field(holder) if holder == of)
            && slot_read(module, shape, of, shape.binder[&value])
                .is_some_and(|slot| slots.contains(&slot))
    }

    fn transfer(
        &mut self,
        state: State,
        target: ContinuationId,
        args: &[Option<Name>],
        out: &mut Out,
    ) {
        if self.believed.module[self.function].return_cont == target {
            self.hand_back(state, args);
        } else {
            let entered = self.jump(state, target, args);
            out.push((target, entered));
        }
    }

    /// Resume `return_to` with what `answers` says of each of its results.
    fn resume(
        &mut self,
        state: &mut State,
        return_to: ContinuationId,
        mut answers: impl FnMut(&mut Self, &mut State, usize) -> Known,
        out: &mut Out,
    ) {
        let results = match self.believed.module.continuation(return_to) {
            Some(continuation) => continuation.params.len(),
            None => self.believed.arities.of(self.function),
        };
        let names = (0..results)
            .map(|index| {
                let known = answers(self, state, index);
                state.names.insert(Name::Answer(index), known);
                Some(Name::Answer(index))
            })
            .collect::<Vec<_>>();
        self.transfer(mem::take(state), return_to, &names, out);
    }

    /// A node that hands `args` where nothing follows them, and is answered from there.
    fn outside(
        &mut self,
        state: &mut State,
        args: &[Atom],
        return_to: ContinuationId,
        out: &mut Out,
    ) {
        for atom in args {
            self.share_atom(state, atom);
        }
        self.resume(state, return_to, |_, _, _| Known::shared(), out);
    }

    fn call(
        &mut self,
        state: &mut State,
        callee: FunctionId,
        args: &[Atom],
        return_to: ContinuationId,
        out: &mut Out,
    ) {
        let node = self.node;
        let world = match self.versions.reused.contains(&(node, self.world)) {
            true => World::Reuse,
            false => World::Base,
        };
        let met = self.versions.of(world);
        let params = &self.believed.module[callee].params;
        let taken = args
            .iter()
            .enumerate()
            .filter_map(|(index, atom)| {
                // A reuse version is for the parameters it takes apart: one of those not to be had sends the call to the base version, and any other is the version's to do without.
                let ask = match world == World::Reuse && self.believed.shape.apart(params[index]) {
                    true => Ask::Route(node),
                    false => Ask::Callee(world, callee, index),
                };
                let takes = met.params.get(&Receiver::Param(callee, index))?;
                Some((Name::of(atom)?, ask, *takes))
            })
            .collect::<Vec<_>>();
        // What the callee is given it may write into, so it is given before what the callee only reads is looked at.
        for (name, ask, _) in taken.iter().filter(|(_, _, taken)| *taken == Takes::Owned) {
            self.give(state, *name, *ask);
        }
        for (name, _, _) in taken.iter().filter(|(_, _, taken)| *taken == Takes::Shared) {
            self.share(state, *name);
        }
        for (name, _, taken) in &taken {
            if matches!(taken, Takes::Lent | Takes::LentForGood) {
                self.lend(state, *name);
            }
        }
        self.resume(
            state,
            return_to,
            |judge, state, index| match &met.results[&(callee, index)] {
                HandedBack::Owned => {
                    let root = Root::Answered(node, index);
                    if judge.again {
                        state.set_aside(root);
                    }
                    Known::at(root)
                }
                HandedBack::Shared => Known::shared(),
                HandedBack::Read { param, slots } => {
                    let Some(name) = Name::of(&args[*param]) else {
                        return Known::no_object();
                    };
                    let (shared, places) = match judge.known(state, name) {
                        Known::At { shared, places } => (shared, places),
                        lost @ Known::Lost(_) => return lost,
                    };
                    let mut answer = Known::no_object();
                    for (row, tag, slot) in slots {
                        let held = judge.held(*row, *tag, *slot);
                        let step = Step::Slot(*row, *slot);
                        answer.join(judge.read(state, (shared, &places), step, held));
                    }
                    answer
                }
            },
            out,
        );
    }

    /// Walk the block that begins at `start`, and answer the ways out of it.
    fn walk(&mut self, start: NodeId, mut state: State) -> Out {
        let Believed { module, shape, .. } = *self.believed;
        let state = &mut state;
        let mut out = Out::new();
        self.node = start;
        loop {
            self.apart = 0;
            let node = self.node;
            match &module[node] {
                Node::LetValue {
                    result,
                    value,
                    next,
                } => {
                    self.bind(state, *result, self.again);
                    match value {
                        ValueExpr::Literal(_) => {}
                        _ if shape.constant.contains(result) => {}
                        ValueExpr::Row(row, atoms) => self.row(state, *result, *row, atoms),
                        ValueExpr::Tuple(atoms) => self.holding(state, *result, atoms, Step::Field),
                        ValueExpr::List(atoms) => self.holding(state, *result, atoms, |index| {
                            Step::At(u32::try_from(index).map_or(Index::Any, Index::Literal))
                        }),
                        ValueExpr::Rebuilt { .. } => {
                            panic!("{node} is a write placed before the writes were judged")
                        }
                    }
                    self.node = *next;
                }
                Node::LetIntrinsic {
                    result,
                    op,
                    args,
                    next,
                } => {
                    match Handling::of(*op) {
                        Handling::Part => {
                            let known = self.part(state, *op, args);
                            self.bind(state, *result, self.again);
                            if self.believed.aggregates.contains(result) {
                                state.names.insert(Name::Of(*result), known);
                            }
                        }
                        Handling::Use => {
                            self.uses(state, args);
                            self.bind(state, *result, self.again);
                        }
                        Handling::Set | Handling::Append | Handling::Lists => {
                            self.list(state, *result, *op, args);
                        }
                    }
                    self.node = *next;
                }
                Node::LetFun { body, .. } => {
                    for value in shape.captures.get(&node).into_iter().flatten() {
                        self.share(state, Name::Of(*value));
                    }
                    self.node = *body;
                }
                Node::LetCont { body, .. } => self.node = *body,
                Node::ApplyFun {
                    callee,
                    args,
                    return_to,
                } => {
                    match callee {
                        Callee::Known(callee) => {
                            self.call(state, *callee, args, *return_to, &mut out)
                        }
                        Callee::Closure(_) => self.outside(state, args, *return_to, &mut out),
                    }
                    return out;
                }
                Node::Foreign {
                    args, return_to, ..
                }
                | Node::Cell {
                    args, return_to, ..
                }
                | Node::Box {
                    args, return_to, ..
                }
                | Node::Intrinsic {
                    args, return_to, ..
                } => {
                    self.outside(state, args, *return_to, &mut out);
                    return out;
                }
                Node::ApplyCont(edge) => {
                    self.edge(mem::take(state), edge, &mut out);
                    return out;
                }
                Node::Switch {
                    scrutinee,
                    cases,
                    default,
                } => {
                    self.uses(state, slice::from_ref(scrutinee));
                    for edge in cases.values().chain(default) {
                        self.edge(state.clone(), edge, &mut out);
                    }
                    return out;
                }
                Node::Halt { args, .. } => {
                    for name in args.iter().filter_map(Name::of) {
                        self.lend(state, name);
                    }
                    return out;
                }
                Node::Panic(_) | Node::Unreachable => return out,
            }
        }
    }

    fn edge(&mut self, state: State, edge: &Edge, out: &mut Out) {
        let args = edge.args.iter().map(Name::of).collect::<Vec<_>>();
        self.transfer(state, edge.target, &args, out);
    }

    /// What a projection answers.
    fn part(&mut self, state: &State, op: Intrinsic, args: &[Atom]) -> Known {
        let Some(name) = Name::of(&args[0]) else {
            return Known::no_object();
        };
        let (shared, places) = self.used(state, name);
        let (step, held) = match op {
            Intrinsic::RowGet(row, index) => {
                let tag = match name {
                    Name::Of(value) => guard(
                        self.believed.module,
                        self.believed.shape,
                        row,
                        value,
                        self.node,
                    ),
                    Name::Answer(_) | Name::Handed(_) => None,
                };
                (Step::Slot(row, index), self.held(row, tag, index))
            }
            Intrinsic::TupleGet(index) => (Step::Field(index), Held::Owned),
            Intrinsic::ListGet => (Step::At(Index::of(&args[1])), Held::Owned),
            other => panic!("{other:?} reads no part"),
        };
        self.read(state, (shared, &places), step, held)
    }

    /// Judge the function until nothing more is known where any continuation is entered. What a block refuses is what it refuses the last time it is walked.
    fn function(&mut self) {
        let module = self.believed.module;
        let definition = &module[self.function];
        let mut handed = State::default();
        for (index, param) in definition.params.iter().enumerate() {
            let known = match self
                .stated
                .params
                .get(&Receiver::Param(self.function, index))
            {
                Some(Takes::Lent | Takes::LentForGood) => Known::at(Root::Lent(index)),
                Some(Takes::Owned) => Known::at(Root::Given(index)),
                Some(Takes::Shared) => Known::shared(),
                None => continue,
            };
            handed.names.insert(Name::Of(*param), known);
        }
        let mut entered = BTreeMap::<ContinuationId, State>::new();
        let mut refused = BTreeMap::<usize, Vec<Refusal>>::new();
        let body = Block::Body(self.function);
        let mut work = BTreeMap::from([(self.believed.order[&body], body)]);
        while let Some((order, block)) = work.pop_first() {
            let (start, state) = match block {
                Block::Body(_) => (definition.body, handed.clone()),
                Block::Cont(target) => (module[target].body, entered[&target].clone()),
            };
            self.again = self.believed.rounds.contains(&block);
            let out = self.walk(start, state);
            refused.insert(order, mem::take(&mut self.refusals));
            for (target, state) in out {
                let gained = match entered.entry(target) {
                    btree_map::Entry::Occupied(mut known) => known.get_mut().join(state),
                    btree_map::Entry::Vacant(known) => {
                        known.insert(state);
                        true
                    }
                };
                if gained {
                    let block = Block::Cont(target);
                    work.insert(self.believed.order[&block], block);
                }
            }
        }
        self.refusals = refused.into_values().flatten().collect();
    }
}

#[cfg(test)]
mod drawn_tests;

#[cfg(test)]
mod fault_tests;

#[cfg(test)]
mod rule_tests;

#[cfg(test)]
mod search_tests;

#[cfg(test)]
mod test_support;
