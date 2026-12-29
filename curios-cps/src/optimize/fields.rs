//! Continuation scalar replacement: a tuple that travels a join point as one aggregate parameter becomes that many field parameters, and the record in [`FieldGroup`](crate::FieldGroup) is what makes the change a fact of the program.
//!
//! Admission composes two halves (see `documentation/design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md`): the backward half says every use of the parameter is a projection or an eligible transfer (`demands`, `Projected`), and the forward half says every flow reaching it is a construction or an alias of one (`origins`, `Constructed`). Loop backedges are the central case rather than an exclusion — an edge carrying the join's own parameter reads as the constructions that entered it, which is precisely what the forward fixpoint establishes.
//!
//! **A flow of several widths is the same rewrite at the widest.** Where the structural tuples reaching a parameter disagree about arity, the region travels as the widest, and each narrower edge carries its own fields followed by filler; a family's row is one width already, since explication pads every construction to it. The per-edge width is the same forward fact read at that edge's argument, so a projection is never emitted past what a construction carries.
//!
//! What makes the filler safe is that it *inhabits* the slot with what the field would hold, not that nothing reads it. Unreadness would not justify it: the value is passed, and an edge into a raw-carried parameter coerces every argument to that carrier before the discriminant is consulted, so a zero at a guessed carrier traps on the `ref.cast`. Explication pads a register slot with its zero literal and a reference slot with [`Atom::Filler`], which every reference position admits as null; the one carrier not known here — a parameter the analysis later raises into a register — is the emitter's, and it materialises the filler as that register's zero. It inhabits the slot alone: nothing reads a filler ([`Atom::Filler`]).
//!
//! The rewrite is three local edits, and the existing chain finishes the job, exactly as `split_returns` works: the parameter list is spliced and the group recorded; the continuation's head rebuilds the aggregate from the new field parameters and every occurrence of the old parameter is redirected to that rebuild; and every incoming edge projects its argument into fields above the jump. Projection forwarding then collapses the inserted reads through the constructions they see, dead-binding elimination removes the constructions nothing reads any more — and the head rebuild survives exactly where a whole-value use survives, which makes it the materialization boundary the cost contract prescribes rather than a leak. For a flow of several widths that materialization is *wider* than the construction that travelled, which is the one place the rewrite spends rather than saves: a surviving whole-value use of a narrow construction gets its widest sibling's object. It is bounded by the same demand condition that admits the region at all — every use a projection or an eligible transfer — so the rebuild survives only where a boundary the region cannot cross keeps it.
//!
//! Resume continuations are excluded: their parameter list is the call interface the return protocol owns. Splitting inside an already-recorded group is declined, so a continuation's parameter is taken apart once and one level deep, and no count holds how wide: a loop's state of sixty fields travels as its fields, as one of six does. A parameter some jump hands on to a call is held to what a call may hand ([`CALL_PARAMETER_LIMIT`]).

#[cfg(test)]
mod tests;

use {
    crate::{
        Atom, CALL_PARAMETER_LIMIT, CallAnalysis, Callee, Continuation, ContinuationId, Demand,
        Edge, FunctionId, Intrinsic, IntrinsicBinding, KnownCall, Literal, Module, Node, NodeId,
        Origin, RowId, Transfer, ValueExpr, ValueId, WindowFamily, atoms, demand_of,
        visit_atoms_mut,
    },
    curios_common::recurse,
    std::collections::{BTreeMap, BTreeSet},
};

/// One admitted split: which parameter of which continuation, and the width every flow travels at — the widest construction reaching it, which is the region's own arity where they agree and the widest tuple's where they do not.
struct Split {
    continuation: ContinuationId,
    position: usize,
    param: ValueId,
    width: usize,
    /// Whether a call is handed the parameter whole ([`handed_to_calls`]), which holds the split to [`CALL_PARAMETER_LIMIT`].
    to_call: bool,
    /// The row, where every flow into the parameter is a variant construction of one. Carried from the same origin fact that gave the width, so the head rebuild and the per-edge projections stay in the vocabulary the reads below them use — a variant rebuilt as a structural tuple would trap at the next exact cast.
    row: Option<RowId>,
}

/// Whether a site may take `source` apart into fields.
///
/// A source the fixpoint reports at several widths is a merged tuple flow whose width is undecided *there*, so no fixed number of projections is safe: the widest reads past a narrower construction and traps, and the narrowest drops fields the wider one carries. Such a source is a region of its own, and a round that splits it first turns it into a materialization of one settled width — which is why this is a decline rather than a disqualification. The region's own parameter is the exception it looks like: by the time the edges are rewritten it names the head rebuild, whose width is the region's by construction.
fn takeable(origins: &BTreeMap<ValueId, Origin>, param: ValueId, source: &Atom) -> bool {
    match source {
        Atom::Value(value) => *value == param || origins.get(value).is_none_or(Origin::is_settled),
        Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => false,
    }
}

/// The construction a rebuild emits: the row's own, where one was carried, and a structural tuple otherwise.
fn rebuild_of(row: Option<RowId>, fields: &[ValueId]) -> ValueExpr {
    let atoms = fields.iter().copied().map(Atom::Value).collect();
    match row {
        Some(row) => ValueExpr::Row(row, atoms),
        None => ValueExpr::Tuple(atoms),
    }
}

/// The projection a split emits, in the vocabulary its source was built in.
fn projection_of(row: Option<RowId>, index: usize) -> Intrinsic {
    match row {
        Some(row) => Intrinsic::RowGet(row, index),
        None => Intrinsic::TupleGet(index),
    }
}

/// What says that a read put ahead of a transfer meets an operand it can read.
///
/// A slot of a family's row holds what its constructor put there: constructors of unlike fields share it, and one narrower than the row leaves it a filler. The tag alone says which, and once the row travels as its fields nothing beside a field says it is read under that tag. So a read moved above a jump runs before any test the target makes, over whatever the slot holds, and an operation that is total over what its type admits ([`Intrinsic::effect`]) traps there as any other does.
#[derive(Debug, Clone, Copy)]
enum Ahead {
    /// Every value that reaches the operand is a construction of at least this many fields, by the forward fixpoint ([`Origin::settled_width`]).
    Constructed(usize),
    /// Every value that reaches the operand is a rope of the row read, by the forward fixpoint ([`Origin::rope`]): what made it, or every edge binding it handing one, so there is nothing of another kind for the read to meet.
    Rope,
    /// The operand's binder states it a rope of the row read ([`stated`]): its type says so of every value it holds, in every run that reaches the binder's scope, which the transfer handing it on is inside. A slot parameter is no binder erasure wrote, and states nothing.
    Stated,
    /// Every path from the transfer's target reads the operand so before any call ([`awaited`]), so a run this read stops is one that read would have stopped. That is said of the runs that make the transfer and of no other, so on a switch's edge the read stands in a landing of the edge's own ([`land`]), which the switch's other arms never enter.
    Awaited,
}

/// A read put ahead of a transfer that hands its operand, or a part of it, on: `result` is what `op` reads of `source`.
struct EarlyRead {
    result: ValueId,
    op: Intrinsic,
    source: Atom,
    ahead: Ahead,
}

impl EarlyRead {
    /// The read, going on to `next`: the one way this pass puts an operation of its own ahead of a transfer.
    fn into_node(self, next: NodeId) -> Node {
        match (self.op, self.ahead) {
            (
                Intrinsic::TupleGet(index) | Intrinsic::RowGet(_, index),
                Ahead::Constructed(width),
            ) if index < width => {}
            (
                Intrinsic::BytesLen | Intrinsic::ListLen,
                Ahead::Rope | Ahead::Stated | Ahead::Awaited,
            ) => {}
            (op, ahead) => {
                panic!("{op:?} is put ahead of a transfer on {ahead:?}, which does not license it")
            }
        }
        Node::LetIntrinsic {
            result: self.result,
            op: self.op,
            args: vec![self.source],
            next,
        }
    }
}

/// `values`, and each value `sources` brings to one of them, however many steps away.
fn with_sources(
    mut values: BTreeSet<ValueId>,
    sources: &BTreeMap<ValueId, Vec<ValueId>>,
) -> BTreeSet<ValueId> {
    let mut work = values.iter().copied().collect::<Vec<_>>();
    while let Some(value) = work.pop() {
        for &source in sources.get(&value).map_or(&[][..], Vec::as_slice) {
            if values.insert(source) {
                work.push(source);
            }
        }
    }

    values
}

/// Every value a call is handed whole: each argument of one, and each value a jump hands to a parameter that is itself such a value.
fn handed_to_calls(module: &Module) -> BTreeSet<ValueId> {
    let mut sources = BTreeMap::<ValueId, Vec<ValueId>>::new();
    let mut handed = BTreeSet::new();
    for (_, node) in module.live_nodes() {
        if let Node::ApplyFun { args, .. } = node {
            handed.extend(args.iter().filter_map(|atom| match atom {
                Atom::Value(value) => Some(*value),
                Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => None,
            }));
        }
        for edge in edges_of(node) {
            // A function's return has no parameters here.
            let Some(target) = module.continuation(edge.target) else {
                continue;
            };
            for (param, atom) in target.params.iter().zip(&edge.args) {
                if let Atom::Value(value) = atom {
                    sources.entry(*param).or_default().push(*value);
                }
            }
        }
    }

    with_sources(handed, &sources)
}

/// Every admissible split, in deterministic order: continuations by identity, positions ascending within each.
fn admit(module: &Module, origins: &BTreeMap<ValueId, Origin>) -> Vec<Split> {
    let demands = module.demands();
    let handed = handed_to_calls(module);

    // A resume's parameters are the call interface the return protocol owns, whatever their demand says.
    let resumes = resume_targets(module);

    // Every edge into each continuation, so the per-position source check below is one pass rather than one per candidate parameter.
    let mut incoming = BTreeMap::<ContinuationId, Vec<&Edge>>::new();
    for (_, node) in module.live_nodes() {
        for edge in edges_of(node) {
            incoming.entry(edge.target).or_default().push(edge);
        }
    }

    let mut admitted = Vec::new();
    for (continuation, definition) in module.live_continuations() {
        if resumes.contains(&continuation) {
            continue;
        }
        for (position, &param) in definition.params.iter().enumerate() {
            if grouped(module, continuation, position) {
                continue;
            }
            let Some(width) = origins.get(&param).and_then(Origin::width) else {
                continue;
            };
            let Demand::Projected(read) = demand_of(&demands, param) else {
                continue;
            };
            if width == 0 || read.last().is_some_and(|&last| last >= width) {
                continue;
            }
            let to_call = handed.contains(&param);
            if to_call && definition.params.len() - 1 + width > CALL_PARAMETER_LIMIT {
                continue;
            }
            if !incoming
                .get(&continuation)
                .map_or(&[][..], Vec::as_slice)
                .iter()
                .all(|edge| {
                    edge.args
                        .get(position)
                        .is_some_and(|atom| takeable(origins, param, atom))
                })
            {
                continue;
            }
            admitted.push(Split {
                continuation,
                position,
                param,
                width,
                to_call,
                row: origins.get(&param).and_then(Origin::row),
            });
        }
    }
    admitted
}

/// Each node of `carriers` holding an edge into `split`'s continuation, with the value each such edge hands at the split's position, in the order of its edges, where `split`, admitted against the snapshot `origins`, still holds on the live module after the splits applied before it in the same sweep.
///
/// The sweep reuses one snapshot for every split, which is `inline_known_calls`' shape, and what keeps that honest is that a fresh value *declines* here where the rewrite below could *assume*. An earlier split's head rebuild is absent from the snapshot. Outside a sweep that absence means a value the fixpoint never reached, and the rewrite reads the region's full width for it; in a sweep the rebuild may be standing on an edge into this very candidate — it stands for the earlier split's parameter once the sweep's edits are made ([`SplitEdits::finish`]), so an edge handing that parameter on is one — at its own region's width rather than this one's, and projecting it at this width would read past a narrower construction. So every incoming argument must be this parameter or a value the snapshot holds a fact for, and whatever an earlier split put there waits for the next round's facts. That wait is the one genuine dependency between two splits, and the only one that costs a round.
///
/// The live parameter list is re-read for the same reason: an earlier split of the same continuation at a higher position has already grown it, and what a call may hand is asked of the list as it stands.
fn still_admissible(
    module: &Module,
    origins: &BTreeMap<ValueId, Origin>,
    carriers: &[NodeId],
    edits: &SplitEdits,
    split: &Split,
) -> Option<Vec<(Transfer, Vec<ValueId>)>> {
    let definition = module.continuation(split.continuation)?;
    if definition.params.get(split.position) != Some(&split.param)
        || grouped(module, split.continuation, split.position)
        || split.to_call && definition.params.len() - 1 + split.width > CALL_PARAMETER_LIMIT
    {
        return None;
    }
    carriers
        .iter()
        .filter_map(|&carrier| module.transfer(carrier))
        .map(|transfer| {
            let sources = transfer
                .edges()
                .filter(|edge| edge.target == split.continuation)
                .map(|edge| match edge.args.get(split.position) {
                    Some(Atom::Value(value))
                        if *value == split.param
                            || !edits.substitutions.contains_key(value)
                                && origins.get(value).is_some_and(Origin::is_settled) =>
                    {
                        Some(*value)
                    }
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()?;
            Some((transfer, sources))
        })
        .collect()
}

/// What a sweep of splits leaves to one walk of the module, whichever boundary it splits: the rebuild that stands for each old parameter, and the reads put ahead of each node that hands an aggregate on, in the order they were asked. Made a split at a time, each would walk the module to replace its parameter and again for each of those nodes.
#[derive(Default)]
struct SplitEdits {
    substitutions: BTreeMap<ValueId, Atom>,
    projections: BTreeMap<NodeId, Vec<EarlyRead>>,
}

impl SplitEdits {
    fn finish(self, module: &mut Module) {
        // Redirect only the preexisting chains: a fresh projection chain's tail deliberately retains its original carrier.
        let boundary = module.nodes().len();
        let mut redirects = BTreeMap::new();
        for (carrier, projections) in self.projections {
            let ids = projections
                .iter()
                .map(|_| module.reserve_node())
                .collect::<Vec<_>>();
            if let Some(&head) = ids.first() {
                redirects.insert(carrier, head);
            }
            for (index, projection) in projections.into_iter().enumerate() {
                module.define_node(
                    ids[index],
                    projection.into_node(ids.get(index + 1).copied().unwrap_or(carrier)),
                );
            }
        }
        let redirect = |id: &mut NodeId| {
            if let Some(&head) = redirects.get(id) {
                *id = head;
            }
        };
        for (_, function) in module.live_functions_mut() {
            redirect(&mut function.body);
        }
        for (_, continuation) in module.live_continuations_mut() {
            redirect(&mut continuation.body);
        }
        for (id, node) in module.live_nodes_mut() {
            if id.index() < boundary {
                match node {
                    Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => redirect(next),
                    Node::LetFun { body, .. } | Node::LetCont { body, .. } => redirect(body),
                    _ => {}
                }
            }
            visit_atoms_mut(node, &mut |atom| {
                if let Atom::Value(value) = atom
                    && let Some(replacement) = self.substitutions.get(value)
                {
                    *atom = replacement.clone();
                }
            });
        }
        for param in self.substitutions.keys() {
            module.remove_value(*param);
        }
    }
}

/// Split every admissible continuation parameter into its fields against one forward snapshot, record each group, and leave the cleanup to the chain.
///
/// One split per call would leave region-wide convergence to the optimizer's own fixpoint at one round of every pass per split — this pass firing on nearly every round of a `Toml/decode` compile, with most of the fixpoint's time going to passes that rewrite nothing on any of them, as `fixpoint_pass_measurements` shows. A sweep applies what one snapshot admits and [`still_admissible`] declines what an earlier split in the sweep has since touched, so the rounds that remain are the ones a split genuinely depends on. Determinism is the order below; termination is unchanged, since every split still consumes a parameter no group holds and leaves its fields in one, and a copied continuation, which starts with no record, is made within its pass's own allowance.
pub fn split_parameters(module: &mut Module) -> bool {
    let origins = module.origins();
    let mut admitted = admit(module, &origins);
    // Highest position first within a continuation, so an earlier position's index survives a later one's splice — the order `split_windows` applies its positions in, for the same reason.
    admitted.sort_by_key(|split| (split.continuation, std::cmp::Reverse(split.position)));

    // The nodes carrying an edge into each continuation, indexed once for the sweep. A split sets a carrier in place and leaves its predecessors to the sweep's edits, so the index holds across the sweep — and with them it is what keeps a sweep of a hundred splits from walking the module a hundred times to find the few nodes each one rewrites.
    let mut carriers = BTreeMap::<ContinuationId, Vec<NodeId>>::new();
    for (id, node) in module.live_nodes() {
        for edge in edges_of(node) {
            let entry = carriers.entry(edge.target).or_default();
            if entry.last() != Some(&id) {
                entry.push(id);
            }
        }
    }

    let mut edits = SplitEdits::default();
    let mut changed = false;
    for split in admitted {
        let carriers = carriers
            .get(&split.continuation)
            .map_or(&[][..], Vec::as_slice);
        let Some(carried) = still_admissible(module, &origins, carriers, &edits, &split) else {
            continue;
        };
        apply_split(module, &origins, &mut edits, carried, &split);
        changed = true;
    }
    if changed {
        edits.finish(module);
    }
    changed
}

/// The three local edits of one split: splice the parameter list and record the group, rebuild the aggregate at the head, project every incoming edge's argument into fields above the jump — `carried` being the nodes that hold those edges, each with what its edges hand at the split's position — and redirect the old parameter to the rebuild. The reads and the redirection are `edits`', made with the sweep's others.
fn apply_split(
    module: &mut Module,
    origins: &BTreeMap<ValueId, Origin>,
    edits: &mut SplitEdits,
    carried: Vec<(Transfer, Vec<ValueId>)>,
    split: &Split,
) {
    // The field parameters, and the group that records them.
    let fields = (0..split.width)
        .map(|index| {
            module.add_value(Some(format!(
                "field/{}/{index}",
                split.continuation.index()
            )))
        })
        .collect::<Vec<_>>();
    let definition = &mut module[split.continuation];
    definition
        .params
        .splice(split.position..=split.position, fields.iter().copied());
    let body = definition.body;
    module.record_split(split.continuation, split.position, split.width);

    // The head rebuild: the aggregate reconstructed from its fields, standing in for the old parameter everywhere. It survives exactly where a whole-value use survives, and is the materialization the cost contract allows at such a boundary.
    let rebuilt = module.add_value(Some(format!("rebuilt/{}", split.continuation.index())));
    let head = module.add_node(Node::LetValue {
        result: rebuilt,
        value: rebuild_of(split.row, &fields),
        next: body,
    });
    module[split.continuation].body = head;
    // A projection of the parameter itself, made below for an edge handing it back, reads the rebuild as every other use of it does.
    edits
        .substitutions
        .insert(split.param, Atom::Value(rebuilt));

    // Every incoming edge projects its argument into fields above the jump; forwarding collapses the reads through visible constructions on the next rounds.
    for (mut transfer, sources) in carried {
        let carrier = transfer.id();
        let projections = edits.projections.entry(carrier).or_default();
        let edges = transfer
            .edges_mut()
            .filter(|edge| edge.target == split.continuation);
        for (edge, source) in edges.zip(sources) {
            // How wide *this* edge's argument is: the one width its own flows settle on, admission having refused any edge whose source has no such width. The parameter itself, handed back along a backedge, stands for the head rebuild minted above, which is the region's full width by construction; so is a value the fixpoint never reached, which only unreachable code can hold — and nothing else is, since [`still_admissible`] declines a sweep-mate's rebuild rather than letting it fall through to here.
            let carried = match source == split.param {
                true => split.width,
                false => origins
                    .get(&source)
                    .and_then(Origin::settled_width)
                    .unwrap_or(split.width),
            };
            let mut replacement = Vec::with_capacity(split.width);
            for index in 0..carried {
                let projection =
                    module.add_value(Some(format!("field/{}/{index}", carrier.index())));
                projections.push(EarlyRead {
                    result: projection,
                    op: projection_of(split.row, index),
                    source: Atom::Value(source),
                    ahead: Ahead::Constructed(carried),
                });
                replacement.push(Atom::Value(projection));
            }
            replacement.extend((carried..split.width).map(|index| module.pad(split.row, index)));
            edge.args
                .splice(split.position..=split.position, replacement);
        }
        module.set_node(carrier, transfer.into_node());
    }
}

// -- known-function workers --------------------------------------------------
//
// The same rewrite one boundary over. A join parameter's split stops at a known call, because the callee takes the aggregate whole and the head rebuild has to materialize it — which is exactly where the UTF-8 scan's last per-character construction lives once the loop carries it as fields. Splitting the *callee's* parameter removes that boundary, and the census is what admits it: the known-call flow class is non-empty and names the scan.
//
// **There is no wrapper, because there are no unknown callers.** A worker/wrapper pair exists to keep a retained ABI for a caller the rewrite cannot see; an escaping function is refused outright here instead, so every call site is a `Known` one the rewrite reaches. That is a narrower mechanism than the precedent's.
//
// **The width-two floor is a termination property, not tidiness** — the same one `split_returns` records. A continuation's split is stopped from repeating by the recorded `FieldGroup`; a function carries no such record, so what bounds it is the count: every admitted split adds at least one parameter and `CALL_PARAMETER_LIMIT` caps the total. A width-one split would add none and could be re-admitted forever.

/// One admitted worker split: which parameter of which known function, and the width its flows travel at.
struct Worker {
    function: FunctionId,
    position: usize,
    param: ValueId,
    width: usize,
    /// See [`Split::row`].
    row: Option<RowId>,
}

/// Every admissible worker split in function/position order, against one shared forward and backward snapshot.
fn admit_workers(
    module: &Module,
    origins: &BTreeMap<ValueId, Origin>,
    demands: &BTreeMap<ValueId, Demand>,
    calls: &CallAnalysis,
) -> Vec<Worker> {
    let mut workers = Vec::new();
    for (function, definition) in module.live_functions() {
        if calls.escaping.contains(&function) || module.entry() == Some(function) {
            continue;
        }
        for (position, &param) in definition.params.iter().enumerate() {
            let Some(width) = origins.get(&param).and_then(Origin::width) else {
                continue;
            };
            let Demand::Projected(read) = demand_of(demands, param) else {
                continue;
            };
            if width < 2
                || read.last().is_some_and(|&last| last >= width)
                || definition.params.len() - 1 + width > CALL_PARAMETER_LIMIT
            {
                continue;
            }
            if !calls.call_sites[&function].iter().all(|site| {
                site.args
                    .get(position)
                    .is_some_and(|atom| takeable(origins, param, atom))
            }) {
                continue;
            }
            workers.push(Worker {
                function,
                position,
                param,
                width,
                row: origins.get(&param).and_then(Origin::row),
            });
        }
    }
    workers
}

impl SplitEdits {
    fn apply_worker(
        &mut self,
        module: &mut Module,
        origins: &BTreeMap<ValueId, Origin>,
        callers: Vec<(KnownCall, ValueId)>,
        worker: &Worker,
    ) {
        let fields = (0..worker.width)
            .map(|index| {
                module.add_value(Some(format!("worker/{}/{index}", worker.function.index())))
            })
            .collect::<Vec<_>>();
        let definition = &mut module[worker.function];
        definition
            .params
            .splice(worker.position..=worker.position, fields.iter().copied());
        let body = definition.body;
        let rebuilt = module.add_value(Some(format!("rebuilt/{}", worker.function.index())));
        let head = module.add_node(Node::LetValue {
            result: rebuilt,
            value: rebuild_of(worker.row, &fields),
            next: body,
        });
        module[worker.function].body = head;
        self.substitutions
            .insert(worker.param, Atom::Value(rebuilt));
        for (call, source) in callers {
            let caller = call.id;
            let carried = origins
                .get(&source)
                .and_then(Origin::settled_width)
                .unwrap_or(worker.width);
            let mut replacement = Vec::with_capacity(worker.width);
            let projections = self.projections.entry(caller).or_default();
            for index in 0..carried {
                let projection =
                    module.add_value(Some(format!("worker/{}/{index}", caller.index())));
                projections.push(EarlyRead {
                    result: projection,
                    op: projection_of(worker.row, index),
                    source: Atom::Value(source),
                    ahead: Ahead::Constructed(carried),
                });
                replacement.push(Atom::Value(projection));
            }
            replacement.extend((carried..worker.width).map(|index| module.pad(worker.row, index)));
            let mut args = call.args;
            args.splice(worker.position..=worker.position, replacement);
            module.set_node(caller, KnownCall { args, ..call }.into_node());
        }
    }
}

/// Split every independent known-function parameter admitted by one snapshot. Earlier positions survive descending splices; a newly rebuilt argument waits for fresh origins. Caller projections and parameter substitutions commit together, so a sweep scans the module once to redirect them.
pub fn split_workers(module: &mut Module) -> bool {
    let origins = module.origins();
    let demands = module.demands();
    let calls = module.calls();
    let mut workers = admit_workers(module, &origins, &demands, &calls);
    workers.sort_by_key(|worker| (worker.function, std::cmp::Reverse(worker.position)));
    let mut edits = SplitEdits::default();
    let mut changed = false;
    for worker in workers {
        let definition = &module[worker.function];
        if definition.params.get(worker.position) != Some(&worker.param)
            || definition.params.len() - 1 + worker.width > CALL_PARAMETER_LIMIT
        {
            continue;
        }
        // Each call as it stands, an earlier worker of the same function having spliced its arguments, with the value it hands at the worker's position.
        let Some(callers) = calls.call_sites[&worker.function]
            .iter()
            .map(|site| {
                let call = module
                    .known_call(site.id)
                    .filter(|call| call.callee == worker.function)?;
                let Some(Atom::Value(source)) = call.args.get(worker.position) else {
                    return None;
                };
                let source = *source;
                ((source == worker.param
                    || !edits.substitutions.contains_key(&source) && origins.contains_key(&source))
                    && takeable(&origins, worker.param, &Atom::Value(source)))
                .then_some((call, source))
            })
            .collect::<Option<Vec<_>>>()
        else {
            continue;
        };
        edits.apply_worker(module, &origins, callers, &worker);
        changed = true;
    }
    if changed {
        edits.finish(module);
    }
    changed
}

// -- prepared windows --------------------------------------------------------
//
// The rope analogue of the product split, sharing the record rather than growing a second coordination discipline. A window is `(base, end, length)`, the last `length` elements before `end`: any rope is its own whole window as `(r, len r, len r)`, a virtual slice is monus arithmetic behind a `WindowExtent` guard that keeps the eager bounds trap at the original evaluation point, and a read reaches the base directly at `end ∸ (length ∸ index)`. Counting down to an end rather than up from an offset is what bounds a window: every field is a length or what a monus of one leaves, so the representation analysis puts each below `2³²` and holds it in a word read unsigned, where an offset grown by a sum round a loop is bounded by nothing it can see. Leaving a slice out is safe: a cut flattens the rope it is made of and changes none of its elements, so no value moves. What moves is when a joined rope is flattened, which the cut did before the first read: a loop's read of one never flattened is a call of the read helper until the site has read an eighth of its length there, and flattens it then. Unlike products there is no cheap head rebuild, so the rewrite is region-atomic: a region is admitted only when every use of every member — the parameters and the slice results flowing between them — is a length, a read, a further slice, or a transfer into the region, and a region with any other use is declined whole, the conservative limit the value-lifetime decision states. Opening a rope reads its length above the jump that enters the region, so a region is admitted only where each rope brought into it is one by what flows into it, what made it or every edge that binds it ([`rope_of`]), or by what its binder states ([`stated`]), or every path from the continuation it enters reads it before any call ([`awaited`]).
//
// A region starts at a parameter, or at a slice of a rope no region holds ([`Seed`]): a function that is handed a text and looks at a part of it, `/std/Str/At/next` for one, cuts nothing where the part is read and never kept, whether or not a loop stands around the look. The slice reads its rope where it stands, so opening the rope there runs no read ahead of a test.

impl WindowFamily {
    fn of(op: Intrinsic) -> Option<(Self, WindowRead)> {
        match op {
            Intrinsic::BytesLen => Some((Self::Bytes, WindowRead::Len)),
            Intrinsic::BytesGet => Some((Self::Bytes, WindowRead::Get)),
            Intrinsic::BytesSlice => Some((Self::Bytes, WindowRead::Slice)),
            Intrinsic::BytesRest => Some((Self::Bytes, WindowRead::Rest)),
            Intrinsic::ListLen => Some((Self::List, WindowRead::Len)),
            Intrinsic::ListGet => Some((Self::List, WindowRead::Get)),
            Intrinsic::ListSlice => Some((Self::List, WindowRead::Slice)),
            Intrinsic::ListRest => Some((Self::List, WindowRead::Rest)),
            _ => None,
        }
    }

    fn len_op(self) -> Intrinsic {
        match self {
            Self::Bytes => Intrinsic::BytesLen,
            Self::List => Intrinsic::ListLen,
        }
    }

    fn get_op(self) -> Intrinsic {
        match self {
            Self::Bytes => Intrinsic::BytesGet,
            Self::List => Intrinsic::ListGet,
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum WindowRead {
    Len,
    Get,
    Slice,
    /// A suffix: a slice whose extent the value decides. Distinguished from `Slice` only so the rewrite knows to derive that extent from the member's own `length` field, which is the same fact the emitted rope would have read off itself.
    Rest,
}

/// One occurrence of a value the window walk classifies.
#[derive(Debug, Clone, Copy)]
enum WindowUse {
    Len(NodeId),
    Get(NodeId),
    Slice(NodeId),
    Transfer(ContinuationId, usize),
    Hostile,
}

/// Every value's window-relevant occurrences, in one pass over the module.
fn window_uses(module: &Module) -> BTreeMap<ValueId, Vec<WindowUse>> {
    let mut uses = BTreeMap::<ValueId, Vec<WindowUse>>::new();
    let mut record = |value: ValueId, this: WindowUse| uses.entry(value).or_default().push(this);
    for (id, node) in module.live_nodes() {
        match node {
            Node::LetIntrinsic { op, args, .. } => {
                for (position, atom) in args.iter().enumerate() {
                    let Atom::Value(value) = atom else {
                        continue;
                    };
                    let this = match (WindowFamily::of(*op), position) {
                        (Some((_, WindowRead::Len)), 0) => WindowUse::Len(id),
                        (Some((_, WindowRead::Get)), 0) => WindowUse::Get(id),
                        (Some((_, WindowRead::Slice | WindowRead::Rest)), 0) => {
                            WindowUse::Slice(id)
                        }
                        _ => WindowUse::Hostile,
                    };
                    record(*value, this);
                }
            }
            Node::ApplyCont(_) | Node::Switch { .. } => {
                if let Node::Switch { scrutinee, .. } = node
                    && let Atom::Value(value) = scrutinee
                {
                    record(*value, WindowUse::Hostile);
                }
                for edge in edges_of(node) {
                    let defined = module.continuation(edge.target).is_some();
                    for (position, atom) in edge.args.iter().enumerate() {
                        if let Atom::Value(value) = atom {
                            let this = if defined {
                                WindowUse::Transfer(edge.target, position)
                            } else {
                                WindowUse::Hostile
                            };
                            record(*value, this);
                        }
                    }
                }
            }
            _ => {
                for atom in atoms(node) {
                    if let Atom::Value(value) = atom {
                        record(*value, WindowUse::Hostile);
                    }
                }
                if let Node::ApplyFun {
                    callee: Callee::Closure(value),
                    ..
                } = node
                {
                    record(*value, WindowUse::Hostile);
                }
            }
        }
    }
    uses
}

/// What a region is grown from.
#[derive(Debug, Clone, Copy)]
enum Seed {
    /// A parameter of a continuation: each rope brought to it is opened on the edge that hands it.
    Param(ContinuationId, usize, ValueId),
    /// A slice, with its result, of a rope no region holds: the rope is opened where the slice stands, which reads it there.
    Cut(NodeId, ValueId),
}

/// One admitted window region: the continuation parameters it spans, the slice nodes it consumes, and the row every read agrees on.
struct WindowRegion {
    row: WindowFamily,
    /// The slice the region starts at, where it was grown from one ([`Seed::Cut`]).
    cut: Option<NodeId>,
    params: Vec<(ContinuationId, usize, ValueId)>,
    /// Each slice, with the member it slices.
    slices: Vec<(NodeId, ValueId)>,
    members: BTreeSet<ValueId>,
}

impl WindowRegion {
    /// How many slices it consumes, the one it starts at among them.
    fn consumed(&self) -> usize {
        self.slices.len() + usize::from(self.cut.is_some())
    }
}

/// The parameter at `position` of `target`, where a window may take its place: no call's result is handed there, and no recorded split holds it.
fn splittable(
    module: &Module,
    resumes: &BTreeSet<ContinuationId>,
    target: ContinuationId,
    position: usize,
) -> Option<ValueId> {
    if resumes.contains(&target) || grouped(module, target, position) {
        return None;
    }
    module.continuation(target)?.params.get(position).copied()
}

/// The values no region holds for what their uses are: one read whole somewhere, one handed where no window may stand ([`splittable`]), and one a slice of which, or a parameter it is handed to, is such a value. Read in one walk back from the uses, so a chain of slices is walked once and not from each of its links.
fn held_whole(
    module: &Module,
    uses: &BTreeMap<ValueId, Vec<WindowUse>>,
    resumes: &BTreeSet<ContinuationId>,
) -> BTreeSet<ValueId> {
    let mut sources = BTreeMap::<ValueId, Vec<ValueId>>::new();
    let mut whole = BTreeSet::new();
    for (&value, uses) in uses {
        for this in uses {
            let onward = match this {
                WindowUse::Len(_) | WindowUse::Get(_) => continue,
                WindowUse::Slice(node) => module.intrinsic_binding(*node).map(|slice| slice.result),
                WindowUse::Transfer(target, position) => {
                    splittable(module, resumes, *target, *position)
                }
                WindowUse::Hostile => None,
            };
            match onward {
                Some(onward) => sources.entry(onward).or_default().push(value),
                None => {
                    whole.insert(value);
                }
            }
        }
    }
    with_sources(whole, &sources)
}

/// The slices a region is grown from, in node order: each whose result some region may hold and whose rope none does, a function's parameter, a call's result or a rope something reads whole. A slice of a rope a region may hold is that region's to consume, and seeds none.
fn cuts(
    module: &Module,
    uses: &BTreeMap<ValueId, Vec<WindowUse>>,
    resumes: &BTreeSet<ContinuationId>,
) -> Vec<Seed> {
    let whole = held_whole(module, uses, resumes);
    let slices = module
        .live_nodes()
        .filter_map(|(id, node)| match node {
            Node::LetIntrinsic {
                op, args, result, ..
            } if matches!(
                WindowFamily::of(*op),
                Some((_, WindowRead::Slice | WindowRead::Rest))
            ) =>
            {
                Some((id, args.first(), *result))
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    let mut held = slices
        .iter()
        .map(|&(.., result)| result)
        .collect::<BTreeSet<_>>();
    for (continuation, definition) in module.live_continuations() {
        held.extend(
            (0..definition.params.len())
                .filter_map(|position| splittable(module, resumes, continuation, position)),
        );
    }
    held.retain(|value| !whole.contains(value));

    slices
        .into_iter()
        .filter(|(.., result)| held.contains(result))
        .filter(|(_, rope, _)| !matches!(rope, Some(Atom::Value(rope)) if held.contains(rope)))
        .map(|(id, _, result)| Seed::Cut(id, result))
        .collect()
}

/// The row of the rope `atom` is by what flows into it ([`Origin::rope`]), a byte string written out being one.
fn rope_of(origins: &BTreeMap<ValueId, Origin>, atom: &Atom) -> Option<WindowFamily> {
    match atom {
        Atom::Value(value) => origins.get(value)?.rope(),
        Atom::Literal(Literal::Bytes(_)) => Some(WindowFamily::Bytes),
        Atom::Literal(Literal::Nat(_) | Literal::Int(_) | Literal::Flt(_))
        | Atom::Fun(_)
        | Atom::Filler => None,
    }
}

/// The row of the rope `atom`'s binder states ([`BinderShape::rope`](crate::BinderShape::rope)): a register states none, and neither does a literal or a filler, which no binder holds.
fn stated(module: &Module, atom: &Atom) -> Option<WindowFamily> {
    let Atom::Value(value) = atom else {
        return None;
    };
    module.value(*value)?.shape?.rope()
}

/// Whether every path from `target` reads the value it is handed at `position` as a window is read, before any call and before the path ends. An arm proved unreachable is no path, since no run takes it; a path that comes back to where it was with nothing read reads nothing.
fn awaited(module: &Module, target: ContinuationId, position: usize) -> bool {
    let Some(&param) = module
        .continuation(target)
        .and_then(|definition| definition.params.get(position))
    else {
        return false;
    };
    Awaiting {
        module,
        answers: BTreeMap::new(),
    }
    .from(target, BTreeSet::from([param]))
}

/// The walk [`awaited`] answers by, one value followed under every name it is handed on at.
struct Awaiting<'a> {
    module: &'a Module,
    /// What each continuation answers under the names the value has there, and no while it is being answered.
    answers: BTreeMap<(ContinuationId, BTreeSet<ValueId>), bool>,
}

impl Awaiting<'_> {
    fn from(&mut self, target: ContinuationId, names: BTreeSet<ValueId>) -> bool {
        // A function's return has no body here: the value leaves unread.
        let Some(definition) = self.module.continuation(target) else {
            return false;
        };
        let entered = (target, names);
        if let Some(&answer) = self.answers.get(&entered) {
            return answer;
        }
        self.answers.insert(entered.clone(), false);
        let answer = recurse(|| self.through(definition.body, &entered.1));
        self.answers.insert(entered, answer);
        answer
    }

    fn through(&mut self, from: NodeId, names: &BTreeSet<ValueId>) -> bool {
        let mut at = from;
        loop {
            let node = &self.module[at];
            match node {
                Node::LetIntrinsic { op, args, .. }
                    if WindowFamily::of(*op).is_some()
                        && matches!(args.first(), Some(Atom::Value(read)) if names.contains(read)) =>
                {
                    return true;
                }
                Node::Unreachable => return true,
                Node::ApplyCont(_) | Node::Switch { .. } => {
                    return edges_of(node)
                        .into_iter()
                        .all(|edge| self.from(edge.target, self.handed(edge, names)));
                }
                _ => match node.successor() {
                    Some(next) => at = next,
                    None => return false,
                },
            }
        }
    }

    /// The names the value has past `edge`: those it had, less the target's own parameters, which the edge binds afresh, and each of them it is handed at.
    fn handed(&self, edge: &Edge, names: &BTreeSet<ValueId>) -> BTreeSet<ValueId> {
        let params = self
            .module
            .continuation(edge.target)
            .map_or(&[][..], |definition| definition.params.as_slice());
        let mut past = names.clone();
        for param in params {
            past.remove(param);
        }
        past.extend(params.iter().zip(&edge.args).filter_map(|(param, arg)| {
            matches!(arg, Atom::Value(value) if names.contains(value)).then_some(*param)
        }));
        past
    }
}

/// Whether every edge that brings a value of its own into the region spanning `params` may open it as a rope of `row`: what flows into it says it is one ([`rope_of`]), its binder states it one, or the target awaits it and the edge hands one. A filler is none, and no length is made up for it.
fn enterable(
    module: &Module,
    carriers: &BTreeMap<ContinuationId, Vec<NodeId>>,
    origins: &BTreeMap<ValueId, Origin>,
    row: WindowFamily,
    params: &[(ContinuationId, usize, ValueId)],
    members: &BTreeSet<ValueId>,
) -> bool {
    params.iter().all(|&(continuation, position, _)| {
        let mut brought = carriers
            .get(&continuation)
            .into_iter()
            .flatten()
            .filter_map(|&carrier| module.node(carrier))
            .flat_map(edges_of)
            .filter(|edge| edge.target == continuation)
            .map(|edge| &edge.args[position])
            .filter(|atom| !matches!(atom, Atom::Value(value) if members.contains(value)))
            .filter(|atom| rope_of(origins, atom) != Some(row))
            .filter(|atom| stated(module, atom) != Some(row))
            .peekable();
        brought.peek().is_none()
            || brought.all(|atom| !matches!(atom, Atom::Filler))
                && awaited(module, continuation, position)
    })
}

/// Grow a region from `seed` or refuse it: every member's every use must be a window read or a transfer into a parameter a window may stand at ([`splittable`]), the region must consume at least one slice — a rope that is only read is not paying the cost this rewrite removes — and every rope brought into it must be one its entry may open ([`enterable`]).
fn grow_window_region(
    module: &Module,
    uses: &BTreeMap<ValueId, Vec<WindowUse>>,
    carriers: &BTreeMap<ContinuationId, Vec<NodeId>>,
    origins: &BTreeMap<ValueId, Origin>,
    resumes: &BTreeSet<ContinuationId>,
    seed: Seed,
) -> Option<WindowRegion> {
    let mut row = None;
    let mut params = Vec::new();
    let mut slices = Vec::new();

    let unify = |row: &mut Option<WindowFamily>, op: Intrinsic| {
        let (this, _) = WindowFamily::of(op)?;
        match row {
            None => {
                *row = Some(this);
                Some(())
            }
            Some(existing) => (*existing == this).then_some(()),
        }
    };

    let (first, cut) = match seed {
        Seed::Param(continuation, position, param) => {
            params.push((continuation, position, param));
            (param, None)
        }
        Seed::Cut(node, result) => {
            unify(&mut row, module.intrinsic_binding(node)?.op)?;
            (result, Some(node))
        }
    };
    let mut members = BTreeSet::from([first]);
    let mut work = vec![first];

    while let Some(value) = work.pop() {
        for this in uses.get(&value).map_or(&[][..], Vec::as_slice) {
            match this {
                WindowUse::Len(node) | WindowUse::Get(node) => {
                    let Node::LetIntrinsic { op, .. } = module.node(*node)? else {
                        return None;
                    };
                    unify(&mut row, *op)?;
                }
                WindowUse::Slice(node) => {
                    let Node::LetIntrinsic { op, result, .. } = module.node(*node)? else {
                        return None;
                    };
                    unify(&mut row, *op)?;
                    slices.push((*node, value));
                    if members.insert(*result) {
                        work.push(*result);
                    }
                }
                WindowUse::Transfer(target, position) => {
                    let param = splittable(module, resumes, *target, *position)?;
                    if members.insert(param) {
                        params.push((*target, *position, param));
                        work.push(param);
                    }
                }
                WindowUse::Hostile => return None,
            }
        }
    }

    if slices.is_empty() && cut.is_none() {
        return None;
    }
    let row = row?;
    if !enterable(module, carriers, origins, row, &params, &members) {
        return None;
    }
    Some(WindowRegion {
        row,
        cut,
        params,
        slices,
        members,
    })
}

/// Whether `position` of `continuation` lies inside a recorded field group.
fn grouped(module: &Module, continuation: ContinuationId, position: usize) -> bool {
    module
        .field_groups()
        .get(&continuation)
        .is_some_and(|groups| {
            groups
                .iter()
                .any(|group| position >= group.start && position < group.start + group.width)
        })
}

/// Put `nodes` ahead of `carrier`, in order, and answer the node that holds what `carrier` held: the first of them takes `carrier`'s place, so whatever goes on to `carrier` goes through them, and nothing that names it is looked for.
fn insert_above(module: &mut Module, carrier: NodeId, nodes: Vec<Node>) -> NodeId {
    if nodes.is_empty() {
        return carrier;
    }
    let held = module[carrier].clone();
    let moved = module.add_node(held);
    let first = nodes.into_iter().rev().fold(None, |after, mut node| {
        if let Some(next) = node.successor_mut() {
            *next = after.map_or(moved, |after| module.add_node(after));
        }
        Some(node)
    });
    if let Some(first) = first {
        module.set_node(carrier, first);
    }

    moved
}

/// What the splits of one plan leave to one walk of the module, and where a switch went that one of them moved. A split puts what it adds in the place of the node it adds it to ([`insert_above`]), so each binding a region was planned over stands where the plan found it, and goes on to what it went on to, whatever was split before it.
#[derive(Default)]
struct WindowEdits {
    /// Each length read a window's own length answers, with the node after it.
    skipped: BTreeMap<NodeId, NodeId>,
    /// The result of each, with the length that answers it.
    aliased: BTreeMap<ValueId, Atom>,
    /// Each switch held under the landings of its edges ([`land`]), with the node that holds it now: another region of the plan may have an edge of its own there.
    moved: BTreeMap<NodeId, NodeId>,
}

impl WindowEdits {
    fn finish(self, module: &mut Module) {
        for &read in self.skipped.keys() {
            module.remove_node(read);
        }
        let onward = |next: &mut NodeId| {
            while let Some(&after) = self.skipped.get(next) {
                *next = after;
            }
        };
        for (_, function) in module.live_functions_mut() {
            onward(&mut function.body);
        }
        for (_, continuation) in module.live_continuations_mut() {
            onward(&mut continuation.body);
        }
        for (_, node) in module.live_nodes_mut() {
            if let Some(next) = node.successor_mut() {
                onward(next);
            }
        }
        module.replace_values(&self.aliased);
        for &value in self.aliased.keys() {
            module.remove_value(value);
        }
    }
}

/// Virtualize every window region the module admits, the widest first, each as [`split_window`] virtualizes one.
///
/// One region a call would leave the rest to the optimizer's own fixpoint, at a round of every pass for each region and another for the fold its split exposes, which is what [`split_parameters`] sweeps to avoid. The regions are planned off one read of the module, widest first ([`admitted_regions`]), and split in that order while each stands apart from those split before it, as [a pass applies the independent plans its snapshot admits](../../README.md#a-pass-applies-the-independent-plans-its-snapshot-admits). A region sharing a member with one split is passed over: grown again after the split, it would reach a parameter the split grouped and be declined. A region sharing only a continuation with one ahead of it waits, its positions having moved, and holds back whatever shares with it in turn; the module is read again for those. So each split is the one a read after every split would make, and the module is read as often as regions stand in each other's way rather than once a region. Termination is each split's own: it records a group over a parameter that had none.
pub fn split_windows(module: &mut Module) -> bool {
    let mut split = false;
    loop {
        let uses = window_uses(module);
        let resumes = resume_targets(module);
        let carriers = carriers_of(module);
        let origins = module.origins();
        let regions = admitted_regions(module, &uses, &carriers, &origins, &resumes);
        if regions.is_empty() {
            return split;
        }
        let mut members = BTreeSet::new();
        let mut continuations = BTreeSet::new();
        let mut edits = WindowEdits::default();
        for region in regions {
            if !region.members.is_disjoint(&members) {
                continue;
            }
            let apart = region
                .params
                .iter()
                .all(|(continuation, ..)| !continuations.contains(continuation));
            members.extend(region.members.iter().copied());
            continuations.extend(region.params.iter().map(|(continuation, ..)| *continuation));
            if apart {
                split_window(module, &uses, &carriers, &origins, &mut edits, region);
            }
        }
        edits.finish(module);
        split = true;
    }
}

/// Every region the module admits, the widest first.
///
/// The widest, not the first. A region grows forward along transfers from its seed, so a seed downstream of another's grows a *strict sub-region* of it — and splitting that one records a group over positions the larger region also spans, which `grow_window_region` then declines outright, stranding the larger region's slices for the rest of the compilation. `programs/walk_mirror_held_scan.crs` is that shape: its walk's region and the one-continuation sub-region below it are both candidates, and taking the sub-region first would slice a fresh rope per character where `walk_mirror_baseline.crs` virtualizes the same walk. Slices consumed is the key because consuming them is what the rewrite is for; seed order breaks ties, so the order stays deterministic, and a region grown again from a later seed of it stands after the one its first seed grew.
fn admitted_regions(
    module: &Module,
    uses: &BTreeMap<ValueId, Vec<WindowUse>>,
    carriers: &BTreeMap<ContinuationId, Vec<NodeId>>,
    origins: &BTreeMap<ValueId, Origin>,
    resumes: &BTreeSet<ContinuationId>,
) -> Vec<WindowRegion> {
    let params = module
        .live_continuations()
        .flat_map(|(continuation, definition)| {
            (0..definition.params.len()).filter_map(move |position| {
                splittable(module, resumes, continuation, position)
                    .map(|param| Seed::Param(continuation, position, param))
            })
        });
    let mut regions = params
        .chain(cuts(module, uses, resumes))
        .filter_map(|seed| grow_window_region(module, uses, carriers, origins, resumes, seed))
        .collect::<Vec<_>>();
    // Stable, so seed order breaks ties.
    regions.sort_by(|left, right| {
        (right.consumed(), right.members.len()).cmp(&(left.consumed(), left.members.len()))
    });
    regions
}

/// The nodes whose edges enter each continuation, in node order: read once a plan, since a split rewrites the edges into its own continuations alone, and a landing it makes ([`land`]) carries one of those: a region that shares a continuation with one split waits for the next plan.
fn carriers_of(module: &Module) -> BTreeMap<ContinuationId, Vec<NodeId>> {
    let mut carriers = BTreeMap::<ContinuationId, Vec<NodeId>>::new();
    for (id, node) in module.live_nodes() {
        for edge in edges_of(node) {
            let into = carriers.entry(edge.target).or_default();
            if into.last() != Some(&id) {
                into.push(id);
            }
        }
    }
    carriers
}

/// Put a guard in place of the slice `binding`, of a rope that stands as the window `[base, end, length]`, and answer the window it leaves.
fn virtual_slice(
    module: &mut Module,
    binding: &IntrinsicBinding,
    [base, end, length]: [Atom; 3],
) -> [Atom; 3] {
    let IntrinsicBinding {
        id: slice,
        result: _,
        op,
        ref args,
        next,
    } = *binding;
    let extent = module.add_value(Some(format!("window/{}/extent", slice.index())));

    // A *suffix* names no count, so one is computed here from the member's own `length` — the same fact the emitted rope would have read off itself, derived in this pass because the physical rope is what it is removing — and keeps its end. The guard is the same either way: `WindowExtent` refuses a start past the end, which is exactly what the underflowing difference would ask it for.
    let left = match matches!(WindowFamily::of(op), Some((_, WindowRead::Rest))) {
        true => {
            let remaining = module.add_value(Some(format!("window/{}/rest", slice.index())));
            let guard = module.reserve_node();
            module.set_node(
                slice,
                Node::LetIntrinsic {
                    result: remaining,
                    op: Intrinsic::NatSub,
                    args: vec![length.clone(), args[1].clone()],
                    next: guard,
                },
            );
            module.define_node(
                guard,
                Node::LetIntrinsic {
                    result: extent,
                    op: Intrinsic::WindowExtent,
                    args: vec![args[1].clone(), Atom::Value(remaining), length.clone()],
                    next,
                },
            );
            end
        }
        // A slice past the guard ends where its window did, less what lies after it: `end ∸ (length ∸ start ∸ count)`.
        false => {
            let after_start =
                module.add_value(Some(format!("window/{}/after_start", slice.index())));
            let after = module.add_value(Some(format!("window/{}/after", slice.index())));
            let ends = module.add_value(Some(format!("window/{}/end", slice.index())));
            let [past_start, past, ending] = [(); 3].map(|()| module.reserve_node());
            module.set_node(
                slice,
                Node::LetIntrinsic {
                    result: extent,
                    op: Intrinsic::WindowExtent,
                    args: vec![args[1].clone(), args[2].clone(), length.clone()],
                    next: past_start,
                },
            );
            module.define_node(
                past_start,
                Node::LetIntrinsic {
                    result: after_start,
                    op: Intrinsic::NatSub,
                    args: vec![length, args[1].clone()],
                    next: past,
                },
            );
            module.define_node(
                past,
                Node::LetIntrinsic {
                    result: after,
                    op: Intrinsic::NatSub,
                    args: vec![Atom::Value(after_start), Atom::Value(extent)],
                    next: ending,
                },
            );
            module.define_node(
                ending,
                Node::LetIntrinsic {
                    result: ends,
                    op: Intrinsic::NatSub,
                    args: vec![end, Atom::Value(after)],
                    next,
                },
            );
            Atom::Value(ends)
        }
    };

    [base, left, Atom::Value(extent)]
}

/// Virtualize one whole window region: every parameter becomes `(base, end, length)` under a recorded group, every slice becomes a guarded extent and the end it leaves, every read reaches the base directly, and every entry edge, and the slice the region starts at, opens its rope as a whole window. The physical views and the helper calls that built them are simply never emitted — nothing here deletes them, they are unread. What a walk of the module is needed for is left to `edits`.
fn split_window(
    module: &mut Module,
    uses: &BTreeMap<ValueId, Vec<WindowUse>>,
    carriers: &BTreeMap<ContinuationId, Vec<NodeId>>,
    origins: &BTreeMap<ValueId, Origin>,
    edits: &mut WindowEdits,
    region: WindowRegion,
) {
    // No split of the plan moves a binding another region was planned over ([`WindowEdits`]), so each is there to be read, and goes on where it says for as long as this split runs.
    let planned = |module: &Module, node: NodeId| {
        module
            .intrinsic_binding(node)
            .expect("a region is planned over bindings no split of its plan moves")
    };
    let slices = region
        .slices
        .iter()
        .map(|&(slice, source)| (planned(module, slice), source))
        .collect::<Vec<_>>();
    let cut = region.cut.map(|cut| planned(module, cut));
    /// A read of a member's length or of an element of it, as it stands.
    enum Read {
        Len(IntrinsicBinding),
        Get(IntrinsicBinding),
    }
    let mut reads = Vec::new();
    for &member in &region.members {
        for this in uses.get(&member).map_or(&[][..], Vec::as_slice) {
            let read = match this {
                WindowUse::Len(node) => Read::Len(planned(module, *node)),
                WindowUse::Get(node) => Read::Get(planned(module, *node)),
                WindowUse::Slice(_) | WindowUse::Transfer(_, _) => continue,
                WindowUse::Hostile => unreachable!("a region holds no value read whole"),
            };
            reads.push((member, read));
        }
    }

    // 1. Split the parameters, highest position first within each continuation so earlier positions stay stable, and record each group.
    let mut fields = BTreeMap::<ValueId, [Atom; 3]>::new();
    let mut splits = region.params.clone();
    splits.sort_by_key(|(continuation, position, _)| (*continuation, std::cmp::Reverse(*position)));
    for &(continuation, position, param) in &splits {
        let base = module.add_value(Some(format!("window/{}/base", continuation.index())));
        let end = module.add_value(Some(format!("window/{}/end", continuation.index())));
        let length = module.add_value(Some(format!("window/{}/length", continuation.index())));
        let definition = &mut module[continuation];
        definition
            .params
            .splice(position..=position, [base, end, length]);
        module.record_split(continuation, position, 3);
        fields.insert(
            param,
            [Atom::Value(base), Atom::Value(end), Atom::Value(length)],
        );
    }

    // 2. Turn each slice into its guard and the end it leaves, in dependency order: a slice of a slice waits until its source's fields exist. The slice a region starts at comes first, its rope opened as its own whole window right above it, where the slice read it.
    if let Some(binding) = cut {
        let result = binding.result;
        let rope = binding.args[0].clone();
        let length = module.add_value(Some(format!("window/{}/open", binding.id.index())));
        let id = insert_above(
            module,
            binding.id,
            vec![Node::LetIntrinsic {
                result: length,
                op: region.row.len_op(),
                args: vec![rope.clone()],
                next: binding.id,
            }],
        );
        let whole = [rope, Atom::Value(length), Atom::Value(length)];
        let window = virtual_slice(module, &IntrinsicBinding { id, ..binding }, whole);
        fields.insert(result, window);
    }
    let mut pending = slices;
    while !pending.is_empty() {
        let before = pending.len();
        pending.retain(|(binding, source)| {
            let Some(window) = fields.get(source).cloned() else {
                return true;
            };
            let window = virtual_slice(module, binding, window);
            fields.insert(binding.result, window);
            false
        });
        assert!(
            pending.len() < before,
            "window slices form a dependency dag rooted at what the region starts from"
        );
    }

    // 3. Rewrite the reads. A length is an alias of the length field; a read reaches the base at `end ∸ (length ∸ index)`, which is `end - length + index` for every index the read's evidence admits.
    for (member, read) in reads {
        let [base, end, length] = fields[&member].clone();
        match read {
            Read::Len(IntrinsicBinding {
                id, result, next, ..
            }) => {
                edits.skipped.insert(id, next);
                edits.aliased.insert(result, length);
            }
            Read::Get(IntrinsicBinding {
                id,
                result,
                args,
                next,
                ..
            }) => {
                let ahead = module.add_value(Some(format!("window/{}/ahead", id.index())));
                let at = module.add_value(Some(format!("window/{}/at", id.index())));
                let read = insert_above(
                    module,
                    id,
                    vec![
                        Node::LetIntrinsic {
                            result: ahead,
                            op: Intrinsic::NatSub,
                            args: vec![length, args[1].clone()],
                            next: id,
                        },
                        Node::LetIntrinsic {
                            result: at,
                            op: Intrinsic::NatSub,
                            args: vec![end, Atom::Value(ahead)],
                            next: id,
                        },
                    ],
                );
                module.set_node(
                    read,
                    Node::LetIntrinsic {
                        result,
                        op: region.row.get_op(),
                        args: vec![base, Atom::Value(at)],
                        next,
                    },
                );
            }
        }
    }

    // 4. Rewrite every edge into a split continuation, highest position first: a member argument travels as its fields, any other rope opens as its own whole window with one length read on the way into the target, which the region's admission licensed: above a jump, and on a switch's edge in a landing that edge alone enters.
    let carriers = splits
        .iter()
        .flat_map(|(continuation, ..)| carriers.get(continuation).into_iter().flatten().copied())
        .collect::<BTreeSet<_>>();
    for planned in carriers {
        let mut carrier = edits.moved.get(&planned).copied().unwrap_or(planned);
        let mut node = module[carrier].clone();
        let branches = matches!(node, Node::Switch { .. });
        let mut landings = Vec::new();
        for edge in edges_of_mut(&mut node) {
            let mut openings = Vec::new();
            for &(continuation, position, _) in &splits {
                if edge.target != continuation {
                    continue;
                }
                let atom = edge.args[position].clone();
                let replacement = match &atom {
                    Atom::Value(value) if fields.contains_key(value) => fields[value].to_vec(),
                    _ => {
                        let length =
                            module.add_value(Some(format!("window/{}/open", carrier.index())));
                        openings.push(EarlyRead {
                            result: length,
                            op: region.row.len_op(),
                            source: atom.clone(),
                            // Admission held whatever is no rope by what flows into it, nor by its binder's statement, to a target that awaits it ([`enterable`]).
                            ahead: if rope_of(origins, &atom) == Some(region.row) {
                                Ahead::Rope
                            } else if stated(module, &atom) == Some(region.row) {
                                Ahead::Stated
                            } else {
                                Ahead::Awaited
                            },
                        });
                        vec![atom, Atom::Value(length), Atom::Value(length)]
                    }
                };
                edge.args.splice(position..=position, replacement);
            }
            if openings.is_empty() {
                continue;
            }
            if branches {
                landings.push(land(module, edge, openings));
            } else {
                let openings = openings
                    .into_iter()
                    .map(|read| read.into_node(carrier))
                    .collect();
                carrier = insert_above(module, carrier, openings);
            }
        }
        module.set_node(carrier, node);
        if !landings.is_empty() {
            let landed = Node::LetCont {
                continuations: landings,
                body: carrier,
            };
            let switch = insert_above(module, carrier, vec![landed]);
            edits.moved.insert(planned, switch);
        }
    }

    // 5. The parameters and slice results have no remaining uses; the verifier would name any this pass missed.
    for member in &region.members {
        module.remove_value(*member);
    }
}

/// Give a switch's `edge` a landing of its own, which makes `reads` in order and goes on where the edge went, and answer it for the switch to be held under. A run that takes another arm makes none of them.
fn land(module: &mut Module, edge: &mut Edge, reads: Vec<EarlyRead>) -> ContinuationId {
    let landing = module.reserve_continuation();
    let taken = std::mem::replace(
        edge,
        Edge {
            target: landing,
            args: Vec::new(),
        },
    );
    let jump = module.add_node(Node::ApplyCont(taken));
    let body = reads
        .into_iter()
        .rev()
        .fold(jump, |next, read| module.add_node(read.into_node(next)));
    module.define_continuation(
        landing,
        Continuation {
            lineage: None,
            debug_name: Some("open".into()),
            params: Vec::new(),
            body,
            terminates: false,
        },
    );
    landing
}

/// The continuations that receive call results — the interface the return protocol owns.
fn resume_targets(module: &Module) -> BTreeSet<ContinuationId> {
    module
        .nodes()
        .iter()
        .flatten()
        .filter_map(|node| match node {
            Node::ApplyFun { return_to, .. }
            | Node::Foreign { return_to, .. }
            | Node::Cell { return_to, .. }
            | Node::Box { return_to, .. }
            | Node::Intrinsic { return_to, .. } => Some(*return_to),
            _ => None,
        })
        .collect()
}

fn edges_of(node: &Node) -> Vec<&Edge> {
    match node {
        Node::ApplyCont(edge) => vec![edge],
        Node::Switch { cases, default, .. } => cases.values().chain(default.as_ref()).collect(),
        _ => vec![],
    }
}

fn edges_of_mut(node: &mut Node) -> Vec<&mut Edge> {
    match node {
        Node::ApplyCont(edge) => vec![edge],
        Node::Switch { cases, default, .. } => cases.values_mut().chain(default.as_mut()).collect(),
        _ => vec![],
    }
}
