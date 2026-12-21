//! How each function hands its result back, and which functions must decide that together.
//!
//! A function returns a variant by allocating the tuple its callers immediately take apart. Delivering the tuple's leading fields as several results removes that allocation. [`return_protocols`] decides where that is admissible and how wide, and [`split_returns`] performs it; they are one module because every condition the decision rests on is one the rewrite would otherwise have to restate, and a rewrite that restated any of them could disagree with the decision.
//!
//! **The width comes from the demand, not from the constructors.** What a protocol has to cover is the slots the *call sites* read — the two components that pass every other test in `programs/parse_digits.crs` read three slots and five — so a fixed tag beside one payload would select neither, and the width is the demanded slot count, a per-component number.
//!
//! **A function must not escape, for two independent reasons.** Its call sites have to be visible, and they are exactly the `Known` ones only when the function never becomes a value. And an escaping function additionally acquires a retained-ABI closure wrapper, which reaches it by a tail call at the shared `clsr/{arity}` type — a type this work deliberately does not re-key, so the wrapper would disagree with anything wider.
//!
//! **The shape a resume rebuilds in is part of the decision, not something the rewrite reads off the callee.** A class's return edges agree on one construction vocabulary — a row, or a structural tuple — and the reads below every resume are in that vocabulary, so the rebuild must be too. Recovering it per *function*, from that function's own return edges, would fail a member that returns only by tail-calling a class-mate, which has none: its callers would rebuild a `Tuple` for a class that hands back a row, and the first `RowGet` below would cast the wrong final type. What prevents it is the decision's return type being complete: `ReturnProtocol::Fields` carries the [`ReturnShape`] alongside the width, both joined over the class, and a class whose edges disagree is declined — the direction that only ever costs an allocation. [`Module::verify`] holds the same line from below, refusing a read whose operand was minted in the other vocabulary.
//!
//! **Tail calls make the decision a class's rather than a function's**, and a class whose results something else fixes keeps the tuple: the classes, and the tail positions, the entry and the escaping members that fix one, are [`TailClasses`]'s, which the representation analysis reads too.
//!
//! **Every return edge must carry a construction the rewrite can read fields off.** A returned value that is merely some other value — `/std/Str/fold` returns whatever its step last answered — has no statically known field count, so delivering *n* slots from it would mean projecting indices that need not exist at runtime. This is the condition that keeps a generic combinator out, and it is why a component containing one cannot be split however uniform its callers look.
//!
//! **A construction shorter than the width fills the rest with the slot's pad** — its zero for a register slot, [`Atom::Filler`] for a reference, the same explication wrote into the construction — because the slot is still *passed*. A caller reading slot *i* does so through a projection that already had to be reachable only where the tuple has that field, since the same projection on the same value is what runs without the protocol, but a result position is filled either way, and null is what a result admits. `fields.rs` states why a pad at a guessed carrier traps.
//!
//! **A resume continuation is only widened when every entry to it is a call inside the same class.** A continuation has one arity, so one shared between a split call and anything else could not serve both — and since a split callee's every call site *must* be rewritten, one unwidenable site pins the whole class rather than being skipped.
//!
//! **Below two slots the decision is not taken.** A one-slot protocol hands back a single value, which is what a return edge carries before any of this — so nothing on the edge records that the class was already decided, and the next round would decide it again. The width bound is what makes [`split_returns`] idempotent, and idempotence here is a termination property rather than a tidiness one.

use {
    crate::{
        Atom, Callee, ContinuationId, Demand, Edge, FunctionId, Lattice, Module, Node, RowId,
        TailClasses, ValueExpr, ValueId, demand_of, function_nodes, return_edges,
    },
    std::collections::{BTreeMap, BTreeSet},
};

/// How a function hands its result back to a caller.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReturnProtocol {
    /// One value: the tuple as the callee built it. What every function speaks until this says otherwise.
    Tuple,
    /// The tuple's leading fields, delivered as that many results, rebuilt at the vocabulary the class's return edges agree on.
    Fields(usize, ReturnShape),
}

/// The construction vocabulary a class's return edges agree on — what a resume must rebuild in, so the reads below it stay exact.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReturnShape {
    Tuple,
    Row(RowId),
}

/// What every live function's return protocol may be, total over the module's functions.
pub fn return_protocols(module: &Module) -> BTreeMap<FunctionId, ReturnProtocol> {
    let escaping = module.escaping_in_bodies();
    let classes = TailClasses::of(module, &escaping);
    let demands = module.demands();
    let constructions = constructions(module);
    let mut pinned = BTreeSet::<FunctionId>::new();
    let mut demanded = BTreeMap::<FunctionId, Demand>::new();
    let mut resumes = BTreeMap::<FunctionId, BTreeSet<ContinuationId>>::new();
    let entries = module.continuation_entries();

    for owner in module.function_ids().collect::<Vec<_>>() {
        let sentinel = module[owner].return_cont;

        for node_id in function_nodes(module, owner) {
            let node = &module[node_id];
            for edge in return_edges(node, sentinel) {
                // A return edge whose value is not a construction leaves the rewrite nothing to read, and pinning the component is the only answer that stays correct at runtime.
                let visible = matches!(
                    edge.args.as_slice(),
                    [Atom::Value(value)] if constructions.contains_key(value)
                );
                if !visible {
                    pinned.insert(owner);
                }
            }

            if let Node::ApplyFun {
                callee: Callee::Known(callee),
                return_to,
                ..
            } = node
                && *return_to != sentinel
            {
                let result = module[*return_to].params.as_slice();
                // A resume carrying anything but the single value the tuple protocol delivers is a call this analysis cannot read, and reading it as a whole-value use is the direction that only ever excludes.
                let demand = match result {
                    [result] => demand_of(&demands, *result),
                    _ => Demand::Opaque,
                };
                demanded
                    .entry(*callee)
                    .or_insert_with(Demand::bottom)
                    .join(demand);
                resumes.entry(*callee).or_default().insert(*return_to);
            }
        }
    }

    let mut protocols = BTreeMap::new();
    for (index, members) in classes.members.into_iter().enumerate() {
        // The vocabulary is a fact of the *class*, exactly as the width is: a member that returns only by tail call carries no edge of its own, and its callers must still rebuild what the class actually hands back.
        let mut shape = None;
        let mut agreed = true;
        for &function in &members {
            let sentinel = module[function].return_cont;
            for node_id in function_nodes(module, function) {
                for edge in return_edges(&module[node_id], sentinel) {
                    let [Atom::Value(value)] = edge.args.as_slice() else {
                        continue;
                    };
                    let Some((_, row)) = constructions.get(value) else {
                        continue;
                    };
                    let seen = row.map_or(ReturnShape::Tuple, ReturnShape::Row);
                    agreed &= shape.is_none_or(|prior| prior == seen);
                    shape = Some(seen);
                }
            }
        }
        let class = members.iter().copied().collect::<BTreeSet<_>>();
        let admissible = !classes.fixed.contains(&index)
            && members.iter().all(|function| !pinned.contains(function))
            && members
                .iter()
                .filter_map(|function| resumes.get(function))
                .flatten()
                .all(|resume| {
                    entries.get(resume).is_some_and(|sources| {
                        sources
                            .iter()
                            .all(|source| source.is_some_and(|from| class.contains(&from)))
                    })
                });
        let mut demand = Demand::bottom();
        for function in &members {
            demand.join(
                demanded
                    .get(function)
                    .cloned()
                    .unwrap_or_else(Demand::bottom),
            );
        }
        let protocol = match (admissible && agreed).then_some(demand).zip(shape) {
            // The slots are delivered in order from zero, so covering the demanded indices means covering everything up to the last of them, read or not.
            //
            // An index the returned row has no field at asks nothing of it: it is read in another row's vocabulary, in an arm that does not run where this one arrives, and that arm ends at the read once the row is in sight.
            Some((Demand::Projected(indices), shape)) => {
                let held = |index: &&usize| match shape {
                    ReturnShape::Tuple => true,
                    ReturnShape::Row(row) => **index < module.row(row).width(),
                };
                match indices.iter().rfind(held) {
                    Some(&last) if last >= 1 => ReturnProtocol::Fields(last + 1, shape),
                    _ => ReturnProtocol::Tuple,
                }
            }
            _ => ReturnProtocol::Tuple,
        };
        protocols.extend(members.into_iter().map(|function| (function, protocol)));
    }
    protocols
}

/// Deliver the leading fields of a returned construction as several results, wherever [`return_protocols`] finds a class every caller takes apart.
///
/// Both sides are stated as local edits and the existing chain finishes the job. A return edge names the construction's fields instead of the construction, leaving that construction unread and so removable. A resume continuation takes the fields as parameters and rebuilds the tuple at its head, leaving the projections below to be forwarded through a construction that is now visible to them — which is precisely what they could not do while it was built inside the callee. Nothing here splices a node out of a chain, and nothing here deletes: the tuple that survives at each end is dead, and dead is what the following passes already handle.
pub fn split_returns(module: &mut Module) -> bool {
    let widths = return_protocols(module)
        .into_iter()
        .filter_map(|(function, protocol)| match protocol {
            ReturnProtocol::Fields(width, shape) => Some((function, (width, shape))),
            ReturnProtocol::Tuple => None,
        })
        .collect::<BTreeMap<_, _>>();
    if widths.is_empty() {
        return false;
    }
    let constructions = constructions(module);

    let mut returning = Vec::new();
    for (&function, &(width, _)) in &widths {
        let sentinel = module[function].return_cont;
        for node_id in function_nodes(module, function) {
            if !return_edges(&module[node_id], sentinel).is_empty() {
                returning.push((node_id, sentinel, width));
            }
        }
    }
    for (node_id, sentinel, width) in returning {
        let mut node = module[node_id].clone();
        for edge in return_edges_mut(&mut node, sentinel) {
            edge.args = split_fields(module, &constructions, &edge.args, width);
        }
        module.set_node(node_id, node);
    }

    let mut resuming = BTreeMap::new();
    for (_, node) in module.live_nodes() {
        if let Node::ApplyFun {
            callee: Callee::Known(callee),
            return_to,
            ..
        } = node
            && let Some(&(width, shape)) = widths.get(callee)
        {
            resuming.insert(*return_to, (width, shape));
        }
    }
    for (resume, (width, shape)) in resuming {
        // A tail call names its function's sentinel, which is bodyless and has no parameters to widen — the caller's own return edges carry the class's width already.
        let Some(definition) = module.continuation(resume) else {
            continue;
        };
        let [held] = definition.params.as_slice() else {
            continue;
        };
        let (held, body) = (*held, definition.body);
        let params = (0..width)
            .map(|index| module.add_value(Some(format!("resume/{}/{index}", resume.index()))))
            .collect::<Vec<_>>();
        let mut atoms: Vec<Atom> = params.iter().copied().map(Atom::Value).collect();
        let rebuilt = module.add_node(Node::LetValue {
            result: held,
            value: match shape {
                ReturnShape::Row(row) => {
                    // The protocol carries only the slots the demand asked for, so the rebuild fills the row's remaining width rather than widening the interface — a narrower interface is the whole point of splitting, and nothing reads the slots past the demand; work nothing reads may still name one, and `eliminate_dead_bindings` takes it out as the next `shrink` begins.
                    atoms.extend(
                        (width..module.row(row).width()).map(|index| module.pad(Some(row), index)),
                    );
                    ValueExpr::Row(row, atoms)
                }
                ReturnShape::Tuple => ValueExpr::Tuple(atoms),
            },
            next: body,
        });
        let definition = &mut module[resume];
        definition.params = params;
        definition.body = rebuilt;
    }
    true
}

/// The first `width` fields of the construction `args` names, filled out where the constructor is shorter than the class's width.
fn split_fields(
    module: &Module,
    constructions: &BTreeMap<ValueId, (Vec<Atom>, Option<RowId>)>,
    args: &[Atom],
    width: usize,
) -> Vec<Atom> {
    let [Atom::Value(value)] = args else {
        return args.to_vec();
    };
    let Some((fields, row)) = constructions.get(value) else {
        return args.to_vec();
    };
    (0..width)
        .map(|index| {
            fields
                .get(index)
                .cloned()
                .unwrap_or_else(|| module.pad(*row, index))
        })
        .collect()
}

/// The edges of `node` that transfer to `sentinel`, to be rewritten in place.
fn return_edges_mut(node: &mut Node, sentinel: ContinuationId) -> Vec<&mut Edge> {
    let edges: Vec<&mut Edge> = match node {
        Node::ApplyCont(edge) => vec![edge],
        Node::Switch { cases, default, .. } => cases.values_mut().chain(default.as_mut()).collect(),
        _ => vec![],
    };
    edges
        .into_iter()
        .filter(|edge| edge.target == sentinel)
        .collect()
}

/// The fields of every aggregate built in the module, by the value the construction binds, with the row a variant construction belongs to. A variant is visible here for the same reason a tuple is — a return edge naming one is a class this rewrite can split — and the row rides along so the resume rebuilds in the vocabulary the reads below it use.
fn constructions(module: &Module) -> BTreeMap<ValueId, (Vec<Atom>, Option<RowId>)> {
    let mut output = BTreeMap::new();
    for (_, node) in module.live_nodes() {
        match node {
            Node::LetValue {
                result,
                value: ValueExpr::Tuple(fields),
                ..
            } => {
                output.insert(*result, (fields.clone(), None));
            }
            Node::LetValue {
                result,
                value: ValueExpr::Row(row, fields),
                ..
            } => {
                output.insert(*result, (fields.clone(), Some(*row)));
            }
            _ => {}
        }
    }
    output
}

#[cfg(test)]
mod tests;
