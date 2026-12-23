//! The search for the writes in place: it states the most, asks the [`judgment`](super::judgment), and gives up what is refused.
//!
//! **Where it starts.** Every parameter lent, every result owned or read out of a parameter, every construction owned, no slot shared, and each construction written into the value it keeps most of. What nothing here follows starts shared: what a closure's caller hands it, and what a node outside the module answers.
//!
//! **Which functions are copied.** A function some calls hand a value nothing else holds, and others a shared one, is worth one version for each. Before any is made, each function that takes a parameter apart as a row is judged in both: every call starts at the reuse version, and one refused for what it hands such a parameter goes to the base version. A base version starts with those parameters lent for good, since what is owned is the reuse version's to take. Any other parameter weakens in either version alike: a value a function hands to its own recursion and stores after it is shared by both, and stops no write of what the function takes apart.

use {
    super::{
        Believed, HandedBack, InPlace, Rebuild, Receiver, SlotKey, Stated, Takes, Versions, World,
        clear_of_constants, guard, settle, written,
    },
    crate::{Atom, Callee, Copies, FunctionId, Intrinsic, Node, NodeId, RowId, ValueExpr, ValueId},
    std::collections::{BTreeMap, BTreeSet},
};

/// The most that may be stated of the module.
pub fn generous(believed: &Believed<'_>) -> Stated {
    let Believed {
        module,
        shape,
        aggregates,
        ..
    } = *believed;
    let mut stated = Stated::default();
    for (function, definition) in module.live_functions() {
        for (index, param) in definition.params.iter().enumerate() {
            if aggregates.contains(param) {
                stated
                    .params
                    .insert(Receiver::Param(function, index), Takes::Lent);
            }
        }
    }
    for (continuation, definition) in module.live_continuations() {
        let resumed = shape.resumes.get(&continuation).into_iter().flatten();
        let outside = resumed.copied().any(|node| {
            !matches!(
                module[node],
                Node::ApplyFun {
                    callee: Callee::Known(_),
                    ..
                }
            )
        });
        for (index, param) in definition.params.iter().enumerate() {
            if aggregates.contains(param) {
                let takes = match outside {
                    true => Takes::Shared,
                    false => Takes::Lent,
                };
                stated
                    .params
                    .insert(Receiver::ContParam(continuation, index), takes);
            }
        }
    }
    for (function, arity) in module.return_arities().iter() {
        for index in 0..arity {
            let result = match shape.accessors.get(&(function, index)) {
                _ if shape.open.contains(&function) => HandedBack::Shared,
                Some((param, slots)) => HandedBack::Read {
                    param: *param,
                    slots: slots.clone(),
                },
                None => HandedBack::Owned,
            };
            stated.results.insert((function, index), result);
        }
    }
    stated.rows = rows(believed);
    stated.lists = lists(believed);
    stated
}

/// What each construction of a row may be written into, the value it keeps most of first: one read as that row on every path to it, that nothing names from there on, and that a run binds again before it comes back.
///
/// Where a value is one another construction on the same path is written into, it is proposed for neither twice. A construction keeping a slot saves the copy of it as well as the allocation, so those are proposed first: a fresh leaf beside a branch rebuilt around it leaves the branch the value it takes apart.
fn rows(believed: &Believed<'_>) -> BTreeMap<NodeId, Vec<Rebuild>> {
    let Believed {
        module,
        shape,
        tags,
        ..
    } = *believed;
    let mut by_row = BTreeMap::<(FunctionId, RowId), Vec<ValueId>>::new();
    for (value, row) in &shape.read_at {
        if let (Some(row), Some(function)) = (row, shape.home.get(value)) {
            by_row.entry((*function, *row)).or_default().push(*value);
        }
    }
    let mut proposed = BTreeMap::<NodeId, Vec<(usize, Rebuild)>>::new();
    for (node, (block, _)) in &shape.place {
        let Node::LetValue {
            result,
            value: ValueExpr::Row(row, atoms),
            ..
        } = &module[*node]
        else {
            continue;
        };
        if shape.constant.contains(result) {
            continue;
        }
        let mut into = by_row
            .get(&(shape.owner[block], *row))
            .into_iter()
            .flatten()
            .copied()
            .filter(|of| {
                !shape.live_at(*node, *of)
                    && shape.in_scope(*of, *node)
                    && shape.read_as_row_before(*of, *row, *node)
                    && !shape.returns_without_rebinding(*of, *node)
                    && clear_of_constants(module, shape, tags, *of, Some(*row), *node)
            })
            .map(|of| {
                let slots = written(
                    module,
                    shape,
                    of,
                    *row,
                    atoms,
                    guard(module, shape, *row, of, *node),
                );
                let rebuild = Rebuild {
                    node: *node,
                    of,
                    row: *row,
                    slots,
                };
                (atoms.len() - rebuild.slots.len(), rebuild)
            })
            .collect::<Vec<_>>();
        into.sort_by_key(|(_, rebuild)| rebuild.slots.len());
        if !into.is_empty() {
            proposed.insert(*node, into);
        }
    }
    let mut writers = BTreeMap::<ValueId, Vec<NodeId>>::new();
    let mut rows = BTreeMap::new();
    for keeping in [true, false] {
        for (node, into) in &proposed {
            if rows.contains_key(node) {
                continue;
            }
            let free = |of: ValueId| {
                writers.get(&of).into_iter().flatten().all(|other| {
                    !shape.reaches_holding(of, *other, *node)
                        && !shape.reaches_holding(of, *node, *other)
                })
            };
            let first = into
                .iter()
                .position(|(kept, rebuild)| (!keeping || *kept > 0) && free(rebuild.of));
            if let Some(first) = first {
                let mut into = into
                    .iter()
                    .map(|(_, rebuild)| rebuild.clone())
                    .collect::<Vec<_>>();
                into[..=first].rotate_right(1);
                writers.entry(into[0].of).or_default().push(*node);
                rows.insert(*node, into);
            }
        }
    }
    rows
}

/// The updates of a list nothing names past them, that a run binds again before it comes back.
fn lists(believed: &Believed<'_>) -> BTreeSet<NodeId> {
    let Believed {
        module,
        shape,
        tags,
        ..
    } = *believed;
    let updates = shape.place.keys().copied();
    updates
        .filter(|node| {
            let Node::LetIntrinsic {
                op: Intrinsic::ListSet,
                args,
                ..
            } = &module[*node]
            else {
                return false;
            };
            matches!(&args[0], Atom::Value(list)
                if !shape.live_past(*node, *list)
                    && !shape.returns_without_rebinding(*list, *node)
                    && clear_of_constants(module, shape, tags, *list, None, *node))
        })
        .collect()
}

/// The writes that stand over the module, from what is stated of it but for its writes.
pub fn writes(believed: &Believed<'_>, start: Stated) -> InPlace {
    let base = Stated {
        rows: rows(believed),
        lists: lists(believed),
        refused: BTreeMap::new(),
        ..start
    };
    let versions = Versions {
        base,
        ..Versions::default()
    };
    settle(believed, versions).base.writes()
}

/// Which functions are worth a reuse version, which calls reach one, each in the version of the function it stands in, and what stands of each version.
pub struct Plan {
    copied: Vec<FunctionId>,
    reuse: BTreeSet<(NodeId, World)>,
    /// What stands of each function as it is, in the version its calls reach.
    kept: BTreeMap<FunctionId, Stated>,
    /// What stands of the reuse version of each function that is copied.
    copies: BTreeMap<FunctionId, Stated>,
    slots: BTreeSet<SlotKey>,
}

impl Plan {
    /// The functions some call reaches the reuse version of while another reaches the base one, in their order.
    pub fn copied(&self) -> &[FunctionId] {
        &self.copied
    }

    /// Whether `call` reaches a reuse version, made in the version `world` of the function it stands in.
    pub fn reuses(&self, call: NodeId, world: World) -> bool {
        self.reuse.contains(&(call, world))
    }

    /// The writes that stand where nothing was copied.
    pub fn writes(self) -> InPlace {
        merged(self.kept.into_values(), self.slots).writes()
    }

    /// What stands of the module once each function of `copies` has its copy, but for its writes: a constant that reaches one version need not reach the other, so more may be proposed than was before.
    pub(super) fn carried(self, copies: &BTreeMap<FunctionId, Copies>) -> Stated {
        let mut stated = Vec::new();
        for (function, copied) in copies {
            for original in copied.functions.keys() {
                let of = match original == function {
                    true => &self.copies[original],
                    false => &self.kept[original],
                };
                stated.push(of.renamed(copied));
            }
        }
        merged(self.kept.into_values().chain(stated), self.slots)
    }
}

/// Several functions' statements as one.
fn merged(stated: impl Iterator<Item = Stated>, slots: BTreeSet<SlotKey>) -> Stated {
    let mut all = Stated {
        slots,
        ..Stated::default()
    };
    for one in stated {
        all.params.extend(one.params);
        all.results.extend(one.results);
        all.shared.extend(one.shared);
        all.rows.extend(one.rows);
        all.lists.extend(one.lists);
        all.refused.extend(one.refused);
    }
    all
}

/// Judge both versions of every function that takes a parameter apart as a row, and answer what stands of those some call reaches.
pub fn versions(believed: &Believed<'_>) -> Plan {
    let Believed { module, shape, .. } = *believed;
    let copied = module
        .live_functions()
        .filter(|(function, definition)| {
            !shape.open.contains(function)
                && definition.params.iter().any(|param| shape.apart(*param))
        })
        .map(|(function, _)| function)
        .collect::<BTreeSet<_>>();
    let reuse = generous(believed);
    let mut base = reuse.clone();
    for (receiver, takes) in &mut base.params {
        if let Receiver::Param(function, index) = receiver
            && copied.contains(function)
            && shape.apart(module[*function].params[*index])
        {
            *takes = Takes::LentForGood;
        }
    }
    let calls = |function: &FunctionId| shape.calls.get(function).into_iter().flatten().copied();
    let reused = copied
        .iter()
        .flat_map(calls)
        .flat_map(|call| {
            let within = shape.owner[&shape.place[&call].0];
            let reuse = copied.contains(&within).then_some((call, World::Reuse));
            [(call, World::Base)].into_iter().chain(reuse)
        })
        .collect();
    let stands = settle(
        believed,
        Versions {
            base,
            reuse,
            reused,
        },
    );

    let reached = stands.reached(believed);
    let reuse = stands.reused.iter().copied().filter(|(call, world)| {
        let within = shape.owner[&shape.place[call].0];
        reached.contains(&(within, *world))
    });
    let reuse = reuse.collect();
    let (based, reused) = (
        |function: &FunctionId| reached.contains(&(*function, World::Base)),
        |function: &FunctionId| reached.contains(&(*function, World::Reuse)),
    );
    let copied = copied
        .into_iter()
        .filter(|function| based(function) && reused(function));
    let copied = copied.collect::<Vec<_>>();
    let mut kept = believed.by_function(&stands.base);
    let mut copies = BTreeMap::new();
    for (function, stated) in believed.by_function(&stands.reuse) {
        if !reused(&function) {
            continue;
        }
        if based(&function) {
            copies.insert(function, stated);
        } else {
            kept.insert(function, stated);
        }
    }
    Plan {
        kept,
        copies,
        slots: stands.base.slots,
        copied,
        reuse,
    }
}
