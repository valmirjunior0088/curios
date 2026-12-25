//! The rebuild in place: each function some calls hand a unique value at every parameter it takes apart, and others a shared one, copied for the first as its reuse version; then each construction of a row the module proves may write into a value of that row dying beside it becomes a [`ValueExpr::Rebuilt`] of that value, writing the slots it changes, and each update of a list nothing else holds an [`Intrinsic::ListOverwrite`] of it.

use {
    super::{
        Atom, Callee, Copies, CopyBudget, CopyPlan, FunctionId, InPlace, Intrinsic, Module, Node,
        NodeId, Plan, REBUILD_CLONE_WEIGHT_LIMIT, REBUILD_COPY_WEIGHT_LIMIT, RowId, ValueExpr,
        ValueId, World, copy_bodies, function_nodes, in_place, planned,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet},
        mem,
    },
};

/// Copy the functions worth a reuse version within their allowance, then make the writes that stand — after the optimizer and before the representation is decided, so no pass that copies, moves or merges a computation meets one.
pub fn rebuild_in_place(module: &mut Module) {
    profile!("rebuild_in_place");
    let plan = planned(module);
    // A copy the allowance leaves out moves its calls to the function as it is, so the module is judged again as the copies leave it, from what stood of both versions.
    let written = match plan.copied().is_empty() {
        true => plan.writes(),
        false => {
            let copies =
                copy_reuse_versions(module, &plan, CopyBudget::new(REBUILD_COPY_WEIGHT_LIMIT));
            in_place(module, plan, &copies)
        }
    };
    write_in_place(module, written);
}

/// Make each of the writes `written` names but the rebuilds of a value no flow builds the row for once all are made, and keep what refused each it was refused.
pub fn write_in_place(module: &mut Module, written: InPlace) {
    let mut made = Vec::new();
    for rebuild in written.rows {
        if let Some(Node::LetValue { value, .. }) = module.node_mut(rebuild.node) {
            let built = mem::replace(
                value,
                ValueExpr::Rebuilt {
                    of: Atom::Value(rebuild.of),
                    row: rebuild.row,
                    slots: rebuild.slots,
                },
            );
            made.push(Made {
                node: rebuild.node,
                of: rebuild.of,
                row: rebuild.row,
                built,
            });
        }
    }
    for (node, refused) in written.refused {
        if let Some(Node::LetValue { result, .. } | Node::LetIntrinsic { result, .. }) =
            module.node(node)
        {
            module.record_refused_write(*result, refused);
        }
    }
    for node in written.lists {
        if let Some(Node::LetIntrinsic { op, .. }) = module.node_mut(node) {
            *op = Intrinsic::ListOverwrite;
        }
    }
    // A rebuild builds nothing, it hands on the object it writes into: where every construction of a row reaching a value was made one, no flow is left to start the row from. No run reaches such a rebuild, a checked read of its value at the row standing before it, and it goes back to the construction it was. One put back only adds flows, so every rebuild kept stays of a value some flow builds its row for, which is what the verifier holds it to.
    let flow = module.value_flow();
    for Made {
        node,
        of,
        row,
        built,
    } in made
    {
        if flow.rows(of).is_some_and(|rows| rows.may_be(row)) {
            continue;
        }
        if let Some(Node::LetValue { value, .. }) = module.node_mut(node) {
            *value = built;
        }
    }
}

/// A rebuild made, and the construction it stands in place of.
struct Made {
    node: NodeId,
    of: ValueId,
    row: RowId,
    built: ValueExpr,
}

/// One reuse version made: the copy, all that was copied for it, and the nodes of the original's own body.
struct Version {
    copy: FunctionId,
    copies: Copies,
    own: BTreeSet<NodeId>,
}

/// Copy each function whose reuse version some call reaches beside its base one, bind the copy where the original is bound, and point every call at the version it reaches: a call in a copy is judged in the reuse version where the copied function makes it and in the base one where a function defined within it does. A call a copy makes to a function defined within the copied body keeps the copy of that function the copy holds, which no other copy is in scope of.
fn copy_reuse_versions(
    module: &mut Module,
    plan: &Plan,
    mut budget: CopyBudget,
) -> BTreeMap<FunctionId, Copies> {
    let calls = module
        .live_nodes()
        .filter_map(|(node, definition)| match definition {
            Node::ApplyFun {
                callee: Callee::Known(callee),
                ..
            } => Some((node, *callee)),
            _ => None,
        })
        .collect::<Vec<_>>();
    let mut versions = BTreeMap::<FunctionId, Version>::new();
    for function in plan.copied().iter().copied() {
        let Some(extent) = CopyPlan::functions_with_limit(
            module,
            BTreeSet::from([function]),
            REBUILD_CLONE_WEIGHT_LIMIT,
        ) else {
            continue;
        };
        let weight = extent.weight();
        if !budget.admits(weight) {
            continue;
        }
        let own = function_nodes(module, function)
            .into_iter()
            .collect::<BTreeSet<_>>();
        let copied = copy_bodies(module, extent);
        let copy = copied.functions[&function];
        let binder = module
            .live_nodes()
            .find_map(|(node, definition)| match definition {
                Node::LetFun { functions, .. } if functions.contains(&function) => Some(node),
                _ => None,
            });
        if let Some(Node::LetFun { functions, .. }) =
            binder.and_then(|binder| module.node_mut(binder))
        {
            functions.push(copy);
        }
        budget.charge(weight);
        versions.insert(
            function,
            Version {
                copy,
                copies: copied,
                own,
            },
        );
    }
    let target = |callee: FunctionId, reuse: bool| match reuse {
        true => versions.get(&callee).map_or(callee, |version| version.copy),
        false => callee,
    };
    let mut retargets = Vec::new();
    for (call, callee) in calls {
        if plan.reuses(call, World::Base) {
            retargets.push((call, target(callee, true)));
        }
        for (original, version) in &versions {
            let Some(copied) = version.copies.nodes.get(&call) else {
                continue;
            };
            let world = match version.own.contains(&call) {
                true => World::Reuse,
                false => World::Base,
            };
            let reuse = plan.reuses(call, world);
            if callee == *original {
                retargets.push((*copied, if reuse { version.copy } else { callee }));
            } else if !version.copies.functions.contains_key(&callee) {
                retargets.push((*copied, target(callee, reuse)));
            }
        }
    }
    for (node, callee) in retargets {
        if let Some(Node::ApplyFun { callee: called, .. }) = module.node_mut(node) {
            *called = Callee::Known(callee);
        }
    }
    versions
        .into_iter()
        .map(|(function, version)| (function, version.copies))
        .collect()
}

#[cfg(test)]
mod tests;
