//! Call-pattern specialization uses one constructor/caller snapshot and gives equivalent sites a shared peeled worker.

use {
    super::{ConstructorPattern, PatternRoot, function_introductions, tagged_row_values},
    crate::{
        Atom, BRANCH_SPECIALIZATION_GROWTH_LIMIT, Callee, CopyBudget, CopyPlan, CopyPriority,
        FunctionId, FunctionIntroduction, Intrinsic, KnownCall, Literal, Module, Node, NodeId,
        ValueExpr, ValueId, copy_bodies, function_nodes, visit_atoms_mut,
    },
    curios_common::ArenaId,
    curios_num::Natural,
    std::collections::{BTreeMap, BTreeSet},
};

struct Candidate {
    callee: FunctionId,
    pattern: ConstructorPattern,
    intro: NodeId,
    extent: BTreeSet<NodeId>,
    /// What a copy of `extent` weighs.
    weight: usize,
    sites: Vec<NodeId>,
    priority: CopyPriority,
}

/// Apply independent known-constructor contexts from one snapshot, selecting one context per generic callee so cleanup can reconsider its remaining callers. The weight of the complete extent and the reconstruction node is charged only after application. New calls or changed source bodies defer dependent callees.
pub fn specialize_call_patterns(module: &mut Module, budget: &mut CopyBudget) -> bool {
    if !budget.admits(1) {
        return false;
    }
    let constructors = tagged_row_values(module);
    if constructors.is_empty() {
        return false;
    }
    // An extent matters only where an incoming call supplies a constructor. Index those cheap facts before walking any candidate body.
    let mut grouped = BTreeMap::<(FunctionId, ConstructorPattern), Vec<NodeId>>::new();
    for (id, node) in module.live_nodes() {
        let Node::ApplyFun {
            callee: Callee::Known(callee),
            args,
            ..
        } = node
        else {
            continue;
        };
        if Some(*callee) == module.entry() || module.is_out_of_line(*callee) {
            continue;
        }
        for (index, arg) in args.iter().enumerate() {
            let Atom::Value(value) = arg else { continue };
            let Some((tag, fields, row)) = constructors.get(value) else {
                continue;
            };
            grouped
                .entry((
                    *callee,
                    ConstructorPattern {
                        index,
                        tag: *tag,
                        width: fields.len(),
                        row: *row,
                    },
                ))
                .or_default()
                .push(id);
        }
    }
    if grouped.is_empty() {
        return false;
    }
    let intros = function_introductions(module);
    let mut roots = BTreeMap::new();
    for callee in grouped
        .keys()
        .map(|(callee, _)| *callee)
        .collect::<BTreeSet<_>>()
    {
        if module.function(callee).is_none() {
            continue;
        }
        let Some(&intro) = intros.get(&callee) else {
            continue;
        };
        let Some(plan) = CopyPlan::functions_with_limit(
            module,
            BTreeSet::from([callee]),
            BRANCH_SPECIALIZATION_GROWTH_LIMIT - 1,
        ) else {
            continue;
        };
        let projected = function_nodes(module, callee)
            .into_iter()
            .filter_map(|id| match module.node(id).unwrap() {
                Node::LetIntrinsic {
                    op: Intrinsic::RowGet(..),
                    args,
                    ..
                } => match args.first() {
                    Some(Atom::Value(value)) => Some(*value),
                    _ => None,
                },
                _ => None,
            })
            .collect::<BTreeSet<_>>();
        roots.insert(
            callee,
            PatternRoot {
                intro,
                weight: plan.weight(),
                extent: plan.into_nodes(),
                projected,
            },
        );
    }
    grouped.retain(|(callee, pattern), _| {
        let Some(root) = roots.get(callee) else {
            return false;
        };
        budget.admits(root.weight + 1)
            && module
                .function(*callee)
                .unwrap()
                .params
                .get(pattern.index)
                .is_some_and(|param| root.projected.contains(param))
    });
    if grouped.is_empty() {
        return false;
    }
    // Mid-round orphan nodes are not incoming sites. Only positive syntactic candidates need the owning-body walk that removes them.
    let prospective = grouped.values().flatten().copied().collect::<BTreeSet<_>>();
    let owned = module
        .function_ids()
        .flat_map(|owner| function_nodes(module, owner))
        .filter(|id| prospective.contains(id))
        .collect::<BTreeSet<_>>();
    for sites in grouped.values_mut() {
        sites.retain(|site| owned.contains(site));
    }
    grouped.retain(|_, sites| !sites.is_empty());
    if grouped.is_empty() {
        return false;
    }
    let mut candidates = grouped
        .into_iter()
        .map(|((callee, pattern), mut sites)| {
            sites.sort_unstable();
            let root = &roots[&callee];
            Candidate {
                callee,
                pattern,
                intro: root.intro,
                extent: root.extent.clone(),
                weight: root.weight,
                priority: CopyPriority {
                    sites: sites.len(),
                    weight: root.weight + 1,
                    first: sites[0].index(),
                },
                sites,
            }
        })
        .collect::<Vec<_>>();
    candidates.sort_by_key(|candidate| candidate.priority);
    let mut touched = BTreeSet::new();
    let mut changed_callers = BTreeSet::new();
    let mut selected = BTreeSet::new();
    let mut changed = false;
    for candidate in candidates {
        if selected.contains(&candidate.callee)
            || changed_callers.contains(&candidate.callee)
            || !candidate.extent.is_disjoint(&touched)
            || !budget.admits(candidate.priority.weight)
        {
            continue;
        }
        let Some(intro) = module
            .function_introduction(candidate.intro)
            .filter(|intro| intro.functions.contains(&candidate.callee))
        else {
            continue;
        };
        // Each site with the fields its constructor hands the copy in place of the matched argument.
        let sites = candidate
            .sites
            .iter()
            .filter_map(|&id| {
                let call = module
                    .known_call(id)
                    .filter(|call| call.callee == candidate.callee)?;
                let passed = candidate.pattern.fields(&call.args, &constructors)?[1..].to_vec();
                Some((call, passed))
            })
            .collect::<Vec<_>>();
        if sites.is_empty() {
            continue;
        }
        let Some(plan) = CopyPlan::functions_with_limit(
            module,
            BTreeSet::from([candidate.callee]),
            candidate.weight,
        ) else {
            continue;
        };
        if *plan.nodes() != candidate.extent {
            continue;
        }
        let first_node = module.nodes().len();
        let clone = apply_copy(module, candidate.callee, intro, candidate.pattern, plan);
        touched.insert(candidate.intro);
        for (call, passed) in sites {
            touched.insert(call.id);
            let mut args = call.args;
            args.splice(candidate.pattern.index..=candidate.pattern.index, passed);
            module.set_node(
                call.id,
                KnownCall {
                    callee: clone,
                    args,
                    ..call
                }
                .into_node(),
            );
        }
        for index in first_node..module.nodes().len() {
            if let Node::ApplyFun {
                callee: Callee::Known(target),
                ..
            } = module.node(NodeId::from_index(index)).unwrap()
            {
                changed_callers.insert(*target);
            }
        }
        selected.insert(candidate.callee);
        budget.charge(candidate.priority.weight);
        changed = true;
    }
    changed
}

fn apply_copy(
    module: &mut Module,
    callee: FunctionId,
    mut intro: FunctionIntroduction,
    pattern: ConstructorPattern,
    plan: CopyPlan,
) -> FunctionId {
    let clones = copy_bodies(module, plan).functions;
    let clone = clones[&callee];

    // Peel: the clone recurses into the general function, not itself, so a recursive call that does not carry the matched constructor stays valid.
    //
    // Over every copied function rather than the entry alone. The entry's parameters are about to be respliced, so a call to it that kept the old argument list would not merely be unpeeled — it would carry the wrong arity, and a definition copied from inside the entry's own body is exactly where such a call can hide.
    let peeled = clones
        .values()
        .flat_map(|&id| function_nodes(module, id))
        .collect::<Vec<_>>();
    for node_id in peeled {
        let node = module.node_mut(node_id).unwrap();
        if let Node::ApplyFun {
            callee: Callee::Known(target),
            ..
        } = node
            && *target == clone
        {
            *target = callee;
        }
        visit_atoms_mut(node, &mut |atom| {
            if let Atom::Fun(function) = atom
                && *function == clone
            {
                *atom = Atom::Fun(callee);
            }
        });
    }

    // Rebuild the constructor at the clone entry, threading its dynamic fields as fresh parameters in place of the specialized parameter.
    let clone_function = module.function(clone).unwrap();
    let mut params = clone_function.params.clone();
    let clone_body = clone_function.body;
    let old_param = params[pattern.index];
    let field_params: Vec<ValueId> = (1..pattern.width)
        .map(|field| module.add_value(Some(format!("field#{field}"))))
        .collect();
    let mut rebuilt = Vec::with_capacity(pattern.width);
    rebuilt.push(Atom::Literal(Literal::Nat(Natural::from(pattern.tag))));
    rebuilt.extend(field_params.iter().map(|&p| Atom::Value(p)));
    let entry = module.add_node(Node::LetValue {
        result: old_param,
        value: ValueExpr::Row(pattern.row, rebuilt),
        next: clone_body,
    });
    params.splice(pattern.index..=pattern.index, field_params);
    let clone_function = module.function_mut(clone).unwrap();
    clone_function.params = params;
    clone_function.body = entry;

    // Introduce the clone in the callee's lexical scope.
    intro.functions.push(clone);
    module.set_node(intro.id, intro.into_node());

    clone
}

#[cfg(test)]
mod tests;
