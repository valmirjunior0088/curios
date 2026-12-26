//! What an arm of a switch learns of its scrutinee, spent on the window guards it decides and on the differences it shows exact.

use {
    crate::{
        Atom, ContinuationId, Intrinsic, Literal, Module, Node, NodeId, ValueId, visit_atoms_mut,
    },
    std::collections::{BTreeMap, BTreeSet},
};

/// Answer every window guard its arm decides, in one sweep.
///
/// A suffix's guard, `Window/extent(k, n ∸ k, n)`, traps only where `k > n`, and the arm a switch on `n` takes past its cases `0` to `k - 1` is entered only where `n ≥ k`; inside that arm the guard answers its count, so its uses read the count and the guard goes. An arm learns what its switch decided where the switch is the one transfer into it, and what it learns holds of everything lexically inside it, since a continuation is in scope there alone and the scrutinee is bound before the switch.
pub fn answer_window_guards(module: &mut Module) -> bool {
    let differences = module
        .live_nodes()
        .filter_map(|(_, node)| match node {
            Node::LetIntrinsic {
                result,
                op: Intrinsic::NatSub,
                args,
                ..
            } => Some((*result, args.clone())),
            _ => None,
        })
        .collect::<BTreeMap<_, _>>();

    // Each answered guard: its node, the count its uses read instead, and the node that follows it.
    let mut answered = Vec::<(NodeId, ValueId, Atom, NodeId)>::new();
    under_arms(module, |id, node, least| {
        let Node::LetIntrinsic {
            result,
            op: Intrinsic::WindowExtent,
            args,
            next,
        } = node
        else {
            return;
        };
        let [start, Atom::Value(count), Atom::Value(length)] = args.as_slice() else {
            return;
        };
        let Atom::Literal(Literal::Nat(start_value)) = start else {
            return;
        };
        let Ok(start_value) = u32::try_from(start_value) else {
            return;
        };
        let is_suffix = differences.get(count).is_some_and(|difference| {
            difference.as_slice() == [Atom::Value(*length), start.clone()]
        });
        if is_suffix && least.get(length).is_some_and(|least| *least >= start_value) {
            answered.push((id, *result, Atom::Value(*count), *next));
        }
    });

    if answered.is_empty() {
        return false;
    }

    let substitutions = answered
        .iter()
        .map(|(_, result, count, _)| (*result, count.clone()))
        .collect::<BTreeMap<_, _>>();
    for (_, node) in module.live_nodes_mut() {
        visit_atoms_mut(node, &mut |atom| {
            if let Atom::Value(value) = atom
                && let Some(count) = substitutions.get(value)
            {
                *atom = count.clone();
            }
        });
    }
    // A guard's one structural parent links to the guard's slot, so the node after it moves into that slot and nothing else needs rewiring. A guard followed by another is moved after it, so a run of guards collapses from its end.
    let nexts = answered
        .iter()
        .map(|&(guard, _, _, next)| (guard, next))
        .collect::<BTreeMap<_, _>>();
    let mut moved = BTreeSet::new();
    for &(first, ..) in &answered {
        let mut run = vec![first];
        while let Some(&next) = nexts.get(run.last().expect("a run holds the guard it starts at"))
            && nexts.contains_key(&next)
            && !moved.contains(&next)
        {
            run.push(next);
        }
        for guard in run.into_iter().rev() {
            if moved.insert(guard) {
                let follower = module
                    .remove_node(nexts[&guard])
                    .expect("an answered guard's next node is live");
                module.set_node(guard, follower);
            }
        }
    }
    for (_, result, ..) in &answered {
        module.remove_value(*result);
    }

    true
}

/// The differences by a number that every run reaching them takes of a value no smaller, by the arms they stand in: the predecessor a match on a `Nat` takes in its arm past `0`, and the length of the suffix one on a sequence takes in its arm past the empty one. A monus so shown never stops at zero.
///
/// A difference is named by the value it binds, which a function and its twin ([`bound_frames`](crate::bound_frames)) both bind. What one copy shows holds of the other: a twin's continuation either keeps every transfer its original has or becomes a function, which is shown nothing, so an arm seen entered by one switch alone is entered by that switch alone in both.
pub fn exact_differences(module: &Module) -> BTreeSet<ValueId> {
    let mut exact = BTreeSet::new();
    under_arms(module, |_, node, least| {
        if let Node::LetIntrinsic {
            result,
            op: Intrinsic::NatSub,
            args,
            ..
        } = node
            && let [
                Atom::Value(minuend),
                Atom::Literal(Literal::Nat(subtrahend)),
            ] = args.as_slice()
            && let Ok(subtrahend) = u32::try_from(subtrahend)
            && least.get(minuend).is_some_and(|least| *least >= subtrahend)
        {
            exact.insert(*result);
        }
    });
    exact
}

/// Hand `read` every node a function's body reaches, beside the least each value is known to be there by the arms the node stands in ([`shown_by_entry`]).
///
/// What an arm shows holds of everything lexically inside it, since a continuation is in scope there alone and the scrutinee is bound before the switch. A function defined there is read as one shown nothing.
fn under_arms(module: &Module, mut read: impl FnMut(NodeId, &Node, &BTreeMap<ValueId, u32>)) {
    enum Step {
        Node(NodeId),
        Arm(ContinuationId),
        /// Past an arm, with what was known of its scrutinee before it.
        Leave(ValueId, Option<u32>),
    }

    let transfers = module.continuation_transfers();
    let mut least = BTreeMap::new();
    let mut work = module
        .live_functions()
        .map(|(_, function)| Step::Node(function.body))
        .collect::<Vec<_>>();
    while let Some(step) = work.pop() {
        match step {
            Step::Node(id) => {
                let Some(node) = module.node(id) else {
                    continue;
                };
                read(id, node, &least);
                if let Node::LetCont { continuations, .. } = node {
                    work.extend(continuations.iter().copied().map(Step::Arm));
                }
                work.extend(node.successor().map(Step::Node));
            }
            Step::Arm(continuation) => {
                let Some(definition) = module.continuation(continuation) else {
                    continue;
                };
                if let Some((scrutinee, shown)) = shown_by_entry(module, &transfers, continuation) {
                    let before = least.get(&scrutinee).copied();
                    least.insert(scrutinee, before.map_or(shown, |before| shown.max(before)));
                    work.push(Step::Leave(scrutinee, before));
                }
                work.push(Step::Node(definition.body));
            }
            Step::Leave(scrutinee, Some(before)) => {
                least.insert(scrutinee, before);
            }
            Step::Leave(scrutinee, None) => {
                least.remove(&scrutinee);
            }
        }
    }
}

/// What entering `continuation` shows of a scrutinee, and the least it is: where a switch is the one transfer into it, and enters it by its default alone, the scrutinee is past each case the switch has from `0` on.
fn shown_by_entry(
    module: &Module,
    transfers: &BTreeMap<ContinuationId, Vec<NodeId>>,
    continuation: ContinuationId,
) -> Option<(ValueId, u32)> {
    let [switch] = transfers.get(&continuation)?.as_slice() else {
        return None;
    };
    let Node::Switch {
        scrutinee: Atom::Value(scrutinee),
        cases,
        default: Some(default),
    } = module.node(*switch)?
    else {
        return None;
    };
    if default.target != continuation || cases.values().any(|case| case.target == continuation) {
        return None;
    }

    cases
        .keys()
        .copied()
        .zip(0..)
        .take_while(|(case, next)| case == next)
        .last()
        .map(|(case, _)| (*scrutinee, case + 1))
}

#[cfg(test)]
mod tests;
