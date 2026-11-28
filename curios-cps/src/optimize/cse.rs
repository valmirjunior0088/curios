//! Scoped common-subexpression elimination over deterministic intrinsics and droppable known calls.
//!
//! In this CPS a binding's lexical scope is its dominance region: every use of a `LetIntrinsic` result sits inside the binder's subtree, and any jump into a `LetCont` member comes from within that subtree, after the bindings above it executed. Walking each function's node tree with a scoped table of `(op, operands)` therefore finds exactly the duplicates whose dominating occurrence already ran, which is what makes reusing its result sound even for `MayTrap` ops (see [`Intrinsic::cse_eligible`]). A call's results are its resume continuation's parameters, so where a call of a known function is the one entry of its resume, every run of the resume's body follows that call: the body is the call's dominance region, and a call there of the same function on the same operands has its results already, a function droppable for what it is handed running a second time as no event a program observes ([`Module::may_drop_call`]). The table never crosses a nested function definition: sharing across one would grow its closure environment, a size tradeoff this pass refuses.

use {
    crate::{
        Atom, Callee, ContinuationId, Edge, FunctionId, Intrinsic, Literal, Module, Node, NodeId,
        ValueId, rewire_node, rewrite_atoms,
    },
    curios_num::{Binary, Integer, Natural},
    std::collections::{BTreeMap, BTreeSet, btree_map::Entry},
};

/// An operand under a total order, with `Flt` by bit pattern and packed data by the value's own, so commutative normalization can sort and the scope table can key deterministically.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
enum AtomKey {
    Value(u32),
    Fun(u32),
    Nat(Natural),
    Int(Integer),
    Flt(u64),
    Bytes(Binary),
    Filler,
}

fn atom_key(atom: &Atom) -> AtomKey {
    match atom {
        Atom::Value(value) => AtomKey::Value(value.index() as u32),
        Atom::Fun(function) => AtomKey::Fun(function.index() as u32),
        Atom::Literal(Literal::Nat(value)) => AtomKey::Nat(value.clone()),
        Atom::Literal(Literal::Int(value)) => AtomKey::Int(value.clone()),
        Atom::Literal(Literal::Flt(value)) => AtomKey::Flt(value.to_bits()),
        Atom::Literal(Literal::Bytes(value)) => AtomKey::Bytes(value.clone()),
        Atom::Filler => AtomKey::Filler,
    }
}

/// What a computation is told apart by: its operation, an intrinsic's or a known callee's, and its operands.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
enum Key {
    Intrinsic(Intrinsic, Vec<AtomKey>),
    Call(FunctionId, Vec<AtomKey>),
}

fn intrinsic_key(op: Intrinsic, args: &[Atom]) -> Key {
    let mut keys = args.iter().map(atom_key).collect::<Vec<_>>();
    if op.is_commutative() {
        keys.sort();
    }
    Key::Intrinsic(op, keys)
}

fn call_key(callee: FunctionId, args: &[Atom]) -> Key {
    Key::Call(callee, args.iter().map(atom_key).collect())
}

/// What a computation binds: an intrinsic's one result, or a call's results, its resume's parameters.
#[derive(Clone)]
enum Bound {
    Result(ValueId),
    Results(Vec<ValueId>),
}

/// One scope-walk work item: visit a node under the current table, or retract what a binder inserted once its subtree is done. The LIFO order makes retraction happen exactly between a `LetCont`'s sibling subtrees, which is what keeps one sibling's bindings invisible to the next.
///
/// A retraction names the *node* or the resume, not the key it inserted. The walk never mutates the module — every rewrite is batched after the last function is walked — so the node, or the call a resume is entered from, still carries the operator and operands that produced its key, and recomputing costs one key. Carrying the key instead would park an owned `Vec<AtomKey>` here for the whole extent of the binder's subtree, and an `AtomKey::Bytes` holds a packed literal's entire byte string, so a chain of literal-bearing intrinsics would hold one copy of each literal per pending retraction.
enum Task {
    Visit(NodeId),
    Retract(NodeId),
    /// Enter a resume's body with its call's results in the table, where no call of the same key is in scope already.
    Resume(ContinuationId),
    RetractResume(ContinuationId),
}

/// The calls whose results a resume's body may reuse: each resume a droppable call of a known function is the one entry of, with that call's node.
fn resumed_calls(module: &Module) -> BTreeMap<ContinuationId, NodeId> {
    let entries = module.continuation_entries();
    module
        .live_nodes()
        .filter_map(|(node, definition)| match definition {
            Node::ApplyFun {
                callee: Callee::Known(callee),
                args,
                return_to,
            } if entries
                .get(return_to)
                .is_some_and(|from| from == &[Some(*callee)])
                && module.may_drop_call(*callee, args) =>
            {
                Some((*return_to, node))
            }
            _ => None,
        })
        .collect()
}

fn resumed_key(module: &Module, call: NodeId) -> Key {
    let Some(Node::ApplyFun {
        callee: Callee::Known(callee),
        args,
        ..
    }) = module.node(call)
    else {
        unreachable!("a resumed call names a known call this walk read")
    };
    call_key(*callee, args)
}

/// Remove every computation whose key already has a binding in scope: an intrinsic's binding goes, its uses rewritten to the dominating result, and a call becomes a jump to its resume with the results of the call that dominates it. One walk collects every duplicate — a duplicate of a duplicate resolves to the first binder because only the first occupies the table — and the rewrites apply as a batch afterwards.
pub fn dedupe_computations(module: &mut Module) -> bool {
    debug_assert_single_owner(module);

    let resumed = resumed_calls(module);
    let mut substitutions = BTreeMap::new();
    let mut duplicates = Vec::new();
    let mut jumps = Vec::new();
    let functions = module.function_ids().collect::<Vec<_>>();
    for function in functions {
        let mut table = BTreeMap::<Key, Bound>::new();
        let mut work = vec![Task::Visit(module.function(function).unwrap().body)];
        let mut visited = BTreeSet::new();
        while let Some(task) = work.pop() {
            let node_id = match task {
                Task::Visit(node_id) => node_id,
                Task::Retract(node) => {
                    let Node::LetIntrinsic { op, args, .. } = module
                        .node(node)
                        .expect("a retraction names a node this walk visited")
                    else {
                        unreachable!("a retraction is scheduled only for a LetIntrinsic")
                    };

                    table.remove(&intrinsic_key(*op, args));
                    continue;
                }
                Task::Resume(resume) => {
                    let definition = module
                        .continuation(resume)
                        .expect("a resume names a continuation this walk met");
                    if let Entry::Vacant(slot) = table.entry(resumed_key(module, resumed[&resume]))
                    {
                        slot.insert(Bound::Results(definition.params.clone()));
                        work.push(Task::RetractResume(resume));
                    }
                    work.push(Task::Visit(definition.body));
                    continue;
                }
                Task::RetractResume(resume) => {
                    table.remove(&resumed_key(module, resumed[&resume]));
                    continue;
                }
            };
            if !visited.insert(node_id) {
                continue;
            }
            match module.node(node_id).unwrap() {
                Node::LetIntrinsic {
                    result,
                    op,
                    args,
                    next,
                } => {
                    if op.cse_eligible() {
                        let key = intrinsic_key(*op, args);
                        if let Some(Bound::Result(existing)) = table.get(&key) {
                            substitutions.insert(*result, Atom::Value(*existing));
                            duplicates.push((node_id, *result, *next));
                        } else {
                            table.insert(key, Bound::Result(*result));
                            work.push(Task::Retract(node_id));
                        }
                    }
                    work.push(Task::Visit(*next));
                }
                Node::ApplyFun {
                    callee: Callee::Known(callee),
                    args,
                    return_to,
                } => {
                    // The key's first call was droppable for these operands, as `resumed_calls` asks before its results enter the table, so this call, one callee on one set of operands, is too.
                    if let Some(Bound::Results(results)) = table.get(&call_key(*callee, args)) {
                        jumps.push((
                            node_id,
                            Edge {
                                target: *return_to,
                                args: results.iter().copied().map(Atom::Value).collect(),
                            },
                        ));
                    }
                }
                Node::LetValue { next, .. } => work.push(Task::Visit(*next)),
                Node::LetFun { body, .. } => work.push(Task::Visit(*body)),
                Node::LetCont {
                    continuations,
                    body,
                } => {
                    for continuation in continuations.iter().rev() {
                        if let Some(definition) = module.continuation(*continuation) {
                            work.push(match resumed.contains_key(continuation) {
                                true => Task::Resume(*continuation),
                                false => Task::Visit(definition.body),
                            });
                        }
                    }
                    work.push(Task::Visit(*body));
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
    }

    if duplicates.is_empty() && jumps.is_empty() {
        return false;
    }
    rewrite_atoms(module, &substitutions);
    for (node, result, next) in duplicates {
        rewire_node(module, node, next);
        module.remove_node(node);
        module.remove_value(result);
    }
    for (node, edge) in jumps {
        *module
            .node_mut(node)
            .expect("a merged call names a live node") = Node::ApplyCont(edge);
    }
    true
}

/// The scope-is-dominance argument requires the node graph to be a tree: every node a function's body reaches is reached once. No pass creates sharing and [`Module::verify`] refuses a node reached twice; this holds the module to the verifier's own statement of the rule ([`Module::node_owners`]) where this pass relies on it, which is mid-round, between verifications.
fn debug_assert_single_owner(module: &Module) {
    if cfg!(debug_assertions)
        && let Err(error) = module.node_owners()
    {
        panic!("scoped CSE reads a node graph that is no tree: {error}");
    }
}

#[cfg(test)]
mod tests;
