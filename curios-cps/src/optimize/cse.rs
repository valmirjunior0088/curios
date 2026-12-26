//! Scoped common-subexpression elimination over deterministic intrinsics and droppable known calls.
//!
//! In this CPS a binding's lexical scope is its dominance region: every use of a `LetIntrinsic` result sits inside the binder's subtree, and any jump into a `LetCont` member comes from within that subtree, after the bindings above it executed. Walking each function's node tree with a scoped table of `(op, operands)` therefore finds exactly the duplicates whose dominating occurrence already ran, which is what makes reusing its result sound even for `MayTrap` ops (see [`Intrinsic::cse_eligible`]). A call's results are its resume continuation's parameters, so where a call of a known function is the one entry of its resume, every run of the resume's body follows that call: the body is the call's dominance region, and a call there of the same function on the same operands has its results already, a function droppable for what it is handed running a second time as no event a program observes ([`Module::may_drop_call`]). The table never crosses a nested function definition: sharing across one would grow its closure environment, a size tradeoff this pass refuses.

use {
    crate::{
        Atom, Callee, ContinuationId, Edge, FunctionId, Intrinsic, Literal, Module, Node, NodeId,
        ValueId, rewrite_atoms, splice_dead_nodes,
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

/// The keys of `args`, an operand `repeats` holds keyed as the one it repeats, so that a computation over duplicates is found to be one itself in the run that finds them.
fn operand_keys(args: &[Atom], repeats: &BTreeMap<ValueId, Atom>) -> Vec<AtomKey> {
    args.iter()
        .map(|arg| match arg {
            Atom::Value(value) => atom_key(repeats.get(value).unwrap_or(arg)),
            Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => atom_key(arg),
        })
        .collect()
}

fn intrinsic_key(op: Intrinsic, args: &[Atom], repeats: &BTreeMap<ValueId, Atom>) -> Key {
    let mut keys = operand_keys(args, repeats);
    if op.is_commutative() {
        keys.sort();
    }
    Key::Intrinsic(op, keys)
}

fn call_key(callee: FunctionId, args: &[Atom], repeats: &BTreeMap<ValueId, Atom>) -> Key {
    Key::Call(callee, operand_keys(args, repeats))
}

/// What a computation binds: an intrinsic's one result, or a call's results, its resume's parameters.
#[derive(Clone)]
enum Bound {
    Result(ValueId),
    Results(Vec<ValueId>),
}

/// One scope-walk work item: visit a node under the current table, or retract what a binder inserted once its subtree is done. The LIFO order makes retraction happen exactly between a `LetCont`'s sibling subtrees, which is what keeps one sibling's bindings invisible to the next.
///
/// A retraction carries the operator and operands that produced its key, borrowed from the node the walk read them off, not the key it inserted. The walk never mutates the module — every rewrite is batched after the last function is walked — so the borrow stands, and recomputing costs one key. It is the one inserted: what an operand repeats is settled where the operand is bound, never between the two. Carrying the key instead would park an owned `Vec<AtomKey>` here for the whole extent of the binder's subtree, and an `AtomKey::Bytes` holds a packed literal's entire byte string, so a chain of literal-bearing intrinsics would hold one copy of each literal per pending retraction.
enum Task<'m> {
    Visit(NodeId),
    Retract(Intrinsic, &'m [Atom]),
    /// Enter a resume's body with its call's results in the table, or, where a call of the same key is in scope already, with that call's results in place of its own.
    Resume(ContinuationId),
    RetractResume(Resumed<'m>),
}

/// A droppable call of a known function, the one entry of the resume it returns to: its callee and its operands, borrowed from its node.
#[derive(Clone, Copy)]
struct Resumed<'m> {
    callee: FunctionId,
    args: &'m [Atom],
}

impl Resumed<'_> {
    fn key(self, repeats: &BTreeMap<ValueId, Atom>) -> Key {
        call_key(self.callee, self.args, repeats)
    }
}

/// The calls whose results a resume's body may reuse: each resume a droppable call of a known function is the one entry of, with that call.
fn resumed_calls(module: &Module) -> BTreeMap<ContinuationId, Resumed<'_>> {
    let entries = module.continuation_entries();
    module
        .live_nodes()
        .filter_map(|(_, definition)| match definition {
            Node::ApplyFun {
                callee: Callee::Known(callee),
                args,
                return_to,
            } if entries
                .get(return_to)
                .is_some_and(|from| from == &[Some(*callee)])
                && module.may_drop_call(*callee, args) =>
            {
                Some((
                    *return_to,
                    Resumed {
                        callee: *callee,
                        args,
                    },
                ))
            }
            _ => None,
        })
        .collect()
}

/// Remove every computation whose key already has a binding in scope: an intrinsic's binding goes, its uses rewritten to the dominating result, and a call becomes a jump to its resume with the results of the call that dominates it. One walk collects every duplicate — a duplicate of a duplicate resolves to the first binder because only the first occupies the table, and a computation over duplicates is keyed over what they repeat ([`operand_keys`]) — and the rewrites apply as a batch afterwards. A chain bound twice so goes in one run, where a link a run would cost the optimizer a round of every pass for each.
///
/// The scope-is-dominance argument requires the node graph to be a tree: every node a function's body reaches is reached once. No pass creates sharing, and the structure each round closes on holds it, its ownership clause ([`Module::verify_structure`]), as the optimizer's rounds are tested to.
pub fn dedupe_computations(module: &mut Module) -> bool {
    let resumed = resumed_calls(module);
    let mut substitutions = BTreeMap::new();
    let mut duplicates = Vec::new();
    let mut jumps = Vec::new();
    let functions = module.function_ids().collect::<Vec<_>>();
    for function in functions {
        let mut table = BTreeMap::<Key, Bound>::new();
        let mut work = vec![Task::Visit(module[function].body)];
        let mut visited = BTreeSet::new();
        while let Some(task) = work.pop() {
            let node_id = match task {
                Task::Visit(node_id) => node_id,
                Task::Retract(op, args) => {
                    table.remove(&intrinsic_key(op, args, &substitutions));
                    continue;
                }
                Task::Resume(resume) => {
                    let definition = &module[resume];
                    let call = resumed[&resume];
                    match table.entry(call.key(&substitutions)) {
                        Entry::Vacant(slot) => {
                            slot.insert(Bound::Results(definition.params.clone()));
                            work.push(Task::RetractResume(call));
                        }
                        // The call goes, and the jump in its place, the resume's one entry, hands it these.
                        Entry::Occupied(slot) => {
                            if let Bound::Results(results) = slot.get() {
                                let results = results.iter().copied().map(Atom::Value);
                                substitutions
                                    .extend(definition.params.iter().copied().zip(results));
                            }
                        }
                    }
                    work.push(Task::Visit(definition.body));
                    continue;
                }
                Task::RetractResume(call) => {
                    table.remove(&call.key(&substitutions));
                    continue;
                }
            };
            if !visited.insert(node_id) {
                continue;
            }
            match &module[node_id] {
                Node::LetIntrinsic {
                    result,
                    op,
                    args,
                    next,
                } => {
                    if op.cse_eligible() {
                        let key = intrinsic_key(*op, args, &substitutions);
                        if let Some(Bound::Result(existing)) = table.get(&key) {
                            substitutions.insert(*result, Atom::Value(*existing));
                            duplicates.push((node_id, *result, *next));
                        } else {
                            table.insert(key, Bound::Result(*result));
                            work.push(Task::Retract(*op, args));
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
                    if let Some(Bound::Results(results)) =
                        table.get(&call_key(*callee, args, &substitutions))
                    {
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
    let redirect = duplicates
        .iter()
        .map(|&(node, _, next)| (node, next))
        .collect();
    splice_dead_nodes(module, &redirect);
    for (node, result, _) in duplicates {
        module.remove_node(node);
        module.remove_value(result);
    }
    for (node, edge) in jumps {
        module[node] = Node::ApplyCont(edge);
    }
    true
}

#[cfg(test)]
mod tests;
