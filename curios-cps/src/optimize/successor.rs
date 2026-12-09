//! An order against a successor folded into the order of the other strictness against what the successor is of.
//!
//! `a < b` on `Nat` and `Int` is `/std`'s `a + 1 <= b`, and reaches here as `NatAdd` of `a` and `1` handed to `NatLe`. On the integers the successor is exact in both directions, so `a + 1 <= b` is `a < b` and `b < a + 1` is `b <= a`: one comparison in place of an addition and a comparison, which the host computes in one instruction. The second is what a negated strict order folds to ([`fold_negated_comparisons`](super::fold_negated_comparisons)), `not(a + 1 <= b)` being `b < a + 1`.
//!
//! The successor's operand is in scope wherever its sum is: a binding's lexical scope is its dominance region, the premise [`dedupe_computations`](super::dedupe_computations) rests on, and the sum is read only below it. So the folded comparison reads what the sum read, and the sum is left for the passes that drop what nothing reads.

#[cfg(test)]
mod tests;

use {
    crate::{Atom, Intrinsic, Literal, Module, Node, ValueId},
    curios_num::{Integer, Natural},
    std::collections::BTreeMap,
};

/// Fold every order of `Nat` or `Int` against a successor into the order of the other strictness against the successor's operand, answering whether any was folded.
pub fn fold_successor_comparisons(module: &mut Module) -> bool {
    let successors = module
        .live_nodes()
        .filter_map(|(_, node)| match node {
            Node::LetIntrinsic {
                result, op, args, ..
            } => Some((*result, successor(*op, args)?)),
            _ => None,
        })
        .collect::<BTreeMap<ValueId, (Intrinsic, Atom)>>();
    let folds = module
        .live_nodes()
        .filter_map(|(id, node)| {
            let Node::LetIntrinsic {
                result,
                op,
                args,
                next,
            } = node
            else {
                return None;
            };
            let [left, right] = args.as_slice() else {
                return None;
            };
            let of = |atom: &Atom, sum: Intrinsic| match atom {
                Atom::Value(value) => match successors.get(value)? {
                    (summed, operand) if *summed == sum => Some(operand.clone()),
                    _ => None,
                },
                _ => None,
            };
            let (op, args) = match *op {
                Intrinsic::NatLe => (
                    Intrinsic::NatLt,
                    vec![of(left, Intrinsic::NatAdd)?, right.clone()],
                ),
                Intrinsic::NatLt => (
                    Intrinsic::NatLe,
                    vec![left.clone(), of(right, Intrinsic::NatAdd)?],
                ),
                Intrinsic::IntLe => (
                    Intrinsic::IntLt,
                    vec![of(left, Intrinsic::IntAdd)?, right.clone()],
                ),
                Intrinsic::IntLt => (
                    Intrinsic::IntLe,
                    vec![left.clone(), of(right, Intrinsic::IntAdd)?],
                ),
                _ => return None,
            };
            Some((
                id,
                Node::LetIntrinsic {
                    result: *result,
                    op,
                    args,
                    next: *next,
                },
            ))
        })
        .collect::<Vec<_>>();
    let folded = !folds.is_empty();
    for (id, node) in folds {
        module.set_node(id, node);
    }
    folded
}

/// The addition `op` over `args` is, with the operand it is the successor of: `None` for anything that adds no literal one, on `Nat` or on `Int`, to a value.
fn successor(op: Intrinsic, args: &[Atom]) -> Option<(Intrinsic, Atom)> {
    let one = match op {
        Intrinsic::NatAdd => Literal::Nat(Natural::from(1u32)),
        Intrinsic::IntAdd => Literal::Int(Integer::from(1i32)),
        _ => return None,
    };
    match args {
        [Atom::Literal(literal), operand] | [operand, Atom::Literal(literal)]
            if *literal == one && !matches!(operand, Atom::Literal(_)) =>
        {
            Some((op, operand.clone()))
        }
        _ => None,
    }
}
