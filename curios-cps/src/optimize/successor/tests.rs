//! An order against a successor folded into the order of the other strictness, and what is left as it stands.

use {
    super::*,
    crate::{Droppable, Edge, Function, NodeId},
};

/// `main(x, y)` computing `sum` of `x` and `operand`, then `op` of that sum against `y` on the side `sum_first` says, which it returns: the module, the comparison's node, and the two parameters.
fn compared(
    sum: Intrinsic,
    operand: Literal,
    op: Intrinsic,
    sum_first: bool,
) -> (Module, NodeId, ValueId, ValueId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let y = module.add_value(Some("y".into()));
    let summed = module.add_value(Some("summed".into()));
    let answer = module.add_value(Some("answer".into()));
    let return_node = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(answer)],
    }));
    let args = match sum_first {
        true => vec![Atom::Value(summed), Atom::Value(y)],
        false => vec![Atom::Value(y), Atom::Value(summed)],
    };
    let comparison = module.add_node(Node::LetIntrinsic {
        result: answer,
        op,
        args,
        next: return_node,
    });
    let addition = module.add_node(Node::LetIntrinsic {
        result: summed,
        op: sum,
        args: vec![Atom::Value(x), Atom::Literal(operand)],
        next: comparison,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x, y],
            return_cont,
            body: addition,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    (module, comparison, x, y)
}

fn nat_one() -> Literal {
    Literal::Nat(Natural::from(1u32))
}

fn int_one() -> Literal {
    Literal::Int(Integer::from(1i32))
}

/// On `Nat` and on `Int`, `x + 1 <= y` folds into `x < y`, and `y < x + 1` into `y <= x`.
#[test]
fn an_order_against_a_successor_is_the_other_strictness_against_its_operand() {
    for (sum, one, op, sum_first, folded) in [
        (
            Intrinsic::NatAdd,
            nat_one(),
            Intrinsic::NatLe,
            true,
            Intrinsic::NatLt,
        ),
        (
            Intrinsic::NatAdd,
            nat_one(),
            Intrinsic::NatLt,
            false,
            Intrinsic::NatLe,
        ),
        (
            Intrinsic::IntAdd,
            int_one(),
            Intrinsic::IntLe,
            true,
            Intrinsic::IntLt,
        ),
        (
            Intrinsic::IntAdd,
            int_one(),
            Intrinsic::IntLt,
            false,
            Intrinsic::IntLe,
        ),
    ] {
        let (mut module, comparison, x, y) = compared(sum, one, op, sum_first);
        assert!(fold_successor_comparisons(&mut module), "{op:?}");
        let expected = match sum_first {
            true => vec![Atom::Value(x), Atom::Value(y)],
            false => vec![Atom::Value(y), Atom::Value(x)],
        };
        assert!(
            matches!(
                module.node(comparison),
                Some(Node::LetIntrinsic { op, args, .. }) if *op == folded && *args == expected
            ),
            "{op:?}: {:?}",
            module.node(comparison)
        );
        module.verify().unwrap();
    }
}

/// What is no order against a successor stands: a sum of two, a successor on the side its strictness does not move, an order of the other carrier's sum, and an equality.
#[test]
fn what_orders_against_no_successor_stands() {
    for (sum, operand, op, sum_first) in [
        (
            Intrinsic::NatAdd,
            Literal::Nat(Natural::from(2u32)),
            Intrinsic::NatLe,
            true,
        ),
        (Intrinsic::NatAdd, nat_one(), Intrinsic::NatLe, false),
        (Intrinsic::NatAdd, nat_one(), Intrinsic::NatLt, true),
        (Intrinsic::NatAdd, nat_one(), Intrinsic::IntLe, true),
        (Intrinsic::NatAdd, nat_one(), Intrinsic::NatEql, true),
    ] {
        let (mut module, comparison, _, _) = compared(sum, operand, op, sum_first);
        assert!(!fold_successor_comparisons(&mut module), "{op:?}");
        assert!(matches!(
            module.node(comparison),
            Some(Node::LetIntrinsic { op: found, .. }) if *found == op
        ));
    }
}
