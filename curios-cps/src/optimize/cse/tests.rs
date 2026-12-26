//! Common-subexpression elimination: what dominates, what commutes, and what may not be shared.

use {
    super::*,
    crate::{test_support::*, *},
    std::collections::BTreeMap,
};

#[test]
fn merges_dominated_duplicates_onto_the_first_binder() {
    let (mut module, first_node, second_node, add) =
        duplicate_pair_module(Intrinsic::NatMul, Intrinsic::NatMul, false);

    assert!(dedupe_computations(&mut module));
    assert!(matches!(
        module.node(first_node),
        Some(Node::LetIntrinsic { .. })
    ));
    assert!(module.node(second_node).is_none());
    let first = ValueId(2);
    assert!(matches!(
        module.node(add),
        Some(Node::LetIntrinsic { args, .. })
            if args == &[Atom::Value(first), Atom::Value(first)]
    ));
    module.verify().unwrap();
    assert!(
        !dedupe_computations(&mut module),
        "a second run finds nothing"
    );
}

/// `main(x)` binding a chain of `links` products twice, the first of `x` with itself and each of the one before it with itself, and returning the sum of the two ends, with the nodes binding the products in their order.
fn chain_bound_twice(links: usize) -> (Module, Vec<NodeId>) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let mut products = Vec::new();
    let mut ends = Vec::new();
    for _ in 0..2 {
        let mut last = x;
        for _ in 0..links {
            let product = module.add_value(None);
            products.push((product, last));
            last = product;
        }
        ends.push(Atom::Value(last));
    }
    let sum = module.add_value(Some("sum".into()));
    let returned = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(sum)],
    }));
    let mut next = module.add_node(Node::LetIntrinsic {
        result: sum,
        op: Intrinsic::NatAdd,
        args: ends,
        next: returned,
    });
    let mut nodes = Vec::new();
    for (result, of) in products.into_iter().rev() {
        next = module.add_node(Node::LetIntrinsic {
            result,
            op: Intrinsic::NatMul,
            args: vec![Atom::Value(of), Atom::Value(of)],
            next,
        });
        nodes.push(next);
    }
    nodes.reverse();
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x],
            return_cont,
            body: next,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().unwrap();
    (module, nodes)
}

/// Each link of the second chain is a duplicate only as the one before it is, and one run takes the chain whole.
#[test]
fn merges_a_chain_bound_twice_in_one_run() {
    let (mut module, nodes) = chain_bound_twice(3);

    assert!(dedupe_computations(&mut module));
    let (first, second) = nodes.split_at(3);
    assert!(first.iter().all(|node| module.node(*node).is_some()));
    assert!(second.iter().all(|node| module.node(*node).is_none()));
    module.verify().unwrap();
    assert!(
        !dedupe_computations(&mut module),
        "a second run finds nothing"
    );
}

#[test]
fn normalizes_commutative_operand_order() {
    let (mut module, _, second_node, _) =
        duplicate_pair_module(Intrinsic::NatAdd, Intrinsic::NatAdd, true);

    assert!(dedupe_computations(&mut module));
    assert!(module.node(second_node).is_none());
    module.verify().unwrap();
}

#[test]
fn keeps_noncommutative_swapped_operands_distinct() {
    let (mut module, first_node, second_node, _) =
        duplicate_pair_module(Intrinsic::NatSub, Intrinsic::NatSub, true);

    assert!(!dedupe_computations(&mut module));
    assert!(module.node(first_node).is_some());
    assert!(module.node(second_node).is_some());
}

#[test]
fn reuses_a_dominating_may_trap_result() {
    let (mut module, first_node, second_node, _) =
        duplicate_pair_module(Intrinsic::NatDiv, Intrinsic::NatDiv, false);

    assert!(dedupe_computations(&mut module));
    assert!(module.node(first_node).is_some());
    assert!(module.node(second_node).is_none());
    module.verify().unwrap();
}

#[test]
fn keeps_allocating_ops_distinct() {
    let (mut module, first_node, second_node, _) =
        duplicate_pair_module(Intrinsic::ListAppend, Intrinsic::ListAppend, false);

    assert!(!dedupe_computations(&mut module));
    assert!(module.node(first_node).is_some());
    assert!(module.node(second_node).is_some());
}

#[test]
fn reaches_a_dominated_continuation_but_not_a_sibling() {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let dominating = module.add_value(Some("dominating".into()));
    let dominated = module.add_value(Some("dominated".into()));
    let sibling = module.add_value(Some("sibling".into()));

    // Reached continuation: recomputes the dominating op (must merge) and binds the first sibling occurrence of the shift (must stay).
    let shl_first = module.add_value(Some("shl first".into()));
    let reached = module.reserve_continuation();
    let reached_return = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(dominated)],
    }));
    let reached_shl = module.add_node(Node::LetIntrinsic {
        result: shl_first,
        op: Intrinsic::NatShl,
        args: vec![Atom::Value(x), Atom::Value(x)],
        next: reached_return,
    });
    let reached_body = module.add_node(Node::LetIntrinsic {
        result: dominated,
        op: Intrinsic::NatMul,
        args: vec![Atom::Value(x), Atom::Value(x)],
        next: reached_shl,
    });
    module.define_continuation(
        reached,
        Continuation {
            lineage: None,
            debug_name: Some("reached".into()),
            params: vec![],
            body: reached_body,
            terminates: false,
        },
    );

    // Sibling continuation: computes the same shift as its sibling with no occurrence dominating both — must stay.
    let other = module.reserve_continuation();
    let other_return = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(sibling)],
    }));
    let other_body = module.add_node(Node::LetIntrinsic {
        result: sibling,
        op: Intrinsic::NatShl,
        args: vec![Atom::Value(x), Atom::Value(x)],
        next: other_return,
    });
    module.define_continuation(
        other,
        Continuation {
            lineage: None,
            debug_name: Some("other".into()),
            params: vec![],
            body: other_body,
            terminates: false,
        },
    );

    // The dominating binding sits above the `LetCont`, so it is in scope — and dominates — both members; a binding inside the `LetCont`'s own body subtree would be neither.
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(x),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: reached,
                args: vec![],
            },
        )]),
        default: Some(Edge {
            target: other,
            args: vec![],
        }),
    });
    let letcont = module.add_node(Node::LetCont {
        continuations: vec![reached, other],
        body: switch,
    });
    let bind = module.add_node(Node::LetIntrinsic {
        result: dominating,
        op: Intrinsic::NatMul,
        args: vec![Atom::Value(x), Atom::Value(x)],
        next: letcont,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x],
            return_cont,
            body: bind,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);

    assert!(dedupe_computations(&mut module));
    assert!(module.node(reached_body).is_none(), "dominated dup merges");
    assert!(
        module.node(reached_shl).is_some(),
        "first sibling shl stays"
    );
    assert!(
        module.node(other_body).is_some(),
        "second sibling shl stays"
    );
    let forwards = module.nodes().iter().flatten().any(|node| {
        matches!(node, Node::ApplyCont(edge) if edge.target == return_cont && edge.args == vec![Atom::Value(dominating)])
    });
    assert!(forwards, "the merged use forwards the dominating result");
    module.verify().unwrap();
}

/// What the second of two calls of `helper` in `main` does: the first, `helper(x)`, resumes at `first`, whose body makes the second on `x`, or on `y` where `on_y`, and resumes at `second`, which halts on the sum of both results; where `jumped_into`, a switch on `x` also jumps into `first`, handing it `y`.
struct RepeatedCall {
    module: Module,
    second_call: NodeId,
    second: ContinuationId,
    first_result: ValueId,
}

fn repeated_call(droppable: Droppable, on_y: bool, jumped_into: bool) -> RepeatedCall {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let helper = module.reserve_function();
    let helper_return = module.reserve_continuation();
    let p = module.add_value(Some("p".into()));
    let helper_body = module.add_node(Node::ApplyCont(Edge {
        target: helper_return,
        args: vec![Atom::Value(p)],
    }));
    module.define_function(
        helper,
        Function {
            lineage: None,
            debug_name: Some("helper".into()),
            params: vec![p],
            return_cont: helper_return,
            body: helper_body,
            droppable,
            terminates: true,
        },
    );
    let x = module.add_value(Some("x".into()));
    let y = module.add_value(Some("y".into()));
    let first_result = module.add_value(Some("first result".into()));
    let second_result = module.add_value(Some("second result".into()));

    let sum = module.add_value(Some("sum".into()));
    let second = module.reserve_continuation();
    let halt_sum = module.add_node(halt(vec![Atom::Value(sum)]));
    let read_both = module.add_node(Node::LetIntrinsic {
        result: sum,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(first_result), Atom::Value(second_result)],
        next: halt_sum,
    });
    module.define_continuation(
        second,
        Continuation {
            lineage: None,
            debug_name: Some("second".into()),
            params: vec![second_result],
            body: read_both,
            terminates: false,
        },
    );
    let second_call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(helper),
        args: vec![Atom::Value(if on_y { y } else { x })],
        return_to: second,
    });
    let first_body = module.add_node(Node::LetCont {
        continuations: vec![second],
        body: second_call,
    });
    let first = module.reserve_continuation();
    module.define_continuation(
        first,
        Continuation {
            lineage: None,
            debug_name: Some("first".into()),
            params: vec![first_result],
            body: first_body,
            terminates: false,
        },
    );
    let first_call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(helper),
        args: vec![Atom::Value(x)],
        return_to: first,
    });
    let calls = match jumped_into {
        false => module.add_node(Node::LetCont {
            continuations: vec![first],
            body: first_call,
        }),
        true => {
            let caller = module.reserve_continuation();
            module.define_continuation(
                caller,
                Continuation {
                    lineage: None,
                    debug_name: Some("caller".into()),
                    params: vec![],
                    body: first_call,
                    terminates: false,
                },
            );
            let switch = module.add_node(Node::Switch {
                scrutinee: Atom::Value(x),
                cases: BTreeMap::from([(
                    0,
                    Edge {
                        target: first,
                        args: vec![Atom::Value(y)],
                    },
                )]),
                default: Some(Edge {
                    target: caller,
                    args: vec![],
                }),
            });
            module.add_node(Node::LetCont {
                continuations: vec![first, caller],
                body: switch,
            })
        }
    };
    let body = module.add_node(Node::LetFun {
        functions: vec![helper],
        body: calls,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x, y],
            return_cont: entry_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().unwrap();
    RepeatedCall {
        module,
        second_call,
        second,
        first_result,
    }
}

#[test]
fn a_droppable_call_repeated_where_the_first_resumes_jumps_with_its_results() {
    let RepeatedCall {
        mut module,
        second_call,
        second,
        first_result,
    } = repeated_call(Droppable::ALWAYS, false, false);

    assert!(dedupe_computations(&mut module));
    assert!(matches!(
        module.node(second_call),
        Some(Node::ApplyCont(edge))
            if edge.target == second && edge.args == vec![Atom::Value(first_result)]
    ));
    // What follows the second call reads the first one's result, so a computation over either is one computation in this run.
    assert!(matches!(
        module.node(module[second].body),
        Some(Node::LetIntrinsic { args, .. })
            if args == &[Atom::Value(first_result), Atom::Value(first_result)]
    ));
    module.verify().unwrap();
    assert!(
        !dedupe_computations(&mut module),
        "a second run finds nothing"
    );
}

#[test]
fn a_call_that_may_not_drop_is_made_again() {
    let RepeatedCall {
        mut module,
        second_call,
        ..
    } = repeated_call(Droppable::Never, false, false);

    assert!(!dedupe_computations(&mut module));
    assert!(matches!(
        module.node(second_call),
        Some(Node::ApplyFun { .. })
    ));
}

#[test]
fn a_call_on_other_operands_is_made_again() {
    let RepeatedCall {
        mut module,
        second_call,
        ..
    } = repeated_call(Droppable::ALWAYS, true, false);

    assert!(!dedupe_computations(&mut module));
    assert!(matches!(
        module.node(second_call),
        Some(Node::ApplyFun { .. })
    ));
}

#[test]
fn a_resume_something_else_jumps_into_holds_no_call_s_results() {
    let RepeatedCall {
        mut module,
        second_call,
        ..
    } = repeated_call(Droppable::ALWAYS, false, true);

    assert!(!dedupe_computations(&mut module));
    assert!(matches!(
        module.node(second_call),
        Some(Node::ApplyFun { .. })
    ));
}
