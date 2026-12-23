//! Module builders the CPS suites share, so a test states only the flow it is about.
//!
//! Every file here hand-assembles a `Module` node by node — there is no builder in the product to lean on, the way the ANF suites lean on `curios_anf::Builder` — and each would otherwise re-derive the same closing move: reserve a function, reserve its return continuation, define it as `main`, make it the entry. [`module_with`] is that move, and the rest are the shaped fixtures more than one suite reaches for.
//!
//! Read by the suites across the crate, and one check by `curios`'s: what a round of the optimizer closes on ([`verify_structure`]).

use {
    crate::*,
    curios_abi::{ForeignFunction, WireReturn, WireSignature, WireType},
    curios_num::Natural,
    std::{
        collections::{BTreeMap, BTreeSet},
        sync::Arc,
    },
};

/// The round-boundary subset of [`Module::verify`]: every structural clause, without the row-vocabulary ones.
///
/// A round's close leaves scoping, ownership and arities canonical, but the vocabulary clause holds only of the *converged* module: constant folding pushes a decided reply's payload into both arms of its dispatch, so until a later round threads the decided switch and prunes behind it, the dead arm legitimately reads that payload in the other vocabulary — the tag the fold decided is what keeps it honest, and no per-round rewrite is obliged to have cleaned it up yet. `/std/Parse`'s reply dispatches reach this state on every `pure`-fed combinator, so the full check at a round boundary would refuse half the cross-stage corpus that the exit gate admits. The exit verify keeps the full set, so a mismatch that survives convergence is still refused where its premise actually holds.
pub fn verify_structure(module: &Module) -> Result<(), VerifyError> {
    module.verify_structure()
}

/// A halt reading `args`, through a row that does not return, `/exit: (Byte) -> Never` — the terminal a fixture ends a path with when what it passes must stay live.
pub fn halt(args: Vec<Atom>) -> Node {
    Node::Halt {
        function: Arc::new(ForeignFunction {
            name: "/exit".to_string(),
            signature: WireSignature {
                params: vec![WireType::Byte],
                returns: WireReturn::Never,
            },
        }),
        args,
    }
}

/// A halt reading nothing of the program's own: its code is the literal zero.
pub fn halt_zero() -> Node {
    halt(vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))])
}

/// One function whose body is `body_of(&mut module)`, so each test states only the flow it is about.
pub fn module_with(body_of: impl FnOnce(&mut Module) -> NodeId) -> Module {
    let mut module = Module::default();
    let body = body_of(&mut module);
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);
    module
}

pub fn call_graph(edges: &[(u32, &[u32])]) -> BTreeMap<FunctionId, BTreeSet<FunctionId>> {
    edges
        .iter()
        .map(|(function, successors)| {
            (
                FunctionId(*function),
                successors.iter().map(|s| FunctionId(*s)).collect(),
            )
        })
        .collect()
}

pub struct PolymorphicLoop {
    pub module: Module,
    pub call1: NodeId,
    pub call2: NodeId,
    pub loop_fn: FunctionId,
}

/// Build `loop(op, n)` which indirectly calls `op(n)` and recurses forwarding `op`, called from `entry` as `loop(add, 3)` then `loop(second, 4)`. When `second` differs from `add` the two contexts disagree. `padding` prepends dead `LetIntrinsic` nodes to `loop`'s body to inflate its node count.
pub fn polymorphic_loop(second_is_mul: bool, padding: usize) -> PolymorphicLoop {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();

    let trivial = |module: &mut Module, name: &str| {
        let function = module.reserve_function();
        let function_return = module.reserve_continuation();
        let param = module.add_value(Some(format!("{name} x")));
        let function_body = module.add_node(Node::ApplyCont(Edge {
            target: function_return,
            args: vec![Atom::Value(param)],
        }));
        module.define_function(
            function,
            Function {
                lineage: None,
                debug_name: Some(name.into()),
                params: vec![param],
                return_cont: function_return,
                body: function_body,
                droppable: Droppable::Never,
                terminates: false,
            },
        );
        function
    };
    let add = trivial(&mut module, "add");
    let mul = trivial(&mut module, "mul");

    let loop_fn = module.reserve_function();
    let loop_return = module.reserve_continuation();
    let op = module.add_value(Some("op".into()));
    let n = module.add_value(Some("n".into()));
    let after = module.reserve_continuation();
    let after_r = module.add_value(Some("after r".into()));
    let after_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_fn),
        args: vec![Atom::Value(op), Atom::Value(after_r)],
        return_to: loop_return,
    });
    module.define_continuation(
        after,
        Continuation {
            lineage: None,
            debug_name: Some("after".into()),
            params: vec![after_r],
            body: after_body,
            terminates: false,
        },
    );
    let recur = module.reserve_continuation();
    let recur_m = module.add_value(Some("recur m".into()));
    let recur_body = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(op),
        args: vec![Atom::Value(recur_m)],
        return_to: after,
    });
    module.define_continuation(
        recur,
        Continuation {
            lineage: None,
            debug_name: Some("recur".into()),
            params: vec![recur_m],
            body: recur_body,
            terminates: false,
        },
    );
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(n),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: loop_return,
                args: vec![Atom::Value(n)],
            },
        )]),
        default: Some(Edge {
            target: recur,
            args: vec![Atom::Value(n)],
        }),
    });
    let scope = module.add_node(Node::LetCont {
        continuations: vec![recur, after],
        body: switch,
    });
    let mut loop_body = scope;
    for _ in 0..padding {
        let dead = module.add_value(None);
        loop_body = module.add_node(Node::LetIntrinsic {
            result: dead,
            op: Intrinsic::NatAdd,
            args: vec![
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
            ],
            next: loop_body,
        });
    }
    module.define_function(
        loop_fn,
        Function {
            lineage: None,
            debug_name: Some("loop".into()),
            params: vec![op, n],
            return_cont: loop_return,
            body: loop_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let second = if second_is_mul { mul } else { add };
    let x1 = module.add_value(Some("x1".into()));
    let call2 = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_fn),
        args: vec![
            Atom::Fun(second),
            Atom::Literal(Literal::Nat(Natural::from(4u32))),
        ],
        return_to: entry_return,
    });
    let k1 = module.reserve_continuation();
    module.define_continuation(
        k1,
        Continuation {
            lineage: None,
            debug_name: Some("k1".into()),
            params: vec![x1],
            body: call2,
            terminates: false,
        },
    );
    let call1 = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_fn),
        args: vec![
            Atom::Fun(add),
            Atom::Literal(Literal::Nat(Natural::from(3u32))),
        ],
        return_to: k1,
    });
    let outer = module.add_node(Node::LetCont {
        continuations: vec![k1],
        body: call1,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![loop_fn, add, mul],
        body: outer,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: entry_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().expect("the module verifies");
    PolymorphicLoop {
        module,
        call1,
        call2,
        loop_fn,
    }
}

pub fn known_callee(module: &Module, node: NodeId) -> FunctionId {
    match &module[node] {
        Node::ApplyFun {
            callee: Callee::Known(callee),
            ..
        } => *callee,
        _ => panic!("call site changed shape"),
    }
}

// Build `helper(x) = x`, non-escaping, called from `entry` at one or two external sites. Returns the module and the helper function.
pub fn helper_called(two_sites: bool) -> (Module, FunctionId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let helper = module.reserve_function();
    let helper_return = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let helper_body = module.add_node(Node::ApplyCont(Edge {
        target: helper_return,
        args: vec![Atom::Value(x)],
    }));
    module.define_function(
        helper,
        Function {
            lineage: None,
            debug_name: Some("helper".into()),
            params: vec![x],
            return_cont: helper_return,
            body: helper_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let inner = if two_sites {
        let call2 = module.add_node(Node::ApplyFun {
            callee: Callee::Known(helper),
            args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
            return_to: entry_return,
        });
        let param = module.add_value(None);
        let bridge = module.reserve_continuation();
        module.define_continuation(
            bridge,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![param],
                body: call2,
                terminates: false,
            },
        );
        let call1 = module.add_node(Node::ApplyFun {
            callee: Callee::Known(helper),
            args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
            return_to: bridge,
        });
        module.add_node(Node::LetCont {
            continuations: vec![bridge],
            body: call1,
        })
    } else {
        module.add_node(Node::ApplyFun {
            callee: Callee::Known(helper),
            args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
            return_to: entry_return,
        })
    };
    let body = module.add_node(Node::LetFun {
        functions: vec![helper],
        body: inner,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: entry_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().expect("the module verifies");
    (module, helper)
}

/// `main` binds `v`, then defines `helper` and `owner` in one group: `helper(x)` returns `v`, which it captures, and `owner(y)` calls `helper(y)` once without mentioning `v` itself; `main` calls `owner` once. Every pass that moves `helper`'s body to its site must admit it — `v` is in scope there by lexical scoping, whatever `owner`'s own body names.
pub fn capture_unmentioned_by_owner() -> (Module, FunctionId, FunctionId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let helper = module.reserve_function();
    let helper_return = module.reserve_continuation();
    let owner = module.reserve_function();
    let owner_return = module.reserve_continuation();
    let v = module.add_value(Some("v".into()));

    let x = module.add_value(Some("x".into()));
    let helper_body = module.add_node(Node::ApplyCont(Edge {
        target: helper_return,
        args: vec![Atom::Value(v)],
    }));
    module.define_function(
        helper,
        Function {
            lineage: None,
            debug_name: Some("helper".into()),
            params: vec![x],
            return_cont: helper_return,
            body: helper_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let y = module.add_value(Some("y".into()));
    let owner_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(helper),
        args: vec![Atom::Value(y)],
        return_to: owner_return,
    });
    module.define_function(
        owner,
        Function {
            lineage: None,
            debug_name: Some("owner".into()),
            params: vec![y],
            return_cont: owner_return,
            body: owner_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let call_owner = module.add_node(Node::ApplyFun {
        callee: Callee::Known(owner),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        return_to: entry_return,
    });
    let group = module.add_node(Node::LetFun {
        functions: vec![helper, owner],
        body: call_owner,
    });
    let body = module.add_node(Node::LetValue {
        result: v,
        value: ValueExpr::Literal(Literal::Nat(Natural::from(7u32))),
        next: group,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: entry_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().expect("the module verifies");
    (module, helper, owner)
}

/// A variant family's row of two slots, its tag and one payload: the vocabulary a tagged fixture builds in, and the one a pattern specialization reads.
pub fn tagged_family(module: &mut Module, name: &str) -> RowId {
    module.add_row(Row {
        debug_name: Some(name.into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    })
}

/// The dispatch shape: `consume(t)` switches on the tag of a value of a two-constructor family and returns its payload, and `main` calls it once for each of `sites`, each call handed a construction of the family at that site's tag. `padding` dead nodes inflate `consume` past whatever a test needs it to outgrow.
pub fn tagged_consumer(padding: usize, sites: &[u32]) -> (Module, Vec<NodeId>, FunctionId) {
    let mut module = Module::new();
    let family = tagged_family(&mut module, "family");
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();

    let consume = module.reserve_function();
    let consume_return = module.reserve_continuation();
    let t = module.add_value(Some("t".into()));
    let tag = module.add_value(Some("tag".into()));
    let val = module.add_value(Some("val".into()));
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(tag),
        cases: BTreeMap::from([
            (
                0,
                Edge {
                    target: consume_return,
                    args: vec![Atom::Value(val)],
                },
            ),
            (
                1,
                Edge {
                    target: consume_return,
                    args: vec![Atom::Literal(Literal::Nat(Natural::from(999u32)))],
                },
            ),
        ]),
        default: Some(Edge {
            target: consume_return,
            args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        }),
    });
    let project_val = module.add_node(Node::LetIntrinsic {
        result: val,
        op: Intrinsic::RowGet(family, 1),
        args: vec![Atom::Value(t)],
        next: switch,
    });
    let mut consume_body = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(family, 0),
        args: vec![Atom::Value(t)],
        next: project_val,
    });
    for _ in 0..padding {
        let dead = module.add_value(None);
        consume_body = module.add_node(Node::LetIntrinsic {
            result: dead,
            op: Intrinsic::NatAdd,
            args: vec![
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
            ],
            next: consume_body,
        });
    }
    module.define_function(
        consume,
        Function {
            lineage: None,
            debug_name: Some("consume".into()),
            params: vec![t],
            return_cont: consume_return,
            body: consume_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    // Build the call chain forward so the search visits `sites[0]` first. Each site's return continuation is introduced by its own `LetCont`, and returning from site `i` runs site `i + 1`.
    let count = sites.len();
    let results: Vec<ValueId> = (0..count)
        .map(|i| module.add_value(Some(format!("r{i}"))))
        .collect();
    let ctors: Vec<NodeId> = (0..count).map(|_| module.reserve_node()).collect();
    let calls: Vec<NodeId> = (0..count).map(|_| module.reserve_node()).collect();
    let scopes: Vec<NodeId> = (0..count).map(|_| module.reserve_node()).collect();
    let conts: Vec<ContinuationId> = (0..count).map(|_| module.reserve_continuation()).collect();
    let tail = module.add_node(Node::ApplyCont(Edge {
        target: entry_return,
        args: vec![match results.last() {
            Some(&last) => Atom::Value(last),
            None => Atom::Literal(Literal::Nat(Natural::from(0u32))),
        }],
    }));
    for i in 0..count {
        let value = module.add_value(Some(format!("v{i}")));
        module.define_node(
            ctors[i],
            Node::LetValue {
                result: value,
                value: ValueExpr::Row(
                    family,
                    vec![
                        Atom::Literal(Literal::Nat(Natural::from(sites[i]))),
                        Atom::Literal(Literal::Nat(Natural::from(i as u32))),
                    ],
                ),
                next: calls[i],
            },
        );
        module.define_node(
            calls[i],
            Node::ApplyFun {
                callee: Callee::Known(consume),
                args: vec![Atom::Value(value)],
                return_to: conts[i],
            },
        );
        module.define_node(
            scopes[i],
            Node::LetCont {
                continuations: vec![conts[i]],
                body: ctors[i],
            },
        );
        let next = if i + 1 < count { scopes[i + 1] } else { tail };
        module.define_continuation(
            conts[i],
            Continuation {
                lineage: None,
                debug_name: Some(format!("k{i}")),
                params: vec![results[i]],
                body: next,
                terminates: false,
            },
        );
    }
    let first = scopes.first().copied().unwrap_or(tail);
    let body = module.add_node(Node::LetFun {
        functions: vec![consume],
        body: first,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: entry_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().expect("the module verifies");
    (module, calls, consume)
}

pub fn has_switch(module: &Module, function: FunctionId) -> bool {
    function_nodes(module, function)
        .iter()
        .any(|&id| matches!(module.node(id), Some(Node::Switch { .. })))
}

/// One entry function `main(x)` binding `result = op(args)` and returning it — the smallest module exercising a single intrinsic fold.
pub fn unary_intrinsic_module(op: Intrinsic, args: Vec<Atom>) -> (Module, NodeId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let result = module.add_value(Some("result".into()));
    let return_node = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(result)],
    }));
    let intrinsic = module.add_node(Node::LetIntrinsic {
        result,
        op,
        args,
        next: return_node,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x],
            return_cont,
            body: intrinsic,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    (module, intrinsic)
}

/// `main(x, y)` binding `first = op1`, `second = op2`, then `sum = first + second`, returned — the two-occurrence chain every CSE test starts from.
pub fn duplicate_pair_module(
    op1: Intrinsic,
    op2: Intrinsic,
    swap_second: bool,
) -> (Module, NodeId, NodeId, NodeId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let y = module.add_value(Some("y".into()));
    let first = module.add_value(Some("first".into()));
    let second = module.add_value(Some("second".into()));
    let sum = module.add_value(Some("sum".into()));
    let return_node = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(sum)],
    }));
    let add = module.add_node(Node::LetIntrinsic {
        result: sum,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(first), Atom::Value(second)],
        next: return_node,
    });
    let second_args = if swap_second {
        vec![Atom::Value(y), Atom::Value(x)]
    } else {
        vec![Atom::Value(x), Atom::Value(y)]
    };
    let second_node = module.add_node(Node::LetIntrinsic {
        result: second,
        op: op2,
        args: second_args,
        next: add,
    });
    let first_node = module.add_node(Node::LetIntrinsic {
        result: first,
        op: op1,
        args: vec![Atom::Value(x), Atom::Value(y)],
        next: second_node,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x, y],
            return_cont,
            body: first_node,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    (module, first_node, second_node, add)
}

/// The option-join shape: `main(x)` builds `some(x)` or `none()` in two predecessors, both jumping one join continuation whose body switches on the tag of the family's row — the allocation-then-rescrutinize shape jump-pattern specialization exists to collapse.
pub fn tagged_join() -> (Module, ContinuationId, NodeId, NodeId, ValueId) {
    let mut module = Module::new();
    let family = tagged_family(&mut module, "option");
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));

    // join(p): switch RowGet(0)[p] { 0 => return RowGet(1)[p], 1 => return 7 }.
    let p = module.add_value(Some("p".into()));
    let tag = module.add_value(Some("tag".into()));
    let payload = module.add_value(Some("payload".into()));
    let join = module.reserve_continuation();
    let some_arm = module.reserve_continuation();
    let none_arm = module.reserve_continuation();
    let some_return = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(payload)],
    }));
    let some_body = module.add_node(Node::LetIntrinsic {
        result: payload,
        op: Intrinsic::RowGet(family, 1),
        args: vec![Atom::Value(p)],
        next: some_return,
    });
    module.define_continuation(
        some_arm,
        Continuation {
            lineage: None,
            debug_name: Some("some arm".into()),
            params: vec![],
            body: some_body,
            terminates: false,
        },
    );
    let none_body = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(7u32)))],
    }));
    module.define_continuation(
        none_arm,
        Continuation {
            lineage: None,
            debug_name: Some("none arm".into()),
            params: vec![],
            body: none_body,
            terminates: false,
        },
    );
    let dispatch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(tag),
        cases: BTreeMap::from([
            (
                0,
                Edge {
                    target: some_arm,
                    args: vec![],
                },
            ),
            (
                1,
                Edge {
                    target: none_arm,
                    args: vec![],
                },
            ),
        ]),
        default: None,
    });
    let read_tag = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(family, 0),
        args: vec![Atom::Value(p)],
        next: dispatch,
    });
    let join_body = module.add_node(Node::LetCont {
        continuations: vec![some_arm, none_arm],
        body: read_tag,
    });
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: Some("join".into()),
            params: vec![p],
            body: join_body,
            terminates: false,
        },
    );

    // Predecessors: build some(x) / none() and jump the join.
    let some_value = module.add_value(Some("some value".into()));
    let none_value = module.add_value(Some("none value".into()));
    let to_some = module.reserve_continuation();
    let to_none = module.reserve_continuation();
    let some_jump = module.add_node(Node::ApplyCont(Edge {
        target: join,
        args: vec![Atom::Value(some_value)],
    }));
    let build_some = module.add_node(Node::LetValue {
        result: some_value,
        value: ValueExpr::Row(
            family,
            vec![
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
                Atom::Value(x),
            ],
        ),
        next: some_jump,
    });
    module.define_continuation(
        to_some,
        Continuation {
            lineage: None,
            debug_name: Some("to some".into()),
            params: vec![],
            body: build_some,
            terminates: false,
        },
    );
    let none_jump = module.add_node(Node::ApplyCont(Edge {
        target: join,
        args: vec![Atom::Value(none_value)],
    }));
    let build_none = module.add_node(Node::LetValue {
        result: none_value,
        // Padded to the family's width, as explication pads a constructor that holds less than its row.
        value: ValueExpr::Row(
            family,
            vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Filler,
            ],
        ),
        next: none_jump,
    });
    module.define_continuation(
        to_none,
        Continuation {
            lineage: None,
            debug_name: Some("to none".into()),
            params: vec![],
            body: build_none,
            terminates: false,
        },
    );

    let pick = module.add_node(Node::Switch {
        scrutinee: Atom::Value(x),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: to_some,
                args: vec![],
            },
        )]),
        default: Some(Edge {
            target: to_none,
            args: vec![],
        }),
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![join, to_some, to_none],
        body: pick,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![x],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    (module, join, some_jump, none_jump, x)
}

/// Nest two helpers in `owner`, both capturing its first parameter, and pad the inner helper with nodes of weight one until the owner's complete copied extent weighs `weight`.
pub fn nest_helpers(module: &mut Module, owner: FunctionId, weight: usize) -> FunctionId {
    let captured = module[owner].params[0];
    let inner = module.reserve_function();
    let inner_return = module.reserve_continuation();
    let body = module.add_node(Node::ApplyCont(Edge {
        target: inner_return,
        args: vec![Atom::Value(captured)],
    }));
    module.define_function(
        inner,
        Function {
            lineage: None,
            debug_name: Some("nested inner".into()),
            params: vec![],
            return_cont: inner_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let outer = module.reserve_function();
    let outer_return = module.reserve_continuation();
    let returned = module.add_node(Node::ApplyCont(Edge {
        target: outer_return,
        args: vec![Atom::Fun(inner)],
    }));
    let body = module.add_node(Node::LetFun {
        functions: vec![inner],
        body: returned,
    });
    module.define_function(
        outer,
        Function {
            lineage: None,
            debug_name: Some("nested outer".into()),
            params: vec![],
            return_cont: outer_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let body = module.add_node(Node::LetFun {
        functions: vec![outer],
        body: module[owner].body,
    });
    module[owner].body = body;
    let size = crate::CopyPlan::functions_with_limit(
        module,
        std::collections::BTreeSet::from([owner]),
        usize::MAX,
    )
    .expect("an unlimited copy extent fits")
    .weight();
    for _ in size..weight {
        let result = module.add_value(None);
        let body = module.add_node(Node::LetValue {
            result,
            value: ValueExpr::Literal(Literal::Nat(Natural::from(0u32))),
            next: module[inner].body,
        });
        module[inner].body = body;
    }
    module.verify().expect("the module verifies");
    inner
}

/// `main` calls `walk(3)`, reads nothing of its answer and returns `0`. `walk(n)`, marked terminating, returns `n` at `0` and otherwise answers `step(n, walk)`, `step(m, f)` being `f(m)`, marked where `marked`: with `step`'s body in `walk`, the call it makes is `walk`'s own. `through` a `mid`, marked, which stands between the two and hands `step` what it is handed. Answers the module and `walk`.
pub fn handing_itself(marked: bool, through: bool) -> (Module, FunctionId) {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let walk = module.reserve_function();
    let walk_return = module.reserve_continuation();
    let step = module.reserve_function();
    let step_return = module.reserve_continuation();
    let [n, m, f, answer] = std::array::from_fn(|_| module.add_value(None));
    let function = |name: &str, params, return_cont, body, terminates| Function {
        lineage: None,
        debug_name: Some(name.into()),
        params,
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates,
    };
    let continuation = |params, body| Continuation {
        lineage: None,
        debug_name: None,
        params,
        body,
        terminates: false,
    };

    let applied = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(f),
        args: vec![Atom::Value(m)],
        return_to: step_return,
    });
    module.define_function(
        step,
        function("step", vec![m, f], step_return, applied, marked),
    );
    let mut functions = vec![walk, step];
    let mut called = step;
    if through {
        let mid = module.reserve_function();
        let mid_return = module.reserve_continuation();
        let [p, g] = std::array::from_fn(|_| module.add_value(None));
        let handed = module.add_node(Node::ApplyFun {
            callee: Callee::Known(step),
            args: vec![Atom::Value(p), Atom::Value(g)],
            return_to: mid_return,
        });
        module.define_function(mid, function("mid", vec![p, g], mid_return, handed, true));
        functions.push(mid);
        called = mid;
    }

    let handing = module.add_node(Node::ApplyFun {
        callee: Callee::Known(called),
        args: vec![Atom::Value(n), Atom::Fun(walk)],
        return_to: walk_return,
    });
    let again = module.add_continuation(continuation(vec![], handing));
    let test = module.add_node(Node::Switch {
        scrutinee: Atom::Value(n),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: walk_return,
                args: vec![Atom::Value(n)],
            },
        )]),
        default: Some(Edge {
            target: again,
            args: vec![],
        }),
    });
    let walk_body = module.add_node(Node::LetCont {
        continuations: vec![again],
        body: test,
    });
    module.define_function(
        walk,
        function("walk", vec![n], walk_return, walk_body, true),
    );

    let deliver = module.add_node(Node::ApplyCont(Edge {
        target: main_return,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
    }));
    let resume = module.add_continuation(continuation(vec![answer], deliver));
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(walk),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(3u32)))],
        return_to: resume,
    });
    let held = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let body = module.add_node(Node::LetFun {
        functions,
        body: held,
    });
    module.define_function(main, function("main", vec![], main_return, body, false));
    module.set_entry(main);
    module.verify().expect("the module verifies");
    (module, walk)
}

/// Whether the loop [`handing_itself`]'s `walk` becomes is dropped, once what is left to reduce and to contify has been.
pub fn drops_the_walk_handing_itself(module: &mut Module, walk: FunctionId) -> bool {
    shrink(module);
    while contify_calls(module) {}
    module.verify().expect("the module verifies");
    assert!(
        module.function(walk).is_none(),
        "`walk` is a loop of `main`:\n{module}"
    );
    eliminate_dead_loops(module)
}

/// The constructions of `module` the compiler writes in place with no function of it copied, each by its name and that of what it is written into.
pub fn rebuilt(module: &Module) -> Vec<String> {
    module.verify().expect("a fixture is a valid module");
    let named = |value: ValueId| {
        let value = module
            .value(value)
            .expect("a rebuild names a value of the module");
        value
            .debug_name
            .clone()
            .expect("a fixture names its values")
    };
    let rows = in_place(module, planned(module), &BTreeMap::new()).rows;
    rows.into_iter()
        .map(|rebuild| match &module[rebuild.node] {
            Node::LetValue { result, .. } => {
                format!("{} into {}", named(*result), named(rebuild.of))
            }
            other => panic!("{other:?} is no construction"),
        })
        .collect()
}
