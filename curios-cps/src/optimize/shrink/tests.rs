use {
    super::*,
    crate::{test_support::*, *},
    curios_num::{Integer, Natural, test_support::*},
    std::collections::{BTreeMap, BTreeSet},
};

fn nat(value: u32) -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(value)))
}

fn jump(module: &mut Module, target: ContinuationId, args: Vec<Atom>) -> NodeId {
    module.add_node(Node::ApplyCont(Edge { target, args }))
}

fn continuation(module: &mut Module, params: Vec<ValueId>, body: NodeId) -> ContinuationId {
    module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params,
        body,
        terminates: false,
    })
}

fn holding(module: &mut Module, continuations: Vec<ContinuationId>, body: NodeId) -> NodeId {
    module.add_node(Node::LetCont {
        continuations,
        body,
    })
}

/// `main` with `params`, returning to `return_cont`, as the entry.
fn entry(
    module: &mut Module,
    main: FunctionId,
    params: Vec<ValueId>,
    return_cont: ContinuationId,
    body: NodeId,
) {
    module.define_function(
        main,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params,
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
}

fn switches(module: &Module) -> usize {
    module
        .live_nodes()
        .filter(|(_, node)| matches!(node, Node::Switch { .. }))
        .count()
}

/// A binding nothing reads goes where its operation is total and where the proof its typing demands rules its trap out, a division among them, which is the licence an unread call of a droppable function goes under; the window guard stays, its trap being the one thing it is kept for.
#[test]
fn a_dead_guarded_operation_goes_where_a_dead_window_guard_stays() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let return_node = jump(&mut module, return_cont, vec![nat(0)]);
    let dead_guard = module.add_value(Some("dead guard".into()));
    let guard_node = module.add_node(Node::LetIntrinsic {
        result: dead_guard,
        op: Intrinsic::WindowExtent,
        args: vec![nat(0), nat(1), nat(0)],
        next: return_node,
    });
    let dead_total = module.add_value(Some("dead total".into()));
    let total_node = module.add_node(Node::LetIntrinsic {
        result: dead_total,
        op: Intrinsic::NatEql,
        args: vec![nat(1), nat(2)],
        next: guard_node,
    });
    let dead_division = module.add_value(Some("dead division".into()));
    let division_node = module.add_node(Node::LetIntrinsic {
        result: dead_division,
        op: Intrinsic::NatDiv,
        args: vec![nat(1), nat(0)],
        next: total_node,
    });
    entry(&mut module, main, vec![], return_cont, division_node);

    assert!(shrink(&mut module));
    assert!(module.node(total_node).is_none());
    assert!(module.node(division_node).is_none());
    assert!(matches!(
        module.node(guard_node),
        Some(Node::LetIntrinsic {
            op: Intrinsic::WindowExtent,
            next,
            ..
        }) if *next == return_node
    ));
    module.verify().unwrap();
}

/// `main(a)`: `t1 = (a, 1); p = t1.0; t2 = (p, 2); q = t2.0; return q`. The return carries `a`, the origin of the chain, and both projections are gone.
#[test]
fn a_chain_of_projections_forwards_to_its_origin() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let t1 = module.add_value(Some("t1".into()));
    let p = module.add_value(Some("p".into()));
    let t2 = module.add_value(Some("t2".into()));
    let q = module.add_value(Some("q".into()));

    let deliver = jump(&mut module, main_return, vec![Atom::Value(q)]);
    let read_q = module.add_node(Node::LetIntrinsic {
        result: q,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(t2)],
        next: deliver,
    });
    let build_t2 = module.add_node(Node::LetValue {
        result: t2,
        value: ValueExpr::Tuple(vec![Atom::Value(p), nat(2)]),
        next: read_q,
    });
    let read_p = module.add_node(Node::LetIntrinsic {
        result: p,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(t1)],
        next: build_t2,
    });
    let build_t1 = module.add_node(Node::LetValue {
        result: t1,
        value: ValueExpr::Tuple(vec![Atom::Value(a), nat(1)]),
        next: read_p,
    });
    entry(&mut module, main, vec![a], main_return, build_t1);
    module.verify().unwrap();

    assert!(shrink(&mut module));
    module.verify().unwrap();
    assert!(
        matches!(
            module.node(deliver),
            Some(Node::ApplyCont(Edge { args, .. })) if args == &[Atom::Value(a)]
        ),
        "the return carries the origin of the chain:\n{module}"
    );
    assert!(
        module.node(read_p).is_none() && module.node(read_q).is_none(),
        "both projections are spliced out"
    );
    assert!(
        !shrink(&mut module),
        "and nothing is left for a second pass"
    );
}

#[test]
fn identity_folds_forward_the_surviving_operand() {
    let cases = [
        (Intrinsic::NatAdd, Literal::Nat(Natural::from(0u32)), true),
        (Intrinsic::NatAdd, Literal::Nat(Natural::from(0u32)), false),
        (Intrinsic::NatSub, Literal::Nat(Natural::from(0u32)), true),
        (Intrinsic::NatMul, Literal::Nat(Natural::from(1u32)), true),
        (Intrinsic::NatMul, Literal::Nat(Natural::from(1u32)), false),
        (Intrinsic::NatDiv, Literal::Nat(Natural::from(1u32)), true),
        (Intrinsic::NatOr, Literal::Nat(Natural::from(0u32)), true),
        (Intrinsic::NatXor, Literal::Nat(Natural::from(0u32)), false),
        (Intrinsic::NatShl, Literal::Nat(Natural::from(0u32)), true),
        (Intrinsic::IntAdd, Literal::Int(Integer::from(0)), false),
        (Intrinsic::IntSub, Literal::Int(Integer::from(0)), true),
        (Intrinsic::IntMul, Literal::Int(Integer::from(1)), true),
        (Intrinsic::IntShr, Literal::Nat(Natural::from(0u32)), true),
    ];
    for (op, literal, literal_on_right) in cases {
        let x = ValueId(0);
        let args = if literal_on_right {
            vec![Atom::Value(x), Atom::Literal(literal.clone())]
        } else {
            vec![Atom::Literal(literal.clone()), Atom::Value(x)]
        };
        let (mut module, intrinsic) = unary_intrinsic_module(op, args);

        assert!(shrink(&mut module), "{op:?} with {literal:?} must fold");
        assert!(module.node(intrinsic).is_none(), "{op:?} binding survives");
        let returns_x =
            module.nodes().iter().flatten().any(
                |node| matches!(node, Node::ApplyCont(edge) if edge.args == vec![Atom::Value(x)]),
            );
        assert!(returns_x, "{op:?} must forward the surviving operand");
        module.verify().unwrap();
    }
}

/// An absorbing law pins its result, which the binding hands its reader as the literal.
#[test]
fn identity_folds_hand_an_absorbing_result_to_its_reader() {
    let cases = [
        (
            Intrinsic::NatMul,
            Literal::Nat(Natural::from(0u32)),
            Literal::Nat(Natural::from(0u32)),
        ),
        (
            Intrinsic::NatAnd,
            Literal::Nat(Natural::from(0u32)),
            Literal::Nat(Natural::from(0u32)),
        ),
        (
            Intrinsic::NatRem,
            Literal::Nat(Natural::from(1u32)),
            Literal::Nat(Natural::from(0u32)),
        ),
        (
            Intrinsic::IntMul,
            Literal::Int(Integer::from(0)),
            Literal::Int(Integer::from(0)),
        ),
        (
            Intrinsic::IntRem,
            Literal::Int(Integer::from(1)),
            Literal::Nat(Natural::from(0u32)),
        ),
    ];
    for (op, literal, expected) in cases {
        let x = ValueId(0);
        let args = vec![Atom::Value(x), Atom::Literal(literal.clone())];
        let (mut module, intrinsic) = unary_intrinsic_module(op, args);

        assert!(shrink(&mut module), "{op:?} with {literal:?} must fold");
        assert!(module.node(intrinsic).is_none(), "{op:?} binding survives");
        let returns_expected = module.nodes().iter().flatten().any(
            |node| matches!(node, Node::ApplyCont(edge) if edge.args == vec![Atom::Literal(expected.clone())]),
        );
        assert!(returns_expected, "{op:?} must hand back {expected:?}");
        module.verify().unwrap();
    }
}

#[test]
fn identity_folds_leave_traps_and_flt_untouched() {
    let x = ValueId(0);
    let cases = [
        (Intrinsic::NatDiv, vec![Atom::Value(x), nat(0)]),
        (Intrinsic::NatAdd, vec![Atom::Value(x), nat(2)]),
        (
            Intrinsic::FltAdd,
            vec![Atom::Value(x), Atom::Literal(Literal::Flt(floating(0.0)))],
        ),
        (
            Intrinsic::FltMul,
            vec![Atom::Value(x), Atom::Literal(Literal::Flt(floating(1.0)))],
        ),
    ];
    for (op, args) in cases {
        let (mut module, intrinsic) = unary_intrinsic_module(op, args);

        assert!(!shrink(&mut module), "{op:?} must stay");
        assert!(
            matches!(module.node(intrinsic), Some(Node::LetIntrinsic { .. })),
            "{op:?} binding must survive"
        );
    }
}

#[test]
fn continuation_beta_rewrites_parameters_captured_by_nested_functions() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let captured = module.add_value(Some("captured".into()));

    let nested = module.reserve_function();
    let nested_return = module.reserve_continuation();
    let nested_body = jump(&mut module, nested_return, vec![Atom::Value(captured)]);
    module.define_function(
        nested,
        Function {
            lineage: None,
            debug_name: Some("nested".into()),
            params: vec![],
            return_cont: nested_return,
            body: nested_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let return_nested = jump(&mut module, return_cont, vec![Atom::Fun(nested)]);
    let scope_body = module.add_node(Node::LetFun {
        functions: vec![nested],
        body: return_nested,
    });
    let scope = continuation(&mut module, vec![captured], scope_body);
    let call = jump(&mut module, scope, vec![nat(7)]);
    let body = holding(&mut module, vec![scope], call);
    entry(&mut module, main, vec![], return_cont, body);

    assert!(shrink(&mut module));
    assert!(matches!(
        module.node(nested_body),
        Some(Node::ApplyCont(Edge { args, .. })) if args == &[nat(7)]
    ));
    module.verify().unwrap();
}

/// The payload of `option`, read into a value `next` continues with.
fn payload(
    module: &mut Module,
    row: RowId,
    option: ValueId,
    next: impl FnOnce(&mut Module, ValueId) -> NodeId,
) -> NodeId {
    let x = module.add_value(None);
    let rest = next(module, x);
    module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(row, 1),
        args: vec![Atom::Value(option)],
        next: rest,
    })
}

/// `main(a)`: `o0 = some(a)`, then `links` matches each on the one before, `some(x) => some(x + 1) | none() => none()`, each joined into the next, and a last one returning the payload or zero.
fn match_chain(links: usize) -> Module {
    let mut module = Module::new();
    let row = module.add_row(Row {
        debug_name: Some("option".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let options = (0..=links)
        .map(|_| module.add_value(None))
        .collect::<Vec<_>>();

    // The match on `option`: its tag decides the arms `some` and `none`.
    let matching =
        |module: &mut Module, option: ValueId, some: ContinuationId, none: ContinuationId| {
            let tag = module.add_value(None);
            let switch = module.add_node(Node::Switch {
                scrutinee: Atom::Value(tag),
                cases: BTreeMap::from([
                    (
                        0,
                        Edge {
                            target: some,
                            args: vec![],
                        },
                    ),
                    (
                        1,
                        Edge {
                            target: none,
                            args: vec![],
                        },
                    ),
                ]),
                default: None,
            });
            let read = module.add_node(Node::LetIntrinsic {
                result: tag,
                op: Intrinsic::RowGet(row, 0),
                args: vec![Atom::Value(option)],
                next: switch,
            });
            holding(module, vec![some, none], read)
        };
    let last = options[links];
    let some_body = payload(&mut module, row, last, |module, x| {
        jump(module, main_return, vec![Atom::Value(x)])
    });
    let some = continuation(&mut module, vec![], some_body);
    let none_body = jump(&mut module, main_return, vec![nat(0)]);
    let none = continuation(&mut module, vec![], none_body);
    let mut body = matching(&mut module, last, some, none);

    for link in (1..=links).rev() {
        let join = continuation(&mut module, vec![options[link]], body);
        let before = options[link - 1];
        let some_body = payload(&mut module, row, before, |module, x| {
            let y = module.add_value(None);
            let built = module.add_value(None);
            let deliver = jump(module, join, vec![Atom::Value(built)]);
            let build = module.add_node(Node::LetValue {
                result: built,
                value: ValueExpr::Row(row, vec![nat(0), Atom::Value(y)]),
                next: deliver,
            });
            module.add_node(Node::LetIntrinsic {
                result: y,
                op: Intrinsic::NatAdd,
                args: vec![Atom::Value(x), nat(1)],
                next: build,
            })
        });
        let some = continuation(&mut module, vec![], some_body);
        let empty = module.add_value(None);
        let deliver = jump(&mut module, join, vec![Atom::Value(empty)]);
        let none_body = module.add_node(Node::LetValue {
            result: empty,
            value: ValueExpr::Row(row, vec![nat(1), Atom::Filler]),
            next: deliver,
        });
        let none = continuation(&mut module, vec![], none_body);
        let matched = matching(&mut module, before, some, none);
        body = holding(&mut module, vec![join], matched);
    }
    let start = module.add_node(Node::LetValue {
        result: options[0],
        value: ValueExpr::Row(row, vec![nat(0), Atom::Value(a)]),
        next: body,
    });
    entry(&mut module, main, vec![a], main_return, start);
    module.verify().unwrap();
    module
}

/// Each match folds on the construction before it, which leaves its join one jump, and the join put in place hands the next match its construction: the whole chain reduces in one pass.
#[test]
fn a_chain_of_matches_on_known_constructions_reduces_in_one_pass() {
    let mut module = match_chain(64);

    assert!(shrink(&mut module));
    module.verify().unwrap();
    assert_eq!(switches(&module), 0, "every match folds:\n{module}");
    assert_eq!(
        module.live_continuations().count(),
        0,
        "every join is put in place"
    );
    assert!(
        !shrink(&mut module),
        "and nothing is left for a second pass"
    );
}

/// `main(a) = g0(a)(a)…(a)`, `levels` applications of `g0(x0) = (x1) => … => x0`, each lambda bound in the one before and applied through a continuation.
fn function_nest(levels: usize) -> (Module, ValueId) {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let lambdas = (0..levels)
        .map(|_| {
            (
                module.reserve_function(),
                module.reserve_continuation(),
                module.add_value(None),
            )
        })
        .collect::<Vec<_>>();

    let (innermost, innermost_return, innermost_param) = lambdas[levels - 1];
    let body = jump(
        &mut module,
        innermost_return,
        vec![Atom::Value(lambdas[0].2)],
    );
    module.define_function(
        innermost,
        Function {
            lineage: None,
            debug_name: None,
            params: vec![innermost_param],
            return_cont: innermost_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    for level in (0..levels - 1).rev() {
        let (lambda, lambda_return, param) = lambdas[level];
        let inner = lambdas[level + 1].0;
        let deliver = jump(&mut module, lambda_return, vec![Atom::Fun(inner)]);
        let body = module.add_node(Node::LetFun {
            functions: vec![inner],
            body: deliver,
        });
        module.define_function(
            lambda,
            Function {
                lineage: None,
                debug_name: None,
                params: vec![param],
                return_cont: lambda_return,
                body,
                droppable: Droppable::Never,
                terminates: false,
            },
        );
    }

    let results = (0..levels)
        .map(|_| module.add_value(None))
        .collect::<Vec<_>>();
    let mut resume = {
        let deliver = jump(
            &mut module,
            main_return,
            vec![Atom::Value(results[levels - 1])],
        );
        continuation(&mut module, vec![results[levels - 1]], deliver)
    };
    for level in (1..levels).rev() {
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Closure(results[level - 1]),
            args: vec![Atom::Value(a)],
            return_to: resume,
        });
        let body = holding(&mut module, vec![resume], call);
        resume = continuation(&mut module, vec![results[level - 1]], body);
    }
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(lambdas[0].0),
        args: vec![Atom::Value(a)],
        return_to: resume,
    });
    let held = holding(&mut module, vec![resume], call);
    let body = module.add_node(Node::LetFun {
        functions: vec![lambdas[0].0],
        body: held,
    });
    entry(&mut module, main, vec![a], main_return, body);
    module.verify().unwrap();
    (module, a)
}

/// Each lambda has one call once the one before is moved into its own: the call returns it to a continuation of one jump, which put in place makes the next closure call a call of it. The whole nest reduces in one pass, to the argument it returns.
#[test]
fn a_nest_of_lambdas_applied_in_turn_reduces_in_one_pass() {
    let (mut module, a) = function_nest(64);

    assert!(shrink(&mut module));
    module.verify().unwrap();
    assert_eq!(
        module.live_functions().count(),
        1,
        "every lambda is moved into its call:\n{module}"
    );
    assert_eq!(module.live_continuations().count(), 0);
    let main = module.entry().unwrap();
    assert!(matches!(
        module.node(module.function(main).unwrap().body),
        Some(Node::ApplyCont(Edge { args, .. })) if args == &[Atom::Value(a)]
    ));
    assert!(
        !shrink(&mut module),
        "and nothing is left for a second pass"
    );
}

/// `main(a)`: a switch on the literal one takes `exit`, returning `a`, and drops `enter`, the only jump into a counting loop from outside it. The loop is left with its back edge alone, which is no entrance: it is dropped, never put in place at a jump inside itself.
#[test]
fn a_loop_whose_entrance_is_dropped_is_dropped_with_it() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let counter = module.add_value(Some("i".into()));
    let below = module.add_value(None);
    let after = module.add_value(None);

    let lp = module.reserve_continuation();
    let back = jump(&mut module, lp, vec![Atom::Value(after)]);
    let step_body = module.add_node(Node::LetIntrinsic {
        result: after,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(counter), nat(1)],
        next: back,
    });
    let step = continuation(&mut module, vec![], step_body);
    let done_body = jump(&mut module, main_return, vec![Atom::Value(counter)]);
    let done = continuation(&mut module, vec![], done_body);
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(below),
        cases: BTreeMap::from([
            (
                1,
                Edge {
                    target: step,
                    args: vec![],
                },
            ),
            (
                0,
                Edge {
                    target: done,
                    args: vec![],
                },
            ),
        ]),
        default: None,
    });
    let arms = holding(&mut module, vec![step, done], switch);
    let test = module.add_node(Node::LetIntrinsic {
        result: below,
        op: Intrinsic::NatLt,
        args: vec![Atom::Value(counter), Atom::Value(a)],
        next: arms,
    });
    module.define_continuation(
        lp,
        Continuation {
            lineage: None,
            debug_name: Some("loop".into()),
            params: vec![counter],
            body: test,
            terminates: false,
        },
    );

    let enter_body = jump(&mut module, lp, vec![nat(0)]);
    let enter = continuation(&mut module, vec![], enter_body);
    let exit_body = jump(&mut module, main_return, vec![Atom::Value(a)]);
    let exit = continuation(&mut module, vec![], exit_body);
    let choose = module.add_node(Node::Switch {
        scrutinee: nat(1),
        cases: BTreeMap::from([
            (
                0,
                Edge {
                    target: enter,
                    args: vec![],
                },
            ),
            (
                1,
                Edge {
                    target: exit,
                    args: vec![],
                },
            ),
        ]),
        default: None,
    });
    let chosen = holding(&mut module, vec![enter, exit], choose);
    let body = holding(&mut module, vec![lp], chosen);
    entry(&mut module, main, vec![a], main_return, body);
    module.verify().unwrap();

    assert!(shrink(&mut module));
    module.verify().unwrap();
    assert!(
        module.continuation(lp).is_none(),
        "the loop is dropped:\n{module}"
    );
    assert!(matches!(
        module.node(module.function(main).unwrap().body),
        Some(Node::ApplyCont(Edge { args, .. })) if args == &[Atom::Value(a)]
    ));
}

/// `f(x) = f(x + 1)`, called by nothing else and named nowhere: one call, and it is in `f` itself. Moved into it, `f` would hold itself. Nothing reads the sum, which goes.
#[test]
fn a_function_whose_one_call_is_its_own_stays_where_it_is() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let f = module.reserve_function();
    let f_return = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let next = module.add_value(None);

    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(f),
        args: vec![Atom::Value(next)],
        return_to: f_return,
    });
    let step = module.add_node(Node::LetIntrinsic {
        result: next,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(x), nat(1)],
        next: call,
    });
    module.define_function(
        f,
        Function {
            lineage: None,
            debug_name: Some("f".into()),
            params: vec![x],
            return_cont: f_return,
            body: step,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let deliver = jump(&mut module, main_return, vec![Atom::Value(a)]);
    let body = module.add_node(Node::LetFun {
        functions: vec![f],
        body: deliver,
    });
    entry(&mut module, main, vec![a], main_return, body);
    module.verify().unwrap();

    shrink(&mut module);
    module.verify().unwrap();
    assert!(
        module
            .function(f)
            .is_some_and(|definition| definition.body == call)
    );
    assert!(matches!(
        module.node(call),
        Some(Node::ApplyFun { callee: Callee::Known(callee), .. }) if *callee == f
    ));
}

/// A claim follows the substitution of what it names: `go` captures `f` and is droppable given it, and once the continuation binding `f` is put in place with a function droppable at every call, `go` is too; handed one that is not, `go` is never.
#[test]
fn a_claim_follows_the_substitution_of_what_it_names() {
    for (stepper, after) in [
        (Droppable::ALWAYS, Droppable::ALWAYS),
        (Droppable::Never, Droppable::Never),
    ] {
        let mut module = Module::new();
        let main = module.reserve_function();
        let return_cont = module.reserve_continuation();

        let stepping = module.reserve_function();
        let stepping_return = module.reserve_continuation();
        let x = module.add_value(Some("x".into()));
        let stepping_body = jump(&mut module, stepping_return, vec![Atom::Value(x)]);
        module.define_function(
            stepping,
            Function {
                lineage: None,
                debug_name: Some("stepper".into()),
                params: vec![x],
                return_cont: stepping_return,
                body: stepping_body,
                droppable: stepper,
                terminates: false,
            },
        );

        let f = module.add_value(Some("f".into()));
        let go = module.reserve_function();
        let go_return = module.reserve_continuation();
        let go_body = module.add_node(Node::ApplyFun {
            callee: Callee::Closure(f),
            args: vec![nat(0)],
            return_to: go_return,
        });
        module.define_function(
            go,
            Function {
                lineage: None,
                debug_name: Some("go".into()),
                params: vec![],
                return_cont: go_return,
                body: go_body,
                droppable: Droppable::Given(BTreeSet::from([f])),
                terminates: false,
            },
        );
        let return_go = jump(&mut module, return_cont, vec![Atom::Fun(go)]);
        let scope_body = module.add_node(Node::LetFun {
            functions: vec![go],
            body: return_go,
        });
        let scope = continuation(&mut module, vec![f], scope_body);
        let call = jump(&mut module, scope, vec![Atom::Fun(stepping)]);
        let held = holding(&mut module, vec![scope], call);
        let body = module.add_node(Node::LetFun {
            functions: vec![stepping],
            body: held,
        });
        entry(&mut module, main, vec![], return_cont, body);
        module.verify().unwrap();

        assert!(shrink(&mut module));
        assert_eq!(
            module.function(go).map(|go| &go.droppable),
            Some(&after),
            "{module}"
        );
        module.verify().unwrap();
    }
}

/// `main(a, t)`: `built = row(a)`, then `switch t { 0 => return built.row/0, 1 => return built.other/0 }`. The second arm reads the value in a row it was not built in, which the program's types let no run do: it ends at the read, and what follows goes with it. The first reads the field.
#[test]
fn an_arm_that_reads_a_construction_in_another_row_ends_at_the_read() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let t = module.add_value(Some("t".into()));
    let built = module.add_value(Some("built".into()));
    let mut row = |name: &str| {
        module.add_row(Row {
            debug_name: Some(name.into()),
            slots: vec![Slot::Opaque],
        })
    };
    let (own, other) = (row("Own"), row("Other"));
    let mut arm = |row: RowId| {
        let field = module.add_value(Some("field".into()));
        let deliver = jump(&mut module, main_return, vec![Atom::Value(field)]);
        let read = module.add_node(Node::LetIntrinsic {
            result: field,
            op: Intrinsic::RowGet(row, 0),
            args: vec![Atom::Value(built)],
            next: deliver,
        });
        (continuation(&mut module, vec![], read), read, deliver)
    };
    let (read, _, delivered) = arm(own);
    let (misread, ended, dropped) = arm(other);
    let edge = |target| Edge {
        target,
        args: vec![],
    };
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(t),
        cases: BTreeMap::from([(0, edge(read)), (1, edge(misread))]),
        default: None,
    });
    let held = holding(&mut module, vec![read, misread], switch);
    let build = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Row(own, vec![Atom::Value(a)]),
        next: held,
    });
    entry(&mut module, main, vec![a, t], main_return, build);
    assert!(module.verify().is_err(), "the read is in another row");

    assert!(shrink(&mut module));
    module.verify().unwrap();
    assert!(
        matches!(module.node(ended), Some(Node::Unreachable)) && module.node(dropped).is_none(),
        "the arm ends at the read:\n{module}"
    );
    assert!(
        matches!(
            module.node(delivered),
            Some(Node::ApplyCont(Edge { args, .. })) if args == &[Atom::Value(a)]
        ),
        "the other arm returns the field:\n{module}"
    );
}

/// A float is eight bytes whatever it is, so how many it has is a number, and the bytes nothing else reads are not made. A parameter's are as many as it is handed.
#[test]
fn the_length_of_a_floats_bytes_is_eight() {
    for in_view in [true, false] {
        let mut module = Module::new();
        let main = module.reserve_function();
        let main_return = module.reserve_continuation();
        let [x, handed, bytes, length] =
            ["x", "handed", "bytes", "length"].map(|name| module.add_value(Some(name.into())));
        let deliver = jump(&mut module, main_return, vec![Atom::Value(length)]);
        let asked = module.add_node(Node::LetIntrinsic {
            result: length,
            op: Intrinsic::BytesLen,
            args: vec![Atom::Value(match in_view {
                true => bytes,
                false => handed,
            })],
            next: deliver,
        });
        let made = module.add_node(Node::LetIntrinsic {
            result: bytes,
            op: Intrinsic::FltToLeBytes,
            args: vec![Atom::Value(x)],
            next: asked,
        });
        entry(&mut module, main, vec![x, handed], main_return, made);

        assert!(shrink(&mut module));
        module.verify().unwrap();
        let body = module.node(module.function(main).expect("main is live").body);
        match in_view {
            true => assert!(
                matches!(body, Some(Node::ApplyCont(Edge { args, .. })) if args == &[nat(8)]),
                "{module}"
            ),
            false => assert!(
                matches!(
                    body,
                    Some(Node::LetIntrinsic {
                        op: Intrinsic::BytesLen,
                        ..
                    })
                ),
                "{module}"
            ),
        }
    }
}

/// What an arm reads, built over the module, the list in view, where the arm delivers and a float.
type Read = fn(&mut Module, ValueId, ContinuationId, Atom) -> Node;

/// `main(a, t)`: `built = [a]`, then `switch t { 0 => return len(built), 1 => read }`, shrunk, with the node `read` stood at and whether anything changed. Verified on both sides of the pass, the first arm keeping its length.
fn shrunk_beside(
    name: &str,
    read: impl FnOnce(&mut Module, ValueId, ContinuationId, Atom) -> Node,
) -> (Module, NodeId, bool) {
    let flt = || Atom::Literal(Literal::Flt(floating(2.5)));
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let a = module.add_value(Some("a".into()));
    let t = module.add_value(Some("t".into()));
    let built = module.add_value(Some("built".into()));

    let length = module.add_value(Some("length".into()));
    let deliver = jump(&mut module, main_return, vec![Atom::Value(length)]);
    let len = module.add_node(Node::LetIntrinsic {
        result: length,
        op: Intrinsic::ListLen,
        args: vec![Atom::Value(built)],
        next: deliver,
    });
    let misread = read(&mut module, built, main_return, flt());
    // A branch's own target is bound around it, as explication binds one.
    let targets = match &misread {
        Node::Switch { cases, .. } => cases.values().map(|edge| edge.target).collect(),
        _ => Vec::new(),
    };
    let ended = module.add_node(misread);
    let body = match targets.is_empty() {
        true => ended,
        false => holding(&mut module, targets, ended),
    };
    let (live, dead) = (
        continuation(&mut module, vec![], len),
        continuation(&mut module, vec![], body),
    );
    let edge = |target| Edge {
        target,
        args: vec![],
    };
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(t),
        cases: BTreeMap::from([(0, edge(live)), (1, edge(dead))]),
        default: None,
    });
    let held = holding(&mut module, vec![live, dead], switch);
    let build = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::List(vec![Atom::Value(a)]),
        next: held,
    });
    entry(&mut module, main, vec![a, t], main_return, build);

    let changed = shrink(&mut module);
    module.verify().unwrap();
    assert!(
        matches!(module.node(len), Some(Node::LetIntrinsic { .. })),
        "{name} leaves the other arm its length:\n{module}"
    );
    (module, ended, changed)
}

/// `main(a, t)`: `built = [a]`, then `switch t { 0 => return len(built), 1 => … }`, the second arm reading the list as a number: in a comparison of floats, as what a branch asks, in a row's slot of a float, and in a host call's argument. The program's types let no run do any of them, so the arm ends at the read, and what follows goes with it. The first takes the length.
#[test]
fn an_arm_that_reads_a_list_as_a_number_ends_at_the_read() {
    let reads: [(&str, Read); 4] = [
        ("an operation", |module, built, deliver, flt| {
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetIntrinsic {
                result,
                op: Intrinsic::FltLt,
                args: vec![Atom::Value(built), flt],
                next,
            }
        }),
        ("a branch", |module, built, deliver, _| {
            let next = jump(module, deliver, vec![nat(4)]);
            let taken = continuation(module, vec![], next);
            Node::Switch {
                scrutinee: Atom::Value(built),
                cases: BTreeMap::from([(
                    0,
                    Edge {
                        target: taken,
                        args: vec![],
                    },
                )]),
                default: None,
            }
        }),
        ("a row's slot", |module, built, deliver, _| {
            let row = module.add_row(Row {
                debug_name: None,
                slots: vec![Slot::Flt],
            });
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetValue {
                result,
                value: ValueExpr::Row(row, vec![Atom::Value(built)]),
                next,
            }
        }),
        ("a host call", |_, built, _, _| {
            halt(vec![Atom::Value(built)])
        }),
    ];
    for (name, read) in reads {
        let (module, ended, changed) = shrunk_beside(name, read);
        assert!(
            changed && matches!(module.node(ended), Some(Node::Unreachable)),
            "{name} ends the arm:\n{module}"
        );
    }
}

/// A row of constants is built at the start whatever arm it stands in, so an arm that stores a value in a slot of another kind ends at the row, a literal as well as a construction, and one that stores it in a slot of its own kind or in the uniform one stays.
#[test]
fn an_arm_that_stores_a_value_in_a_slot_of_another_kind_ends_at_the_row() {
    let inner = Slot::Row(RowId(0));
    let half = Atom::Literal(Literal::Flt(floating(0.5)));
    // The literal stored, or the list in view where there is none.
    for (name, slot, literal, ends) in [
        ("a number in a float's slot", Slot::Flt, Some(nat(4)), true),
        ("a float in a float's slot", Slot::Flt, Some(half), false),
        ("a number in a list's slot", Slot::List, Some(nat(4)), true),
        ("the list in a list's slot", Slot::List, None, false),
        ("a number in a row's slot", inner, Some(nat(0)), true),
        ("the list in a row's slot", inner, None, true),
        ("the list in a uniform slot", Slot::Opaque, None, false),
    ] {
        let (module, ended, changed) = shrunk_beside(name, |module, built, deliver, _| {
            let mut row = |slots| {
                module.add_row(Row {
                    debug_name: None,
                    slots,
                })
            };
            assert_eq!(row(vec![]), RowId(0));
            let row = row(vec![slot]);
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetValue {
                result,
                value: ValueExpr::Row(row, vec![literal.unwrap_or(Atom::Value(built))]),
                next,
            }
        });
        assert_eq!(changed, ends, "{name}:\n{module}");
        assert_eq!(
            matches!(module.node(ended), Some(Node::Unreachable)),
            ends,
            "{name}:\n{module}"
        );
    }
}

/// An arm that binds a construction whose binder's type states a number ends there: the statement holds of every value a run binds.
#[test]
fn an_arm_that_binds_a_list_stated_a_word_ends_at_it() {
    for (shape, ends) in [(BinderShape::Word, true), (BinderShape::List, false)] {
        let (module, ended, changed) = shrunk_beside("a binder", |module, _, deliver, _| {
            let result = module.add_value_def(ValueDef {
                debug_name: None,
                shape: Some(shape),
            });
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetValue {
                result,
                value: ValueExpr::List(vec![nat(1)]),
                next,
            }
        });
        assert!(
            changed == ends && matches!(module.node(ended), Some(Node::Unreachable)) == ends,
            "{shape:?}:\n{module}"
        );
    }
}

/// How the dead arm of [`handing`] hands its list on.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Through {
    Jump,
    Edge,
    Call,
}

/// `main(a, t)`: `built = [a]`, then `switch t { 0 => take(a), 1 => take(built) }`, where `take(x)` returns `x`, whose type states `shape`: a function where `through` is a call, and otherwise a continuation, which the switch's second edge enters itself where it is an edge. With the module, `a` and `built`.
fn handing(shape: Option<BinderShape>, through: Through) -> (Module, ValueId, ValueId) {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [a, t, built] = ["a", "t", "built"].map(|name| module.add_value(Some(name.into())));
    let x = module.add_value_def(ValueDef {
        debug_name: Some("x".into()),
        shape,
    });

    let take = module.reserve_function();
    let take_return = module.reserve_continuation();
    let returned = match through {
        Through::Call => take_return,
        Through::Jump | Through::Edge => main_return,
    };
    let returning = jump(&mut module, returned, vec![Atom::Value(x)]);
    let mut joins = Vec::new();
    match through {
        Through::Call => module.define_function(
            take,
            Function {
                lineage: None,
                debug_name: Some("take".into()),
                params: vec![x],
                return_cont: take_return,
                body: returning,
                droppable: Droppable::Never,
                terminates: false,
            },
        ),
        Through::Jump | Through::Edge => {
            joins.push(continuation(&mut module, vec![x], returning));
        }
    }
    let hand = |value: ValueId| {
        let args = vec![Atom::Value(value)];
        match joins.first() {
            Some(&target) => Node::ApplyCont(Edge { target, args }),
            None => Node::ApplyFun {
                callee: Callee::Known(take),
                args,
                return_to: main_return,
            },
        }
    };
    let (live, dead) = (hand(a), hand(built));
    let arm = |module: &mut Module, node: Node| {
        let body = module.add_node(node);
        Edge {
            target: continuation(module, vec![], body),
            args: vec![],
        }
    };
    let live = arm(&mut module, live);
    let mut held = vec![live.target];
    let dead = match dead {
        Node::ApplyCont(edge) if through == Through::Edge => edge,
        dead => {
            let edge = arm(&mut module, dead);
            held.push(edge.target);
            edge
        }
    };
    held.extend(joins);

    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(t),
        cases: BTreeMap::from([(0, live), (1, dead)]),
        default: None,
    });
    let mut body = holding(&mut module, held, switch);
    if through == Through::Call {
        body = module.add_node(Node::LetFun {
            functions: vec![take],
            body,
        });
    }
    let build = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::List(vec![Atom::Value(a)]),
        next: body,
    });
    entry(&mut module, main, vec![a, t], main_return, build);
    (module, a, built)
}

/// A list handed to a parameter whose type states a word is held where it cannot stand, so the arm that hands it ends there, whether it jumps or calls, and where the switch's own edge hands it that edge ends alone. The list goes with it and the other arm stands. A parameter that states nothing, or a list, takes it.
#[test]
fn an_arm_that_hands_a_list_to_a_parameter_stated_a_word_ends() {
    for through in [Through::Jump, Through::Edge, Through::Call] {
        for (shape, ends) in [
            (Some(BinderShape::Word), true),
            (Some(BinderShape::List), false),
            (None, false),
        ] {
            let (mut module, a, built) = handing(shape, through);
            assert_eq!(module.verify().is_err(), ends, "{through:?}, {shape:?}");

            assert_eq!(shrink(&mut module), ends, "{through:?}, {shape:?}");
            module.verify().unwrap();
            let unreachable = module
                .live_nodes()
                .filter(|(_, node)| matches!(node, Node::Unreachable))
                .count();
            assert_eq!(unreachable, usize::from(ends), "{through:?}:\n{module}");
            assert_eq!(
                module.value(built).is_none(),
                ends,
                "{through:?}:\n{module}"
            );
            assert!(
                module.live_nodes().any(|(_, node)| matches!(
                    node,
                    Node::ApplyCont(_) | Node::ApplyFun { .. }
                ) && atoms(node) == [&Atom::Value(a)]),
                "{through:?} leaves the other arm:\n{module}"
            );
            assert_eq!(switches(&module), 1, "{through:?}:\n{module}");
        }
    }
}

/// A switch on a number no edge answers is one no run arrives at, as a number matched as a `Bool` in such an arm is, so it ends the block and what its edges hand on goes with them. One a case names takes that case, and ends there where the edge hands what the parameter cannot hold.
#[test]
fn a_switch_on_a_number_no_edge_answers_ends() {
    for tag in [7, 1] {
        let (mut module, _, built) = handing(Some(BinderShape::Word), Through::Edge);
        let switch = module
            .live_nodes()
            .find(|(_, node)| matches!(node, Node::Switch { .. }))
            .unwrap()
            .0;
        let Node::Switch { scrutinee, .. } = &mut module[switch] else {
            unreachable!()
        };
        *scrutinee = nat(tag);

        assert!(shrink(&mut module), "{tag}:\n{module}");
        module.verify().unwrap();
        assert_eq!(switches(&module), 0, "{tag}:\n{module}");
        assert!(module.value(built).is_none(), "{tag}:\n{module}");
    }
}

/// A filler is no value, so an arm that reads one ends at the read as well, whatever reads it; a row and a tuple that hold one in a slot, and a jump that hands one on, read none and stay.
#[test]
fn an_arm_that_reads_a_filler_ends_at_the_read() {
    let reads: [(&str, Read); 6] = [
        ("an operation", |module, _, deliver, _| {
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetIntrinsic {
                result,
                op: Intrinsic::ListLen,
                args: vec![Atom::Filler],
                next,
            }
        }),
        ("a branch", |module, _, deliver, _| {
            let next = jump(module, deliver, vec![nat(4)]);
            let taken = continuation(module, vec![], next);
            Node::Switch {
                scrutinee: Atom::Filler,
                cases: BTreeMap::from([(
                    0,
                    Edge {
                        target: taken,
                        args: vec![],
                    },
                )]),
                default: None,
            }
        }),
        ("a list", |module, _, deliver, _| {
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetValue {
                result,
                value: ValueExpr::List(vec![Atom::Filler]),
                next,
            }
        }),
        ("a host call", |_, _, _, _| halt(vec![Atom::Filler])),
        ("a cell", |_, _, deliver, _| Node::Cell {
            op: CellOp::Poll,
            args: vec![Atom::Filler],
            return_to: deliver,
        }),
        ("a box", |_, _, deliver, _| Node::Box {
            op: BoxOp::Get,
            args: vec![Atom::Filler],
            return_to: deliver,
        }),
    ];
    for (name, read) in reads {
        let (module, ended, changed) = shrunk_beside(name, read);
        assert!(
            changed && matches!(module.node(ended), Some(Node::Unreachable)),
            "{name} ends the arm:\n{module}"
        );
    }

    let holds: [(&str, Read); 3] = [
        ("a row's slot", |module, _, deliver, _| {
            let row = module.add_row(Row {
                debug_name: None,
                slots: vec![Slot::Opaque],
            });
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetValue {
                result,
                value: ValueExpr::Row(row, vec![Atom::Filler]),
                next,
            }
        }),
        ("a tuple's slot", |module, _, deliver, _| {
            let result = module.add_value(None);
            let next = jump(module, deliver, vec![Atom::Value(result)]);
            Node::LetValue {
                result,
                value: ValueExpr::Tuple(vec![Atom::Filler]),
                next,
            }
        }),
        ("a jump", |_, _, deliver, _| {
            Node::ApplyCont(Edge {
                target: deliver,
                args: vec![Atom::Filler],
            })
        }),
    ];
    for (name, read) in holds {
        let (module, _, changed) = shrunk_beside(name, read);
        assert!(!changed, "{name} reads no filler:\n{module}");
    }
}

/// Work nothing reads goes before a read of a filler ends a block, whichever pass put the filler under it: `main()` sums a filler and one and hands the sum to `f`, which only hands it to itself. The sum goes and the call, which runs, stands.
#[test]
fn unread_work_over_a_filler_ends_no_block() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let f = module.reserve_function();
    let f_return = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let again = module.add_node(Node::ApplyFun {
        callee: Callee::Known(f),
        args: vec![Atom::Value(x)],
        return_to: f_return,
    });
    module.define_function(
        f,
        Function {
            lineage: None,
            debug_name: Some("f".into()),
            params: vec![x],
            return_cont: f_return,
            body: again,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let sum = module.add_value(Some("sum".into()));
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(f),
        args: vec![Atom::Value(sum)],
        return_to: main_return,
    });
    let work = module.add_node(Node::LetIntrinsic {
        result: sum,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Filler, nat(1)],
        next: call,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![f],
        body: work,
    });
    entry(&mut module, main, vec![], main_return, body);

    assert!(shrink(&mut module));
    module.verify().unwrap();
    assert!(module.node(work).is_none());
    assert!(
        matches!(module.node(call), Some(Node::ApplyFun { args, .. }) if args == &[Atom::Filler]),
        "the call stands:\n{module}"
    );
}

/// `main` calls `walk(3)`, reads nothing of its answer and returns `0`. `walk(n)`, marked terminating, returns `n` at `0` and otherwise answers `hand(n, step)`, `hand(m, f)` being `f(m)`. `step(p)` is `walk(p)` where `calls_back`, and `p` otherwise. The three are one group, and `walk` names `step` while it calls neither it nor any closure.
fn handed_a_step(calls_back: bool) -> (Module, FunctionId) {
    let mut module = Module::new();
    let [main, walk, hand, step] = std::array::from_fn(|_| module.reserve_function());
    let [main_return, walk_return, hand_return, step_return] =
        std::array::from_fn(|_| module.reserve_continuation());
    let [n, m, f, p, answer] = std::array::from_fn(|_| module.add_value(None));
    let function = |params: Vec<ValueId>, return_cont, body, terminates| Function {
        lineage: None,
        debug_name: None,
        params,
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates,
    };

    let handing = module.add_node(Node::ApplyFun {
        callee: Callee::Known(hand),
        args: vec![Atom::Value(n), Atom::Fun(step)],
        return_to: walk_return,
    });
    let again = continuation(&mut module, vec![], handing);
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
    let walk_body = holding(&mut module, vec![again], test);
    module.define_function(walk, function(vec![n], walk_return, walk_body, true));
    let hand_body = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(f),
        args: vec![Atom::Value(m)],
        return_to: hand_return,
    });
    module.define_function(hand, function(vec![m, f], hand_return, hand_body, true));
    let step_body = match calls_back {
        true => module.add_node(Node::ApplyFun {
            callee: Callee::Known(walk),
            args: vec![Atom::Value(p)],
            return_to: step_return,
        }),
        false => jump(&mut module, step_return, vec![Atom::Value(p)]),
    };
    module.define_function(step, function(vec![p], step_return, step_body, false));

    let deliver = jump(&mut module, main_return, vec![nat(0)]);
    let resume = continuation(&mut module, vec![answer], deliver);
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(walk),
        args: vec![nat(3)],
        return_to: resume,
    });
    let held = holding(&mut module, vec![resume], call);
    let body = module.add_node(Node::LetFun {
        functions: vec![walk, hand, step],
        body: held,
    });
    entry(&mut module, main, vec![], main_return, body);
    module.verify().unwrap();
    (module, step)
}

/// `hand` moved into `walk` makes `walk` call `step`, which calls `walk` back. Moved in after it, `step` would make `walk` a loop of its own, which no run leaves. Left where it is, `step` closes the cycle by a call, and no pass after makes a loop of it that goes.
#[test]
fn a_function_a_reduction_came_to_call_is_not_moved_around_a_cycle() {
    let (mut module, step) = handed_a_step(true);
    shrink(&mut module);
    module.verify().unwrap();
    assert!(
        module.function(step).is_some(),
        "`step` is moved into `walk`:\n{module}"
    );

    while contify_calls(&mut module) {}
    module.verify().unwrap();
    assert!(
        !eliminate_dead_loops(&mut module),
        "a loop no run leaves goes:\n{module}"
    );
}

/// The control: a `step` that calls nothing back is on no cycle, and is moved in the pass that came to call it.
#[test]
fn a_function_a_reduction_came_to_call_is_moved_where_no_cycle_holds_it() {
    let (mut module, _) = handed_a_step(false);
    shrink(&mut module);
    module.verify().unwrap();

    assert_eq!(
        module.live_functions().count(),
        1,
        "each is moved into its call:\n{module}"
    );
}

/// `spin(m)` is `fix(m, spin)`, `fix(m, f)` being `f(m)`, and the one call of `spin` from outside stands in an arm a switch on a literal does not take. `fix` moved into `spin` leaves `spin` one call, its own, which no closure call of `spin`'s own body told the analysis of: moved into it, `spin` would hold itself.
#[test]
fn a_function_a_reduction_made_call_itself_stays_where_it_is() {
    let mut module = Module::new();
    let [main, spin, fix] = std::array::from_fn(|_| module.reserve_function());
    let [main_return, spin_return, fix_return] =
        std::array::from_fn(|_| module.reserve_continuation());
    let [a, m, x, f] = std::array::from_fn(|_| module.add_value(None));
    let function = |params: Vec<ValueId>, return_cont, body| Function {
        lineage: None,
        debug_name: None,
        params,
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates: false,
    };
    let fix_body = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(f),
        args: vec![Atom::Value(x)],
        return_to: fix_return,
    });
    module.define_function(fix, function(vec![x, f], fix_return, fix_body));
    let spin_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(fix),
        args: vec![Atom::Value(m), Atom::Fun(spin)],
        return_to: spin_return,
    });
    module.define_function(spin, function(vec![m], spin_return, spin_body));

    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(spin),
        args: vec![Atom::Value(a)],
        return_to: main_return,
    });
    let enter = continuation(&mut module, vec![], call);
    let deliver = jump(&mut module, main_return, vec![Atom::Value(a)]);
    let exit = continuation(&mut module, vec![], deliver);
    let edge = |target| Edge {
        target,
        args: vec![],
    };
    let choose = module.add_node(Node::Switch {
        scrutinee: nat(1),
        cases: BTreeMap::from([(0, edge(enter)), (1, edge(exit))]),
        default: None,
    });
    let chosen = holding(&mut module, vec![enter, exit], choose);
    let body = module.add_node(Node::LetFun {
        functions: vec![fix, spin],
        body: chosen,
    });
    entry(&mut module, main, vec![a], main_return, body);
    module.verify().unwrap();

    shrink(&mut module);
    module.verify().unwrap();
    assert!(
        module.function(fix).is_none(),
        "`fix` is moved into its one call:\n{module}"
    );
    let own = module.function(spin).map(|definition| definition.body);
    assert!(
        matches!(
            own.and_then(|body| module.node(body)),
            Some(Node::ApplyFun { callee: Callee::Known(callee), .. }) if *callee == spin
        ),
        "`spin` holds its own call:\n{module}"
    );
}

/// A function without a termination moved into its one call takes the caller's, through one moved between them as well: the loop the caller becomes stays, its answer unread. The control is the same with every body marked, where the loop goes.
#[test]
fn a_function_moved_in_without_a_termination_takes_its_callers() {
    for (marked, through) in [(false, false), (false, true), (true, false), (true, true)] {
        let (mut module, walk) = handing_itself(marked, through);
        assert!(shrink(&mut module));
        module.verify().unwrap();
        assert_eq!(
            module.function(walk).unwrap().terminates,
            marked,
            "{module}"
        );
        assert_eq!(drops_the_walk_handing_itself(&mut module, walk), marked);
    }
}
