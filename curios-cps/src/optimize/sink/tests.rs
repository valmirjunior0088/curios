use {super::*, crate::*, curios_num::Natural};

/// [`sink_computations`], with placement's index held to the module as the pass leaves it.
fn sunk(module: &mut Module) -> bool {
    let pass = Sink::placed(module);
    check_index(&pass);

    pass.changed
}

/// Hold placement's index, its owners and its chains, to the module as `pass` leaves it: each live block's chain walked once from its head, each live function's own nodes once.
fn check_index(pass: &Sink<'_>) {
    let blocks = pass
        .module
        .live_continuations()
        .map(|(id, definition)| (Holder::Continuation(id), definition.body))
        .chain(
            pass.module
                .live_functions()
                .map(|(id, definition)| (Holder::Function(id), definition.body)),
        )
        .collect::<Vec<_>>();
    for (holder, body) in blocks {
        let chain = pass.chain.get(&body).copied();
        assert_eq!(
            chain.and_then(|chain| pass.contains.get(&chain).copied()),
            Some(holder),
            "placement's index holds {holder:?}'s body"
        );
        let mut at = Some(body);
        while let Some(node) = at {
            assert_eq!(
                pass.chain.get(&node).copied(),
                chain,
                "placement's index holds {node} in its chain"
            );
            at = pass.successor(node);
        }
    }
    for (function, _) in pass.module.live_functions() {
        for node in function_nodes(pass.module, function) {
            assert_eq!(
                pass.owner.get(&node),
                Some(&function),
                "placement's index holds {node}'s owner"
            );
        }
    }
}

fn nat(value: u32) -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(value)))
}

fn value(module: &mut Module, name: &str) -> ValueId {
    module.add_value(Some(name.into()))
}

fn jump(module: &mut Module, target: ContinuationId, args: Vec<Atom>) -> NodeId {
    module.add_node(Node::ApplyCont(Edge { target, args }))
}

fn continuation(
    module: &mut Module,
    name: &str,
    params: Vec<ValueId>,
    body: NodeId,
) -> ContinuationId {
    module.add_continuation(Continuation {
        lineage: None,
        debug_name: Some(name.into()),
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

fn switch(module: &mut Module, scrutinee: Atom, edges: Vec<(u32, Edge)>) -> NodeId {
    module.add_node(Node::Switch {
        scrutinee,
        cases: edges.into_iter().collect(),
        default: None,
    })
}

fn edge(target: ContinuationId, args: Vec<Atom>) -> Edge {
    Edge { target, args }
}

/// `name(param) = return param`, droppable as `droppable` says.
fn identity(module: &mut Module, name: &str, droppable: Droppable) -> FunctionId {
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let param = value(module, "m");
    let body = jump(module, return_cont, vec![Atom::Value(param)]);
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![param],
            return_cont,
            body,
            droppable,
            terminates: false,
        },
    );
    function
}

/// The entry `main(params)` returning to `return_cont`, its body `body`, which binds `functions` first.
fn main(
    module: &mut Module,
    params: Vec<ValueId>,
    return_cont: ContinuationId,
    functions: Vec<FunctionId>,
    body: NodeId,
) -> FunctionId {
    let body = match functions.is_empty() {
        true => body,
        false => module.add_node(Node::LetFun { functions, body }),
    };
    let main = module.add_function(Function {
        lineage: None,
        debug_name: Some("main".into()),
        params,
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates: false,
    });
    module.set_entry(main);
    main
}

/// The continuation whose body chain reaches `node`, past the bindings standing before it.
fn holder_of(module: &Module, node: NodeId) -> Option<ContinuationId> {
    module
        .live_continuations()
        .find(|(_, definition)| {
            let mut at = definition.body;
            loop {
                if at == node {
                    return true;
                }
                match module.node(at) {
                    Some(
                        Node::LetValue { next, .. }
                        | Node::LetIntrinsic { next, .. }
                        | Node::LetFun { body: next, .. }
                        | Node::LetCont { body: next, .. },
                    ) => at = *next,
                    _ => return false,
                }
            }
        })
        .map(|(id, _)| id)
}

/// The continuation whose body binds `continuation`, or none where a function's does.
fn bound_in(module: &Module, continuation: ContinuationId) -> Option<ContinuationId> {
    let (binder, _) = module
        .live_nodes()
        .find(|(_, node)| {
            matches!(node, Node::LetCont { continuations, .. } if continuations.contains(&continuation))
        })
        .expect("a continuation is bound");
    holder_of(module, binder)
}

/// `main(a)`: `t = (a, a)`, then `a` chooses between returning `0` and returning `t`. The tuple moves into the arm that returns it.
#[test]
fn a_construction_one_arm_reads_moves_into_that_arm() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let t = value(&mut module, "t");
    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let returns_zero = continuation(&mut module, "arm", vec![], zero);
    let tuple = jump(&mut module, return_cont, vec![Atom::Value(t)]);
    let returns_tuple = continuation(&mut module, "arm", vec![], tuple);
    let choice = switch(
        &mut module,
        Atom::Value(a),
        vec![
            (0, edge(returns_zero, vec![])),
            (1, edge(returns_tuple, vec![])),
        ],
    );
    let arms = holding(&mut module, vec![returns_zero, returns_tuple], choice);
    let build = module.add_node(Node::LetValue {
        result: t,
        value: ValueExpr::Tuple(vec![Atom::Value(a), Atom::Value(a)]),
        next: arms,
    });
    main(&mut module, vec![a], return_cont, vec![], build);

    assert!(sunk(&mut module));
    assert_eq!(module.continuation(returns_tuple).unwrap().body, build);
    assert!(matches!(module.node(build), Some(Node::LetValue { next, .. }) if *next == tuple));
    module.verify().unwrap();
}

/// `main(a)`: `t = (a, a)`, then a loop over `i` from `a` whose step builds `(t, t)` on every turn. The tuple stays where it was built once.
#[test]
fn work_stays_out_of_a_loop_it_ran_before() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let t = value(&mut module, "t");
    let i = value(&mut module, "i");
    let w = value(&mut module, "w");
    let lap = module.reserve_continuation();
    let stop_body = jump(&mut module, return_cont, vec![nat(0)]);
    let stop = continuation(&mut module, "stop", vec![], stop_body);
    let again_jump = jump(&mut module, lap, vec![Atom::Value(w)]);
    let rebuild = module.add_node(Node::LetValue {
        result: w,
        value: ValueExpr::Tuple(vec![Atom::Value(t), Atom::Value(t)]),
        next: again_jump,
    });
    let again = continuation(&mut module, "again", vec![], rebuild);
    let choice = switch(
        &mut module,
        Atom::Value(i),
        vec![(0, edge(stop, vec![])), (1, edge(again, vec![]))],
    );
    let lap_body = holding(&mut module, vec![stop, again], choice);
    module.define_continuation(
        lap,
        Continuation {
            lineage: None,
            debug_name: Some("loop".into()),
            params: vec![i],
            body: lap_body,
            terminates: false,
        },
    );
    let enter = jump(&mut module, lap, vec![Atom::Value(a)]);
    let held = holding(&mut module, vec![lap], enter);
    let build = module.add_node(Node::LetValue {
        result: t,
        value: ValueExpr::Tuple(vec![Atom::Value(a), Atom::Value(a)]),
        next: held,
    });
    let entry = main(&mut module, vec![a], return_cont, vec![], build);

    sunk(&mut module);
    assert_eq!(module.function(entry).unwrap().body, build);
    module.verify().unwrap();
}

/// `main(a)`: `t = (a, a)` and `f() = return t`, then `a` chooses between returning `0` and calling `f`. The function moves into the arm that calls it, and the tuple it captures follows it there.
#[test]
fn a_closure_and_what_it_captures_move_into_the_arm_that_calls_it() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let t = value(&mut module, "t");
    let f = module.reserve_function();
    let f_return = module.reserve_continuation();
    let f_body = jump(&mut module, f_return, vec![Atom::Value(t)]);
    module.define_function(
        f,
        Function {
            lineage: None,
            debug_name: Some("f".into()),
            params: vec![],
            return_cont: f_return,
            body: f_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let returns_zero = continuation(&mut module, "arm", vec![], zero);
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(f),
        args: vec![],
        return_to: return_cont,
    });
    let calls_f = continuation(&mut module, "arm", vec![], call);
    let choice = switch(
        &mut module,
        Atom::Value(a),
        vec![(0, edge(returns_zero, vec![])), (1, edge(calls_f, vec![]))],
    );
    let arms = holding(&mut module, vec![returns_zero, calls_f], choice);
    let defines = module.add_node(Node::LetFun {
        functions: vec![f],
        body: arms,
    });
    let build = module.add_node(Node::LetValue {
        result: t,
        value: ValueExpr::Tuple(vec![Atom::Value(a), Atom::Value(a)]),
        next: defines,
    });
    main(&mut module, vec![a], return_cont, vec![], build);

    assert!(sunk(&mut module));
    assert_eq!(module.continuation(calls_f).unwrap().body, build);
    assert!(matches!(module.node(build), Some(Node::LetValue { next, .. }) if *next == defines));
    module.verify().unwrap();
}

/// `main(a)`: `q = a / 2` and `s = a + 2`, then `r = h(a)` for an `h` that is no droppable function, whose resume returns `0` where `r` is `0` and `(q, s)` otherwise. The sum, which does not trap, moves past the call into that arm; the quotient, which may trap, stays before it.
#[test]
fn work_that_may_trap_does_not_move_past_a_call_where_total_work_does() {
    let mut module = Module::new();
    let h = identity(&mut module, "h", Droppable::Never);
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let q = value(&mut module, "q");
    let s = value(&mut module, "s");
    let r = value(&mut module, "r");
    let both = value(&mut module, "both");
    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let returns_zero = continuation(&mut module, "arm", vec![], zero);
    let returned = jump(&mut module, return_cont, vec![Atom::Value(both)]);
    let gather = module.add_node(Node::LetValue {
        result: both,
        value: ValueExpr::Tuple(vec![Atom::Value(q), Atom::Value(s)]),
        next: returned,
    });
    let returns_both = continuation(&mut module, "arm", vec![], gather);
    let choice = switch(
        &mut module,
        Atom::Value(r),
        vec![
            (0, edge(returns_zero, vec![])),
            (1, edge(returns_both, vec![])),
        ],
    );
    let arms = holding(&mut module, vec![returns_zero, returns_both], choice);
    let resume = continuation(&mut module, "resume", vec![r], arms);
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(h),
        args: vec![Atom::Value(a)],
        return_to: resume,
    });
    let held = holding(&mut module, vec![resume], call);
    let sum = module.add_node(Node::LetIntrinsic {
        result: s,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(a), nat(2)],
        next: held,
    });
    let quotient = module.add_node(Node::LetIntrinsic {
        result: q,
        op: Intrinsic::NatDiv,
        args: vec![Atom::Value(a), nat(2)],
        next: sum,
    });
    let entry = main(&mut module, vec![a], return_cont, vec![h], quotient);

    assert!(sunk(&mut module));
    assert_eq!(module.continuation(returns_both).unwrap().body, sum);
    let Some(Node::LetFun { body, .. }) = module.node(module.function(entry).unwrap().body) else {
        panic!("main binds h first");
    };
    assert_eq!(*body, quotient);
    assert!(
        matches!(module.node(quotient), Some(Node::LetIntrinsic { next, .. }) if *next == held)
    );
    module.verify().unwrap();
}

/// `main(a)`: `s = a + 2`, then `r = h(a)` for an `h` that is no droppable function, whose resume returns `(s, r)`. Every run that computes the sum reads it after the call, so it stays where it is.
#[test]
fn work_every_run_reads_stays_where_it_is() {
    let mut module = Module::new();
    let h = identity(&mut module, "h", Droppable::Never);
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let s = value(&mut module, "s");
    let r = value(&mut module, "r");
    let both = value(&mut module, "both");
    let returned = jump(&mut module, return_cont, vec![Atom::Value(both)]);
    let gather = module.add_node(Node::LetValue {
        result: both,
        value: ValueExpr::Tuple(vec![Atom::Value(s), Atom::Value(r)]),
        next: returned,
    });
    let resume = continuation(&mut module, "resume", vec![r], gather);
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(h),
        args: vec![Atom::Value(a)],
        return_to: resume,
    });
    let held = holding(&mut module, vec![resume], call);
    let sum = module.add_node(Node::LetIntrinsic {
        result: s,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(a), nat(2)],
        next: held,
    });
    main(&mut module, vec![a], return_cont, vec![h], sum);

    assert!(!sunk(&mut module));
    assert_eq!(module.continuation(resume).unwrap().body, gather);
    module.verify().unwrap();
}

/// `main(a, n)`: `r = h(n)`, then `a` chooses between returning `0` and returning `r`. A call of a function that may not be dropped stays where it was made; one of a function that may be moves into the arm, as its tail call, and `h`'s definition with it.
#[test]
fn only_a_droppable_call_moves_into_the_arm_that_reads_it() {
    for (droppable, moves) in [(Droppable::Never, false), (Droppable::ALWAYS, true)] {
        let mut module = Module::new();
        let h = identity(&mut module, "h", droppable);
        let return_cont = module.reserve_continuation();
        let a = value(&mut module, "a");
        let n = value(&mut module, "n");
        let r = value(&mut module, "r");
        let zero = jump(&mut module, return_cont, vec![nat(0)]);
        let returns_zero = continuation(&mut module, "arm", vec![], zero);
        let result = jump(&mut module, return_cont, vec![Atom::Value(r)]);
        let returns_result = continuation(&mut module, "arm", vec![], result);
        let choice = switch(
            &mut module,
            Atom::Value(a),
            vec![
                (0, edge(returns_zero, vec![])),
                (1, edge(returns_result, vec![])),
            ],
        );
        let arms = holding(&mut module, vec![returns_zero, returns_result], choice);
        let resume = continuation(&mut module, "resume", vec![r], arms);
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Known(h),
            args: vec![Atom::Value(n)],
            return_to: resume,
        });
        let held = holding(&mut module, vec![resume], call);
        main(&mut module, vec![a, n], return_cont, vec![h], held);

        assert_eq!(sunk(&mut module), moves);
        assert_eq!(
            holder_of(&module, call) == Some(returns_result),
            moves,
            "moves: {moves}"
        );
        module.verify().unwrap();
    }
}

/// `main(a, n)`: `r = h(n)`, then `a` chooses between returning `0` and `first`, which returns `0` where `r` is and goes on to `second` otherwise, which returns `r`, as the branches of `a && r != 0 && …` do, each bound beside the others. Entered from `first` alone, `second` is bound in it, and the call moves into the arm that holds both its readers. Where `a` leads to `second` as well, no arm holds them both, and the call stays.
#[test]
fn a_value_two_conditions_read_moves_into_the_first_of_them() {
    for alone in [true, false] {
        let mut module = Module::new();
        let h = identity(&mut module, "h", Droppable::ALWAYS);
        let return_cont = module.reserve_continuation();
        let a = value(&mut module, "a");
        let n = value(&mut module, "n");
        let r = value(&mut module, "r");
        let zero = jump(&mut module, return_cont, vec![nat(0)]);
        let fails = continuation(&mut module, "fails", vec![], zero);
        let result = jump(&mut module, return_cont, vec![Atom::Value(r)]);
        let second = continuation(&mut module, "second", vec![], result);
        let asks = switch(
            &mut module,
            Atom::Value(r),
            vec![(0, edge(fails, vec![])), (1, edge(second, vec![]))],
        );
        let first = continuation(&mut module, "first", vec![], asks);
        let mut choices = vec![(0, edge(fails, vec![])), (1, edge(first, vec![]))];
        if !alone {
            choices.push((2, edge(second, vec![])));
        }
        let choice = switch(&mut module, Atom::Value(a), choices);
        let arms = holding(&mut module, vec![fails, first, second], choice);
        let resume = continuation(&mut module, "resume", vec![r], arms);
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Known(h),
            args: vec![Atom::Value(n)],
            return_to: resume,
        });
        let held = holding(&mut module, vec![resume], call);
        main(&mut module, vec![a, n], return_cont, vec![h], held);

        assert_eq!(sunk(&mut module), alone);
        assert_eq!(
            holder_of(&module, call) == Some(first),
            alone,
            "alone: {alone}"
        );
        module.verify().unwrap();
        assert!(!sunk(&mut module), "one sweep settles it");
    }
}

/// `main(a) = ask(a)`, where `ask(r)` goes on to `spins` for `0`, which asks `0` again, and returns for `1`. The jump back hands a number, and the arm that takes it leads to that jump again, so forwarding goes round and leaves it as it is; yet it keeps the arms beside `ask` for it, in every round. Bound in `ask` again by every placement, they would never settle.
#[test]
fn the_arms_of_a_continuation_that_only_chooses_stay_beside_it() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let r = value(&mut module, "r");
    let ask = module.reserve_continuation();
    let again = jump(&mut module, ask, vec![nat(0)]);
    let spins = continuation(&mut module, "spins", vec![], again);
    let one = jump(&mut module, return_cont, vec![nat(1)]);
    let returns = continuation(&mut module, "returns", vec![], one);
    let asks = switch(
        &mut module,
        Atom::Value(r),
        vec![(0, edge(spins, vec![])), (1, edge(returns, vec![]))],
    );
    module.define_continuation(
        ask,
        Continuation {
            lineage: None,
            debug_name: Some("ask".into()),
            params: vec![r],
            body: asks,
            terminates: false,
        },
    );
    let begin = jump(&mut module, ask, vec![Atom::Value(a)]);
    let held = holding(&mut module, vec![ask, spins, returns], begin);
    main(&mut module, vec![a], return_cont, vec![], held);

    assert!(!sunk(&mut module));
    optimize(&mut module);
}

/// `main(n)` enters `walk(r)`, which chooses on `r + 1` between `exit`, which returns, and `round`, each bound beside it. Where `round` enters `walk` again, both stay there, since a loop takes in nothing that was bound out of it: `exit` is no part of it. Where `round` returns there is no loop, and `walk` binds both.
#[test]
fn the_exit_of_a_loop_stays_beside_it() {
    for turns in [true, false] {
        let mut module = Module::new();
        let return_cont = module.reserve_continuation();
        let n = value(&mut module, "n");
        let r = value(&mut module, "r");
        let asked = value(&mut module, "asked");
        let walk = module.reserve_continuation();
        let zero = jump(&mut module, return_cont, vec![nat(0)]);
        let exit = continuation(&mut module, "exit", vec![], zero);
        let onward = match turns {
            true => walk,
            false => return_cont,
        };
        let goes_on = jump(&mut module, onward, vec![Atom::Value(n)]);
        let round = continuation(&mut module, "round", vec![], goes_on);
        let choice = switch(
            &mut module,
            Atom::Value(asked),
            vec![(0, edge(exit, vec![])), (1, edge(round, vec![]))],
        );
        let asks = module.add_node(Node::LetIntrinsic {
            result: asked,
            op: Intrinsic::NatAdd,
            args: vec![Atom::Value(r), nat(1)],
            next: choice,
        });
        module.define_continuation(
            walk,
            Continuation {
                lineage: None,
                debug_name: Some("walk".into()),
                params: vec![r],
                body: asks,
                terminates: false,
            },
        );
        let begin = jump(&mut module, walk, vec![Atom::Value(n)]);
        let held = holding(&mut module, vec![walk, exit, round], begin);
        main(&mut module, vec![n], return_cont, vec![], held);

        assert_eq!(sunk(&mut module), !turns);
        let within = (!turns).then_some(walk);
        assert_eq!(bound_in(&module, exit), within, "turns: {turns}");
        assert_eq!(bound_in(&module, round), within, "turns: {turns}");
        module.verify().unwrap();
        assert!(!sunk(&mut module), "one sweep settles it");
    }
}

/// `main(n)` enters `walk(r)`, which binds `exit`, `first` and `second` and chooses on `r + 1` between the first two; `first` chooses on `n` between `exit` and `second`, which enters `walk` again. The arms turn in the loop `walk` turns in, so `second` is bound in `first`, which alone enters it; `exit` is entered from both and stays.
#[test]
fn an_arm_of_a_loop_is_bound_in_the_arm_that_enters_it() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let n = value(&mut module, "n");
    let r = value(&mut module, "r");
    let asked = value(&mut module, "asked");
    let walk = module.reserve_continuation();
    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let exit = continuation(&mut module, "exit", vec![], zero);
    let again = jump(&mut module, walk, vec![Atom::Value(r)]);
    let second = continuation(&mut module, "second", vec![], again);
    let choice = switch(
        &mut module,
        Atom::Value(n),
        vec![(0, edge(exit, vec![])), (1, edge(second, vec![]))],
    );
    let first = continuation(&mut module, "first", vec![], choice);
    let choice = switch(
        &mut module,
        Atom::Value(asked),
        vec![(0, edge(exit, vec![])), (1, edge(first, vec![]))],
    );
    let asks = module.add_node(Node::LetIntrinsic {
        result: asked,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(r), nat(1)],
        next: choice,
    });
    let arms = holding(&mut module, vec![exit, first, second], asks);
    module.define_continuation(
        walk,
        Continuation {
            lineage: None,
            debug_name: Some("walk".into()),
            params: vec![r],
            body: arms,
            terminates: false,
        },
    );
    let begin = jump(&mut module, walk, vec![Atom::Value(n)]);
    let held = holding(&mut module, vec![walk], begin);
    main(&mut module, vec![n], return_cont, vec![], held);

    assert!(sunk(&mut module));
    assert_eq!(bound_in(&module, second), Some(first));
    assert_eq!(bound_in(&module, first), Some(walk));
    assert_eq!(bound_in(&module, exit), Some(walk));
    module.verify().unwrap();
    assert!(!sunk(&mut module), "one sweep settles it");
}

/// `main(a, n)`: `a` chooses between returning `0` and `arm`, which hands `n` to `ask(r)`, which only chooses between returning `0` and `last`, bound beside `arm`. `ask` alone enters `last` and binds no arm of its own, so `arm` does, where a jump that knows its number still finds it.
#[test]
fn an_arm_of_what_only_chooses_is_bound_around_it() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let n = value(&mut module, "n");
    let r = value(&mut module, "r");
    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let fails = continuation(&mut module, "fails", vec![], zero);
    let returned = jump(&mut module, return_cont, vec![Atom::Value(n)]);
    let last = continuation(&mut module, "last", vec![], returned);
    let asks = switch(
        &mut module,
        Atom::Value(r),
        vec![(0, edge(fails, vec![])), (1, edge(last, vec![]))],
    );
    let ask = continuation(&mut module, "ask", vec![r], asks);
    let enter = jump(&mut module, ask, vec![Atom::Value(n)]);
    let held = holding(&mut module, vec![ask], enter);
    let arm = continuation(&mut module, "arm", vec![], held);
    let choice = switch(
        &mut module,
        Atom::Value(a),
        vec![(0, edge(fails, vec![])), (1, edge(arm, vec![]))],
    );
    let arms = holding(&mut module, vec![fails, arm, last], choice);
    main(&mut module, vec![a, n], return_cont, vec![], arms);

    assert!(sunk(&mut module));
    assert_eq!(bound_in(&module, last), Some(arm));
    assert_eq!(bound_in(&module, fails), None);
    module.verify().unwrap();
    assert!(!sunk(&mut module), "one sweep settles it");
}

/// `main(a, n)`: `r = h(n)` and `s = g(a)`, then `a` chooses between returning `0` and returning `(r, s)`. Where both calls may be dropped the second moves into the arm, and the first, whose reader then stands past that call, moves into the arm ahead of it. Where the second may not be dropped it stands before the choice, and the first stays before it.
#[test]
fn a_call_read_past_another_moves_into_the_arm_that_holds_both() {
    for (droppable, moves) in [(Droppable::ALWAYS, true), (Droppable::Never, false)] {
        let mut module = Module::new();
        let h = identity(&mut module, "h", Droppable::ALWAYS);
        let g = identity(&mut module, "g", droppable);
        let return_cont = module.reserve_continuation();
        let [a, n, r, s, t] = ["a", "n", "r", "s", "t"].map(|name| value(&mut module, name));
        let zero = jump(&mut module, return_cont, vec![nat(0)]);
        let returns_zero = continuation(&mut module, "arm", vec![], zero);
        let result = jump(&mut module, return_cont, vec![Atom::Value(t)]);
        let pair = module.add_node(Node::LetValue {
            result: t,
            value: ValueExpr::Tuple(vec![Atom::Value(r), Atom::Value(s)]),
            next: result,
        });
        let returns_both = continuation(&mut module, "arm", vec![], pair);
        let choice = switch(
            &mut module,
            Atom::Value(a),
            vec![
                (0, edge(returns_zero, vec![])),
                (1, edge(returns_both, vec![])),
            ],
        );
        let arms = holding(&mut module, vec![returns_zero, returns_both], choice);
        let mut calls = Vec::new();
        let mut body = arms;
        for (callee, arg, taken) in [(g, a, s), (h, n, r)] {
            let resume = continuation(&mut module, "resume", vec![taken], body);
            let call = module.add_node(Node::ApplyFun {
                callee: Callee::Known(callee),
                args: vec![Atom::Value(arg)],
                return_to: resume,
            });
            calls.push(call);
            body = holding(&mut module, vec![resume], call);
        }
        main(&mut module, vec![a, n], return_cont, vec![h, g], body);

        sunk(&mut module);
        assert_eq!(
            holder_of(&module, calls[1]) == Some(returns_both),
            moves,
            "moves: {moves}"
        );
        module.verify().unwrap();
    }
}

/// `main(a)`: `t = (a, a)`, then `a` chooses between returning `0` and a loop over `i` from `a` whose step builds `(t, t)` on every turn. The tuple moves into the arm that holds the loop, and not into the loop.
#[test]
fn work_a_loop_in_one_arm_reads_moves_into_that_arm_and_not_into_the_loop() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let [a, t, i, w] = ["a", "t", "i", "w"].map(|name| value(&mut module, name));
    let lap = module.reserve_continuation();
    let stop_body = jump(&mut module, return_cont, vec![nat(0)]);
    let stop = continuation(&mut module, "stop", vec![], stop_body);
    let again_jump = jump(&mut module, lap, vec![Atom::Value(w)]);
    let rebuild = module.add_node(Node::LetValue {
        result: w,
        value: ValueExpr::Tuple(vec![Atom::Value(t), Atom::Value(t)]),
        next: again_jump,
    });
    let again = continuation(&mut module, "again", vec![], rebuild);
    let turn = switch(
        &mut module,
        Atom::Value(i),
        vec![(0, edge(stop, vec![])), (1, edge(again, vec![]))],
    );
    let lap_body = holding(&mut module, vec![stop, again], turn);
    module.define_continuation(
        lap,
        Continuation {
            lineage: None,
            debug_name: Some("loop".into()),
            params: vec![i],
            body: lap_body,
            terminates: false,
        },
    );
    let enter = jump(&mut module, lap, vec![Atom::Value(a)]);
    let loops_body = holding(&mut module, vec![lap], enter);
    let loops = continuation(&mut module, "arm", vec![], loops_body);
    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let returns_zero = continuation(&mut module, "arm", vec![], zero);
    let choice = switch(
        &mut module,
        Atom::Value(a),
        vec![(0, edge(returns_zero, vec![])), (1, edge(loops, vec![]))],
    );
    let arms = holding(&mut module, vec![returns_zero, loops], choice);
    let build = module.add_node(Node::LetValue {
        result: t,
        value: ValueExpr::Tuple(vec![Atom::Value(a), Atom::Value(a)]),
        next: arms,
    });
    main(&mut module, vec![a], return_cont, vec![], build);

    assert!(sunk(&mut module));
    assert_eq!(holder_of(&module, build), Some(loops));
    module.verify().unwrap();
}

/// `main(a)` turns in `outer(i)`, which builds `t = (i, i)` and chooses between returning `0` and `arm`. `arm` turns in `inner(j)`: one way out of it goes round `outer` again, and the other builds `(t, t)` and goes round `inner`. The tuple moves into `arm`, which runs at most once a turn of `outer`, and not into the loop inside it, though every one of them can reach every other.
#[test]
fn work_of_a_loop_stays_out_of_the_loop_inside_it() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let [a, t, i, j, w] = ["a", "t", "i", "j", "w"].map(|name| value(&mut module, name));
    let outer = module.reserve_continuation();
    let inner = module.reserve_continuation();
    let turning = |name: &str, param, body| Continuation {
        lineage: None,
        debug_name: Some(name.into()),
        params: vec![param],
        body,
        terminates: false,
    };

    let goes_round = jump(&mut module, outer, vec![Atom::Value(i)]);
    let round = continuation(&mut module, "round", vec![], goes_round);
    let goes_again = jump(&mut module, inner, vec![Atom::Value(w)]);
    let rebuild = module.add_node(Node::LetValue {
        result: w,
        value: ValueExpr::Tuple(vec![Atom::Value(t), Atom::Value(t)]),
        next: goes_again,
    });
    let again = continuation(&mut module, "again", vec![], rebuild);
    let turn = switch(
        &mut module,
        Atom::Value(j),
        vec![(0, edge(round, vec![])), (1, edge(again, vec![]))],
    );
    let inner_body = holding(&mut module, vec![round, again], turn);
    module.define_continuation(inner, turning("inner", j, inner_body));
    let enter = jump(&mut module, inner, vec![Atom::Value(i)]);
    let arm_body = holding(&mut module, vec![inner], enter);
    let arm = continuation(&mut module, "arm", vec![], arm_body);

    let zero = jump(&mut module, return_cont, vec![nat(0)]);
    let done = continuation(&mut module, "done", vec![], zero);
    let choice = switch(
        &mut module,
        Atom::Value(i),
        vec![(0, edge(done, vec![])), (1, edge(arm, vec![]))],
    );
    let arms = holding(&mut module, vec![done, arm], choice);
    let build = module.add_node(Node::LetValue {
        result: t,
        value: ValueExpr::Tuple(vec![Atom::Value(i), Atom::Value(i)]),
        next: arms,
    });
    module.define_continuation(outer, turning("outer", i, build));
    let begin = jump(&mut module, outer, vec![Atom::Value(a)]);
    let held = holding(&mut module, vec![outer], begin);
    main(&mut module, vec![a], return_cont, vec![], held);

    assert!(sunk(&mut module));
    assert_eq!(holder_of(&module, build), Some(arm));
    module.verify().unwrap();
}

/// `main(a, n)`: `r = g(n)`, then `v = not(r)` as the switch an inlined `Bool/not` is, then `a` chooses between returning `0` and returning `v`. The switch observes nothing and goes nowhere but where `v` is taken, so it moves onto a landing on the edge that reads `v`, and the call it alone reads follows it there. Where one of its arms calls a function that may not be dropped, it stays, and so does the call.
#[test]
fn the_branches_an_inlined_call_becomes_move_onto_the_edge_that_reads_them() {
    for moves in [true, false] {
        let mut module = Module::new();
        let g = identity(&mut module, "g", Droppable::ALWAYS);
        let h = identity(&mut module, "h", Droppable::Never);
        let return_cont = module.reserve_continuation();
        let a = value(&mut module, "a");
        let n = value(&mut module, "n");
        let r = value(&mut module, "r");
        let v = value(&mut module, "v");
        let chosen = switch(
            &mut module,
            Atom::Value(a),
            vec![
                (0, edge(return_cont, vec![nat(0)])),
                (1, edge(return_cont, vec![Atom::Value(v)])),
            ],
        );
        let taken = continuation(&mut module, "taken", vec![v], chosen);
        let handed = match moves {
            true => jump(&mut module, taken, vec![nat(1)]),
            false => module.add_node(Node::ApplyFun {
                callee: Callee::Known(h),
                args: vec![Atom::Value(n)],
                return_to: taken,
            }),
        };
        let fails = continuation(&mut module, "fails", vec![], handed);
        let negated = switch(
            &mut module,
            Atom::Value(r),
            vec![(0, edge(fails, vec![])), (1, edge(taken, vec![nat(0)]))],
        );
        let negated = holding(&mut module, vec![fails], negated);
        let negated = holding(&mut module, vec![taken], negated);
        let resume = continuation(&mut module, "resume", vec![r], negated);
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Known(g),
            args: vec![Atom::Value(n)],
            return_to: resume,
        });
        let held = holding(&mut module, vec![resume], call);
        main(&mut module, vec![a, n], return_cont, vec![g, h], held);

        assert_eq!(sunk(&mut module), moves);
        let Some(Node::Switch { cases, .. }) = module.node(chosen) else {
            panic!("the choice on `a` stands");
        };
        assert_eq!(cases[&0].target, return_cont);
        match moves {
            // The landing holds the call, whose resume holds the switch.
            true => assert_eq!(Some(cases[&1].target), holder_of(&module, call)),
            false => assert_eq!(cases[&1].target, return_cont),
        }
        module.verify().unwrap();
    }
}

/// `main(a)`: `t = (a, a)`, then `a` jumps to a join with `t` on one edge and `a` on the other. The tuple moves onto a landing made for its edge.
#[test]
fn an_argument_of_one_switch_edge_moves_onto_a_landing_on_that_edge() {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let a = value(&mut module, "a");
    let t = value(&mut module, "t");
    let v = value(&mut module, "v");
    let returned = jump(&mut module, return_cont, vec![Atom::Value(v)]);
    let join = continuation(&mut module, "join", vec![v], returned);
    let choice = switch(
        &mut module,
        Atom::Value(a),
        vec![
            (0, edge(join, vec![Atom::Value(t)])),
            (1, edge(join, vec![Atom::Value(a)])),
        ],
    );
    let held = holding(&mut module, vec![join], choice);
    let build = module.add_node(Node::LetValue {
        result: t,
        value: ValueExpr::Tuple(vec![Atom::Value(a), Atom::Value(a)]),
        next: held,
    });
    main(&mut module, vec![a], return_cont, vec![], build);

    assert!(sunk(&mut module));
    let Some(Node::Switch { cases, .. }) = module.node(choice) else {
        panic!("the switch stays a switch");
    };
    assert_eq!(cases[&1].target, join);
    let landing = cases[&0].target;
    assert_ne!(landing, join);
    assert!(cases[&0].args.is_empty());
    assert_eq!(module.continuation(landing).unwrap().body, build);
    module.verify().unwrap();
}

/// `main(a, m, n)`: `x` is read out of `m`, then a list is made of a list or a row is built, then `a` chooses between returning that and returning it beside `x`. An element moves past an update, an append, a settling or a join of another list, and a field past a construction of another row, into the arm that reads it. Past one of its own list, or a construction of its own row, either of which may be written into `m`, neither moves, whether the arm reads `x` or an edge hands it on.
#[test]
fn a_read_moves_past_nothing_that_may_be_written_into_what_it_reads() {
    // What makes the list, where the read is an element's.
    let made_by = [
        None,
        Some(Intrinsic::ListSet),
        Some(Intrinsic::ListAppend),
        Some(Intrinsic::ListSettle),
        Some(Intrinsic::ListConcat(2)),
        Some(Intrinsic::ListFlat(2)),
    ];
    let cases = made_by.into_iter().flat_map(|makes| {
        [true, false].into_iter().flat_map(move |own| {
            [true, false]
                .into_iter()
                .map(move |handed| (makes, own, handed))
        })
    });
    for (op, own, handed) in cases {
        let case = format!("{op:?}, own: {own}, handed: {handed}");
        let element = op.is_some();
        let mut module = Module::new();
        let [row, other] = ["Row", "Other"].map(|name| {
            module.add_row(Row {
                debug_name: Some(name.into()),
                slots: vec![Slot::Opaque],
            })
        });
        let return_cont = module.reserve_continuation();
        let [a, m, n, x, made, both] =
            ["a", "m", "n", "x", "made", "both"].map(|name| value(&mut module, name));
        // What an edge hands `x` on as.
        let v = handed.then(|| value(&mut module, "v"));
        let beside = match v {
            Some(v) => v,
            None => x,
        };
        let result = jump(&mut module, return_cont, vec![Atom::Value(both)]);
        let pair = module.add_node(Node::LetValue {
            result: both,
            value: ValueExpr::Tuple(vec![Atom::Value(beside), Atom::Value(made)]),
            next: result,
        });
        let reads = continuation(&mut module, "arm", v.into_iter().collect(), pair);
        let returned = jump(&mut module, return_cont, vec![Atom::Value(made)]);
        let returns = continuation(&mut module, "arm", vec![], returned);
        let hands = v.map(|_| Atom::Value(x)).into_iter().collect();
        let choice = switch(
            &mut module,
            Atom::Value(a),
            vec![(0, edge(returns, vec![])), (1, edge(reads, hands))],
        );
        let arms = holding(&mut module, vec![returns, reads], choice);
        let (updated, built) = match own {
            true => (m, row),
            false => (n, other),
        };
        let makes = match op {
            Some(op) => {
                let args = match op {
                    Intrinsic::ListSet => vec![Atom::Value(updated), nat(0), nat(1)],
                    Intrinsic::ListAppend => vec![Atom::Value(updated), nat(1)],
                    Intrinsic::ListSettle => vec![Atom::Value(updated)],
                    _ => vec![Atom::Value(n), Atom::Value(updated)],
                };

                Node::LetIntrinsic {
                    result: made,
                    op,
                    args,
                    next: arms,
                }
            }
            None => Node::LetValue {
                result: made,
                value: ValueExpr::Row(built, vec![nat(1)]),
                next: arms,
            },
        };
        let makes = module.add_node(makes);
        let (op, args) = match element {
            true => (Intrinsic::ListGet, vec![Atom::Value(m), nat(0)]),
            false => (Intrinsic::RowGet(row, 0), vec![Atom::Value(m)]),
        };
        let read = module.add_node(Node::LetIntrinsic {
            result: x,
            op,
            args,
            next: makes,
        });
        main(&mut module, vec![a, m, n], return_cont, vec![], read);

        assert_eq!(sunk(&mut module), !own, "{case}");
        assert_eq!(holder_of(&module, read).is_some(), !own, "{case}");
        module.verify().unwrap();
    }
}
