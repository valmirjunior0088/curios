//! Turning a function into a continuation, and the call shapes that forbid it.

use {
    super::*,
    crate::{test_support::*, *},
    curios_common::{Authored, Lineage},
    curios_num::Natural,
    std::collections::BTreeMap,
};

/// A loop's return is the call's once the loop is a continuation: its jumps go there, and so does a switch's edge, which the emitter gives a block of its own where the call returned to the caller's own return.
#[test]
fn contifies_a_single_entry_tail_loop_and_hands_its_returns_to_the_call() {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let loop_function = module.reserve_function();
    let loop_return = module.reserve_continuation();
    let loop_param = module.add_value(Some("loop argument".into()));
    let recur = module.reserve_continuation();
    let recur_param = module.add_value(Some("recur argument".into()));
    let recur_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_function),
        args: vec![Atom::Value(recur_param)],
        return_to: loop_return,
    });
    module.define_continuation(
        recur,
        Continuation {
            lineage: None,
            debug_name: Some("recur".into()),
            params: vec![recur_param],
            body: recur_body,
            terminates: false,
        },
    );
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(loop_param),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: loop_return,
                args: vec![Atom::Value(loop_param)],
            },
        )]),
        default: Some(Edge {
            target: recur,
            args: vec![Atom::Value(loop_param)],
        }),
    });
    let loop_body = module.add_node(Node::LetCont {
        continuations: vec![recur],
        body: switch,
    });
    module.define_function(
        loop_function,
        Function {
            lineage: None,
            debug_name: Some("loop".into()),
            params: vec![loop_param],
            return_cont: loop_return,
            body: loop_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_function),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        return_to: entry_return,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![loop_function],
        body: call,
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

    optimize(&mut module);

    assert!(module.function(loop_function).is_none());
    let loop_cont = module
        .continuations()
        .iter()
        .flatten()
        .find(|continuation| continuation.debug_name.as_deref() == Some("loop"))
        .unwrap();
    assert_eq!(loop_cont.params, vec![loop_param]);
    let Node::Switch { cases, .. } = module.node(switch).unwrap() else {
        panic!("loop switch changed shape")
    };
    assert_eq!(cases[&0].target, entry_return);
    module.verify().unwrap();
}

#[test]
fn contifies_a_nonrecursive_single_call_function() {
    let (mut module, helper) = helper_called(false);
    assert!(
        contify_calls(&mut module),
        "the single-call helper is contified"
    );
    assert!(
        module.function(helper).is_none(),
        "the contified function is replaced by a local continuation"
    );
    module.verify().unwrap();
}

/// A function contified is its code still, now a continuation of its caller's: it keeps its lineage, so its declaration is found standing in the caller.
#[test]
fn a_contified_function_hands_its_lineage_to_the_continuation_it_becomes() {
    let (mut module, helper) = helper_called(false);
    let lineage = Lineage {
        declaration: Authored::from(["helper"]),
        function: 0,
    };
    module[helper].lineage = Some(lineage);

    assert!(
        contify_calls(&mut module),
        "the single-call helper is contified"
    );
    let continuation = module
        .continuations()
        .iter()
        .flatten()
        .find(|continuation| continuation.debug_name.as_deref() == Some("helper"))
        .expect("the helper is a continuation");
    assert_eq!(continuation.lineage, Some(lineage));
}

/// `main` calls `outer` once, `outer` calls `inner` once, and `outer` is minted first so the sweep reaches it first: by `inner`'s turn the function the snapshot names as its owner is gone, contified under `main`. One call contifies both — the owner is resolved through the sweep's own record rather than deferred a round.
#[test]
fn contifies_a_chain_of_single_call_helpers_in_one_sweep() {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let outer = module.reserve_function();
    let outer_return = module.reserve_continuation();
    let inner = module.reserve_function();
    let inner_return = module.reserve_continuation();

    // inner(y) = y
    let y = module.add_value(Some("y".into()));
    let inner_body = module.add_node(Node::ApplyCont(Edge {
        target: inner_return,
        args: vec![Atom::Value(y)],
    }));
    module.define_function(
        inner,
        Function {
            lineage: None,
            debug_name: Some("inner".into()),
            params: vec![y],
            return_cont: inner_return,
            body: inner_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    // outer(x) = inner(x)
    let x = module.add_value(Some("x".into()));
    let call_inner = module.add_node(Node::ApplyFun {
        callee: Callee::Known(inner),
        args: vec![Atom::Value(x)],
        return_to: outer_return,
    });
    let outer_body = module.add_node(Node::LetFun {
        functions: vec![inner],
        body: call_inner,
    });
    module.define_function(
        outer,
        Function {
            lineage: None,
            debug_name: Some("outer".into()),
            params: vec![x],
            return_cont: outer_return,
            body: outer_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    // main() = outer(0)
    let call_outer = module.add_node(Node::ApplyFun {
        callee: Callee::Known(outer),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        return_to: entry_return,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![outer],
        body: call_outer,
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
    module.verify().unwrap();

    assert!(contify_calls(&mut module), "the sweep contifies");
    module.verify().unwrap();
    assert!(
        module.function(outer).is_none() && module.function(inner).is_none(),
        "both helpers are contified in one call:\n{module}"
    );
    assert!(
        !contify_calls(&mut module),
        "and nothing is left for a second"
    );
}

#[test]
fn does_not_contify_a_multi_site_function() {
    // Two return contexts: single-site placement cannot cover both, so the helper stays a function.
    let (mut module, helper) = helper_called(true);
    assert!(
        !contify_calls(&mut module),
        "a function with two call sites is not contified here"
    );
    assert!(module.function(helper).is_some());
}

/// `helper` captures `v`, which `owner` never names: the site is inside `helper`'s `LetFun`, so `v` is in scope there, and the move is admitted on scope rather than on what `owner`'s body mentions.
#[test]
fn contifies_a_callee_whose_capture_the_owner_never_mentions() {
    let (mut module, helper, _) = capture_unmentioned_by_owner();
    assert!(contify_calls(&mut module), "the sweep contifies");
    module.verify().unwrap();
    assert!(
        module.function(helper).is_none(),
        "the capturing helper is contified:\n{module}"
    );
}

#[test]
fn nested_definitions_count_toward_the_copy_limit() {
    let body_limit = SCC_CLONE_WEIGHT_LIMIT - super::CONTIFICATION_OVERHEAD;
    for size in [body_limit, body_limit + 1] {
        let PolymorphicLoop {
            mut module,
            loop_fn,
            ..
        } = polymorphic_loop(true, 0);
        nest_helpers(&mut module, loop_fn, size);
        assert!(function_nodes(&module, loop_fn).len() < SCC_CLONE_WEIGHT_LIMIT);
        let before = (
            module.nodes().len(),
            module.functions().len(),
            module.continuations().len(),
            module.values().len(),
        );
        let original = module.to_string();
        let mut budget = 1;
        let changed = separate_loop_entries(&mut module, &mut budget);
        assert_eq!(changed, size <= body_limit, "extent of {size} nodes");
        if changed {
            assert_eq!(budget, 0);
            module.verify().unwrap();
        } else {
            assert_eq!(budget, 1);
            assert_eq!(module.to_string(), original);
            assert_eq!(
                before,
                (
                    module.nodes().len(),
                    module.functions().len(),
                    module.continuations().len(),
                    module.values().len()
                )
            );
        }
    }
}

fn arenas(module: &Module) -> [usize; 4] {
    [
        module.nodes().len(),
        module.functions().len(),
        module.continuations().len(),
        module.values().len(),
    ]
}

fn declines_without_minting(mut module: Module, mut budget: usize) {
    module.verify().unwrap();
    let before = arenas(&module);
    let text = module.to_string();
    let remaining = budget;
    assert!(!separate_loop_entries(&mut module, &mut budget));
    assert_eq!(budget, remaining);
    assert_eq!(arenas(&module), before);
    assert_eq!(module.to_string(), text);
    module.verify().unwrap();
}

#[test]
fn a_nested_callback_calling_the_loop_is_not_duplicated() {
    for name in [Some("io/surface"), Some("ordinary loop"), None] {
        let PolymorphicLoop {
            mut module,
            loop_fn,
            ..
        } = polymorphic_loop(true, 0);
        let callback = nest_helpers(&mut module, loop_fn, 0);
        module[loop_fn].debug_name = name.map(str::to_owned);
        let definition = module.function(callback).unwrap().clone();
        module.set_node(
            definition.body,
            Node::ApplyFun {
                callee: Callee::Known(loop_fn),
                args: module
                    .function(loop_fn)
                    .unwrap()
                    .params
                    .iter()
                    .map(|&p| Atom::Value(p))
                    .collect(),
                return_to: definition.return_cont,
            },
        );
        declines_without_minting(module, 64);
    }
}

/// A loop's copy is called from outside itself by the call it was made for alone, which contification makes the copy's continuation: copied bare, and with the helpers it captures.
#[test]
fn a_loop_copy_is_called_from_outside_by_its_call_alone() {
    for nested in [false, true] {
        let PolymorphicLoop {
            mut module,
            loop_fn,
            ..
        } = polymorphic_loop(true, 0);
        if nested {
            nest_helpers(&mut module, loop_fn, 0);
        }
        let plan = LoopEntryPlan::prepare(&module, &module.calls(), loop_fn, 1)
            .expect("the loop's second call is given a copy");

        let call = plan.copied(&mut module);

        let analysis = module.calls();
        let outside = analysis.call_sites[&call.callee]
            .iter()
            .map(|site| site.id)
            .filter(|site| analysis.node_owners[site] != call.callee)
            .collect::<Vec<_>>();
        assert_eq!(outside, vec![call.id], "with its helpers: {nested}");
    }
}

#[test]
fn a_loop_copy_is_contified_immediately_with_its_capturing_helpers() {
    let PolymorphicLoop {
        mut module,
        loop_fn,
        call1,
        call2,
    } = polymorphic_loop(true, 0);
    nest_helpers(&mut module, loop_fn, 0);
    let extent = crate::CopyPlan::functions(&module, std::collections::BTreeSet::from([loop_fn]));
    let added = extent.nodes().len() + super::CONTIFICATION_OVERHEAD;
    let nested = extent.nested().len();
    let before_nodes = module.live_nodes().count();
    let before_functions = module.live_functions().count();
    let mut budget = 2;
    assert!(separate_loop_entries(&mut module, &mut budget));
    assert_eq!(budget, 1);
    assert_eq!(module.live_nodes().count(), before_nodes + added);
    assert_eq!(module.live_functions().count(), before_functions + nested);
    assert_eq!(
        [call1, call2]
            .into_iter()
            .filter(|&site| matches!(module.node(site), Some(Node::LetCont { .. })))
            .count(),
        1
    );
    assert_eq!([call1, call2].into_iter().filter(|&site| matches!(module.node(site), Some(Node::ApplyFun { callee: Callee::Known(target), .. }) if *target == loop_fn)).count(), 1);
    module.verify().unwrap();
    let before = arenas(&module);
    assert!(!separate_loop_entries(&mut module, &mut budget));
    assert_eq!(budget, 1);
    assert_eq!(arenas(&module), before);
    assert!(contify_calls(&mut module));
    assert!(module.function(loop_fn).is_none());
    module.verify().unwrap();
}

/// `main` calling a self-tail loop `calls` times in a row, each call resuming into the next and the last returning: the loop, and its calls.
fn loop_called(calls: usize) -> (Module, FunctionId, Vec<NodeId>) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let loop_function = module.reserve_function();
    let loop_return = module.reserve_continuation();
    let loop_param = module.add_value(Some("loop argument".into()));
    let recur = module.reserve_continuation();
    let recur_param = module.add_value(Some("recur argument".into()));
    let recur_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_function),
        args: vec![Atom::Value(recur_param)],
        return_to: loop_return,
    });
    module.define_continuation(
        recur,
        Continuation {
            lineage: None,
            debug_name: Some("recur".into()),
            params: vec![recur_param],
            body: recur_body,
            terminates: false,
        },
    );
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(loop_param),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: loop_return,
                args: vec![Atom::Value(loop_param)],
            },
        )]),
        default: Some(Edge {
            target: recur,
            args: vec![Atom::Value(loop_param)],
        }),
    });
    let loop_body = module.add_node(Node::LetCont {
        continuations: vec![recur],
        body: switch,
    });
    module.define_function(
        loop_function,
        Function {
            lineage: None,
            debug_name: Some("loop".into()),
            params: vec![loop_param],
            return_cont: loop_return,
            body: loop_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    // Built last call first: each earlier call resumes into a continuation holding what runs after it.
    let mut rest = module.add_node(Node::ApplyFun {
        callee: Callee::Known(loop_function),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        return_to: entry_return,
    });
    let mut sites = vec![rest];
    for _ in 1..calls {
        let answered = module.add_value(None);
        let next = module.add_continuation(Continuation {
            lineage: None,
            debug_name: Some("next".into()),
            params: vec![answered],
            body: rest,
            terminates: false,
        });
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Known(loop_function),
            args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
            return_to: next,
        });
        sites.push(call);
        rest = module.add_node(Node::LetCont {
            continuations: vec![next],
            body: call,
        });
    }
    let body = module.add_node(Node::LetFun {
        functions: vec![loop_function],
        body: rest,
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
    (module, loop_function, sites)
}

/// Every extra entry of a loop is given its copy by one call: one call keeps the loop, each other receives a contified copy while the allowance lasts, and a second call finds nothing left.
#[test]
fn every_extra_entry_of_a_loop_is_copied_in_one_call() {
    for (allowance, copies) in [(8, 3), (2, 2)] {
        let (mut module, loop_function, sites) = loop_called(4);
        module.verify().unwrap();
        let mut budget = allowance;
        assert!(separate_loop_entries(&mut module, &mut budget));
        assert_eq!(budget, allowance - copies);
        assert_eq!(
            sites
                .iter()
                .filter(|&&site| matches!(module.node(site), Some(Node::LetCont { .. })))
                .count(),
            copies,
            "an allowance of {allowance}"
        );
        assert_eq!(
            sites
                .iter()
                .filter(|&&site| matches!(module.node(site), Some(Node::ApplyFun { callee: Callee::Known(target), .. }) if *target == loop_function))
                .count(),
            sites.len() - copies
        );
        module.verify().unwrap();
        let before = arenas(&module);
        assert_eq!(
            separate_loop_entries(&mut module, &mut budget),
            copies < sites.len() - 1 && budget > 0
        );
        if budget == 0 {
            assert_eq!(arenas(&module), before);
        }
    }
}

#[test]
fn an_exhausted_entry_budget_does_not_mint_a_copy() {
    let PolymorphicLoop { module, .. } = polymorphic_loop(true, 0);
    declines_without_minting(module, 0);
}

#[test]
fn an_out_of_line_loop_does_not_mint_a_copy() {
    let PolymorphicLoop {
        mut module,
        loop_fn,
        ..
    } = polymorphic_loop(true, 0);
    module.keep_out_of_line(loop_fn);
    declines_without_minting(module, 1);
}

#[test]
fn an_escaping_loop_does_not_mint_a_copy() {
    let PolymorphicLoop {
        mut module,
        loop_fn,
        ..
    } = polymorphic_loop(true, 0);
    let entry = module.function(module.entry().unwrap()).unwrap().body;
    let Node::LetFun { body, .. } = module.node(entry).unwrap() else {
        unreachable!()
    };
    let next = *body;
    let held = module.add_value(None);
    let body = module.add_node(Node::LetValue {
        result: held,
        value: crate::ValueExpr::Tuple(vec![Atom::Fun(loop_fn)]),
        next,
    });
    let Node::LetFun { body: next, .. } = module.node_mut(entry).unwrap() else {
        unreachable!()
    };
    *next = body;
    declines_without_minting(module, 1);
}

#[test]
fn a_nontail_recursive_call_does_not_mint_a_copy() {
    let PolymorphicLoop {
        mut module,
        loop_fn,
        ..
    } = polymorphic_loop(true, 0);
    let definition = module.function(loop_fn).unwrap().clone();
    let resume = module.reserve_continuation();
    let result = module.add_value(None);
    let body = module.add_node(Node::ApplyCont(Edge {
        target: definition.return_cont,
        args: vec![Atom::Value(result)],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![result],
            body,
            terminates: false,
        },
    );
    for node in function_nodes(&module, loop_fn) {
        if let Some(Node::ApplyFun {
            callee: Callee::Known(target),
            return_to,
            ..
        }) = module.node_mut(node)
            && *target == loop_fn
        {
            *return_to = resume;
        }
    }
    let body = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: definition.body,
    });
    module[loop_fn].body = body;
    declines_without_minting(module, 1);
}

/// `owner(y) = walker(y)` with `walker(x) = walker(owner(x))`: a loop whose step calls back into the function around it, defined by `owner` where `defined_by_owner`, and by `main` beside `owner` otherwise.
fn calling_back(defined_by_owner: bool) -> (Module, FunctionId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let owner = module.reserve_function();
    let owner_return = module.reserve_continuation();
    let walker = module.reserve_function();
    let walker_return = module.reserve_continuation();

    let x = module.add_value(Some("x".into()));
    let r = module.add_value(Some("r".into()));
    let again = module.reserve_continuation();
    let recur = module.add_node(Node::ApplyFun {
        callee: Callee::Known(walker),
        args: vec![Atom::Value(r)],
        return_to: walker_return,
    });
    module.define_continuation(
        again,
        Continuation {
            lineage: None,
            debug_name: Some("again".into()),
            params: vec![r],
            body: recur,
            terminates: false,
        },
    );
    let call_owner = module.add_node(Node::ApplyFun {
        callee: Callee::Known(owner),
        args: vec![Atom::Value(x)],
        return_to: again,
    });
    let walker_body = module.add_node(Node::LetCont {
        continuations: vec![again],
        body: call_owner,
    });
    module.define_function(
        walker,
        Function {
            lineage: None,
            debug_name: Some("walker".into()),
            params: vec![x],
            return_cont: walker_return,
            body: walker_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let y = module.add_value(Some("y".into()));
    let call_walker = module.add_node(Node::ApplyFun {
        callee: Callee::Known(walker),
        args: vec![Atom::Value(y)],
        return_to: owner_return,
    });
    let owner_body = match defined_by_owner {
        true => module.add_node(Node::LetFun {
            functions: vec![walker],
            body: call_walker,
        }),
        false => call_walker,
    };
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

    let call_entry = module.add_node(Node::ApplyFun {
        callee: Callee::Known(owner),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        return_to: entry_return,
    });
    let functions = match defined_by_owner {
        true => vec![owner],
        false => vec![owner, walker],
    };
    let body = module.add_node(Node::LetFun {
        functions,
        body: call_entry,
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
    module.verify().unwrap();
    (module, walker)
}

/// A loop its caller defines is contified though its step calls back into the caller: it is the caller's loop, and the call back is the caller's own recursion.
#[test]
fn contifies_a_loop_its_caller_defines_though_its_step_calls_back() {
    let (mut module, walker) = calling_back(true);
    assert!(contify_calls(&mut module), "the loop is contified");
    module.verify().unwrap();
    assert!(
        module.function(walker).is_none(),
        "the loop is a continuation of the function defining it:\n{module}"
    );
}

/// And one another function defines stays a function: calling back into a caller that does not define it is a mutual recursion between two functions, which contification leaves as written.
#[test]
fn does_not_contify_a_function_calling_back_a_caller_that_does_not_define_it() {
    let (mut module, walker) = calling_back(false);
    contify_calls(&mut module);
    assert!(
        module.function(walker).is_some(),
        "the mutual recursion stays two functions:\n{module}"
    );
}

/// A continuation of one value, its body the node `body` makes of it.
fn taking_one(module: &mut Module, body: impl FnOnce(Atom) -> Node) -> ContinuationId {
    let value = module.add_value(None);
    let body = module.add_node(body(Atom::Value(value)));
    module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![value],
        body,
        terminates: false,
    })
}

/// Two states that go on in one another. `main` calls `outside(7)` and returns its answer, or, where `both`, hands it to `inside` by a call of its own. Each state returns its number at `0` and otherwise goes on in the other by a tail call, `inside`, where `waits`, by a call whose answer it then returns. `outside` is marked terminating, and `inside` where `marked`.
fn two_states(both: bool, waits: bool, marked: bool) -> (Module, [FunctionId; 2]) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let [outside, inside] = [(); 2].map(|()| module.reserve_function());
    for (this, next, name, waits, terminates) in [
        (outside, inside, "outside", false, true),
        (inside, outside, "inside", waits, marked),
    ] {
        let return_cont = module.reserve_continuation();
        let n = module.add_value(Some("n".into()));
        let waiting = waits.then(|| {
            taking_one(&mut module, |answer| {
                Node::ApplyCont(Edge {
                    target: return_cont,
                    args: vec![answer],
                })
            })
        });
        let mut going_on = module.add_node(Node::ApplyFun {
            callee: Callee::Known(next),
            args: vec![Atom::Value(n)],
            return_to: waiting.unwrap_or(return_cont),
        });
        if let Some(waiting) = waiting {
            going_on = module.add_node(Node::LetCont {
                continuations: vec![waiting],
                body: going_on,
            });
        }
        let again = module.add_continuation(Continuation {
            lineage: None,
            debug_name: None,
            params: vec![],
            body: going_on,
            terminates: false,
        });
        let test = module.add_node(Node::Switch {
            scrutinee: Atom::Value(n),
            cases: BTreeMap::from([(
                0,
                Edge {
                    target: return_cont,
                    args: vec![Atom::Value(n)],
                },
            )]),
            default: Some(Edge {
                target: again,
                args: vec![],
            }),
        });
        let body = module.add_node(Node::LetCont {
            continuations: vec![again],
            body: test,
        });
        module.define_function(
            this,
            Function {
                lineage: None,
                debug_name: Some(name.into()),
                params: vec![n],
                return_cont,
                body,
                droppable: Droppable::Never,
                terminates,
            },
        );
    }

    let second = both.then(|| {
        taking_one(&mut module, |answer| Node::ApplyFun {
            callee: Callee::Known(inside),
            args: vec![answer],
            return_to: entry_return,
        })
    });
    let mut body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(outside),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(7u32)))],
        return_to: second.unwrap_or(entry_return),
    });
    if let Some(second) = second {
        body = module.add_node(Node::LetCont {
            continuations: vec![second],
            body,
        });
    }
    let body = module.add_node(Node::LetFun {
        functions: vec![outside, inside],
        body,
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
    module.verify().unwrap();
    (module, [outside, inside])
}

/// Two states, one of them alone called from outside, are a loop of that one, and of its caller once it is contified in turn.
#[test]
fn two_states_entered_at_one_are_a_loop_of_it() {
    let (mut module, [outside, inside]) = two_states(false, false, true);

    assert!(contify_groups(&mut module));
    module.verify().unwrap();
    assert!(module.function(inside).is_none(), "{module}");
    assert!(module[outside].terminates);

    assert!(contify_calls(&mut module));
    module.verify().unwrap();
    assert!(module.function(outside).is_none(), "{module}");
}

/// Both stay functions where the second is called from outside too, and where one waits for what the other answers.
#[test]
fn two_states_entered_at_both_or_waiting_stay_functions() {
    for (both, waits) in [(true, false), (false, true)] {
        let (mut module, _) = two_states(both, waits, true);
        assert!(!contify_groups(&mut module), "{module}");
    }
}

/// A state without a termination leaves none to the one it moves into.
#[test]
fn a_state_without_a_termination_takes_the_groups() {
    let (mut module, [outside, _]) = two_states(false, false, false);
    assert!(contify_groups(&mut module));
    assert!(!module[outside].terminates);
}

/// `owner(y)` defines `step(n) = owner(n)` and calls it from the two arms of a switch on `y`: each a tail call where `both_tail`, and otherwise the first returning to a continuation of `owner`'s own, which hands its argument on to `owner`'s return.
fn stepped(both_tail: bool) -> (Module, FunctionId, [NodeId; 2]) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let owner = module.reserve_function();
    let owner_return = module.reserve_continuation();
    let step = module.reserve_function();
    let step_return = module.reserve_continuation();

    let n = module.add_value(Some("n".into()));
    let step_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(owner),
        args: vec![Atom::Value(n)],
        return_to: step_return,
    });
    module.define_function(
        step,
        Function {
            lineage: None,
            debug_name: Some("step".into()),
            params: vec![n],
            return_cont: step_return,
            body: step_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let y = module.add_value(Some("y".into()));
    let after = module.reserve_continuation();
    let handed = module.add_value(Some("handed".into()));
    let hand_on = module.add_node(Node::ApplyCont(Edge {
        target: owner_return,
        args: vec![Atom::Value(handed)],
    }));
    module.define_continuation(
        after,
        Continuation {
            lineage: None,
            debug_name: Some("after".into()),
            params: vec![handed],
            body: hand_on,
            terminates: false,
        },
    );
    let first = module.add_node(Node::ApplyFun {
        callee: Callee::Known(step),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        return_to: match both_tail {
            true => owner_return,
            false => after,
        },
    });
    let second = module.add_node(Node::ApplyFun {
        callee: Callee::Known(step),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        return_to: owner_return,
    });
    let (zero, other) = (module.reserve_continuation(), module.reserve_continuation());
    for (arm, body, name) in [(zero, first, "zero"), (other, second, "other")] {
        module.define_continuation(
            arm,
            Continuation {
                lineage: None,
                debug_name: Some(name.into()),
                params: vec![],
                body,
                terminates: false,
            },
        );
    }
    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(y),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: zero,
                args: vec![],
            },
        )]),
        default: Some(Edge {
            target: other,
            args: vec![],
        }),
    });
    let arms = module.add_node(Node::LetCont {
        continuations: vec![after, zero, other],
        body: switch,
    });
    let owner_body = module.add_node(Node::LetFun {
        functions: vec![step],
        body: arms,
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

    let call_entry = module.add_node(Node::ApplyFun {
        callee: Callee::Known(owner),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        return_to: entry_return,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![owner],
        body: call_entry,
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
    module.verify().unwrap();
    (module, step, [first, second])
}

/// A step its definer tail-calls from two sites returns to one place, the definer's own return, and is a continuation over what the definer binds it for: each site is a jump, and the call it makes back is the definer's own recursion.
#[test]
fn contifies_a_step_its_definer_tail_calls_from_two_sites() {
    let (mut module, step, sites) = stepped(true);

    assert!(contify_calls(&mut module), "the step is contified");

    module.verify().unwrap();
    assert!(
        module.function(step).is_none(),
        "the step is a continuation of the function defining it:\n{module}"
    );
    for site in sites {
        assert!(
            matches!(module.node(site), Some(Node::ApplyCont(_))),
            "each site is a jump:\n{module}"
        );
    }
}

/// And one whose sites return to two places stays a function: a site that returns into its definer's body is no tail call, and a continuation cannot return to both.
#[test]
fn does_not_contify_a_step_one_of_whose_sites_is_no_tail_call() {
    let (mut module, step, _) = stepped(false);

    contify_calls(&mut module);

    assert!(
        module.function(step).is_some(),
        "the step stays a function:\n{module}"
    );
}

/// `main` calls `walk(3)`, reads nothing of its answer and returns `0`. `walk(n)`, marked terminating where `marked`, returns `n` at `0` and otherwise goes on by a tail call: of itself, or, `through_step`, of `step`, a function it defines that no mark covers and that tail-calls `walk`.
fn walked(marked: bool, through_step: bool) -> (Module, FunctionId, FunctionId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();
    let walk = module.reserve_function();
    let walk_return = module.reserve_continuation();
    let step = module.reserve_function();
    let step_return = module.reserve_continuation();

    let n = module.add_value(Some("n".into()));
    let again = module.reserve_continuation();
    let going_on = module.add_node(Node::ApplyFun {
        callee: Callee::Known(if through_step { step } else { walk }),
        args: vec![Atom::Value(n)],
        return_to: walk_return,
    });
    module.define_continuation(
        again,
        Continuation {
            lineage: None,
            debug_name: Some("again".into()),
            params: vec![],
            body: going_on,
            terminates: false,
        },
    );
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
    let mut walk_body = module.add_node(Node::LetCont {
        continuations: vec![again],
        body: test,
    });
    if through_step {
        let m = module.add_value(Some("m".into()));
        let back = module.add_node(Node::ApplyFun {
            callee: Callee::Known(walk),
            args: vec![Atom::Value(m)],
            return_to: step_return,
        });
        module.define_function(
            step,
            Function {
                lineage: None,
                debug_name: Some("step".into()),
                params: vec![m],
                return_cont: step_return,
                body: back,
                droppable: Droppable::Never,
                terminates: false,
            },
        );
        walk_body = module.add_node(Node::LetFun {
            functions: vec![step],
            body: walk_body,
        });
    }
    module.define_function(
        walk,
        Function {
            lineage: None,
            debug_name: Some("walk".into()),
            params: vec![n],
            return_cont: walk_return,
            body: walk_body,
            droppable: Droppable::Never,
            terminates: marked,
        },
    );

    let answer = module.add_value(None);
    let resume_body = module.add_node(Node::ApplyCont(Edge {
        target: entry_return,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
    }));
    let resume = module.add_continuation(Continuation {
        lineage: None,
        debug_name: Some("resume".into()),
        params: vec![answer],
        body: resume_body,
        terminates: false,
    });
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(walk),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(3u32)))],
        return_to: resume,
    });
    let resumed = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![walk],
        body: resumed,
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
    (module, walk, step)
}

/// Whether the loop contification makes of [`walked`]'s `walk` is dropped, its answer unread.
fn drops_the_walk(marked: bool, through_step: bool) -> bool {
    let (mut module, walk, step) = walked(marked, through_step);
    while contify_calls(&mut module) {}
    assert!(
        module.function(walk).is_none() && module.function(step).is_none(),
        "both are continuations of `main`:\n{module}"
    );
    module.verify().unwrap();
    eliminate_dead_loops(&mut module)
}

/// A step without a termination that calls its definer back closes a cycle no verdict covers: contified into it, the step's body takes the definer's mark, so the loop stays, its answer unread.
#[test]
fn a_loop_an_unmarked_step_calls_back_keeps_no_termination() {
    assert!(!drops_the_walk(true, true));
}

/// The two controls: the same loop closed by its own tail call goes where it is marked, and stays where it is not.
#[test]
fn a_loop_closed_by_its_own_call_keeps_its_termination() {
    assert!(drops_the_walk(true, false));
    assert!(!drops_the_walk(false, false));
    assert!(!drops_the_walk(false, true));
}

/// A callee without a termination contified into its caller takes the caller's, though it calls nothing back by name, and through one contified between them in the same sweep: what it was handed may be the caller. The control is the same with every body marked, where the loop goes.
#[test]
fn a_callee_contified_without_a_termination_takes_its_callers() {
    for (marked, through) in [(false, false), (false, true), (true, false), (true, true)] {
        let (mut module, walk) = handing_itself(marked, through);
        assert!(contify_calls(&mut module));
        module.verify().unwrap();
        assert_eq!(
            module.function(walk).unwrap().terminates,
            marked,
            "{module}"
        );
        assert_eq!(drops_the_walk_handing_itself(&mut module, walk), marked);
    }
}

/// A copy of a loop without a termination, contified for a call past the first, takes the termination of the function that call stands in, and a copy of a marked one leaves it.
#[test]
fn a_loop_copied_for_an_entry_without_a_termination_takes_its_callers() {
    for marked in [false, true] {
        let (mut module, loop_function, _) = loop_called(2);
        let main = module.entry().unwrap();
        module[main].terminates = true;
        module[loop_function].terminates = marked;

        assert!(separate_loop_entries(&mut module, &mut 1));
        assert_eq!(module[main].terminates, marked);
    }
}
