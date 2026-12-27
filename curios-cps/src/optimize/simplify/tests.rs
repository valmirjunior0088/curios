//! Jump and call forwarding, atom rewriting, and the calls whose results nothing reads.

use {
    super::*,
    crate::{test_support::*, *},
    curios_num::{Natural, test_support::*},
    std::collections::{BTreeMap, BTreeSet},
};

#[test]
fn forwarding_composes_jump_arguments_instead_of_only_retargeting() {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let target = module.reserve_continuation();
    let target_left = module.add_value(Some("target left".into()));
    let target_right = module.add_value(Some("target right".into()));
    let target_body = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(target_right)],
    }));
    module.define_continuation(
        target,
        Continuation {
            lineage: None,
            debug_name: Some("target".into()),
            params: vec![target_left, target_right],
            body: target_body,
            terminates: false,
        },
    );
    let forwarding = module.reserve_continuation();
    let forwarded = module.add_value(Some("forwarded".into()));
    let forwarding_body = module.add_node(Node::ApplyCont(Edge {
        target,
        args: vec![
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
            Atom::Value(forwarded),
        ],
    }));
    module.define_continuation(
        forwarding,
        Continuation {
            lineage: None,
            debug_name: Some("forwarding".into()),
            params: vec![forwarded],
            body: forwarding_body,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyCont(Edge {
        target: forwarding,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(7u32)))],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![forwarding, target],
        body: call,
    });
    module.define_function(
        entry,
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
    module.set_entry(entry);

    assert!(forward_continuations(&mut module));
    assert!(matches!(
        module.node(call),
        Some(Node::ApplyCont(Edge { target: actual, args }))
            if *actual == target
                && args == &[
                    Atom::Literal(Literal::Nat(Natural::from(1u32))),
                    Atom::Literal(Literal::Nat(Natural::from(7u32))),
                ]
    ));
    module.verify().unwrap();
}

/// `main(a, b)`: `a` hands `0` to `join` or goes on to `b`, which hands it `0` or `1`; `join(r)` binds an arm for each and switches on `r`, as `a && b` is matched on. `reads` has the arm of `1` return `r` where it would return `1`, and `cases` is how many arms `join` tells apart, the second answering nothing where there is one.
fn conjunction(reads: bool, cases: u32) -> (Module, [NodeId; 2], [ContinuationId; 3]) {
    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let [a, b, r] = ["a", "b", "r"].map(|name| module.add_value(Some(name.into())));
    let nat = |value: u32| Atom::Literal(Literal::Nat(Natural::from(value)));
    let to = |target, args| Edge { target, args };
    let bound = |module: &mut Module, name: &str, params, body| {
        module.add_continuation(Continuation {
            lineage: None,
            debug_name: Some(name.into()),
            params,
            body,
            terminates: false,
        })
    };
    let answered = match reads {
        true => Atom::Value(r),
        false => nat(1),
    };
    let arms = [nat(0), answered].map(|answer| {
        let body = module.add_node(Node::ApplyCont(to(return_cont, vec![answer])));
        bound(&mut module, "arm", vec![], body)
    });
    let asks = module.add_node(Node::Switch {
        scrutinee: Atom::Value(r),
        cases: (0..cases)
            .zip(arms)
            .map(|(case, arm)| (case, to(arm, vec![])))
            .collect(),
        default: None,
    });
    let join_body = module.add_node(Node::LetCont {
        continuations: arms.to_vec(),
        body: asks,
    });
    let join = bound(&mut module, "join", vec![r], join_body);
    let second = module.add_node(Node::Switch {
        scrutinee: Atom::Value(b),
        cases: [(0, to(join, vec![nat(0)])), (1, to(join, vec![nat(1)]))].into(),
        default: None,
    });
    let on = bound(&mut module, "on", vec![], second);
    let first = module.add_node(Node::Switch {
        scrutinee: Atom::Value(a),
        cases: [(0, to(join, vec![nat(0)])), (1, to(on, vec![]))].into(),
        default: None,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![on, join],
        body: first,
    });
    let main = module.add_function(Function {
        lineage: None,
        debug_name: Some("main".into()),
        params: vec![a, b],
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates: false,
    });
    module.set_entry(main);
    module.verify().unwrap();

    (module, [first, second], [arms[0], arms[1], join])
}

/// Where the switch at `node` goes for `0` and for `1`.
fn targets(module: &Module, node: NodeId) -> [ContinuationId; 2] {
    let Some(Node::Switch { cases, .. }) = module.node(node) else {
        panic!("a switch");
    };
    [cases[&0].target, cases[&1].target]
}

/// A jump that hands a continuation the number its switch asks goes to the arm that number takes, which is bound where the jump is, and a second run finds nothing to do.
#[test]
fn a_jump_that_hands_a_switch_its_number_goes_to_the_arm() {
    let (mut module, [first, second], [no, yes, _]) = conjunction(false, 2);

    assert!(forward_continuations(&mut module));
    assert_eq!(targets(&module, first)[0], no);
    assert_eq!(targets(&module, second), [no, yes]);
    module.verify().unwrap();
    assert!(!forward_continuations(&mut module));
}

/// Each of a chain of switches that hands the next one its number goes to the arm the last of them takes, and so does the jump into the first, however long the chain is: in one walk where each link asks of the number, and in two where the links between only hand it on, since a switch is gone past once some jump hands it its number itself. The chain is as long as `tests::nesting` nests matches, each made on the one inside it: walked from every link anew, it takes minutes.
#[test]
fn a_chain_of_switches_that_know_their_numbers_is_walked_once() {
    for (asks_between, walks) in [(true, 1), (false, 2)] {
        a_chain_is_walked(asks_between, walks);
    }
}

fn a_chain_is_walked(asks_between: bool, walks: usize) {
    const LINKS: usize = 20_000;

    let mut module = Module::new();
    let return_cont = module.reserve_continuation();
    let nat = |value: u32| Atom::Literal(Literal::Nat(Natural::from(value)));
    let of = |name: &str, params, body| Continuation {
        lineage: None,
        debug_name: Some(name.into()),
        params,
        body,
        terminates: false,
    };
    let asking = |module: &mut Module, value, target: [ContinuationId; 2], numbers: bool| {
        let [zero, one] = [0, 1].map(|number| Edge {
            target: target[number as usize],
            args: numbers.then(|| nat(number)).into_iter().collect(),
        });
        module.add_node(Node::Switch {
            scrutinee: Atom::Value(value),
            cases: [(0, zero), (1, one)].into(),
            default: None,
        })
    };

    let arms = [0, 1].map(|answer| {
        let body = module.add_node(Node::ApplyCont(Edge {
            target: return_cont,
            args: vec![nat(answer)],
        }));
        module.add_continuation(of("arm", vec![], body))
    });
    let mut links = Vec::with_capacity(LINKS);
    let mut asks = Vec::with_capacity(LINKS);
    for _ in 0..LINKS {
        let asked = module.add_value(Some("asked".into()));
        let ask = match links.last() {
            Some(next) if asks_between => asking(&mut module, asked, [*next; 2], true),
            Some(next) => module.add_node(Node::ApplyCont(Edge {
                target: *next,
                args: vec![Atom::Value(asked)],
            })),
            None => asking(&mut module, asked, arms, false),
        };
        links.push(module.add_continuation(of("link", vec![asked], ask)));
        if asks_between || asks.is_empty() {
            asks.push(ask);
        }
    }
    let given = module.add_value(Some("given".into()));
    let first = asking(&mut module, given, [links[LINKS - 1]; 2], true);
    let body = module.add_node(Node::LetCont {
        continuations: arms.into_iter().chain(links).collect(),
        body: first,
    });
    let main = module.add_function(Function {
        lineage: None,
        debug_name: Some("main".into()),
        params: vec![given],
        return_cont,
        body,
        droppable: Droppable::Never,
        terminates: false,
    });
    module.set_entry(main);

    for _ in 0..walks {
        assert!(
            forward_continuations(&mut module),
            "links that ask of the number: {asks_between}"
        );
    }
    for ask in asks.into_iter().chain([first]) {
        assert_eq!(
            targets(&module, ask),
            arms,
            "links that ask of the number: {asks_between}"
        );
    }
}

/// And stays where it is where an arm reads what it hands, which going past the continuation would leave unbound.
#[test]
fn a_jump_to_a_switch_whose_arm_reads_the_number_stays() {
    let (mut module, [first, second], [.., join]) = conjunction(true, 2);

    assert!(!forward_continuations(&mut module));
    assert_eq!(targets(&module, first)[0], join);
    assert_eq!(targets(&module, second), [join, join]);
}

/// What one side of a join hands it: a construction of the family it switches on, with this tag; one of another family; or what the entry was handed.
#[derive(Clone, Copy)]
enum Handed {
    Tagged(u32),
    Foreign,
    Given,
}

/// [`tagged_join`], its two sides handing the join `sides`, with the switch on what it is handed and the arms of `0` and `1`.
fn dispatching(sides: [Handed; 2]) -> (Module, NodeId, [ContinuationId; 2]) {
    let (mut module, _, first, second, given) = tagged_join();
    let foreign = tagged_family(&mut module, "foreign");
    for (jump, side) in [first, second].into_iter().zip(sides) {
        let Some(Node::ApplyCont(Edge { args, .. })) = module.node(jump) else {
            panic!("a jump to the join");
        };
        let handed = args[0].clone();
        let built = module
            .live_nodes()
            .find_map(|(id, node)| match node {
                Node::LetValue { result, .. } if handed == Atom::Value(*result) => Some(id),
                _ => None,
            })
            .expect("each side builds what it hands");
        if let Handed::Given = side {
            let Some(Node::ApplyCont(Edge { args, .. })) = module.node_mut(jump) else {
                panic!("a jump to the join");
            };
            *args = vec![Atom::Value(given)];
            continue;
        }
        let Some(Node::LetValue {
            value: ValueExpr::Row(row, fields),
            ..
        }) = module.node_mut(built)
        else {
            panic!("each side builds a row");
        };
        match side {
            Handed::Tagged(tag) => {
                fields[0] = Atom::Literal(Literal::Nat(Natural::from(tag)));
            }
            _ => *row = foreign,
        }
    }
    module.verify().unwrap();

    let (switch, arms) = module
        .live_nodes()
        .find_map(|(id, node)| match node {
            Node::Switch {
                cases,
                default: None,
                ..
            } => Some((id, [cases[&0].target, cases[&1].target])),
            _ => None,
        })
        .expect("the join switches on the tag");

    (module, switch, arms)
}

/// A match keeps the arms of the constructors something builds: both stay where both reach it, one is jumped to where it alone does, and where nothing of the family arrives no run does. What the entry is handed was built out of sight, and may be any.
#[test]
fn a_switch_on_a_tag_keeps_the_cases_something_builds() {
    use Handed::{Foreign, Given, Tagged};

    for sides in [[Tagged(0), Tagged(1)], [Given, Tagged(1)]] {
        let (mut module, ..) = dispatching(sides);
        assert!(!prune_switches(&mut module), "{module}");
    }

    for (sides, taken) in [
        ([Tagged(0), Tagged(0)], 0),
        ([Tagged(1), Tagged(1)], 1),
        ([Foreign, Tagged(1)], 1),
    ] {
        let (mut module, switch, arms) = dispatching(sides);
        assert!(prune_switches(&mut module));
        assert!(
            matches!(module.node(switch), Some(Node::ApplyCont(edge)) if edge.target == arms[taken]),
            "{module}"
        );
        module.verify().unwrap();
        assert!(!prune_switches(&mut module));
    }

    let (mut module, switch, _) = dispatching([Foreign, Foreign]);
    assert!(prune_switches(&mut module));
    assert!(matches!(module.node(switch), Some(Node::Unreachable)));
    module.verify().unwrap();
}

/// A default answers the numbers no case names: it stays where one of them arrives, goes where none does, and is jumped to where nothing else does.
#[test]
fn a_default_stays_for_a_number_no_case_names() {
    for (tags, jumped, kept) in [
        ([0, 0], Some(0), None),
        ([5, 5], Some(1), None),
        ([0, 5], None, Some((vec![0], true))),
        ([0, 1], None, Some((vec![0, 1], false))),
    ] {
        let (mut module, switch, arms) = dispatching(tags.map(Handed::Tagged));
        let Some(Node::Switch { cases, default, .. }) = module.node_mut(switch) else {
            panic!("the join switches on the tag");
        };
        *default = cases.get(&1).cloned();

        assert!(prune_switches(&mut module));
        match (module.node(switch), jumped, kept) {
            (Some(Node::ApplyCont(edge)), Some(arm), _) => assert_eq!(edge.target, arms[arm]),
            (Some(Node::Switch { cases, default, .. }), _, Some((named, falls))) => {
                assert_eq!(cases.keys().copied().collect::<Vec<_>>(), named);
                assert_eq!(default.is_some(), falls);
            }
            _ => panic!("{tags:?}: {module}"),
        }
        module.verify().unwrap();
    }
}

/// A chooser bound inside another gives its arms up with it whichever of the two was minted first, as a join is before the function contified around it.
#[test]
fn a_chooser_bound_inside_another_keeps_its_arms() {
    for inside_first in [true, false] {
        let mut module = Module::new();
        let return_cont = module.reserve_continuation();
        let [a, b, r, o] = ["a", "b", "r", "o"].map(|name| module.add_value(Some(name.into())));
        let nat = |value: u32| Atom::Literal(Literal::Nat(Natural::from(value)));
        let to = |target, args| Edge { target, args };
        let [first, second] = [(); 2].map(|()| module.reserve_continuation());
        let [inner, outer] = match inside_first {
            true => [first, second],
            false => [second, first],
        };
        let of = |name: &str, params, body| Continuation {
            lineage: None,
            debug_name: Some(name.into()),
            params,
            body,
            terminates: false,
        };
        let asking = |module: &mut Module, value, zero, one| {
            module.add_node(Node::Switch {
                scrutinee: Atom::Value(value),
                cases: [(0, zero), (1, one)].into(),
                default: None,
            })
        };

        let [no, yes] = [0, 1].map(|answer| {
            let body = module.add_node(Node::ApplyCont(to(return_cont, vec![nat(answer)])));
            module.add_continuation(of("arm", vec![], body))
        });
        let asks = asking(&mut module, r, to(no, vec![]), to(yes, vec![]));
        let inner_body = module.add_node(Node::LetCont {
            continuations: vec![no, yes],
            body: asks,
        });
        module.define_continuation(inner, of("inner", vec![r], inner_body));
        let on_b = asking(
            &mut module,
            b,
            to(inner, vec![nat(0)]),
            to(inner, vec![nat(1)]),
        );
        let on = module.add_continuation(of("on", vec![], on_b));
        let asks = asking(&mut module, o, to(inner, vec![nat(0)]), to(on, vec![]));
        let outer_body = module.add_node(Node::LetCont {
            continuations: vec![inner, on],
            body: asks,
        });
        module.define_continuation(outer, of("outer", vec![o], outer_body));
        let on_a = asking(
            &mut module,
            a,
            to(outer, vec![nat(0)]),
            to(outer, vec![nat(1)]),
        );
        let body = module.add_node(Node::LetCont {
            continuations: vec![outer],
            body: on_a,
        });
        let main = module.add_function(Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![a, b],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        });
        module.set_entry(main);
        module.verify().unwrap();

        assert!(forward_continuations(&mut module));
        module.verify().unwrap();
        assert_eq!(targets(&module, on_a), [no, on], "{inside_first}");
        assert_eq!(targets(&module, on_b), [no, yes], "{inside_first}");
        assert!(!forward_continuations(&mut module));
    }
}

/// A number no arm answers is left to its switch, and the runs settle over it all the same.
#[test]
fn a_jump_with_a_number_no_arm_answers_is_left_to_the_switch() {
    let (mut module, [_, second], [no, _, join]) = conjunction(false, 1);

    assert!(forward_continuations(&mut module));
    assert_eq!(targets(&module, second), [no, join]);
    assert!(!forward_continuations(&mut module));
}

/// A NaN literal riding a jump must not keep `forward_continuations` reporting a change on every round: `thread_edge` compares the edge it rebuilt against the edge it read, and under IEEE equality on a float literal a NaN is unequal to itself, so an untouched edge would read as rewritten and the fixpoint would run to its backstop. `Literal::Flt` is bitwise, and this pins the consequence — the second call over a settled module reports nothing.
#[test]
fn forwarding_a_nan_literal_settles_in_one_round() {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let target = module.reserve_continuation();
    let received = module.add_value(Some("received".into()));
    let target_body = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(received)],
    }));
    module.define_continuation(
        target,
        Continuation {
            lineage: None,
            debug_name: Some("target".into()),
            params: vec![received],
            body: target_body,
            terminates: false,
        },
    );
    let forwarding = module.reserve_continuation();
    let forwarded = module.add_value(Some("forwarded".into()));
    let forwarding_body = module.add_node(Node::ApplyCont(Edge {
        target,
        args: vec![Atom::Value(forwarded)],
    }));
    module.define_continuation(
        forwarding,
        Continuation {
            lineage: None,
            debug_name: Some("forwarding".into()),
            params: vec![forwarded],
            body: forwarding_body,
            terminates: false,
        },
    );
    let nan = Atom::Literal(Literal::Flt(floating(f64::NAN)));
    let call = module.add_node(Node::ApplyCont(Edge {
        target: forwarding,
        args: vec![nan.clone()],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![forwarding, target],
        body: call,
    });
    module.define_function(
        entry,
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
    module.set_entry(entry);

    assert!(forward_continuations(&mut module));
    assert!(matches!(
        module.node(call),
        Some(Node::ApplyCont(Edge { target: actual, args }))
            if *actual == target && args == std::slice::from_ref(&nan)
    ));
    assert!(
        !forward_continuations(&mut module),
        "a settled module must report no change"
    );
    module.verify().unwrap();
}

#[test]
fn rewrite_atoms_remaps_and_devirtualizes_a_closure_callee() {
    // The closure callee holds its target in a value that `visit_atoms_mut` never reaches. A forwarded value must follow (else the callee dangles when the original value is deleted), and a known function devirtualizes.
    let mut module = Module::new();
    let ret = module.reserve_continuation();
    let old = module.add_value(Some("old".into()));
    let new = module.add_value(Some("new".into()));
    let target = module.reserve_function();

    let value_call = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(old),
        args: vec![],
        return_to: ret,
    });
    assert!(rewrite_atoms(
        &mut module,
        &BTreeMap::from([(old, Atom::Value(new))]),
    ));
    assert!(
        matches!(module.node(value_call), Some(Node::ApplyFun { callee: Callee::Closure(v), .. }) if *v == new),
        "a forwarded value keeps the closure callee pointing at a live value"
    );

    let fun_call = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(new),
        args: vec![],
        return_to: ret,
    });
    assert!(rewrite_atoms(
        &mut module,
        &BTreeMap::from([(new, Atom::Fun(target))]),
    ));
    assert!(
        matches!(module.node(fun_call), Some(Node::ApplyFun { callee: Callee::Known(f), .. }) if *f == target),
        "a known function devirtualizes the closure call"
    );
}

/// A value that decides a result's type leaves a closure applied both ways, and a copy specialized to one arm keeps the other arm's application: a closure known to be a function of two parameters, forced as a thunk. No run arrives there, and a known call would misstate what the callee takes to every pass that reads it.
#[test]
fn a_closure_call_of_a_function_of_another_arity_is_unreachable() {
    let mut module = Module::new();
    let ret = module.reserve_continuation();
    let closure = module.add_value(Some("closure".into()));
    let first = module.add_value(Some("first".into()));
    let second = module.add_value(Some("second".into()));
    let target = module.reserve_function();
    let target_return = module.reserve_continuation();
    let body = module.add_node(Node::ApplyCont(Edge {
        target: target_return,
        args: vec![Atom::Value(first)],
    }));
    module.define_function(
        target,
        Function {
            lineage: None,
            debug_name: Some("target".into()),
            params: vec![first, second],
            return_cont: target_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let forced = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(closure),
        args: vec![],
        return_to: ret,
    });

    assert!(rewrite_atoms(
        &mut module,
        &BTreeMap::from([(closure, Atom::Fun(target))]),
    ));
    assert!(
        matches!(module.node(forced), Some(Node::Unreachable)),
        "a call no run arrives at is left as one"
    );
}

/// A join whose body calls the function its jump hands it, with the jump's other argument as the call's, and the one jump into it — handing over the known function `arm`, or, when `known` is false, a closure the entry holds in its parameter. Answers the jump, `arm` and the entry's return continuation.
fn calling_join(known: bool) -> (Module, NodeId, FunctionId, ContinuationId) {
    let mut module = Module::new();
    let entry = module.reserve_function();
    let entry_return = module.reserve_continuation();

    let arm = module.reserve_function();
    let arm_return = module.reserve_continuation();
    let arm_param = module.add_value(Some("arm argument".into()));
    let arm_body = module.add_node(Node::ApplyCont(Edge {
        target: arm_return,
        args: vec![Atom::Value(arm_param)],
    }));
    module.define_function(
        arm,
        Function {
            lineage: None,
            debug_name: Some("arm".into()),
            params: vec![arm_param],
            return_cont: arm_return,
            body: arm_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let join = module.reserve_continuation();
    let join_callee = module.add_value(Some("join callee".into()));
    let join_argument = module.add_value(Some("join argument".into()));
    let join_body = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(join_callee),
        args: vec![Atom::Value(join_argument)],
        return_to: entry_return,
    });
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: Some("join".into()),
            params: vec![join_callee, join_argument],
            body: join_body,
            terminates: false,
        },
    );

    let (entry_params, handed) = match known {
        true => (vec![], Atom::Fun(arm)),
        false => {
            let closure = module.add_value(Some("closure".into()));

            (vec![closure], Atom::Value(closure))
        }
    };
    let jump = module.add_node(Node::ApplyCont(Edge {
        target: join,
        args: vec![handed, Atom::Literal(Literal::Nat(Natural::from(7u32)))],
    }));
    let conts = module.add_node(Node::LetCont {
        continuations: vec![join],
        body: jump,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![arm],
        body: conts,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: entry_params,
            return_cont: entry_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);

    (module, jump, arm, entry_return)
}

/// The shape a convoy leaves once its evidence is erased: each arm jumps its function to a join that only calls it. The call is made at the jump instead, with the jump's other argument standing for the join's parameter and the join's return continuation kept, so the function has a known caller that inlining can consume.
#[test]
fn a_known_function_jumped_to_a_join_that_calls_it_is_called_at_the_jump() {
    let (mut module, jump, arm, entry_return) = calling_join(true);

    assert!(forward_calls(&mut module));
    assert!(matches!(
        module.node(jump),
        Some(Node::ApplyFun { callee: Callee::Known(callee), args, return_to })
            if *callee == arm
                && *return_to == entry_return
                && args == &[Atom::Literal(Literal::Nat(Natural::from(7u32)))]
    ));
    module.verify().unwrap();
}

/// A callee still held in a value gains nothing from moving: the call would stay indirect, and the node would only be copied into every jump.
#[test]
fn a_closure_value_jumped_to_a_join_that_calls_it_stays_a_jump() {
    let (mut module, jump, _, _) = calling_join(false);

    assert!(!forward_calls(&mut module));
    assert!(matches!(module.node(jump), Some(Node::ApplyCont(_))));
    module.verify().unwrap();
}

/// A call returning `width` results; only `read` reaches the entry's return sentinel.
fn returning_call(
    width: usize,
    read: Option<usize>,
) -> (Module, NodeId, FunctionId, ContinuationId) {
    let mut module = Module::new();
    let main = module.reserve_function();
    let callee = module.reserve_function();
    let callee_return = module.reserve_continuation();
    let callee_body = module.add_node(Node::ApplyCont(Edge {
        target: callee_return,
        args: (0..width)
            .map(|index| Atom::Literal(Literal::Nat(Natural::from(index as u32))))
            .collect(),
    }));
    module.define_function(
        callee,
        Function {
            lineage: None,
            debug_name: Some("callee".into()),
            params: vec![],
            return_cont: callee_return,
            body: callee_body,
            droppable: Droppable::ALWAYS,
            terminates: false,
        },
    );
    let main_return = module.reserve_continuation();
    let resume = module.reserve_continuation();
    let params: Vec<_> = (0..width).map(|_| module.add_value(None)).collect();
    let resume_body = module.add_node(Node::ApplyCont(Edge {
        target: main_return,
        args: vec![read.map_or_else(
            || Atom::Literal(Literal::Nat(Natural::from(0u32))),
            |index| Atom::Value(params[index]),
        )],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params,
            body: resume_body,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(callee),
        args: vec![],
        return_to: resume,
    });
    let resuming = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![callee],
        body: resuming,
    });
    module.define_function(
        main,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    module.verify().unwrap();
    (module, call, callee, resume)
}

#[test]
fn dead_calls_jump_to_the_resume_with_unused_result_padding() {
    let (mut module, call, _, resume) = returning_call(1, None);
    assert!(eliminate_dead_calls(&mut module));
    assert!(matches!(
        module.node(call),
        Some(Node::ApplyCont(Edge { target, args }))
            if *target == resume && args == &vec![Atom::Filler]
    ));
    module.verify().unwrap();
    assert!(!eliminate_dead_calls(&mut module));
}

#[test]
fn dead_calls_pad_every_result_of_a_split_return() {
    let (mut module, call, _, resume) = returning_call(2, None);
    assert!(eliminate_dead_calls(&mut module));
    assert!(matches!(
        module.node(call),
        Some(Node::ApplyCont(Edge { target, args }))
            if *target == resume && args == &vec![Atom::Filler; 2]
    ));
    module.verify().unwrap();
}

#[test]
fn dead_calls_keep_a_call_whose_result_is_read() {
    let (mut module, call, _, _) = returning_call(1, Some(0));
    assert!(!eliminate_dead_calls(&mut module));
    assert!(matches!(module.node(call), Some(Node::ApplyFun { .. })));
    module.verify().unwrap();
}

#[test]
fn dead_calls_keep_a_call_when_only_its_second_result_is_read() {
    let (mut module, call, _, _) = returning_call(2, Some(1));
    assert!(!eliminate_dead_calls(&mut module));
    assert!(matches!(module.node(call), Some(Node::ApplyFun { .. })));
    module.verify().unwrap();
}

#[test]
fn dead_calls_require_the_callees_proof_of_omission() {
    let (mut module, call, callee, _) = returning_call(1, None);
    module[callee].droppable = Droppable::Never;
    assert!(!eliminate_dead_calls(&mut module));
    assert!(matches!(module.node(call), Some(Node::ApplyFun { .. })));
    module.verify().unwrap();
}

#[test]
fn dead_calls_keep_tail_calls() {
    let (mut module, call, callee, _) = returning_call(1, None);
    let return_to = module
        .function(module.entry().unwrap())
        .unwrap()
        .return_cont;
    module.set_node(
        call,
        Node::ApplyFun {
            callee: Callee::Known(callee),
            args: vec![],
            return_to,
        },
    );
    module.verify().unwrap();
    assert!(!eliminate_dead_calls(&mut module));
    module.verify().unwrap();
}

#[test]
fn dead_calls_keep_unknown_closure_calls() {
    let (mut module, call, _, resume) = returning_call(1, None);
    let closure = module.add_value(None);
    let main = module.entry().unwrap();
    module[main].params.push(closure);
    module.set_node(
        call,
        Node::ApplyFun {
            callee: Callee::Closure(closure),
            args: vec![],
            return_to: resume,
        },
    );
    module.verify().unwrap();
    assert!(!eliminate_dead_calls(&mut module));
    module.verify().unwrap();
}

/// `main` calls `fold(stepper)` and reads nothing it returns; `fold(f) = f(0)` names what a call must hand it — its parameter `f` where `names_its_parameter`, and otherwise `x`, a value no call of it hands — and `stepper(x) = x` is droppable as `stepper` says.
fn handing(stepper: Droppable, names_its_parameter: bool) -> (Module, NodeId, FunctionId, ValueId) {
    let mut module = Module::new();
    let stepping = module.reserve_function();
    let stepping_return = module.reserve_continuation();
    let x = module.add_value(Some("x".into()));
    let stepping_body = module.add_node(Node::ApplyCont(Edge {
        target: stepping_return,
        args: vec![Atom::Value(x)],
    }));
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

    let fold = module.reserve_function();
    let fold_return = module.reserve_continuation();
    let f = module.add_value(Some("f".into()));
    let fold_body = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(f),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        return_to: fold_return,
    });
    let named = match names_its_parameter {
        true => f,
        false => x,
    };
    module.define_function(
        fold,
        Function {
            lineage: None,
            debug_name: Some("fold".into()),
            params: vec![f],
            return_cont: fold_return,
            body: fold_body,
            droppable: Droppable::Given(BTreeSet::from([named])),
            terminates: false,
        },
    );

    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let resume = module.reserve_continuation();
    let unread = module.add_value(None);
    let resume_body = module.add_node(Node::ApplyCont(Edge {
        target: main_return,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params: vec![unread],
            body: resume_body,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(fold),
        args: vec![Atom::Fun(stepping)],
        return_to: resume,
    });
    let resuming = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![stepping, fold],
        body: resuming,
    });
    module.define_function(
        main,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    module.verify().unwrap();
    (module, call, stepping, named)
}

/// A call of a function droppable given its parameter goes where it hands that parameter a function droppable at every call, and stays where it hands one that is not. A value named that is no parameter of the callee is one no call hands, so the call stays whatever it hands.
#[test]
fn dead_calls_go_by_what_they_hand() {
    for (stepper, names_its_parameter, goes) in [
        (Droppable::ALWAYS, true, true),
        (Droppable::Never, true, false),
        (Droppable::ALWAYS, false, false),
    ] {
        let (mut module, call, ..) = handing(stepper.clone(), names_its_parameter);
        assert_eq!(
            eliminate_dead_calls(&mut module),
            goes,
            "{stepper:?}, names its parameter: {names_its_parameter}"
        );
        assert_eq!(matches!(module.node(call), Some(Node::ApplyCont(_))), goes);
        module.verify().unwrap();
    }
}

/// What a round knows of a value reaches the claims naming it: `fold`'s claim names a value no call of it hands, so its call stays, until the round knows that value for a function droppable at every call, and then the call goes.
#[test]
fn a_claim_follows_what_the_round_knows_of_what_it_names() {
    let (mut module, call, stepping, named) = handing(Droppable::ALWAYS, false);
    assert!(!eliminate_dead_calls(&mut module));
    rewrite_atoms(&mut module, &BTreeMap::from([(named, Atom::Fun(stepping))]));
    assert!(eliminate_dead_calls(&mut module));
    assert!(matches!(module.node(call), Some(Node::ApplyCont(_))));
}

/// A loop `main` enters once, its answer unread: each round tests its count and goes out to `exit`, which reads nothing it is handed, or round again, first calling the closure `main` was handed where `calling`; the loop is marked terminating where `terminates`. The entry's jump into the loop and the exit are what each test reads.
fn a_loop(terminates: bool, calling: bool) -> (Module, NodeId, ContinuationId) {
    let mut module = Module::new();
    let zero = || Atom::Literal(Literal::Nat(Natural::from(0u32)));
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let handed = module.add_value(None);
    let exit = module.reserve_continuation();
    let looped = module.reserve_continuation();
    let round = module.reserve_continuation();
    let count = module.add_value(None);
    let answer = module.add_value(None);

    let exit_body = module.add_node(Node::ApplyCont(Edge {
        target: main_return,
        args: vec![zero()],
    }));
    module.define_continuation(
        exit,
        Continuation {
            lineage: None,
            debug_name: Some("exit".into()),
            params: vec![answer],
            body: exit_body,
            terminates: false,
        },
    );
    let round_body = match calling {
        true => {
            let back = module.reserve_continuation();
            let result = module.add_value(None);
            let back_body = module.add_node(Node::ApplyCont(Edge {
                target: looped,
                args: vec![Atom::Value(result)],
            }));
            module.define_continuation(
                back,
                Continuation {
                    lineage: None,
                    debug_name: Some("back".into()),
                    params: vec![result],
                    body: back_body,
                    terminates: false,
                },
            );
            let call = module.add_node(Node::ApplyFun {
                callee: Callee::Closure(handed),
                args: vec![Atom::Value(count)],
                return_to: back,
            });
            module.add_node(Node::LetCont {
                continuations: vec![back],
                body: call,
            })
        }
        false => module.add_node(Node::ApplyCont(Edge {
            target: looped,
            args: vec![zero()],
        })),
    };
    module.define_continuation(
        round,
        Continuation {
            lineage: None,
            debug_name: Some("round".into()),
            params: vec![],
            body: round_body,
            terminates: false,
        },
    );
    let test = module.add_node(Node::Switch {
        scrutinee: Atom::Value(count),
        cases: BTreeMap::from([(
            0,
            Edge {
                target: exit,
                args: vec![Atom::Value(count)],
            },
        )]),
        default: Some(Edge {
            target: round,
            args: vec![],
        }),
    });
    let loop_body = module.add_node(Node::LetCont {
        continuations: vec![round],
        body: test,
    });
    module.define_continuation(
        looped,
        Continuation {
            lineage: None,
            debug_name: Some("walk".into()),
            params: vec![count],
            body: loop_body,
            terminates,
        },
    );
    let entering = module.add_node(Node::ApplyCont(Edge {
        target: looped,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(3u32)))],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![exit, looped],
        body: entering,
    });
    module.define_function(
        main,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![handed],
            return_cont: main_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    module.verify().unwrap();
    (module, entering, exit)
}

/// `main(n)` enters `walk`, a loop marked terminating whose answer nothing reads, inside which `step`, a loop no mark covers, enters `inner`, a loop marked terminating, and resumes at `inner`'s exit, `resumed`, which rounds `step` again or leaves `walk`: `step`'s cycle passes through `inner`, entering it and resuming at its exit, and closes by `step`'s own back edge.
fn a_partial_loop_through_a_total_one() -> (Module, NodeId, ContinuationId) {
    let mut module = Module::new();
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let n = module.add_value(None);
    let [exit, walk, step, inner, inner_again, resumed, step_again] =
        [(); 7].map(|()| module.reserve_continuation());
    let jump = |module: &mut Module, target: ContinuationId| {
        module.add_node(Node::ApplyCont(Edge {
            target,
            args: vec![],
        }))
    };
    let test = |module: &mut Module, zero: ContinuationId, other: ContinuationId| {
        module.add_node(Node::Switch {
            scrutinee: Atom::Value(n),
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
        })
    };
    let bound = |module: &mut Module, continuations: Vec<ContinuationId>, body: NodeId| {
        module.add_node(Node::LetCont {
            continuations,
            body,
        })
    };
    let define = |module: &mut Module,
                  continuation: ContinuationId,
                  name: &str,
                  body: NodeId,
                  terminates: bool| {
        module.define_continuation(
            continuation,
            Continuation {
                lineage: None,
                debug_name: Some(name.into()),
                params: vec![],
                body,
                terminates,
            },
        );
    };

    let exit_body = module.add_node(Node::ApplyCont(Edge {
        target: main_return,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
    }));
    define(&mut module, exit, "exit", exit_body, false);
    let body = jump(&mut module, inner);
    define(&mut module, inner_again, "inner_again", body, false);
    let tested = test(&mut module, inner_again, resumed);
    let body = bound(&mut module, vec![inner_again], tested);
    define(&mut module, inner, "inner", body, true);
    let body = jump(&mut module, step);
    define(&mut module, step_again, "step_again", body, false);
    let tested = test(&mut module, step_again, exit);
    let body = bound(&mut module, vec![step_again], tested);
    define(&mut module, resumed, "resumed", body, false);
    let entering = jump(&mut module, inner);
    let body = bound(&mut module, vec![inner, resumed], entering);
    define(&mut module, step, "step", body, false);
    let entering = jump(&mut module, step);
    let body = bound(&mut module, vec![step], entering);
    define(&mut module, walk, "walk", body, true);
    let entering_walk = jump(&mut module, walk);
    let body = bound(&mut module, vec![exit, walk], entering_walk);
    module.define_function(
        main,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![n],
            return_cont: main_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    module.verify().unwrap();
    (module, entering_walk, walk)
}

/// A loop marked terminating stays, its answer unread, where a loop inside it that no mark covers cycles through a marked one, entering it and resuming at its exit: the cycle is the unmarked loop's, closed by its own back edge, which no termination covers. The marked loop inside, which observes nothing either, is the one the pass drops.
#[test]
fn a_dead_loop_whose_partial_loop_cycles_through_a_total_one_stays() {
    let (mut module, entering_walk, walk) = a_partial_loop_through_a_total_one();
    eliminate_dead_loops(&mut module);
    assert!(matches!(
        module.node(entering_walk),
        Some(Node::ApplyCont(Edge { target, .. })) if *target == walk
    ));
    module.verify().unwrap();
}

/// A loop marked terminating whose answer nothing reads and whose body observes nothing is entered no more: the jump into it goes to its exit, padded to the exit's arity, and the module still verifies.
#[test]
fn a_dead_loop_marked_terminating_is_entered_no_more() {
    let (mut module, entering, exit) = a_loop(true, false);
    assert!(eliminate_dead_loops(&mut module));
    assert!(matches!(
        module.node(entering),
        Some(Node::ApplyCont(Edge { target, args })) if *target == exit && args == &vec![Atom::Filler]
    ));
    module.verify().unwrap();
}

/// A loop no termination marks stays, its answer unread: only the checkers' verdict says it ends.
#[test]
fn a_dead_loop_no_termination_marks_stays() {
    let (mut module, _, _) = a_loop(false, false);
    assert!(!eliminate_dead_loops(&mut module));
}

/// A loop marked terminating that calls a closure stays, its answer unread: the closure may be any function, so the round may observe what it does.
#[test]
fn a_dead_loop_calling_a_closure_stays() {
    let (mut module, _, _) = a_loop(true, true);
    assert!(!eliminate_dead_loops(&mut module));
}

/// Work handed only to a parameter nothing reads goes, and the call hands a filler in its place: `f(p, q)` hands itself `(p)` and `(q)` and returns `q`, so the first pair is taken out and the second, which `f` returns, stays. A second run finds nothing.
#[test]
fn work_nothing_reads_is_taken_out_and_its_name_filled() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let f = module.reserve_function();
    let (p, q) = (module.add_value(None), module.add_value(None));
    let (unread, read, answer) = (
        module.add_value(None),
        module.add_value(None),
        module.add_value(None),
    );
    let returned = module.reserve_continuation();
    let resume = module.reserve_continuation();
    let answered = module.add_node(Node::ApplyCont(Edge {
        target: returned,
        args: vec![Atom::Value(q)],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![answer],
            body: answered,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(f),
        args: vec![Atom::Value(unread), Atom::Value(read)],
        return_to: resume,
    });
    let resuming = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let reading = module.add_node(Node::LetValue {
        result: read,
        value: ValueExpr::Tuple(vec![Atom::Value(q)]),
        next: resuming,
    });
    let body = module.add_node(Node::LetValue {
        result: unread,
        value: ValueExpr::Tuple(vec![Atom::Value(p)]),
        next: reading,
    });
    module.define_function(
        f,
        Function {
            lineage: None,
            debug_name: Some("f".into()),
            params: vec![p, q],
            return_cont: returned,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let main_return = module.reserve_continuation();
    let number = |n: u32| Atom::Literal(Literal::Nat(Natural::from(n)));
    let entering = module.add_node(Node::ApplyFun {
        callee: Callee::Known(f),
        args: vec![number(1), number(2)],
        return_to: main_return,
    });
    let entry = module.add_node(Node::LetFun {
        functions: vec![f],
        body: entering,
    });
    module.define_function(
        main,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body: entry,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    module.verify().unwrap();

    assert!(eliminate_dead_bindings(&mut module));
    assert!(module.node(body).is_none() && module.value(unread).is_none());
    assert_eq!(module.function(f).unwrap().body, reading);
    assert!(matches!(
        module.node(call),
        Some(Node::ApplyFun { args, .. }) if args == &[Atom::Filler, Atom::Value(read)]
    ));
    module.verify().unwrap();
    assert!(!eliminate_dead_bindings(&mut module));
}
