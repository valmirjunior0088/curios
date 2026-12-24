use {
    super::*,
    crate::{test_support::*, *},
    curios_num::Natural,
    std::collections::{BTreeMap, BTreeSet},
};

/// How the caller of a class member uses what it hands back.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Use {
    /// Applied at arity one, right where it arrives — what the transform absorbs.
    Applied,
    /// Kept, so the closure is a value and the member is inadmissible.
    Stored,
    /// Applied at arity one where it arrives, and applied again inside a function defined below that application — a use no walk that stops at the `LetFun` sees.
    Captured,
    /// Applied at arity one where it arrives, and kept in a tuple below that application — one visible application beside a use that is not one.
    AppliedAndStored,
    /// Not called from outside the class at all, so nothing observes a width for it directly.
    Unobserved,
}

/// A two-member tail-forwarding chain: `forwarder` returns whatever `leader` returns, by tail-calling it.
///
/// Each member also has its own non-tail caller, so each is observable on its own and the class is a *decision* rather than the only reading available. `use_of` says how each caller treats what it receives, which is what lets one member disagree with the other.
fn chain(leader_use: Use, forwarder_use: Use) -> (Module, FunctionId, FunctionId) {
    let mut module = Module::default();

    // The closure both members hand back: it takes the argument the callers apply.
    let step_param = module.add_value(Some("s".into()));
    let step = module.reserve_function();
    let step_sentinel = module.reserve_continuation();
    let step_body = module.add_node(Node::ApplyCont(Edge {
        target: step_sentinel,
        args: vec![Atom::Value(step_param)],
    }));
    module.define_function(
        step,
        Function {
            lineage: None,
            debug_name: Some("step".into()),
            params: vec![step_param],
            return_cont: step_sentinel,
            body: step_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let leader_param = module.add_value(Some("n".into()));
    let leader = module.reserve_function();
    let leader_sentinel = module.reserve_continuation();
    let returns = module.add_node(Node::ApplyCont(Edge {
        target: leader_sentinel,
        args: vec![Atom::Fun(step)],
    }));
    let leader_body = module.add_node(Node::LetFun {
        functions: vec![step],
        body: returns,
    });
    module.define_function(
        leader,
        Function {
            lineage: None,
            debug_name: Some("leader".into()),
            params: vec![leader_param],
            return_cont: leader_sentinel,
            body: leader_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    // The forwarding edge: a tail call, which is what puts the two in one class.
    let forwarder_param = module.add_value(Some("n".into()));
    let forwarder = module.reserve_function();
    let forwarder_sentinel = module.reserve_continuation();
    let forwarder_body = module.add_node(Node::ApplyFun {
        callee: Callee::Known(leader),
        args: vec![Atom::Value(forwarder_param)],
        return_to: forwarder_sentinel,
    });
    module.define_function(
        forwarder,
        Function {
            lineage: None,
            debug_name: Some("forwarder".into()),
            params: vec![forwarder_param],
            return_cont: forwarder_sentinel,
            body: forwarder_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    // One entry calling both, each through its own resume, so the two observations are independent.
    let entry = module.reserve_function();
    let entry_sentinel = module.reserve_continuation();
    let argument = module.add_value(Some("argument".into()));

    let caller = |module: &mut Module, callee: FunctionId, use_of: Use, next: NodeId| {
        let received = module.add_value(Some("received".into()));
        let resume = module.reserve_continuation();
        let mut bound = vec![resume];
        let body = match use_of {
            Use::Applied => {
                // The application resumes past the call, which is the shape `Resume::Retarget` is written for.
                let ignored = module.add_value(Some("ignored".into()));
                let after = module.add_continuation(Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![ignored],
                    body: next,
                    terminates: false,
                });
                bound.push(after);
                module.add_node(Node::ApplyFun {
                    callee: Callee::Closure(received),
                    args: vec![Atom::Value(argument)],
                    return_to: after,
                })
            }
            Use::Captured => {
                // The visible half is `Applied`'s shape exactly; the hidden half is a nested function that applies the closure again and escapes into a tuple, so it is neither dead nor inlined away.
                let ignored = module.add_value(Some("ignored".into()));
                let nested = module.reserve_function();
                let nested_sentinel = module.reserve_continuation();
                let nested_body = module.add_node(Node::ApplyFun {
                    callee: Callee::Closure(received),
                    args: vec![Atom::Value(argument)],
                    return_to: nested_sentinel,
                });
                module.define_function(
                    nested,
                    Function {
                        lineage: None,
                        debug_name: Some("nested".into()),
                        params: vec![],
                        return_cont: nested_sentinel,
                        body: nested_body,
                        droppable: Droppable::Never,
                        terminates: false,
                    },
                );
                let kept = module.add_value(Some("kept".into()));
                let keep = module.add_node(Node::LetValue {
                    result: kept,
                    value: ValueExpr::Tuple(vec![Atom::Fun(nested)]),
                    next,
                });
                let define = module.add_node(Node::LetFun {
                    functions: vec![nested],
                    body: keep,
                });
                // Bound inside the resume rather than beside it, since the nested function names the resume's parameter — the `LetCont`-then-site shape `Resume::Jump` is written for.
                let after = module.add_continuation(Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![ignored],
                    body: define,
                    terminates: false,
                });
                let apply = module.add_node(Node::ApplyFun {
                    callee: Callee::Closure(received),
                    args: vec![Atom::Value(argument)],
                    return_to: after,
                });
                module.add_node(Node::LetCont {
                    continuations: vec![after],
                    body: apply,
                })
            }
            Use::AppliedAndStored => {
                let ignored = module.add_value(Some("ignored".into()));
                let kept = module.add_value(Some("kept".into()));
                let keep = module.add_node(Node::LetValue {
                    result: kept,
                    value: ValueExpr::Tuple(vec![Atom::Value(received)]),
                    next,
                });
                let after = module.add_continuation(Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![ignored],
                    body: keep,
                    terminates: false,
                });
                let apply = module.add_node(Node::ApplyFun {
                    callee: Callee::Closure(received),
                    args: vec![Atom::Value(argument)],
                    return_to: after,
                });
                module.add_node(Node::LetCont {
                    continuations: vec![after],
                    body: apply,
                })
            }
            Use::Unobserved => unreachable!("an unobserved member is given no caller at all"),
            // A tuple field is a use the lattice cannot call an application, which is exactly what makes the member inadmissible.
            Use::Stored => {
                let kept = module.add_value(Some("kept".into()));
                module.add_node(Node::LetValue {
                    result: kept,
                    value: ValueExpr::Tuple(vec![Atom::Value(received)]),
                    next,
                })
            }
        };
        module.define_continuation(
            resume,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![received],
                body,
                terminates: false,
            },
        );
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Known(callee),
            args: vec![Atom::Value(argument)],
            return_to: resume,
        });
        module.add_node(Node::LetCont {
            continuations: bound,
            body: call,
        })
    };

    let done = module.add_node(Node::ApplyCont(Edge {
        target: entry_sentinel,
        args: vec![Atom::Value(argument)],
    }));
    let second = match forwarder_use {
        Use::Unobserved => done,
        use_of => caller(&mut module, forwarder, use_of, done),
    };
    let first = match leader_use {
        Use::Unobserved => second,
        use_of => caller(&mut module, leader, use_of, second),
    };
    let bound = module.add_node(Node::LetValue {
        result: argument,
        value: ValueExpr::Literal(Literal::Nat(Natural::from(1u32))),
        next: first,
    });
    // Both members are introduced here, or a `Known` call to either names a function out of scope.
    let entry_body = module.add_node(Node::LetFun {
        functions: vec![leader, forwarder],
        body: bound,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("entry".into()),
            params: vec![],
            return_cont: entry_sentinel,
            body: entry_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);

    // A hand-built module is worth nothing if it is not the module the pass would see, and the scoping rule above is exactly what a `define_function` without a binder gets wrong silently.
    module.verify().expect("the fixture is valid CPS");
    (module, leader, forwarder)
}

/// How many parameters each member gained.
fn widths(module: &Module, leader: FunctionId, forwarder: FunctionId) -> (usize, usize) {
    (
        module.function(leader).unwrap().params.len(),
        module.function(forwarder).unwrap().params.len(),
    )
}

/// Two members joined by tail-forwarding are rewritten as one unit.
///
/// This is what the class is for: tail-forwarding means the two return through one another, so uncurrying one without the other would leave a caller passing an argument its callee never grew a parameter for.
#[test]
fn a_tail_forwarded_chain_is_uncurried_together() {
    let (mut module, leader, forwarder) = chain(Use::Applied, Use::Applied);
    assert_eq!(widths(&module, leader, forwarder), (1, 1));

    let admissible = verdicts(&module);
    assert_eq!(
        (admissible.get(&leader), admissible.get(&forwarder)),
        (Some(&Some(1)), Some(&Some(1))),
        "both members are admissible at width one",
    );
    assert!(uncurry_returns(&mut module), "the class is admissible");
    assert_eq!(
        widths(&module, leader, forwarder),
        (2, 2),
        "both members take the absorbed argument, not just the one the caller named",
    );
    module.verify().expect("the rewrite leaves valid CPS");
}

/// A member claimed droppable for building the closure it returns gives the claim up once uncurried: a call of it now applies that closure too, whose effects the claim never stated, so a call whose answer goes unread would drop them, as it dropped `/std/Channel/changed`'s wake of a waiter.
#[test]
fn an_uncurried_member_is_droppable_at_no_call() {
    let (mut module, leader, forwarder) = chain(Use::Applied, Use::Applied);
    for member in [leader, forwarder] {
        module[member].droppable = Droppable::ALWAYS;
    }
    assert!(uncurry_returns(&mut module), "the class is admissible");
    for member in [leader, forwarder] {
        assert_eq!(module.function(member).unwrap().droppable, Droppable::Never);
    }
}

/// A member claimed to return at every call keeps the claim where the closure it returned has it too, and gives it up where that closure has none: a call of it now runs that closure.
#[test]
fn an_uncurried_member_is_known_to_return_where_its_closure_is() {
    for returns in [false, true] {
        let (mut module, leader, forwarder) = chain(Use::Applied, Use::Applied);
        let step = module
            .function_ids()
            .find(|&id| module[id].debug_name.as_deref() == Some("step"))
            .expect("the closure both members hand back");
        module[step].terminates = returns;
        for member in [leader, forwarder] {
            module[member].terminates = true;
        }
        assert!(uncurry_returns(&mut module), "the class is admissible");
        for member in [leader, forwarder] {
            assert_eq!(module[member].terminates, returns);
        }
    }
}

/// A member nothing calls from outside the class takes its width from the class, and is rewritten with it.
///
/// This is what "propagate the decision across tail-forwarding" has to mean. Tail-forwarding makes the members return through one another, so the class shares one stream of returned closures; a member with no caller of its own contributes no reading of that stream and contradicts none, and requiring it to be observed independently would decline a chain for a reason that is not one. `state_monad`'s `{/loop, /loop/2}` escapes that only because each of the two happens to have a caller.
///
/// What such a member is *not* excused is [`super::rewritable`], which its inherited width says nothing about.
#[test]
fn a_member_observed_only_through_forwarding_takes_the_class_width() {
    for (label, uses) in [
        ("nothing calls the leader", (Use::Unobserved, Use::Applied)),
        (
            "nothing calls the forwarder",
            (Use::Applied, Use::Unobserved),
        ),
    ] {
        let (mut module, leader, forwarder) = chain(uses.0, uses.1);
        let unobserved = match uses.0 {
            Use::Unobserved => leader,
            _ => forwarder,
        };
        // The mechanism, not just the outcome: no width is observed for this member, and it is rewritten regardless.
        assert!(
            !verdicts(&module).contains_key(&unobserved),
            "{label}: no width is observed for it",
        );
        assert!(
            uncurry_returns(&mut module),
            "{label}: the class is admissible",
        );
        assert_eq!(
            widths(&module, leader, forwarder),
            (2, 2),
            "{label}: and both members take the absorbed argument",
        );
        module.verify().expect("the rewrite leaves valid CPS");
    }
}

/// And one member that cannot be uncurried leaves the whole class alone, whichever end of the chain it sits at.
#[test]
fn a_chain_declines_when_either_member_cannot() {
    for (label, uses) in [
        (
            "the forwarder's caller keeps it",
            (Use::Applied, Use::Stored),
        ),
        ("the leader's caller keeps it", (Use::Stored, Use::Applied)),
    ] {
        let (mut module, leader, forwarder) = chain(uses.0, uses.1);
        let kept = match uses.0 {
            Use::Stored => leader,
            _ => forwarder,
        };
        assert_eq!(
            verdicts(&module).get(&kept),
            Some(&None),
            "{label}: the member is inadmissible, which is not the same as unobserved",
        );
        assert!(
            !uncurry_returns(&mut module),
            "{label}: so the class declines"
        );
        assert_eq!(
            widths(&module, leader, forwarder),
            (1, 1),
            "{label}: and the admissible member is left alone with it",
        );
    }
}

/// A closure the caller applies once and also captures in a function defined below the application is a value that outlives the site, and the member is inadmissible — at either end of the chain, since the class path plans the declined member on its class-mate's width and has to see the hidden application too.
///
/// An admission walk that stopped at the `LetFun` would see one application and admit the site, and the nested function would go on applying the absorbed answer.
#[test]
fn a_closure_captured_by_a_nested_function_declines_uncurrying() {
    for (label, uses) in [
        (
            "the leader's caller captures it",
            (Use::Captured, Use::Applied),
        ),
        (
            "the forwarder's caller captures it",
            (Use::Applied, Use::Captured),
        ),
    ] {
        let (mut module, leader, forwarder) = chain(uses.0, uses.1);
        let captured = match uses.0 {
            Use::Captured => leader,
            _ => forwarder,
        };
        assert_eq!(
            verdicts(&module).get(&captured),
            Some(&None),
            "{label}: the capture is a use the site cannot absorb",
        );
        assert!(
            !uncurry_returns(&mut module),
            "{label}: so the class declines"
        );
        assert_eq!(
            widths(&module, leader, forwarder),
            (1, 1),
            "{label}: and neither member is rewritten",
        );
    }
}

/// A caller that applies the closure once and also keeps it is inadmissible, and its class-mate's observed width must not overrule that.
///
/// Admission and planning consume one judgment, [`super::admit_site`], so the member's refusal reaches the plan: a plan with a list of its own, asked to plan the class on the class-mate's width, would count one application site and rewrite the member, and the tuple holding the closure would hold the applied answer.
#[test]
fn a_closure_applied_and_also_kept_declines_the_class() {
    for (label, uses) in [
        (
            "the leader's caller keeps it",
            (Use::AppliedAndStored, Use::Applied),
        ),
        (
            "the forwarder's caller keeps it",
            (Use::Applied, Use::AppliedAndStored),
        ),
    ] {
        let (mut module, leader, forwarder) = chain(uses.0, uses.1);
        let kept = match uses.0 {
            Use::AppliedAndStored => leader,
            _ => forwarder,
        };
        assert_eq!(
            verdicts(&module).get(&kept),
            Some(&None),
            "{label}: one visible application does not make the closure's other use disappear",
        );
        assert!(
            !uncurry_returns(&mut module),
            "{label}: so the class declines"
        );
        assert_eq!(
            widths(&module, leader, forwarder),
            (1, 1),
            "{label}: and neither member is rewritten",
        );
    }
}

/// The returned closure is applied — but behind a forwarding jump, in a join point the resume hands it to. The interprocedural demand lattice reads that as `Applied`; this transform moves the application it finds in the resume itself, so admission must recompute the sole-local-application fact syntactically and decline here.
#[test]
fn a_forwarded_application_declines_uncurrying() {
    let mut module = Module::default();

    let inner_param = module.add_value(Some("inner/param".into()));
    let inner = module.reserve_function();
    let inner_ret = module.reserve_continuation();
    let inner_exit = module.add_node(halt_zero());
    module.define_function(
        inner,
        Function {
            lineage: None,
            debug_name: Some("inner".into()),
            params: vec![inner_param],
            return_cont: inner_ret,
            body: inner_exit,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let produced_param = module.add_value(Some("producer/param".into()));
    let producer = module.reserve_function();
    let producer_ret = module.reserve_continuation();
    let producer_body = module.add_node(Node::ApplyCont(Edge {
        target: producer_ret,
        args: vec![Atom::Fun(inner)],
    }));
    module.define_function(
        producer,
        Function {
            lineage: None,
            debug_name: Some("producer".into()),
            params: vec![produced_param],
            return_cont: producer_ret,
            body: producer_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let argument = module.add_value(Some("caller/argument".into()));
    let caller = module.reserve_function();
    let caller_ret = module.reserve_continuation();
    let received = module.add_value(Some("resume/closure".into()));
    let forwarded = module.add_value(Some("join/closure".into()));
    let resume = module.reserve_continuation();
    let join = module.reserve_continuation();

    let apply = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(forwarded),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        return_to: caller_ret,
    });
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: Some("join".into()),
            params: vec![forwarded],
            body: apply,
            terminates: false,
        },
    );
    let forward = module.add_node(Node::ApplyCont(Edge {
        target: join,
        args: vec![Atom::Value(received)],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params: vec![received],
            body: forward,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(producer),
        args: vec![Atom::Value(argument)],
        return_to: resume,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![join, resume],
        body: call,
    });
    module.define_function(
        caller,
        Function {
            lineage: None,
            debug_name: Some("caller".into()),
            params: vec![argument],
            return_cont: caller_ret,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(caller);

    assert_eq!(
        verdicts(&module).get(&producer),
        Some(&None),
        "an application behind a forwarding jump is not one the transform can move",
    );
}

/// What else enters the continuation a caller of `producer` resumes at, beside that call.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Beside {
    /// Nothing: the call is the only entry.
    Nothing,
    /// A second call to `producer`, which the rewrite reaches as it reaches the first.
    Producer,
    /// A call to `second`, a function of another class that also returns a closure.
    Second,
    /// A jump carrying a closure of its own, which no rewrite reaches.
    Jump,
}

/// A unary function, `name`, whose body halts.
fn unary(module: &mut Module, name: &str) -> FunctionId {
    let param = module.add_value(Some(format!("{name}/param")));
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let body = module.add_node(halt_zero());
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![param],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    function
}

/// A unary function, `name`, that returns `returned` as a closure.
fn returning(module: &mut Module, name: &str, returned: FunctionId) -> FunctionId {
    let param = module.add_value(Some(format!("{name}/param")));
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let body = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Fun(returned)],
    }));
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![param],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    function
}

/// A caller of `producer` whose resume applies the closure below a `LetCont`, so the rewrite keeps the resume and rewrites it — the shape a `match` choosing a parser lowers to — with `beside` entering it too, on the other arm of a switch.
fn shared_resume(beside: Beside) -> (Module, FunctionId) {
    let mut module = Module::default();
    let inner = unary(&mut module, "inner");
    let other = unary(&mut module, "other");
    let producer = returning(&mut module, "producer", inner);
    let second = returning(&mut module, "second", other);

    let argument = module.add_value(Some("caller/argument".into()));
    let caller = module.reserve_function();
    let caller_ret = module.reserve_continuation();

    let received = module.add_value(Some("resume/closure".into()));
    let resume = module.reserve_continuation();
    let spare = module.reserve_continuation();
    let spare_body = module.add_node(halt_zero());
    module.define_continuation(
        spare,
        Continuation {
            lineage: None,
            debug_name: Some("spare".into()),
            params: vec![],
            body: spare_body,
            terminates: false,
        },
    );
    let apply = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(received),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        return_to: caller_ret,
    });
    let resume_body = module.add_node(Node::LetCont {
        continuations: vec![spare],
        body: apply,
    });
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params: vec![received],
            body: resume_body,
            terminates: false,
        },
    );

    let call_into_resume = |module: &mut Module, callee: FunctionId, name: &str| {
        let continuation = module.reserve_continuation();
        let body = module.add_node(Node::ApplyFun {
            callee: Callee::Known(callee),
            args: vec![Atom::Value(argument)],
            return_to: resume,
        });
        module.define_continuation(
            continuation,
            Continuation {
                lineage: None,
                debug_name: Some(name.into()),
                params: vec![],
                body,
                terminates: false,
            },
        );
        continuation
    };
    let first = call_into_resume(&mut module, producer, "first");
    let mut continuations = vec![resume, first];
    let other_edge = match beside {
        Beside::Nothing => None,
        Beside::Producer | Beside::Second => {
            let callee = match beside {
                Beside::Producer => producer,
                _ => second,
            };
            let continuation = call_into_resume(&mut module, callee, "beside");
            continuations.push(continuation);
            Some(Edge {
                target: continuation,
                args: vec![],
            })
        }
        Beside::Jump => Some(Edge {
            target: resume,
            args: vec![Atom::Fun(other)],
        }),
    };
    let first_edge = Edge {
        target: first,
        args: vec![],
    };
    let dispatch = module.add_node(match other_edge {
        None => Node::ApplyCont(first_edge),
        Some(edge) => Node::Switch {
            scrutinee: Atom::Value(argument),
            cases: [(0, edge)].into(),
            default: Some(first_edge),
        },
    });
    let conts = module.add_node(Node::LetCont {
        continuations,
        body: dispatch,
    });
    // Every function the caller names is introduced here, or a `Known` call to one names a function out of scope.
    let body = module.add_node(Node::LetFun {
        functions: vec![inner, other, producer, second],
        body: conts,
    });
    module.define_function(
        caller,
        Function {
            lineage: None,
            debug_name: Some("caller".into()),
            params: vec![argument],
            return_cont: caller_ret,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(caller);

    module.verify().expect("the fixture is valid CPS");
    (module, producer)
}

/// A kept resume is rewritten for everything that enters it, so a jump carrying a closure of its own into the same continuation — a `match` handing one parser in by a call and another by a jump — declines the site: the rewritten resume would read the jumped closure as an answer. With the call as its only entry, the same site is admitted.
#[test]
fn a_resume_a_closure_is_jumped_into_declines_uncurrying() {
    let (module, producer) = shared_resume(Beside::Jump);
    assert_eq!(verdicts(&module).get(&producer), Some(&None));

    let (module, producer) = shared_resume(Beside::Nothing);
    assert_eq!(verdicts(&module).get(&producer), Some(&Some(1)));
}

/// A kept resume shared with a call to another class declines both classes, since rewriting either would leave the other's call handing it a closure; shared between two calls to one function, it is rewritten once for both.
#[test]
fn a_resume_shared_with_another_class_declines_uncurrying() {
    let (mut module, _) = shared_resume(Beside::Second);
    assert!(!uncurry_returns(&mut module));

    let (mut module, _) = shared_resume(Beside::Producer);
    assert!(uncurry_returns(&mut module));
    module.verify().expect("the rewrite leaves valid CPS");
}

fn verdicts(module: &Module) -> BTreeMap<FunctionId, Option<usize>> {
    let calls = analyze_calls(module);
    let entries = continuation_entries(module);
    let observations = entries
        .keys()
        .copied()
        .map(|resume| (resume, admit_site(module, &entries, resume)))
        .collect();
    uncurryable(module, &calls, &observations)
}

#[test]
fn independent_tail_classes_advance_in_one_invocation() {
    let (mut module, leader, forwarder) = chain(Use::Applied, Use::Applied);
    let entry = module.entry().unwrap();
    let calls = analyze_calls(&module);
    let site = calls.call_sites[&forwarder]
        .iter()
        .map(|site| site.id)
        .find(|id| calls.node_owners[id] == entry)
        .unwrap();
    let plan = CopyPlan::functions(&module, BTreeSet::from([leader, forwarder]));
    let copies = copy_bodies(&mut module, plan).functions;
    let copied_leader = copies[&leader];
    let copied_forwarder = copies[&forwarder];
    let anchor = module.function(entry).unwrap().body;
    let Node::LetFun { functions, .. } = module.node_mut(anchor).unwrap() else {
        unreachable!()
    };
    functions.extend([copied_leader, copied_forwarder]);
    let Node::ApplyFun { callee, .. } = module.node_mut(site).unwrap() else {
        unreachable!()
    };
    *callee = Callee::Known(copied_forwarder);
    module.verify().unwrap();
    assert!(uncurry_returns(&mut module));
    for member in [leader, forwarder, copied_leader, copied_forwarder] {
        assert_eq!(module.function(member).unwrap().params.len(), 2);
    }
    module.verify().unwrap();
}

#[test]
fn a_new_tail_edge_defers_a_class_until_its_new_members_can_agree() {
    let (mut module, leader, forwarder) = chain(Use::Unobserved, Use::Applied);
    let Node::LetFun { ref functions, .. } =
        *module.node(module.function(leader).unwrap().body).unwrap()
    else {
        unreachable!()
    };
    let step = functions[0];
    let final_step = unary(&mut module, "final step");
    let body = module.function(step).unwrap().body;
    let Node::ApplyCont(edge) = module.node_mut(body).unwrap() else {
        unreachable!()
    };
    edge.args = vec![Atom::Fun(final_step)];
    let scope = module.add_node(Node::LetFun {
        functions: vec![final_step],
        body,
    });
    module[step].body = scope;
    let definition = module.function(forwarder).unwrap();
    let body = definition.body;
    let param = definition.params[0];
    let ret = definition.return_cont;
    let held = module.add_value(None);
    let apply = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(held),
        args: vec![Atom::Value(param)],
        return_to: ret,
    });
    let resume = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![held],
        body: apply,
        terminates: false,
    });
    let Node::ApplyFun { return_to, .. } = module.node_mut(body).unwrap() else {
        unreachable!()
    };
    *return_to = resume;
    let scope = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body,
    });
    module[forwarder].body = scope;
    module.verify().unwrap();
    assert!(uncurry_returns(&mut module));
    assert_eq!(widths(&module, leader, forwarder), (2, 1));
    module.verify().unwrap();
    // As the optimizer's round closes: the retarget leaves the resume it bypassed bound and dead, and its call through the closure to the forwarder's sentinel is no way the forwarder still returns.
    prune_unreachable(&mut module);
    assert!(uncurry_returns(&mut module));
    assert_eq!(widths(&module, leader, forwarder), (3, 2));
    module.verify().unwrap();
}

/// What a two-armed producer's second arm returns: a function reference, as its first arm does; the same reference on the switch's own edge, with no jump between; or whatever a closure it was handed returns, by tail-calling it.
#[derive(Clone, Copy)]
enum Arm {
    Function,
    OnTheEdge,
    ThroughClosure,
}

/// `producer(n, through) = match n | 0 => inner | _ => <arm>`, and a caller applying what it hands back once: the shape a monadic `match` lowers to, one arm returning `Parse/pure`'s closure and the other building its action through a dictionary's `bind` and tail-calling it.
fn two_armed(arm: Arm) -> (Module, FunctionId) {
    let mut module = Module::default();
    let inner = unary(&mut module, "inner");
    let other = unary(&mut module, "other");

    let n = module.add_value(Some("producer/n".into()));
    let through = module.add_value(Some("producer/through".into()));
    let producer = module.reserve_function();
    let producer_ret = module.reserve_continuation();
    let first = module.reserve_continuation();
    let first_body = module.add_node(Node::ApplyCont(Edge {
        target: producer_ret,
        args: vec![Atom::Fun(inner)],
    }));
    module.define_continuation(
        first,
        Continuation {
            lineage: None,
            debug_name: Some("first".into()),
            params: vec![],
            body: first_body,
            terminates: false,
        },
    );
    let second = module.reserve_continuation();
    let second_body = module.add_node(match arm {
        Arm::Function | Arm::OnTheEdge => Node::ApplyCont(Edge {
            target: producer_ret,
            args: vec![Atom::Fun(other)],
        }),
        Arm::ThroughClosure => Node::ApplyFun {
            callee: Callee::Closure(through),
            args: vec![Atom::Value(n)],
            return_to: producer_ret,
        },
    });
    module.define_continuation(
        second,
        Continuation {
            lineage: None,
            debug_name: Some("second".into()),
            params: vec![],
            body: second_body,
            terminates: false,
        },
    );
    let dispatch = module.add_node(Node::Switch {
        scrutinee: Atom::Value(n),
        cases: [(
            0,
            Edge {
                target: first,
                args: vec![],
            },
        )]
        .into(),
        default: Some(match arm {
            Arm::OnTheEdge => Edge {
                target: producer_ret,
                args: vec![Atom::Fun(other)],
            },
            Arm::Function | Arm::ThroughClosure => Edge {
                target: second,
                args: vec![],
            },
        }),
    });
    let producer_body = module.add_node(Node::LetCont {
        continuations: vec![first, second],
        body: dispatch,
    });
    module.define_function(
        producer,
        Function {
            lineage: None,
            debug_name: Some("producer".into()),
            params: vec![n, through],
            return_cont: producer_ret,
            body: producer_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let argument = module.add_value(Some("caller/argument".into()));
    let caller = module.reserve_function();
    let caller_ret = module.reserve_continuation();
    let received = module.add_value(Some("resume/closure".into()));
    let resume = module.reserve_continuation();
    let apply = module.add_node(Node::ApplyFun {
        callee: Callee::Closure(received),
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        return_to: caller_ret,
    });
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params: vec![received],
            body: apply,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(producer),
        args: vec![Atom::Value(argument), Atom::Fun(other)],
        return_to: resume,
    });
    let conts = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    // Every function the caller names is introduced here, or a `Known` call to one names a function out of scope.
    let body = module.add_node(Node::LetFun {
        functions: vec![inner, other, producer],
        body: conts,
    });
    module.define_function(
        caller,
        Function {
            lineage: None,
            debug_name: Some("caller".into()),
            params: vec![argument],
            return_cont: caller_ret,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(caller);

    module.verify().expect("the fixture is valid CPS");
    (module, producer)
}

/// A member one of whose arms returns by tail-calling a closure forwards whatever that closure returns, which the rewrite cannot apply, so it declines: rewritten, the arm would hand back the closure its callers no longer apply, as `/std/Flt/grammar/exponent_after`'s `some` arm did beneath `Parse`'s `chain` until the read of the `Result` it was meant to return trapped. With a function reference on both arms, the same producer is rewritten.
#[test]
fn a_member_returning_through_a_closure_declines_uncurrying() {
    let (mut module, producer) = two_armed(Arm::ThroughClosure);
    assert!(
        !uncurry_returns(&mut module),
        "an arm the rewrite cannot reach declines the class"
    );
    assert_eq!(module.function(producer).unwrap().params.len(), 2);

    let (mut module, producer) = two_armed(Arm::Function);
    assert!(uncurry_returns(&mut module), "both arms return a function");
    assert_eq!(module.function(producer).unwrap().params.len(), 3);
    module.verify().expect("the rewrite leaves valid CPS");
}

/// A function reference on a switch's own edge to the return is one the rewrite leaves there, so the member declines: rewritten, that arm would hand its callers a function they no longer apply. The same reference returned by a jump the arm makes is rewritten.
#[test]
fn a_member_whose_switch_returns_a_function_on_its_own_edge_declines_uncurrying() {
    let (mut module, producer) = two_armed(Arm::OnTheEdge);
    assert!(
        !uncurry_returns(&mut module),
        "the switch's edge is no jump the rewrite turns into a call"
    );
    assert_eq!(module.function(producer).unwrap().params.len(), 2);

    let (mut module, producer) = two_armed(Arm::Function);
    assert!(uncurry_returns(&mut module), "both arms return by a jump");
    assert_eq!(module.function(producer).unwrap().params.len(), 3);
    module.verify().expect("the rewrite leaves valid CPS");
}
