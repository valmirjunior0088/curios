use {
    super::*,
    crate::{test_support::*, *},
    curios_num::Natural,
};

/// Lower `source` at the representation decided over it, as the emitter does.
fn lowered(source: &curios_cps::Module) -> MachineModule {
    lower(
        source,
        &curios_cps::representation(source).results,
        source.entry_suspension(),
    )
}

#[test]
fn return_sentinel_becomes_machine_return_without_a_block() {
    let mut source = curios_cps::Module::new();
    let function = source.reserve_function();
    let return_cont = source.reserve_continuation();
    let body = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: return_cont,
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(7u32),
        ))],
    }));
    source.define_function(
        function,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(function);

    let machine = lowered(&source);
    let function = &machine.functions[&function];
    assert_eq!(function.blocks.len(), 1);
    let MachineTerminator::Return(operands) = &function.blocks[&function.entry].terminator else {
        panic!("the entry block returns")
    };
    assert!(matches!(
        operands.as_slice(),
        [MachineArg::Operand(MachineOperand::Literal(curios_cps::Literal::Nat(value)))] if *value == Natural::from(7u32)
    ));
}

/// A switch may branch straight to the function's return, which has no body: each such edge lands in a block of its own, nested under the switch's, that returns what the edge hands it.
#[test]
fn a_switch_edge_to_the_return_lands_in_a_block_that_returns() {
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let main_return = source.reserve_continuation();
    let pick = source.reserve_function();
    let pick_return = source.reserve_continuation();
    let x = source.add_value(Some("x".into()));
    let seven = curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::from(7u32)));
    let switch = source.add_node(curios_cps::Node::Switch {
        scrutinee: curios_cps::Atom::Value(x),
        cases: BTreeMap::from([(
            0,
            curios_cps::Edge {
                target: pick_return,
                args: vec![seven],
            },
        )]),
        default: Some(curios_cps::Edge {
            target: pick_return,
            args: vec![curios_cps::Atom::Value(x)],
        }),
    });
    source.define_function(
        pick,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("pick".into()),
            params: vec![x],
            return_cont: pick_return,
            body: switch,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    let picked = source.add_value(Some("picked".into()));
    let exit = source.add_node(halt(vec![curios_cps::Atom::Value(picked)]));
    let done = source.add_continuation(curios_cps::Continuation {
        lineage: None,
        debug_name: Some("done".into()),
        params: vec![picked],
        body: exit,
        terminates: false,
    });
    let call = source.add_node(curios_cps::Node::ApplyFun {
        callee: curios_cps::Callee::Known(pick),
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(1u32),
        ))],
        return_to: done,
    });
    let scope = source.add_node(curios_cps::Node::LetCont {
        continuations: vec![done],
        body: call,
    });
    let body = source.add_node(curios_cps::Node::LetFun {
        functions: vec![pick],
        body: scope,
    });
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);
    source.verify().unwrap();

    let machine = lowered(&source);
    machine.verify().unwrap();
    let function = &machine.functions[&pick];
    let MachineTerminator::Switch { cases, default, .. } =
        &function.blocks[&function.entry].terminator
    else {
        panic!("pick's entry block switches")
    };
    let returned = |edge: &MachineEdge| match &function.blocks[&edge.target].terminator {
        MachineTerminator::Return(operands) => operands.clone(),
        terminator => {
            panic!("a branch to the return lands in a block that returns, not {terminator:?}")
        }
    };
    assert!(matches!(
        returned(&cases[&0]).as_slice(),
        [MachineArg::Operand(MachineOperand::Literal(curios_cps::Literal::Nat(value)))] if *value == Natural::from(7u32)
    ));
    assert!(matches!(
        returned(default.as_ref().unwrap()).as_slice(),
        [MachineArg::Operand(MachineOperand::Value(value))] if *value == value_id(x)
    ));
    assert_eq!(
        function.block_scopes[&function.entry],
        vec![cases[&0].target, default.as_ref().unwrap().target]
    );
    into_wasm(&source, source.entry_suspension());
}

#[test]
fn call_to_return_sentinel_becomes_tail_call_without_resume_state() {
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let callee = source.reserve_function();

    let callee_return = source.reserve_continuation();
    let callee_body = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: callee_return,
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(1u32),
        ))],
    }));
    source.define_function(
        callee,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("callee".into()),
            params: vec![],
            return_cont: callee_return,
            body: callee_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let main_return = source.reserve_continuation();
    let main_body = source.add_node(curios_cps::Node::ApplyFun {
        callee: curios_cps::Callee::Known(callee),
        args: vec![],
        return_to: main_return,
    });
    let main_body = source.add_node(curios_cps::Node::LetFun {
        functions: vec![callee],
        body: main_body,
    });
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body: main_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);

    let machine = lowered(&source);
    let main = &machine.functions[&main];
    assert_eq!(main.blocks.len(), 1);
    assert!(matches!(
        main.blocks[&main.entry].terminator,
        MachineTerminator::TailDirectCall { function, .. } if function == callee
    ));
}

#[test]
fn a_halt_stays_terminal_through_structurization() {
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let return_cont = source.reserve_continuation();
    let body = source.add_node(halt(vec![curios_cps::Atom::Literal(
        curios_cps::Literal::Nat(Natural::from(7u32)),
    )]));
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);

    let machine = lowered(&source);
    let structured = super::structurize(&machine);
    let (_, function) = structured.funcs().first().unwrap();
    assert!(matches!(
        function.region.tail(),
        EmissionTail::Host(EmissionHostTarget::Halt { .. })
    ));
}

fn machine_make_closures(function: &MachineFunction, target: curios_cps::FunctionId) -> usize {
    function
        .blocks
        .values()
        .flat_map(|block| &block.instructions)
        .filter(|instruction| {
            matches!(
                instruction,
                MachineInstruction::MakeClosure { function, .. } if *function == target
            )
        })
        .count()
}

#[test]
fn repeated_first_class_use_materializes_one_closure() {
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let target = source.reserve_function();
    let consumer = source.reserve_function();

    let target_return = source.reserve_continuation();
    let target_body = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: target_return,
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(0u32),
        ))],
    }));
    source.define_function(
        target,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("target".into()),
            params: vec![],
            return_cont: target_return,
            body: target_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let first = source.add_value(Some("first".into()));
    let second = source.add_value(Some("second".into()));
    let consumer_return = source.reserve_continuation();
    let consumer_body = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: consumer_return,
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(0u32),
        ))],
    }));
    source.define_function(
        consumer,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("consumer".into()),
            params: vec![first, second],
            return_cont: consumer_return,
            body: consumer_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let main_return = source.reserve_continuation();
    let call = source.add_node(curios_cps::Node::ApplyFun {
        callee: curios_cps::Callee::Known(consumer),
        args: vec![curios_cps::Atom::Fun(target), curios_cps::Atom::Fun(target)],
        return_to: main_return,
    });
    let main_body = source.add_node(curios_cps::Node::LetFun {
        functions: vec![target, consumer],
        body: call,
    });
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body: main_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);

    let machine = lowered(&source);
    assert_eq!(machine_make_closures(&machine.functions[&main], target), 1);
}

#[test]
fn mixed_direct_and_escaping_use_keeps_the_call_direct() {
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let target = source.reserve_function();

    let target_return = source.reserve_continuation();
    let target_body = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: target_return,
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(0u32),
        ))],
    }));
    source.define_function(
        target,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("target".into()),
            params: vec![],
            return_cont: target_return,
            body: target_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let main_return = source.reserve_continuation();
    let result = source.add_value(Some("result".into()));
    let escape = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: main_return,
        args: vec![curios_cps::Atom::Fun(target)],
    }));
    let resume = source.add_continuation(curios_cps::Continuation {
        lineage: None,
        debug_name: Some("resume".into()),
        params: vec![result],
        body: escape,
        terminates: false,
    });
    let call = source.add_node(curios_cps::Node::ApplyFun {
        callee: curios_cps::Callee::Known(target),
        args: vec![],
        return_to: resume,
    });
    let with_resume = source.add_node(curios_cps::Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let main_body = source.add_node(curios_cps::Node::LetFun {
        functions: vec![target],
        body: with_resume,
    });
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body: main_body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);

    let machine = lowered(&source);
    let main = &machine.functions[&main];
    assert!(main.blocks.values().any(|block| matches!(
        &block.terminator,
        MachineTerminator::DirectCall { function, .. } if *function == target
    )));
    assert_eq!(machine_make_closures(main, target), 1);
}

/// A nullary `main` that immediately exits — the smallest valid machine module, used to seed the verifier-rejection tests.
fn exiting_main() -> (curios_cps::Module, curios_cps::FunctionId) {
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let return_cont = source.reserve_continuation();
    let body = source.add_node(halt(vec![curios_cps::Atom::Literal(
        curios_cps::Literal::Nat(Natural::from(0u32)),
    )]));
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);
    (source, main)
}

#[test]
fn verify_rejects_a_function_without_its_entry_block() {
    let (source, _) = exiting_main();
    let mut machine = lowered(&source);

    let entry = machine.entry;
    let function = machine.functions.get_mut(&entry).unwrap();
    let entry_block = function.entry;
    function.blocks.remove(&entry_block);

    let error = machine.verify().unwrap_err();
    assert!(
        error.to_string().contains("has no entry block"),
        "unexpected error: {error}"
    );
}

#[test]
fn verify_rejects_a_nested_block_with_no_lexical_owner() {
    // A `LetCont` continuation becomes a block nested under the entry; drop the scope table and it is left without a lexical owner.
    let mut source = curios_cps::Module::new();
    let main = source.reserve_function();
    let return_cont = source.reserve_continuation();
    let bound = source.add_value(Some("bound".into()));
    let exit = source.add_node(halt(vec![curios_cps::Atom::Value(bound)]));
    let resume = source.add_continuation(curios_cps::Continuation {
        lineage: None,
        debug_name: Some("resume".into()),
        params: vec![bound],
        body: exit,
        terminates: false,
    });
    let enter = source.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: resume,
        args: vec![curios_cps::Atom::Literal(curios_cps::Literal::Nat(
            Natural::from(0u32),
        ))],
    }));
    let body = source.add_node(curios_cps::Node::LetCont {
        continuations: vec![resume],
        body: enter,
    });
    source.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    source.set_entry(main);

    let mut machine = lowered(&source);
    let entry = machine.entry;
    let function = machine.functions.get_mut(&entry).unwrap();
    assert!(
        function.blocks.len() >= 2,
        "fixture must lower to a nested block"
    );
    function.block_scopes.clear();

    let error = machine.verify().unwrap_err();
    assert!(
        error.to_string().contains("has no lexical owner"),
        "unexpected error: {error}"
    );
}

/// A tail position is held to the function's result count. A closure call hands back one value through `return_call_indirect`, so a function widened to two results cannot end in one: the CPS verifier refuses that upstream, and this is the machine-level check that would otherwise be missing beside the one a tail *direct* call already gets.
#[test]
fn verify_rejects_a_tail_closure_call_in_a_function_returning_two_values() {
    let (source, _) = exiting_main();
    let mut machine = lowered(&source);
    let entry = machine.entry;
    let function = machine.functions.get_mut(&entry).unwrap();
    function.results = vec![None, None];
    let closure = MachineValueId(0);
    let block = function.blocks.get_mut(&function.entry).unwrap();
    block.terminator = MachineTerminator::TailIndirectCall {
        closure,
        args: vec![],
    };

    let error = machine.verify().unwrap_err();
    assert!(
        error
            .to_string()
            .contains("returns 1 references from a tail position"),
        "unexpected error: {error}"
    );
}

/// A tail position an operation fixes hands back references, so a function whose result the representation raised into a register cannot end in one: its class is fixed, and this is the machine-level check that the decision held.
#[test]
fn verify_rejects_a_tail_closure_call_in_a_function_returning_a_float_register() {
    let (source, _) = exiting_main();
    let mut machine = lowered(&source);
    let entry = machine.entry;
    let function = machine.functions.get_mut(&entry).unwrap();
    function.results = vec![Some(curios_cps::Repr::Flt)];
    let closure = MachineValueId(0);
    let block = function.blocks.get_mut(&function.entry).unwrap();
    block.terminator = MachineTerminator::TailIndirectCall {
        closure,
        args: vec![],
    };

    let error = machine.verify().unwrap_err();
    assert!(
        error.to_string().contains(
            "returns 1 references from a tail position while its function returns [Some(Flt)]"
        ),
        "unexpected error: {error}"
    );
}
