use {
    crate::{test_support::*, *},
    curios_num::Natural,
    std::collections::BTreeMap,
};

/// Splitting a lower parameter after a higher one moves the higher group along: recording a start without shifting what follows it leaves a record the verifier reads as overlapping.
#[test]
fn a_later_split_moves_every_group_past_it() {
    let mut module = Module::new();
    let continuation = ContinuationId(0);
    module.record_split(continuation, 3, 3);
    module.record_split(continuation, 1, 3);
    assert_eq!(
        module.field_groups().get(&continuation),
        Some(&vec![
            FieldGroup { start: 1, width: 3 },
            FieldGroup { start: 5, width: 3 },
        ]),
    );
}

fn minimal_module() -> Module {
    let mut module = Module::new();
    let fun = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let result = module.add_value(Some("result".into()));
    let return_node = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(result)],
    }));
    let body = module.add_node(Node::LetValue {
        result,
        value: ValueExpr::Literal(Literal::Nat(Natural::from(0u32))),
        next: return_node,
    });
    module.define_function(
        fun,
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
    module.set_entry(fun);
    module
}

#[test]
fn registers_and_rewires_uses() {
    let mut module = minimal_module();
    let old = module
        .values()
        .iter()
        .enumerate()
        .find_map(|(index, value)| {
            (value.as_ref()?.debug_name.as_deref() == Some("result"))
                .then_some(ValueId(index as u32))
        })
        .unwrap();
    let replacement = module.add_value(Some("replacement".into()));
    let entry = module.entry().unwrap();
    module[entry].params.push(replacement);
    let count = |module: &Module, value| module.value_use_counts().get(&value).copied();
    assert_eq!(count(&module, old), Some(1));
    module.replace_atom(UseTarget::Value(old), Atom::Value(replacement));
    assert_eq!(count(&module, old), None);
    assert_eq!(count(&module, replacement), Some(1));
    module.verify().unwrap();
}

#[test]
fn verifier_rejects_an_existing_but_out_of_scope_value() {
    let mut module = minimal_module();
    let result = module
        .values()
        .iter()
        .enumerate()
        .find_map(|(index, value)| {
            (value.as_ref()?.debug_name.as_deref() == Some("result"))
                .then_some(ValueId(index as u32))
        })
        .unwrap();
    let orphan = module.add_value(Some("orphan".into()));
    module.replace_atom(UseTarget::Value(result), Atom::Value(orphan));

    let error = module.verify().unwrap_err();
    assert!(error.to_string().contains("out-of-scope"));
}

#[test]
fn node_ids_are_not_reused_after_tombstoning() {
    let mut module = minimal_module();
    let removed = NodeId(0);
    module.remove_node(removed).unwrap();
    let fresh = module.add_node(Node::Unreachable);
    assert!(fresh.0 > removed.0);
}

#[test]
fn verifier_rejects_intrinsic_arity_mismatch() {
    let mut module = minimal_module();
    let result = module.add_value(None);
    let next = module.add_node(Node::Unreachable);
    module.add_node(Node::LetIntrinsic {
        result,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
        next,
    });
    let bad = NodeId((module.nodes().len() - 1) as u32);
    module[FunctionId(0)].body = bad;
    assert!(
        module
            .verify()
            .unwrap_err()
            .0
            .contains("expects 2 operands")
    );
}

/// A call that returns names a row that does: one that does not return has no result for the continuation to bind, and its call is a halt.
#[test]
fn verifier_rejects_a_returning_call_through_a_row_that_does_not_return() {
    let mut module = minimal_module();
    let Node::Halt { function, args } = halt_zero() else {
        unreachable!("`halt_zero` is a halt")
    };
    let return_to = module.function(FunctionId(0)).unwrap().return_cont;
    let call = module.add_node(Node::Foreign {
        function,
        args,
        return_to,
    });
    module[FunctionId(0)].body = call;

    assert!(
        module
            .verify()
            .unwrap_err()
            .0
            .contains("returns through /exit, which does not return")
    );
}

/// The clause on what a place takes: a value minted as a structural tuple and read as a row — the rebuild a per-function `split_returns` would emit for a class whose only own return edges are tail calls — is refused here, not at the `ref.cast` the emitter would otherwise produce for it. The mirror mismatch, a row read structurally, is refused by the same clause.
#[test]
fn verifier_rejects_a_read_in_the_other_vocabulary() {
    for (minted_as_row, read_as_row) in [(false, true), (true, false)] {
        let mut module = minimal_module();
        let row = module.add_row(Row {
            debug_name: Some("Option".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let built = module.add_value(Some("built".into()));
        let field = module.add_value(Some("field".into()));
        // Ahead of the minimal body rather than in place of it, so every other clause of the verifier is satisfied and the vocabulary one is the only thing left to refuse.
        let next = module.function(FunctionId(0)).unwrap().body;
        let atoms = vec![
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
        ];
        let read = module.add_node(Node::LetIntrinsic {
            result: field,
            op: match read_as_row {
                true => Intrinsic::RowGet(row, 1),
                false => Intrinsic::TupleGet(1),
            },
            args: vec![Atom::Value(built)],
            next,
        });
        let construction = module.add_node(Node::LetValue {
            result: built,
            value: match minted_as_row {
                true => ValueExpr::Row(row, atoms),
                false => ValueExpr::Tuple(atoms),
            },
            next: read,
        });
        module[FunctionId(0)].body = construction;

        let error = module.verify().unwrap_err().0;
        let refused = match minted_as_row {
            true => format!("was built as {row} at Tuple"),
            false => format!("was built as a structural tuple at Row({row:?})"),
        };
        assert!(error.contains(&refused), "{error}");
    }
}

/// The vocabulary clause's one legal violation, and why the round boundary must not check it: constant folding pushes a decided reply's payload into both arms of its dispatch, so the dead arm reads the payload in the other vocabulary with only the decided tag keeping it honest, until a later round ends the arm at the read or threads the switch. The full verify keeps refusing the state, which the exit gate asks where its premise holds, while `verify_unsettled`, the entry gate's set, and `verify_structure`, the round boundary's, leave the vocabulary clause to convergence, which the optimizer then reaches.
#[test]
fn the_round_boundary_accepts_the_dead_arm_only_convergence_removes() {
    let mut module = minimal_module();
    let row = module.add_row(Row {
        debug_name: Some("Refusal".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let built = module.add_value(Some("built".into()));
    let field = module.add_value(Some("field".into()));
    let live_body = module.function(FunctionId(0)).unwrap().body;
    let return_cont = module.function(FunctionId(0)).unwrap().return_cont;

    // The dead arm reads the value in the row vocabulary its live construction below does not carry.
    let dead = module.reserve_continuation();
    let live = module.reserve_continuation();
    let dead_return = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(field)],
    }));
    let dead_read = module.add_node(Node::LetIntrinsic {
        result: field,
        op: Intrinsic::RowGet(row, 1),
        args: vec![Atom::Value(built)],
        next: dead_return,
    });
    module.define_continuation(
        dead,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![],
            body: dead_read,
            terminates: false,
        },
    );
    module.define_continuation(
        live,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![],
            body: live_body,
            terminates: false,
        },
    );

    let switch = module.add_node(Node::Switch {
        scrutinee: Atom::Literal(Literal::Nat(Natural::from(0u32))),
        cases: BTreeMap::from([
            (
                0,
                Edge {
                    target: live,
                    args: vec![],
                },
            ),
            (
                1,
                Edge {
                    target: dead,
                    args: vec![],
                },
            ),
        ]),
        default: None,
    });
    let let_cont = module.add_node(Node::LetCont {
        continuations: vec![live, dead],
        body: switch,
    });
    let construction = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
        ]),
        next: let_cont,
    });
    module[FunctionId(0)].body = construction;

    // The full set refuses the mismatch; the boundary set accepts everything else about the module and leaves the mismatch to the exit gate.
    assert!(module.verify().unwrap_err().0.contains("was built as"));
    module
        .verify_structure()
        .expect("the boundary leaves the vocabulary clause to convergence");
    module
        .verify_unsettled()
        .expect("the entry gate leaves it there too");
    optimize(&mut module);
}

#[test]
fn list_map_is_not_an_intrinsic_opcode() {
    assert!(Intrinsic::ListAppend.allocates());
    assert!(Intrinsic::NatDiv.may_trap());
}

#[test]
fn every_guarded_operation_is_classified_as_trapping() {
    // Each of these emits a guard in `into_wasm`, while a wildcard defaulting to `Total` would answer `Total` for all of them, which is `sink_computations` moving a trap past a call and, for the window guard, `shrink` deleting the one check it stands for.
    for op in [
        Intrinsic::FltOfLeBytes,
        Intrinsic::FltToNat,
        Intrinsic::FltToInt,
        Intrinsic::FltMantissa,
        Intrinsic::FltExponent,
        Intrinsic::WindowExtent,
    ] {
        assert!(op.may_trap(), "{op:?} emits a guard but is not `MayTrap`");
    }

    // The controls that keep the rule from being "guard everything": a `Nat` or `Int` is unbounded at run time, so a sum, a product, a left shift or a conversion between the two grows rather than refusing, and monus and a right shift never grow at all.
    for op in [
        Intrinsic::NatAdd,
        Intrinsic::NatMul,
        Intrinsic::IntShl,
        Intrinsic::NatToInt,
        Intrinsic::IntToNat,
        Intrinsic::NatSub,
        Intrinsic::NatShr,
        Intrinsic::IntShr,
    ] {
        assert_eq!(
            op.effect(),
            IntrinsicEffect::Total,
            "{op:?} grows rather than refusing"
        );
    }
}

#[test]
fn return_continuation_is_a_bodyless_non_tombstone_slot() {
    let module = minimal_module();
    let function = module.function(module.entry().unwrap()).unwrap();
    assert!(module.continuation(function.return_cont).is_none());
    assert_eq!(module.tombstones().3, 0);
    module.verify().unwrap();
}

#[test]
fn verifier_rejects_shared_return_continuations() {
    let mut module = minimal_module();
    let shared_return = module
        .function(module.entry().unwrap())
        .unwrap()
        .return_cont;
    let second = module.reserve_function();
    let body = module.add_node(Node::ApplyCont(Edge {
        target: shared_return,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
    }));
    module.define_function(
        second,
        Function {
            lineage: None,
            debug_name: Some("second".into()),
            params: vec![],
            return_cont: shared_return,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    assert!(
        module
            .verify()
            .unwrap_err()
            .0
            .contains("return continuation of both")
    );
}

#[test]
fn verifier_rejects_another_functions_return_target() {
    let mut module = minimal_module();
    let second = module.reserve_function();
    let second_return = module.reserve_continuation();
    let second_body = module.add_node(Node::ApplyCont(Edge {
        target: second_return,
        args: vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))],
    }));
    module.define_function(
        second,
        Function {
            lineage: None,
            debug_name: Some("second".into()),
            params: vec![],
            return_cont: second_return,
            body: second_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let entry = module.entry().unwrap();
    let entry_body = module.function(entry).unwrap().body;
    module.set_node(
        entry_body,
        Node::ApplyCont(Edge {
            target: second_return,
            args: vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))],
        }),
    );
    assert!(
        module
            .verify()
            .unwrap_err()
            .0
            .contains("references ~f1's return continuation")
    );
}

#[test]
fn verifier_rejects_undefined_non_return_continuation() {
    let mut module = minimal_module();
    let undefined = module.reserve_continuation();
    let entry = module.entry().unwrap();
    let entry_body = module.function(entry).unwrap().body;
    module.set_node(
        entry_body,
        Node::ApplyCont(Edge {
            target: undefined,
            args: vec![],
        }),
    );
    assert!(
        module
            .verify()
            .unwrap_err()
            .0
            .contains("undefined or out-of-scope continuation")
    );
}

#[test]
fn verifier_rejects_local_body_at_return_id() {
    let mut module = minimal_module();
    let entry = module.entry().unwrap();
    let return_cont = module.function(entry).unwrap().return_cont;
    let local_body = module.add_node(Node::Unreachable);
    module.define_continuation(
        return_cont,
        Continuation {
            lineage: None,
            debug_name: Some("invalid-return-body".into()),
            params: vec![],
            body: local_body,
            terminates: false,
        },
    );
    assert!(
        module
            .verify()
            .unwrap_err()
            .0
            .contains("also identifies a local continuation")
    );
}

/// Every node has exactly one structural parent. A shared one runs on two paths while binding its values once, and the scope check cannot see it — it admits the bindings on whichever path arrives first — so the ownership walk is what has to refuse it.
#[test]
fn a_node_reached_from_two_places_is_refused() {
    let mut module = minimal_module();
    let entry = module.entry().unwrap();
    let body = module.function(entry).unwrap().body;

    // Two continuations sharing one body, both bound by a group the entry enters.
    let shared = module.add_node(halt_zero());
    let first = module.add_continuation(Continuation {
        lineage: None,
        debug_name: Some("first".into()),
        params: Vec::new(),
        body: shared,
        terminates: false,
    });
    let second = module.add_continuation(Continuation {
        lineage: None,
        debug_name: Some("second".into()),
        params: Vec::new(),
        body: shared,
        terminates: false,
    });
    let jump = module.add_node(Node::ApplyCont(Edge {
        target: first,
        args: Vec::new(),
    }));
    let scope = module.add_node(Node::LetCont {
        continuations: vec![first, second],
        body: jump,
    });
    module.set_node(
        body,
        Node::LetCont {
            continuations: Vec::new(),
            body: scope,
        },
    );

    let error = module.verify().unwrap_err();
    assert!(
        error
            .to_string()
            .contains("reached from more than one place"),
        "{error}"
    );
}

/// A cycle's panic names a member by its place among the names the module holds, so one naming a place the module holds no name at is refused before an emitter reads past them.
#[test]
fn a_cycle_naming_a_member_the_module_does_not_hold_is_refused() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let member = module.add_member("n".into());
    let body = module.add_node(Node::Panic(Panic::Cycle(Some(member))));
    module.define_function(
        main,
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
    module.set_entry(main);
    module.verify().unwrap();
    module.set_node(
        body,
        Node::Panic(Panic::Cycle(Some(MemberId(member.0 + 1)))),
    );

    let error = module.verify().unwrap_err();
    assert!(error.to_string().contains("holds no name for"), "{error}");
}

/// A filler is no value, so an operation that reads one is refused, where a row that holds one in a slot is admitted.
#[test]
fn a_filler_at_an_operand_is_refused_and_in_a_slot_admitted() {
    let holding = |reads: bool| {
        let mut module = minimal_module();
        let row = module.add_row(Row {
            debug_name: None,
            slots: vec![Slot::Opaque],
        });
        let entry = module.entry().unwrap();
        let next = module.function(entry).unwrap().body;
        let result = module.add_value(None);
        let body = module.add_node(match reads {
            true => Node::LetIntrinsic {
                result,
                op: Intrinsic::ListLen,
                args: vec![Atom::Filler],
                next,
            },
            false => Node::LetValue {
                result,
                value: ValueExpr::Row(row, vec![Atom::Filler]),
                next,
            },
        });
        module[entry].body = body;
        module
    };

    assert!(holding(false).verify().is_ok());
    let error = holding(true).verify().unwrap_err();
    assert!(error.to_string().contains("reads a filler"), "{error}");
}

/// A heap call enters its first operand's heap entry, so a first operand that names no closure is refused before the emitter takes it for one.
#[test]
fn a_heap_call_whose_closure_is_a_literal_is_refused() {
    let mut module = Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let body = module.add_node(Node::Intrinsic {
        op: IntrinsicCall::HeapApply,
        args: vec![
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
            Atom::Fun(main),
        ],
        return_to: return_cont,
    });
    module.define_function(
        main,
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
    module.set_entry(main);

    let error = module.verify().unwrap_err();
    assert!(
        error
            .to_string()
            .contains("closure is a value or a function"),
        "{error}"
    );
}

/// A read of `of`'s first slot at `row`, ahead of `next`.
fn reading(module: &mut Module, of: ValueId, row: RowId, next: NodeId) -> NodeId {
    let result = module.add_value(None);

    module.add_node(Node::LetIntrinsic {
        result,
        op: Intrinsic::RowGet(row, 0),
        args: vec![Atom::Value(of)],
        next,
    })
}

/// A module holding one rebuild ahead of the minimal body: `built`, a `Pair` read as one, rebuilt at `slots` into `rebuilt` as a `Pair` where `as_row` and as another row of its width otherwise, then a read of `built` where `read_after` and of `rebuilt` otherwise, each at the row it was made as.
fn module_rebuilding(as_row: bool, slots: Vec<(usize, Atom)>, read_after: bool) -> Module {
    let mut module = minimal_module();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Opaque, Slot::Opaque],
    });
    let other = module.add_row(Row {
        debug_name: Some("Other".into()),
        slots: vec![Slot::Opaque, Slot::Opaque],
    });
    let built = module.add_value(Some("built".into()));
    let rebuilt = module.add_value(Some("rebuilt".into()));
    let field = module.add_value(Some("field".into()));
    let rebuilt_as = match as_row {
        true => pair,
        false => other,
    };
    let next = module.function(FunctionId(0)).unwrap().body;
    let (read_row, read_value) = match read_after {
        true => (pair, built),
        false => (rebuilt_as, rebuilt),
    };
    let read = module.add_node(Node::LetIntrinsic {
        result: field,
        op: Intrinsic::RowGet(read_row, 0),
        args: vec![Atom::Value(read_value)],
        next,
    });
    let rebuild = module.add_node(Node::LetValue {
        result: rebuilt,
        value: ValueExpr::Rebuilt {
            of: Atom::Value(built),
            row: rebuilt_as,
            slots,
        },
        next: read,
    });
    let known = reading(&mut module, built, pair, rebuild);
    let construction = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Row(pair, vec![Atom::Filler, Atom::Filler]),
        next: known,
    });
    module[FunctionId(0)].body = construction;
    module
}

fn one() -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(1u32)))
}

/// A rebuild of a value read at its own row before it, and named by nothing after it, is the form the verifier admits.
#[test]
fn verifier_admits_a_rebuild_of_a_value_of_its_row_read_nowhere_after() {
    module_rebuilding(true, vec![(0, one()), (1, one())], false)
        .verify()
        .unwrap();
}

/// A rebuild at one row of a value read at another before it: the cast it emits would trap.
#[test]
fn verifier_rejects_a_rebuild_of_a_value_read_at_another_row() {
    let error = module_rebuilding(false, vec![(1, one())], false)
        .verify()
        .unwrap_err()
        .0;
    assert!(
        error.contains("which no read before it finds it to be"),
        "{error}"
    );
}

/// Where a module reads the value it rebuilds, at the rebuild's row.
#[derive(Debug, Clone, Copy)]
enum Read {
    Nowhere,
    /// On the way to the rebuild.
    Before,
    /// In a continuation the rebuild does not stand in.
    Beside,
}

/// A module that rebuilds as a `Pair` what a slot of the one `Pair` it builds holds, which is none it builds, that value read as `read` says.
fn module_rebuilding_held(read: Read) -> Module {
    let mut module = minimal_module();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Opaque, Slot::Opaque],
    });
    let [built, held, rebuilt] =
        ["built", "held", "rebuilt"].map(|name| module.add_value(Some(name.into())));
    let end = module.function(FunctionId(0)).unwrap().body;
    let rebuild = module.add_node(Node::LetValue {
        result: rebuilt,
        value: ValueExpr::Rebuilt {
            of: Atom::Value(held),
            row: pair,
            slots: vec![(0, one())],
        },
        next: end,
    });
    let next = match read {
        Read::Nowhere => rebuild,
        Read::Before => reading(&mut module, held, pair, rebuild),
        Read::Beside => {
            let halt = module.add_node(halt_zero());
            let body = reading(&mut module, held, pair, halt);
            let beside = module.add_continuation(Continuation {
                lineage: None,
                debug_name: None,
                params: Vec::new(),
                body,
                terminates: false,
            });

            module.add_node(Node::LetCont {
                continuations: vec![beside],
                body: rebuild,
            })
        }
    };
    let hold = module.add_node(Node::LetIntrinsic {
        result: held,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(built)],
        next,
    });
    let construction = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Row(pair, vec![Atom::Filler, Atom::Filler]),
        next: hold,
    });
    module[FunctionId(0)].body = construction;
    module
}

/// A rebuild is held to a read of its value at its row on the way to it: with no read, or one in a continuation beside it, nothing says that the value is of the row. That no construction of the module reaches the value is no matter, since a run that holds something else stops at the read.
#[test]
fn verifier_holds_a_rebuild_to_a_read_of_its_value_before_it() {
    module_rebuilding_held(Read::Before).verify().unwrap();
    for read in [Read::Nowhere, Read::Beside] {
        let error = module_rebuilding_held(read)
            .verify()
            .unwrap_err()
            .to_string();
        assert!(
            error.contains("which no read before it finds it to be"),
            "{read:?}: {error}"
        );
    }
}

/// A read of the value a rebuild wrote into, after it, would see the new slots where the program asked for the old.
#[test]
fn verifier_rejects_a_rebuild_of_a_value_read_after_it() {
    let error = module_rebuilding(true, vec![(1, one())], true)
        .verify()
        .unwrap_err()
        .0;
    assert!(error.contains("which a run reads after it"), "{error}");
}

/// Each slot is written once, in order, inside the row.
#[test]
fn verifier_rejects_rebuilt_slots_out_of_order_or_past_the_row() {
    for slots in [
        vec![(1, one()), (0, one())],
        vec![(0, one()), (0, one())],
        vec![(2, one())],
    ] {
        let error = module_rebuilding(true, slots, false)
            .verify()
            .unwrap_err()
            .0;
        assert!(error.contains("out of order or past its width"), "{error}");
    }
}
