//! Tuples, list and packed literals, cells and variants — built and read at their own carriers.

use {crate::test_support::*, curios_num::Binary};

#[test]
fn tuple_construction_and_projection() {
    let wat = wat(&tuple_project());
    assert_contains(&wat, "struct.new $tuple");
    assert_contains(&wat, "struct.get $tuple");
}

/// The tuple types are the arities the module builds a tuple at, and no other: a module that builds a five-element tuple declares that type alone, none for the empty tuple it builds nowhere, and its read of the first field casts once.
#[test]
fn a_tuple_type_is_declared_for_each_arity_the_module_builds() {
    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let tuple = module.add_value(Some("tuple".into()));
    let field = module.add_value(Some("field".into()));
    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(field)]));
    let project = module.add_node(curios_cps::Node::LetIntrinsic {
        result: field,
        op: curios_cps::Intrinsic::TupleGet(0),
        args: vec![curios_cps::Atom::Value(tuple)],
        next: exit,
    });
    let build = module.add_node(curios_cps::Node::LetValue {
        result: tuple,
        value: curios_cps::ValueExpr::Tuple((1..=5).map(nat).collect()),
        next: project,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body: build,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    let wat = wat(&module);

    assert_eq!(count(&wat, "(type $tuple/"), 1);
    assert_contains(&wat, "(type $tuple/5 ");
    assert_absent(&wat, "ref.test (ref $tuple");
}

/// A module that builds a pair and a triple, hands `first`, which reads its parameter's first field, the tuple of each width of `handed` in turn, and ends.
fn first_of(handed: &[usize]) -> curios_cps::Module {
    let mut module = curios_cps::Module::new();
    let first = module.reserve_function();
    let first_return = module.reserve_continuation();
    let tuple = module.add_value(Some("tuple".into()));
    let field = module.add_value(Some("field".into()));
    let returned = module.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: first_return,
        args: vec![curios_cps::Atom::Value(field)],
    }));
    let read = module.add_node(curios_cps::Node::LetIntrinsic {
        result: field,
        op: curios_cps::Intrinsic::TupleGet(0),
        args: vec![curios_cps::Atom::Value(tuple)],
        next: returned,
    });
    module.define_function(
        first,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("first".into()),
            params: vec![tuple],
            return_cont: first_return,
            body: read,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let pair = module.add_value(Some("pair".into()));
    let triple = module.add_value(Some("triple".into()));
    let mut body = module.add_node(halt_zero());
    for width in handed.iter().rev() {
        let resume = module.reserve_continuation();
        let ignored = module.add_value(None);
        module.define_continuation(
            resume,
            curios_cps::Continuation {
                lineage: None,
                debug_name: None,
                params: vec![ignored],
                body,
                terminates: false,
            },
        );
        let value = match width {
            2 => pair,
            3 => triple,
            other => panic!("the module builds no tuple of {other}"),
        };
        let call = module.add_node(curios_cps::Node::ApplyFun {
            callee: curios_cps::Callee::Known(first),
            args: vec![curios_cps::Atom::Value(value)],
            return_to: resume,
        });
        body = module.add_node(curios_cps::Node::LetCont {
            continuations: vec![resume],
            body: call,
        });
    }
    for (value, width) in [(pair, 2), (triple, 3)] {
        body = module.add_node(curios_cps::Node::LetValue {
            result: value,
            value: curios_cps::ValueExpr::Tuple((0..width).map(nat).collect()),
            next: body,
        });
    }
    let body = module.add_node(curios_cps::Node::LetFun {
        functions: vec![first],
        body,
    });
    module.define_function(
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
    module.set_entry(main);
    module
}

/// A read tests for the widths that may reach it and not for every width the module builds: one a pair alone reaches casts to a pair, beside a triple built and handed to nothing elsewhere, and one both reach tests for the first and casts to the second.
#[test]
fn a_tuple_read_tests_for_the_widths_that_may_reach_it() {
    for (handed, tests, casts) in [(vec![2], 0, 1), (vec![2, 3], 1, 2)] {
        let wat = wat(&first_of(&handed));

        assert_contains(&wat, "(type $tuple/3 ");
        assert_eq!(count(&wat, "ref.test (ref $tuple/"), tests, "{handed:?}");
        assert_eq!(count(&wat, "ref.cast (ref $tuple/"), casts, "{handed:?}");
    }
}

#[test]
fn list_literal_builds_a_rope_leaf() {
    let wat = wat(&list_len());
    assert_contains(&wat, "struct.new $rope/list/leaf");
    // Its payload is made at its length and stored an element at a time, whatever its length.
    assert_contains(&wat, "array.new_default $elems");
    assert_contains(&wat, "array.set $elems");
    assert_absent(&wat, "array.new_fixed $elems");
}

#[test]
fn small_packed_literal_rides_the_immediate() {
    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let bytes = module.add_value(Some("bytes".into()));
    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(bytes)]));
    let build = module.add_node(curios_cps::Node::LetValue {
        result: bytes,
        value: curios_cps::ValueExpr::Literal(curios_cps::Literal::Bytes(Binary::from_bytes(
            vec![1, 2, 3],
        ))),
        next: exit,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: Vec::new(),
            return_cont,
            body: build,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);

    // Inside the envelope nothing is allocated and no data segment exists for the program's own constant: the value is one i31 constant. A refusal the code reaches brings a data segment of its own, named `refusal/…`, which is not what this counts.
    let wat = wat(&module);
    assert_contains(&wat, "ref.i31");
    assert_eq!(count(&wat, "array.new_data $bytes $constants"), 0);
    assert_eq!(count(&wat, "(data $constants"), 0);
}

#[test]
fn packed_bytes_literal_builds_a_rope_leaf() {
    let wat = wat(&bytes_len());
    assert_contains(&wat, "struct.new $rope/bytes/leaf");
    // The static bytes come from a passive data segment.
    assert_contains(&wat, "array.new_data $bytes");
    assert_contains(&wat, "(data ");
}

#[test]
fn cell_fill_and_poll_use_the_cell_struct() {
    let wat = wat(&cell_roundtrip());
    assert_contains(&wat, "struct.new_default $cell");
    assert_contains(&wat, "struct.set $cell");
    assert_contains(&wat, "struct.get $cell");
}

#[test]
fn a_box_is_made_read_and_set_in_its_struct_without_a_host_call() {
    let wat = wat(&box_roundtrip());
    assert_contains(&wat, "struct.new $box");
    assert_contains(&wat, "struct.set $box");
    assert_contains(&wat, "struct.get $box");
    assert_eq!(count(&wat, "(call "), 0, "{wat}");
}

/// A `Tuple` read where a float is, is refused at compile time.
///
/// The verifier the emitter runs first refuses it. The representation analysis keeps an aggregate out of every register it decides, and what it does not decide is a read: an operand position loads its atom at the operation's carrier whatever the atom is held at, so an aggregate standing where a scalar's name should be would be cast there, and trap in a function far from whatever put it there.
///
/// This is that shape stated directly — a tuple handed to `FltAdd`, refused before `hoist` places any value, so whether it would stay in its region or move to a module const decides nothing.
#[test]
#[should_panic = "was built as a structural tuple"]
fn an_aggregate_read_at_a_raw_carrier_is_refused() {
    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();

    let sum = module.add_value(Some("sum".into()));
    let aggregate = module.add_value(Some("aggregate".into()));

    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(sum)]));
    let add = module.add_node(curios_cps::Node::LetIntrinsic {
        result: sum,
        op: curios_cps::Intrinsic::FltAdd,
        args: vec![curios_cps::Atom::Value(aggregate), flt(1.0)],
        next: exit,
    });
    let body = module.add_node(curios_cps::Node::LetValue {
        result: aggregate,
        value: curios_cps::ValueExpr::Tuple(vec![nat(1), nat(2)]),
        next: add,
    });

    module.define_function(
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
    module.set_entry(main);

    wat(&module);
}

/// A `Tuple` reaching a continuation parameter something reads as a float leaves the parameter a reference, and the module is emitted.
///
/// The shape a variant's shared payload slot and a type a match computes both produce: a join entered with a float on one edge and with something else on another, read as a float under the one. The analysis offers the parameter no register, since not every argument reaching it is a float, so the edge hands the tuple over as the reference it is and only the read unboxes.
#[test]
fn an_aggregate_reaching_a_parameter_read_as_a_float_leaves_it_a_reference() {
    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();

    let param = module.add_value(Some("param".into()));
    let sum = module.add_value(Some("sum".into()));
    let aggregate = module.add_value(Some("aggregate".into()));

    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(sum)]));
    let add = module.add_node(curios_cps::Node::LetIntrinsic {
        result: sum,
        op: curios_cps::Intrinsic::FltAdd,
        args: vec![curios_cps::Atom::Value(param), flt(1.0)],
        next: exit,
    });
    let joined = module.add_continuation(curios_cps::Continuation {
        lineage: None,
        debug_name: Some("joined".into()),
        params: vec![param],
        body: add,
        terminates: false,
    });

    let enter = module.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: joined,
        args: vec![curios_cps::Atom::Value(aggregate)],
    }));
    let scope = module.add_node(curios_cps::Node::LetCont {
        continuations: vec![joined],
        body: enter,
    });
    let body = module.add_node(curios_cps::Node::LetValue {
        result: aggregate,
        value: curios_cps::ValueExpr::Tuple(vec![nat(1), nat(2)]),
        next: scope,
    });

    module.define_function(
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
    module.set_entry(main);

    let wat = wat(&module);
    let locals = wat
        .lines()
        .find(|line| line.trim_start().starts_with("(local "))
        .expect("the entry declares its locals");
    assert_eq!(
        count(locals, " f64)"),
        1,
        "the sum alone is held in a float register, and the parameter in none: {locals}"
    );
    assert_contains(&wat, "ref.cast (ref $flt)");
}

/// A variant is constructed at its row's own final type and read back with one exact cast — no roster cascade, because a row value's type is a fact of the row rather than of the constructor that built it.
#[test]
fn a_variant_is_built_and_read_at_its_family_type() {
    let mut module = curios_cps::Module::new();
    let row = module.add_row(curios_cps::Row {
        debug_name: Some("Shape".into()),
        slots: vec![
            curios_cps::Slot::Tag,
            curios_cps::Slot::Opaque,
            curios_cps::Slot::Opaque,
        ],
    });
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let built = module.add_value(Some("built".into()));
    let field = module.add_value(Some("field".into()));
    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(field)]));
    let read = module.add_node(curios_cps::Node::LetIntrinsic {
        result: field,
        op: curios_cps::Intrinsic::RowGet(row, 1),
        args: vec![curios_cps::Atom::Value(built)],
        next: exit,
    });
    let build = module.add_node(curios_cps::Node::LetValue {
        result: built,
        value: curios_cps::ValueExpr::Row(row, vec![nat(0), nat(7), curios_cps::Atom::Filler]),
        next: read,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body: build,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);

    let wat = wat(&module);
    assert_contains(&wat, "(type $row/0$Shape");
    assert_contains(&wat, "struct.new $row/0$Shape");
    assert_contains(&wat, "ref.cast (ref $row/0$Shape)");
    assert_contains(&wat, "struct.get $row/0$Shape $1");
    // No cascade of tests against candidate types; the exit's narrowing tests for an i31, which is not one.
    assert_absent(&wat, "ref.test (ref $");
    // The row type is final and unrelated: the printer renders no `sub` wrapper for one.
    for line in wat.lines().filter(|line| line.contains("(type $row/")) {
        assert!(!line.contains("sub"), "row types must be final: {line}");
    }
}

/// A construction that does not carry its row's width is a compiler bug, and the verifier is where it stops — the check the distinct variant vocabulary exists to make possible.
#[test]
#[should_panic = "the row is 3 wide"]
fn a_short_variant_construction_is_refused() {
    let mut module = curios_cps::Module::new();
    let row = module.add_row(curios_cps::Row {
        debug_name: Some("Shape".into()),
        slots: vec![
            curios_cps::Slot::Tag,
            curios_cps::Slot::Opaque,
            curios_cps::Slot::Opaque,
        ],
    });
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let built = module.add_value(Some("built".into()));
    let exit = module.add_node(halt_zero());
    let build = module.add_node(curios_cps::Node::LetValue {
        result: built,
        value: curios_cps::ValueExpr::Row(row, vec![nat(0)]),
        next: exit,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body: build,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);

    let _ = wat(&module);
}

/// A rebuild writes the slots it lists into the value it is handed, and its row declares exactly those slots mutable: the tag and every slot no rebuild writes stay immutable, so an engine still reads them as the constants their construction stored.
#[test]
fn a_rebuild_writes_its_slots_and_declares_only_them_mutable() {
    let mut module = curios_cps::Module::new();
    let row = module.add_row(curios_cps::Row {
        debug_name: Some("Shape".into()),
        slots: vec![
            curios_cps::Slot::Tag,
            curios_cps::Slot::Opaque,
            curios_cps::Slot::Opaque,
        ],
    });
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let seven = module.add_value(Some("seven".into()));
    let built = module.add_value(Some("built".into()));
    let rebuilt = module.add_value(Some("rebuilt".into()));
    let read = module.add_value(Some("read".into()));
    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(read)]));
    let project = module.add_node(curios_cps::Node::LetIntrinsic {
        result: read,
        op: curios_cps::Intrinsic::RowGet(row, 2),
        args: vec![curios_cps::Atom::Value(rebuilt)],
        next: exit,
    });
    let rebuild = module.add_node(curios_cps::Node::LetValue {
        result: rebuilt,
        value: curios_cps::ValueExpr::Rebuilt {
            of: curios_cps::Atom::Value(built),
            row,
            slots: vec![(2, curios_cps::Atom::Value(seven))],
        },
        next: project,
    });
    // Built from a computed slot, so the construction is no constant hoisting interns.
    let build = module.add_node(curios_cps::Node::LetValue {
        result: built,
        value: curios_cps::ValueExpr::Row(
            row,
            vec![
                nat(0),
                curios_cps::Atom::Value(seven),
                curios_cps::Atom::Filler,
            ],
        ),
        next: rebuild,
    });
    let add = module.add_node(curios_cps::Node::LetIntrinsic {
        result: seven,
        op: curios_cps::Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: build,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body: add,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);

    let wat = wat(&module);
    assert_contains(&wat, "struct.set $row/0$Shape $2");
    assert_eq!(count(&wat, "struct.set $row/"), 1, "{wat}");
    let declaration = wat
        .lines()
        .find(|line| line.contains("(type $row/0$Shape"))
        .expect("the row is declared");
    assert!(declaration.contains("(field $2 (mut "), "{declaration}");
    assert!(
        !declaration.contains("(field $0 (mut") && !declaration.contains("(field $1 (mut"),
        "{declaration}"
    );
}

/// A tuple's slot that no construction of its width writes holds null, and no zero is made up for it: `(1 + 2, _)`, read at its first field.
#[test]
fn a_tuples_unwritten_slot_is_null() {
    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let sum = module.add_value(Some("sum".into()));
    let tuple = module.add_value(Some("tuple".into()));
    let field = module.add_value(Some("field".into()));
    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(field)]));
    let project = module.add_node(curios_cps::Node::LetIntrinsic {
        result: field,
        op: curios_cps::Intrinsic::TupleGet(0),
        args: vec![curios_cps::Atom::Value(tuple)],
        next: exit,
    });
    let build = module.add_node(curios_cps::Node::LetValue {
        result: tuple,
        value: curios_cps::ValueExpr::Tuple(vec![
            curios_cps::Atom::Value(sum),
            curios_cps::Atom::Filler,
        ]),
        next: project,
    });
    let body = module.add_node(curios_cps::Node::LetIntrinsic {
        result: sum,
        op: curios_cps::Intrinsic::NatAdd,
        args: vec![nat(1), nat(2)],
        next: build,
    });
    module.define_function(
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
    module.set_entry(main);

    assert_contains(&wat(&module), "ref.null none");
}

/// A body that adds each of `0..count` to `param` and answers the literal of the sums: a list, or a chunk of bytes.
fn literal_body(
    module: &mut curios_cps::Module,
    param: curios_cps::ValueId,
    f_return: curios_cps::ContinuationId,
    count: usize,
    is_list: bool,
) -> curios_cps::NodeId {
    let answer = module.add_value(None);
    let sums = (0..count)
        .map(|_| module.add_value(None))
        .collect::<Vec<_>>();
    let elems = sums
        .iter()
        .map(|sum| curios_cps::Atom::Value(*sum))
        .collect();
    let end = module.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: f_return,
        args: vec![curios_cps::Atom::Value(answer)],
    }));
    let mut body = module.add_node(match is_list {
        true => curios_cps::Node::LetValue {
            result: answer,
            value: curios_cps::ValueExpr::List(elems),
            next: end,
        },
        false => curios_cps::Node::LetIntrinsic {
            result: answer,
            op: curios_cps::Intrinsic::BytesChunk(count),
            args: elems,
            next: end,
        },
    });
    for (index, sum) in sums.iter().enumerate().rev() {
        body = module.add_node(curios_cps::Node::LetIntrinsic {
            result: *sum,
            op: curios_cps::Intrinsic::NatAdd,
            args: vec![curios_cps::Atom::Value(param), nat(index as u32)],
            next: body,
        });
    }

    body
}

/// A body that joins `count` lists of two, one after another, and answers the whole: the second element of each is its place, and the first a sum over `param`, one that every list holds where `is_shared` and one of the list's own otherwise.
fn joined_body(
    module: &mut curios_cps::Module,
    param: curios_cps::ValueId,
    f_return: curios_cps::ContinuationId,
    count: usize,
    is_shared: bool,
) -> curios_cps::NodeId {
    let shared = is_shared.then(|| module.add_value(None));
    let joins = (0..=count)
        .map(|_| module.add_value(None))
        .collect::<Vec<_>>();
    let mut body = module.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
        target: f_return,
        args: vec![curios_cps::Atom::Value(joins[count])],
    }));
    for index in (0..count).rev() {
        let literal = module.add_value(None);
        let first = shared.unwrap_or_else(|| module.add_value(None));
        body = module.add_node(curios_cps::Node::LetIntrinsic {
            result: joins[index + 1],
            op: curios_cps::Intrinsic::ListConcat(2),
            args: vec![
                curios_cps::Atom::Value(joins[index]),
                curios_cps::Atom::Value(literal),
            ],
            next: body,
        });
        body = module.add_node(curios_cps::Node::LetValue {
            result: literal,
            value: curios_cps::ValueExpr::List(vec![
                curios_cps::Atom::Value(first),
                nat(index as u32),
            ]),
            next: body,
        });
        if shared.is_none() {
            body = module.add_node(curios_cps::Node::LetIntrinsic {
                result: first,
                op: curios_cps::Intrinsic::NatAdd,
                args: vec![curios_cps::Atom::Value(param), nat(index as u32)],
                next: body,
            });
        }
    }
    body = module.add_node(curios_cps::Node::LetValue {
        result: joins[0],
        value: curios_cps::ValueExpr::List(vec![]),
        next: body,
    });
    if let Some(shared) = shared {
        body = module.add_node(curios_cps::Node::LetIntrinsic {
            result: shared,
            op: curios_cps::Intrinsic::NatAdd,
            args: vec![curios_cps::Atom::Value(param), nat(1)],
            next: body,
        });
    }

    body
}

/// The locals of a function `f` of one parameter, whose body is what `body` makes of the parameter and of the continuation `f` returns to.
fn locals_of(
    body: impl FnOnce(
        &mut curios_cps::Module,
        curios_cps::ValueId,
        curios_cps::ContinuationId,
    ) -> curios_cps::NodeId,
) -> usize {
    let mut module = curios_cps::Module::new();
    let f = module.reserve_function();
    let f_return = module.reserve_continuation();
    let param = module.add_value(None);
    let body = body(&mut module, param, f_return);
    module.define_function(
        f,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("f".into()),
            params: vec![param],
            return_cont: f_return,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let resume = module.reserve_continuation();
    let ignored = module.add_value(None);
    let exit = module.add_node(halt_zero());
    module.define_continuation(
        resume,
        curios_cps::Continuation {
            lineage: None,
            debug_name: None,
            params: vec![ignored],
            body: exit,
            terminates: false,
        },
    );
    let call = module.add_node(curios_cps::Node::ApplyFun {
        callee: curios_cps::Callee::Known(f),
        args: vec![nat(1)],
        return_to: resume,
    });
    let call = module.add_node(curios_cps::Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let body = module.add_node(curios_cps::Node::LetFun {
        functions: vec![f],
        body: call,
    });
    module.define_function(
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
    module.set_entry(main);

    let (mut wasm, _) = crate::into_wasm(&module, None);
    let locals = wasm
        .funcs_mut()
        .filter(|(name, _)| {
            let name = name.to_string();
            name.starts_with("func/") && name.ends_with("$f")
        })
        .map(|(_, func)| func.locals.len())
        .collect::<Vec<_>>();
    assert_eq!(locals.len(), 1, "one function is emitted for `f`");
    locals[0]
}

/// A computed element is stored where it is bound, so what a literal holds at once is its array and not its elements: twice the elements take as many locals, in a list and in a chunk of bytes.
#[test]
fn a_literal_of_computed_elements_takes_as_many_locals_at_any_length() {
    for is_list in [true, false] {
        let locals = |count| {
            locals_of(|module, param, f_return| {
                literal_body(module, param, f_return, count, is_list)
            })
        };

        assert_eq!(locals(64), locals(128), "a list: {is_list}");
    }
}

/// An element every literal of a region holds begins none of their arrays, which would all be live from where it is bound: literals each used up before the next take one local more over one sum between them than over a sum each, the sum's own, whatever their number.
#[test]
fn an_element_many_literals_hold_costs_one_local_whatever_their_number() {
    for count in [64, 128] {
        let locals = |is_shared| {
            locals_of(|module, param, f_return| {
                joined_body(module, param, f_return, count, is_shared)
            })
        };

        assert_eq!(locals(true), locals(false) + 1, "{count} literals");
    }
}
