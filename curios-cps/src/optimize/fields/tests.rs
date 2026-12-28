use {
    super::*,
    crate::{test_support::*, *},
    curios_num::{Binary, Natural},
    std::collections::{BTreeMap, BTreeSet},
};

fn nat(n: u32) -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(n)))
}

/// The canonical loop-carried product: a seed pair enters a header, one arm projects field 0 and jumps back with a fresh pair, the other hands the parameter to an exit that projects field 0 and nothing else. The accumulator of `/std/Str/fold`, in miniature.
fn loop_module() -> (Module, FunctionId, ContinuationId, ValueId) {
    let mut module = Module::default();
    let seed = module.add_value(Some("seed".into()));
    let carried = module.add_value(Some("carried".into()));
    let read = module.add_value(Some("read".into()));
    let bumped = module.add_value(Some("bumped".into()));
    let next = module.add_value(Some("next".into()));
    let out = module.add_value(Some("out".into()));
    let result = module.add_value(Some("result".into()));
    let scrutinee = module.add_value(Some("scrutinee".into()));

    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let header = module.reserve_continuation();
    let exit = module.reserve_continuation();

    // exit(out): result = out.0; return result
    let deliver = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(result)],
    }));
    let take = module.add_node(Node::LetIntrinsic {
        result,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(out)],
        next: deliver,
    });
    module.define_continuation(
        exit,
        Continuation {
            lineage: None,
            debug_name: Some("exit".into()),
            params: vec![out],
            body: take,
            terminates: false,
        },
    );

    // header(carried): read = carried.0; bumped = read + 1; next = (bumped, 7); switch scrutinee { 0 => header(next), _ => exit(carried) }
    let spin = module.add_node(Node::Switch {
        scrutinee: Atom::Value(scrutinee),
        cases: [(
            0,
            Edge {
                target: header,
                args: vec![Atom::Value(next)],
            },
        )]
        .into(),
        default: Some(Edge {
            target: exit,
            args: vec![Atom::Value(carried)],
        }),
    });
    let build = module.add_node(Node::LetValue {
        result: next,
        value: ValueExpr::Tuple(vec![
            Atom::Value(bumped),
            Atom::Literal(Literal::Nat(Natural::from(7u32))),
        ]),
        next: spin,
    });
    let bump = module.add_node(Node::LetIntrinsic {
        result: bumped,
        op: Intrinsic::NatAdd,
        args: vec![
            Atom::Value(read),
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
        ],
        next: build,
    });
    let project = module.add_node(Node::LetIntrinsic {
        result: read,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(carried)],
        next: bump,
    });
    module.define_continuation(
        header,
        Continuation {
            lineage: None,
            debug_name: Some("header".into()),
            params: vec![carried],
            body: project,
            terminates: false,
        },
    );

    // main(scrutinee): seed = (0, 7); header(seed)
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: vec![Atom::Value(seed)],
    }));
    let plant = module.add_node(Node::LetValue {
        result: seed,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
            Atom::Literal(Literal::Nat(Natural::from(7u32))),
        ]),
        next: enter,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![header, exit],
        body: plant,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![scrutinee],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);
    (module, function, header, carried)
}

/// One invocation splits the loop header: two field parameters, the group recorded, and the module still verifying — the backedge alias included.
#[test]
fn a_split_records_the_group_and_verifies() {
    let (mut module, _, header, carried) = loop_module();
    module.verify().expect("the fixture is well-formed");

    assert!(split_parameters(&mut module));
    module
        .verify()
        .expect("the split preserves well-formedness");

    let definition = module.continuation(header).expect("the header survives");
    assert_eq!(
        definition.params.len(),
        2,
        "one aggregate became two fields"
    );
    assert!(
        !definition.params.contains(&carried),
        "the aggregate parameter is gone",
    );
    assert_eq!(
        module.field_groups().get(&header),
        Some(&vec![FieldGroup { start: 0, width: 2 }]),
        "and the split is recorded, not conventional",
    );
}

/// Two join points, each handed its own pair by the entry and each projecting field 0 — candidates with nothing between them. `chained` instead routes one pair through both: the first join hands its parameter whole to the second, so the second's only incoming edge carries the first's parameter.
fn two_joins_module(chained: bool) -> (Module, ContinuationId, ContinuationId) {
    let mut module = Module::default();
    let scrutinee = module.add_value(Some("scrutinee".into()));
    let first_pair = module.add_value(Some("first_pair".into()));
    let second_pair = module.add_value(Some("second_pair".into()));
    let first_param = module.add_value(Some("first_param".into()));
    let second_param = module.add_value(Some("second_param".into()));
    let first_read = module.add_value(Some("first_read".into()));
    let second_read = module.add_value(Some("second_read".into()));

    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let first = module.reserve_continuation();
    let second = module.reserve_continuation();

    // second(second_param): second_read = second_param.0; return second_read
    let deliver = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(second_read)],
    }));
    let take = module.add_node(Node::LetIntrinsic {
        result: second_read,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(second_param)],
        next: deliver,
    });
    module.define_continuation(
        second,
        Continuation {
            lineage: None,
            debug_name: Some("second".into()),
            params: vec![second_param],
            body: take,
            terminates: false,
        },
    );

    // first(first_param): first_read = first_param.0; then either return first_read, or second(first_param) when chained
    let leave = match chained {
        true => module.add_node(Node::ApplyCont(Edge {
            target: second,
            args: vec![Atom::Value(first_param)],
        })),
        false => module.add_node(Node::ApplyCont(Edge {
            target: return_cont,
            args: vec![Atom::Value(first_read)],
        })),
    };
    let read = module.add_node(Node::LetIntrinsic {
        result: first_read,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(first_param)],
        next: leave,
    });
    module.define_continuation(
        first,
        Continuation {
            lineage: None,
            debug_name: Some("first".into()),
            params: vec![first_param],
            body: read,
            terminates: false,
        },
    );

    // main(scrutinee): first_pair = (0, 7); second_pair = (1, 8); switch scrutinee { 0 => first(first_pair), _ => second(second_pair) } — or first(first_pair) alone when chained
    let enter = match chained {
        true => module.add_node(Node::ApplyCont(Edge {
            target: first,
            args: vec![Atom::Value(first_pair)],
        })),
        false => module.add_node(Node::Switch {
            scrutinee: Atom::Value(scrutinee),
            cases: [(
                0,
                Edge {
                    target: first,
                    args: vec![Atom::Value(first_pair)],
                },
            )]
            .into(),
            default: Some(Edge {
                target: second,
                args: vec![Atom::Value(second_pair)],
            }),
        }),
    };
    let plant_second = module.add_node(Node::LetValue {
        result: second_pair,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
            Atom::Literal(Literal::Nat(Natural::from(8u32))),
        ]),
        next: enter,
    });
    let plant_first = module.add_node(Node::LetValue {
        result: first_pair,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
            Atom::Literal(Literal::Nat(Natural::from(7u32))),
        ]),
        next: plant_second,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![first, second],
        body: plant_first,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![scrutinee],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);
    (module, first, second)
}

/// One invocation splits every candidate that one snapshot admits: two independent joins are both recorded after a single call, where one split per call would have spent a whole round of every pass on the second.
#[test]
fn independent_candidates_split_in_one_sweep() {
    let (mut module, first, second) = two_joins_module(false);
    module.verify().expect("the fixture is well-formed");

    assert!(split_parameters(&mut module));
    module
        .verify()
        .expect("the sweep preserves well-formedness");

    assert_eq!(
        module.field_groups().get(&first),
        Some(&vec![FieldGroup { start: 0, width: 2 }]),
        "the first join is split",
    );
    assert_eq!(
        module.field_groups().get(&second),
        Some(&vec![FieldGroup { start: 0, width: 2 }]),
        "and so is the second, in the same call",
    );
    assert!(
        !split_parameters(&mut module),
        "nothing is left for a second call",
    );
}

/// A candidate whose incoming edge an earlier split in the sweep has touched waits for the next round: the first join's split redirects its parameter to a head rebuild the snapshot never saw, and that rebuild now stands on the only edge into the second join, so the second is declined this call and admitted on the next, against facts that know the rebuild's width.
#[test]
fn a_candidate_behind_a_sweep_mate_waits_for_the_next_round() {
    let (mut module, first, second) = two_joins_module(true);
    module.verify().expect("the fixture is well-formed");

    assert!(split_parameters(&mut module));
    module
        .verify()
        .expect("the sweep preserves well-formedness");
    assert_eq!(
        module.field_groups().get(&first),
        Some(&vec![FieldGroup { start: 0, width: 2 }]),
        "the first join is split",
    );
    assert_eq!(
        module.field_groups().get(&second),
        None,
        "the second is deferred, its edge now carrying the first's rebuild",
    );

    assert!(split_parameters(&mut module));
    module
        .verify()
        .expect("the deferred split preserves well-formedness");
    assert_eq!(
        module.field_groups().get(&second),
        Some(&vec![FieldGroup { start: 0, width: 2 }]),
        "and is admitted once the facts include the rebuild",
    );
}

/// The full chain erases the product: after optimization no two-field tuple construction survives anywhere — not the seed, not the arm's rebuild, not the split's own head materialization. This is the focused acceptance fixture for continuation scalar replacement.
#[test]
fn a_loop_carried_product_erases_through_the_chain() {
    let (mut module, ..) = loop_module();
    optimize(&mut module);

    let survivors = module
        .nodes()
        .iter()
        .flatten()
        .filter(|node| {
            matches!(
                node,
                Node::LetValue {
                    value: ValueExpr::Tuple(atoms),
                    ..
                } if atoms.len() == 2
            )
        })
        .count();
    assert_eq!(
        survivors, 0,
        "the product travels as fields on every path:\n{module}",
    );
}

/// A parameter that sometimes receives a call result is not a candidate: the forward half declines what the backward half would admit.
#[test]
fn a_mixed_origin_is_declined() {
    let mut module = Module::default();
    let built = module.add_value(Some("built".into()));
    let landed = module.add_value(Some("landed".into()));
    let read = module.add_value(Some("read".into()));
    let received = module.add_value(Some("received".into()));
    let argument = module.add_value(Some("argument".into()));

    let callee_param = module.add_value(Some("callee/param".into()));
    let callee = module.reserve_function();
    let callee_ret = module.reserve_continuation();
    let callee_exit = module.add_node(halt_zero());
    module.define_function(
        callee,
        Function {
            lineage: None,
            debug_name: Some("callee".into()),
            params: vec![callee_param],
            return_cont: callee_ret,
            body: callee_exit,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let caller = module.reserve_function();
    let caller_ret = module.reserve_continuation();
    let join = module.reserve_continuation();
    let resume = module.reserve_continuation();

    let join_exit = module.add_node(halt_zero());
    let project = module.add_node(Node::LetIntrinsic {
        result: read,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(landed)],
        next: join_exit,
    });
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: Some("join".into()),
            params: vec![landed],
            body: project,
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
        callee: Callee::Known(callee),
        args: vec![Atom::Value(argument)],
        return_to: resume,
    });
    let split_paths = module.add_node(Node::Switch {
        scrutinee: Atom::Value(argument),
        cases: [(
            0,
            Edge {
                target: join,
                args: vec![Atom::Value(built)],
            },
        )]
        .into(),
        default: None,
    });
    let _ = call;
    let build = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
            Atom::Literal(Literal::Nat(Natural::from(2u32))),
        ]),
        next: split_paths,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![join, resume],
        body: build,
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

    assert!(
        !split_parameters(&mut module),
        "a call result reaches the join, so no split is admissible",
    );
}

/// The loop-carried flow of two widths: a one-tuple enters the header and a four-tuple circulates through it, so no exact product describes the parameter. Explication builds this shape from structural tuples alone — a large elimination whose arms build tuples of different arity — since every construction of a family is padded to its row.
fn variant_loop_module() -> (Module, ContinuationId, ValueId) {
    let mut module = Module::default();
    let narrow = module.add_value(Some("narrow".into()));
    let wide = module.add_value(Some("wide".into()));
    let carried = module.add_value(Some("carried".into()));
    let tag = module.add_value(Some("tag".into()));
    let out = module.add_value(Some("out".into()));
    let result = module.add_value(Some("result".into()));

    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let header = module.reserve_continuation();
    let exit = module.reserve_continuation();

    // exit(out): result = out.0; return result
    let deliver = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(result)],
    }));
    let take = module.add_node(Node::LetIntrinsic {
        result,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(out)],
        next: deliver,
    });
    module.define_continuation(
        exit,
        Continuation {
            lineage: None,
            debug_name: Some("exit".into()),
            params: vec![out],
            body: take,
            terminates: false,
        },
    );

    // header(carried): tag = carried.0; switch tag { 0 => wide = (1, 7, 8, 9); header(wide), _ => exit(carried) }
    let spin = module.add_node(Node::Switch {
        scrutinee: Atom::Value(tag),
        cases: [(
            0,
            Edge {
                target: header,
                args: vec![Atom::Value(wide)],
            },
        )]
        .into(),
        default: Some(Edge {
            target: exit,
            args: vec![Atom::Value(carried)],
        }),
    });
    let build = module.add_node(Node::LetValue {
        result: wide,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
            Atom::Literal(Literal::Nat(Natural::from(7u32))),
            Atom::Literal(Literal::Nat(Natural::from(8u32))),
            Atom::Literal(Literal::Nat(Natural::from(9u32))),
        ]),
        next: spin,
    });
    let dispatch = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(carried)],
        next: build,
    });
    module.define_continuation(
        header,
        Continuation {
            lineage: None,
            debug_name: Some("header".into()),
            params: vec![carried],
            body: dispatch,
            terminates: false,
        },
    );

    // main(): narrow = (0); header(narrow)
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: vec![Atom::Value(narrow)],
    }));
    let plant = module.add_node(Node::LetValue {
        result: narrow,
        value: ValueExpr::Tuple(vec![Atom::Literal(Literal::Nat(Natural::from(0u32)))]),
        next: enter,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![header, exit],
        body: plant,
    });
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
    (module, header, narrow)
}

/// One invocation splits the variant header at the widest constructor: a discriminant slot and three payload slots, the group recorded, and the narrow entry edge carrying its one field followed by filler.
#[test]
fn a_variant_splits_at_its_widest_constructor_with_per_edge_filler() {
    let (mut module, header, narrow) = variant_loop_module();
    module.verify().expect("the fixture is well-formed");

    assert!(split_parameters(&mut module));
    module
        .verify()
        .expect("the split preserves well-formedness");

    assert_eq!(
        module
            .continuation(header)
            .expect("the header survives")
            .params
            .len(),
        4,
        "the region travels as its widest constructor: one discriminant slot and three payload slots",
    );
    assert_eq!(
        module.field_groups().get(&header),
        Some(&vec![FieldGroup { start: 0, width: 4 }]),
    );

    // The entry edge reads the one field its own construction carries, and fills the other three.
    let entry = module
        .nodes()
        .iter()
        .flatten()
        .find_map(|node| match node {
            Node::ApplyCont(edge) if edge.target == header => Some(edge.args.clone()),
            _ => None,
        })
        .expect("the entry edge survives");
    assert_eq!(entry.len(), 4, "the edge carries the region's width");
    assert!(
        matches!(entry[0], Atom::Value(_)),
        "slot zero is the narrow constructor's own field: {entry:?}",
    );
    assert!(
        entry[1..].iter().all(|atom| matches!(atom, Atom::Filler)),
        "and the slots it does not carry are filler: {entry:?}",
    );

    // Nothing projects past what the narrow construction holds — the reads inserted above the jump are exactly its own.
    let past = module
        .nodes()
        .iter()
        .flatten()
        .filter(|node| {
            matches!(
                node,
                Node::LetIntrinsic { op: Intrinsic::TupleGet(index), args, .. }
                    if *index >= 1 && matches!(args.as_slice(), [Atom::Value(value)] if *value == narrow)
            )
        })
        .count();
    assert_eq!(
        past, 0,
        "no read reaches past the narrow constructor:\n{module}"
    );
}

/// The full chain erases the variant: after optimization no tuple construction survives at either width, the discriminant having become a parameter the switch reads directly.
#[test]
fn a_loop_carried_variant_erases_through_the_chain() {
    let (mut module, ..) = variant_loop_module();
    optimize(&mut module);

    let survivors = module
        .nodes()
        .iter()
        .flatten()
        .filter(|node| {
            matches!(
                node,
                Node::LetValue {
                    value: ValueExpr::Tuple(_),
                    ..
                }
            )
        })
        .count();
    assert_eq!(
        survivors, 0,
        "the variant travels as fields on every path:\n{module}",
    );
}

/// A known function whose argument is *itself* a merged flow — tuples of two widths joining after a branch before the call.
fn merged_argument_module() -> (Module, FunctionId, ValueId) {
    let mut module = Module::default();
    let callee_param = module.add_value(Some("callee/param".into()));
    let callee_read = module.add_value(Some("callee/read".into()));
    let callee = module.reserve_function();
    let callee_ret = module.reserve_continuation();

    // callee(r): x = r.0; return x
    let callee_return = module.add_node(Node::ApplyCont(Edge {
        target: callee_ret,
        args: vec![Atom::Value(callee_read)],
    }));
    let callee_body = module.add_node(Node::LetIntrinsic {
        result: callee_read,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(callee_param)],
        next: callee_return,
    });
    module.define_function(
        callee,
        Function {
            lineage: None,
            debug_name: Some("callee".into()),
            params: vec![callee_param],
            return_cont: callee_ret,
            body: callee_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let narrow = module.add_value(Some("narrow".into()));
    let wide = module.add_value(Some("wide".into()));
    let merged = module.add_value(Some("merged".into()));
    let received = module.add_value(Some("received".into()));
    let scrutinee = module.add_value(Some("scrutinee".into()));
    let caller = module.reserve_function();
    let caller_ret = module.reserve_continuation();
    let join = module.reserve_continuation();
    let resume = module.reserve_continuation();

    let done = module.add_node(Node::ApplyCont(Edge {
        target: caller_ret,
        args: vec![Atom::Value(received)],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params: vec![received],
            body: done,
            terminates: false,
        },
    );

    // join(merged): callee(merged) -> resume
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(callee),
        args: vec![Atom::Value(merged)],
        return_to: resume,
    });
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: Some("join".into()),
            params: vec![merged],
            body: call,
            terminates: false,
        },
    );

    // caller(scrutinee): narrow = (1); wide = (0, 5); switch scrutinee { 0 => join(wide), _ => join(narrow) }
    let pick = module.add_node(Node::Switch {
        scrutinee: Atom::Value(scrutinee),
        cases: [(
            0,
            Edge {
                target: join,
                args: vec![Atom::Value(wide)],
            },
        )]
        .into(),
        default: Some(Edge {
            target: join,
            args: vec![Atom::Value(narrow)],
        }),
    });
    let build_wide = module.add_node(Node::LetValue {
        result: wide,
        value: ValueExpr::Tuple(vec![
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
            Atom::Literal(Literal::Nat(Natural::from(5u32))),
        ]),
        next: pick,
    });
    let build_narrow = module.add_node(Node::LetValue {
        result: narrow,
        value: ValueExpr::Tuple(vec![Atom::Literal(Literal::Nat(Natural::from(1u32)))]),
        next: build_wide,
    });
    let scope = module.add_node(Node::LetCont {
        continuations: vec![join, resume],
        body: build_narrow,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![callee],
        body: scope,
    });
    module.define_function(
        caller,
        Function {
            lineage: None,
            debug_name: Some("caller".into()),
            params: vec![scrutinee],
            return_cont: caller_ret,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(caller);
    (module, callee, callee_param)
}

/// Every projection in `module` that reads a visible construction, paired with that construction's arity. A read past the arity is the miscompile a site-blind width would produce: `$tuple/n` extends `$tuple/(n-1)`, so the emitter casts a projection's operand to the tuple type of `index + 1` and a narrower object fails that cast at runtime rather than at build time.
fn projections_within_bounds(module: &Module) -> bool {
    let built = module
        .nodes()
        .iter()
        .flatten()
        .filter_map(|node| match node {
            Node::LetValue {
                result,
                value: ValueExpr::Tuple(atoms),
                ..
            } => Some((*result, atoms.len())),
            _ => None,
        })
        .collect::<std::collections::BTreeMap<_, _>>();
    module.nodes().iter().flatten().all(|node| match node {
        Node::LetIntrinsic {
            op: Intrinsic::TupleGet(index),
            args,
            ..
        } => match args.as_slice() {
            [Atom::Value(value)] => built.get(value).is_none_or(|arity| *index < *arity),
            _ => true,
        },
        _ => true,
    })
}

/// A call site whose argument merges two widths cannot be taken apart there, because no fixed number of projections is right on both paths — and the narrow one would be read past its end.
///
/// **A runtime failure stands behind it.** Splitting at the region's widest width and projecting every edge at that width compiles cleanly, verifies cleanly, and traps at run time, reading the one-tuple past its end. The decline is not permanent: the merging join is a region of its own, and once it is split the call's argument is a materialization of one settled width.
#[test]
fn a_call_whose_argument_merges_widths_is_declined_until_the_merge_is_split() {
    let (mut module, callee, param) = merged_argument_module();
    module.verify().expect("the fixture is well-formed");
    assert!(
        !split_workers(&mut module),
        "the argument's own flow merges a one-tuple and a two-tuple, so the call site cannot say how many fields to read",
    );

    // Splitting the merging join first settles the argument, and the worker split then follows.
    assert!(split_parameters(&mut module));
    assert!(
        split_workers(&mut module),
        "with the merge materialized at one width, the callee's parameter travels as fields",
    );
    assert_eq!(
        module
            .function(callee)
            .expect("the callee survives")
            .params
            .len(),
        2,
    );
    assert!(
        !module
            .function(callee)
            .expect("the callee survives")
            .params
            .contains(&param),
    );
    module.verify().expect("both splits preserve the module");
    assert!(
        projections_within_bounds(&module),
        "no projection reads past the construction it is applied to:\n{module}",
    );
}

/// The whole chain over the same fixture: it optimizes, it verifies, and nothing reads past a construction it can see.
#[test]
fn a_merged_argument_optimizes_without_reading_past_a_construction() {
    let (mut module, ..) = merged_argument_module();
    optimize(&mut module);
    module.verify().expect("the optimized module verifies");
    assert!(
        projections_within_bounds(&module),
        "no projection reads past the construction it is applied to:\n{module}",
    );
}

/// The verifier holds the record to the parameter list: a group past the parameters is an invariant break, not a curiosity.
#[test]
fn the_verifier_rejects_a_stale_record() {
    let (mut module, _, header, _) = loop_module();
    module.record_split(header, 0, 9);
    assert!(module.verify().is_err());
}

/// The record survives the optimizer's own reshaping: after the full fixpoint — dead parameters removed, continuations pruned or inlined — every surviving group still lies inside its continuation's parameter list, which is exactly what the verifier holds.
#[test]
fn optimization_maintains_every_record() {
    let (mut module, ..) = loop_module();
    assert!(split_parameters(&mut module));
    optimize(&mut module);
    module.verify().expect("the optimized module verifies");
}

/// Define `header` as one suffix walk: its parameter is a window, each iteration reads the window's head and loops on its tail slice while `scrutinee` is zero, and hands the head to `exit` otherwise.
fn define_walk(
    module: &mut Module,
    header: crate::ContinuationId,
    scrutinee: ValueId,
    exit: crate::ContinuationId,
) {
    let window = module.add_value(Some("window".into()));
    let length = module.add_value(Some("length".into()));
    let head = module.add_value(Some("head".into()));
    let tail = module.add_value(Some("tail".into()));

    let spin = module.add_node(Node::Switch {
        scrutinee: Atom::Value(scrutinee),
        cases: [(
            0,
            Edge {
                target: header,
                args: vec![Atom::Value(tail)],
            },
        )]
        .into(),
        default: Some(Edge {
            target: exit,
            args: vec![Atom::Value(head)],
        }),
    });
    // A *suffix*, which is what explication's peel writes: no count operand, so the fixture exercises the shape the compiler actually produces.
    let slice = module.add_node(Node::LetIntrinsic {
        result: tail,
        op: Intrinsic::BytesRest,
        args: vec![
            Atom::Value(window),
            Atom::Literal(Literal::Nat(Natural::from(1u32))),
        ],
        next: spin,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: head,
        op: Intrinsic::BytesGet,
        args: vec![
            Atom::Value(window),
            Atom::Literal(Literal::Nat(Natural::from(0u32))),
        ],
        next: slice,
    });
    let measure = module.add_node(Node::LetIntrinsic {
        result: length,
        op: Intrinsic::BytesLen,
        args: vec![Atom::Value(window)],
        next: read,
    });
    module.define_continuation(
        header,
        Continuation {
            lineage: None,
            debug_name: Some("header".into()),
            params: vec![window],
            body: measure,
            terminates: false,
        },
    );
}

/// The suffix walk in miniature: a rope enters a loop as a whole window, each iteration reads its head and recurses on its tail slice. After the window split the loop carries `(base, offset, length)`, the slice is an extent guard plus an offset sum, and no physical view is ever constructed.
fn walk_module() -> (Module, crate::ContinuationId) {
    let mut module = Module::default();
    let rope = module.add_value(Some("rope".into()));
    let scrutinee = module.add_value(Some("scrutinee".into()));

    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let header = module.reserve_continuation();

    define_walk(&mut module, header, scrutinee, return_cont);
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: vec![Atom::Value(rope)],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![header],
        body: enter,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![rope, scrutinee],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);
    (module, header)
}

/// Two suffix walks one after the other, each over a rope of its own: the first hands its head to a continuation that enters the second, whose head is the answer. Two regions, neither reaching a position of the other.
fn two_walks_module() -> (Module, [crate::ContinuationId; 2]) {
    let mut module = Module::default();
    let first = module.add_value(Some("first".into()));
    let second = module.add_value(Some("second".into()));
    let scrutinee = module.add_value(Some("scrutinee".into()));
    let passed = module.add_value(Some("passed".into()));

    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let headers = [module.reserve_continuation(), module.reserve_continuation()];
    let between = module.reserve_continuation();

    define_walk(&mut module, headers[0], scrutinee, between);
    define_walk(&mut module, headers[1], scrutinee, return_cont);
    let onward = module.add_node(Node::ApplyCont(Edge {
        target: headers[1],
        args: vec![Atom::Value(second)],
    }));
    module.define_continuation(
        between,
        Continuation {
            lineage: None,
            debug_name: Some("between".into()),
            params: vec![passed],
            body: onward,
            terminates: false,
        },
    );
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: headers[0],
        args: vec![Atom::Value(first)],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![headers[0], between, headers[1]],
        body: enter,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![first, second, scrutinee],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);
    (module, headers)
}

/// One invocation virtualizes the whole region: three window parameters under a recorded group, the slice gone in favour of a guarded extent, the read reaching the base, and the entry opening the rope as its own whole window.
#[test]
fn a_suffix_walk_virtualizes_its_windows() {
    let (mut module, header) = walk_module();
    module.verify().expect("the fixture is well-formed");

    assert!(super::split_windows(&mut module));
    module
        .verify()
        .expect("the window split preserves well-formedness");

    let definition = module.continuation(header).expect("the header survives");
    assert_eq!(definition.params.len(), 3, "one window became three fields");
    assert_eq!(
        module.field_groups().get(&header),
        Some(&vec![FieldGroup { start: 0, width: 3 }]),
        "and the split is recorded",
    );

    // Counted over *every* window-producing shape, not just the one this fixture happens to build: an assertion that a form has vanished passes vacuously the moment explication stops writing that form.
    let mut slices = 0;
    let mut extents = 0;
    for node in module.nodes().iter().flatten() {
        if let Node::LetIntrinsic { op, .. } = node {
            match op {
                Intrinsic::BytesSlice
                | Intrinsic::BytesRest
                | Intrinsic::ListSlice
                | Intrinsic::ListRest => slices += 1,
                Intrinsic::WindowExtent => extents += 1,
                _ => {}
            }
        }
    }
    assert_eq!(slices, 0, "no physical view is ever prepared:\n{module}");
    assert_eq!(
        extents, 1,
        "the eager bounds trap stays, as the extent guard"
    );
}

/// A look at a part of a text with no loop around it: `main` cuts `count` bytes past the first, cuts the first of those off, and leaves with a byte of what is left, or with what is left itself where it is `kept`.
fn glance_module(kept: bool) -> Module {
    let mut module = Module::default();
    let [text, count, part, rest, byte] =
        ["text", "count", "part", "rest", "byte"].map(|name| module.add_value(Some(name.into())));
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();

    let left = match kept {
        true => rest,
        false => byte,
    };
    let leave = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(left)],
    }));
    let read = module.add_node(Node::LetIntrinsic {
        result: byte,
        op: Intrinsic::BytesGet,
        args: vec![Atom::Value(rest), nat(0)],
        next: leave,
    });
    let onward = module.add_node(Node::LetIntrinsic {
        result: rest,
        op: Intrinsic::BytesRest,
        args: vec![Atom::Value(part), nat(1)],
        next: read,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: part,
        op: Intrinsic::BytesSlice,
        args: vec![Atom::Value(text), nat(1), Atom::Value(count)],
        next: onward,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![text, count],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);

    module
}

/// A part of a text that is read and never kept is a window with no loop around it: no view is made, and each slice leaves its guard. One that leaves the function is cut, and so is what it is cut from.
#[test]
fn a_part_that_is_only_read_is_never_cut() {
    for (kept, slices, extents) in [(false, 0, 2), (true, 2, 0)] {
        let mut module = glance_module(kept);
        module.verify().expect("the fixture is well-formed");

        assert_eq!(super::split_windows(&mut module), !kept, "{module}");
        module
            .verify()
            .expect("the window split preserves well-formedness");
        let counted = |counted: fn(Intrinsic) -> bool| {
            module
                .live_nodes()
                .filter(|(_, node)| matches!(node, Node::LetIntrinsic { op, .. } if counted(*op)))
                .count()
        };
        assert_eq!(
            counted(|op| matches!(op, Intrinsic::BytesSlice | Intrinsic::BytesRest)),
            slices,
            "{module}"
        );
        assert_eq!(
            counted(|op| op == Intrinsic::WindowExtent),
            extents,
            "{module}"
        );
    }
}

/// A walk that cuts its next text from the whole one, right after it cut a part of the text in hand.
fn recut_module() -> Module {
    let mut module = Module::default();
    let [text, count, left, rest, part, byte] = ["text", "count", "left", "rest", "part", "byte"]
        .map(|name| module.add_value(Some(name.into())));
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let walk = module.reserve_continuation();

    let turn = module.add_node(Node::Switch {
        scrutinee: Atom::Value(count),
        cases: [(
            0,
            Edge {
                target: return_cont,
                args: vec![Atom::Value(byte)],
            },
        )]
        .into_iter()
        .collect(),
        default: Some(Edge {
            target: walk,
            args: vec![Atom::Value(part)],
        }),
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: byte,
        op: Intrinsic::BytesGet,
        args: vec![Atom::Value(rest), nat(0)],
        next: turn,
    });
    let cut = module.add_node(Node::LetIntrinsic {
        result: part,
        op: Intrinsic::BytesSlice,
        args: vec![Atom::Value(text), nat(1), Atom::Value(count)],
        next: read,
    });
    let onward = module.add_node(Node::LetIntrinsic {
        result: rest,
        op: Intrinsic::BytesRest,
        args: vec![Atom::Value(left), nat(1)],
        next: cut,
    });
    module.define_continuation(
        walk,
        Continuation {
            lineage: None,
            debug_name: Some("walk".into()),
            params: vec![left],
            body: onward,
            terminates: false,
        },
    );
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: walk,
        args: vec![Atom::Value(text)],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![walk],
        body: enter,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![text, count],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);

    module
}

/// A slice that stands right before the cut its region starts at goes on to the length read put ahead of that cut: a walk that cuts its next text from the whole one keeps every read it makes on a path.
#[test]
fn a_walk_that_cuts_its_next_text_from_the_whole_one_keeps_every_read() {
    let mut module = recut_module();
    module.verify().expect("the fixture is well-formed");
    assert!(super::split_windows(&mut module), "{module}");
    module
        .verify()
        .expect("the window split preserves well-formedness");
}

/// One invocation virtualizes every region the module admits: each of two walks carries its three fields under a recorded group, no physical view is left for either, and a second invocation finds nothing to do.
#[test]
fn one_call_virtualizes_every_region_it_admits() {
    let (mut module, headers) = two_walks_module();
    module.verify().expect("the fixture is well-formed");

    assert!(super::split_windows(&mut module));
    module
        .verify()
        .expect("the window split preserves well-formedness");

    for header in headers {
        let definition = module.continuation(header).expect("the header survives");
        assert_eq!(
            definition.params.len(),
            3,
            "each window became three fields"
        );
        assert_eq!(
            module.field_groups().get(&header),
            Some(&vec![FieldGroup { start: 0, width: 3 }]),
            "and each split is recorded",
        );
    }
    let slices = module
        .nodes()
        .iter()
        .flatten()
        .filter(|node| {
            matches!(
                node,
                Node::LetIntrinsic {
                    op: Intrinsic::BytesSlice
                        | Intrinsic::BytesRest
                        | Intrinsic::ListSlice
                        | Intrinsic::ListRest,
                    ..
                }
            )
        })
        .count();
    assert_eq!(
        slices, 0,
        "no physical view is left to either walk:\n{module}"
    );
    assert!(
        !super::split_windows(&mut module),
        "and no region is left for a second call",
    );
}

/// A region with one hostile use — the window escaping into a return — is declined whole, the documented limit.
#[test]
fn a_window_region_with_a_hostile_use_declines() {
    let (mut module, header) = walk_module();
    // Return the window itself on the default edge instead of the head: an escape through the return interface.
    let escape = module
        .continuation(header)
        .expect("the header is live")
        .params[0];
    let mut hostile = None;
    for (id, node) in module.nodes().iter().enumerate() {
        if let Some(Node::Switch {
            default: Some(_), ..
        }) = node
        {
            hostile = Some(crate::NodeId(id as u32));
        }
    }
    let hostile = hostile.expect("the fixture switches");
    let Some(Node::Switch {
        scrutinee,
        cases,
        default: Some(default),
    }) = module.node(hostile).cloned()
    else {
        unreachable!()
    };
    let mut default = default;
    default.args = vec![Atom::Value(escape)];
    module.set_node(
        hostile,
        Node::Switch {
            scrutinee,
            cases,
            default: Some(default),
        },
    );

    assert!(
        !super::split_windows(&mut module),
        "a window returned through the sentinel is not a candidate",
    );
}

/// `main` calls `consume(r)` twice with a construction of `row` each time — once full, once padded with a filler in slot 1 — and `consume` reads slot 1 under the tag.
fn row_consumer(slots: Vec<Slot>, pad_second: bool) -> (Module, FunctionId) {
    let mut module = Module::default();
    let row = module.add_row(Row {
        debug_name: Some("Thing".into()),
        slots,
    });
    let param = module.add_value(Some("c".into()));
    let read = module.add_value(Some("read".into()));
    let consume = module.reserve_function();
    let consume_ret = module.reserve_continuation();
    let done = module.add_node(Node::ApplyCont(Edge {
        target: consume_ret,
        args: vec![Atom::Value(read)],
    }));
    let body = module.add_node(Node::LetIntrinsic {
        result: read,
        op: Intrinsic::RowGet(row, 1),
        args: vec![Atom::Value(param)],
        next: done,
    });
    module.define_function(
        consume,
        Function {
            lineage: None,
            debug_name: Some("consume".into()),
            params: vec![param],
            return_cont: consume_ret,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let entry = module.reserve_function();
    let entry_ret = module.reserve_continuation();
    let second = module.add_value(Some("second".into()));
    let first_result = module.add_value(Some("first".into()));
    let second_result = module.add_value(Some("second result".into()));
    let exit = module.add_node(halt(vec![Atom::Value(second_result)]));
    let second_resume = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![second_result],
        body: exit,
        terminates: false,
    });
    let call_second = module.add_node(Node::ApplyFun {
        callee: Callee::Known(consume),
        args: vec![Atom::Value(second)],
        return_to: second_resume,
    });
    let build_second = module.add_node(Node::LetValue {
        result: second,
        value: ValueExpr::Row(
            row,
            vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                match pad_second {
                    true => Atom::Filler,
                    false => Atom::Literal(Literal::Nat(Natural::from(2u32))),
                },
            ],
        ),
        next: call_second,
    });
    let scope_second = module.add_node(Node::LetCont {
        continuations: vec![second_resume],
        body: build_second,
    });
    let first_resume = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![first_result],
        body: scope_second,
        terminates: false,
    });
    let first = module.add_value(Some("first".into()));
    let call_first = module.add_node(Node::ApplyFun {
        callee: Callee::Known(consume),
        args: vec![Atom::Value(first)],
        return_to: first_resume,
    });
    let build_first = module.add_node(Node::LetValue {
        result: first,
        value: ValueExpr::Row(
            row,
            vec![
                Atom::Literal(Literal::Nat(Natural::from(0u32))),
                Atom::Literal(Literal::Nat(Natural::from(7u32))),
            ],
        ),
        next: call_first,
    });
    let scope_first = module.add_node(Node::LetCont {
        continuations: vec![first_resume],
        body: build_first,
    });
    let group = module.add_node(Node::LetFun {
        functions: vec![consume],
        body: scope_first,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: entry_ret,
            body: group,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);
    module.verify().expect("the fixture is well-formed");
    (module, consume)
}

/// A family's parameter is taken apart at its callers exactly as a product's is: a padded slot crosses the function boundary as the null every parameter admits, so a narrower constructor at the call site is no obstacle.
///
/// **A runtime failure stands behind it.** The call site projects every slot of a nullary constructor — the fillers explication pads one with among them — into the worker's parameters, so a non-null parameter would dereference null before the callee dispatches on the tag; every parameter is nullable, which is what admits the split for families. The end-to-end half of this pin is `a_padded_variant_survives_a_split_join_at_run_time`.
#[test]
fn a_family_parameter_is_split_into_a_worker() {
    let (mut module, consume) = row_consumer(vec![Slot::Tag, Slot::Opaque], true);
    assert!(
        split_workers(&mut module),
        "a padded constructor's slot crosses a function boundary as null"
    );
    assert_eq!(module.function(consume).unwrap().params.len(), 2);
    module.verify().expect("the split preserves the module");

    let (mut module, consume) = row_consumer(vec![Slot::Nat, Slot::Nat], false);
    assert!(split_workers(&mut module), "a product row has no padding");
    assert_eq!(module.function(consume).unwrap().params.len(), 2);
    module.verify().expect("the split preserves the module");
}

fn sibling_worker(module: &mut Module, original: FunctionId) -> FunctionId {
    let plan = CopyPlan::functions(module, BTreeSet::from([original]));
    let sibling = copy_bodies(module, plan).functions[&original];
    let entry = module.entry().unwrap();
    let intro = module.function(entry).unwrap().body;
    let Node::LetFun { functions, .. } = module.node_mut(intro).unwrap() else {
        unreachable!()
    };
    functions.push(sibling);
    sibling
}

#[test]
fn independent_workers_split_in_one_invocation() {
    let (mut module, first) = row_consumer(vec![Slot::Nat, Slot::Nat], false);
    let calls = module
        .live_nodes()
        .filter_map(|(id, node)| {
            matches!(node, Node::ApplyFun { callee: Callee::Known(target), .. } if *target == first)
                .then_some(id)
        })
        .collect::<Vec<_>>();
    let second = sibling_worker(&mut module, first);
    let Node::ApplyFun { callee, .. } = module.node_mut(calls[0]).unwrap() else {
        unreachable!()
    };
    *callee = Callee::Known(second);
    module.verify().unwrap();
    assert!(split_workers(&mut module));
    for worker in [first, second] {
        assert_eq!(module.function(worker).unwrap().params.len(), 2);
    }
    module.verify().unwrap();
}

#[test]
fn a_worker_reached_through_a_fresh_rebuild_waits_for_new_origins() {
    let (mut module, first) = row_consumer(vec![Slot::Nat, Slot::Nat], false);
    let second = sibling_worker(&mut module, first);
    let definition = module.function(first).unwrap();
    let param = definition.params[0];
    let ret = definition.return_cont;
    let Node::LetIntrinsic { next, .. } = *module.node(definition.body).unwrap() else {
        unreachable!()
    };
    module.set_node(
        next,
        Node::ApplyFun {
            callee: Callee::Known(second),
            args: vec![Atom::Value(param)],
            return_to: ret,
        },
    );
    module.verify().unwrap();
    assert!(split_workers(&mut module));
    assert_eq!(module.function(first).unwrap().params.len(), 2);
    assert_eq!(module.function(second).unwrap().params.len(), 1);
    module.verify().unwrap();
    assert!(split_workers(&mut module));
    assert_eq!(module.function(second).unwrap().params.len(), 2);
    module.verify().unwrap();
}

#[test]
fn multiple_aggregate_parameters_split_without_shifting_each_others_positions() {
    let (mut module, worker) = row_consumer(vec![Slot::Nat, Slot::Nat], false);
    let body = module.function(worker).unwrap().body;
    let Node::LetIntrinsic {
        result: left,
        op: Intrinsic::RowGet(row, _),
        next,
        ..
    } = *module.node(body).unwrap()
    else {
        unreachable!()
    };
    let other = module.add_value(None);
    let right = module.add_value(None);
    let sum = module.add_value(None);
    module[worker].params.push(other);
    let Node::ApplyCont(edge) = module.node_mut(next).unwrap() else {
        unreachable!()
    };
    edge.args = vec![Atom::Value(sum)];
    let add = module.add_node(Node::LetIntrinsic {
        result: sum,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(left), Atom::Value(right)],
        next,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: right,
        op: Intrinsic::RowGet(row, 1),
        args: vec![Atom::Value(other)],
        next: add,
    });
    let Node::LetIntrinsic { next, .. } = module.node_mut(body).unwrap() else {
        unreachable!()
    };
    *next = read;
    let calls = module.live_nodes().filter_map(|(id, node)| {
        matches!(node, Node::ApplyFun { callee: Callee::Known(target), .. } if *target == worker).then_some(id)
    }).collect::<Vec<_>>();
    for caller in calls {
        let value = module.add_value(None);
        let build = module.add_node(Node::LetValue {
            result: value,
            value: ValueExpr::Row(
                row,
                vec![
                    Atom::Literal(Literal::Nat(Natural::from(3u32))),
                    Atom::Literal(Literal::Nat(Natural::from(13u32))),
                ],
            ),
            next: caller,
        });
        let predecessor = module
            .live_nodes()
            .find_map(|(id, node)| {
                matches!(node, Node::LetValue { next, .. } if *next == caller && id != build)
                    .then_some(id)
            })
            .unwrap();
        let Node::LetValue { next, .. } = module.node_mut(predecessor).unwrap() else {
            unreachable!()
        };
        *next = build;
        let Node::ApplyFun { args, .. } = module.node_mut(caller).unwrap() else {
            unreachable!()
        };
        args.push(Atom::Value(value));
    }
    module.verify().unwrap();
    assert!(split_workers(&mut module));
    assert_eq!(module.function(worker).unwrap().params.len(), 4);
    module.verify().unwrap();
    assert!(!split_workers(&mut module));
}

#[test]
fn a_worker_backedge_projects_its_own_rebuilt_parameter() {
    let (mut module, worker) = row_consumer(vec![Slot::Nat, Slot::Nat], false);
    let definition = module.function(worker).unwrap();
    let param = definition.params[0];
    let ret = definition.return_cont;
    let body = definition.body;
    let Node::LetIntrinsic {
        result: read, next, ..
    } = *module.node(body).unwrap()
    else {
        unreachable!()
    };
    let backedge = module.add_node(Node::ApplyFun {
        callee: Callee::Known(worker),
        args: vec![Atom::Value(param)],
        return_to: ret,
    });
    let repeat = module.add_continuation(Continuation {
        lineage: None,
        debug_name: None,
        params: vec![],
        body: backedge,
        terminates: false,
    });
    module.set_node(
        next,
        Node::Switch {
            scrutinee: Atom::Value(read),
            cases: BTreeMap::from([(
                0,
                Edge {
                    target: ret,
                    args: vec![Atom::Value(read)],
                },
            )]),
            default: Some(Edge {
                target: repeat,
                args: vec![],
            }),
        },
    );
    let scope = module.add_node(Node::LetCont {
        continuations: vec![repeat],
        body,
    });
    module[worker].body = scope;
    module.verify().unwrap();
    assert!(split_workers(&mut module));
    let Node::ApplyFun { args, .. } = module.node(backedge).unwrap() else {
        unreachable!()
    };
    assert_eq!(args.len(), 2);
    module.verify().unwrap();
}

/// A filler brought into a region is no rope, and no length is made up for it: the region is left whole.
#[test]
fn a_window_region_a_filler_enters_is_left_whole() {
    let (mut module, header) = walk_module();
    let entries = module
        .live_nodes()
        .filter_map(|(id, node)| match node {
            Node::ApplyCont(edge) if edge.target == header => Some(id),
            _ => None,
        })
        .collect::<Vec<_>>();
    for entry in entries {
        if let Some(Node::ApplyCont(edge)) = module.node_mut(entry) {
            edge.args[0] = Atom::Filler;
        }
    }
    module.verify().expect("the fixture is well-formed");

    assert!(!super::split_windows(&mut module));
}

/// What the arm that does not walk the window does with it.
#[derive(Clone, Copy)]
enum OtherArm {
    LeavesUnread,
    ReadsItsLength,
    ReadsItsLengthAfterACall,
    IsUnreachable,
}

/// A suffix walk that tests a tag beside its window before it reads it, as a loop over a family that travels as its fields does: one arm walks, the other does what `other` says, and the rope the entry hands in states `shape`.
fn tagged_walk_module(other: OtherArm, shape: Option<BinderShape>) -> Module {
    let mut module = Module::default();
    let rope = module.add_value_def(ValueDef {
        debug_name: Some("rope".into()),
        shape,
    });
    let [tag, held, window, length, tail] =
        ["tag", "held", "window", "length", "tail"].map(|name| module.add_value(Some(name.into())));
    let function = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let [header, walk, rest, resumed] = [(); 4].map(|()| module.reserve_continuation());
    let nat = |value: u32| Atom::Literal(Literal::Nat(Natural::from(value)));
    let continuation = |name: &str, params: Vec<ValueId>, body: NodeId| Continuation {
        lineage: None,
        debug_name: Some(name.into()),
        params,
        body,
        terminates: false,
    };

    let again = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: vec![Atom::Value(held), Atom::Value(tail)],
    }));
    let slice = module.add_node(Node::LetIntrinsic {
        result: tail,
        op: Intrinsic::BytesRest,
        args: vec![Atom::Value(window), nat(1)],
        next: again,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: length,
        op: Intrinsic::BytesLen,
        args: vec![Atom::Value(window)],
        next: slice,
    });
    module.define_continuation(walk, continuation("walk", vec![], read));

    let answer_length = |module: &mut Module| {
        let measured = module.add_value(Some("measured".into()));
        let answer = module.add_node(Node::ApplyCont(Edge {
            target: return_cont,
            args: vec![Atom::Value(measured)],
        }));
        module.add_node(Node::LetIntrinsic {
            result: measured,
            op: Intrinsic::BytesLen,
            args: vec![Atom::Value(window)],
            next: answer,
        })
    };
    let (body, resumes) = match other {
        OtherArm::LeavesUnread => (
            module.add_node(Node::ApplyCont(Edge {
                target: return_cont,
                args: vec![nat(0)],
            })),
            false,
        ),
        OtherArm::ReadsItsLength => (answer_length(&mut module), false),
        OtherArm::ReadsItsLengthAfterACall => {
            let after = answer_length(&mut module);
            let called = module.add_value(Some("called".into()));
            module.define_continuation(resumed, continuation("resumed", vec![called], after));
            (
                module.add_node(Node::ApplyFun {
                    callee: Callee::Known(function),
                    args: vec![Atom::Value(rope), Atom::Value(held)],
                    return_to: resumed,
                }),
                true,
            )
        }
        OtherArm::IsUnreachable => (module.add_node(Node::Unreachable), false),
    };
    let body = match resumes {
        true => module.add_node(Node::LetCont {
            continuations: vec![resumed],
            body,
        }),
        false => body,
    };
    module.define_continuation(rest, continuation("rest", vec![], body));

    let test = module.add_node(Node::Switch {
        scrutinee: Atom::Value(held),
        cases: [(
            0,
            Edge {
                target: rest,
                args: vec![],
            },
        )]
        .into(),
        default: Some(Edge {
            target: walk,
            args: vec![],
        }),
    });
    let arms = module.add_node(Node::LetCont {
        continuations: vec![walk, rest],
        body: test,
    });
    module.define_continuation(header, continuation("header", vec![held, window], arms));
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: vec![Atom::Value(tag), Atom::Value(rope)],
    }));
    let body = module.add_node(Node::LetCont {
        continuations: vec![header],
        body: enter,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![rope, tag],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(function);
    module
}

/// Opening a window reads its length above the jump into the loop, ahead of every test the loop makes, so a loop keeps its rope whole where a path leaves it unread: the slot may hold what another constructor put there. A read past a call is no licence either, since the call may never come back.
#[test]
fn a_window_is_opened_only_where_every_path_reads_it_before_a_call() {
    for (other, opened) in [
        (OtherArm::LeavesUnread, false),
        (OtherArm::ReadsItsLengthAfterACall, false),
        (OtherArm::ReadsItsLength, true),
        (OtherArm::IsUnreachable, true),
    ] {
        let mut module = tagged_walk_module(other, None);
        module.verify().expect("the fixture is well-formed");
        assert_eq!(super::split_windows(&mut module), opened, "{module}");
        module
            .verify()
            .expect("the window split preserves well-formedness");
    }
}

/// [`tagged_walk_module`]'s walk, entered from a switch on its tag whose other arm returns without the rope: the module, its `main` and the loop's header.
fn walk_entered_from_a_switch() -> (Module, FunctionId, ContinuationId) {
    let mut module = tagged_walk_module(OtherArm::ReadsItsLength, None);
    let main = module.entry().expect("the fixture has an entry");
    let entry = module.function(main).expect("the entry is live");
    let (tag, return_cont) = (entry.params[1], entry.return_cont);
    let Node::LetCont { body: enter, .. } = module[entry.body] else {
        panic!("the fixture binds its loop");
    };
    let Node::ApplyCont(walked) = module[enter].clone() else {
        panic!("the loop is entered by a jump");
    };
    let header = walked.target;
    module.set_node(
        enter,
        Node::Switch {
            scrutinee: Atom::Value(tag),
            cases: [(
                0,
                Edge {
                    target: return_cont,
                    args: vec![Atom::Literal(Literal::Nat(Natural::zero()))],
                },
            )]
            .into(),
            default: Some(walked),
        },
    );
    (module, main, header)
}

/// A read every path of the loop makes stops no run that enters the loop, and says nothing of a run that takes the switch's other arm, where the rope's slot may hold what another constructor put there. So the window of a loop a switch's edge enters is opened on that edge, and nothing is read above the switch.
#[test]
fn a_window_a_switch_enters_is_opened_on_its_edge_alone() {
    let (mut module, main, header) = walk_entered_from_a_switch();
    module.verify().expect("the fixture is well-formed");
    let entry = module.function(main).expect("the entry is live");
    let (rope, mut above) = (entry.params[0], entry.body);

    assert!(super::split_windows(&mut module), "{module}");
    module
        .verify()
        .expect("the window split preserves well-formedness");

    let edge = loop {
        let node = &module[above];
        assert!(
            !matches!(node, Node::LetIntrinsic { .. }),
            "a read stands above the switch:\n{module}"
        );
        if let Node::Switch {
            default: Some(edge),
            ..
        } = node
        {
            break edge;
        }
        above = node.successor().expect("the switch ends its chain");
    };
    let Node::LetIntrinsic {
        op: Intrinsic::BytesLen,
        args,
        next,
        ..
    } = &module[module[edge.target].body]
    else {
        panic!("the edge has a landing that measures the rope:\n{module}");
    };
    assert_eq!(args.as_slice(), [Atom::Value(rope)]);
    assert!(
        matches!(&module[*next], Node::ApplyCont(taken) if taken.target == header),
        "the landing goes on into the loop:\n{module}"
    );
}

/// What the entry's rope parameter's binder states holds in every run that reaches its scope, so its walk opens its window though the host may hand anything and its loop tests its tag first; unstated, or stated a list, the same walk keeps its rope whole.
#[test]
fn a_window_is_opened_over_a_parameter_its_binder_states_a_text_whatever_its_loop_tests_first() {
    for (shape, opened) in [
        (Some(BinderShape::Bytes), true),
        (Some(BinderShape::List), false),
        (None, false),
    ] {
        let mut module = tagged_walk_module(OtherArm::LeavesUnread, shape);
        module.verify().expect("the fixture is well-formed");
        assert_eq!(super::split_windows(&mut module), opened, "{module}");
        module
            .verify()
            .expect("the window split preserves well-formedness");
    }
}

/// What an operation that answers a text made is a text whatever a loop tests before it reads it, so its window opens where a text come out of a slot stays whole: the walk of a loop that counts first allocates no rest.
#[test]
fn a_window_is_opened_over_a_text_an_operation_made_whatever_its_loop_tests_first() {
    let mut module = tagged_walk_module(OtherArm::LeavesUnread, None);
    let main = module.entry().expect("the fixture has an entry");
    let entry = module.function(main).expect("the entry is live").params[0];
    let (enter, header) = module
        .live_nodes()
        .find_map(|(id, node)| match node {
            Node::ApplyCont(edge) if edge.args.contains(&Atom::Value(entry)) => {
                Some((id, edge.target))
            }
            _ => None,
        })
        .expect("the fixture enters its loop with the rope");
    let made = module.add_value(Some("made".into()));
    let enter = super::insert_above(
        &mut module,
        enter,
        vec![Node::LetIntrinsic {
            result: made,
            op: Intrinsic::BytesConcat(2),
            args: vec![Atom::Value(entry), Atom::Value(entry)],
            next: enter,
        }],
    );
    let Some(Node::ApplyCont(edge)) = module.node_mut(enter) else {
        panic!("the loop is entered by a jump");
    };
    assert_eq!(edge.target, header);
    edge.args[1] = Atom::Value(made);
    module.verify().expect("the fixture is well-formed");

    assert!(super::split_windows(&mut module), "{module}");
    module
        .verify()
        .expect("the window split preserves well-formedness");
}

/// What a caller hands [`tagged_walk_module`]'s walk as its rope.
#[derive(Clone, Copy)]
enum Text {
    /// A byte string written out.
    Written,
    /// What a concatenation answered.
    Concatenated,
    /// The caller's own parameter, which the entry's is: anything may come.
    Received,
}

/// [`tagged_walk_module`]'s walk, entered from a caller of its own through one known call that hands `text` as the walk's rope: the walk is no entry, so what reaches its parameter is what that call hands.
fn tagged_walk_called_with(text: Text) -> Module {
    let mut module = tagged_walk_module(OtherArm::LeavesUnread, None);
    let walk = module.entry().expect("the fixture has an entry");
    let source = module.add_value(Some("source".into()));
    let answered = module.add_value(Some("answered".into()));
    let caller = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let returned = module.reserve_continuation();
    let answer = module.add_node(Node::ApplyCont(Edge {
        target: return_cont,
        args: vec![Atom::Value(answered)],
    }));
    module.define_continuation(
        returned,
        Continuation {
            lineage: None,
            debug_name: Some("returned".into()),
            params: vec![answered],
            body: answer,
            terminates: false,
        },
    );
    let call = module.reserve_node();
    let (handed, body) = match text {
        Text::Written => (
            Atom::Literal(Literal::Bytes(Binary::from_bytes(b"ab".to_vec()))),
            call,
        ),
        Text::Concatenated => {
            let made = module.add_value(Some("made".into()));
            let concatenate = module.add_node(Node::LetIntrinsic {
                result: made,
                op: Intrinsic::BytesConcat(2),
                args: vec![Atom::Value(source), Atom::Value(source)],
                next: call,
            });
            (Atom::Value(made), concatenate)
        }
        Text::Received => (Atom::Value(source), call),
    };
    module.define_node(
        call,
        Node::ApplyFun {
            callee: Callee::Known(walk),
            args: vec![handed, Atom::Literal(Literal::Nat(Natural::from(1u32)))],
            return_to: returned,
        },
    );
    let scope = module.add_node(Node::LetCont {
        continuations: vec![returned],
        body,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![walk],
        body: scope,
    });
    module.define_function(
        caller,
        Function {
            lineage: None,
            debug_name: Some("caller".into()),
            params: vec![source],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(caller);
    module
}

/// What every known call hands a function's parameter reaches it, so a walk entered with that parameter opens its window wherever each call hands a text, whatever its loop tests first; the entry's parameter may be anything, and its walk keeps its rope whole.
#[test]
fn a_window_is_opened_over_a_parameter_every_call_hands_a_text_whatever_its_loop_tests_first() {
    for (text, opened) in [
        (Text::Written, true),
        (Text::Concatenated, true),
        (Text::Received, false),
    ] {
        let mut module = tagged_walk_called_with(text);
        module.verify().expect("the fixture is well-formed");
        assert_eq!(super::split_windows(&mut module), opened, "{module}");
        module
            .verify()
            .expect("the window split preserves well-formedness");
    }
}
