use {
    super::*,
    crate::{test_support::*, *},
    curios_num::{Binary, Natural},
    std::collections::BTreeSet,
};

/// A two-field construction jumped into a join point reaches its parameter exactly.
#[test]
fn a_construction_reaches_its_parameter_exactly() {
    let mut built = ValueId(0);
    let mut param = ValueId(0);
    let module = module_with(|module| {
        built = module.add_value(Some("built".into()));
        param = module.add_value(Some("param".into()));
        let target = module.reserve_continuation();
        let exit = module.add_node(halt_zero());
        module.define_continuation(
            target,
            Continuation {
                lineage: None,
                debug_name: Some("target".into()),
                params: vec![param],
                body: exit,
                terminates: false,
            },
        );
        let jump = module.add_node(Node::ApplyCont(Edge {
            target,
            args: vec![Atom::Value(built)],
        }));
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Tuple(vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Literal(Literal::Nat(Natural::from(2u32))),
            ]),
            next: jump,
        });
        module.add_node(Node::LetCont {
            continuations: vec![target],
            body: build,
        })
    });

    let origins = origins(&module);
    assert_eq!(origins[&built], Origin::of_width(2));
    assert_eq!(origins[&param], Origin::of_width(2));
}

/// The loop the value-lifetime decision exists for: one edge enters the join with a construction and the backedge passes the join's own parameter back unchanged. The alias contributes the parameter's own fact, so the region stays exact rather than demanding a construction on every edge.
#[test]
fn a_loop_alias_edge_keeps_the_region_exact() {
    let mut built = ValueId(0);
    let mut param = ValueId(0);
    let module = module_with(|module| {
        built = module.add_value(Some("built".into()));
        param = module.add_value(Some("param".into()));
        let scrutinee = module.add_value(Some("scrutinee".into()));
        let header = module.reserve_continuation();
        // The backedge: the loop hands its own parameter back to itself.
        let spin = module.add_node(Node::Switch {
            scrutinee: Atom::Value(scrutinee),
            cases: [(
                0,
                Edge {
                    target: header,
                    args: vec![Atom::Value(param)],
                },
            )]
            .into(),
            default: None,
        });
        module.define_continuation(
            header,
            Continuation {
                lineage: None,
                debug_name: Some("header".into()),
                params: vec![param],
                body: spin,
                terminates: false,
            },
        );
        let enter = module.add_node(Node::ApplyCont(Edge {
            target: header,
            args: vec![Atom::Value(built)],
        }));
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Tuple(vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Literal(Literal::Nat(Natural::from(2u32))),
            ]),
            next: enter,
        });
        module.add_node(Node::LetCont {
            continuations: vec![header],
            body: build,
        })
    });

    let origins = origins(&module);
    assert_eq!(origins[&param], Origin::of_width(2));
}

/// Two tuple constructions of different arities merging at one parameter: the fact carries both widths so the rewrite can travel it at the wider one and fill the narrower edge. Explication leaves this shape where a large elimination's arms build tuples of different arity; a family never does, since its constructions are padded to one row.
#[test]
fn merged_arities_travel_as_a_variant() {
    let mut param = ValueId(0);
    let module = module_with(|module| {
        let pair = module.add_value(Some("pair".into()));
        let triple = module.add_value(Some("triple".into()));
        param = module.add_value(Some("param".into()));
        let scrutinee = module.add_value(Some("scrutinee".into()));
        let target = module.reserve_continuation();
        let exit = module.add_node(halt_zero());
        module.define_continuation(
            target,
            Continuation {
                lineage: None,
                debug_name: Some("target".into()),
                params: vec![param],
                body: exit,
                terminates: false,
            },
        );
        let split = module.add_node(Node::Switch {
            scrutinee: Atom::Value(scrutinee),
            cases: [(
                0,
                Edge {
                    target,
                    args: vec![Atom::Value(pair)],
                },
            )]
            .into(),
            default: Some(Edge {
                target,
                args: vec![Atom::Value(triple)],
            }),
        });
        let build_triple = module.add_node(Node::LetValue {
            result: triple,
            value: ValueExpr::Tuple(vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Literal(Literal::Nat(Natural::from(2u32))),
                Atom::Literal(Literal::Nat(Natural::from(3u32))),
            ]),
            next: split,
        });
        let build_pair = module.add_node(Node::LetValue {
            result: pair,
            value: ValueExpr::Tuple(vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Literal(Literal::Nat(Natural::from(2u32))),
            ]),
            next: build_triple,
        });
        module.add_node(Node::LetCont {
            continuations: vec![target],
            body: build_pair,
        })
    });

    assert_eq!(
        origins(&module)[&param],
        Origin::Constructed(BTreeSet::from([2, 3]))
    );
}

/// A resume parameter receives whatever an unsplit return interface delivers, and forwarding it poisons the join it lands in.
#[test]
fn a_call_result_is_opaque_and_poisons_what_it_reaches() {
    let mut module = Module::default();
    let callee_param = module.add_value(Some("callee/param".into()));
    let callee_built = module.add_value(Some("callee/built".into()));
    let callee = module.reserve_function();
    let callee_ret = module.reserve_continuation();
    let callee_return = module.add_node(Node::ApplyCont(Edge {
        target: callee_ret,
        args: vec![Atom::Value(callee_built)],
    }));
    let callee_body = module.add_node(Node::LetValue {
        result: callee_built,
        value: ValueExpr::Tuple(vec![Atom::Value(callee_param)]),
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

    let received = module.add_value(Some("received".into()));
    let landed = module.add_value(Some("landed".into()));
    let argument = module.add_value(Some("argument".into()));
    let caller = module.reserve_function();
    let caller_ret = module.reserve_continuation();
    let resume = module.reserve_continuation();
    let join = module.reserve_continuation();
    let exit = module.add_node(halt_zero());
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: Some("join".into()),
            params: vec![landed],
            body: exit,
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

    let origins = origins(&module);
    assert_eq!(origins[&received], Origin::Opaque);
    assert_eq!(origins[&landed], Origin::Opaque);
}

/// A known call's argument reaches the callee's parameter; an escaping callee's parameters read opaque instead, because unknown callers reach them too.
#[test]
fn a_known_call_argument_reaches_the_callee_parameter_unless_it_escapes() {
    for escapes in [false, true] {
        let mut module = Module::default();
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

        let built = module.add_value(Some("built".into()));
        let caller = module.reserve_function();
        let caller_ret = module.reserve_continuation();
        let resume = module.reserve_continuation();
        let received = module.add_value(Some("received".into()));
        let resume_exit = module.add_node(match escapes {
            true => halt(vec![Atom::Fun(callee)]),
            false => halt_zero(),
        });
        module.define_continuation(
            resume,
            Continuation {
                lineage: None,
                debug_name: Some("resume".into()),
                params: vec![received],
                body: resume_exit,
                terminates: false,
            },
        );
        let call = module.add_node(Node::ApplyFun {
            callee: Callee::Known(callee),
            args: vec![Atom::Value(built)],
            return_to: resume,
        });
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Tuple(vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Literal(Literal::Nat(Natural::from(2u32))),
            ]),
            next: call,
        });
        let body = module.add_node(Node::LetCont {
            continuations: vec![resume],
            body: build,
        });
        module.define_function(
            caller,
            Function {
                lineage: None,
                debug_name: Some("caller".into()),
                params: vec![],
                return_cont: caller_ret,
                body,
                droppable: Droppable::Never,
                terminates: false,
            },
        );
        module.set_entry(caller);

        let expected = if escapes {
            Origin::Opaque
        } else {
            Origin::of_width(2)
        };
        assert_eq!(
            origins(&module)[&callee_param],
            expected,
            "escapes: {escapes}"
        );
    }
}

/// A variant construction reaches its parameter as its own row, settled by construction — explication pads every construction to the row's width, so a variant flow never has the several-width shape a structural variant region does.
#[test]
fn a_variant_construction_carries_its_family() {
    let mut param = ValueId(0);
    let mut row = crate::RowId(0);
    let module = module_with(|module| {
        row = module.add_row(crate::Row {
            debug_name: Some("Shape".into()),
            slots: vec![Slot::Tag, Slot::Opaque, Slot::Opaque],
        });
        let built = module.add_value(Some("built".into()));
        param = module.add_value(Some("param".into()));
        let target = module.reserve_continuation();
        let exit = module.add_node(halt_zero());
        module.define_continuation(
            target,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![param],
                body: exit,
                terminates: false,
            },
        );
        let jump = module.add_node(Node::ApplyCont(Edge {
            target,
            args: vec![Atom::Value(built)],
        }));
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Row(
                row,
                vec![
                    Atom::Literal(Literal::Nat(Natural::from(0u32))),
                    Atom::Literal(Literal::Nat(Natural::from(1u32))),
                    Atom::Filler,
                ],
            ),
            next: jump,
        });
        module.add_node(Node::LetCont {
            continuations: vec![target],
            body: build,
        })
    });

    let origin = &origins(&module)[&param];
    assert_eq!(*origin, Origin::Row(row, 3));
    assert_eq!(origin.row(), Some(row));
    assert_eq!(
        origin.settled_width(),
        Some(3),
        "a padded row flow is takeable at its width"
    );
}

/// Two constructors of one row merge to that row at its width — the padding is what makes this a single point rather than the width *set* a structural variant region merges to.
#[test]
fn two_constructors_of_a_family_merge_to_the_family() {
    let mut param = ValueId(0);
    let mut row = crate::RowId(0);
    let module = module_with(|module| {
        row = module.add_row(crate::Row {
            debug_name: Some("Shape".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let wide = module.add_value(Some("wide".into()));
        let narrow = module.add_value(Some("narrow".into()));
        param = module.add_value(Some("param".into()));
        let target = module.reserve_continuation();
        let exit = module.add_node(halt_zero());
        module.define_continuation(
            target,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![param],
                body: exit,
                terminates: false,
            },
        );
        // One switch, one edge per constructor, so both constructions flow into the single join.
        let switch = module.add_node(Node::Switch {
            scrutinee: Atom::Literal(Literal::Nat(Natural::from(0u32))),
            cases: [
                (
                    0,
                    Edge {
                        target,
                        args: vec![Atom::Value(wide)],
                    },
                ),
                (
                    1,
                    Edge {
                        target,
                        args: vec![Atom::Value(narrow)],
                    },
                ),
            ]
            .into_iter()
            .collect(),
            default: None,
        });
        let build_narrow = module.add_node(Node::LetValue {
            result: narrow,
            value: ValueExpr::Row(
                row,
                vec![
                    Atom::Literal(Literal::Nat(Natural::from(1u32))),
                    Atom::Filler,
                ],
            ),
            next: switch,
        });
        let build_wide = module.add_node(Node::LetValue {
            result: wide,
            value: ValueExpr::Row(
                row,
                vec![
                    Atom::Literal(Literal::Nat(Natural::from(0u32))),
                    Atom::Literal(Literal::Nat(Natural::from(7u32))),
                ],
            ),
            next: build_narrow,
        });
        module.add_node(Node::LetCont {
            continuations: vec![target],
            body: build_wide,
        })
    });

    assert_eq!(origins(&module)[&param], Origin::Row(row, 2));
}

/// What the second edge into [`two_edged_join`]'s parameter hands, the first handing a byte string written out.
#[derive(Clone, Copy, Debug)]
enum Handed {
    /// What a concatenation answered.
    Concatenated,
    /// The padding of a slot no constructor wrote.
    Filler,
    /// A list built.
    Built,
    /// A list's element, its binder stating what is given.
    Got(Option<BinderShape>),
}

/// A loop entered by a switch's two edges, the first handing a byte string written out and the second what `handed` says, which hands its parameter back to itself: the module, and the parameter.
fn two_edged_join(handed: Handed) -> (Module, ValueId) {
    let mut param = ValueId(0);
    let module = module_with(|module| {
        let scrutinee = module.add_value(Some("scrutinee".into()));
        let source = module.add_value(Some("source".into()));
        param = module.add_value(Some("param".into()));
        let header = module.reserve_continuation();
        // The backedge: the loop hands its own parameter back to itself.
        let spin = module.add_node(Node::Switch {
            scrutinee: Atom::Value(scrutinee),
            cases: [(
                0,
                Edge {
                    target: header,
                    args: vec![Atom::Value(param)],
                },
            )]
            .into(),
            default: None,
        });
        module.define_continuation(
            header,
            Continuation {
                lineage: None,
                debug_name: Some("header".into()),
                params: vec![param],
                body: spin,
                terminates: false,
            },
        );
        let enter = module.reserve_node();
        let (second, body) = match handed {
            Handed::Concatenated => {
                let made = module.add_value(Some("made".into()));
                let concatenate = module.add_node(Node::LetIntrinsic {
                    result: made,
                    op: Intrinsic::BytesConcat(2),
                    args: vec![Atom::Value(source), Atom::Value(source)],
                    next: enter,
                });
                (Atom::Value(made), concatenate)
            }
            Handed::Filler => (Atom::Filler, enter),
            Handed::Built => {
                let built = module.add_value(Some("built".into()));
                let build = module.add_node(Node::LetValue {
                    result: built,
                    value: ValueExpr::List(Vec::new()),
                    next: enter,
                });
                (Atom::Value(built), build)
            }
            Handed::Got(shape) => {
                let got = module.add_value_def(ValueDef {
                    debug_name: Some("got".into()),
                    shape,
                });
                let get = module.add_node(Node::LetIntrinsic {
                    result: got,
                    op: Intrinsic::ListGet,
                    args: vec![
                        Atom::Value(source),
                        Atom::Literal(Literal::Nat(Natural::from(0u32))),
                    ],
                    next: enter,
                });
                (Atom::Value(got), get)
            }
        };
        module.define_node(
            enter,
            Node::Switch {
                scrutinee: Atom::Value(scrutinee),
                cases: [(
                    0,
                    Edge {
                        target: header,
                        args: vec![Atom::Literal(Literal::Bytes(Binary::from_bytes(
                            b"ab".to_vec(),
                        )))],
                    },
                )]
                .into(),
                default: Some(Edge {
                    target: header,
                    args: vec![second],
                }),
            },
        );
        module.add_node(Node::LetCont {
            continuations: vec![header],
            body,
        })
    });

    (module, param)
}

/// A rope reaches a parameter every edge binding it hands one: a byte string written out, what a concatenation answered, and the parameter handed back around its loop.
#[test]
fn a_rope_reaches_a_parameter_every_edge_hands_one() {
    let (module, param) = two_edged_join(Handed::Concatenated);
    assert_eq!(origins(&module)[&param], Origin::Rope(WindowFamily::Bytes));
}

/// A filler is no rope, and a list is none of a text's row: either edge leaves the parameter opaque, so no read of its length is made up for it.
#[test]
fn a_filler_or_a_rope_of_another_row_makes_a_parameter_opaque() {
    for handed in [Handed::Filler, Handed::Built] {
        let (module, param) = two_edged_join(handed);
        assert_eq!(origins(&module)[&param], Origin::Opaque, "{handed:?}");
    }
}

/// A value whose binder states a rope hands one, whatever made it: a list's element answers a reference, which only the statement makes a text.
#[test]
fn a_binder_stating_a_rope_hands_one_whatever_made_it() {
    let (stated, param) = two_edged_join(Handed::Got(Some(BinderShape::Bytes)));
    assert_eq!(origins(&stated)[&param], Origin::Rope(WindowFamily::Bytes));
    let (unstated, param) = two_edged_join(Handed::Got(None));
    assert_eq!(origins(&unstated)[&param], Origin::Opaque);
}
