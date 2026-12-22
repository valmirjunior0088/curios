use {
    super::*,
    crate::{test_support::*, *},
    curios_num::Natural,
};

fn nat(value: u32) -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(value)))
}

/// `bump(t)` reads both slots of a `Pair` and builds a `Pair` of its second; `main` hands it a constant `Pair`, then what that call handed back, which nothing else holds. Where `tested`, `bump` builds only where `t`'s tag is `1`, the constant's being `0`, and hands `t` back otherwise.
fn called_both_ways(tested: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let bump = module.reserve_function();
    let bump_return = module.reserve_continuation();
    let [t, tag, x, n, c, a, b] =
        ["t", "tag", "x", "n", "c", "a", "b"].map(|name| module.add_value(Some(name.into())));
    let handed = module.add_node(Node::ApplyCont(Edge {
        target: bump_return,
        args: vec![Atom::Value(n)],
    }));
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: handed,
    });
    let read_x = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(t)],
        next: build,
    });
    let after_tag = match tested {
        false => read_x,
        true => {
            let built = module.reserve_continuation();
            module.define_continuation(
                built,
                Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![],
                    body: read_x,
                    terminates: false,
                },
            );
            let switch = module.add_node(Node::Switch {
                scrutinee: Atom::Value(tag),
                cases: std::collections::BTreeMap::from([(
                    1,
                    Edge {
                        target: built,
                        args: vec![],
                    },
                )]),
                default: Some(Edge {
                    target: bump_return,
                    args: vec![Atom::Value(t)],
                }),
            });
            module.add_node(Node::LetCont {
                continuations: vec![built],
                body: switch,
            })
        }
    };
    let read_tag = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(t)],
        next: after_tag,
    });
    module.define_function(
        bump,
        Function {
            lineage: None,
            debug_name: Some("bump".into()),
            params: vec![t],
            return_cont: bump_return,
            body: read_tag,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    let exit = module.add_node(halt_zero());
    let after_second = module.reserve_continuation();
    module.define_continuation(
        after_second,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![b],
            body: exit,
            terminates: false,
        },
    );
    let second = module.add_node(Node::ApplyFun {
        callee: Callee::Known(bump),
        args: vec![Atom::Value(a)],
        return_to: after_second,
    });
    let second_scope = module.add_node(Node::LetCont {
        continuations: vec![after_second],
        body: second,
    });
    let after_first = module.reserve_continuation();
    module.define_continuation(
        after_first,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![a],
            body: second_scope,
            terminates: false,
        },
    );
    let first = module.add_node(Node::ApplyFun {
        callee: Callee::Known(bump),
        args: vec![Atom::Value(c)],
        return_to: after_first,
    });
    let first_scope = module.add_node(Node::LetCont {
        continuations: vec![after_first],
        body: first,
    });
    let constant = module.add_node(Node::LetValue {
        result: c,
        value: ValueExpr::Row(pair, vec![nat(0), Atom::Filler]),
        next: first_scope,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![bump],
        body: constant,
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
    module
}

/// A function one call hands a constant and another a value nothing else holds rebuilds what it takes apart only under a test of its tag that rules the constant's out: a constant shares nothing, so both calls hand `t` a value nothing else holds and reach one version, copied within the allowance or the original without one, and the constant is kept from the rebuild by its tag alone, where nothing tests it nothing being rebuilt.
#[test]
fn a_value_a_constant_may_be_is_rebuilt_only_under_a_test_of_its_tag() {
    for tested in [true, false] {
        for allowance in [REBUILD_COPY_WEIGHT_LIMIT, 0] {
            let mut module = called_both_ways(tested);
            copy_reuse_versions(&mut module, CopyBudget::new(allowance));
            module.verify().unwrap();
            assert_eq!(module.live_functions().count(), 2, "{module}");
            assert_eq!(
                in_place(&module).rows.len(),
                usize::from(tested),
                "tested: {tested}, allowance: {allowance}\n{module}"
            );
        }
    }
}

/// Reads the second slot of `held`, a `row`, and halts on it: a host takes a number and no row, so this is how a body ends on a row it still reads.
fn halt_on_slot(module: &mut Module, row: RowId, held: ValueId) -> NodeId {
    let slot = module.add_value(Some("slot".into()));
    let exit = module.add_node(halt(vec![Atom::Value(slot)]));
    module.add_node(Node::LetIntrinsic {
        result: slot,
        op: Intrinsic::RowGet(row, 1),
        args: vec![Atom::Value(held)],
        next: exit,
    })
}

/// `pick(t)` hands `t` back, by a jump or by both edges of a switch on its tag, and `main` builds a `Pair` beside what a call of it answered: a constant `Pair` where `fresh` is false, and one built of a computed value, which nothing else holds, where it is true.
fn handed_back_by(switch: bool, fresh: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let pick = module.reserve_function();
    let pick_return = module.reserve_continuation();
    let [t, tag, c, v, r, x, y, n] =
        ["t", "tag", "c", "v", "r", "x", "y", "n"].map(|name| module.add_value(Some(name.into())));

    let back = || Edge {
        target: pick_return,
        args: vec![Atom::Value(t)],
    };
    let hands = match switch {
        true => module.add_node(Node::Switch {
            scrutinee: Atom::Value(tag),
            cases: std::collections::BTreeMap::from([(1, back())]),
            default: Some(back()),
        }),
        false => module.add_node(Node::ApplyCont(back())),
    };
    let read_tag = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(t)],
        next: hands,
    });
    module.define_function(
        pick,
        Function {
            lineage: None,
            debug_name: Some("pick".into()),
            params: vec![t],
            return_cont: pick_return,
            body: read_tag,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let exit = halt_on_slot(&mut module, pair, n);
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(y)]),
        next: exit,
    });
    let bump = module.add_node(Node::LetIntrinsic {
        result: y,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(x), nat(1)],
        next: build,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(r)],
        next: bump,
    });
    let answered = module.reserve_continuation();
    module.define_continuation(
        answered,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![r],
            body: read,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(pick),
        args: vec![Atom::Value(c)],
        return_to: answered,
    });
    let scope = module.add_node(Node::LetCont {
        continuations: vec![answered],
        body: call,
    });
    let held = module.add_node(Node::LetValue {
        result: c,
        value: ValueExpr::Row(
            pair,
            vec![
                nat(1),
                match fresh {
                    true => Atom::Value(v),
                    false => nat(7),
                },
            ],
        ),
        next: scope,
    });
    let computed = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: held,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![pick],
        body: computed,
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
    module
}

/// `main` builds a `Pair` holding a `Pair` nothing else holds, and a continuation reads the inner one out of it, reads that one's slot and builds a `Pair` of it beside the inner one dying: once, or, where `looped`, on every round of a loop that binds the outer `Pair` once.
fn read_beside_a_construction(looped: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [v, inner, outer, k, x, y, n, d] = ["v", "inner", "outer", "k", "x", "y", "n", "d"]
        .map(|name| module.add_value(Some(name.into())));

    let round = module.reserve_continuation();
    let done = module.reserve_continuation();
    let exit = module.add_node(halt(vec![Atom::Value(d)]));
    module.define_continuation(
        done,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![d],
            body: exit,
            terminates: false,
        },
    );
    let onward = |target| Edge {
        target,
        args: vec![Atom::Value(n)],
    };
    let next = module.add_node(Node::Switch {
        scrutinee: Atom::Value(y),
        cases: std::collections::BTreeMap::from([(0, onward(done))]),
        default: Some(onward(match looped {
            true => round,
            false => done,
        })),
    });
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(y)]),
        next,
    });
    let read_slot = module.add_node(Node::LetIntrinsic {
        result: y,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(x)],
        next: build,
    });
    let read_inner = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(outer)],
        next: read_slot,
    });
    module.define_continuation(
        round,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![k],
            body: read_inner,
            terminates: false,
        },
    );

    let enter = module.add_node(Node::ApplyCont(Edge {
        target: round,
        args: vec![nat(0)],
    }));
    let scope = module.add_node(Node::LetCont {
        continuations: vec![round, done],
        body: enter,
    });
    let holder = module.add_node(Node::LetValue {
        result: outer,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner)]),
        next: scope,
    });
    let held = module.add_node(Node::LetValue {
        result: inner,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
        next: holder,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: held,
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
    module
}

/// A read a run comes back to with its value still bound names one object on every round, so what a round read is written into by no rebuild: the next round reads it again. Read once, it is rebuilt.
#[test]
fn a_read_a_loop_comes_back_to_names_one_object_on_every_round() {
    assert_eq!(in_place(&read_beside_a_construction(false)).rows.len(), 1);
    assert_eq!(in_place(&read_beside_a_construction(true)).rows.len(), 0);
}

/// What a loop's round does with the element it reads, besides handing it to the exit.
#[derive(Clone, Copy)]
enum Round {
    /// Nothing more: the exit rebuilds it and reads the `Pair` it made.
    Exits,
    /// Reads its slot, hands the accumulator on in its place and builds a `Pair` of nothing it read on the way back, which a rebuild may make of the element, dead there.
    Writes,
    /// The exit reads the accumulator after the rebuild, the element the round before handed on to it through a join borrowing it.
    Borrows,
}

/// `main` builds a one-element list of a `Pair` nothing else holds, and a loop reads its element on every round: out of that list where `outside`, and otherwise out of a parameter its back edges hand on, the list handed to it at its entry. Each round but the last hands the element on through a join borrowing it to the loop's accumulator, and the last rebuilds it as a `Pair` and calls `reader`, each doing besides what `round` says.
fn loop_over_an_element(outside: bool, round: Round) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let reader = module.reserve_function();
    let reader_return = module.reserve_continuation();
    let [
        v,
        w,
        inner,
        dummy,
        l,
        acc,
        c,
        h,
        p,
        c2,
        e,
        a2,
        x,
        y,
        n,
        z,
        q,
        r,
        t,
        t0,
        t1,
        s,
    ] = [
        "v", "w", "inner", "dummy", "l", "acc", "c", "h", "p", "c2", "e", "a2", "x", "y", "n", "z",
        "q", "r", "t", "t0", "t1", "s",
    ]
    .map(|name| module.add_value(Some(name.into())));
    let base = (!outside).then(|| module.add_value(Some("base".into())));

    // Two reads, so no accessor: a call of it is no row read of what it is handed.
    let answer = module.add_node(Node::ApplyCont(Edge {
        target: reader_return,
        args: vec![Atom::Value(s)],
    }));
    let sum = module.add_node(Node::LetIntrinsic {
        result: s,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(t0), Atom::Value(t1)],
        next: answer,
    });
    let read_t1 = module.add_node(Node::LetIntrinsic {
        result: t1,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(t)],
        next: sum,
    });
    let read_t0 = module.add_node(Node::LetIntrinsic {
        result: t0,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(t)],
        next: read_t1,
    });
    module.define_function(
        reader,
        Function {
            lineage: None,
            debug_name: Some("reader".into()),
            params: vec![t],
            return_cont: reader_return,
            body: read_t0,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let done = module.reserve_continuation();
    let stop = module.add_node(halt(vec![Atom::Value(r)]));
    let add = module.add_node(Node::LetIntrinsic {
        result: r,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(z), Atom::Value(q)],
        next: stop,
    });
    let read_n = module.add_node(Node::LetIntrinsic {
        result: q,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(n)],
        next: add,
    });
    module.define_continuation(
        done,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![z],
            body: read_n,
            terminates: false,
        },
    );
    let exit = module.reserve_continuation();
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(reader),
        args: vec![Atom::Value(match round {
            Round::Borrows => a2,
            Round::Exits | Round::Writes => n,
        })],
        return_to: done,
    });
    let call_scope = module.add_node(Node::LetCont {
        continuations: vec![done],
        body: call,
    });
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(y)]),
        next: call_scope,
    });
    let bump = module.add_node(Node::LetIntrinsic {
        result: y,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(x), nat(1)],
        next: build,
    });
    let read_e = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(e)],
        next: bump,
    });
    module.define_continuation(
        exit,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![e, a2],
            body: read_e,
            terminates: false,
        },
    );
    let header = module.reserve_continuation();
    let join = module.reserve_continuation();
    let back = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: base
            .map(Atom::Value)
            .into_iter()
            .chain([Atom::Value(p), Atom::Value(c2)])
            .collect(),
    }));
    let count_down = module.add_node(Node::LetIntrinsic {
        result: c2,
        op: Intrinsic::NatSub,
        args: vec![Atom::Value(c), nat(1)],
        next: back,
    });
    let joined = match round {
        Round::Writes => {
            let m = module.add_value(Some("m".into()));
            module.add_node(Node::LetValue {
                result: m,
                value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
                next: count_down,
            })
        }
        Round::Exits | Round::Borrows => count_down,
    };
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![p],
            body: joined,
            terminates: false,
        },
    );
    let decide = module.add_node(Node::Switch {
        scrutinee: Atom::Value(c),
        cases: std::collections::BTreeMap::from([(
            0,
            Edge {
                target: exit,
                args: vec![Atom::Value(h), Atom::Value(acc)],
            },
        )]),
        default: Some(Edge {
            target: join,
            args: vec![Atom::Value(match round {
                Round::Writes => acc,
                Round::Exits | Round::Borrows => h,
            })],
        }),
    });
    let inner_scope = module.add_node(Node::LetCont {
        continuations: vec![join, exit],
        body: decide,
    });
    let after_read = match round {
        Round::Writes => {
            let g = module.add_value(Some("g".into()));
            module.add_node(Node::LetIntrinsic {
                result: g,
                op: Intrinsic::RowGet(pair, 1),
                args: vec![Atom::Value(h)],
                next: inner_scope,
            })
        }
        Round::Exits | Round::Borrows => inner_scope,
    };
    let read_h = module.add_node(Node::LetIntrinsic {
        result: h,
        op: Intrinsic::ListGet,
        args: vec![Atom::Value(base.unwrap_or(l)), nat(0)],
        next: after_read,
    });
    module.define_continuation(
        header,
        Continuation {
            lineage: None,
            debug_name: None,
            params: base.into_iter().chain([acc, c]).collect(),
            body: read_h,
            terminates: false,
        },
    );
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: header,
        args: match outside {
            true => vec![Atom::Value(dummy), nat(1)],
            false => vec![Atom::Value(l), Atom::Value(dummy), nat(1)],
        },
    }));
    let loop_scope = module.add_node(Node::LetCont {
        continuations: vec![header],
        body: enter,
    });
    let list = module.add_node(Node::LetValue {
        result: l,
        value: ValueExpr::List(vec![Atom::Value(inner)]),
        next: loop_scope,
    });
    let built_dummy = module.add_node(Node::LetValue {
        result: dummy,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(w)]),
        next: list,
    });
    let built_inner = module.add_node(Node::LetValue {
        result: inner,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
        next: built_dummy,
    });
    let computed_w = module.add_node(Node::LetIntrinsic {
        result: w,
        op: Intrinsic::NatAdd,
        args: vec![nat(5), nat(6)],
        next: built_inner,
    });
    let computed_v = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: computed_w,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![reader],
        body: computed_v,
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
    module
}

/// A borrowed continuation parameter outlives the jump that binds it, so the element a join borrowing it hands on to the accumulator is still what the accumulator names when the next round reads it again and rebuilds it: that rebuild writes what the accumulator is read for after it, and is refused. Where the call reads the rebuilt `Pair` instead, the element is rebuilt.
#[test]
fn a_borrowed_name_a_second_jump_hands_on_keeps_what_it_names_from_a_rebuild() {
    assert_eq!(
        in_place(&loop_over_an_element(false, Round::Exits))
            .rows
            .len(),
        1
    );
    assert_eq!(
        in_place(&loop_over_an_element(false, Round::Borrows))
            .rows
            .len(),
        0
    );
}

/// A loop reading the element of a list bound outside it is judged as one reading it out of a list it takes as a parameter its back edges hand on, by what each round does on its way back to the read: an element only handed on where the loop exits is rebuilt there, and none is where a round builds a `Pair` a rebuild may make of it, or hands it round the loop to a borrowed name the exit reads after the rebuild.
#[test]
fn a_loop_judges_what_it_reads_alike_from_a_list_bound_outside_it_or_handed_on_as_its_parameter() {
    for outside in [false, true] {
        let verdicts = [Round::Exits, Round::Writes, Round::Borrows]
            .map(|round| in_place(&loop_over_an_element(outside, round)).rows.len());
        assert_eq!(
            verdicts,
            [1, 0, 0],
            "the list bound outside the loop: {outside}"
        );
    }
}

/// `main` builds a one-element list of a `Pair` nothing else holds and reads its element twice, the first time for its tag, the second for its slot, which it builds a `Pair` of beside the element dying; where `held`, it reads the first part's slot after that construction too.
fn element_read_twice(held: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [v, inner, l, first, tag, second, x, y, n, q] = [
        "v", "inner", "l", "first", "tag", "second", "x", "y", "n", "q",
    ]
    .map(|name| module.add_value(Some(name.into())));
    let exit = match held {
        true => {
            let [z, r] = ["z", "r"].map(|name| module.add_value(Some(name.into())));
            let stop = module.add_node(halt(vec![Atom::Value(r)]));
            let add = module.add_node(Node::LetIntrinsic {
                result: r,
                op: Intrinsic::NatAdd,
                args: vec![Atom::Value(q), Atom::Value(z)],
                next: stop,
            });
            module.add_node(Node::LetIntrinsic {
                result: z,
                op: Intrinsic::RowGet(pair, 1),
                args: vec![Atom::Value(first)],
                next: add,
            })
        }
        false => module.add_node(halt(vec![Atom::Value(q)])),
    };
    let read_n = module.add_node(Node::LetIntrinsic {
        result: q,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(n)],
        next: exit,
    });
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(y)]),
        next: read_n,
    });
    let bump = module.add_node(Node::LetIntrinsic {
        result: y,
        op: Intrinsic::NatAdd,
        args: vec![Atom::Value(x), nat(1)],
        next: build,
    });
    let read_x = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(second)],
        next: bump,
    });
    let read_second = module.add_node(Node::LetIntrinsic {
        result: second,
        op: Intrinsic::ListGet,
        args: vec![Atom::Value(l), nat(0)],
        next: read_x,
    });
    let read_tag = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(first)],
        next: read_second,
    });
    let read_first = module.add_node(Node::LetIntrinsic {
        result: first,
        op: Intrinsic::ListGet,
        args: vec![Atom::Value(l), nat(0)],
        next: read_tag,
    });
    let list = module.add_node(Node::LetValue {
        result: l,
        value: ValueExpr::List(vec![Atom::Value(inner)]),
        next: read_first,
    });
    let built_inner = module.add_node(Node::LetValue {
        result: inner,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
        next: list,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: built_inner,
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
    module
}

/// Two reads of one slot hand out one object, which the later read names alone once the earlier's part is dead and untouched: it is rebuilt there, as each of two loops reading one list would rebuild what it read out of its own window's base. Where the earlier part is read after the rebuild, the two name one object and neither is rebuilt.
#[test]
fn a_second_read_of_a_slot_names_its_object_alone_once_the_first_part_is_dead() {
    assert_eq!(in_place(&element_read_twice(false)).rows.len(), 1);
    assert_eq!(in_place(&element_read_twice(true)).rows.len(), 0);
}

/// `main` builds a `Pair` nothing else holds over a `Pair` it reads again afterwards, and hands the first to `bump`, which reads its slot and builds a `Pair` of what it read beside its parameter dying. Where `taken_apart`, `bump` also reads a slot of what it read.
fn built_over_a_value_read_again(taken_apart: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let bump = module.reserve_function();
    let bump_return = module.reserve_continuation();
    let [t, tag, x, n, v, s, p, a, z] = ["t", "tag", "x", "n", "v", "s", "p", "a", "z"]
        .map(|name| module.add_value(Some(name.into())));

    let handed = module.add_node(Node::ApplyCont(Edge {
        target: bump_return,
        args: vec![Atom::Value(n)],
    }));
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: handed,
    });
    let after_read = match taken_apart {
        true => {
            let result = module.add_value(Some("w".into()));
            module.add_node(Node::LetIntrinsic {
                result,
                op: Intrinsic::RowGet(pair, 1),
                args: vec![Atom::Value(x)],
                next: build,
            })
        }
        false => build,
    };
    let read_x = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(t)],
        next: after_read,
    });
    let read_tag = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(t)],
        next: read_x,
    });
    module.define_function(
        bump,
        Function {
            lineage: None,
            debug_name: Some("bump".into()),
            params: vec![t],
            return_cont: bump_return,
            body: read_tag,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let exit = module.add_node(halt(vec![Atom::Value(a)]));
    let read_again = module.add_node(Node::LetIntrinsic {
        result: z,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(s)],
        next: exit,
    });
    let answered = module.reserve_continuation();
    module.define_continuation(
        answered,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![a],
            body: read_again,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(bump),
        args: vec![Atom::Value(p)],
        return_to: answered,
    });
    let scope = module.add_node(Node::LetCont {
        continuations: vec![answered],
        body: call,
    });
    let holder = module.add_node(Node::LetValue {
        result: p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(s)]),
        next: scope,
    });
    let held = module.add_node(Node::LetValue {
        result: s,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
        next: holder,
    });
    let computed = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: held,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![bump],
        body: computed,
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
    module
}

/// A value something else holds, stored in a slot whose reads nothing takes apart, shares that slot and leaves the construction over it one nothing else holds, which is rebuilt where it dies. Stored in a slot some reader takes apart, it is a child, and the construction is shared with it.
#[test]
fn a_shared_payload_shares_its_slot_and_a_shared_child_its_construction() {
    assert_eq!(
        in_place(&built_over_a_value_read_again(false)).rows.len(),
        1
    );
    assert_eq!(in_place(&built_over_a_value_read_again(true)).rows.len(), 0);
}

/// What a switch's edge hands a function's return is handed back as what a jump hands is: a constant a function returns that way is no value to write into where it is answered, and a value nothing else holds is rebuilt there by either route.
#[test]
fn a_switchs_edge_to_a_return_hands_back_what_a_jump_does() {
    for switch in [false, true] {
        assert_eq!(
            in_place(&handed_back_by(switch, false)).rows.len(),
            0,
            "a constant handed back, by a switch's edge: {switch}"
        );
        assert_eq!(
            in_place(&handed_back_by(switch, true)).rows.len(),
            1,
            "a value nothing else holds handed back, by a switch's edge: {switch}"
        );
    }
}

/// `main` builds a `Pair` holding a `Pair` nothing else holds and enters a loop over it, whose two arms each read the inner `Pair` out of the loop's parameter, read its slot, and build a `Pair` of what they read beside the inner one dying. Where `back` is false, each arm then builds a `Pair` over what it built and hands it to the next round; where it is true, each hands the loop's parameter back by a join.
fn arms_of_a_round(back: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [v, inner, outer, p, s, a, y, n, b, z, m, w, d] = [
        "v", "inner", "outer", "p", "s", "a", "y", "n", "b", "z", "m", "w", "d",
    ]
    .map(|name| module.add_value(Some(name.into())));
    let [round, join, done, left, right] = [(); 5].map(|()| module.reserve_continuation());

    // Each arm: the inner `Pair` read out of `p`, its slot read, a `Pair` built of it, and the next round entered.
    let mut arm = |read: ValueId, slot: ValueId, built: ValueId| {
        let next = match back {
            true => module.add_node(Node::ApplyCont(Edge {
                target: join,
                args: vec![Atom::Value(p)],
            })),
            false => {
                let onward = module.add_value(Some("o".into()));
                let enter = module.add_node(Node::ApplyCont(Edge {
                    target: round,
                    args: vec![Atom::Value(onward)],
                }));
                module.add_node(Node::LetValue {
                    result: onward,
                    value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(built)]),
                    next: enter,
                })
            }
        };
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(slot)]),
            next,
        });
        let read_slot = module.add_node(Node::LetIntrinsic {
            result: slot,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(read)],
            next: build,
        });
        module.add_node(Node::LetIntrinsic {
            result: read,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(p)],
            next: read_slot,
        })
    };
    let left_body = arm(a, y, n);
    let right_body = arm(b, z, m);
    for (continuation, body) in [(left, left_body), (right, right_body)] {
        module.define_continuation(
            continuation,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![],
                body,
                terminates: false,
            },
        );
    }
    let to = |target, args| Edge { target, args };
    let pick = module.add_node(Node::Switch {
        scrutinee: Atom::Value(s),
        cases: std::collections::BTreeMap::from([
            (0, to(done, vec![Atom::Value(p)])),
            (1, to(left, vec![])),
        ]),
        default: Some(to(right, vec![])),
    });
    let arms = module.add_node(Node::LetCont {
        continuations: vec![left, right],
        body: pick,
    });
    let read_tag = module.add_node(Node::LetIntrinsic {
        result: s,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(p)],
        next: arms,
    });
    module.define_continuation(
        round,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![p],
            body: read_tag,
            terminates: false,
        },
    );
    let again = module.add_node(Node::ApplyCont(to(round, vec![Atom::Value(w)])));
    module.define_continuation(
        join,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![w],
            body: again,
            terminates: false,
        },
    );
    let exit = module.add_node(halt(vec![Atom::Value(d)]));
    module.define_continuation(
        done,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![d],
            body: exit,
            terminates: false,
        },
    );

    let enter = module.add_node(Node::ApplyCont(to(round, vec![Atom::Value(outer)])));
    let scope = module.add_node(Node::LetCont {
        continuations: vec![round, join, done],
        body: enter,
    });
    let holder = module.add_node(Node::LetValue {
        result: outer,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner)]),
        next: scope,
    });
    let held = module.add_node(Node::LetValue {
        result: inner,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
        next: holder,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: held,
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
    module
}

/// A loop's parameter each round binds to another object is read and rebuilt in each arm that takes it apart: the arms of one round exclude each other, and the next round's reads are of another object. Where the loop hands its parameter back by a join, a round reads the object an earlier round read, so nothing it read is written into.
#[test]
fn each_arm_of_a_round_rebuilds_what_it_takes_apart_where_the_round_binds_another_object() {
    assert_eq!(
        in_place(&arms_of_a_round(false)).rows.len(),
        4,
        "each arm rebuilds the inner `Pair` it read, and the loop's parameter"
    );
    assert_eq!(
        in_place(&arms_of_a_round(true)).rows.len(),
        0,
        "a loop handing its parameter back by a join writes into nothing a round read"
    );
}

/// `main` enters a loop with one number as both its counter and the accumulator each round builds a `Pair` over, and the loop hands what it built to a continuation that reads its slot and builds a `Pair` of it beside it dying.
fn built_over_a_number_handed_twice() -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [x, n, acc, k, l, r, y, m] =
        ["x", "n", "acc", "k", "l", "r", "y", "m"].map(|name| module.add_value(Some(name.into())));
    let [build, step, take] = [(); 3].map(|()| module.reserve_continuation());
    let to = |target, args| Edge { target, args };

    let exit = module.add_node(halt_zero());
    let rebuilt = module.add_node(Node::LetValue {
        result: m,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(y)]),
        next: exit,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: y,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(r)],
        next: rebuilt,
    });
    module.define_continuation(
        take,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![r],
            body: read,
            terminates: false,
        },
    );
    let again = module.add_node(Node::ApplyCont(to(
        build,
        vec![Atom::Value(k), Atom::Value(l)],
    )));
    let link = module.add_node(Node::LetValue {
        result: l,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(acc)]),
        next: again,
    });
    let count = module.add_node(Node::LetIntrinsic {
        result: k,
        op: Intrinsic::NatSub,
        args: vec![Atom::Value(n), nat(1)],
        next: link,
    });
    module.define_continuation(
        step,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![],
            body: count,
            terminates: false,
        },
    );
    let pick = module.add_node(Node::Switch {
        scrutinee: Atom::Value(n),
        cases: std::collections::BTreeMap::from([(0, to(take, vec![Atom::Value(acc)]))]),
        default: Some(to(step, vec![])),
    });
    let round = module.add_node(Node::LetCont {
        continuations: vec![step],
        body: pick,
    });
    module.define_continuation(
        build,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![n, acc],
            body: round,
            terminates: false,
        },
    );

    let enter = module.add_node(Node::ApplyCont(to(
        build,
        vec![Atom::Value(x), Atom::Value(x)],
    )));
    let scope = module.add_node(Node::LetCont {
        continuations: vec![build, take],
        body: enter,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: scope,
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
    module
}

/// A number handed at two parameters of one entry holds nothing a rebuild writes, so it shares neither: the accumulator each round builds over is a value nothing else holds, and the continuation the loop hands it to rebuilds it.
#[test]
fn a_number_handed_at_two_parameters_shares_nothing_built_over_it() {
    assert_eq!(in_place(&built_over_a_number_handed_twice()).rows.len(), 1);
}

/// `main` builds `p`, a `Pair` over a `Pair` `inner`, reads `p`'s second slot into `held`, and enters `k` with `held` at `a` and `p` at `b`, or, where `apart`, with the same read of another such `Pair`, `q`, at `a`. `k` reads `b`'s second slot, reads that one's slot, builds a `Pair` of it beside what it read dying, then reads `a`'s slot and halts on it.
fn child_beside_its_holder(apart: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [
        x,
        inner_p,
        inner_q,
        p,
        q,
        held,
        a,
        b,
        b_inner,
        v,
        built,
        a_slot,
    ] = [
        "x", "inner_p", "inner_q", "p", "q", "held", "a", "b", "b_inner", "v", "built", "a_slot",
    ]
    .map(|name| module.add_value(Some(name.into())));

    let exit = module.add_node(halt(vec![Atom::Value(a_slot)]));
    let read_a = module.add_node(Node::LetIntrinsic {
        result: a_slot,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(a)],
        next: exit,
    });
    let build = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
        next: read_a,
    });
    let read_v = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(b_inner)],
        next: build,
    });
    let read_b = module.add_node(Node::LetIntrinsic {
        result: b_inner,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(b)],
        next: read_v,
    });
    let k = module.reserve_continuation();
    module.define_continuation(
        k,
        Continuation {
            lineage: None,
            debug_name: Some("k".into()),
            params: vec![a, b],
            body: read_b,
            terminates: false,
        },
    );
    let enter = module.add_node(Node::ApplyCont(Edge {
        target: k,
        args: vec![Atom::Value(held), Atom::Value(p)],
    }));
    let scope = module.add_node(Node::LetCont {
        continuations: vec![k],
        body: enter,
    });
    let read_held = module.add_node(Node::LetIntrinsic {
        result: held,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(if apart { q } else { p })],
        next: scope,
    });
    let build_q = module.add_node(Node::LetValue {
        result: q,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner_q)]),
        next: read_held,
    });
    let build_p = module.add_node(Node::LetValue {
        result: p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner_p)]),
        next: build_q,
    });
    let build_inner_q = module.add_node(Node::LetValue {
        result: inner_q,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: build_p,
    });
    let build_inner_p = module.add_node(Node::LetValue {
        result: inner_p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: build_inner_q,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: build_inner_p,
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
    module
}

/// A child read out of a value and handed beside it names what the value holds in that slot, so a rebuild of what another name reads out of that slot would write what the first still reads.
#[test]
fn a_child_handed_beside_its_holder_is_written_into_by_nothing_the_other_reads() {
    for (apart, rebuilt) in [(false, 0), (true, 1)] {
        let module = child_beside_its_holder(apart);
        let found = in_place(&module).rows;
        assert_eq!(found.len(), rebuilt, "apart: {apart}: {found:?}\n{module}");
    }
}

/// `main` builds `p`, a `Pair` over a `Pair` `inner`, reads `p`'s second slot into `held`, hands `p` to `deep`, and reads `held`'s slot once `deep` returns, or, where `apart`, reads `held` out of another such `Pair`, `q`. `deep(t)` reads its parameter's second slot, reads that one's slot, and builds a `Pair` of it beside what it read dying.
fn child_read_before_its_holder_is_handed_on(apart: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let deep = module.reserve_function();
    let deep_return = module.reserve_continuation();
    let [t, t_inner, t_slot, t_built] =
        ["t", "t_inner", "t_slot", "t_built"].map(|name| module.add_value(Some(name.into())));
    let deep_hands = module.add_node(Node::ApplyCont(Edge {
        target: deep_return,
        args: vec![Atom::Value(t_built)],
    }));
    let deep_build = module.add_node(Node::LetValue {
        result: t_built,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(t_slot)]),
        next: deep_hands,
    });
    let read_slot = module.add_node(Node::LetIntrinsic {
        result: t_slot,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(t_inner)],
        next: deep_build,
    });
    let deep_body = module.add_node(Node::LetIntrinsic {
        result: t_inner,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(t)],
        next: read_slot,
    });
    module.define_function(
        deep,
        Function {
            lineage: None,
            debug_name: Some("deep".into()),
            params: vec![t],
            return_cont: deep_return,
            body: deep_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let [x, inner_p, inner_q, p, q, held, deeper, held_slot] = [
        "x",
        "inner_p",
        "inner_q",
        "p",
        "q",
        "held",
        "deeper",
        "held_slot",
    ]
    .map(|name| module.add_value(Some(name.into())));
    let exit = module.add_node(halt(vec![Atom::Value(held_slot)]));
    let read_held = module.add_node(Node::LetIntrinsic {
        result: held_slot,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(held)],
        next: exit,
    });
    let after = module.reserve_continuation();
    module.define_continuation(
        after,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![deeper],
            body: read_held,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(deep),
        args: vec![Atom::Value(p)],
        return_to: after,
    });
    let scope = module.add_node(Node::LetCont {
        continuations: vec![after],
        body: call,
    });
    let take_held = module.add_node(Node::LetIntrinsic {
        result: held,
        op: Intrinsic::RowGet(pair, 1),
        args: vec![Atom::Value(if apart { q } else { p })],
        next: scope,
    });
    let build_q = module.add_node(Node::LetValue {
        result: q,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner_q)]),
        next: take_held,
    });
    let build_p = module.add_node(Node::LetValue {
        result: p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner_p)]),
        next: build_q,
    });
    let build_inner_q = module.add_node(Node::LetValue {
        result: inner_q,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: build_p,
    });
    let build_inner_p = module.add_node(Node::LetValue {
        result: inner_p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: build_inner_q,
    });
    let compute = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: build_inner_p,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![deep],
        body: compute,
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
    module
}

/// A child read out of a value before the value is handed on, and read again after, names what the callee takes apart: the callee may not rebuild that child in place.
#[test]
fn a_child_read_before_its_holder_is_handed_on_is_written_into_by_nothing_the_callee_reads() {
    for (apart, rebuilt) in [(false, 0), (true, 1)] {
        let module = child_read_before_its_holder_is_handed_on(apart);
        let found = in_place(&module).rows;
        assert_eq!(found.len(), rebuilt, "apart: {apart}: {found:?}\n{module}");
    }
}

/// How what a continuation's borrowed parameter reads could be written into while the parameter is live ([`written_while_read`]).
#[derive(Clone, Copy, Debug)]
enum Write {
    /// The jump that binds the parameter hands a field read out of what it hands the parameter to an owned parameter beside it, which the continuation rebuilds.
    Field,
    /// The continuation hands the value it entered the parameter with to an owned parameter of a continuation it defines, which rebuilds it.
    Jumped,
    /// The continuation builds a `Pair` beside that value dying.
    Built,
}

/// `main` builds two `Pair`s nothing else holds, `p` and `q`, each over a `Pair` of its own, reads `p`'s tag, and `q`'s where `apart`, and enters a continuation `k` with `p` at `a`, which `k` reads only by handing it to `peek`, a function reading its tag, after a write `write` names: into what `a` names, or, where `apart`, into what `q` holds.
fn written_while_read(write: Write, apart: bool) -> Module {
    let mut module = Module::new();
    let pair = module.add_row(Row {
        debug_name: Some("Pair".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let peek = module.reserve_function();
    let peek_return = module.reserve_continuation();
    let [s, s_slot] = ["s", "s_slot"].map(|name| module.add_value(Some(name.into())));

    // `peek(s)`: read the tag and hand it back, a number that holds nothing a rebuild writes, so `peek` only reads what it is handed.
    let peek_hands = module.add_node(Node::ApplyCont(Edge {
        target: peek_return,
        args: vec![Atom::Value(s_slot)],
    }));
    let peek_body = module.add_node(Node::LetIntrinsic {
        result: s_slot,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(s)],
        next: peek_hands,
    });
    module.define_function(
        peek,
        Function {
            lineage: None,
            debug_name: Some("peek".into()),
            params: vec![s],
            return_cont: peek_return,
            body: peek_body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );

    let [x, inner_p, inner_q, p, q, p_tag, a, peeked] =
        ["x", "inner_p", "inner_q", "p", "q", "p_tag", "a", "peeked"]
            .map(|name| module.add_value(Some(name.into())));
    let written = match apart {
        true => q,
        false => p,
    };

    // Within `k`, after the write: `peek(a)`, then a halt on what it read.
    let exit = module.add_node(halt(vec![Atom::Value(peeked)]));
    let after_peek = module.reserve_continuation();
    module.define_continuation(
        after_peek,
        Continuation {
            lineage: None,
            debug_name: None,
            params: vec![peeked],
            body: exit,
            terminates: false,
        },
    );
    let call_peek = module.add_node(Node::ApplyFun {
        callee: Callee::Known(peek),
        args: vec![Atom::Value(a)],
        return_to: after_peek,
    });
    let peek_scope = module.add_node(Node::LetCont {
        continuations: vec![after_peek],
        body: call_peek,
    });
    // `target` read at its slot, and a `Pair` built of what it read beside it dying, then `next`.
    let rebuild = |module: &mut Module, target: ValueId, next: NodeId| {
        let [slot, built] = ["slot", "built"].map(|name| module.add_value(Some(name.into())));
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(slot)]),
            next,
        });
        module.add_node(Node::LetIntrinsic {
            result: slot,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(target)],
            next: build,
        })
    };
    let (params, args, k_body, held) = match write {
        Write::Field => {
            let [b, held] = ["b", "held"].map(|name| module.add_value(Some(name.into())));
            let body = rebuild(&mut module, b, peek_scope);
            (
                vec![a, b],
                vec![Atom::Value(p), Atom::Value(held)],
                body,
                Some(held),
            )
        }
        Write::Jumped => {
            let o = module.add_value(Some("o".into()));
            let j = module.reserve_continuation();
            let j_body = rebuild(&mut module, o, peek_scope);
            module.define_continuation(
                j,
                Continuation {
                    lineage: None,
                    debug_name: Some("j".into()),
                    params: vec![o],
                    body: j_body,
                    terminates: false,
                },
            );
            let jump = module.add_node(Node::ApplyCont(Edge {
                target: j,
                args: vec![Atom::Value(written)],
            }));
            let body = module.add_node(Node::LetCont {
                continuations: vec![j],
                body: jump,
            });
            (vec![a], vec![Atom::Value(p)], body, None)
        }
        Write::Built => {
            let built = module.add_value(Some("built".into()));
            let body = module.add_node(Node::LetValue {
                result: built,
                value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
                next: peek_scope,
            });
            (vec![a], vec![Atom::Value(p)], body, None)
        }
    };
    let k = module.reserve_continuation();
    module.define_continuation(
        k,
        Continuation {
            lineage: None,
            debug_name: Some("k".into()),
            params,
            body: k_body,
            terminates: false,
        },
    );
    let enter = module.add_node(Node::ApplyCont(Edge { target: k, args }));
    let scope = module.add_node(Node::LetCont {
        continuations: vec![k],
        body: enter,
    });

    // `main`: `p` and `q`, `p` read as a `Pair` and `q` only where it is the one written, and for `Field` the field handed beside `p` read out of what is written.
    let after_reads = match held {
        Some(held) => module.add_node(Node::LetIntrinsic {
            result: held,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(written)],
            next: scope,
        }),
        None => scope,
    };
    let read_q = match (apart, write) {
        (true, Write::Jumped | Write::Built) => {
            let q_tag = module.add_value(Some("q_tag".into()));
            module.add_node(Node::LetIntrinsic {
                result: q_tag,
                op: Intrinsic::RowGet(pair, 0),
                args: vec![Atom::Value(q)],
                next: after_reads,
            })
        }
        _ => after_reads,
    };
    let read_p = module.add_node(Node::LetIntrinsic {
        result: p_tag,
        op: Intrinsic::RowGet(pair, 0),
        args: vec![Atom::Value(p)],
        next: read_q,
    });
    let build_q = module.add_node(Node::LetValue {
        result: q,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner_q)]),
        next: read_p,
    });
    let build_p = module.add_node(Node::LetValue {
        result: p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(inner_p)]),
        next: build_q,
    });
    let build_inner_q = module.add_node(Node::LetValue {
        result: inner_q,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: build_p,
    });
    let build_inner_p = module.add_node(Node::LetValue {
        result: inner_p,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
        next: build_inner_q,
    });
    let compute_x = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: build_inner_p,
    });
    let body = module.add_node(Node::LetFun {
        functions: vec![peek],
        body: compute_x,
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
    module
}

/// A continuation's parameter that only reads what it was handed is borrowed, and nothing writes into what it names while it is live: not an owned parameter the same jump hands a field read out of it, which the continuation rebuilds; not an owned parameter of a continuation it hands that value to, which rebuilds it; and not a construction beside that value dying. Each is written into where it is `q`'s, which nothing the parameter reads is.
#[test]
fn what_a_borrowed_continuation_parameter_reads_is_written_into_by_nothing_while_it_is_live() {
    for write in [Write::Field, Write::Jumped, Write::Built] {
        for (apart, rebuilt) in [(false, 0), (true, 1)] {
            let module = written_while_read(write, apart);
            assert_eq!(
                in_place(&module).rows.len(),
                rebuilt,
                "{write:?}, apart: {apart}\n{module}"
            );
        }
    }
}

/// What `main` makes of the list it builds before an update of it at index 0, and reads after the update: nothing, or a second holder of the list's storage.
#[derive(Debug, Clone, Copy)]
enum Beside {
    Nothing,
    Window,
    Append,
    Concatenation,
    Settle,
}

/// `main` builds a list of a value nothing else holds, or of literals, makes `beside` of it, updates it at index 0 and reads the update's length, and the length of what it made.
fn updated_beside(beside: Beside, constant: bool) -> Module {
    module_with(|module| {
        let [v, l, m, h, u, a, b] =
            ["v", "l", "m", "h", "u", "a", "b"].map(|name| module.add_value(Some(name.into())));
        let exit = module.add_node(halt(vec![Atom::Value(a)]));
        let after = match beside {
            Beside::Nothing => exit,
            _ => module.add_node(Node::LetIntrinsic {
                result: b,
                op: Intrinsic::ListLen,
                args: vec![Atom::Value(h)],
                next: exit,
            }),
        };
        let measure = module.add_node(Node::LetIntrinsic {
            result: a,
            op: Intrinsic::ListLen,
            args: vec![Atom::Value(u)],
            next: after,
        });
        let update = module.add_node(Node::LetIntrinsic {
            result: u,
            op: Intrinsic::ListSet,
            args: vec![Atom::Value(l), nat(0), Atom::Value(v)],
            next: measure,
        });
        let (op, args) = match beside {
            Beside::Nothing => (None, Vec::new()),
            Beside::Window => (
                Some(Intrinsic::ListSlice),
                vec![Atom::Value(l), nat(0), nat(1)],
            ),
            Beside::Append => (
                Some(Intrinsic::ListAppend),
                vec![Atom::Value(l), Atom::Value(v)],
            ),
            Beside::Concatenation => (
                Some(Intrinsic::ListConcat(2)),
                vec![Atom::Value(m), Atom::Value(l)],
            ),
            Beside::Settle => (Some(Intrinsic::ListSettle), vec![Atom::Value(l)]),
        };
        let held = match op {
            Some(op) => module.add_node(Node::LetIntrinsic {
                result: h,
                op,
                args,
                next: update,
            }),
            None => update,
        };
        let other = module.add_node(Node::LetValue {
            result: m,
            value: ValueExpr::List(vec![Atom::Value(v)]),
            next: held,
        });
        let elements = match constant {
            true => vec![nat(1), nat(2)],
            false => vec![Atom::Value(v), Atom::Value(v)],
        };
        let built = module.add_node(Node::LetValue {
            result: l,
            value: ValueExpr::List(elements),
            next: other,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: built,
        })
    })
}

/// An update writes into a list nothing else holds, and copies one whose storage something else may still read: a window of it, an append to it, a concatenation over it and a settled leaf of it each read it after the update, and a constant is every use's.
#[test]
fn an_update_writes_into_a_list_only_where_nothing_else_holds_it() {
    assert_eq!(
        in_place(&updated_beside(Beside::Nothing, false))
            .lists
            .len(),
        1
    );
    assert_eq!(
        in_place(&updated_beside(Beside::Nothing, true)).lists.len(),
        0,
        "a constant list is every use's"
    );
    for beside in [
        Beside::Window,
        Beside::Append,
        Beside::Concatenation,
        Beside::Settle,
    ] {
        let module = updated_beside(beside, false);
        assert!(in_place(&module).lists.is_empty(), "{beside:?}\n{module}");
    }
}

/// `main` builds a list of two `Pair`s nothing else holds, reads the first, builds a `Pair` of its slot beside it dying, and updates the list at `at` with what it built.
fn element_written_back(at: u32) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let [v, p, q, l, e, f, n, u, a] = ["v", "p", "q", "l", "e", "f", "n", "u", "a"]
            .map(|name| module.add_value(Some(name.into())));
        let exit = module.add_node(halt(vec![Atom::Value(a)]));
        let measure = module.add_node(Node::LetIntrinsic {
            result: a,
            op: Intrinsic::ListLen,
            args: vec![Atom::Value(u)],
            next: exit,
        });
        let update = module.add_node(Node::LetIntrinsic {
            result: u,
            op: Intrinsic::ListSet,
            args: vec![Atom::Value(l), nat(at), Atom::Value(n)],
            next: measure,
        });
        let build = module.add_node(Node::LetValue {
            result: n,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(f)]),
            next: update,
        });
        let read_slot = module.add_node(Node::LetIntrinsic {
            result: f,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(e)],
            next: build,
        });
        let read_element = module.add_node(Node::LetIntrinsic {
            result: e,
            op: Intrinsic::ListGet,
            args: vec![Atom::Value(l), nat(0)],
            next: read_slot,
        });
        let list = module.add_node(Node::LetValue {
            result: l,
            value: ValueExpr::List(vec![Atom::Value(p), Atom::Value(q)]),
            next: read_element,
        });
        let second = module.add_node(Node::LetValue {
            result: q,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
            next: list,
        });
        let first = module.add_node(Node::LetValue {
            result: p,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
            next: second,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: first,
        })
    })
}

/// An element read at the index an update then writes over is held by nothing else once its list is unique, so what is built of it is rebuilt into it; read at another index than the one written, the list still holds it after the update, and it is copied.
#[test]
fn an_element_an_update_writes_over_is_held_by_nothing_else() {
    let over = in_place(&element_written_back(0));
    assert_eq!((over.rows.len(), over.lists.len()), (1, 1));

    let beside = in_place(&element_written_back(1));
    assert_eq!((beside.rows.len(), beside.lists.len()), (0, 1));
}

/// How the switch of [`passed_over`] hands the part to its arms: to neither, the arm that takes it reading it where it was read; on the edge of the arm that takes it alone, as a search's loop hands the twig it stops on out of the loop; or on both edges, the arm that hands the whole on handing the part on with it in one tuple.
#[derive(Clone, Copy, PartialEq)]
enum Handed {
    Neither,
    Taking,
    Both,
}

/// `main` reads a `Pair` out of a whole nothing else holds — the first element of a list of two, or the first slot of a product holding two — and switches on the `Pair`'s tag: at `1` it builds a `Pair` of its slot beside it dying, which nothing reads after, and otherwise hands the whole on, as a search that stops on a twig answers the twig and goes on with its list past an empty one. Where `between`, the arm that hands the whole on builds a `Pair` first; `handed` is which of the switch's edges hand the part on.
fn passed_over(element: bool, between: bool, handed: Handed) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let holder = module.add_row(Row {
            debug_name: Some("Holder".into()),
            slots: vec![Slot::Opaque, Slot::Opaque],
        });
        let [v, p, q, whole, e, tag, f, n] = ["v", "p", "q", "whole", "e", "tag", "f", "n"]
            .map(|name| module.add_value(Some(name.into())));
        // The parameters the arms receive the part at, minted only where an edge hands it.
        let taken_part =
            (handed != Handed::Neither).then(|| module.add_value(Some("taken".into())));
        let passed_part = (handed == Handed::Both).then(|| module.add_value(Some("passed".into())));
        let taking = taken_part.unwrap_or(e);

        // The arm that takes the part: a `Pair` of its slot, built beside it dying.
        let taken = halt_on_slot(module, pair, n);
        let build = module.add_node(Node::LetValue {
            result: n,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(f)]),
            next: taken,
        });
        let read_slot = module.add_node(Node::LetIntrinsic {
            result: f,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(taking)],
            next: build,
        });
        let take = module.reserve_continuation();
        module.define_continuation(
            take,
            Continuation {
                lineage: None,
                debug_name: None,
                params: taken_part.into_iter().collect(),
                body: read_slot,
                terminates: false,
            },
        );

        // The arm that passes it over: the whole handed on, and the part beside it where the edge hands it. A box takes either, since it holds whatever it is given.
        let hand_on = |module: &mut Module, held: ValueId| {
            let boxed = module.add_value(Some("boxed".into()));
            let halted = module.add_node(halt_zero());
            let after = module.add_continuation(Continuation {
                lineage: None,
                debug_name: None,
                params: vec![boxed],
                body: halted,
                terminates: false,
            });
            let boxing = module.add_node(Node::Box {
                op: BoxOp::New,
                args: vec![Atom::Value(held)],
                return_to: after,
            });
            module.add_node(Node::LetCont {
                continuations: vec![after],
                body: boxing,
            })
        };
        let handed_on = match passed_part {
            None => hand_on(module, whole),
            Some(passed) => {
                let both = module.add_value(Some("both".into()));
                let next = hand_on(module, both);
                module.add_node(Node::LetValue {
                    result: both,
                    value: ValueExpr::Tuple(vec![Atom::Value(whole), Atom::Value(passed)]),
                    next,
                })
            }
        };
        let pass_body = match between {
            false => handed_on,
            true => {
                let w = module.add_value(Some("w".into()));
                module.add_node(Node::LetValue {
                    result: w,
                    value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
                    next: handed_on,
                })
            }
        };
        let pass = module.reserve_continuation();
        module.define_continuation(
            pass,
            Continuation {
                lineage: None,
                debug_name: None,
                params: passed_part.into_iter().collect(),
                body: pass_body,
                terminates: false,
            },
        );

        let on = |edge: bool| match edge {
            true => vec![Atom::Value(e)],
            false => vec![],
        };
        let switch = module.add_node(Node::Switch {
            scrutinee: Atom::Value(tag),
            cases: std::collections::BTreeMap::from([(
                1,
                Edge {
                    target: take,
                    args: on(handed != Handed::Neither),
                },
            )]),
            default: Some(Edge {
                target: pass,
                args: on(handed == Handed::Both),
            }),
        });
        let arms = module.add_node(Node::LetCont {
            continuations: vec![take, pass],
            body: switch,
        });
        let read_tag = module.add_node(Node::LetIntrinsic {
            result: tag,
            op: Intrinsic::RowGet(pair, 0),
            args: vec![Atom::Value(e)],
            next: arms,
        });
        let read_part = module.add_node(Node::LetIntrinsic {
            result: e,
            op: match element {
                true => Intrinsic::ListGet,
                false => Intrinsic::RowGet(holder, 0),
            },
            args: match element {
                true => vec![Atom::Value(whole), nat(0)],
                false => vec![Atom::Value(whole)],
            },
            next: read_tag,
        });
        let build_whole = module.add_node(Node::LetValue {
            result: whole,
            value: match element {
                true => ValueExpr::List(vec![Atom::Value(p), Atom::Value(q)]),
                false => ValueExpr::Row(holder, vec![Atom::Value(p), Atom::Value(q)]),
            },
            next: read_part,
        });
        let second = module.add_node(Node::LetValue {
            result: q,
            value: ValueExpr::Row(pair, vec![nat(0), Atom::Value(v)]),
            next: build_whole,
        });
        let first = module.add_node(Node::LetValue {
            result: p,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
            next: second,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: first,
        })
    })
}

/// A part read out of a whole and passed over, the whole handed on only where the part is not taken, is held by nothing else where it is taken: on the path that hands the whole on, the part is named no more and nothing between its read and that hand-off writes it, so the arm that takes it rebuilds it, an element of a list or a field of a product alike. Where the path that hands the whole on builds first, a rebuild there could write the part before the whole goes on, so the part is the whole's and nothing is rebuilt.
#[test]
fn a_part_a_search_passes_over_is_held_by_nothing_else_where_it_is_taken() {
    for element in [true, false] {
        let kind = match element {
            true => "an element",
            false => "a field",
        };
        let taken = passed_over(element, false, Handed::Neither);
        taken.verify().unwrap();
        assert_eq!(
            in_place(&taken).rows.len(),
            1,
            "{kind}, passed over\n{taken}"
        );

        let built_between = passed_over(element, true, Handed::Neither);
        built_between.verify().unwrap();
        assert_eq!(
            in_place(&built_between).rows.len(),
            0,
            "{kind}, a construction between\n{built_between}"
        );
    }
}

/// A part the switch hands out on the edge of the arm that takes it alone, while the other arm hands the whole on, is held by nothing else where it is taken: the switch consumes the part on an edge that never reaches the whole's hand-off, so nothing on the path that hands the whole on touches it, and the arm rebuilds it, as a search's loop answering the twig it stops on leaves the twig its own. Handed on both edges, the part goes on beside the whole, and nothing is rebuilt.
#[test]
fn a_part_handed_out_on_the_edge_that_takes_it_is_held_by_nothing_else_there() {
    for element in [true, false] {
        let kind = match element {
            true => "an element",
            false => "a field",
        };
        let taking = passed_over(element, false, Handed::Taking);
        taking.verify().unwrap();
        assert_eq!(
            in_place(&taking).rows.len(),
            1,
            "{kind}, handed on the taking edge\n{taking}"
        );

        let both = passed_over(element, false, Handed::Both);
        both.verify().unwrap();
        assert_eq!(
            in_place(&both).rows.len(),
            0,
            "{kind}, handed on both edges\n{both}"
        );
    }
}

/// `main` builds a `Fork` of a value nothing else holds and reads its second slot, then builds a `Fork` keeping that slot and, after it, a fresh one keeping nothing of it, and hands both on. The fresh construction is the first the arena holds.
fn fresh_before_keeping() -> Module {
    module_with(|module| {
        let fork = module.add_row(Row {
            debug_name: Some("Fork".into()),
            slots: vec![Slot::Tag, Slot::Opaque, Slot::Opaque],
        });
        let [v, t, x, y, fresh, kept] =
            ["v", "t", "x", "y", "fresh", "kept"].map(|name| module.add_value(Some(name.into())));
        let exit = module.add_node(halt(vec![Atom::Value(kept), Atom::Value(fresh)]));
        let build_fresh = module.add_node(Node::LetValue {
            result: fresh,
            value: ValueExpr::Row(fork, vec![nat(1), Atom::Value(v), Atom::Value(v)]),
            next: exit,
        });
        let build_kept = module.add_node(Node::LetValue {
            result: kept,
            value: ValueExpr::Row(fork, vec![nat(2), Atom::Value(x), Atom::Value(y)]),
            next: build_fresh,
        });
        let read_second = module.add_node(Node::LetIntrinsic {
            result: y,
            op: Intrinsic::RowGet(fork, 2),
            args: vec![Atom::Value(t)],
            next: build_kept,
        });
        let other = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::NatAdd,
            args: vec![Atom::Value(v), nat(1)],
            next: read_second,
        });
        let built = module.add_node(Node::LetValue {
            result: t,
            value: ValueExpr::Row(fork, vec![nat(2), Atom::Value(v), Atom::Value(v)]),
            next: other,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: built,
        })
    })
}

/// A construction keeping a slot of the value dying beside it is rebuilt into it before one keeping none is, whichever the arena holds first: the first saves the copy of what it keeps, the second only its allocation, so the fresh `Fork` is built anew and the one keeping a slot writes only what it changes.
#[test]
fn a_construction_keeping_a_slot_is_rebuilt_before_one_keeping_none() {
    let module = fresh_before_keeping();
    let rows = in_place(&module).rows;
    assert_eq!(rows.len(), 1, "{module}");
    assert!(
        rows[0].slots.iter().all(|(index, _)| *index != 2),
        "the rebuild keeps the slot it reads back: {:?}\n{module}",
        rows[0].slots,
    );
}

/// `main` builds a `Pair` nothing else holds, reads its slot and builds a `Pair` of what it read, then jumps through a chain of continuations, each jumping to the next; where `read`, the last reads the first `Pair` again.
fn read_past_a_chain(read: bool) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let [v, t, x, n, z] =
            ["v", "t", "x", "n", "z"].map(|name| module.add_value(Some(name.into())));
        let links = [(); 4].map(|()| module.reserve_continuation());

        let exit = module.add_node(halt(vec![Atom::Value(n)]));
        let mut body = match read {
            true => module.add_node(Node::LetIntrinsic {
                result: z,
                op: Intrinsic::RowGet(pair, 1),
                args: vec![Atom::Value(t)],
                next: exit,
            }),
            false => exit,
        };
        for link in links.into_iter().rev() {
            module.define_continuation(
                link,
                Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![],
                    body,
                    terminates: false,
                },
            );
            body = module.add_node(Node::ApplyCont(Edge {
                target: link,
                args: vec![],
            }));
        }
        let scope = module.add_node(Node::LetCont {
            continuations: links.to_vec(),
            body,
        });
        let build = module.add_node(Node::LetValue {
            result: n,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
            next: scope,
        });
        let read_slot = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(t)],
            next: build,
        });
        let built = module.add_node(Node::LetValue {
            result: t,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
            next: read_slot,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: built,
        })
    })
}

/// A value read where a chain of jumps ends is live at every block of the chain and past the construction before it, which is then no rebuild of it; read by nothing there, it dies at the construction, which is rebuilt into it.
#[test]
fn a_value_read_where_a_chain_of_jumps_ends_is_rebuilt_by_nothing_before_the_chain() {
    let read = read_past_a_chain(true);
    assert_eq!(in_place(&read).rows.len(), 0, "{read}");

    let dead = read_past_a_chain(false);
    assert_eq!(in_place(&dead).rows.len(), 1, "{dead}");
}
