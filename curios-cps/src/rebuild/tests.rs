use {
    super::*,
    crate::{test_support::*, *},
    curios_num::Natural,
};

fn nat(value: u32) -> Atom {
    Atom::Literal(Literal::Nat(Natural::from(value)))
}

/// What `module` may write in place with no function of it copied.
fn in_place(module: &Module) -> InPlace {
    crate::in_place(module, planned(module), &BTreeMap::new())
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
            let plan = planned(&module);
            copy_reuse_versions(&mut module, &plan, CopyBudget::new(allowance));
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

/// A loop reading the element of a list bound outside it is judged as one reading it out of a list it takes as a parameter its back edges hand on, by what each round does on its way back to the read: an element only handed on where the loop exits is rebuilt there, and none is where a round hands it round the loop to a borrowed name the exit reads after the rebuild. A `Pair` a round builds on its way back is no rebuild of the element, which the next round reads again.
#[test]
fn a_loop_judges_what_it_reads_alike_from_a_list_bound_outside_it_or_handed_on_as_its_parameter() {
    for outside in [false, true] {
        for (round, rows) in [
            (Round::Exits, vec!["n into e"]),
            (Round::Writes, vec!["n into h"]),
            (Round::Borrows, vec![]),
        ] {
            let module = loop_over_an_element(outside, round);
            assert_eq!(rebuilt(&module), rows, "{module}");
        }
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

/// What [`built_over_a_value_read_again`]'s `bump` does with the `Pair` it reads out of its parameter, beside building over it.
#[derive(Debug, Clone, Copy)]
enum Inner {
    /// Nothing.
    Kept,
    /// It reads a slot of it.
    Read,
    /// It reads a slot of it, and builds a `Pair` of what it read, the inner one dying, for the outer to be built over.
    Rebuilt,
}

/// `main` builds a `Pair` nothing else holds over a `Pair` it reads again afterwards, and hands the first to `bump`, which reads its slot and builds a `Pair` of what it read beside its parameter dying. What `bump` does with what it read is `inner`'s to say.
fn built_over_a_value_read_again(inner: Inner) -> Module {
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
    let mut named = |name: &str| module.add_value(Some(name.into()));
    // What it reads of `x`, and the `Pair` it builds of that.
    let (read, built) = match inner {
        Inner::Kept => (None, None),
        Inner::Read => (Some(named("w")), None),
        Inner::Rebuilt => (Some(named("w")), Some(named("y"))),
    };
    let mut after_read = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(built.unwrap_or(x))]),
        next: handed,
    });
    if let (Some(w), Some(y)) = (read, built) {
        after_read = module.add_node(Node::LetValue {
            result: y,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(w)]),
            next: after_read,
        });
    }
    if let Some(w) = read {
        after_read = module.add_node(Node::LetIntrinsic {
            result: w,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(x)],
            next: after_read,
        });
    }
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

/// A value something else holds, stored in a payload's slot, shares that slot and leaves the construction over it one nothing else holds, which is rebuilt where it dies, whether or not a reader reads a slot of the value. Stored in a slot whose reads hand out a row that may be rebuilt, it is a child, and the construction is shared with it.
#[test]
fn a_shared_payload_shares_its_slot_and_a_shared_child_its_construction() {
    for (inner, rebuilt) in [(Inner::Kept, 1), (Inner::Read, 1), (Inner::Rebuilt, 0)] {
        assert_eq!(
            in_place(&built_over_a_value_read_again(inner)).rows.len(),
            rebuilt,
            "{inner:?}"
        );
    }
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

/// `main` builds a `Fork` over a `Pair` and enters a loop over it. A round reads the `Pair` out of the loop's parameter, hands the parameter to a continuation that reads its tag, and then builds a `Pair` of the inner one's slot beside it dying. Its next round is of a `Fork` built over what it built, or, where `itself`, of the parameter again.
fn looked_into_before_an_update(itself: bool) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let fork = module.add_row(Row {
            debug_name: Some("Fork".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let [v, inner, p, t, l, s, tag, x, built, onward] = [
            "v", "inner", "p", "t", "l", "s", "tag", "x", "built", "onward",
        ]
        .map(|name| module.add_value(Some(name.into())));
        let [round, look, update, done] = [(); 4].map(|()| module.reserve_continuation());
        let to = |target, args| Edge { target, args };
        let get = |row, index, of| (Intrinsic::RowGet(row, index), vec![Atom::Value(of)]);

        let again = |next| Node::ApplyCont(to(round, vec![Atom::Value(next)]));
        let next = match itself {
            true => module.add_node(again(t)),
            false => {
                let next = module.add_node(again(onward));
                module.add_node(Node::LetValue {
                    result: onward,
                    value: ValueExpr::Row(fork, vec![nat(1), Atom::Value(built)]),
                    next,
                })
            }
        };
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
            next,
        });
        let (op, args) = get(pair, 1, l);
        let update_body = module.add_node(Node::LetIntrinsic {
            result: x,
            op,
            args,
            next: build,
        });
        let pick = module.add_node(Node::Switch {
            scrutinee: Atom::Value(tag),
            cases: std::collections::BTreeMap::from([(0, to(done, vec![]))]),
            default: Some(to(update, vec![])),
        });
        let (op, args) = get(fork, 0, s);
        let look_body = module.add_node(Node::LetIntrinsic {
            result: tag,
            op,
            args,
            next: pick,
        });
        let enter_look = module.add_node(Node::ApplyCont(to(look, vec![Atom::Value(t)])));
        let looks = module.add_node(Node::LetCont {
            continuations: vec![look, update],
            body: enter_look,
        });
        let (op, args) = get(fork, 1, t);
        let round_body = module.add_node(Node::LetIntrinsic {
            result: l,
            op,
            args,
            next: looks,
        });
        let done_body = module.add_node(halt_zero());
        for (continuation, params, body) in [
            (update, vec![], update_body),
            (look, vec![s], look_body),
            (round, vec![t], round_body),
            (done, vec![], done_body),
        ] {
            module.define_continuation(
                continuation,
                Continuation {
                    lineage: None,
                    debug_name: None,
                    params,
                    body,
                    terminates: false,
                },
            );
        }

        let enter = module.add_node(Node::ApplyCont(to(round, vec![Atom::Value(p)])));
        let scope = module.add_node(Node::LetCont {
            continuations: vec![round, done],
            body: enter,
        });
        let build_p = module.add_node(Node::LetValue {
            result: p,
            value: ValueExpr::Row(fork, vec![nat(1), Atom::Value(inner)]),
            next: scope,
        });
        let build_inner = module.add_node(Node::LetValue {
            result: inner,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(v)]),
            next: build_p,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: build_inner,
        })
    })
}

/// What a round writes into a part of the loop's parameter is written before the next round looks into its own parameter, which is another object: the part is rebuilt, and the parameter with it. Where the round hands its parameter on as the next round's, that look finds what this round wrote, and the part is copied.
#[test]
fn a_part_updated_after_its_holder_was_looked_into_is_rebuilt_where_the_next_round_holds_another() {
    let another = looked_into_before_an_update(false);
    assert_eq!(in_place(&another).rows.len(), 2, "{another}");

    let same = looked_into_before_an_update(true);
    assert_eq!(in_place(&same).rows.len(), 0, "{same}");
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

/// A child read out of a value and handed beside it names what the value holds in that slot, so a rebuild of what another name reads out of that slot would write what the first still reads: the holder, which nothing names again, is written instead. Handed beside another value, the child leaves what is read out of that one to be written.
#[test]
fn a_child_handed_beside_its_holder_is_written_into_by_nothing_the_other_reads() {
    for (apart, row) in [(false, "built into p"), (true, "built into b_inner")] {
        let module = child_beside_its_holder(apart);
        assert_eq!(rebuilt(&module), [row], "apart: {apart}\n{module}");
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

/// `main` builds `p`, a `Fork` over a number and a `Pair`, and enters a continuation `k` with it, which reads both out of its parameter, adds to the number and only then reads the `Pair`'s slot. The continuation `k` goes on to builds a `Fork` keeping `p`'s `Pair`, beside `p` dying.
fn number_used_before_the_part_beside_it() -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let fork = module.add_row(Row {
            debug_name: Some("Fork".into()),
            slots: vec![Slot::Tag, Slot::Opaque, Slot::Opaque],
        });
        let [x, inner, p, t, at, part, sum, slot, total] =
            ["x", "inner", "p", "t", "at", "part", "sum", "slot", "total"]
                .map(|name| module.add_value(Some(name.into())));
        let [answer, held, built] =
            ["answer", "held", "built"].map(|name| module.add_value(Some(name.into())));
        let [k, after] = [(); 2].map(|()| module.reserve_continuation());
        let add = |left, right| (Intrinsic::NatAdd, vec![left, right]);
        let get = |row, index, of| (Intrinsic::RowGet(row, index), vec![Atom::Value(of)]);
        let ends = |module: &mut Module, steps: Vec<(ValueId, (Intrinsic, Vec<Atom>))>, end| {
            steps
                .into_iter()
                .rev()
                .fold(end, |next, (result, (op, args))| {
                    module.add_node(Node::LetIntrinsic {
                        result,
                        op,
                        args,
                        next,
                    })
                })
        };

        let exit = module.add_node(halt(vec![Atom::Value(answer)]));
        let build = module.add_node(Node::LetValue {
            result: built,
            value: ValueExpr::Row(fork, vec![nat(1), Atom::Value(answer), Atom::Value(held)]),
            next: exit,
        });
        let after_body = ends(module, vec![(held, get(fork, 2, p))], build);
        let leave = module.add_node(Node::ApplyCont(Edge {
            target: after,
            args: vec![Atom::Value(total)],
        }));
        let k_body = ends(
            module,
            vec![
                (at, get(fork, 1, t)),
                (part, get(fork, 2, t)),
                (sum, add(Atom::Value(at), nat(1))),
                (slot, get(pair, 1, part)),
                (total, add(Atom::Value(sum), Atom::Value(slot))),
            ],
            leave,
        );
        for (continuation, param, body) in [(k, t, k_body), (after, answer, after_body)] {
            module.define_continuation(
                continuation,
                Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![param],
                    body,
                    terminates: false,
                },
            );
        }

        let enter = module.add_node(Node::ApplyCont(Edge {
            target: k,
            args: vec![Atom::Value(p)],
        }));
        let scope = module.add_node(Node::LetCont {
            continuations: vec![k, after],
            body: enter,
        });
        let build_p = module.add_node(Node::LetValue {
            result: p,
            value: ValueExpr::Row(fork, vec![nat(1), Atom::Value(x), Atom::Value(inner)]),
            next: scope,
        });
        let build_inner = module.add_node(Node::LetValue {
            result: inner,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
            next: build_p,
        });
        ends(module, vec![(x, add(nat(3), nat(4)))], build_inner)
    })
}

/// A number read out of a borrowed parameter holds nothing a write lands in, so using it while a part read beside it is still read leaves the parameter borrowed, and what it was handed is rebuilt where it dies after: as a loop looking a key up in a map tests a branch's bit before it reads the twig the bit picks, and leaves the insert after it the one name of the map.
#[test]
fn a_number_used_while_a_part_beside_it_is_read_leaves_what_holds_them_borrowed() {
    let module = number_used_before_the_part_beside_it();
    assert_eq!(in_place(&module).rows.len(), 1, "{module}");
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

/// `main` builds a list of a value nothing else holds, appends to it, settles what the append answers and updates that at index 0; it reads the update's length and, where `read`, the first list's after it.
fn settled_over_an_append(read: bool) -> Module {
    module_with(|module| {
        let [v, x, r, s, u, a, b] =
            ["v", "x", "r", "s", "u", "a", "b"].map(|name| module.add_value(Some(name.into())));
        let mut next = module.add_node(halt(vec![Atom::Value(a)]));
        if read {
            next = module.add_node(Node::LetIntrinsic {
                result: b,
                op: Intrinsic::ListLen,
                args: vec![Atom::Value(x)],
                next,
            });
        }
        for (result, op, args) in [
            (a, Intrinsic::ListLen, vec![Atom::Value(u)]),
            (
                u,
                Intrinsic::ListSet,
                vec![Atom::Value(s), nat(0), Atom::Value(v)],
            ),
            (s, Intrinsic::ListSettle, vec![Atom::Value(r)]),
            (
                r,
                Intrinsic::ListAppend,
                vec![Atom::Value(x), Atom::Value(v)],
            ),
        ] {
            next = module.add_node(Node::LetIntrinsic {
                result,
                op,
                args,
                next,
            });
        }
        let built = module.add_node(Node::LetValue {
            result: x,
            value: ValueExpr::List(vec![Atom::Value(v), Atom::Value(v)]),
            next,
        });
        module.add_node(Node::LetIntrinsic {
            result: v,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next: built,
        })
    })
}

/// An append may write past its list's end in the same storage, and a settle may answer that storage as a leaf, so an update of the leaf would be read through the first list: it copies where that list is read after it, and writes in place where nothing reads the list again.
#[test]
fn an_update_of_a_settled_append_copies_while_the_first_list_is_read() {
    for (read, written) in [(true, 0), (false, 1)] {
        let module = settled_over_an_append(read);
        assert_eq!(in_place(&module).lists.len(), written, "{read}\n{module}");
    }
}

/// `main` builds a list of two `Pair`s nothing else holds, reads the first, builds a `Pair` of its slot beside it dying, and updates the list at `at` with what it built. Then it measures the list, or, where `read`, reads the first `Pair` out of it again.
fn element_written_back(at: u32, read: bool) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let [v, p, q, l, e, f, n, u] = ["v", "p", "q", "l", "e", "f", "n", "u"]
            .map(|name| module.add_value(Some(name.into())));
        let after = match read {
            true => {
                let first = module.add_value(Some("first".into()));
                let exit = halt_on_slot(module, pair, first);
                module.add_node(Node::LetIntrinsic {
                    result: first,
                    op: Intrinsic::ListGet,
                    args: vec![Atom::Value(u), nat(0)],
                    next: exit,
                })
            }
            false => {
                let a = module.add_value(Some("a".into()));
                let exit = module.add_node(halt(vec![Atom::Value(a)]));
                module.add_node(Node::LetIntrinsic {
                    result: a,
                    op: Intrinsic::ListLen,
                    args: vec![Atom::Value(u)],
                    next: exit,
                })
            }
        };
        let update = module.add_node(Node::LetIntrinsic {
            result: u,
            op: Intrinsic::ListSet,
            args: vec![Atom::Value(l), nat(at), Atom::Value(n)],
            next: after,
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

/// An element read at the index an update then writes over is held by nothing else once its list is unique, so what is built of it is rebuilt into it. Read at another index than the one written, the list still holds it after the update: it is rebuilt all the same where nothing reads the list there again, and copied where something does.
#[test]
fn an_element_an_update_writes_over_is_held_by_nothing_else() {
    for (at, read, rows) in [
        (0, false, vec!["n into e"]),
        (0, true, vec!["n into e"]),
        (1, false, vec!["n into e"]),
        (1, true, vec![]),
    ] {
        let module = element_written_back(at, read);
        assert_eq!(rebuilt(&module), rows, "{module}");
        assert_eq!(in_place(&module).lists.len(), 1, "{module}");
    }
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

/// A part read out of a whole and passed over, the whole handed on only where the part is not taken, is held by nothing else where it is taken: the arm that takes it rebuilds it, an element of a list or a field of a product alike. The arm that hands the whole on builds a `Pair` too where told to, and that one is no rebuild of the part, which is the whole's there.
#[test]
fn a_part_a_search_passes_over_is_held_by_nothing_else_where_it_is_taken() {
    for element in [true, false] {
        for built_between in [false, true] {
            let module = passed_over(element, built_between, Handed::Neither);
            assert_eq!(rebuilt(&module), ["n into e"], "{module}");
        }
    }
}

/// A part the switch hands out on the edge of the arm that takes it, while the other arm hands the whole on, is held by nothing else where it is taken: nothing reads the whole past that edge, so the arm rebuilds it, as a search's loop answering the twig it stops on leaves the twig its own. That the other edge hands the part on beside the whole changes nothing there.
#[test]
fn a_part_handed_out_on_the_edge_that_takes_it_is_held_by_nothing_else_there() {
    for element in [true, false] {
        for handed in [Handed::Taking, Handed::Both] {
            let module = passed_over(element, false, handed);
            assert_eq!(rebuilt(&module), ["n into e"], "{module}");
        }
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

/// What keeps a part under no name its holder's reader follows.
#[derive(Debug, Clone, Copy)]
enum Keeper {
    Value,
    Closure,
    Cell,
}

/// The operation `operate` makes of the continuation it resumes, which binds `params` and goes on to `next`.
fn resuming(
    module: &mut Module,
    params: Vec<ValueId>,
    next: NodeId,
    operate: impl FnOnce(ContinuationId) -> Node,
) -> NodeId {
    let resumed = module.reserve_continuation();
    module.define_continuation(
        resumed,
        Continuation {
            lineage: None,
            debug_name: None,
            params,
            body: next,
            terminates: false,
        },
    );
    let operation = module.add_node(operate(resumed));
    module.add_node(Node::LetCont {
        continuations: vec![resumed],
        body: operation,
    })
}

/// `main` builds `p` and `q`, each a `Pair` over a part of its own, a `Pair` or, where `listed`, a list, reads `p`'s part into `held`, or `q`'s where `apart`, leaves it with `keeper`, a `Holder` built of it, a function that answers it or a cell filled with it, hands `p` to `deep`, and has the part back from `keeper` once `deep` returns. `deep(t)` reads its parameter's part and builds a `Pair` beside it dying, or updates it where it is a list.
fn part_kept_before_its_holder_is_handed_on(keeper: Keeper, listed: bool, apart: bool) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let deep = module.reserve_function();
        let deep_return = module.reserve_continuation();
        let [t, part, written] =
            ["t", "part", "written"].map(|name| module.add_value(Some(name.into())));
        let hands = module.add_node(Node::ApplyCont(Edge {
            target: deep_return,
            args: vec![Atom::Value(written)],
        }));
        let write = match listed {
            true => module.add_node(Node::LetIntrinsic {
                result: written,
                op: Intrinsic::ListSet,
                args: vec![Atom::Value(part), nat(0), nat(9)],
                next: hands,
            }),
            false => {
                let slot = module.add_value(Some("slot".into()));
                let build = module.add_node(Node::LetValue {
                    result: written,
                    value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(slot)]),
                    next: hands,
                });
                module.add_node(Node::LetIntrinsic {
                    result: slot,
                    op: Intrinsic::RowGet(pair, 1),
                    args: vec![Atom::Value(part)],
                    next: build,
                })
            }
        };
        let deep_body = module.add_node(Node::LetIntrinsic {
            result: part,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(t)],
            next: write,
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

        let [x, p_part, q_part, p, q, held, handed, again, read] = [
            "x", "p_part", "q_part", "p", "q", "held", "handed", "again", "read",
        ]
        .map(|name| module.add_value(Some(name.into())));
        let exit = module.add_node(halt(vec![Atom::Value(read)]));
        let (op, args) = match listed {
            true => (Intrinsic::ListGet, vec![Atom::Value(again), nat(0)]),
            false => (Intrinsic::RowGet(pair, 1), vec![Atom::Value(again)]),
        };
        let read_part = module.add_node(Node::LetIntrinsic {
            result: read,
            op,
            args,
            next: exit,
        });
        let hand_on = |module: &mut Module, read_back: NodeId| {
            resuming(module, vec![handed], read_back, |after| Node::ApplyFun {
                callee: Callee::Known(deep),
                args: vec![Atom::Value(p)],
                return_to: after,
            })
        };
        let keep = match keeper {
            Keeper::Value => {
                let holder = module.add_row(Row {
                    debug_name: Some("Holder".into()),
                    slots: vec![Slot::Opaque],
                });
                let kept = module.add_value(Some("kept".into()));
                let read_back = module.add_node(Node::LetIntrinsic {
                    result: again,
                    op: Intrinsic::RowGet(holder, 0),
                    args: vec![Atom::Value(kept)],
                    next: read_part,
                });
                let next = hand_on(module, read_back);
                module.add_node(Node::LetValue {
                    result: kept,
                    value: ValueExpr::Row(holder, vec![Atom::Value(held)]),
                    next,
                })
            }
            Keeper::Closure => {
                let answering = module.reserve_function();
                let answer = module.reserve_continuation();
                let body = module.add_node(Node::ApplyCont(Edge {
                    target: answer,
                    args: vec![Atom::Value(held)],
                }));
                module.define_function(
                    answering,
                    Function {
                        lineage: None,
                        debug_name: Some("answering".into()),
                        params: vec![],
                        return_cont: answer,
                        body,
                        droppable: Droppable::Never,
                        terminates: false,
                    },
                );
                let read_back =
                    resuming(module, vec![again], read_part, |resumed| Node::ApplyFun {
                        callee: Callee::Known(answering),
                        args: vec![],
                        return_to: resumed,
                    });
                let body = hand_on(module, read_back);
                module.add_node(Node::LetFun {
                    functions: vec![answering],
                    body,
                })
            }
            Keeper::Cell => {
                let [cell, accepted, present] =
                    ["cell", "accepted", "present"].map(|name| module.add_value(Some(name.into())));
                let read_back = resuming(module, vec![present, again], read_part, |resumed| {
                    Node::Cell {
                        op: CellOp::Poll,
                        args: vec![Atom::Value(cell)],
                        return_to: resumed,
                    }
                });
                let next = hand_on(module, read_back);
                let fill = resuming(module, vec![accepted], next, |resumed| Node::Cell {
                    op: CellOp::Fill,
                    args: vec![Atom::Value(cell), Atom::Value(held)],
                    return_to: resumed,
                });
                resuming(module, vec![cell], fill, |resumed| Node::Cell {
                    op: CellOp::Reserve,
                    args: vec![],
                    return_to: resumed,
                })
            }
        };
        let mut next = module.add_node(Node::LetIntrinsic {
            result: held,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(if apart { q } else { p })],
            next: keep,
        });
        for (whole, part) in [(q, q_part), (p, p_part)] {
            let build = module.add_node(Node::LetValue {
                result: whole,
                value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(part)]),
                next,
            });
            next = module.add_node(Node::LetValue {
                result: part,
                value: match listed {
                    true => ValueExpr::List(vec![Atom::Value(x)]),
                    false => ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
                },
                next: build,
            });
        }
        let compute = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next,
        });
        module.add_node(Node::LetFun {
            functions: vec![deep],
            body: compute,
        })
    })
}

/// A part left with a new value, a closure or a cell before what it was read out of is handed on is that keeper's too: the callee may write into no part it reads there, a row or a list, though the name the part was read under is dead.
#[test]
fn a_part_kept_before_its_holder_is_handed_on_is_written_into_by_nothing_the_callee_reads() {
    for keeper in [Keeper::Value, Keeper::Closure, Keeper::Cell] {
        for listed in [false, true] {
            for (apart, written) in [(false, 0), (true, 1)] {
                let module = part_kept_before_its_holder_is_handed_on(keeper, listed, apart);
                module.verify().unwrap();
                let found = in_place(&module);
                assert_eq!(
                    found.rows.len() + found.lists.len(),
                    written,
                    "{keeper:?}, listed: {listed}, apart: {apart}: {found:?}\n{module}"
                );
            }
        }
    }
}

/// `main` builds `p` and `q`, each a `Pair` over a `Pair` of its own, and hands `p`, or `q` where `apart`, to `via`, whose tail call `pick(t)` hands back the part it reads: an accessor's read, answered where no call resumes. It then hands `p` to `deep`, which builds a `Pair` beside the part it reads dying, and reads what `via` handed back.
fn part_handed_back_through_a_tail_call(apart: bool) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let [pick, via, deep] = std::array::from_fn(|_| module.reserve_function());
        let [pick_return, via_return, deep_return, resumed, after] =
            std::array::from_fn(|_| module.reserve_continuation());
        let function = |param, return_cont, body| Function {
            lineage: None,
            debug_name: None,
            params: vec![param],
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        };
        let continuation = |param, body| Continuation {
            lineage: None,
            debug_name: None,
            params: vec![param],
            body,
            terminates: false,
        };
        let [t, field, u, w, part, slot, written] = std::array::from_fn(|_| module.add_value(None));
        let hands = module.add_node(Node::ApplyCont(Edge {
            target: pick_return,
            args: vec![Atom::Value(field)],
        }));
        let picks = module.add_node(Node::LetIntrinsic {
            result: field,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(t)],
            next: hands,
        });
        module.define_function(pick, function(t, pick_return, picks));
        let tail = module.add_node(Node::ApplyFun {
            callee: Callee::Known(pick),
            args: vec![Atom::Value(u)],
            return_to: via_return,
        });
        module.define_function(via, function(u, via_return, tail));
        let hands = module.add_node(Node::ApplyCont(Edge {
            target: deep_return,
            args: vec![Atom::Value(written)],
        }));
        let build = module.add_node(Node::LetValue {
            result: written,
            value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(slot)]),
            next: hands,
        });
        let reads_slot = module.add_node(Node::LetIntrinsic {
            result: slot,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(part)],
            next: build,
        });
        let reads_part = module.add_node(Node::LetIntrinsic {
            result: part,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(w)],
            next: reads_slot,
        });
        module.define_function(deep, function(w, deep_return, reads_part));

        let [x, p_part, q_part, p, q, held, handed, read] =
            std::array::from_fn(|_| module.add_value(None));
        let exit = module.add_node(halt(vec![Atom::Value(read)]));
        let reads_held = module.add_node(Node::LetIntrinsic {
            result: read,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(held)],
            next: exit,
        });
        module.define_continuation(after, continuation(handed, reads_held));
        let writes = module.add_node(Node::ApplyFun {
            callee: Callee::Known(deep),
            args: vec![Atom::Value(p)],
            return_to: after,
        });
        let writes = module.add_node(Node::LetCont {
            continuations: vec![after],
            body: writes,
        });
        module.define_continuation(resumed, continuation(held, writes));
        let asks = module.add_node(Node::ApplyFun {
            callee: Callee::Known(via),
            args: vec![Atom::Value(if apart { q } else { p })],
            return_to: resumed,
        });
        let mut next = module.add_node(Node::LetCont {
            continuations: vec![resumed],
            body: asks,
        });
        for (whole, part) in [(q, q_part), (p, p_part)] {
            let build = module.add_node(Node::LetValue {
                result: whole,
                value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(part)]),
                next,
            });
            next = module.add_node(Node::LetValue {
                result: part,
                value: ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)]),
                next: build,
            });
        }
        let compute = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next,
        });
        module.add_node(Node::LetFun {
            functions: vec![pick, via, deep],
            body: compute,
        })
    })
}

/// A part an accessor reads is its caller's own field read only where the call is followed to what it resumes: a tail call hands the part to a caller that knows it by no name, so what it was read out of is owned, and no callee writes into the part afterwards.
#[test]
fn a_part_an_accessors_tail_call_hands_back_is_written_into_by_no_later_callee() {
    for (apart, written) in [(false, 0), (true, 1)] {
        let module = part_handed_back_through_a_tail_call(apart);
        module.verify().unwrap();
        let found = in_place(&module);
        assert_eq!(
            found.rows.len(),
            written,
            "apart: {apart}: {found:?}\n{module}"
        );
    }
}

/// `main` builds a `Pair` over a list of one, a number, or a `Pair` where `rows`, reads the list and its element, hands the `Pair` to `deep`, which updates the list it reads there, and then reads the element.
fn element_kept_past_its_lists_holder(rows: bool) -> Module {
    module_with(|module| {
        let pair = module.add_row(Row {
            debug_name: Some("Pair".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let deep = module.reserve_function();
        let [deep_return, after] = std::array::from_fn(|_| module.reserve_continuation());
        let [t, part, updated] = std::array::from_fn(|_| module.add_value(None));
        let hands = module.add_node(Node::ApplyCont(Edge {
            target: deep_return,
            args: vec![Atom::Value(updated)],
        }));
        let update = module.add_node(Node::LetIntrinsic {
            result: updated,
            op: Intrinsic::ListSet,
            args: vec![Atom::Value(part), nat(0), nat(9)],
            next: hands,
        });
        let deep_body = module.add_node(Node::LetIntrinsic {
            result: part,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(t)],
            next: update,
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

        let [x, inner, list, p, held, element, handed] =
            std::array::from_fn(|_| module.add_value(None));
        let after_body = match rows {
            false => module.add_node(halt(vec![Atom::Value(element)])),
            true => {
                let read = module.add_value(None);
                let exit = module.add_node(halt(vec![Atom::Value(read)]));
                module.add_node(Node::LetIntrinsic {
                    result: read,
                    op: Intrinsic::RowGet(pair, 1),
                    args: vec![Atom::Value(element)],
                    next: exit,
                })
            }
        };
        module.define_continuation(
            after,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![handed],
                body: after_body,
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
        let read_element = module.add_node(Node::LetIntrinsic {
            result: element,
            op: Intrinsic::ListGet,
            args: vec![Atom::Value(held), nat(0)],
            next: scope,
        });
        let read_list = module.add_node(Node::LetIntrinsic {
            result: held,
            op: Intrinsic::RowGet(pair, 1),
            args: vec![Atom::Value(p)],
            next: read_element,
        });
        let mut next = read_list;
        for (result, value) in [
            (p, ValueExpr::Row(pair, vec![nat(1), Atom::Value(list)])),
            (
                list,
                ValueExpr::List(vec![Atom::Value(if rows { inner } else { x })]),
            ),
            (inner, ValueExpr::Row(pair, vec![nat(1), Atom::Value(x)])),
        ] {
            next = module.add_node(Node::LetValue {
                result,
                value,
                next,
            });
        }
        let compute = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next,
        });
        module.add_node(Node::LetFun {
            functions: vec![deep],
            body: compute,
        })
    })
}

/// A number read out of a list is no part of what holds the list, so one still named once the holder is handed on keeps no write from the list; a row read out of it is.
#[test]
fn a_number_read_out_of_a_list_keeps_nothing_of_what_holds_it() {
    for (rows, written) in [(false, 1), (true, 0)] {
        let module = element_kept_past_its_lists_holder(rows);
        module.verify().unwrap();
        let found = in_place(&module);
        assert_eq!(
            found.lists.len(),
            written,
            "rows: {rows}: {found:?}\n{module}"
        );
    }
}

/// `main` builds `p` and `q`, each an `Outer` over a `Holder` over a list of its own, has `find` hand back `p`'s list, or `q`'s where `apart`, hands `p` to `touch`, and reads the list `find` handed back. `touch(u, tag, deep)` hands `u` back, or stores its list in a `Kind` under `tag`, or under a literal where `stated`, reads it out again, updates it, and builds an `Outer` over the update.
fn updated_out_of_a_tagged_row(stated: bool, apart: bool) -> Module {
    module_with(|module| {
        let [outer, holder] = ["Outer", "Holder"].map(|name| {
            module.add_row(Row {
                debug_name: Some(name.into()),
                slots: vec![Slot::Opaque],
            })
        });
        let kind = module.add_row(Row {
            debug_name: Some("Kind".into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        });
        let [find, touch] = std::array::from_fn(|_| module.reserve_function());
        let [find_return, touch_return, deeper] =
            std::array::from_fn(|_| module.reserve_continuation());
        let function = |name: &str, params, return_cont, body| Function {
            lineage: None,
            debug_name: Some(name.into()),
            params,
            return_cont,
            body,
            droppable: Droppable::Never,
            terminates: false,
        };
        let read = |module: &mut Module, result, row, slot, of, next| {
            module.add_node(Node::LetIntrinsic {
                result,
                op: Intrinsic::RowGet(row, slot),
                args: vec![Atom::Value(of)],
                next,
            })
        };
        let build = |module: &mut Module, result, row, atoms, next| {
            module.add_node(Node::LetValue {
                result,
                value: ValueExpr::Row(row, atoms),
                next,
            })
        };

        let [t, inner, xs] = ["t", "inner", "xs"].map(|name| module.add_value(Some(name.into())));
        let hands = module.add_node(Node::ApplyCont(Edge {
            target: find_return,
            args: vec![Atom::Value(xs)],
        }));
        let reads = read(module, xs, holder, 0, inner, hands);
        let body = read(module, inner, outer, 0, t, reads);
        module.define_function(find, function("find", vec![t], find_return, body));

        let [u, tag, deep, below, ys, k, zs, w, h, o] =
            ["u", "tag", "deep", "below", "ys", "k", "zs", "w", "h", "o"]
                .map(|name| module.add_value(Some(name.into())));
        let hands = module.add_node(Node::ApplyCont(Edge {
            target: touch_return,
            args: vec![Atom::Value(o)],
        }));
        let builds = build(module, o, outer, vec![Atom::Value(h)], hands);
        let builds = build(module, h, holder, vec![Atom::Value(w)], builds);
        let updates = module.add_node(Node::LetIntrinsic {
            result: w,
            op: Intrinsic::ListSet,
            args: vec![Atom::Value(zs), nat(0), nat(9)],
            next: builds,
        });
        let reads = read(module, zs, kind, 1, k, updates);
        let tagged = match stated {
            true => nat(1),
            false => Atom::Value(tag),
        };
        let stores = build(module, k, kind, vec![tagged, Atom::Value(ys)], reads);
        let reads = read(module, ys, holder, 0, below, stores);
        let reads = read(module, below, outer, 0, u, reads);
        module.define_continuation(
            deeper,
            Continuation {
                lineage: None,
                debug_name: None,
                params: vec![],
                body: reads,
                terminates: false,
            },
        );
        let switch = module.add_node(Node::Switch {
            scrutinee: Atom::Value(deep),
            cases: std::collections::BTreeMap::from([(
                0,
                Edge {
                    target: touch_return,
                    args: vec![Atom::Value(u)],
                },
            )]),
            default: Some(Edge {
                target: deeper,
                args: vec![],
            }),
        });
        let body = module.add_node(Node::LetCont {
            continuations: vec![deeper],
            body: switch,
        });
        module.define_function(
            touch,
            function("touch", vec![u, tag, deep], touch_return, body),
        );

        let [x, p, q, held, touched, first] = ["x", "p", "q", "held", "touched", "first"]
            .map(|name| module.add_value(Some(name.into())));
        let exit = module.add_node(halt(vec![Atom::Value(first)]));
        let reads = module.add_node(Node::LetIntrinsic {
            result: first,
            op: Intrinsic::ListGet,
            args: vec![Atom::Value(held), nat(0)],
            next: exit,
        });
        let touches = resuming(module, vec![touched], reads, |after| Node::ApplyFun {
            callee: Callee::Known(touch),
            args: vec![Atom::Value(p), nat(1), nat(1)],
            return_to: after,
        });
        let mut next = resuming(module, vec![held], touches, |after| Node::ApplyFun {
            callee: Callee::Known(find),
            args: vec![Atom::Value(if apart { q } else { p })],
            return_to: after,
        });
        for whole in [q, p] {
            let [list, part] = ["list", "part"].map(|name| module.add_value(Some(name.into())));
            let builds = build(module, whole, outer, vec![Atom::Value(part)], next);
            let builds = build(module, part, holder, vec![Atom::Value(list)], builds);
            next = module.add_node(Node::LetValue {
                result: list,
                value: ValueExpr::List(vec![Atom::Value(x)]),
                next: builds,
            });
        }
        let compute = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next,
        });
        module.add_node(Node::LetFun {
            functions: vec![find, touch],
            body: compute,
        })
    })
}

/// A list stored in a row under a computed tag is updated where any read of that slot hands it to an update, as one stored under a literal tag is: what looked it up before keeps it, and nothing writes into it.
#[test]
fn a_list_stored_under_a_computed_tag_is_updated_where_a_read_of_the_row_updates_it() {
    for stated in [true, false] {
        for (apart, written) in [(false, 0), (true, 1)] {
            let module = updated_out_of_a_tagged_row(stated, apart);
            module.verify().unwrap();
            assert_eq!(
                in_place(&module).lists.len(),
                written,
                "stated: {stated}, apart: {apart}\n{module}"
            );
        }
    }
}

/// `main` builds an `Outer` over a `Holder` over a list, and enters a loop holding another list. Each round reads the `Holder` out of the `Outer`, by a read or, where `accessed`, by a call of `pick`, whose return hands back that read. A round that goes on hands the next the `Holder`'s list where `held`, and the list it holds otherwise; the last updates the `Holder`'s list and reads the one it holds.
fn read_on_two_rounds(accessed: bool, held: bool) -> Module {
    module_with(|module| {
        let [outer, holder] = ["Outer", "Holder"].map(|name| {
            module.add_row(Row {
                debug_name: Some(name.into()),
                slots: vec![Slot::Opaque],
            })
        });
        let [round, last, onward] = std::array::from_fn(|_| module.reserve_continuation());
        let continuation = |params, body| Continuation {
            lineage: None,
            debug_name: None,
            params,
            body,
            terminates: false,
        };
        let [x, list, part, whole, other, k, q, r, b, j, w, first] = [
            "x", "list", "part", "whole", "other", "k", "q", "r", "b", "j", "w", "first",
        ]
        .map(|name| module.add_value(Some(name.into())));

        let exit = module.add_node(halt(vec![Atom::Value(first)]));
        let reads = module.add_node(Node::LetIntrinsic {
            result: first,
            op: Intrinsic::ListGet,
            args: vec![Atom::Value(q), nat(0)],
            next: exit,
        });
        let updates = module.add_node(Node::LetIntrinsic {
            result: w,
            op: Intrinsic::ListSet,
            args: vec![Atom::Value(b), nat(0), nat(9)],
            next: reads,
        });
        let body = module.add_node(Node::LetIntrinsic {
            result: b,
            op: Intrinsic::RowGet(holder, 0),
            args: vec![Atom::Value(r)],
            next: updates,
        });
        module.define_continuation(last, continuation(vec![], body));

        let a = held.then(|| module.add_value(Some("a".into())));
        let enters = module.add_node(Node::ApplyCont(Edge {
            target: round,
            args: vec![Atom::Value(j), Atom::Value(a.unwrap_or(q))],
        }));
        let reads = match a {
            Some(a) => module.add_node(Node::LetIntrinsic {
                result: a,
                op: Intrinsic::RowGet(holder, 0),
                args: vec![Atom::Value(r)],
                next: enters,
            }),
            None => enters,
        };
        let body = module.add_node(Node::LetIntrinsic {
            result: j,
            op: Intrinsic::NatSub,
            args: vec![Atom::Value(k), nat(1)],
            next: reads,
        });
        module.define_continuation(onward, continuation(vec![], body));

        let switch = module.add_node(Node::Switch {
            scrutinee: Atom::Value(k),
            cases: std::collections::BTreeMap::from([(
                0,
                Edge {
                    target: last,
                    args: vec![],
                },
            )]),
            default: Some(Edge {
                target: onward,
                args: vec![],
            }),
        });
        let arms = module.add_node(Node::LetCont {
            continuations: vec![last, onward],
            body: switch,
        });
        let pick = accessed.then(|| {
            let pick = module.reserve_function();
            let pick_return = module.reserve_continuation();
            let [t, picked] = ["t", "picked"].map(|name| module.add_value(Some(name.into())));
            let hands = module.add_node(Node::ApplyCont(Edge {
                target: pick_return,
                args: vec![Atom::Value(picked)],
            }));
            let body = module.add_node(Node::LetIntrinsic {
                result: picked,
                op: Intrinsic::RowGet(outer, 0),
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
                    body,
                    droppable: Droppable::Never,
                    terminates: false,
                },
            );
            pick
        });
        let body = match pick {
            Some(pick) => resuming(module, vec![r], arms, |after| Node::ApplyFun {
                callee: Callee::Known(pick),
                args: vec![Atom::Value(whole)],
                return_to: after,
            }),
            None => module.add_node(Node::LetIntrinsic {
                result: r,
                op: Intrinsic::RowGet(outer, 0),
                args: vec![Atom::Value(whole)],
                next: arms,
            }),
        };
        module.define_continuation(round, continuation(vec![k, q], body));

        let enters = module.add_node(Node::ApplyCont(Edge {
            target: round,
            args: vec![nat(2), Atom::Value(other)],
        }));
        let mut next = module.add_node(Node::LetCont {
            continuations: vec![round],
            body: enters,
        });
        for (result, value) in [
            (other, ValueExpr::List(vec![Atom::Value(x)])),
            (whole, ValueExpr::Row(outer, vec![Atom::Value(part)])),
            (part, ValueExpr::Row(holder, vec![Atom::Value(list)])),
            (list, ValueExpr::List(vec![Atom::Value(x)])),
        ] {
            next = module.add_node(Node::LetValue {
                result,
                value,
                next,
            });
        }
        let compute = module.add_node(Node::LetIntrinsic {
            result: x,
            op: Intrinsic::NatAdd,
            args: vec![nat(3), nat(4)],
            next,
        });
        match pick {
            Some(pick) => module.add_node(Node::LetFun {
                functions: vec![pick],
                body: compute,
            }),
            None => compute,
        }
    })
}

/// What an accessor reads out of a value a loop binds once is one object on every round, as what a read there binds is: a part of it a round hands the next is written into by nothing that reads the part again.
#[test]
fn a_part_read_through_an_accessor_on_two_rounds_is_one_object() {
    for accessed in [false, true] {
        for (held, written) in [(true, 0), (false, 1)] {
            let module = read_on_two_rounds(accessed, held);
            module.verify().unwrap();
            assert_eq!(
                in_place(&module).lists.len(),
                written,
                "accessed: {accessed}, held: {held}\n{module}"
            );
        }
    }
}

/// `main` enters a loop with an `Answer` nothing else holds. Each round tests its parameter for a `Suspension`: where it is one, the round reads its slot and enters the next with a `Suspension` built of it, and otherwise it hands the `Answer` on to be read. No round is handed a `Suspension` but by the arm that already holds one. Where `entered`, `main` enters the loop with a `Suspension` of its own on one side of a test.
fn round_built_of_its_own(entered: bool) -> Module {
    let mut module = Module::new();
    let [answer, suspension] = ["Answer", "Suspension"].map(|name| {
        module.add_row(Row {
            debug_name: Some(name.into()),
            slots: vec![Slot::Tag, Slot::Opaque],
        })
    });
    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let [v, start, p, is, x, n, a] =
        ["v", "start", "p", "is", "x", "n", "a"].map(|name| module.add_value(Some(name.into())));
    let [round, done, again, tell] = [(); 4].map(|()| module.reserve_continuation());
    let to = |target, args| Edge { target, args };
    let block = |params, body| Continuation {
        lineage: None,
        debug_name: None,
        params,
        body,
        terminates: false,
    };

    let next = module.add_node(Node::ApplyCont(to(round, vec![Atom::Value(n)])));
    let build = module.add_node(Node::LetValue {
        result: n,
        value: ValueExpr::Row(suspension, vec![nat(1), Atom::Value(x)]),
        next,
    });
    let read = module.add_node(Node::LetIntrinsic {
        result: x,
        op: Intrinsic::RowGet(suspension, 1),
        args: vec![Atom::Value(p)],
        next: build,
    });
    module.define_continuation(again, block(vec![], read));
    let told = halt_on_slot(&mut module, answer, a);
    module.define_continuation(tell, block(vec![a], told));
    let hand = module.add_node(Node::ApplyCont(to(tell, vec![Atom::Value(p)])));
    module.define_continuation(done, block(vec![], hand));
    let pick = module.add_node(Node::Switch {
        scrutinee: Atom::Value(is),
        cases: std::collections::BTreeMap::from([(0, to(done, vec![]))]),
        default: Some(to(again, vec![])),
    });
    let arms = module.add_node(Node::LetCont {
        continuations: vec![done, again],
        body: pick,
    });
    let test = module.add_node(Node::LetIntrinsic {
        result: is,
        op: Intrinsic::IsRow(suspension),
        args: vec![Atom::Value(p)],
        next: arms,
    });
    module.define_continuation(round, block(vec![p], test));

    let enter = module.add_node(Node::ApplyCont(to(round, vec![Atom::Value(start)])));
    let enter = match entered {
        false => enter,
        true => {
            let first = module.add_value(Some("first".into()));
            let [begin, otherwise] = [(); 2].map(|()| module.reserve_continuation());
            let begins = module.add_node(Node::ApplyCont(to(round, vec![Atom::Value(first)])));
            let built = module.add_node(Node::LetValue {
                result: first,
                value: ValueExpr::Row(suspension, vec![nat(1), Atom::Value(v)]),
                next: begins,
            });
            module.define_continuation(begin, block(vec![], built));
            module.define_continuation(otherwise, block(vec![], enter));
            let pick = module.add_node(Node::Switch {
                scrutinee: Atom::Value(v),
                cases: std::collections::BTreeMap::from([(0, to(begin, vec![]))]),
                default: Some(to(otherwise, vec![])),
            });
            module.add_node(Node::LetCont {
                continuations: vec![begin, otherwise],
                body: pick,
            })
        }
    };
    let scope = module.add_node(Node::LetCont {
        continuations: vec![tell, round],
        body: enter,
    });
    let holder = module.add_node(Node::LetValue {
        result: start,
        value: ValueExpr::Row(answer, vec![nat(1), Atom::Value(v)]),
        next: scope,
    });
    let body = module.add_node(Node::LetIntrinsic {
        result: v,
        op: Intrinsic::NatAdd,
        args: vec![nat(3), nat(4)],
        next: holder,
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

/// A construction whose value holds its row only by what the construction itself hands back is a rebuild as any is: no flow builds the row, so no run reaches it, and the read before it holds it to the row.
#[test]
fn a_construction_only_its_own_rounds_reach_is_rebuilt_too() {
    for entered in [false, true] {
        let mut module = round_built_of_its_own(entered);
        assert_eq!(
            in_place(&module).rows.len(),
            1,
            "entered: {entered}\n{module}"
        );
        rebuild_in_place(&mut module);
        module.verify().unwrap();
        let rebuilt = module
            .live_nodes()
            .filter(|(_, node)| {
                matches!(
                    node,
                    Node::LetValue {
                        value: ValueExpr::Rebuilt { .. },
                        ..
                    }
                )
            })
            .count();
        assert_eq!(rebuilt, 1, "entered: {entered}\n{module}");
    }
}
