use {
    super::*,
    crate::{test_support::*, *},
    curios_num::Natural,
};

/// A function returning a one-field tuple through its own return continuation — the shape a caller takes apart.
fn returning_callee(module: &mut Module, name: &str) -> FunctionId {
    let field = module.add_value(Some(format!("{name}/field")));
    let built = module.add_value(Some(format!("{name}/built")));
    let function = module.reserve_function();
    let sentinel = module.reserve_continuation();

    let ret = module.add_node(Node::ApplyCont(Edge {
        target: sentinel,
        args: vec![Atom::Value(built)],
    }));
    let body = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Tuple(vec![Atom::Value(field)]),
        next: ret,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![field],
            return_cont: sentinel,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    function
}

/// A resume continuation that reads its one parameter only through `TupleGet(0)` and `TupleGet(1)`, then exits with the second, which is what makes the result read through its fields: a projection nothing reads is no use.
fn projecting_resume(module: &mut Module, name: &str) -> ContinuationId {
    let result = module.add_value(Some(format!("{name}/result")));
    let tag = module.add_value(Some(format!("{name}/tag")));
    let payload = module.add_value(Some(format!("{name}/payload")));
    let resume = module.reserve_continuation();

    let exit = module.add_node(halt(vec![Atom::Value(payload)]));
    let second = module.add_node(Node::LetIntrinsic {
        result: payload,
        op: Intrinsic::TupleGet(1),
        args: vec![Atom::Value(result)],
        next: exit,
    });
    let first = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::TupleGet(0),
        args: vec![Atom::Value(result)],
        next: second,
    });
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![result],
            body: first,
            terminates: false,
        },
    );
    resume
}

/// A resume continuation that consumes its one parameter whole, by building a tuple around it.
fn opaque_resume(module: &mut Module, name: &str) -> ContinuationId {
    let result = module.add_value(Some(format!("{name}/result")));
    let held = module.add_value(Some(format!("{name}/held")));
    let resume = module.reserve_continuation();

    let exit = module.add_node(halt(vec![Atom::Value(held)]));
    let hold = module.add_node(Node::LetValue {
        result: held,
        value: ValueExpr::Tuple(vec![Atom::Value(result)]),
        next: exit,
    });
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![result],
            body: hold,
            terminates: false,
        },
    );
    resume
}

/// A function whose whole body is one call to `callee`. `resume` names where the result lands; `None` returns it straight to this function's caller, which is what makes the call a tail call.
fn calling_function(
    module: &mut Module,
    name: &str,
    callee: FunctionId,
    resume: Option<ContinuationId>,
) -> FunctionId {
    let argument = module.add_value(Some(format!("{name}/argument")));
    let function = module.reserve_function();
    let sentinel = module.reserve_continuation();

    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(callee),
        args: vec![Atom::Value(argument)],
        return_to: resume.unwrap_or(sentinel),
    });
    let body = match resume {
        Some(resume) => module.add_node(Node::LetCont {
            continuations: vec![resume],
            body: call,
        }),
        None => call,
    };
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![argument],
            return_cont: sentinel,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    function
}

#[test]
fn a_result_read_only_through_projections_is_returned_as_its_fields() {
    let mut module = Module::default();
    let callee = returning_callee(&mut module, "callee");
    let resume = projecting_resume(&mut module, "resume");
    let caller = calling_function(&mut module, "caller", callee, Some(resume));
    module.set_entry(caller);

    let protocols = return_protocols(&module);
    assert!(matches!(protocols[&callee], ReturnProtocol::Fields(2, _)));
    // The entry is pinned whatever its body does, because the host calls it and is not rewritten with the module.
    assert_eq!(protocols[&caller], ReturnProtocol::Tuple);
}

/// The interprocedural read: the resume itself projects nothing — it hands its parameter to a join point, and the projections live there. Deferred demand carries the refinement back through the jump, so the callee is split exactly as if the projections were local.
#[test]
fn a_result_projected_only_behind_a_forwarding_jump_is_returned_as_its_fields() {
    let mut module = Module::default();
    let callee = returning_callee(&mut module, "callee");
    let downstream = projecting_resume(&mut module, "downstream");

    let result = module.add_value(Some("resume/result".into()));
    let resume = module.reserve_continuation();
    let forward = module.add_node(Node::ApplyCont(Edge {
        target: downstream,
        args: vec![Atom::Value(result)],
    }));
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("resume".into()),
            params: vec![result],
            body: forward,
            terminates: false,
        },
    );

    let argument = module.add_value(Some("caller/argument".into()));
    let caller = module.reserve_function();
    let sentinel = module.reserve_continuation();
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(callee),
        args: vec![Atom::Value(argument)],
        return_to: resume,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![downstream, resume],
        body: call,
    });
    module.define_function(
        caller,
        Function {
            lineage: None,
            debug_name: Some("caller".into()),
            params: vec![argument],
            return_cont: sentinel,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(caller);

    assert!(matches!(
        return_protocols(&module)[&callee],
        ReturnProtocol::Fields(2, _)
    ));
}

#[test]
fn a_result_consumed_whole_stays_a_tuple() {
    let mut module = Module::default();
    let callee = returning_callee(&mut module, "callee");
    let resume = opaque_resume(&mut module, "resume");
    let caller = calling_function(&mut module, "caller", callee, Some(resume));
    module.set_entry(caller);

    assert_eq!(return_protocols(&module)[&callee], ReturnProtocol::Tuple);
}

/// `callee` is read only through projections and would be split on its own; `forwarder` is consumed whole and would not. `tail` decides whether the forwarder's call to it is a tail call, and so whether the two are one equivalence class or two.
fn chain(tail: bool) -> (Module, FunctionId, FunctionId) {
    let mut module = Module::default();
    let callee = returning_callee(&mut module, "callee");
    let inner = (!tail).then(|| projecting_resume(&mut module, "inner"));
    let forwarder = calling_function(&mut module, "forwarder", callee, inner);
    let outer = opaque_resume(&mut module, "outer");
    let entry = calling_function(&mut module, "entry", forwarder, Some(outer));
    module.set_entry(entry);
    (module, callee, forwarder)
}

#[test]
fn a_tail_call_chain_is_decided_together() {
    let (separate, callee, forwarder) = chain(false);
    let protocols = return_protocols(&separate);
    // Apart, the two disagree: one result is taken apart at its call site and the other is not.
    assert!(matches!(protocols[&callee], ReturnProtocol::Fields(2, _)));
    assert_eq!(protocols[&forwarder], ReturnProtocol::Tuple);

    let (joined, callee, forwarder) = chain(true);
    let protocols = return_protocols(&joined);
    // The tail call lowers to `return_call`, whose results must match the caller's, so the disagreement is resolved downward for both.
    assert_eq!(protocols[&callee], ReturnProtocol::Tuple);
    assert_eq!(protocols[&forwarder], ReturnProtocol::Tuple);
}

#[test]
fn a_callee_the_entry_tail_calls_keeps_the_host_protocol() {
    let mut module = Module::default();
    let callee = returning_callee(&mut module, "callee");
    let inner = projecting_resume(&mut module, "inner");
    let reader = calling_function(&mut module, "reader", callee, Some(inner));

    // The entry calls `reader`, then tail-calls `callee` from the continuation that resumes it.
    let argument = module.add_value(Some("entry/argument".into()));
    let result = module.add_value(Some("entry/result".into()));
    let entry = module.reserve_function();
    let sentinel = module.reserve_continuation();
    let resume = module.reserve_continuation();

    let tail = module.add_node(Node::ApplyFun {
        callee: Callee::Known(callee),
        args: vec![Atom::Value(argument)],
        return_to: sentinel,
    });
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some("entry/resume".into()),
            params: vec![result],
            body: tail,
            terminates: false,
        },
    );
    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(reader),
        args: vec![Atom::Value(argument)],
        return_to: resume,
    });
    let body = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("entry".into()),
            params: vec![argument],
            return_cont: sentinel,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);

    // `callee`'s own call sites all project, so nothing but the entry's pin keeps it from being split — and splitting it would widen the entry with it, which the host never agreed to.
    let protocols = return_protocols(&module);
    assert_eq!(protocols[&callee], ReturnProtocol::Tuple);
    assert_eq!(protocols[&entry], ReturnProtocol::Tuple);
}

#[test]
fn an_escaping_callee_stays_a_tuple() {
    let mut module = Module::default();
    let callee = returning_callee(&mut module, "callee");
    let resume = projecting_resume(&mut module, "resume");

    // The entry calls `callee` directly, taking the result apart, and also captures it as a value.
    let argument = module.add_value(Some("entry/argument".into()));
    let closure = module.add_value(Some("entry/closure".into()));
    let entry = module.reserve_function();
    let sentinel = module.reserve_continuation();

    let call = module.add_node(Node::ApplyFun {
        callee: Callee::Known(callee),
        args: vec![Atom::Value(argument)],
        return_to: resume,
    });
    let bind = module.add_node(Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let capture = module.add_node(Node::LetValue {
        result: closure,
        value: ValueExpr::Tuple(vec![Atom::Fun(callee)]),
        next: bind,
    });
    module.define_function(
        entry,
        Function {
            lineage: None,
            debug_name: Some("entry".into()),
            params: vec![argument],
            return_cont: sentinel,
            body: capture,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(entry);

    // That one capture is enough: it puts the function behind a closure wrapper reaching it at the shared one-result closure type, whatever the direct call site asks for.
    assert_eq!(return_protocols(&module)[&callee], ReturnProtocol::Tuple);
}

/// A two-slot row — a tag and one payload, the shape of `/std/Option` — minted for the fixtures below.
fn option_row(module: &mut Module) -> RowId {
    module.add_row(Row {
        debug_name: Some("Option".into()),
        slots: vec![Slot::Tag, Slot::Opaque],
    })
}

/// [`returning_callee`] over a row: the construction it returns is `Row(row, [1, field])`.
fn row_returning_callee(module: &mut Module, name: &str, row: RowId) -> FunctionId {
    let field = module.add_value(Some(format!("{name}/field")));
    let built = module.add_value(Some(format!("{name}/built")));
    let function = module.reserve_function();
    let sentinel = module.reserve_continuation();

    let ret = module.add_node(Node::ApplyCont(Edge {
        target: sentinel,
        args: vec![Atom::Value(built)],
    }));
    let body = module.add_node(Node::LetValue {
        result: built,
        value: ValueExpr::Row(
            row,
            vec![
                Atom::Literal(Literal::Nat(Natural::from(1u32))),
                Atom::Value(field),
            ],
        ),
        next: ret,
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![field],
            return_cont: sentinel,
            body,
            droppable: Droppable::Never,
            terminates: false,
        },
    );
    function
}

/// [`projecting_resume`] in the row vocabulary: both reads are `RowGet`.
fn row_projecting_resume(module: &mut Module, name: &str, row: RowId) -> ContinuationId {
    let result = module.add_value(Some(format!("{name}/result")));
    let tag = module.add_value(Some(format!("{name}/tag")));
    let payload = module.add_value(Some(format!("{name}/payload")));
    let resume = module.reserve_continuation();

    let exit = module.add_node(halt(vec![Atom::Value(payload)]));
    let second = module.add_node(Node::LetIntrinsic {
        result: payload,
        op: Intrinsic::RowGet(row, 1),
        args: vec![Atom::Value(result)],
        next: exit,
    });
    let first = module.add_node(Node::LetIntrinsic {
        result: tag,
        op: Intrinsic::RowGet(row, 0),
        args: vec![Atom::Value(result)],
        next: second,
    });
    module.define_continuation(
        resume,
        Continuation {
            lineage: None,
            debug_name: Some(name.into()),
            params: vec![result],
            body: first,
            terminates: false,
        },
    );
    resume
}

/// A field read past the returned row's last is read in a wider row's vocabulary, by an arm that cannot run where the narrow one arrives: the function answers the fields its row has, and none is made up beside them.
#[test]
fn a_read_past_the_returned_row_asks_for_no_field_of_it() {
    let mut module = Module::default();
    let row = option_row(&mut module);
    let wide = module.add_row(Row {
        debug_name: Some("Wide".into()),
        slots: vec![Slot::Opaque; 3],
    });
    let callee = row_returning_callee(&mut module, "callee", row);
    let resume = row_projecting_resume(&mut module, "resume", row);
    let first = module.continuation(resume).unwrap().clone();
    let past = module.add_value(Some("past".into()));
    let body = module.add_node(Node::LetIntrinsic {
        result: past,
        op: Intrinsic::RowGet(wide, 2),
        args: vec![Atom::Value(first.params[0])],
        next: first.body,
    });
    module.continuation_mut(resume).unwrap().body = body;
    calling_function(&mut module, "entry", callee, Some(resume));

    assert_eq!(
        return_protocols(&module)[&callee],
        ReturnProtocol::Fields(2, ReturnShape::Row(row))
    );
    assert!(split_returns(&mut module));
}

/// The shape a resume rebuilds in is the class's, not the callee's own. `forwarder` returns only by tail-calling `callee`, so it has no return edge of its own to read a vocabulary off — and its caller's resume reads the result as the row `callee` builds. Deriving the shape per function would rebuild a structural tuple here, which the `RowGet` below would cast to the row's final type — a trap at run time and nowhere earlier.
#[test]
fn a_forwarder_rebuilds_in_its_class_vocabulary() {
    let mut module = Module::default();
    let row = option_row(&mut module);
    let callee = row_returning_callee(&mut module, "callee", row);
    let forwarder = calling_function(&mut module, "forwarder", callee, None);
    let outer = row_projecting_resume(&mut module, "outer", row);
    let entry = calling_function(&mut module, "entry", forwarder, Some(outer));
    // Bound lexically, unlike the other fixtures here, because this one runs the verifier and the verifier reads scope.
    let inner = module.function(entry).unwrap().body;
    let bound = module.add_node(Node::LetFun {
        functions: vec![callee, forwarder],
        body: inner,
    });
    module.function_mut(entry).unwrap().body = bound;
    module.set_entry(entry);
    module.verify().unwrap();

    let protocols = return_protocols(&module);
    assert_eq!(
        protocols[&forwarder],
        ReturnProtocol::Fields(2, ReturnShape::Row(row)),
        "the forwarder has no return edge of its own and takes the class's shape",
    );
    assert_eq!(protocols[&callee], protocols[&forwarder]);

    assert!(split_returns(&mut module));
    module.verify().unwrap_or_else(|error| {
        panic!("the resume must rebuild in the row vocabulary its reads are in: {error}")
    });
    let rebuilt = module
        .continuation(outer)
        .map(|definition| module.node(definition.body).unwrap().clone())
        .unwrap();
    assert!(
        matches!(
            rebuilt,
            Node::LetValue {
                value: ValueExpr::Row(rebuilt_row, _),
                ..
            } if rebuilt_row == row
        ),
        "{rebuilt:?}"
    );
}
