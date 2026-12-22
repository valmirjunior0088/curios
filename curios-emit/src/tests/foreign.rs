//! A foreign call's import and the resume its result arity shapes.

use {
    crate::test_support::*,
    curios_abi::{ForeignFunction, WireLeaf, WireResults, WireType},
    curios_num::Rounding,
    std::sync::Arc,
};

/// A row answering a status alone, `/bind: (Handle, Bytes) -> Nat`.
fn bind() -> Arc<ForeignFunction> {
    row(
        "bind",
        vec![WireType::Handle, WireType::Bytes],
        WireResults::single(WireType::Nat),
    )
}

/// A row answering a record with a reference in it, `/read: (Handle, Nat) -> {status: Nat, bytes: Bytes}`.
fn read() -> Arc<ForeignFunction> {
    row(
        "read",
        vec![WireType::Handle, WireType::Nat],
        WireResults::record(
            ("status".to_string(), WireType::Nat),
            ("bytes".to_string(), WireType::Bytes),
            Vec::new(),
        ),
    )
}

#[test]
fn call_imports_and_invokes_the_host() {
    let wat = wat(&foreign_call_to(read()));
    assert_contains(&wat, "(import \"ffi\" \"/read\"");
    assert_contains(&wat, "call $host/ffi//read");
}

#[test]
fn result_arity_shapes_the_resume() {
    // A row answering a status embeds nothing but the lane's token; one answering a record embeds its `Bytes` back into a rope before binding it.
    let one = wat(&foreign_call_to(bind()));
    assert_contains(&one, "call $host/ffi//bind");
    assert_absent(&one, "$bytes/embed");

    let many = wat(&foreign_call_to(read()));
    assert_contains(&many, "call $host/ffi//read");
    assert_contains(&many, "call $bytes/embed");
}

/// A `Byte` crosses as the word it is and is boxed as it stands: whatever answered the row lowered a byte, so the guest checks nothing before it reads one.
#[test]
fn a_byte_result_is_boxed_as_it_crossed() {
    let function = row(
        "flip",
        vec![WireType::Byte],
        WireResults::single(WireType::Byte),
    );

    let wat = wat(&foreign_call_to(function));
    // The byte, then the lane: a pending token and whether it is dropped, and a pending token back.
    assert_contains(&wat, "(param i32 (ref null any) i32)");
    assert_contains(&wat, "(result i32 (ref null any))");
    // Read in the function that calls the row, since the helpers the lane's token reaches compare words of their own.
    let caller = wat
        .split("(func ")
        .find(|function| function.contains("call $host/ffi//flip"))
        .expect("a function calls the row");
    assert_absent(caller, "i32.gt_u");
    assert_contains(caller, "ref.i31");
}

/// A float a row answers stays the `f64` it crossed as where what reads it reads a float: nothing boxes it at the call, and nothing reads a box before the operation.
#[test]
fn a_float_result_read_as_a_float_is_never_boxed() {
    let module = foreign_call_then(
        row(
            "measure",
            vec![WireType::Nat],
            WireResults::single(WireType::Flt),
        ),
        |module, bound| {
            let sum = module.add_value(Some("sum".into()));
            let exit = module.add_node(halt_zero());

            module.add_node(curios_cps::Node::LetIntrinsic {
                result: sum,
                op: curios_cps::Intrinsic::FltAdd(Rounding::TiesToEven),
                args: vec![curios_cps::Atom::Value(bound[0]); 2],
                next: exit,
            })
        },
    );
    let wat = wat(&module);
    // From the call to the addition that reads its answer.
    let between = wat
        .lines()
        .map(str::trim)
        .skip_while(|line| !line.starts_with("call $host/ffi//measure"))
        .take_while(|line| !line.starts_with("f64.add"))
        .collect::<Vec<_>>();

    assert_eq!(between.first(), Some(&"call $host/ffi//measure"), "{wat}");
    assert!(
        !between
            .iter()
            .any(|line| line.starts_with("struct.new $flt") || line.starts_with("struct.get $flt")),
        "{between:#?}"
    );
}

/// A float a row answers is boxed once where what reads it reads a reference, as a tuple's field does.
#[test]
fn a_float_result_read_as_a_reference_is_boxed_once() {
    let module = foreign_call_then(
        row(
            "measure",
            vec![WireType::Nat],
            WireResults::single(WireType::Flt),
        ),
        |module, bound| {
            let held = module.add_value(Some("held".into()));
            let exit = module.add_node(halt_zero());

            module.add_node(curios_cps::Node::LetValue {
                result: held,
                value: curios_cps::ValueExpr::Tuple(vec![curios_cps::Atom::Value(bound[0])]),
                next: exit,
            })
        },
    );
    let wat = wat(&module);

    assert_eq!(count(&wat, "struct.new $flt"), 1, "{wat}");
}

/// A diverging row is imported and called like any other, and nothing resumes after it: the call is followed by the instruction that says no return arrives, never by a continuation.
#[test]
fn a_halt_calls_its_row_and_holds_nothing_for_a_return() {
    let wat = wat(&foreign_call_to(bind()));
    assert_contains(&wat, "(import \"ffi\" \"/exit\"");
    assert_absent(&wat, "(import \"sys\" \"exit\"");
    // What follows the call is the claim: a refusal elsewhere in the module, on a shape no operand can have, is not one.
    let after = wat
        .lines()
        .map(str::trim)
        .skip_while(|line| !line.starts_with("call $host/ffi//exit"))
        .nth(1)
        .map(|line| line.trim_end_matches(')'));
    assert_eq!(after, Some("unreachable"));
}

/// An option of a reference crosses as that reference and one of a scalar as its list, each admitting null, which is how `none` crosses.
#[test]
fn an_option_crosses_as_its_reference_or_as_its_list() {
    for (leaf, crossed) in [
        (WireLeaf::Nat, "(ref null $longs)"),
        (WireLeaf::Bool, "(ref null $words)"),
        (WireLeaf::Bytes, "(ref null $bytes)"),
        (WireLeaf::Handle, "(ref null any)"),
    ] {
        let wat = wat(&foreign_call_to(row(
            "option",
            vec![WireType::Option(leaf)],
            WireResults::single(WireType::Option(leaf)),
        )));

        assert_contains(&wat, &format!("(param {crossed} (ref null any) i32)"));
        assert_contains(&wat, &format!("(result {crossed} (ref null any))"));
    }
}

/// A handle an option holds, the lane's token here, is asserted not to be null as it is read out of its list: a null would cross as `none`.
#[test]
fn a_handle_an_option_holds_is_asserted_not_to_be_null() {
    let wat = wat(&foreign_call_to(bind()));
    let caller = wat
        .split("(func ")
        .find(|function| function.contains("call $host/ffi//bind"))
        .expect("a function calls the row");
    let after = caller
        .lines()
        .map(str::trim)
        .skip_while(|line| !line.starts_with("array.get $elems"))
        .nth(1);

    assert!(
        after.is_some_and(|line| line.starts_with("ref.as_non_null")),
        "{caller}"
    );
}

/// A float a row answers into a continuation something else enters with a tuple is boxed on its way in: the parameter is held as the reference both can be, and only the read takes the float out.
#[test]
fn a_float_result_sharing_its_continuation_with_a_tuple_is_held_as_a_reference() {
    let measure = row(
        "measure",
        vec![WireType::Nat],
        WireResults::single(WireType::Flt),
    );

    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let value = module.add_value(Some("value".into()));
    let lane = module.add_value(Some("lane".into()));
    let sum = module.add_value(Some("sum".into()));
    let none = module.add_value(Some("none".into()));
    let pair = module.add_value(Some("pair".into()));

    let exit = module.add_node(halt_zero());
    let add = module.add_node(curios_cps::Node::LetIntrinsic {
        result: sum,
        op: curios_cps::Intrinsic::FltAdd(Rounding::TiesToEven),
        args: vec![curios_cps::Atom::Value(value); 2],
        next: exit,
    });
    let resume = module.add_continuation(curios_cps::Continuation {
        lineage: None,
        debug_name: Some("resume".into()),
        params: vec![value, lane],
        body: add,
        terminates: false,
    });
    let call = module.add_node(curios_cps::Node::Foreign {
        function: measure,
        args: vec![nat(0), curios_cps::Atom::Value(none), nat(0)],
        return_to: resume,
    });
    let asking = module.add_continuation(curios_cps::Continuation {
        lineage: None,
        debug_name: Some("asking".into()),
        params: vec![],
        body: call,
        terminates: false,
    });

    let choose = module.add_node(curios_cps::Node::Switch {
        scrutinee: nat(0),
        cases: [(
            0,
            curios_cps::Edge {
                target: asking,
                args: vec![],
            },
        )]
        .into(),
        default: Some(curios_cps::Edge {
            target: resume,
            args: vec![curios_cps::Atom::Value(pair), curios_cps::Atom::Value(none)],
        }),
    });
    let scope = module.add_node(curios_cps::Node::LetCont {
        continuations: vec![resume, asking],
        body: choose,
    });
    let build = module.add_node(curios_cps::Node::LetValue {
        result: pair,
        value: curios_cps::ValueExpr::Tuple(vec![nat(1), nat(2)]),
        next: scope,
    });
    let body = module.add_node(curios_cps::Node::LetValue {
        result: none,
        value: curios_cps::ValueExpr::List(Vec::new()),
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

    let wat = wat(&module);
    // The float on its way in, and the sum.
    assert_eq!(count(&wat, "struct.new $flt"), 2, "{wat}");
}
