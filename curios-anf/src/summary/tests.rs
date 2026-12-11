//! What a recursive function's summary says about divergence, and what decides it.

use {
    crate::{test_support::*, *},
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    std::sync::Arc,
};

/// `fn loop(n) = loop(n)` — a self-call, so its component is recursive whatever it does. With `effectful`, a host call sits in the body beside it.
fn a_self_recursive_function(total: bool) -> Module {
    a_self_recursive_function_that(total, false)
}

fn a_self_recursive_function_that(total: bool, effectful: bool) -> Module {
    let mut builder = Builder::new();
    let id = builder.reserve_function();
    let param = builder.value(Some("n".into()));
    builder.open_block();
    if effectful {
        let row = Arc::new(ForeignFunction {
            name: "/beep".into(),
            signature: WireSignature {
                params: vec![],
                returns: WireReturn::Answers(WireResults::single(WireType::Nat)),
            },
        });
        let foreign = builder.foreign(row);
        // A first call's lane: no token, and not dropped (`curios_abi::LANE_IN`).
        let none = builder.let_value(
            None,
            Rhs::Sequence {
                operation: SequenceOp::ListBuild,
                operands: vec![],
            },
        );
        let asking = builder.constant(Constant::Bool(false));
        builder.let_value(
            None,
            Rhs::Foreign {
                foreign,
                operands: vec![Atom::Value(none), Atom::Constant(asking)],
            },
        );
    }
    let call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(id),
            arguments: vec![Atom::Value(param)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(call)));
    builder.define_function(id, Some("loop".into()), vec![param], body);

    builder.open_block();
    builder.let_functions(vec![id]);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(id)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    if total {
        module.mark_total(id);
    }

    module
}

fn may_diverge(module: &Module) -> bool {
    let summary = Summary::analyze(module, &Analysis::analyze(module));
    let id = module
        .function_ids()
        .next()
        .expect("the fixture defines one function");
    summary
        .rhs_behavior(
            module,
            &Rhs::Apply {
                callee: Atom::Function(id),
                arguments: vec![],
            },
        )
        .observable
        .may_diverge
}

/// Recursion is what makes this stage unable to tell termination, and the carried verdict is what spares it from having to: the same function, seeded divergent without the verdict and pure with it.
///
/// The pair is the point. Reading the verdict is only sound because nothing here derives it — it is the size-change engine's, decided above Core, and already load-bearing for what erasure may delete.
#[test]
fn a_recursive_function_diverges_unless_its_definition_was_proved_total() {
    assert!(
        may_diverge(&a_self_recursive_function(false)),
        "a recursive function with no verdict must be assumed divergent",
    );
    assert!(
        !may_diverge(&a_self_recursive_function(true)),
        "a recursive function whose definition was proved total is not divergent",
    );
}

/// The conclusion the erased stage hands CPS is the *conjunction*, and it is the only form of either fact that crosses.
///
/// CPS has no lattice and no notion of purity: termination arrived from above Core, effects are this stage's summary, and both are in hand exactly once — at the lowering. A function proved total but performing an effect must not cross as droppable, which is the half a test of the verdict alone would miss.
#[test]
fn only_a_total_and_effect_free_function_crosses_as_droppable() {
    for (label, total, effectful, expected) in [
        ("total and pure", true, false, true),
        ("pure but unproved", false, false, false),
        ("total but performing", true, true, false),
    ] {
        let source = a_self_recursive_function_that(total, effectful);
        let lowered = crate::lower_to_cps(&source);
        let droppable = lowered
            .functions()
            .iter()
            .flatten()
            .any(|function| function.droppable.always());
        assert_eq!(droppable, expected, "{label}");
    }
}

/// A call through a field of a product the module constructs is a call to what the construction holds — the shape a concept method's call erases to, the method projected off its witness and applied, which pruning would otherwise judge an unknown callee and keep for effect. A projection off a product the walk cannot see constructed stays unknown.
#[test]
fn a_call_through_a_constructed_products_field_is_judged_as_that_field() {
    let mut builder = Builder::new();
    let schema = builder.product(ProductSchema {
        debug_name: Some("Dict".into()),
        fields: ProductFields::Declared(vec![named_opaque("method")]),
    });

    // fn method() = method
    let method = builder.reserve_function();
    builder.open_block();
    let method_body = builder.seal_block(Terminator::Return(Atom::Function(method)));
    builder.define_function(method, Some("method".into()), vec![], method_body);

    // fn through(dict) = dict.method()
    let through = builder.reserve_function();
    let parameter = builder.value(Some("dict".into()));
    builder.open_block();
    let opaque = builder.let_value(
        None,
        Rhs::Project {
            schema,
            product: Atom::Value(parameter),
            field: 0,
        },
    );
    let opaque_call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(opaque),
            arguments: vec![],
        },
    );
    let through_body = builder.seal_block(Terminator::Return(Atom::Value(opaque_call)));
    builder.define_function(
        through,
        Some("through".into()),
        vec![parameter],
        through_body,
    );

    // let dict = Dict { method }; let alias = dict; let known = alias.method; known()
    builder.open_block();
    builder.let_functions(vec![method, through]);
    let dict = builder.let_value(
        None,
        Rhs::Product {
            schema,
            fields: vec![Atom::Function(method)],
        },
    );
    let alias = builder.let_value(None, Rhs::Alias(Atom::Value(dict)));
    let known = builder.let_value(
        None,
        Rhs::Project {
            schema,
            product: Atom::Value(alias),
            field: 0,
        },
    );
    let known_call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(known),
            arguments: vec![],
        },
    );
    let entry = builder.seal_block(Terminator::Return(Atom::Value(known_call)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    // It returns itself, which makes its component recursive; the verdict is what says it returns.
    module.mark_total(method);

    let summary = Summary::analyze(&module, &Analysis::analyze(&module));
    let call = |callee| Rhs::Apply {
        callee: Atom::Value(callee),
        arguments: vec![],
    };
    assert_eq!(
        summary.rhs_behavior(&module, &call(known)),
        LocalBehavior::pure(),
        "a field of a constructed product is the function it holds",
    );
    assert_eq!(
        summary.rhs_behavior(&module, &call(opaque)),
        LocalBehavior::unknown(),
        "a field of a parameter is whatever the caller passes",
    );
}

/// `apply(f, x) = f(x)`, proved total, and `pick(g, x) = let h = g(x); h(x)`, applying a value it computed.
fn applying() -> (Module, FunctionId, ValueId, FunctionId) {
    let mut builder = Builder::new();
    let apply = builder.reserve_function();
    let f = builder.value(Some("f".into()));
    let x = builder.value(Some("x".into()));
    builder.open_block();
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(f),
            arguments: vec![Atom::Value(x)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.define_function(apply, Some("apply".into()), vec![f, x], body);

    let pick = builder.reserve_function();
    let g = builder.value(Some("g".into()));
    let y = builder.value(Some("y".into()));
    builder.open_block();
    let computed = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(g),
            arguments: vec![Atom::Value(y)],
        },
    );
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(computed),
            arguments: vec![Atom::Value(y)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.define_function(pick, Some("pick".into()), vec![g, y], body);

    builder.open_block();
    builder.let_functions(vec![apply, pick]);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(apply)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    module.mark_total(apply);
    module.mark_total(pick);
    (module, apply, f, pick)
}

/// A function applying a parameter does what the call hands it, so it crosses as droppable given that parameter rather than as an unknown; one applying a value it computed applies what nothing here can name, and crosses as never droppable. Mutation-checked: judging every applied value an unknown leaves `apply` never droppable.
#[test]
fn a_function_applying_its_parameter_is_droppable_given_it() {
    let (module, apply, f, pick) = applying();
    let droppable = droppable_functions(&module);
    assert_eq!(
        droppable[&apply],
        Some(std::collections::BTreeSet::from([f])),
        "droppable given the function it applies"
    );
    assert_eq!(droppable[&pick], None, "a computed callee is an unknown");
}
