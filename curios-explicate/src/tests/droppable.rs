//! What a function claims of a call nothing reads, as explication carries it across: droppable whatever it is handed, or never.

use super::test_support::*;

/// `fn loop(n) = loop(n)`, read by the entry, proved total where `total` says.
fn a_self_recursion(total: bool) -> curios_anf::Module {
    let mut builder = curios_anf::Builder::new();
    let id = builder.reserve_function();
    let param = builder.value(Some("n".into()));
    builder.open_block();
    let call = builder.let_value(
        None,
        curios_anf::Rhs::Apply {
            callee: curios_anf::Atom::Function(id),
            arguments: vec![curios_anf::Atom::Value(param)],
        },
    );
    let body = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
        call,
    )));
    builder.define_function(id, Some("loop".into()), vec![param], body);

    builder.open_block();
    builder.let_functions(vec![id]);
    let entry = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Function(
        id,
    )));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    if total {
        module.mark_total(id);
    }

    module
}

/// A function ANF finds droppable whatever it is handed crosses as droppable always, and one it does not as never: the claim is carried, never decided here.
#[test]
fn a_function_droppable_whatever_it_is_handed_crosses_as_droppable_always() {
    for (total, claim) in [
        (true, curios_cps::Droppable::ALWAYS),
        (false, curios_cps::Droppable::Never),
    ] {
        let cps = explicated(&a_self_recursion(total));
        let claims = cps
            .functions()
            .iter()
            .flatten()
            .filter(|function| function.debug_name.as_deref() == Some("loop"))
            .map(|function| function.droppable.clone())
            .collect::<Vec<_>>();

        assert_eq!(claims, [claim], "total: {total}");
    }
}

/// `id(x) = x`, proved total where `total` says, `w = wrap(id)`, and an entry answering `match w | wrap(g) => h` where `h(y) = g(y)` is proved total.
fn an_application_of_a_payload(total: bool) -> curios_anf::Module {
    let mut builder = curios_anf::Builder::new();
    let family = builder.family(Some("Wrap".into()));
    let wrap = builder.constructor(
        family,
        Some("wrap".into()),
        vec![curios_anf::Field {
            debug_name: Some("g".into()),
            shape: curios_anf::FieldShape::Closure(1),
        }],
    );

    let id = builder.reserve_function();
    let x = builder.value(Some("x".into()));
    builder.open_block();
    let body = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(x)));
    builder.define_function(id, Some("id".into()), vec![x], body);

    builder.open_block();
    builder.let_functions(vec![id]);
    let wrapped = builder.let_value(
        Some("w".into()),
        curios_anf::Rhs::Construct {
            constructor: wrap,
            fields: vec![curios_anf::Atom::Function(id)],
        },
    );

    builder.open_block();
    let g = builder.value(Some("g".into()));
    let h = builder.reserve_function();
    let y = builder.value(Some("y".into()));
    builder.open_block();
    let applied = builder.let_value(
        None,
        curios_anf::Rhs::Apply {
            callee: curios_anf::Atom::Value(g),
            arguments: vec![curios_anf::Atom::Value(y)],
        },
    );
    let body = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
        applied,
    )));
    builder.define_function(h, Some("h".into()), vec![y], body);
    builder.let_functions(vec![h]);
    let arm = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Function(
        h,
    )));

    let matched = builder.let_value(
        None,
        curios_anf::Rhs::MatchVariant {
            family,
            scrutinee: curios_anf::Atom::Value(wrapped),
            arms: vec![curios_anf::VariantArm {
                constructor: wrap,
                bindings: vec![g],
                block: arm,
            }],
            default: None,
        },
    );
    let entry = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
        matched,
    )));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    module.mark_total(h);
    if total {
        module.mark_total(id);
    }

    module
}

/// A value a match made stand for a known function is discharged where that function is droppable at every call, by the rule the optimizer discharges one by, and keeps the function applying it where it is not.
#[test]
fn an_applied_payload_that_is_a_known_function_is_discharged_by_that_functions_claim() {
    for (total, claim) in [
        (true, curios_cps::Droppable::ALWAYS),
        (false, curios_cps::Droppable::Never),
    ] {
        let cps = explicated(&an_application_of_a_payload(total));
        let claims = cps
            .functions()
            .iter()
            .flatten()
            .filter(|function| function.debug_name.as_deref() == Some("h"))
            .map(|function| function.droppable.clone())
            .collect::<Vec<_>>();

        assert_eq!(claims, [claim], "total: {total}");
    }
}
