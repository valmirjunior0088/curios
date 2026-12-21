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
