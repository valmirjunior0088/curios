//! An application no run arrives at: its callee is known for a function of another arity, or for no function, whether it is written in the callee's place or bound to it.

use super::test_support::*;

/// A call of `arguments` arguments, returned: its callee a function of two parameters where `known` says, a number otherwise, and named through an alias where `bound` says.
fn applying(known: bool, bound: bool, arguments: u32) -> curios_cps::Module {
    let mut builder = curios_anf::Builder::new();
    let two = builder.reserve_function();
    let params = vec![builder.value(None), builder.value(None)];
    builder.open_block();
    let body = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
        params[0],
    )));
    builder.define_function(two, Some("two".into()), params, body);
    builder.item_functions(vec![two]);

    builder.open_block();
    let callee = match known {
        true => curios_anf::Atom::Function(two),
        false => nat(&mut builder, 5),
    };
    let callee = match bound {
        true => curios_anf::Atom::Value(
            builder.let_value(Some("callee".into()), curios_anf::Rhs::Alias(callee)),
        ),
        false => callee,
    };
    let arguments = (0..arguments)
        .map(|value| nat(&mut builder, value))
        .collect();
    let answer = builder.let_value(None, curios_anf::Rhs::Apply { callee, arguments });
    let entry = builder.seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
        answer,
    )));
    builder.set_entry(entry);

    explicated(&builder.finalize().expect("the fixture verifies"))
}

#[test]
fn a_call_of_another_arity_or_of_a_number_ends_its_block() {
    for bound in [false, true] {
        for (known, arguments, ended) in [
            (true, 2, false),
            (true, 1, true),
            (true, 3, true),
            (false, 1, true),
        ] {
            let module = applying(known, bound, arguments);

            assert_eq!(
                has_node(&module, |node| matches!(
                    node,
                    curios_cps::Node::Unreachable
                )),
                ended,
                "known: {known}, bound: {bound}, arguments: {arguments}\n{module}"
            );
        }
    }
}
