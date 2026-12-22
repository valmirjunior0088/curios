//! What a module's bindings construct, read through the functions they call.

use {super::*, crate::Builder};

/// A module of `count` functions, the one at `place` returning a call of the one at `calls(place)`, or a construction of its family's second constructor where that is none.
fn calling(count: usize, calls: impl Fn(usize) -> Option<usize>) -> Module {
    let mut builder = Builder::new();
    let family = builder.family(Some("Tree".into()));
    builder.constructor(family, Some("leaf".into()), Vec::new());
    let node = builder.constructor(family, Some("node".into()), Vec::new());
    let functions = (0..count)
        .map(|_| builder.reserve_function())
        .collect::<Vec<_>>();
    for (place, &function) in functions.iter().enumerate() {
        builder.open_block();
        let result = builder.let_value(
            None,
            match calls(place) {
                Some(callee) => Rhs::Apply {
                    callee: Atom::Function(functions[callee]),
                    arguments: Vec::new(),
                },
                None => Rhs::Construct {
                    constructor: node,
                    fields: Vec::new(),
                },
            },
        );
        let body = builder.seal_block(Terminator::Return(Atom::Value(result)));
        builder.define_function(function, Some(format!("f{place}")), Vec::new(), body);
    }
    let group = builder.rec_group(functions, Vec::new());
    builder.item_rec(group);

    builder.into_fragment().expect("the fragment verifies")
}

/// Functions that each return a call of the one after answer what the last builds, each followed once and none on the stack of another, so a hundred thousand are read on a test thread's.
#[test]
fn functions_that_each_return_a_call_of_the_one_after_answer_what_the_last_builds() {
    const COUNT: usize = 100_000;
    let module = calling(COUNT, |place| (place + 1 < COUNT).then_some(place + 1));

    let constructed = Constructed::of(&module);

    assert_eq!(constructed.values.len(), COUNT);
    assert!(constructed.values.values().all(|&position| position == 1));
}

/// Functions whose calls come back to one of them answer no constructor, whichever of them is asked first.
#[test]
fn functions_whose_calls_come_back_answer_no_constructor() {
    let module = calling(3, |place| Some([1, 2, 1][place]));

    assert!(Constructed::of(&module).values.is_empty());
}
