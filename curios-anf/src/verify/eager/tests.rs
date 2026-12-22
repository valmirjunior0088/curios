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

/// `count` functions of one parameter that each hand it to the one after, the last applying it where `applies` says so, and then handing it to the first where `closes` does.
fn handing(count: usize, applies: bool, closes: bool) -> (Module, Vec<FunctionId>) {
    let mut builder = Builder::new();
    let functions = (0..count)
        .map(|_| builder.reserve_function())
        .collect::<Vec<_>>();
    for (place, &function) in functions.iter().enumerate() {
        let given = builder.value(Some("given".into()));
        let handed = |callee| Rhs::Apply {
            callee: Atom::Function(callee),
            arguments: vec![Atom::Value(given)],
        };
        let evaluated = match functions.get(place + 1) {
            Some(&next) => vec![handed(next)],
            None => applies
                .then_some(Rhs::Apply {
                    callee: Atom::Value(given),
                    arguments: Vec::new(),
                })
                .into_iter()
                .chain(closes.then(|| handed(functions[0])))
                .collect(),
        };
        builder.open_block();
        let results = evaluated
            .into_iter()
            .map(|rhs| builder.let_value(None, rhs))
            .collect::<Vec<_>>();
        let result = results.last().copied().unwrap_or(given);
        let body = builder.seal_block(Terminator::Return(Atom::Value(result)));
        builder.define_function(function, Some(format!("f{place}")), vec![given], body);
    }
    let group = builder.rec_group(functions.clone(), Vec::new());
    builder.item_rec(group);

    (
        builder.into_fragment().expect("the fragment verifies"),
        functions,
    )
}

/// Functions that each hand their parameter to the one after apply it where the last does, in a chain and in a ring, and none does where the last does not. Each is read after the function it applies, or again once that one has grown, so a hundred thousand are asked at once; a round over all of them for each call would not end.
#[test]
fn functions_that_each_hand_on_their_parameter_apply_it_where_the_last_does() {
    for closes in [false, true] {
        for applies in [false, true] {
            let (module, functions) = handing(100_000, applies, closes);
            let applied = if applies { vec![0] } else { Vec::new() };

            let interfaces = module.interfaces(functions.iter().copied());

            assert_eq!(interfaces.len(), functions.len());
            assert!(
                interfaces
                    .values()
                    .all(|interface| interface.applies == applied)
            );
        }
    }
}
