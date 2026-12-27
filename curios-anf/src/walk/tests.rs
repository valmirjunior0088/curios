use {super::*, crate::*};

/// A computed member's `init` is inline control and the walk must reach it — [`control_blocks`] states what a deep copy makes of an init block it misses: a block the original and the copy own jointly, which the verifier reports as a block with more than one owner, aborting compilation of any program whose recursive group has a value member.
#[test]
fn a_recursive_value_members_init_block_is_control() {
    let mut builder = Builder::new();
    let member = builder.value(Some("member".into()));

    builder.open_block();
    builder.open_block();
    let constant = builder.constant(Constant::Bool(true));
    let init = builder.seal_block(Terminator::Return(Atom::Constant(constant)));
    let group = builder.rec_group(vec![], vec![(member, init)]);
    builder.let_rec(group);
    let entry = builder.seal_block(Terminator::Return(Atom::Value(member)));
    builder.set_entry(entry);

    let module = builder.finalize().expect("the module verifies");

    assert!(
        control_blocks(&module, entry).contains(&init),
        "the walk must reach a recursive value member's init block",
    );
}

/// A function of two truth values that dispatches on its first, answering `false` where it is `false` and what `if_true` answers of its second where it is `true`.
fn dispatching(
    builder: &mut Builder,
    if_true: impl FnOnce(&mut Builder, Atom) -> Atom,
) -> FunctionId {
    let function = builder.reserve_function();
    let [first, second] = ["a", "b"].map(|name| builder.value(Some(name.into())));
    let decided = builder.constant(Constant::Bool(false));
    builder.open_block();
    builder.open_block();
    let if_false = builder.seal_block(Terminator::Return(Atom::Constant(decided)));
    builder.open_block();
    let answer = if_true(builder, Atom::Value(second));
    let if_true = builder.seal_block(Terminator::Return(answer));
    let answer = builder.let_value(
        None,
        Rhs::SwitchBool {
            scrutinee: Atom::Value(first),
            if_false,
            if_true,
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(answer)));
    builder.define_function(function, None, vec![first, second], body);

    function
}

/// `callee(argument, argument)`.
fn calling(builder: &mut Builder, callee: FunctionId, argument: Atom) -> Atom {
    Atom::Value(builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(callee),
            arguments: vec![argument, argument],
        },
    ))
}

/// A conjunction only chooses, and so does one that hands its second operand to another; one that compares computes, one that calls itself is read no end of, and one that hands on through more functions than are copied everywhere is not small.
#[test]
fn a_function_only_chooses_where_it_computes_nothing_and_is_small() {
    let mut builder = Builder::new();
    let conjunction = dispatching(&mut builder, |_, second| second);
    let handing = dispatching(&mut builder, |builder, second| {
        calling(builder, conjunction, second)
    });
    let deep = dispatching(&mut builder, |builder, second| {
        calling(builder, handing, second)
    });
    let comparing = dispatching(&mut builder, |builder, second| {
        Atom::Value(builder.let_value(
            None,
            Rhs::Operation {
                operation: Operation::NatEql,
                operands: vec![second, second],
            },
        ))
    });
    let recursive = builder.reserve_function();
    let param = builder.value(None);
    builder.open_block();
    let again = calling(&mut builder, recursive, Atom::Value(param));
    let body = builder.seal_block(Terminator::Return(again));
    let ignored = builder.value(None);
    builder.define_function(recursive, None, vec![param, ignored], body);

    builder.open_block();
    builder.let_functions(vec![conjunction, handing, deep, comparing]);
    builder.let_functions(vec![recursive]);
    let entry = builder.seal_block(Terminator::Return(Atom::Function(deep)));
    builder.set_entry(entry);
    let module = builder.finalize().expect("the module verifies");

    assert!(only_chooses(&module, conjunction));
    assert!(only_chooses(&module, handing));
    assert!(!only_chooses(&module, deep));
    assert!(!only_chooses(&module, comparing));
    assert!(!only_chooses(&module, recursive));
}
