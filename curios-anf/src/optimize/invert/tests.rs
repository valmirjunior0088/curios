use {
    crate::*,
    curios_abi::{ForeignFunction, WireLeaf, WireResults, WireReturn, WireSignature, WireType},
    curios_num::Natural,
    std::sync::Arc,
};

/// What `f` peels: a `Nat` at `0` and its predecessor, or a list at its head and its rest.
#[derive(Clone, Copy)]
enum Peel {
    Nat,
    List,
}

/// What a step arm is built from: `f`, its peeled parameter `x`, its other parameter `a`, what the peel left — `x - 1` or the list's rest — and a host call to make.
struct Arm {
    f: FunctionId,
    x: ValueId,
    a: ValueId,
    tail: ValueId,
    poll: ForeignId,
}

/// A host row answering what `returns` names, asked with no operand but its lane.
fn row(name: &str, returns: WireType) -> Arc<ForeignFunction> {
    Arc::new(ForeignFunction {
        name: name.into(),
        signature: WireSignature {
            params: vec![],
            returns: WireReturn::Answers(WireResults::single(returns)),
        },
    })
}

/// What a host call through `foreign` answers, asked as a first call: no token, and not dropped (`curios_abi::LANE_IN`).
fn ask(builder: &mut Builder, foreign: ForeignId) -> Atom {
    let none = builder.let_value(
        None,
        Rhs::Sequence {
            operation: SequenceOp::ListBuild,
            operands: vec![],
        },
    );
    let asking = builder.constant(Constant::Bool(false));
    Atom::Value(builder.let_value(
        None,
        Rhs::Foreign {
            foreign,
            operands: vec![Atom::Value(none), Atom::Constant(asking)],
        },
    ))
}

/// A module whose entry calls `f(x, a)` on what host calls answer, so evaluation cannot close it, and whose `f` dispatches on `x` by `peel`: the base answers `a`, and the step arm what `step` builds. The module after optimization, printed.
fn optimized(peel: Peel, step: impl FnOnce(&mut Builder, &Arm) -> Atom) -> String {
    optimized_after(peel, |_, _| {}, step)
}

/// What stands ahead of a dispatch is built from: the peeled parameter `x`, the other parameter `a`, and a host call to make.
struct Ahead {
    x: ValueId,
    a: ValueId,
    poll: ForeignId,
}

/// [`optimized`], `f`'s body running what `ahead` builds before it dispatches.
fn optimized_after(
    peel: Peel,
    ahead: impl FnOnce(&mut Builder, &Ahead),
    step: impl FnOnce(&mut Builder, &Arm) -> Atom,
) -> String {
    let mut builder = Builder::new();
    let poll = builder.foreign(row("/poll", WireType::Nat));
    let f = builder.reserve_function();
    let x = builder.value(Some("x".into()));
    let a = builder.value(Some("a".into()));

    builder.open_block();
    let base = builder.seal_block(Terminator::Return(Atom::Value(a)));
    builder.open_block();
    let (tail, head) = match peel {
        Peel::Nat => {
            let one = builder.constant(Constant::Nat(Natural::one()));
            let pred = builder.let_value(
                None,
                Rhs::Operation {
                    operation: Operation::NatSub,
                    operands: vec![Atom::Value(x), Atom::Constant(one)],
                },
            );
            (pred, None)
        }
        Peel::List => (
            builder.value(Some("t".into())),
            Some(builder.value(Some("h".into()))),
        ),
    };
    let answer = step(
        &mut builder,
        &Arm {
            f,
            x,
            a,
            tail,
            poll,
        },
    );
    let arm = builder.seal_block(Terminator::Return(answer));
    builder.open_block();
    ahead(&mut builder, &Ahead { x, a, poll });
    let rhs = match head {
        None => Rhs::Switch {
            scrutinee: Atom::Value(x),
            keys: Keys::Nat(vec![Case {
                key: Natural::zero(),
                block: base,
            }]),
            default: arm,
        },
        Some(element) => Rhs::UnconsSequence {
            grain: SequenceGrain::List,
            scrutinee: Atom::Value(x),
            empty: base,
            cons: UnconsSequenceStep {
                element,
                suffix: tail,
                block: arm,
            },
        },
    };
    let dispatched = builder.let_value(None, rhs);
    let body = builder.seal_block(Terminator::Return(Atom::Value(dispatched)));
    builder.define_function(f, Some("f".into()), vec![x, a], body);
    builder.item_functions(vec![f]);

    builder.open_block();
    let peeled = match peel {
        Peel::Nat => poll,
        Peel::List => builder.foreign(row("/list", WireType::List(WireLeaf::Nat))),
    };
    let x = ask(&mut builder, peeled);
    let a = ask(&mut builder, poll);
    let result = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(f),
            arguments: vec![x, a],
        },
    );
    let entry = builder.seal_block(Terminator::Return(Atom::Value(result)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("verifies");

    optimize(&mut module);
    module.to_string()
}

/// `f` applied to `arguments`, and its answer.
fn call(builder: &mut Builder, f: FunctionId, arguments: Vec<Atom>) -> Atom {
    Atom::Value(builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(f),
            arguments,
        },
    ))
}

fn operation(builder: &mut Builder, operation: Operation, left: Atom, right: Atom) -> Atom {
    Atom::Value(builder.let_value(
        None,
        Rhs::Operation {
            operation,
            operands: vec![left, right],
        },
    ))
}

fn nat(builder: &mut Builder, value: u32) -> Atom {
    Atom::Constant(builder.constant(Constant::Nat(Natural::from(value))))
}

/// `answer * 3 + plus`: an affine step on the call's answer, two operations of two monoids, so no rebase takes it first.
fn affine(builder: &mut Builder, answer: Atom, plus: Atom) -> Atom {
    let three = nat(builder, 3);
    let tripled = operation(builder, Operation::NatMul, answer, three);
    operation(builder, Operation::NatAdd, tripled, plus)
}

/// Whether the printed module holds the loop an inversion makes: the worker `f@loop` the recursion became, which takes the levels in turn.
fn loops(printed: &str) -> bool {
    printed.contains("$f@loop(")
}

/// `f(x, a) = f(x - 1, a) * 3 + 1`.
#[test]
fn a_nat_recursion_its_call_answers_into_becomes_a_loop() {
    let printed = optimized(Peel::Nat, |builder, arm| {
        let answer = call(
            builder,
            arm.f,
            vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
        );
        let one = nat(builder, 1);
        affine(builder, answer, one)
    });
    assert!(loops(&printed), "{printed}");
}

/// `f(l, a) = f(rest, a) * 3 + 1`, over a list.
#[test]
fn a_list_recursion_its_call_answers_into_becomes_a_loop() {
    let printed = optimized(Peel::List, |builder, arm| {
        let answer = call(
            builder,
            arm.f,
            vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
        );
        let one = nat(builder, 1);
        affine(builder, answer, one)
    });
    assert!(loops(&printed), "{printed}");
}

/// `f(x, a) = …ahead…; match x | 0 => a | _ => f(x - 1, a) * 3 + 1`, what stands ahead built by `ahead`.
fn stepped_after(ahead: impl FnOnce(&mut Builder, &Ahead)) -> String {
    optimized_after(Peel::Nat, ahead, |builder, arm| {
        let answer = call(
            builder,
            arm.f,
            vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
        );
        let one = nat(builder, 1);
        affine(builder, answer, one)
    })
}

/// `[a]`, a list of the one value.
fn single(builder: &mut Builder, value: ValueId) {
    builder.let_value(
        None,
        Rhs::Sequence {
            operation: SequenceOp::ListBuild,
            operands: vec![Atom::Value(value)],
        },
    );
}

/// `[a]` is one value at every level.
#[test]
fn a_recursion_building_ahead_of_its_dispatch_becomes_a_loop() {
    let printed = stepped_after(|builder, ahead| single(builder, ahead.a));
    assert!(loops(&printed), "{printed}");
}

/// `a < 7`, which nothing reads, is one value at every level too, and no level of the recursion pays for it.
#[test]
fn a_recursion_computing_ahead_of_its_dispatch_is_left_as_written() {
    let printed = stepped_after(|builder, ahead| {
        let seven = nat(builder, 7);
        operation(builder, Operation::NatLt, Atom::Value(ahead.a), seven);
    });
    assert!(!loops(&printed), "{printed}");
}

/// The recursion asks the host at every level, and the loop would ask once.
#[test]
fn a_recursion_asking_the_host_ahead_of_its_dispatch_is_left_as_written() {
    let printed = stepped_after(|builder, ahead| {
        ask(builder, ahead.poll);
    });
    assert!(!loops(&printed), "{printed}");
}

/// `[x]` is another value at each level, and the loop would build it at the outermost alone.
#[test]
fn a_recursion_reading_its_peeled_parameter_ahead_of_its_dispatch_is_left_as_written() {
    let printed = stepped_after(|builder, ahead| single(builder, ahead.x));
    assert!(!loops(&printed), "{printed}");
}

/// `f(x, a) = f(x - 1, a) * 3 + x`: each level reads its own `x`, which the loop's turn would read at its outermost.
#[test]
fn a_recursion_reading_its_peeled_parameter_past_the_peel_is_left_as_written() {
    let printed = optimized(Peel::Nat, |builder, arm| {
        let answer = call(
            builder,
            arm.f,
            vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
        );
        affine(builder, answer, Atom::Value(arm.x))
    });
    assert!(!loops(&printed), "{printed}");
}

/// `f(x, a) = f(x - 1, a + 1) * 3 + 1`: the call hands another parameter on changed.
#[test]
fn a_recursion_handing_another_parameter_on_changed_is_left_as_written() {
    let printed = optimized(Peel::Nat, |builder, arm| {
        let one = nat(builder, 1);
        let next = operation(builder, Operation::NatAdd, Atom::Value(arm.a), one);
        let answer = call(builder, arm.f, vec![Atom::Value(arm.tail), next]);
        affine(builder, answer, one)
    });
    assert!(!loops(&printed), "{printed}");
}

/// `f(x, a) = f(x - 1, a) * 3 + f(x - 1, a)`: a second call would stay a recursion inside the loop.
#[test]
fn a_recursion_of_two_calls_is_left_as_written() {
    let printed = optimized(Peel::Nat, |builder, arm| {
        let arguments = vec![Atom::Value(arm.tail), Atom::Value(arm.a)];
        let first = call(builder, arm.f, arguments.clone());
        let second = call(builder, arm.f, arguments);
        affine(builder, first, second)
    });
    assert!(!loops(&printed), "{printed}");
}

/// `f(x, a) = let p = poll(); f(x - 1, a) * 3 + p`: the recursion asks the host from the outermost level in, and the loop would ask from the innermost out.
#[test]
fn a_host_call_ahead_of_the_call_keeps_the_recursion() {
    let printed = optimized(Peel::Nat, |builder, arm| {
        let asked = ask(builder, arm.poll);
        let answer = call(
            builder,
            arm.f,
            vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
        );
        affine(builder, answer, asked)
    });
    assert!(!loops(&printed), "{printed}");
}

/// `f(x, a) = let r = f(x - 1, a); r * 3 + poll()`: the recursion asks the host from the innermost level out, as the loop does.
#[test]
fn a_host_call_after_the_call_keeps_its_order_in_the_loop() {
    let printed = optimized(Peel::Nat, |builder, arm| {
        let answer = call(
            builder,
            arm.f,
            vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
        );
        let asked = ask(builder, arm.poll);
        affine(builder, answer, asked)
    });
    assert!(loops(&printed), "{printed}");
}

/// A function of two truth values defined beside `f`, or bound in its step arm where `bound` says so, that dispatches on its first and answers `if_false` or its second.
fn chosen(
    builder: &mut Builder,
    bound: bool,
    if_false: impl FnOnce(&mut Builder, ValueId) -> Atom,
) -> FunctionId {
    let by = builder.reserve_function();
    let [first, second] = ["p", "q"].map(|name| builder.value(Some(name.into())));
    builder.open_block();
    builder.open_block();
    let answer = if_false(builder, second);
    let if_false = builder.seal_block(Terminator::Return(answer));
    builder.open_block();
    let if_true = builder.seal_block(Terminator::Return(Atom::Value(second)));
    let answer = builder.let_value(
        None,
        Rhs::SwitchBool {
            scrutinee: Atom::Value(first),
            if_false,
            if_true,
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(answer)));
    builder.define_function(by, Some("by".into()), vec![first, second], body);
    match bound {
        true => builder.let_functions(vec![by]),
        false => builder.hoist_functions(vec![by]),
    }

    by
}

/// `f(x, a) = by(a < 7, f(x - 1, a))`: where `by` is a conjunction, the recursion stops at the first level whose `a < 7` decides, where its loop would run every level; where `by` reads its second on both arms, every level runs.
#[test]
fn a_recursion_closed_by_a_function_that_may_not_read_it_is_left_as_written() {
    for bound in [false, true] {
        for both in [false, true] {
            let printed = optimized(Peel::Nat, |builder, arm| {
                let by = chosen(builder, bound, |builder, second| match both {
                    true => {
                        let one = nat(builder, 1);
                        affine(builder, Atom::Value(second), one)
                    }
                    false => nat(builder, 0),
                });
                let answer = call(
                    builder,
                    arm.f,
                    vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
                );
                let seven = nat(builder, 7);
                let below = operation(builder, Operation::NatLt, Atom::Value(arm.a), seven);
                call(builder, by, vec![below, answer])
            });
            assert_eq!(loops(&printed), both, "bound: {bound}\n{printed}");
        }
    }
}

/// A function that computes may be called and not copied, and its argument is then run ahead of the call whatever its arms read, so the recursion it closes loses nothing to a loop; bound in the arm that calls it, it is read as the arm's own.
#[test]
fn a_recursion_closed_by_a_function_that_computes_is_a_loop_whatever_its_arms_read() {
    for bound in [false, true] {
        let printed = optimized(Peel::Nat, |builder, arm| {
            let by = chosen(builder, bound, |builder, _| {
                let asked = ask(builder, arm.poll);
                let one = nat(builder, 1);
                affine(builder, asked, one)
            });
            let answer = call(
                builder,
                arm.f,
                vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
            );
            let seven = nat(builder, 7);
            let below = operation(builder, Operation::NatLt, Atom::Value(arm.a), seven);
            call(builder, by, vec![below, answer])
        });
        assert_eq!(loops(&printed), !bound, "bound: {bound}\n{printed}");
    }
}

/// `f(x, a) = let r = f(x - 1, a); match a < 7 | true => r * 3 + 1 | false => …`, its other arm `r * 5 + 2` where `both`, and `a` where not.
fn dispatched(builder: &mut Builder, arm: &Arm, both: bool) -> Atom {
    let answer = call(
        builder,
        arm.f,
        vec![Atom::Value(arm.tail), Atom::Value(arm.a)],
    );
    let seven = nat(builder, 7);
    let below = operation(builder, Operation::NatLt, Atom::Value(arm.a), seven);
    builder.open_block();
    let one = nat(builder, 1);
    let tripled = affine(builder, answer, one);
    let if_true = builder.seal_block(Terminator::Return(tripled));
    builder.open_block();
    let otherwise = match both {
        true => {
            let five = nat(builder, 5);
            let two = nat(builder, 2);
            let scaled = operation(builder, Operation::NatMul, answer, five);
            operation(builder, Operation::NatAdd, scaled, two)
        }
        false => Atom::Value(arm.a),
    };
    let if_false = builder.seal_block(Terminator::Return(otherwise));
    Atom::Value(builder.let_value(
        None,
        Rhs::SwitchBool {
            scrutinee: below,
            if_false,
            if_true,
        },
    ))
}

/// An answer every arm of a dispatch reads is read on every run.
#[test]
fn an_answer_every_arm_of_a_dispatch_reads_becomes_a_loop() {
    let printed = optimized(Peel::Nat, |builder, arm| dispatched(builder, arm, true));
    assert!(loops(&printed), "{printed}");
}

/// An answer one arm of a dispatch reads is placed in that arm, and the recursion stops at the first level that takes the other.
#[test]
fn an_answer_one_arm_of_a_dispatch_reads_is_left_as_written() {
    let printed = optimized(Peel::Nat, |builder, arm| dispatched(builder, arm, false));
    assert!(!loops(&printed), "{printed}");
}
