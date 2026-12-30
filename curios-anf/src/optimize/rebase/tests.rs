use {
    crate::*,
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    curios_num::{Binary, Natural},
    std::sync::Arc,
};

/// A module whose entry calls `f` on a `Nat` a host call answers, so evaluation cannot close it, and whose `f(n)` dispatches on `n`: `0` answers what `base` builds, and any other `n` answers what `leaf` builds, handed the builder, `f`, `n` and `n - 1`. The dispatch states what `base` says beside its answer, as erasure states what the answer's type says. The module after optimization, printed.
fn optimized(
    base: impl FnOnce(&mut Builder) -> (Atom, Option<BinderShape>),
    leaf: impl FnOnce(&mut Builder, FunctionId, ValueId, ValueId) -> Atom,
) -> String {
    optimized_where(false, base, leaf)
}

/// [`optimized`], with `f` marked as a definition the certifier found total where `total` says so.
fn optimized_where(
    total: bool,
    base: impl FnOnce(&mut Builder) -> (Atom, Option<BinderShape>),
    leaf: impl FnOnce(&mut Builder, FunctionId, ValueId, ValueId) -> Atom,
) -> String {
    let mut builder = Builder::new();
    let f = builder.reserve_function();
    define(&mut builder, f, "f", base, |builder, n, pred| {
        leaf(builder, f, n, pred)
    });
    builder.item_functions(vec![f]);

    entered(builder, f, total)
}

/// Defines `function`, named `name`, as a dispatch on its `n`: `0` answers what `base` builds, and any other `n` what `leaf` builds, handed the builder, `n` and `n - 1`. The dispatch is stated at the shape `base` gives.
fn define(
    builder: &mut Builder,
    function: FunctionId,
    name: &str,
    base: impl FnOnce(&mut Builder) -> (Atom, Option<BinderShape>),
    leaf: impl FnOnce(&mut Builder, ValueId, ValueId) -> Atom,
) {
    let n = builder.value(Some("n".into()));
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));

    builder.open_block();
    let (base, stated) = base(builder);
    let zero_arm = builder.seal_block(Terminator::Return(base));
    builder.open_block();
    let pred = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatSub,
            operands: vec![Atom::Value(n), Atom::Constant(one)],
        },
    );
    let answer = leaf(builder, n, pred);
    let default = builder.seal_block(Terminator::Return(answer));
    builder.open_block();
    let switched = builder.let_value(
        None,
        Rhs::Switch {
            scrutinee: Atom::Value(n),
            keys: Keys::Nat(vec![Case {
                key: Natural::zero(),
                block: zero_arm,
            }]),
            default,
        },
    );
    if let Some(shape) = stated {
        builder.state(switched, shape);
    }
    let body = builder.seal_block(Terminator::Return(Atom::Value(switched)));
    builder.define_function(function, Some(name.into()), vec![n], body);
}

/// The module `builder` holds, optimized and printed, where its entry calls `f` on a `Nat` a host call answers, and `f` is marked as a definition the certifier found total where `total` says so.
fn entered(mut builder: Builder, f: FunctionId, total: bool) -> String {
    builder.open_block();
    let row = Arc::new(ForeignFunction {
        name: "/poll".into(),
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
    let opaque = builder.let_value(
        Some("opaque".into()),
        Rhs::Foreign {
            foreign,
            operands: vec![Atom::Value(none), Atom::Constant(asking)],
        },
    );
    let result = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(f),
            arguments: vec![Atom::Value(opaque)],
        },
    );
    let entry = builder.seal_block(Terminator::Return(Atom::Value(result)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("verifies");
    if total {
        module.mark_total(f);
    }

    optimize(&mut module);
    module.to_string()
}

/// `n - 1` handed to `f`, and its answer.
fn recur(builder: &mut Builder, f: FunctionId, pred: ValueId) -> Atom {
    Atom::Value(builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(f),
            arguments: vec![Atom::Value(pred)],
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

fn sequence(builder: &mut Builder, operation: SequenceOp, operands: Vec<Atom>) -> Atom {
    Atom::Value(builder.let_value(
        None,
        Rhs::Sequence {
            operation,
            operands,
        },
    ))
}

/// A base answering `value`, in a recursion whose answer is of its carrier.
fn constant(value: Constant) -> impl FnOnce(&mut Builder) -> (Atom, Option<BinderShape>) {
    let carrier = match &value {
        Constant::Bool(_) => BinderShape::Immediate,
        Constant::Nat(_) => BinderShape::Number,
        Constant::Bytes(_) => BinderShape::Bytes,
        other => panic!("no recursion here answers {other:?}"),
    };
    move |builder| (Atom::Constant(builder.constant(value)), Some(carrier))
}

/// A base answering the empty list, in a recursion whose answer is a list.
fn no_elements(builder: &mut Builder) -> (Atom, Option<BinderShape>) {
    (empty_list(builder), Some(BinderShape::List))
}

/// The empty list.
fn empty_list(builder: &mut Builder) -> Atom {
    sequence(builder, SequenceOp::ListBuild, vec![])
}

/// The parameter list of `name`'s worker, as its definition prints it, bound beside its wrapper.
fn worker_params<'a>(printed: &'a str, name: &str) -> &'a str {
    let worker = format!("${name}@w(");
    let line = printed
        .lines()
        .find(|line| line.trim_start().starts_with("and ") && line.contains(&worker))
        .unwrap_or_else(|| panic!("a worker:\n{printed}"));
    let start = line.find(&worker).expect("the worker's name") + worker.len();
    let end = start + line[start..].find(')').expect("its parameters close");
    &line[start..end]
}

/// What the arm for `0` answers: the last line of the arm.
fn zero_arm_answer(printed: &str) -> &str {
    let mut lines = printed
        .lines()
        .map(str::trim)
        .skip_while(|line| !line.starts_with("| 0 =>"));
    let arm = lines
        .next()
        .unwrap_or_else(|| panic!("an arm for 0:\n{printed}"));
    match arm.strip_prefix("| 0 =>").map(str::trim) {
        Some(inline) if !inline.is_empty() => inline,
        _ => lines
            .take_while(|line| !line.starts_with('|') && *line != "end;")
            .last()
            .unwrap_or_else(|| panic!("the arm for 0 answers:\n{printed}")),
    }
}

/// `f(n) = f(n - 1) + 1`.
#[test]
fn a_monoid_deferred_recursion_gains_a_worker() {
    let printed = optimized(
        constant(Constant::Nat(Natural::zero())),
        |builder, f, _, pred| {
            let one = Atom::Constant(builder.constant(Constant::Nat(Natural::from(1u32))));
            let recursion = recur(builder, f, pred);
            operation(builder, Operation::NatAdd, recursion, one)
        },
    );
    assert!(printed.contains("f@w"), "{printed}");
}

/// `f(n) = f(n - 1) + 1` beside a base that answers a text, as a recursion whose answer's type its parameter decides erases: the dispatch states no carrier, or another than the sum's, and a worker would add the text to its sum, so the recursion is left as written.
#[test]
fn a_recursion_whose_answer_is_of_no_one_carrier_is_left_as_written() {
    for stated in [None, Some(BinderShape::Bytes)] {
        let printed = optimized(
            |builder| {
                let text = builder.constant(Constant::Bytes(Binary::from_bytes(vec![0x61])));
                (Atom::Constant(text), stated)
            },
            |builder, f, _, pred| {
                let one = Atom::Constant(builder.constant(Constant::Nat(Natural::from(1u32))));
                let recursion = recur(builder, f, pred);
                operation(builder, Operation::NatAdd, recursion, one)
            },
        );
        assert!(!printed.contains("f@w"), "stated: {stated:?}\n{printed}");
    }
}

/// `f(n) = (f(n - 1) + n) + 1`: the chain's two addends fold into the one accumulator.
#[test]
fn a_chain_of_combines_folds_into_one_accumulator() {
    let printed = optimized(
        constant(Constant::Nat(Natural::zero())),
        |builder, f, n, pred| {
            let one = Atom::Constant(builder.constant(Constant::Nat(Natural::from(1u32))));
            let recursion = recur(builder, f, pred);
            let first = operation(builder, Operation::NatAdd, recursion, Atom::Value(n));
            operation(builder, Operation::NatAdd, first, one)
        },
    );
    assert!(printed.contains("f@w"), "{printed}");
}

/// `f(n) = f(n - 1) + n * n`, the product computed after the call: only the combines may move across it, so the recursion is left as written.
#[test]
fn an_addend_computed_after_the_call_is_declined() {
    let printed = optimized(
        constant(Constant::Nat(Natural::zero())),
        |builder, f, n, pred| {
            let recursion = recur(builder, f, pred);
            let square = operation(builder, Operation::NatMul, Atom::Value(n), Atom::Value(n));
            operation(builder, Operation::NatAdd, recursion, square)
        },
    );
    assert!(!printed.contains("f@w"), "{printed}");
}

/// `f(n) = r + r` for `r = f(n - 1)`: a context reading the call's answer twice is no word with one hole, so the recursion is left as written.
#[test]
fn a_hole_read_twice_is_declined() {
    let printed = optimized(
        constant(Constant::Nat(Natural::zero())),
        |builder, f, _, pred| {
            let recursion = recur(builder, f, pred);
            operation(builder, Operation::NatAdd, recursion, recursion)
        },
    );
    assert!(!printed.contains("f@w"), "{printed}");
}

/// `f(n) = [n, ..f(n - 1)]`: what a cons puts before the recursion's answer is threaded on the left, `acc ++ [n]`, and the empty list a base arm answers drops out of it.
#[test]
fn a_list_built_under_a_cons_threads_its_left_side() {
    let printed = optimized(no_elements, |builder, f, n, pred| {
        let head = sequence(builder, SequenceOp::ListBuild, vec![Atom::Value(n)]);
        let recursion = recur(builder, f, pred);
        sequence(builder, SequenceOp::ListConcat, vec![head, recursion])
    });
    let params = worker_params(&printed, "f");
    assert!(
        params.ends_with("$acc") && !params.contains("acc_after"),
        "{printed}"
    );
    assert!(
        zero_arm_answer(&printed).ends_with("$acc"),
        "the base arm answers the accumulator alone:\n{printed}"
    );
}

/// `f(n) = [..f(n - 1), n]`: what an append puts after the recursion's answer is threaded on the right, `[n] ++ acc_after`.
#[test]
fn a_list_appended_to_its_recursion_threads_its_right_side() {
    let printed = optimized(no_elements, |builder, f, n, pred| {
        let recursion = recur(builder, f, pred);
        sequence(
            builder,
            SequenceOp::ListAppend,
            vec![recursion, Atom::Value(n)],
        )
    });
    let params = worker_params(&printed, "f");
    assert!(
        params.ends_with("$acc_after") && !params.contains("$acc,"),
        "{printed}"
    );
}

/// `f(n) = [n, ..f(n - 1), n]`, erased as an append and then a concatenation: the two links are one word around the recursion, threaded on both sides.
#[test]
fn a_word_around_the_recursion_threads_both_sides() {
    let printed = optimized(no_elements, |builder, f, n, pred| {
        let head = sequence(builder, SequenceOp::ListBuild, vec![Atom::Value(n)]);
        let recursion = recur(builder, f, pred);
        let appended = sequence(
            builder,
            SequenceOp::ListAppend,
            vec![recursion, Atom::Value(n)],
        );
        sequence(builder, SequenceOp::ListConcat, vec![head, appended])
    });
    let params = worker_params(&printed, "f");
    assert!(
        params.contains("$acc, ") && params.ends_with("$acc_after"),
        "{printed}"
    );
}

/// `f(n) = 0x[0x61, ..f(n - 1)]`: a run of bytes built under its recursion is a loop too.
#[test]
fn a_run_of_bytes_built_under_its_recursion_gains_a_worker() {
    let printed = optimized(
        constant(Constant::Bytes(Binary::empty())),
        |builder, f, _, pred| {
            let byte =
                Atom::Constant(builder.constant(Constant::Bytes(Binary::from_bytes(vec![0x61]))));
            let recursion = recur(builder, f, pred);
            sequence(builder, SequenceOp::BytesConcat, vec![byte, recursion])
        },
    );
    assert!(printed.contains("f@w"), "{printed}");
}

/// `f(n) = append([], f(n - 1))`: the recursion's answer kept as an element is a constructor's context, no word of the monoid, so the recursion is left as written.
#[test]
fn a_recursion_kept_as_an_element_is_declined() {
    let printed = optimized(no_elements, |builder, f, _, pred| {
        let empty = empty_list(builder);
        let recursion = recur(builder, f, pred);
        sequence(builder, SequenceOp::ListAppend, vec![empty, recursion])
    });
    assert!(!printed.contains("f@w"), "{printed}");
}

/// A function of two truth values that dispatches on its first and then on its second, answering `answers` at `false` and `true` of each.
fn answering(builder: &mut Builder, answers: [[bool; 2]; 2]) -> FunctionId {
    let by = builder.reserve_function();
    let [first, second] = ["a", "b"].map(|name| builder.value(Some(name.into())));
    builder.open_block();
    let [if_false, if_true] = answers.map(|answers| {
        builder.open_block();
        let [if_false, if_true] = answers.map(|answer| {
            let answer = builder.constant(Constant::Bool(answer));
            builder.open_block();
            builder.seal_block(Terminator::Return(Atom::Constant(answer)))
        });
        let answer = builder.let_value(
            None,
            Rhs::SwitchBool {
                scrutinee: Atom::Value(second),
                if_false,
                if_true,
            },
        );
        builder.seal_block(Terminator::Return(Atom::Value(answer)))
    });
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

    by
}

/// `f(n) = by(n - 1 < n, f(n - 1))`, `by` answering `answers`, an item where `item` says so and bound in the leaf where it does not, and `f` shown to end where `total` says so.
fn closed_by(answers: [[bool; 2]; 2], item: bool, total: bool) -> String {
    optimized_where(
        total,
        constant(Constant::Bool(true)),
        |builder, f, n, pred| {
            let by = answering(builder, answers);
            match item {
                true => builder.hoist_functions(vec![by]),
                false => builder.let_functions(vec![by]),
            }
            let below = operation(builder, Operation::NatLt, Atom::Value(pred), Atom::Value(n));
            let recursion = recur(builder, f, pred);
            Atom::Value(builder.let_value(
                None,
                Rhs::Apply {
                    callee: Atom::Function(by),
                    arguments: vec![below, recursion],
                },
            ))
        },
    )
}

const CONJUNCTION: [[bool; 2]; 2] = [[false, false], [false, true]];

/// A recursion closed by a function of two truth values is a loop where the function's answers are a commutative monoid's: a conjunction's, a disjunction's, an exclusive disjunction's, an equality's.
#[test]
fn a_recursion_closed_by_a_functions_answers_gains_a_worker_where_they_are_a_monoids() {
    for answers in [
        CONJUNCTION,
        [[false, true], [true, true]],
        [[false, true], [true, false]],
        [[true, false], [false, true]],
    ] {
        let printed = closed_by(answers, true, false);
        assert!(printed.contains("f@w"), "{answers:?}: {printed}");
    }
}

/// An implication does not commute, a joint denial's answer has no identity and a constant's neither, so the recursion each closes is left as written.
#[test]
fn a_recursion_closed_by_a_function_that_is_no_monoid_is_left_as_written() {
    for answers in [
        [[true, true], [false, true]],
        [[true, false], [false, false]],
        [[true, true], [true, true]],
    ] {
        let printed = closed_by(answers, true, false);
        assert!(!printed.contains("f@w"), "{answers:?}: {printed}");
    }
}

/// A conjunction whose first operand decides it runs its recursion as a tail call where the recursion may be dropped, a function's as an operation's; an exclusive disjunction is decided by neither, and is rebased.
#[test]
fn a_function_its_first_operand_decides_leaves_a_droppable_recursion_to_placement() {
    let printed = closed_by(CONJUNCTION, true, true);
    assert!(!printed.contains("f@w"), "{printed}");
    let printed = closed_by([[false, true], [true, false]], true, true);
    assert!(printed.contains("f@w"), "{printed}");
}

/// A function bound in the leaf that calls it is out of scope in the base arm, where the worker would combine by it.
#[test]
fn a_recursion_closed_by_a_function_of_its_own_leaf_is_left_as_written() {
    let printed = closed_by(CONJUNCTION, false, false);
    assert!(!printed.contains("f@w"), "{printed}");
}

/// `f(n)` and `g(n)`, which call one another, optimized: each dispatches on `n`, where `0` answers its base and any other `n` what its leaf builds, handed the builder, the two functions, `n` and `n - 1`. The entry calls `f` as [`optimized`]'s does.
fn optimized_pair(
    [f_base, g_base]: [(Constant, Option<BinderShape>); 2],
    f_leaf: impl FnOnce(&mut Builder, [FunctionId; 2], ValueId, ValueId) -> Atom,
    g_leaf: impl FnOnce(&mut Builder, [FunctionId; 2], ValueId, ValueId) -> Atom,
) -> String {
    let mut builder = Builder::new();
    let pair @ [f, g] = [builder.reserve_function(), builder.reserve_function()];
    let answering = |(value, stated): (Constant, Option<BinderShape>)| {
        move |builder: &mut Builder| (Atom::Constant(builder.constant(value)), stated)
    };
    define(
        &mut builder,
        f,
        "f",
        answering(f_base),
        |builder, n, pred| f_leaf(builder, pair, n, pred),
    );
    define(
        &mut builder,
        g,
        "g",
        answering(g_base),
        |builder, n, pred| g_leaf(builder, pair, n, pred),
    );
    builder.item_functions(vec![f, g]);

    entered(builder, f, false)
}

/// A base answering `value`, stated at a number's shape.
fn number(value: u32) -> (Constant, Option<BinderShape>) {
    (
        Constant::Nat(Natural::from(value)),
        Some(BinderShape::Number),
    )
}

/// A base answering no byte, stated at a run of bytes' shape.
fn no_bytes() -> (Constant, Option<BinderShape>) {
    (Constant::Bytes(Binary::empty()), Some(BinderShape::Bytes))
}

fn one_byte(builder: &mut Builder) -> Atom {
    Atom::Constant(builder.constant(Constant::Bytes(Binary::from_bytes(vec![0x61]))))
}

/// `function(argument) + 1`.
fn add_one(builder: &mut Builder, function: FunctionId, argument: ValueId) -> Atom {
    let one = Atom::Constant(builder.constant(Constant::Nat(Natural::from(1u32))));
    let recursion = recur(builder, function, argument);
    operation(builder, Operation::NatAdd, recursion, one)
}

/// `f(n) = g(n - 1) + 1` and `g(n) = f(n - 1)`: two states of one count, each a worker.
#[test]
fn two_functions_closed_by_one_monoid_gain_a_worker_each() {
    let printed = optimized_pair(
        [number(0), number(0)],
        |builder, [_, g], _, pred| add_one(builder, g, pred),
        |builder, [f, _], _, pred| recur(builder, f, pred),
    );
    assert!(
        printed.contains("$f@w(") && printed.contains("$g@w("),
        "{printed}"
    );
}

/// Two functions that call one another are left as written where no accumulator is both's: where the one closes its call by a sum and the other by a product, where the other answers a text, its shape stated or not, and where the one hands the other a call of itself.
#[test]
fn two_functions_that_share_no_accumulator_are_left_as_written() {
    let zero = || number(0);
    let text = |stated| (Constant::Bytes(Binary::from_bytes(vec![0x61])), stated);
    let back = |builder: &mut Builder, [f, _]: [FunctionId; 2], _: ValueId, pred: ValueId| {
        recur(builder, f, pred)
    };
    for printed in [
        optimized_pair(
            [zero(), number(1)],
            |builder, [_, g], _, pred| add_one(builder, g, pred),
            |builder, [f, _], n, pred| {
                let recursion = recur(builder, f, pred);
                operation(builder, Operation::NatMul, recursion, Atom::Value(n))
            },
        ),
        optimized_pair(
            [zero(), text(None)],
            |builder, [_, g], _, pred| add_one(builder, g, pred),
            back,
        ),
        optimized_pair(
            [zero(), text(Some(BinderShape::Bytes))],
            |builder, [_, g], _, pred| add_one(builder, g, pred),
            back,
        ),
        optimized_pair(
            [zero(), zero()],
            |builder, [f, g], _, pred| {
                let Atom::Value(inner) = recur(builder, f, pred) else {
                    unreachable!("a call's answer is a value")
                };
                add_one(builder, g, inner)
            },
            back,
        ),
    ] {
        assert!(!printed.contains("@w"), "{printed}");
    }
}

/// Two functions bound together that no call ties are no recursion: the one that calls itself gains a worker, and the one beside it, whose answer has the same shape and may be of another type, is left as written.
#[test]
fn a_function_no_call_ties_to_a_recursion_is_left_as_written() {
    let printed = optimized_pair(
        [number(0), number(7)],
        |builder, [f, _], _, pred| add_one(builder, f, pred),
        |_, _, n, _| Atom::Value(n),
    );
    assert!(
        printed.contains("$f@w(") && !printed.contains("$g@w("),
        "{printed}"
    );
}

/// `f(n) = 0x[0x61, ..g(n - 1)]` and `g(n) = 0x[..f(n - 1), 0x61]`: the one has a left side and the other a right, so both workers thread both.
#[test]
fn two_functions_thread_every_side_either_has() {
    let printed = optimized_pair(
        [no_bytes(), no_bytes()],
        |builder, [_, g], _, pred| {
            let byte = one_byte(builder);
            let recursion = recur(builder, g, pred);
            sequence(builder, SequenceOp::BytesConcat, vec![byte, recursion])
        },
        |builder, [f, _], _, pred| {
            let byte = one_byte(builder);
            let recursion = recur(builder, f, pred);
            sequence(builder, SequenceOp::BytesConcat, vec![recursion, byte])
        },
    );
    for name in ["f", "g"] {
        let params = worker_params(&printed, name);
        assert!(
            params.contains("$acc, ") && params.ends_with("$acc_after"),
            "{printed}"
        );
    }
}
