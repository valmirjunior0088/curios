use {
    super::*,
    crate::{test_support::*, *},
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    curios_num::{Binary, Natural},
    std::sync::Arc,
};

/// `make(x) = (y) => x + y`, bound as an item.
///
/// Applying it folds to a closure over `x`, so reifying the result deep-copies `inner` with the capture substituted — the shape whose duplication the reification memo exists to remove.
fn define_maker(builder: &mut Builder) -> FunctionId {
    let make = builder.reserve_function();
    let inner = builder.reserve_function();
    let x = builder.value(Some("x".into()));
    let y = builder.value(Some("y".into()));

    builder.open_block();
    let sum = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![Atom::Value(x), Atom::Value(y)],
        },
    );
    let inner_body = builder.seal_block(Terminator::Return(Atom::Value(sum)));
    builder.define_function(inner, Some("inner".into()), vec![y], inner_body);

    builder.open_block();
    builder.let_functions(vec![inner]);
    let make_body = builder.seal_block(Terminator::Return(Atom::Function(inner)));
    builder.define_function(make, Some("make".into()), vec![x], make_body);

    builder.item_functions(vec![make]);
    make
}

/// A function bound by its own item whose body applies `make` to a literal — one block-owned candidate.
fn define_host(builder: &mut Builder, make: FunctionId, one: ConstantId, name: &str) {
    let host = builder.reserve_function();
    builder.open_block();
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(make),
            arguments: vec![Atom::Constant(one)],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.define_function(host, Some(name.into()), vec![], body);
    builder.item_functions(vec![host]);
}

/// Two candidates, each inside a block of its own item, folding to one specialization.
fn two_block_candidates() -> Module {
    let mut builder = Builder::new();
    let make = define_maker(&mut builder);
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));
    define_host(&mut builder, make, one, "first");
    define_host(&mut builder, make, one, "second");

    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    builder.finalize().expect("the fixture verifies")
}

fn live_functions(module: &Module) -> usize {
    module.functions().iter().flatten().count()
}

/// One copy serves both candidates, though neither stands at item level.
///
/// **The whole of what let-insertion buys, at the smallest size that shows it.** Both candidates fold to a closure over the same capture and so reach one specialization; the copy is bound ahead of the item enclosing the first, where the second can see it. Bound inside the first candidate's own block it would be in scope for nothing else, and the second would copy `inner` again — which is the `n² + 2` block-local binding produces on a grammar, one re-materialization per definition reaching the chain.
///
/// Counted in live functions because that is what a copy costs the module: `make`, `inner`, the two hosts, and *one* specialization.
///
/// **The position and the placement are one decision, and the verifier is what says so** — the same backstop the reification memo rests on.
#[test]
fn one_copy_serves_two_block_candidates() {
    let mut module = two_block_candidates();
    let before = live_functions(&module);

    assert!(evaluate_closed_terms(&mut module), "both candidates fold");
    module.verify().expect("the folded module verifies");

    assert_eq!(
        live_functions(&module) - before,
        1,
        "expected a single shared specialization:\n{module}"
    );
}

/// The copy is bound at item level, not in the block whose candidate asked for it.
///
/// **The placement is what makes the sharing legal rather than merely desirable.** `Module::verify` treats the top level as the items in order followed by the entry block, with each item's bindings ambient afterwards, so a copy bound ahead of an item is in scope at every candidate after it — and a copy bound inside a block that need not dominate anything is not. This asserts the placement directly, because the count above would also be met by a copy reached twice from within one replacement.
#[test]
fn a_block_candidates_copy_is_bound_at_item_level() {
    let mut module = two_block_candidates();
    let items_before = module.items().len();

    assert!(evaluate_closed_terms(&mut module), "both candidates fold");
    module.verify().expect("the folded module verifies");

    assert_eq!(
        module.items().len() - items_before,
        1,
        "expected one item-level binding:\n{module}"
    );

    let bound_at_item_level = module
        .items()
        .iter()
        .filter_map(|&item| match module.statement(item) {
            Some(Statement::Functions { functions }) => Some(functions.len()),
            _ => None,
        })
        .sum::<usize>();
    assert_eq!(
        bound_at_item_level, 4,
        "make, the two hosts, and the shared copy:\n{module}"
    );
}

/// A candidate inside an arm of a top-level `let` whose scrutinee only the host knows, then one inside a function of a later item, both folding to one specialization.
fn a_let_arm_candidate_and_a_block_candidate() -> Module {
    let mut builder = Builder::new();
    let make = define_maker(&mut builder);
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));
    let row = Arc::new(ForeignFunction {
        name: "/asked".into(),
        signature: WireSignature {
            params: vec![],
            returns: WireReturn::Answers(WireResults::single(WireType::Bool)),
        },
    });
    let foreign = builder.foreign(row);
    let lane = builder.item_value(
        None,
        Rhs::Sequence {
            operation: SequenceOp::ListBuild,
            operands: vec![],
        },
    );
    let asking = builder.constant(Constant::Bool(false));
    let heard = builder.item_value(
        None,
        Rhs::Foreign {
            foreign,
            operands: vec![Atom::Value(lane), Atom::Constant(asking)],
        },
    );

    builder.open_block();
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(make),
            arguments: vec![Atom::Constant(one)],
        },
    );
    let if_true = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.open_block();
    let if_false = builder.seal_block(Terminator::Return(Atom::Function(make)));
    builder.item_value(
        Some("chosen".into()),
        Rhs::SwitchBool {
            scrutinee: Atom::Value(heard),
            if_false,
            if_true,
        },
    );
    define_host(&mut builder, make, one, "second");

    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    builder.finalize().expect("the fixture verifies")
}

/// A top-level `let` owns the blocks its value branches into, as a function's item owns its body's: a candidate in an arm of one binds its copy ahead of that item, where the candidate of a later item finds it.
#[test]
fn one_copy_serves_a_candidate_in_a_top_level_lets_arm_and_one_after_it() {
    let mut module = a_let_arm_candidate_and_a_block_candidate();
    let before = live_functions(&module);

    assert!(evaluate_closed_terms(&mut module), "both candidates fold");
    module.verify().expect("the folded module verifies");

    assert_eq!(
        live_functions(&module) - before,
        1,
        "expected a single shared specialization:\n{module}"
    );
}

/// A recursive value's dictionary: `rec { dict = init { method(x) = x; product(method, 0) } }`, with `get(d) = d.0` bound at item level to project the method out.
fn define_knot(builder: &mut Builder) -> (ValueId, FunctionId, FunctionId) {
    let schema = builder.product(ProductSchema {
        debug_name: Some("Dict".into()),
        fields: ProductFields::Declared(vec![named_opaque("method"), named_opaque("mark")]),
    });
    let dict = builder.value(Some("dict".into()));
    let method = builder.reserve_function();

    builder.open_block();
    let x = builder.value(Some("x".into()));
    builder.open_block();
    let method_body = builder.seal_block(Terminator::Return(Atom::Value(x)));
    builder.define_function(method, Some("method".into()), vec![x], method_body);
    builder.let_functions(vec![method]);
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    let built = builder.let_value(
        None,
        Rhs::Product {
            schema,
            fields: vec![Atom::Function(method), Atom::Constant(zero)],
        },
    );
    let init = builder.seal_block(Terminator::Return(Atom::Value(built)));
    let group = builder.rec_group(vec![], vec![(dict, init)]);
    builder.item_rec(group);

    let get = builder.reserve_function();
    let d = builder.value(Some("d".into()));
    builder.open_block();
    let projected = builder.let_value(
        None,
        Rhs::Project {
            schema,
            product: Atom::Value(d),
            field: 0,
        },
    );
    let get_body = builder.seal_block(Terminator::Return(Atom::Value(projected)));
    builder.define_function(get, Some("get".into()), vec![d], get_body);
    builder.item_functions(vec![get]);

    (dict, method, get)
}

/// A candidate outside the knot — `get(dict)` in a host of its own — folds to a closure over `method`, which is bound inside the knot's initializer. Copied out to the host it would carry the knot's dispatch with it: this is the shape that would unroll a mutually recursive witness group one level per round, exponentially once a member also reaches itself. The candidate is left the call it was, and nothing is copied.
#[test]
fn a_knots_function_is_not_copied_out_of_its_initializer() {
    let mut builder = Builder::new();
    let (dict, _, get) = define_knot(&mut builder);
    let host = builder.reserve_function();
    builder.open_block();
    let projected = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(get),
            arguments: vec![Atom::Value(dict)],
        },
    );
    let host_body = builder.seal_block(Terminator::Return(Atom::Value(projected)));
    builder.define_function(host, Some("host".into()), vec![], host_body);
    builder.item_functions(vec![host]);
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    let before = live_functions(&module);

    assert!(
        !evaluate_closed_terms(&mut module),
        "the candidate must stay a call:\n{module}"
    );
    module.verify().expect("the untouched module verifies");
    assert_eq!(
        live_functions(&module),
        before,
        "nothing is copied:\n{module}"
    );
}

/// Within the initializer the same closure still folds: a candidate there — `pick(method)` with `pick(f) = f` — is the parser-knot construction the fold exists for, and its copy is bound where the knot's own blocks can see it.
#[test]
fn a_knots_function_still_folds_within_its_initializer() {
    let mut builder = Builder::new();
    let pick = builder.reserve_function();
    let f = builder.value(Some("f".into()));
    builder.open_block();
    let pick_body = builder.seal_block(Terminator::Return(Atom::Value(f)));
    builder.define_function(pick, Some("pick".into()), vec![f], pick_body);
    builder.item_functions(vec![pick]);

    let dict = builder.value(Some("dict".into()));
    let method = builder.reserve_function();
    builder.open_block();
    let x = builder.value(Some("x".into()));
    builder.open_block();
    let method_body = builder.seal_block(Terminator::Return(Atom::Value(x)));
    builder.define_function(method, Some("method".into()), vec![x], method_body);
    builder.let_functions(vec![method]);
    let picked = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(pick),
            arguments: vec![Atom::Function(method)],
        },
    );
    let init = builder.seal_block(Terminator::Return(Atom::Value(picked)));
    let group = builder.rec_group(vec![], vec![(dict, init)]);
    builder.item_rec(group);
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    let before = live_functions(&module);

    assert!(
        evaluate_closed_terms(&mut module),
        "the candidate inside the initializer folds:\n{module}"
    );
    module.verify().expect("the folded module verifies");
    assert_eq!(
        live_functions(&module) - before,
        1,
        "one copy of the method, bound in the initializer:\n{module}"
    );
}

/// The item `apply f(argument)`, where `f` is a one-parameter function whose body `body` builds around the parameter — the candidate whose folded constant a sequence test reads back.
fn sequence_candidate(
    builder: &mut Builder,
    argument: Atom,
    body: impl FnOnce(&mut Builder, ValueId) -> ValueId,
) -> ValueId {
    let function = builder.reserve_function();
    let parameter = builder.value(Some("s".into()));
    builder.open_block();
    let result = body(builder, parameter);
    let block = builder.seal_block(Terminator::Return(Atom::Value(result)));
    builder.define_function(function, Some("f".into()), vec![parameter], block);
    builder.item_functions(vec![function]);
    builder.item_value(
        Some("r".into()),
        Rhs::Apply {
            callee: Atom::Function(function),
            arguments: vec![argument],
        },
    )
}

/// Finish the fixture with an entry returning zero, fold it, and read the constant `value` was folded to.
fn folded(mut builder: Builder, value: ValueId) -> Constant {
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");

    assert!(
        evaluate_closed_terms(&mut module),
        "the candidate folds:\n{module}"
    );
    module.verify().expect("the folded module verifies");

    let constant = module
        .statements()
        .iter()
        .flatten()
        .find_map(|statement| match statement {
            Statement::Let {
                result,
                rhs: Rhs::Alias(Atom::Constant(constant)),
            } if *result == value => Some(*constant),
            _ => None,
        })
        .unwrap_or_else(|| panic!("the candidate folded to a constant:\n{module}"));
    module.constant(constant).expect("live constant").clone()
}

/// `uncons s | 0x[] => 0 | 0x[_, ..t] => BytesLen(t)` over `0x[1, 2, 3]`: the cons arm is handed the two bytes after the head, the suffix the runtime's peel hands it.
#[test]
fn a_peel_hands_the_cons_arm_the_suffix_after_the_element() {
    let mut builder = Builder::new();
    let bytes = builder.constant(Constant::Bytes(Binary::from_bytes(vec![1, 2, 3])));
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));

    let candidate = sequence_candidate(&mut builder, Atom::Constant(bytes), |builder, s| {
        builder.open_block();
        let empty = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
        let element = builder.value(Some("h".into()));
        let suffix = builder.value(Some("t".into()));
        builder.open_block();
        let length = builder.let_value(
            None,
            Rhs::Sequence {
                operation: SequenceOp::BytesLen,
                operands: vec![Atom::Value(suffix)],
            },
        );
        let block = builder.seal_block(Terminator::Return(Atom::Value(length)));
        builder.let_value(
            None,
            Rhs::UnconsSequence {
                grain: SequenceGrain::Bytes,
                scrutinee: Atom::Value(s),
                empty,
                cons: UnconsSequenceStep {
                    element,
                    suffix,
                    block,
                },
            },
        )
    });

    assert_eq!(
        folded(builder, candidate),
        Constant::Nat(Natural::from(2u32))
    );
}

/// `uncons s | [] => 0 | [_, ..t] => ListGet(ListSlice(t, 1, 1), 0)` over `[10, 20, 30]`: a slice of the suffix indexes from the suffix's own start, not the list's, so the answer is the third element.
#[test]
fn a_list_suffix_is_a_window_whose_slices_index_from_its_own_start() {
    let mut builder = Builder::new();
    let operands = Vec::from([10, 20, 30].map(|element| {
        Atom::Constant(builder.constant(Constant::Nat(Natural::from(element as u32))))
    }));
    let list = builder.item_value(
        Some("l".into()),
        Rhs::Sequence {
            operation: SequenceOp::ListBuild,
            operands,
        },
    );
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));

    let candidate = sequence_candidate(&mut builder, Atom::Value(list), |builder, s| {
        builder.open_block();
        let empty = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
        let element = builder.value(Some("h".into()));
        let suffix = builder.value(Some("t".into()));
        builder.open_block();
        let slice = builder.let_value(
            None,
            Rhs::Sequence {
                operation: SequenceOp::ListSlice,
                operands: vec![
                    Atom::Value(suffix),
                    Atom::Constant(one),
                    Atom::Constant(one),
                ],
            },
        );
        let picked = builder.let_value(
            None,
            Rhs::Sequence {
                operation: SequenceOp::ListGet,
                operands: vec![Atom::Value(slice), Atom::Constant(zero)],
            },
        );
        let block = builder.seal_block(Terminator::Return(Atom::Value(picked)));
        builder.let_value(
            None,
            Rhs::UnconsSequence {
                grain: SequenceGrain::List,
                scrutinee: Atom::Value(s),
                empty,
                cons: UnconsSequenceStep {
                    element,
                    suffix,
                    block,
                },
            },
        )
    });

    assert_eq!(
        folded(builder, candidate),
        Constant::Nat(Natural::from(30u32))
    );
}

/// `id(f) = f`, bound as an item, so applying it to a function yields that function as a closure over nothing.
fn define_identity(builder: &mut Builder) -> FunctionId {
    let id = builder.reserve_function();
    let f = builder.value(Some("f".into()));
    builder.open_block();
    let body = builder.seal_block(Terminator::Return(Atom::Value(f)));
    builder.define_function(id, Some("id".into()), vec![f], body);
    builder.item_functions(vec![id]);
    id
}

/// A block that binds `z`, then a function over `z`, then hands that function through `id`.
///
/// The candidate is `id(inner)`. Both operands are closed, so it folds — to a closure over `inner` capturing *nothing*, because the interpreter reaches `inner` as a function identity rather than by evaluating the block that binds `z`. `inner`'s body still names `z`, which is bound in a block and nowhere else.
fn a_closure_over_a_block_bound_value() -> Module {
    let mut builder = Builder::new();
    let id = define_identity(&mut builder);
    let host = builder.reserve_function();
    let inner = builder.reserve_function();
    let y = builder.value(Some("y".into()));

    builder.open_block();
    let z = builder.let_value(
        Some("z".into()),
        Rhs::Sequence {
            operation: SequenceOp::ListBuild,
            operands: vec![],
        },
    );
    builder.open_block();
    let inner_body = builder.seal_block(Terminator::Return(Atom::Value(z)));
    builder.define_function(inner, Some("inner".into()), vec![y], inner_body);
    builder.let_functions(vec![inner]);
    let handed = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(id),
            arguments: vec![Atom::Function(inner)],
        },
    );
    let host_body = builder.seal_block(Terminator::Return(Atom::Value(handed)));
    builder.define_function(host, Some("host".into()), vec![], host_body);
    builder.item_functions(vec![host]);

    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    builder.finalize().expect("the fixture verifies")
}

/// A copy is refused when it would carry a free value out of the block that binds it.
///
/// **The assumption `reify_closure` states and this is what checks it.** An uncovered free value is kept verbatim on the reasoning that it is a top-level identity; `z` is not one, so a copy of `inner` bound anywhere but inside `host`'s own block names a value nothing in scope binds. `outward_ok` does not catch it — it asks the question about reachable *functions*, and deliberately not about values, since a free value is ordinarily covered by the captures and substituted away. Here the captures are empty.
///
/// **What this pins, and what it does not.** The count holds the *decision* `free_values_settled` makes, and not a miscompilation: here the group is spliced into `host`'s own block, where `z` is in scope, so a copy of `inner` verifies. The dangling reference needs the copy to travel, which takes a later round reusing it from another block.
#[test]
fn a_closure_whose_uncovered_free_value_is_block_bound_is_not_reified() {
    let mut module = a_closure_over_a_block_bound_value();
    let before = live_functions(&module);

    evaluate_closed_terms(&mut module);
    module
        .verify()
        .expect("the pass leaves a verifiable module:\n{module}");

    assert_eq!(
        live_functions(&module),
        before,
        "expected no copy of `inner`:\n{module}"
    );
}

/// `describe(x)` answers a description over `x`, bound as an item: one whose performance answers `x` where it ends, and one that forces `describe(x)` again where it loops, as a write that resends does through its bind's continuation.
fn define_describer(builder: &mut Builder, loops: bool) -> FunctionId {
    let describe = builder.reserve_function();
    let performance = builder.reserve_function();
    let x = builder.value(Some("x".into()));

    builder.open_block();
    let answer = match loops {
        true => {
            let again = builder.let_value(
                None,
                Rhs::Apply {
                    callee: Atom::Function(describe),
                    arguments: vec![Atom::Value(x)],
                },
            );
            builder.let_value(
                None,
                Rhs::Apply {
                    callee: Atom::Value(again),
                    arguments: vec![],
                },
            )
        }
        false => x,
    };
    let performance_body = builder.seal_block(Terminator::Return(Atom::Value(answer)));
    builder.define_function(
        performance,
        Some("performance".into()),
        vec![],
        performance_body,
    );
    builder.assign_role(performance, Role::Performance);

    builder.open_block();
    builder.let_functions(vec![performance]);
    let describe_body = builder.seal_block(Terminator::Return(Atom::Function(performance)));
    builder.define_function(describe, Some("describe".into()), vec![x], describe_body);
    builder.item_functions(vec![describe]);
    describe
}

/// A module whose one candidate is `describe(1)`, inside a host of its own.
fn a_described_candidate(loops: bool) -> Module {
    let mut builder = Builder::new();
    let describe = define_describer(&mut builder, loops);
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));
    define_host(&mut builder, describe, one, "host");

    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    builder.finalize().expect("the fixture verifies")
}

/// A loop's description is not copied: the copy would hold the closed call `describe(1)` its performance forces again, which the next round would fold into another copy, a level a round. The candidate stays the call it was.
#[test]
fn a_description_whose_performance_calls_its_function_again_stays_the_call() {
    let mut module = a_described_candidate(true);
    let before = live_functions(&module);

    assert!(
        !evaluate_closed_terms(&mut module),
        "the candidate must stay a call:\n{module}"
    );
    module.verify().expect("the untouched module verifies");
    assert_eq!(
        live_functions(&module),
        before,
        "nothing is copied:\n{module}"
    );
}

/// A description whose performance ends still folds, to one copy of its performance.
#[test]
fn a_description_whose_performance_ends_still_folds() {
    let mut module = a_described_candidate(false);
    let before = live_functions(&module);

    assert!(
        evaluate_closed_terms(&mut module),
        "the candidate folds:\n{module}"
    );
    module.verify().expect("the folded module verifies");
    assert_eq!(
        live_functions(&module) - before,
        1,
        "one copy of the performance:\n{module}"
    );
}

/// `sequence(k)` answers a description over `k` that applies it where it is performed, bound as an item: the shape a bind's performance has over its continuation.
fn define_sequencer(builder: &mut Builder) -> FunctionId {
    let sequence = builder.reserve_function();
    let performance = builder.reserve_function();
    let k = builder.value(Some("k".into()));

    builder.open_block();
    let applied = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(k),
            arguments: vec![],
        },
    );
    let performance_body = builder.seal_block(Terminator::Return(Atom::Value(applied)));
    builder.define_function(
        performance,
        Some("performance".into()),
        vec![],
        performance_body,
    );
    builder.assign_role(performance, Role::Performance);

    builder.open_block();
    builder.let_functions(vec![performance]);
    let sequence_body = builder.seal_block(Terminator::Return(Atom::Function(performance)));
    builder.define_function(sequence, Some("sequence".into()), vec![k], sequence_body);
    builder.item_functions(vec![sequence]);
    sequence
}

/// A module whose one host binds `continuation() = describe(1)` in its own block, a closure over nothing, and applies `sequence` to it: a candidate that names its continuation, as each link of a chain of `!` names the rest of the chain.
fn a_sequenced_candidate() -> Module {
    let mut builder = Builder::new();
    let describe = define_describer(&mut builder, false);
    let sequence = define_sequencer(&mut builder);
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));

    let continuation = builder.reserve_function();
    builder.open_block();
    let described = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(describe),
            arguments: vec![Atom::Constant(one)],
        },
    );
    let continuation_body = builder.seal_block(Terminator::Return(Atom::Value(described)));
    builder.define_function(
        continuation,
        Some("continuation".into()),
        vec![],
        continuation_body,
    );

    let host = builder.reserve_function();
    builder.open_block();
    builder.let_functions(vec![continuation]);
    let sequenced = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(sequence),
            arguments: vec![Atom::Function(continuation)],
        },
    );
    let host_body = builder.seal_block(Terminator::Return(Atom::Value(sequenced)));
    builder.define_function(host, Some("host".into()), vec![], host_body);
    builder.item_functions(vec![host]);

    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    builder.finalize().expect("the fixture verifies")
}

/// A description's continuation its candidate names is that function, never a copy of it: a copy under its empty substitution would carry the closed call it holds into the next round, as a chain of `!` carried every link's suffix, and the one folded where it stands is folded once.
#[test]
fn a_descriptions_continuation_its_candidate_names_is_named_not_copied() {
    let mut module = a_sequenced_candidate();

    assert!(
        evaluate_closed_terms(&mut module),
        "the candidate folds:\n{module}"
    );
    module.verify().expect("the folded module verifies");
    let continuations = module
        .functions()
        .iter()
        .flatten()
        .filter(|function| function.debug_name.as_deref() == Some("continuation"))
        .count();
    assert_eq!(continuations, 1, "no copy of the continuation:\n{module}");
}

/// `walk(n, acc) = match n | 0 => acc | _ => walk(n - 1, acc + 1)`, bound as an item: a recursion whose every call is its body's tail.
fn define_walk(builder: &mut Builder) -> FunctionId {
    let walk = builder.reserve_function();
    let n = builder.value(Some("n".into()));
    let acc = builder.value(Some("acc".into()));
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));

    builder.open_block();
    let base = builder.seal_block(Terminator::Return(Atom::Value(acc)));
    builder.open_block();
    let less = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatSub,
            operands: vec![Atom::Value(n), Atom::Constant(one)],
        },
    );
    let more = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![Atom::Value(acc), Atom::Constant(one)],
        },
    );
    let call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(walk),
            arguments: vec![Atom::Value(less), Atom::Value(more)],
        },
    );
    let step = builder.seal_block(Terminator::Return(Atom::Value(call)));
    builder.open_block();
    let switched = builder.let_value(
        None,
        Rhs::Switch {
            scrutinee: Atom::Value(n),
            keys: Keys::Nat(vec![Case {
                key: Natural::from(0u32),
                block: base,
            }]),
            default: step,
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(switched)));
    builder.define_function(walk, Some("walk".into()), vec![n, acc], body);
    builder.item_functions(vec![walk]);
    walk
}

/// `climb(n) = match n | 0 => 0 | _ => climb(n - 1) + 1`, bound as an item: the same descent, its call waiting on its answer.
fn define_climb(builder: &mut Builder) -> FunctionId {
    let climb = builder.reserve_function();
    let n = builder.value(Some("n".into()));
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));

    builder.open_block();
    let base = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.open_block();
    let less = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatSub,
            operands: vec![Atom::Value(n), Atom::Constant(one)],
        },
    );
    let below = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(climb),
            arguments: vec![Atom::Value(less)],
        },
    );
    let above = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![Atom::Value(below), Atom::Constant(one)],
        },
    );
    let step = builder.seal_block(Terminator::Return(Atom::Value(above)));
    builder.open_block();
    let switched = builder.let_value(
        None,
        Rhs::Switch {
            scrutinee: Atom::Value(n),
            keys: Keys::Nat(vec![Case {
                key: Natural::from(0u32),
                block: base,
            }]),
            default: step,
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(switched)));
    builder.define_function(climb, Some("climb".into()), vec![n], body);
    builder.item_functions(vec![climb]);
    climb
}

/// A module whose item `answer` applies `callee` to `arguments`, the entry returning it.
fn applying(build: impl FnOnce(&mut Builder) -> (FunctionId, Vec<Atom>)) -> (Module, ValueId) {
    let mut builder = Builder::new();
    let (callee, arguments) = build(&mut builder);
    let answer = builder.item_value(
        Some("answer".into()),
        Rhs::Apply {
            callee: Atom::Function(callee),
            arguments,
        },
    );
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Value(answer)));
    builder.set_entry(entry);
    (builder.finalize().expect("the fixture verifies"), answer)
}

/// What the item binding `value` is bound to.
fn bound_to(module: &Module, value: ValueId) -> &Rhs {
    module
        .items()
        .iter()
        .find_map(|&item| match module.statement(item) {
            Some(Statement::Let { result, rhs }) if *result == value => Some(rhs),
            _ => None,
        })
        .expect("the item is bound")
}

/// The constant `atom` is, where it is one.
fn constant_of(module: &Module, atom: &Atom) -> Option<Constant> {
    match atom {
        Atom::Constant(constant) => module.constant(*constant).cloned(),
        _ => None,
    }
}

/// A call in its body's tail takes its caller's place, so a walk of a thousand calls, past the depth a call that waits may reach, is computed whole: `walk(1000, 0)` is `1000`.
#[test]
fn a_walk_of_tail_calls_past_the_depth_cap_is_computed() {
    let (mut module, answer) = applying(|builder| {
        let walk = define_walk(builder);
        let thousand = builder.constant(Constant::Nat(Natural::from(1000u32)));
        let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
        (walk, vec![Atom::Constant(thousand), Atom::Constant(zero)])
    });

    assert!(evaluate_closed_terms(&mut module), "the walk folds");
    module.verify().expect("the folded module verifies");
    assert!(
        matches!(bound_to(&module, answer), Rhs::Alias(atom) if constant_of(&module, atom) == Some(Constant::Nat(Natural::from(1000u32)))),
        "the walk is its answer:\n{module}"
    );
}

/// A call that waits on its answer still takes a frame, so the same descent written that way stops at the cap — `climb(100)` folds and `climb(1000)` is left to run.
#[test]
fn a_recursion_whose_calls_wait_past_the_depth_cap_is_left_to_run() {
    for (depth, folds) in [(100u32, true), (1000, false)] {
        let (mut module, _) = applying(|builder| {
            let climb = define_climb(builder);
            let n = builder.constant(Constant::Nat(Natural::from(depth)));
            (climb, vec![Atom::Constant(n)])
        });
        assert_eq!(
            evaluate_closed_terms(&mut module),
            folds,
            "climb({depth}):\n{module}"
        );
    }
}

/// A top-level value forced while another waits on it stands at a level of the cap as a call that waits does, so a chain of values each the one before it plus one, read by `id(last)`, folds at a hundred links and is left to run at a thousand.
#[test]
fn a_chain_of_top_level_values_past_the_depth_cap_is_left_to_run() {
    for (length, folds) in [(100u32, true), (1000, false)] {
        let (mut module, _) = applying(|builder| {
            let id = define_identity(builder);
            let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
            let one = builder.constant(Constant::Nat(Natural::from(1u32)));
            let last = (0..length).fold(Atom::Constant(zero), |previous, _| {
                Atom::Value(builder.item_value(
                    None,
                    Rhs::Operation {
                        operation: Operation::NatAdd,
                        operands: vec![previous, Atom::Constant(one)],
                    },
                ))
            });
            (id, vec![last])
        });
        assert_eq!(
            evaluate_closed_terms(&mut module),
            folds,
            "a chain of {length}:\n{module}"
        );
    }
}

/// An effect a function reached by tail calls cannot leave for run time itself is left as a call of the last item the walk reached, with what it was handed: `relay(3, 7)` hands on to itself three times and then to `emit(7)`, whose host call is not its tail, and the candidate becomes `emit(7)`.
#[test]
fn an_effect_past_a_walk_of_tail_calls_is_left_as_the_call_that_reached_it() {
    let mut emitted = None;
    let (mut module, answer) = applying(|builder| {
        let row = Arc::new(ForeignFunction {
            name: "/beep".into(),
            signature: WireSignature {
                params: vec![],
                returns: WireReturn::Answers(WireResults::single(WireType::Nat)),
            },
        });
        let foreign = builder.foreign(row);
        let lane = builder.item_value(
            None,
            Rhs::Sequence {
                operation: SequenceOp::ListBuild,
                operands: vec![],
            },
        );
        let asking = builder.constant(Constant::Bool(false));
        let one = builder.constant(Constant::Nat(Natural::from(1u32)));

        let emit = builder.reserve_function();
        let x = builder.value(Some("x".into()));
        builder.open_block();
        let heard = builder.let_value(
            None,
            Rhs::Foreign {
                foreign,
                operands: vec![Atom::Value(lane), Atom::Constant(asking)],
            },
        );
        let sum = builder.let_value(
            None,
            Rhs::Operation {
                operation: Operation::NatAdd,
                operands: vec![Atom::Value(heard), Atom::Value(x)],
            },
        );
        let body = builder.seal_block(Terminator::Return(Atom::Value(sum)));
        builder.define_function(emit, Some("emit".into()), vec![x], body);
        builder.item_functions(vec![emit]);

        let relay = builder.reserve_function();
        let n = builder.value(Some("n".into()));
        let carried = builder.value(Some("carried".into()));
        builder.open_block();
        let emitting = builder.let_value(
            None,
            Rhs::Apply {
                callee: Atom::Function(emit),
                arguments: vec![Atom::Value(carried)],
            },
        );
        let base = builder.seal_block(Terminator::Return(Atom::Value(emitting)));
        builder.open_block();
        let less = builder.let_value(
            None,
            Rhs::Operation {
                operation: Operation::NatSub,
                operands: vec![Atom::Value(n), Atom::Constant(one)],
            },
        );
        let relayed = builder.let_value(
            None,
            Rhs::Apply {
                callee: Atom::Function(relay),
                arguments: vec![Atom::Value(less), Atom::Value(carried)],
            },
        );
        let step = builder.seal_block(Terminator::Return(Atom::Value(relayed)));
        builder.open_block();
        let switched = builder.let_value(
            None,
            Rhs::Switch {
                scrutinee: Atom::Value(n),
                keys: Keys::Nat(vec![Case {
                    key: Natural::from(0u32),
                    block: base,
                }]),
                default: step,
            },
        );
        let body = builder.seal_block(Terminator::Return(Atom::Value(switched)));
        builder.define_function(relay, Some("relay".into()), vec![n, carried], body);
        builder.item_functions(vec![relay]);

        emitted = Some(emit);
        let three = builder.constant(Constant::Nat(Natural::from(3u32)));
        let seven = builder.constant(Constant::Nat(Natural::from(7u32)));
        (relay, vec![Atom::Constant(three), Atom::Constant(seven)])
    });

    assert!(evaluate_closed_terms(&mut module), "the walk residualizes");
    module.verify().expect("the folded module verifies");
    let emit = emitted.expect("the fixture built `emit`");
    assert!(
        matches!(
            bound_to(&module, answer),
            Rhs::Apply { callee: Atom::Function(callee), arguments }
                if *callee == emit
                    && matches!(arguments.as_slice(), [seven] if constant_of(&module, seven) == Some(Constant::Nat(Natural::from(7u32))))
        ),
        "the candidate is the call that reached the effect:\n{module}"
    );
}

/// `build(n, acc) = match n | 0 => acc | _ => build(n - 1, step(acc))`, bound as an item: a loop that carries what `step` makes of it, each turn.
fn define_loop(
    builder: &mut Builder,
    step: impl FnOnce(&mut Builder, ValueId) -> ValueId,
) -> FunctionId {
    let build = builder.reserve_function();
    let n = builder.value(Some("n".into()));
    let acc = builder.value(Some("acc".into()));
    let one = builder.constant(Constant::Nat(Natural::from(1u32)));

    builder.open_block();
    let base = builder.seal_block(Terminator::Return(Atom::Value(acc)));
    builder.open_block();
    let less = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatSub,
            operands: vec![Atom::Value(n), Atom::Constant(one)],
        },
    );
    let next = step(builder, acc);
    let call = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(build),
            arguments: vec![Atom::Value(less), Atom::Value(next)],
        },
    );
    let turn = builder.seal_block(Terminator::Return(Atom::Value(call)));
    builder.open_block();
    let switched = builder.let_value(
        None,
        Rhs::Switch {
            scrutinee: Atom::Value(n),
            keys: Keys::Nat(vec![Case {
                key: Natural::from(0u32),
                block: base,
            }]),
            default: turn,
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(switched)));
    builder.define_function(build, Some("build".into()), vec![n, acc], body);
    builder.item_functions(vec![build]);
    build
}

/// A loop that adds an element to a list at each turn writes each element once, so what it is charged grows with its turns and two thousand of them are computed, where a copy of the list at each would be charged two million.
#[test]
fn a_loop_that_builds_a_list_is_computed() {
    let (mut module, answer) = applying(|builder| {
        let unit = builder.constant(Constant::Unit);
        let build = define_loop(builder, |builder, acc| {
            builder.let_value(
                None,
                Rhs::Sequence {
                    operation: SequenceOp::ListAppend,
                    operands: vec![Atom::Value(acc), Atom::Constant(unit)],
                },
            )
        });
        let turns = builder.constant(Constant::Nat(Natural::from(2000u32)));
        let empty = builder.item_value(
            None,
            Rhs::Sequence {
                operation: SequenceOp::ListBuild,
                operands: Vec::new(),
            },
        );
        (build, vec![Atom::Constant(turns), Atom::Value(empty)])
    });

    assert!(evaluate_closed_terms(&mut module), "the loop folds");
    module.verify().expect("the folded module verifies");
    let Rhs::Alias(Atom::Value(list)) = bound_to(&module, answer) else {
        panic!("the loop is its answer:\n{module}");
    };
    assert!(
        matches!(bound_to(&module, *list), Rhs::Sequence { operation: SequenceOp::ListBuild, operands } if operands.len() == 2000),
        "the answer holds an element a turn:\n{module}"
    );
}

/// An operation is charged for the numbers it reads and builds, so a loop that squares one under a wide modulus is left to run, where as many turns under a narrow one are computed.
#[test]
fn a_loop_over_wide_numbers_is_left_to_run() {
    for (bits, folds) in [(8u32, true), (32_768, false)] {
        let (mut module, _) = applying(|builder| {
            let modulus = builder.constant(Constant::Nat(&wide(bits) + &Natural::one()));
            let build = define_loop(builder, |builder, acc| {
                let square = builder.let_value(
                    None,
                    Rhs::Operation {
                        operation: Operation::NatMul,
                        operands: vec![Atom::Value(acc), Atom::Value(acc)],
                    },
                );
                builder.let_value(
                    None,
                    Rhs::Operation {
                        operation: Operation::NatRem,
                        operands: vec![Atom::Value(square), Atom::Constant(modulus)],
                    },
                )
            });
            let turns = builder.constant(Constant::Nat(Natural::from(1000u32)));
            let three = builder.constant(Constant::Nat(Natural::from(3u32)));
            (build, vec![Atom::Constant(turns), Atom::Constant(three)])
        });
        assert_eq!(evaluate_closed_terms(&mut module), folds, "{bits} bits");
    }
}

/// A number of `bits` bits, the highest alone.
fn wide(bits: u32) -> Natural {
    Natural::one()
        .shl_within(&Natural::from(bits - 1), u64::from(bits))
        .expect("the width is allowed")
}

/// `read(x) = x.a`, a read at `R`, applied to a `P`: a product of another schema is read only in an arm no run takes, so the call is left to run rather than answered with `P`'s field at that position.
#[test]
fn a_product_read_at_another_schema_is_left_to_run() {
    let (mut module, answer) = applying(|builder| {
        let p = builder.product(ProductSchema {
            debug_name: Some("P".into()),
            fields: ProductFields::Declared(vec![named_opaque("p")]),
        });
        let r = builder.product(ProductSchema {
            debug_name: Some("R".into()),
            fields: ProductFields::Declared(vec![named_opaque("a")]),
        });
        let read = builder.reserve_function();
        let x = builder.value(Some("x".into()));
        builder.open_block();
        let field = builder.let_value(
            None,
            Rhs::Project {
                schema: r,
                product: Atom::Value(x),
                field: 0,
            },
        );
        let body = builder.seal_block(Terminator::Return(Atom::Value(field)));
        builder.define_function(read, Some("read".into()), vec![x], body);
        builder.item_functions(vec![read]);
        let one = builder.constant(Constant::Nat(Natural::from(1u32)));
        let built = builder.item_value(
            Some("built".into()),
            Rhs::Product {
                schema: p,
                fields: vec![Atom::Constant(one)],
            },
        );
        (read, vec![Atom::Value(built)])
    });

    assert!(
        !evaluate_closed_terms(&mut module),
        "nothing is folded:\n{module}"
    );
    assert!(
        matches!(bound_to(&module, answer), Rhs::Apply { .. }),
        "the read is left to run:\n{module}"
    );
}

/// `pick(x)` matches `x` as a `Right`, naming `named` and leaving `other` to its default, applied to a `Left`: a construction of another family is matched only in an arm no run takes, so the call is left to run rather than answered by the default.
#[test]
fn a_construction_of_another_family_takes_no_default() {
    let (mut module, answer) = applying(|builder| {
        let left = builder.family(Some("Left".into()));
        let made = builder.constructor(left, Some("made".into()), vec![]);
        let right = builder.family(Some("Right".into()));
        let named = builder.constructor(right, Some("named".into()), vec![]);
        builder.constructor(right, Some("other".into()), vec![]);
        let pick = builder.reserve_function();
        let x = builder.value(Some("x".into()));
        let one = builder.constant(Constant::Nat(Natural::from(1u32)));
        let seven = builder.constant(Constant::Nat(Natural::from(7u32)));
        builder.open_block();
        let arm = builder.seal_block(Terminator::Return(Atom::Constant(one)));
        builder.open_block();
        let default = builder.seal_block(Terminator::Return(Atom::Constant(seven)));
        builder.open_block();
        let picked = builder.let_value(
            None,
            Rhs::MatchVariant {
                family: right,
                scrutinee: Atom::Value(x),
                arms: vec![VariantArm {
                    constructor: named,
                    bindings: vec![],
                    block: arm,
                }],
                default: Some(default),
            },
        );
        let body = builder.seal_block(Terminator::Return(Atom::Value(picked)));
        builder.define_function(pick, Some("pick".into()), vec![x], body);
        builder.item_functions(vec![pick]);
        let built = builder.item_value(
            Some("built".into()),
            Rhs::Construct {
                constructor: made,
                fields: vec![],
            },
        );
        (pick, vec![Atom::Value(built)])
    });

    assert!(
        !evaluate_closed_terms(&mut module),
        "nothing is folded:\n{module}"
    );
    assert!(
        matches!(bound_to(&module, answer), Rhs::Apply { .. }),
        "the match is left to run:\n{module}"
    );
}
