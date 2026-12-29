//! Every `Nat` intrinsic's emitted shape: the i31 fast path it computes in, the helper it grows through past it, and a literal or shift count past the i31.

use {
    crate::test_support::*,
    curios_num::{Binary, Natural},
};

// --- Nat ------------------------------------------------------------------

#[test]
fn nat_add_keeps_an_i31_fast_path_and_grows_past_it() {
    // A sum the representation analysis bounds below `2³⁰` rides a word with no overflow arm, so the operands are a closure's parameters, which nothing bounds.
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatAdd,
        2,
        vec![],
    ));
    assert_contains(&wat, "i32.add");
    // A sum leaving the i31 is boxed rather than refused, and a boxed operand takes the helper.
    assert_contains(&wat, "call $big/of_i64");
    assert_contains(&wat, "call $big/add");
    assert_refuses_nothing(&wat);
}

/// A number taken to a byte is compared with the greatest one and refused past it, by the compiler's own fault, before it is stored; and it is masked nowhere, since `300` is no byte and `44` no answer for it.
#[test]
fn nat_to_byte_refuses_past_a_byte_and_masks_nothing() {
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatToByte,
        1,
        vec![],
    ));
    let operate = operate(&wat);
    let bound = operate.find("i32.gt_u").expect("the number is compared");
    let refusal = operate
        .find("call $refuse/invariant")
        .expect("and refused past a byte");

    assert!(bound < refusal, "{operate}");
    assert_absent(operate, "i32.and");
}

/// `predecessor(n)`, `n ∸ 1`, called on a number, or where `suffix` the bytes past the first of the bytes it is called on, whose count is that difference of their length, held in a word: past the `0` of a switch on `n` where `shown`, and as it comes otherwise.
fn predecessor(shown: bool, suffix: bool) -> curios_cps::Module {
    let mut module = curios_cps::Module::new();
    let predecessor = module.reserve_function();
    let returned = module.reserve_continuation();
    let n = module.add_value(Some("n".into()));
    let less = module.add_value(Some("less".into()));
    let bytes = suffix.then(|| module.add_value(Some("bytes".into())));
    let answer = |module: &mut curios_cps::Module, atom| {
        module.add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
            target: returned,
            args: vec![atom],
        }))
    };
    let done = match bytes {
        None => answer(&mut module, curios_cps::Atom::Value(less)),
        Some(bytes) => {
            let rest = module.add_value(Some("rest".into()));
            let done = answer(&mut module, curios_cps::Atom::Value(rest));
            module.add_node(curios_cps::Node::LetIntrinsic {
                result: rest,
                op: curios_cps::Intrinsic::BytesSlice,
                args: vec![
                    curios_cps::Atom::Value(bytes),
                    nat(1),
                    curios_cps::Atom::Value(less),
                ],
                next: done,
            })
        }
    };
    let take = module.add_node(curios_cps::Node::LetIntrinsic {
        result: less,
        op: curios_cps::Intrinsic::NatSub,
        args: vec![curios_cps::Atom::Value(n), nat(1)],
        next: done,
    });
    let body = match shown {
        false => take,
        true => {
            let zero = bytes.map_or(nat(0), curios_cps::Atom::Value);
            let zero = answer(&mut module, zero);
            let [zero, past] = [zero, take].map(|body| {
                module.add_continuation(curios_cps::Continuation {
                    lineage: None,
                    debug_name: None,
                    params: vec![],
                    body,
                    terminates: false,
                })
            });
            let to = |target| curios_cps::Edge {
                target,
                args: vec![],
            };
            let switch = module.add_node(curios_cps::Node::Switch {
                scrutinee: curios_cps::Atom::Value(n),
                cases: [(0, to(zero))].into(),
                default: Some(to(past)),
            });
            module.add_node(curios_cps::Node::LetCont {
                continuations: vec![zero, past],
                body: switch,
            })
        }
    };
    let (param, body, given) = match bytes {
        None => (n, body, nat(7)),
        Some(bytes) => {
            let body = module.add_node(curios_cps::Node::LetIntrinsic {
                result: n,
                op: curios_cps::Intrinsic::BytesLen,
                args: vec![curios_cps::Atom::Value(bytes)],
                next: body,
            });
            (bytes, body, bytes_lit(vec![1, 2, 3]))
        }
    };
    module.define_function(
        predecessor,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("predecessor".into()),
            params: vec![param],
            return_cont: returned,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );

    let main = module.reserve_function();
    let main_return = module.reserve_continuation();
    let resume = module.reserve_continuation();
    let ignored = module.add_value(None);
    let exit = module.add_node(halt_zero());
    module.define_continuation(
        resume,
        curios_cps::Continuation {
            lineage: None,
            debug_name: None,
            params: vec![ignored],
            body: exit,
            terminates: false,
        },
    );
    let call = module.add_node(curios_cps::Node::ApplyFun {
        callee: curios_cps::Callee::Known(predecessor),
        args: vec![given],
        return_to: resume,
    });
    let body = module.add_node(curios_cps::Node::LetCont {
        continuations: vec![resume],
        body: call,
    });
    let body = module.add_node(curios_cps::Node::LetFun {
        functions: vec![predecessor],
        body,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont: main_return,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);
    module
}

/// The arm past `0` takes a predecessor of a number above it, so the subtraction stands with no clamp, where one of a number nothing is known of keeps its own: a number, whose clamp reads the difference signed, and the length of a suffix, whose clamp compares its operands unsigned.
#[test]
fn a_predecessor_past_a_zero_has_no_clamp() {
    for (suffix, clamp) in [(false, "i32.gt_s"), (true, "i32.ge_u")] {
        let [shown, unknown] = [true, false].map(|shown| wat(&predecessor(shown, suffix)));
        let [shown, unknown] = [&shown, &unknown].map(|wat| func(wat, "$func/0$predecessor"));

        for needle in ["select", clamp] {
            assert_eq!(count(unknown, needle) - count(shown, needle), 1);
        }
        assert_contains(shown, "i32.sub");
    }
}

#[test]
fn nat_sub_is_monus_on_the_fast_path_and_nat_sub_past_it() {
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatSub,
        2,
        vec![],
    ));
    assert_contains(&wat, "i32.sub");
    assert_contains(&wat, "select");
    assert_contains(&wat, "call $nat/sub");
    assert_refuses_nothing(&wat);
}

#[test]
fn nat_mul_widens_to_i64_and_grows_past_the_i31() {
    // As for the sum: a product its operands bound below `2³⁰` rides a word, so these are a closure's parameters.
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatMul,
        2,
        vec![],
    ));
    assert_contains(&wat, "i64.mul");
    assert_contains(&wat, "call $big/of_i64");
    assert_contains(&wat, "call $big/mul");
    assert_refuses_nothing(&wat);
}

#[test]
fn nat_div_and_rem_are_unsigned_on_the_fast_path() {
    let div = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatDiv,
        2,
        vec![],
    ));
    assert_contains(&div, "i32.div_u");
    assert_contains(&div, "call $big/div");

    let rem = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatRem,
        2,
        vec![],
    ));
    assert_contains(&rem, "i32.rem_u");
    assert_contains(&rem, "call $big/rem");
}

// The quotient and the remainder of two i31s by a literal `2ᵏ` are the shift by `k` and the mask of the `k` low bits, and past the i31 the division's own helpers; a divisor of one is no shift, and is divided.
#[test]
fn a_division_and_a_remainder_by_a_power_of_two_are_a_shift_and_a_mask() {
    let div = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatDiv,
        1,
        vec![nat(16)],
    ));
    assert_contains(&div, "i32.const 4\n");
    assert_contains(&div, "i32.shr_u");
    assert_absent(&div, "i32.div_u");
    assert_contains(&div, "call $big/div");

    let rem = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatRem,
        1,
        vec![nat(16)],
    ));
    assert_contains(&rem, "i32.const 15\n");
    assert_absent(&rem, "i32.rem_u");
    assert_contains(&rem, "call $big/rem");

    let one = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatDiv,
        1,
        vec![nat(1)],
    ));
    assert_contains(&one, "i32.div_u");
}

// A small literal is its own word: an operation tests only the operand it knows nothing of, and over small literals alone it is its fast path and no more.
#[test]
fn a_small_literal_operand_is_a_word_no_test_reads() {
    let tested = |wat: &str| count(wat, "ref.test (ref i31)");
    let unknown = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatAdd,
        2,
        vec![],
    ));
    let beside = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatAdd,
        1,
        vec![nat(1)],
    ));
    assert_eq!(tested(&unknown) - tested(&beside), 1);

    let literals = wat(&intrinsic_main(
        curios_cps::Intrinsic::NatAdd,
        vec![nat(1), nat(2)],
    ));
    assert_contains(&literals, "i32.add");
    assert_absent(&literals, "call $big/add");
}

#[test]
fn nat_lt_compares_the_i31_signed_and_boxed_values_through_big_cmp() {
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatLt,
        2,
        vec![],
    ));
    assert_contains(&wat, "i32.lt_s");
    assert_contains(&wat, "call $big/cmp");
    assert_refuses_nothing(&wat);
}

// A power is `big/pow` at every size, its exponent crossing as a 64-bit count: the helper squares and multiplies through `big/mul`, and refuses only a count past every limb array.
#[test]
fn a_power_is_squared_and_multiplied_by_big_pow_under_a_wide_count() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::NatPow,
        vec![nat(3), nat(4)],
    ));
    assert_contains(&wat, "call $big/pow");
    assert_contains(&wat, "call $big/mul");
    assert_contains(&wat, "i64.shr_u");
    assert_eq!(
        refusals_besides_the_exit(&wat),
        count(&wat, "call $refuse/capacity")
    );
}

#[test]
fn nat_and_combines_i31s_as_words_and_boxed_values_in_twos_complement() {
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatAnd,
        2,
        vec![],
    ));
    assert_contains(&wat, "i32.and");
    assert_contains(&wat, "call $big/bitwise");
    assert_refuses_nothing(&wat);
}

#[test]
fn nat_to_flt_converts_an_i31_and_rounds_a_boxed_value() {
    let wat = wat(&intrinsic_over_unknown(
        curios_cps::Intrinsic::NatToFlt,
        1,
        vec![],
    ));
    assert_contains(&wat, "f64.convert_i32_s");
    assert_contains(&wat, "call $big/to_f64");
}

/// `Nat` and `Int` share one runtime form, so the conversion reads no value and calls no helper.
#[test]
fn nat_to_int_is_the_identity() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::NatToInt,
        vec![nat(7)],
    ));
    assert_absent(&wat, "call $big/add");
    assert_absent(&wat, "call $big/of_i64");
    assert_refuses_nothing(&wat);
}

/// A literal past the i31 is a boxed magnitude built from its limbs.
#[test]
fn a_nat_literal_past_the_i31_is_built_from_a_limb_segment() {
    let wat = wat(&intrinsic_main(
        curios_cps::Intrinsic::NatAdd,
        vec![nat(0x8000_0000), nat(1)],
    ));
    assert_contains(&wat, "array.new_data $words");
    assert_contains(&wat, "struct.new $big");
    assert_refuses_nothing(&wat);
}

// A literal count the word admits is a shift as it stands: the right shift clamps no count to its width, and the left shift tests none against it, so it holds its helper's call once.
#[test]
fn a_shift_by_a_literal_count_reads_the_count_as_it_stands() {
    let shifted = |operation, count: Option<u32>| {
        wat(&match count {
            Some(count) => intrinsic_over_unknown(operation, 1, vec![nat(count)]),
            None => intrinsic_over_unknown(operation, 2, vec![]),
        })
    };

    let (literal, unknown) = (
        shifted(curios_cps::Intrinsic::NatShr, Some(4)),
        shifted(curios_cps::Intrinsic::NatShr, None),
    );
    assert_contains(&literal, "i32.const 4\n");
    assert_eq!(count(&unknown, "select") - count(&literal, "select"), 1);

    let (literal, unknown) = (
        shifted(curios_cps::Intrinsic::NatShl, Some(4)),
        shifted(curios_cps::Intrinsic::NatShl, None),
    );
    assert_contains(&literal, "i64.shl");
    assert_eq!(
        count(&unknown, "call $big/shl") - count(&literal, "call $big/shl"),
        1
    );
}

/// A count past one word is handed to the shift as an `i64`, never through the position's saturating `big/word`. Both carriers share this path.
#[test]
fn a_boxed_shift_count_crosses_as_a_wide_count_in_both_carriers() {
    for operation in [
        curios_cps::Intrinsic::NatShl,
        curios_cps::Intrinsic::NatShr,
        curios_cps::Intrinsic::IntShl,
        curios_cps::Intrinsic::IntShr,
    ] {
        let count = curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::from(1u64 << 32)));
        let value = match operation {
            curios_cps::Intrinsic::IntShl | curios_cps::Intrinsic::IntShr => int(-1),
            _ => nat(1),
        };
        let mut module = curios_cps::Module::new();
        let result = module.add_value(Some("result".into()));
        // No exit-code conversion: every big/word call would belong to the shift's count.
        let end = module.add_node(curios_cps::Node::Unreachable);
        let body = module.add_node(curios_cps::Node::LetIntrinsic {
            result,
            op: operation,
            args: vec![value, count],
            next: end,
        });
        let return_cont = module.reserve_continuation();
        let main = module.add_function(curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        });
        module.set_entry(main);
        let wat = wat(&module);
        assert_contains(&wat, "call $big/count");
        assert_contains(&wat, "(param $count i64)");
        assert_absent(&wat, "call $big/word");
        if matches!(
            operation,
            curios_cps::Intrinsic::NatShl | curios_cps::Intrinsic::IntShl
        ) {
            assert_contains(&wat, "call $refuse/capacity");
        } else {
            assert_absent(&wat, "call $refuse/capacity");
        }
    }
}

/// A length held in a word is compared where it stands: it is held to `2³⁰` first, and the reference a helper takes is made of it on the other side alone, where it lies past the i31.
#[test]
fn a_length_in_a_register_is_boxed_for_a_helper_alone() {
    let mut module = curios_cps::Module::new();
    let main = module.reserve_function();
    let return_cont = module.reserve_continuation();
    let [bytes, length, byte, short] =
        ["bytes", "length", "byte", "short"].map(|name| module.add_value(Some(name.into())));
    let exit = module.add_node(halt(vec![curios_cps::Atom::Value(short)]));
    let value = curios_cps::Atom::Value;
    // The read asks for the length as a position, which is what has it held in a word.
    let read = [
        (
            short,
            curios_cps::Intrinsic::NatLt,
            vec![value(length), nat(3)],
        ),
        (
            byte,
            curios_cps::Intrinsic::BytesGet,
            vec![value(bytes), value(length)],
        ),
        (length, curios_cps::Intrinsic::BytesLen, vec![value(bytes)]),
    ]
    .into_iter()
    .fold(exit, |next, (result, op, args)| {
        module.add_node(curios_cps::Node::LetIntrinsic {
            result,
            op,
            args,
            next,
        })
    });
    let body = module.add_node(curios_cps::Node::LetValue {
        result: bytes,
        value: curios_cps::ValueExpr::Literal(curios_cps::Literal::Bytes(Binary::from_bytes(
            vec![1, 2, 3, 4],
        ))),
        next: read,
    });
    module.define_function(
        main,
        curios_cps::Function {
            lineage: None,
            debug_name: Some("main".into()),
            params: vec![],
            return_cont,
            body,
            droppable: curios_cps::Droppable::Never,
            terminates: false,
        },
    );
    module.set_entry(main);

    let wat = wat(&module);
    let (_, compared) = wat
        .split_once("i32.const 1073741824")
        .expect("the length is held to the i31's bound");
    let (small, past) = compared.split_once("else").expect("and split on it");
    assert_contains(small, "i32.lt_s");
    assert_absent(small, "call $big/of_u64");
    assert_contains(past, "call $big/of_u64");
    assert_eq!(count(&wat, "call $big/of_u64"), 1);
}
