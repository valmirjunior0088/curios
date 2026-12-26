use {
    crate::{test_support::*, *},
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    curios_num::{Binary, Integer, Natural, Rounding, test_support::*},
    std::{collections::BTreeSet, sync::Arc},
};

#[test]
fn constants_intern_by_exact_bitwise_identity() {
    let mut module = Module::new();
    let a = module.intern_constant(Constant::Nat(Natural::from(7u32)));
    let b = module.intern_constant(Constant::Nat(Natural::from(7u32)));
    assert_eq!(a, b);
    assert_ne!(
        a,
        module.intern_constant(Constant::Nat(Natural::from(8u32)))
    );
    assert_ne!(
        module.intern_constant(Constant::Nat(Natural::from(0u32))),
        module.intern_constant(Constant::Int(Integer::from(0))),
        "shapes are distinct even at equal bits"
    );
    assert_eq!(module.constants().len(), 4);
}

/// A row is one by its name, at the one signature its declaration has: the same row met again is the row present, and one that states another is a defect, never the first linked in silence for the second.
#[test]
#[should_panic(expected = "the row `/f` is stated at two signatures")]
fn a_row_met_at_another_signature_is_a_defect() {
    let row = |operand| {
        Arc::new(ForeignFunction {
            name: "/f".to_string(),
            signature: WireSignature {
                params: vec![operand],
                returns: WireReturn::Answers(WireResults::none()),
            },
        })
    };
    let mut module = Module::new();
    let present = module.intern_foreign(row(WireType::Nat));
    assert_eq!(module.intern_foreign(row(WireType::Nat)), present);

    module.intern_foreign(row(WireType::Bytes));
}

#[test]
fn float_constants_intern_by_bit_pattern() {
    let mut module = Module::new();
    let positive = module.intern_constant(Constant::Flt(floating(0.0)));
    let negative = module.intern_constant(Constant::Flt(floating(-0.0)));
    assert_ne!(positive, negative, "signed zeros are distinct constants");
    let nan = module.intern_constant(Constant::Flt(floating(f64::NAN)));
    assert_eq!(
        nan,
        module.intern_constant(Constant::Flt(floating(f64::NAN))),
        "an identical NaN bit pattern shares one identity"
    );
}

#[test]
fn binary_constants_intern_by_their_contents_across_windows() {
    let mut module = Module::new();
    let direct = Binary::from_bytes(vec![1, 0, 1]);
    let framed = Binary::from_bytes(vec![0, 1, 0, 1, 1])
        .window(1, 3)
        .unwrap();
    let a = module.intern_constant(Constant::Bytes(direct));
    let b = module.intern_constant(Constant::Bytes(framed));
    assert_eq!(a, b, "equal contents share one identity");
}

#[test]
fn a_hand_built_module_round_trips_through_its_accessors() {
    let mut module = Module::new();

    // let one = 1; let doubled = NatAdd(one, one); return doubled
    let one = module.intern_constant(Constant::Nat(Natural::from(1u32)));
    let bound = module.add_value(Some("one".into()));
    let alias = module.add_statement(Statement::Let {
        result: bound,
        rhs: Rhs::Alias(Atom::Constant(one)),
    });
    let doubled = module.add_value(Some("doubled".into()));
    let add = module.add_statement(Statement::Let {
        result: doubled,
        rhs: Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![Atom::Value(bound), Atom::Value(bound)],
        },
    });
    module.push_item(alias);
    let entry = module.add_block(Block {
        statements: vec![add],
        terminator: Terminator::Return(Atom::Value(doubled)),
    });
    module.set_entry(entry);

    assert_eq!(module.items(), &[alias]);
    assert_eq!(module.entry(), Some(entry));
    let statement = module.statement(add).unwrap();
    let Statement::Let { result, .. } = statement else {
        panic!("expected a let statement");
    };
    assert_eq!(*result, doubled);
    assert_eq!(
        module.value(bound).unwrap().debug_name.as_deref(),
        Some("one")
    );
}

#[test]
fn functions_reserve_before_they_define() {
    let mut module = Module::new();
    let function = module.reserve_function();
    assert!(module.function(function).is_none(), "reserved, not defined");

    // fn self(n) = self(n) — the body references the reserved identity.
    let n = module.add_value(Some("n".into()));
    let result = module.add_value(None);
    let call = module.add_statement(Statement::Let {
        result,
        rhs: Rhs::Apply {
            callee: Atom::Function(function),
            arguments: vec![Atom::Value(n)],
        },
    });
    let body = module.add_block(Block {
        statements: vec![call],
        terminator: Terminator::Return(Atom::Value(result)),
    });
    module.define_function(
        function,
        Function {
            lineage: None,
            debug_name: Some("self".into()),
            params: vec![n],
            body,
            role: Role::Evaluation,
            total: false,
        },
    );
    assert_eq!(module.function(function).unwrap().params, vec![n]);
}

#[test]
fn constructors_register_in_discriminant_order() {
    let mut module = Module::new();
    let family = module.add_family(Some("Shape".into()));
    let circle =
        module.add_constructor(family, Some("circle".into()), vec![named_opaque("radius")]);
    let square = module.add_constructor(family, Some("square".into()), vec![named_opaque("side")]);
    assert_eq!(
        module.family(family).unwrap().constructors,
        vec![circle, square]
    );
    assert_eq!(module.constructor(square).unwrap().family, family);
    assert_eq!(module.constructor(circle).unwrap().width(), 1);
}

#[test]
fn identities_mint_monotonically_per_arena() {
    let mut module = Module::new();
    let first = module.add_value(None);
    let second = module.add_value(None);
    assert_eq!(first.index(), 0);
    assert_eq!(second.index(), 1);
    let statement = module.add_statement(Statement::Let {
        result: first,
        rhs: Rhs::Alias(Atom::Value(second)),
    });
    assert_eq!(statement.index(), 0, "arenas mint independently");
}

#[test]
fn operation_arities_are_exact() {
    assert_eq!(Operation::NatAdd.arity(), 2);
    assert_eq!(Operation::FltSqrt(Rounding::TiesToEven).arity(), 1);
    assert_eq!(SequenceOp::BytesSlice.arity(), SequenceArity::Exactly(3));
    assert_eq!(SequenceOp::ListConcat.arity(), SequenceArity::AnyCount);
    assert_eq!(CellOperation::Fill.arity(), 2);
    assert_eq!(Intrinsic::ListMap.arity(), 2);
}

/// A rewrite that hands a stated binding a producer naming its own carrier drops the statement; one that hands it an alias keeps it.
#[test]
fn a_rewritten_binding_states_a_carrier_only_while_its_producer_names_none() {
    let mut module = Module::new();
    let one = Atom::Constant(module.intern_constant(Constant::Flt(floating(1.0))));
    let stated = |module: &mut Module| {
        let result = module.add_value_def(ValueDef {
            debug_name: None,
            shape: Some(BinderShape::Flt),
        });
        let statement = module.add_statement(Statement::Let {
            result,
            rhs: Rhs::Apply {
                callee: one,
                arguments: Vec::new(),
            },
        });
        (result, statement)
    };

    let (folded, statement) = stated(&mut module);
    module.set_statement(
        statement,
        Statement::Let {
            result: folded,
            rhs: Rhs::Operation {
                operation: Operation::FltAdd(Rounding::TiesToEven),
                operands: vec![one, one],
            },
        },
    );
    let (aliased, statement) = stated(&mut module);
    module.set_statement(
        statement,
        Statement::Let {
            result: aliased,
            rhs: Rhs::Alias(one),
        },
    );

    let shape = |value| module.value(value).and_then(|definition| definition.shape);
    assert_eq!(shape(folded), None, "the operation names the carrier now");
    assert_eq!(shape(aliased), Some(BinderShape::Flt));
}

#[test]
#[should_panic(expected = "~v0 has no place in the module it is written into")]
fn compacting_a_module_that_names_a_value_it_dropped_stops() {
    let mut module = Module::new();
    let dropped = module.add_value(None);
    let kept = module.add_value(None);
    let alias = module.add_statement(Statement::Let {
        result: kept,
        rhs: Rhs::Alias(Atom::Value(dropped)),
    });
    module.push_item(alias);
    module.retain_values(&BTreeSet::from([kept]));

    module.compact();
}
