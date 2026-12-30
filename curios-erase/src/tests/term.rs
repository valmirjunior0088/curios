//! How terms erase: scalars in evaluation order, carriers in their shapes, items in module order, functions with a parameter a binder and no captures, recursive groups, and the same erasure every time.

use {
    crate::eraser::test_support::*,
    crate::test_support::*,
    crate::{Error, Noting},
    curios_abi::{WireLeaf, WireResults, WireReturn, WireSignature, WireType},
    curios_cert::Certifier,
    curios_common::{Authored, Lineage, Plicity},
    curios_core::{Build, DEFAULT_BUDGET},
};

#[test]
fn a_scalar_expression_erases_in_evaluation_order() {
    let x_binder = fresh(Some("x"));
    // let x = 2; x + 3
    let body = curios_core::Term::let_(
        &x_binder,
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(2),
        curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
            curios_core::Term::free_var(&x_binder),
            nat_lit(3),
        )),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0 = Operation NatAdd [Nat(2), Nat(3)]
  Return ~v0
"
    );
}

#[test]
fn bool_and_byte_keep_their_shapes() {
    let b = fresh(Some("b"));
    // The proof of the narrowing's bound, that `7 < 256` is `true`, as an operation states one: for any family of propositions over `Bool`, its value at the decision from its value at `true`.
    let (any, family, value) = (fresh(None), fresh(Some("family")), fresh(Some("value")));
    let known = curios_core::Term::func(
        [
            (
                family,
                curios_core::Term::func_type(
                    [(
                        any,
                        curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType),
                    )],
                    curios_core::Term::prop(),
                ),
            ),
            (
                value,
                curios_core::Term::apply(
                    curios_core::Term::free_var(&family),
                    [curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(
                        true,
                    ))],
                ),
            ),
        ],
        curios_core::Term::free_var(&value),
    );
    let natural = |value: usize| {
        curios_core::Term::intrinsic(curios_core::Intrinsic::Nat(curios_core::Nat::new(value)))
    };
    // Bool stays Bool-shaped and Byte stays Byte-shaped: the comparison answers a boolean and the narrowing a byte, and the naturals are the literals the program compares and narrows.
    let body = curios_core::Term::let_(
        &b,
        curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType),
        curios_core::Term::intrinsic(curios_core::Intrinsic::nat_eql(natural(1), natural(2))),
        // Erasure drops the narrowing's bound, which is the half this asserts.
        curios_core::Term::intrinsic(curios_core::Intrinsic::nat_to_byte(natural(7), known)),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::ByteType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0$b = Operation NatEql [Nat(1), Nat(2)]
  Let ~v1 = Operation NatToByte [Nat(7)]
  Return ~v1
"
    );
}

#[test]
fn a_nat_spine_over_a_variable_erases_to_one_addition() {
    let items = vec![definition(
        "x",
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(5),
    )];
    let body = curios_core::Term::intrinsic(curios_core::Intrinsic::Nat(curios_core::Nat::Succ(
        3u32.into(),
        reference("x"),
    )));
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0 = Operation NatAdd [Nat(3), Nat(5)]
  Return ~v0
"
    );
}

/// Erasure takes a unit's declarations as they are stored, every item after the items it reaches: `a` is written before the `b` it names, and the order a module is stored in puts `b` first.
#[test]
fn items_erase_in_the_order_the_module_stores_them() {
    let items = vec![
        definition(
            "a",
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                reference("b"),
                nat_lit(1),
            )),
        ),
        definition(
            "b",
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            nat_lit(2),
        ),
    ];
    let mut program = module(items, reference("a"));
    program.declarations = program.declarations.ordered();
    let erased = erase(
        &program,
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Let ~v0$/a = Operation NatAdd [Nat(2), Nat(1)]
entry
  Return ~v0$/a
"
    );
}

#[test]
fn an_exit_seals_the_thunk_that_describes_it() {
    let dead = fresh(Some("dead"));
    let (wanted, code) = (fresh(None), fresh(None));
    let unit = curios_core::Term::tuple_type_unit;
    let exit = foreign(
        "exit",
        vec![
            (
                Plicity::Implicit,
                wanted,
                curios_core::Term::type_at(curios_core::Level::zero()),
            ),
            (
                Plicity::Explicit,
                code,
                scalar(curios_core::Intrinsic::ByteType),
            ),
        ],
        curios_core::Term::free_var(&wanted),
    );
    // let dead = exit(3); 7, `exit` a declaration whose call does not return — the trailing computation is *not* dead, and that is the point. `exit` answers an `Io`, so binding it builds a description and performs nothing; the entry goes on to answer 7.
    let body = curios_core::Term::let_(
        &dead,
        curios_core::Term::intrinsic(curios_core::Intrinsic::io_type(unit())),
        curios_core::Term::apply_marked(
            reference("exit"),
            [
                (Plicity::Implicit, unit()),
                (Plicity::Explicit, scalar(curios_core::Intrinsic::Byte(3))),
            ],
        ),
        nat_lit(7),
    );
    let erased = erase(
        &module(vec![exit], body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Functions
    function ~f0$/exit(~v0, ~v1)
      Functions
        function ~f1$io//exit()
          Halt ~x0 [~v1]
      Return ~f1$io//exit
entry
  Let ~v2$dead = Apply ~f0$/exit [Unit, Byte(3)]
  Return Nat(7)
"
    );
}

/// The `foreign` declaration `/name` whose call takes `operands` and answers `answer`.
fn foreign(
    name: &str,
    operands: Vec<(Plicity, curios_core::Free, curios_core::Term)>,
    answer: curios_core::Term,
) -> curios_core::Item {
    curios_core::Item::Foreign(Box::new(curios_core::Foreign {
        name: nominal(name),
        universe_context: curios_core::UniverseContext::empty(),
        signature: curios_core::Telescope::build_marked(operands, answer),
    }))
}

fn scalar(intrinsic: curios_core::Intrinsic) -> curios_core::Term {
    curios_core::Term::intrinsic(intrinsic)
}

/// Erase the program that hands back `/f`, declared a `foreign` over the type names `/Count` and `/Counts`, whose call takes `operands` and answers `answer`.
fn erase_declared(
    operands: Vec<(Plicity, curios_core::Free, curios_core::Term)>,
    answer: curios_core::Term,
) -> Result<curios_anf::Module, Error> {
    let nat = || scalar(curios_core::Intrinsic::NatType);
    let named = |name: &str, body| definition(name, curios_core::Term::type_ground(), body);
    let declared = foreign("f", operands, answer);
    let type_ = declared.foreign().expect("a `foreign`").type_();

    try_erase(
        &module(
            vec![
                named("Count", nat()),
                named("Counts", scalar(curios_core::Intrinsic::ListType(nat()))),
                declared,
            ],
            reference("f"),
        ),
        type_,
    )
}

/// The row a call calls is the one its declaration's type is: the wire type of each operand and result, read through a name that stands for it, none for the unit type, the fields of a record that labels two, and no return where the call answers the type it is wanted at.
#[test]
fn the_row_a_call_calls_is_read_off_the_type_of_its_declaration() {
    let explicit = |type_| (Plicity::Explicit, fresh(None), type_);
    let bytes = || scalar(curios_core::Intrinsic::BytesType);
    let wanted = fresh(None);
    let rows = [
        (
            (Vec::new(), curios_core::Term::tuple_type_unit()),
            (Vec::new(), WireReturn::Answers(WireResults::none())),
        ),
        (
            (
                vec![explicit(reference("Count")), explicit(bytes())],
                reference("Counts"),
            ),
            (
                vec![WireType::Nat, WireType::Bytes],
                WireReturn::Answers(WireResults::single(WireType::List(WireLeaf::Nat))),
            ),
        ),
        (
            (
                vec![explicit(scalar(curios_core::Intrinsic::ListType(
                    reference("Count"),
                )))],
                curios_core::Term::tuple_type([
                    (fresh(Some("status")), reference("Count")),
                    (fresh(Some("bytes")), bytes()),
                ]),
            ),
            (
                vec![WireType::List(WireLeaf::Nat)],
                WireReturn::Answers(WireResults::record(
                    ("status".to_string(), WireType::Nat),
                    ("bytes".to_string(), WireType::Bytes),
                    Vec::new(),
                )),
            ),
        ),
        (
            (
                vec![
                    (
                        Plicity::Implicit,
                        wanted,
                        curios_core::Term::type_at(curios_core::Level::zero()),
                    ),
                    explicit(bytes()),
                ],
                curios_core::Term::free_var(&wanted),
            ),
            (vec![WireType::Bytes], WireReturn::Never),
        ),
    ];

    for ((operands, answer), (params, returns)) in rows {
        let erased = erase_declared(operands, answer).expect("each type is a wire type");
        let [row] = erased.foreigns() else {
            panic!("one row: {:?}", erased.foreigns());
        };

        assert_eq!(row.name(), "/f");
        assert_eq!(*row.signature(), WireSignature { params, returns });
    }
}

/// A type the wire has no word for crosses as nothing, so a declaration over one is refused where the function that calls it is built, naming the type: a list of lists, a type, a record that labels one field, one that labels none and one that labels two alike.
#[test]
fn a_type_that_does_not_cross_is_refused_where_its_call_is_built() {
    let nat = || scalar(curios_core::Intrinsic::NatType);
    let refused = [
        scalar(curios_core::Intrinsic::ListType(reference("Counts"))),
        curios_core::Term::tuple_type([(fresh(Some("only")), nat())]),
        curios_core::Term::tuple_type([(fresh(None), nat()), (fresh(None), nat())]),
        curios_core::Term::tuple_type([(fresh(Some("a")), nat()), (fresh(Some("a")), nat())]),
    ];

    for type_ in refused {
        let error = erase_declared(Vec::new(), type_.clone()).expect_err("no word writes it");

        assert!(
            matches!(&error, Error::Unworded { type_: at, .. } if **at == type_),
            "{error:?}"
        );
    }

    let taken = (
        Plicity::Explicit,
        fresh(None),
        curios_core::Term::type_at(curios_core::Level::zero()),
    );
    let error = erase_declared(vec![taken], nat()).expect_err("a type does not cross");
    assert!(matches!(error, Error::Unworded { .. }), "{error:?}");
}

#[test]
fn sequences_transcribe_without_carrier_choices() {
    let list = fresh(Some("list"));
    let body = curios_core::Term::let_(
        &list,
        curios_core::Term::intrinsic(curios_core::Intrinsic::ListType(
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        )),
        curios_core::Term::intrinsic(curios_core::Intrinsic::List {
            element: curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            items: vec![nat_lit(1), nat_lit(2)].into(),
        }),
        curios_core::Term::intrinsic(curios_core::Intrinsic::ListLen {
            element: curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            list: curios_core::Term::free_var(&list),
        }),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0$list = Sequence ListBuild [Nat(1), Nat(2)]
  Let ~v1 = Sequence ListLen [~v0$list]
  Return ~v1
"
    );
}

#[test]
fn erasure_is_deterministic() {
    let x = fresh(Some("x"));
    // Both runs erase the *same* term, each through a reader made for it, so any difference would be erasure's own, not a difference in the binders handed to it.
    let build = || {
        let body = curios_core::Term::let_(
            &x,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            nat_lit(2),
            curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                curios_core::Term::free_var(&x),
                nat_lit(3),
            )),
        );
        let erased = erase(
            &module(Vec::new(), body),
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        );
        curios_anf::test_support::shape(&erased)
    };
    assert_eq!(build(), build());
}

/// What an item's erasure hands on holds no binder it opened. A binder's identity counts the binders its context had minted before it, so two erasures of one unit would part on every binder they kept, and an item that read the erased form would hold an identity it mints again.
#[test]
fn an_erased_form_keeps_no_binder_its_erasure_opened() {
    let erased = |opened: usize| {
        let x = fresh(Some("x"));
        let y = fresh(Some("y"));
        let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
        // One constant: the module indexes its constants by hash, and two would print in an order of the table's own.
        let body = curios_core::Term::func(
            [(y, nat.clone())],
            curios_core::Term::let_(
                &x,
                nat.clone(),
                nat_lit(2),
                curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                    curios_core::Term::free_var(&x),
                    curios_core::Term::free_var(&y),
                )),
            ),
        );
        let unit = module(
            vec![definition(
                "bump",
                curios_core::Term::func_type([(y, nat.clone())], nat.clone()),
                body,
            )],
            nat_lit(0),
        )
        .declarations;

        let unit = unit;
        let judged = Judged::unit(&unit);
        let noting = Noting::over(judged.environment());
        Certifier::over(DEFAULT_BUDGET, &noting).read(|reader| {
            for _ in 0..opened {
                reader.fresh(None);
            }

            erase_through((reader, &noting), &judged).expect("the unit erases")
        })
    };
    let first = erased(0);
    let second = erased(8);

    assert_eq!(format!("{first:?}"), format!("{second:?}"));
}

#[test]
fn a_function_erases_with_a_parameter_for_each_binder_and_no_captures() {
    let type_param = fresh(Some("A"));
    let x = fresh(Some("x"));
    // (A : Type, x : A) => x — the type parameter is a parameter like the other, filled with the unit constant where a type is passed; the function stores no captures.
    let func_type = curios_core::Term::func_type(
        [
            (type_param, curios_core::Term::type_ground()),
            (x, curios_core::Term::free_var(&type_param)),
        ],
        curios_core::Term::free_var(&type_param),
    );
    let items = vec![definition(
        "id",
        func_type,
        curios_core::Term::func(
            [
                (type_param, curios_core::Term::type_ground()),
                (x, curios_core::Term::free_var(&type_param)),
            ],
            curios_core::Term::free_var(&x),
        ),
    )];
    let body = curios_core::Term::apply(
        reference("id"),
        [
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            nat_lit(4),
        ],
    );
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Functions
    function ~f0$/id(~v0$A, ~v1$x)
      Return ~v1$x
entry
  Let ~v2 = Apply ~f0$/id [Unit, Nat(4)]
  Return ~v2
"
    );
}

/// `f(x + 1)(x + 2)` computes `x + 1`, then `x + 2`, and then calls `f` and what it answers, one after the other: each argument in the order it is written, and nothing between the two calls.
#[test]
fn an_application_through_two_lists_computes_every_argument_and_then_calls() {
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let (f, x) = (fresh(Some("f")), fresh(Some("x")));
    let one = curios_core::Term::func_type([(fresh(None), nat.clone())], nat.clone());
    let two = curios_core::Term::func_type([(fresh(None), nat.clone())], one);
    let past = |n| {
        curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
            curios_core::Term::free_var(&x),
            nat_lit(n),
        ))
    };
    let parameters = [(f, two), (x, nat.clone())];
    let applied = curios_core::Term::apply(
        curios_core::Term::apply(curios_core::Term::free_var(&f), [past(1)]),
        [past(2)],
    );
    let erased = erase(
        &module(
            Vec::new(),
            curios_core::Term::func(parameters.clone(), applied),
        ),
        curios_core::Term::func_type(parameters, nat),
    );

    let order = bound(&erased)
        .map(|rhs| match rhs {
            curios_anf::Rhs::Operation { operands, .. } => format!("{:?}", operands[1]),
            curios_anf::Rhs::Apply { arguments, .. } => format!("a call of {}", arguments.len()),
            other => panic!("nothing else is bound: {other:?}"),
        })
        .collect::<Vec<_>>();
    assert_eq!(order.len(), 4, "{order:?}");
    assert_ne!(order[0], order[1], "the two arguments are told apart");
    assert_eq!(order[2..], ["a call of 1", "a call of 1"], "{order:?}");
}

#[test]
fn a_capturing_closure_stores_no_capture_list() {
    let x = fresh(Some("x"));
    let y_binder = fresh(Some("y"));
    // (y : Nat) => (x : Nat) => x + y — the inner closure references the outer parameter freely; analysis derives it, nothing is stored.
    let inner_type = curios_core::Term::func_type(
        [(
            x,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        )],
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    let outer_type = curios_core::Term::func_type(
        [(
            y_binder,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        )],
        inner_type,
    );
    let items = vec![definition(
        "make",
        outer_type,
        curios_core::Term::func(
            [(
                y_binder,
                curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            )],
            curios_core::Term::func(
                [(
                    x,
                    curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
                )],
                curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                    curios_core::Term::free_var(&x),
                    curios_core::Term::free_var(&y_binder),
                )),
            ),
        ),
    )];
    let expected = curios_core::Term::func_type(
        [(
            y_binder,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        )],
        curios_core::Term::func_type(
            [(
                x,
                curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            )],
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
    );
    let erased = erase(&module(items, reference("make")), expected);

    assert!(
        bound(&erased).any(|rhs| matches!(
            rhs,
            curios_anf::Rhs::Operation {
                operation: curios_anf::Operation::NatAdd,
                ..
            }
        )),
        "the inner body adds"
    );
    // The inner closure's capture of `y` is derived, never stored: the outer parameter is the inner function's one free value.
    let analysis = curios_anf::Analysis::analyze(&erased);
    let mut functions = erased.function_ids();
    let outer = functions.next().expect("the outer function");
    let inner = functions.next().expect("the inner function");
    let y = erased.function(outer).expect("live").params[0];
    assert_eq!(
        analysis
            .free_values(inner)
            .iter()
            .copied()
            .collect::<Vec<_>>(),
        vec![y]
    );
}

/// A declaration's functions are of its lineage, numbered in the order its text writes them, the outer before the inner; the entry's, which no path names, are of none.
#[test]
fn each_function_a_declaration_writes_carries_its_lineage_in_order() {
    let nat = || curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let x = fresh(Some("x"));
    let y = fresh(Some("y"));
    let z = fresh(Some("z"));
    // make = (y : Nat) => (x : Nat) => x + y; the entry is (z : Nat) => make(z)(z).
    let made = curios_core::Term::func_type([(x, nat())], nat());
    let items = vec![definition(
        "make",
        curios_core::Term::func_type([(y, nat())], made),
        curios_core::Term::func(
            [(y, nat())],
            curios_core::Term::func(
                [(x, nat())],
                curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                    curios_core::Term::free_var(&x),
                    curios_core::Term::free_var(&y),
                )),
            ),
        ),
    )];
    let entry = curios_core::Term::func(
        [(z, nat())],
        curios_core::Term::apply(
            curios_core::Term::apply(reference("make"), [curios_core::Term::free_var(&z)]),
            [curios_core::Term::free_var(&z)],
        ),
    );
    let erased = erase(
        &module(items, entry),
        curios_core::Term::func_type([(z, nat())], nat()),
    );

    let make = Authored::from(["make"]);
    let lineages = erased
        .function_ids()
        .map(|id| erased.function(id).expect("live").lineage)
        .collect::<Vec<_>>();
    assert_eq!(
        lineages,
        [
            Some(Lineage {
                declaration: make,
                function: 0,
            }),
            Some(Lineage {
                declaration: make,
                function: 1,
            }),
            None,
        ]
    );
}

#[test]
fn a_mixed_recursive_group_erases_to_a_rec_group() {
    let u = fresh(Some("u"));
    let produce = fresh(Some("produce"));
    let consume = fresh(Some("consume"));
    // rec { produce() = consume; consume = produce } — a dormant knot: the computed member's initializer references the function, and the function body references the computed member (dormant until applied).
    let produce_type = curios_core::Term::func_type(
        [(
            u,
            curios_core::Term::tuple_type(Vec::<(curios_core::Free, curios_core::Term)>::new()),
        )],
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    let member = |name: &str, body| curios_core::Definition {
        name: curios_core::Global::Authored(Authored::from([name])),
        kind: curios_core::DefinitionKind::Authored,
        universe_context: curios_core::UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: produce_type.clone(),
        body,
    };
    let items = vec![curios_core::Item::Rec(curios_core::RecItem::new(vec![
        (
            produce,
            member(
                "produce",
                curios_core::Term::func([(u, curios_core::Term::tuple_type_unit())], nat_lit(5)),
            ),
        ),
        (
            consume,
            member("consume", curios_core::Term::free_var(&produce)),
        ),
    ]))];
    let erased = erase(&module(items, reference("consume")), produce_type);
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Rec
    function ~f0$/produce(~v1$u)
      Return Nat(5)
    value ~v0$/consume
      Return ~f0$/produce
entry
  Return ~v0$/consume
"
    );
}

#[test]
fn top_level_recursive_items_erase_through_the_item_chain() {
    let x = fresh(Some("x"));
    let go = fresh(Some("go"));
    let func_type = curios_core::Term::func_type(
        [(
            x,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        )],
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    let recursion = curios_core::RecItem::new(vec![(
        go,
        curios_core::Definition {
            name: curios_core::Global::Authored(Authored::from(["go"])),
            kind: curios_core::DefinitionKind::Authored,
            universe_context: curios_core::UniverseContext::empty(),
            proof: false,
            value_sort: None,
            type_: func_type.clone(),
            body: curios_core::Term::func(
                [(
                    x,
                    curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
                )],
                curios_core::Term::apply(
                    curios_core::Term::free_var(&go),
                    [curios_core::Term::free_var(&x)],
                ),
            ),
        },
    )]);
    // It does not descend, so it states a value of its type, which is the certifier's to read and no part of what is erased.
    let base = curios_core::Term::func(
        [(
            x,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        )],
        nat_lit(0),
    );
    let items = vec![curios_core::Item::Rec(
        recursion.with_inhabitants(&[go], vec![stated(base)]),
    )];
    let body = curios_core::Term::apply(reference("go"), [nat_lit(1)]);
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Functions
    function ~f0$/go(~v0$x)
      Let ~v1 = Apply ~f0$/go [~v0$x]
      Return ~v1
entry
  Let ~v2 = Apply ~f0$/go [Nat(1)]
  Return ~v2
"
    );
}

/// Each member of a top-level recursive group is a declaration of its own, its functions minted for it across the two stretches the group is erased in: every member reserved first, then each body.
#[test]
fn each_member_of_a_recursive_item_carries_its_own_lineage() {
    let nat = || curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let (x, y, z) = (fresh(Some("x")), fresh(Some("y")), fresh(Some("z")));
    let (f, g, h) = (fresh(Some("f")), fresh(Some("g")), fresh(Some("h")));
    let func_type = || curios_core::Term::func_type([(x, nat())], nat());
    let member = |name: &str, body| curios_core::Definition {
        name: curios_core::Global::Authored(Authored::from([name])),
        kind: curios_core::DefinitionKind::Authored,
        universe_context: curios_core::UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: func_type(),
        body,
    };
    // rec { f = (x : Nat) => g(x); g = (z : Nat) => let h = (y : Nat) => y; h(z) }
    let calls_g = curios_core::Term::func(
        [(x, nat())],
        curios_core::Term::apply(
            curios_core::Term::free_var(&g),
            [curios_core::Term::free_var(&x)],
        ),
    );
    let applies_a_lambda = curios_core::Term::func(
        [(z, nat())],
        curios_core::Term::let_(
            &h,
            curios_core::Term::func_type([(y, nat())], nat()),
            curios_core::Term::func([(y, nat())], curios_core::Term::free_var(&y)),
            curios_core::Term::apply(
                curios_core::Term::free_var(&h),
                [curios_core::Term::free_var(&z)],
            ),
        ),
    );
    let items = vec![curios_core::Item::Rec(curios_core::RecItem::new(vec![
        (f, member("f", calls_g)),
        (g, member("g", applies_a_lambda)),
    ]))];
    let erased = erase(
        &module(
            items,
            curios_core::Term::apply(reference("f"), [nat_lit(1)]),
        ),
        nat(),
    );

    let of = |declaration: &str, function| {
        Some(Lineage {
            declaration: Authored::from([declaration]),
            function,
        })
    };
    let lineages = erased
        .function_ids()
        .map(|id| erased.function(id).expect("live").lineage)
        .collect::<Vec<_>>();
    assert_eq!(lineages, [of("f", 0), of("g", 0), of("g", 1)]);
}

/// A lambda applied in full is erased as the `let` it is, whatever its parameters are marked: each argument is bound at its parameter's domain, read off the lambda itself, so erasure holds no opinion on what a declaration may type a `use` parameter at.
#[test]
fn an_applied_lambda_with_a_witness_slot_erases() {
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let held = fresh(Some("held"));
    let x = fresh(Some("x"));
    let lambda = curios_core::Term::func_marked(
        [
            (Plicity::Witness, held, struct_type_of("Dict")),
            (Plicity::Explicit, x, nat.clone()),
        ],
        curios_core::Term::free_var(&x),
    );
    let call = curios_core::Term::apply_marked(
        lambda,
        [
            (
                Plicity::Witness,
                curios_core::Term::struct_at(
                    nominal("Dict"),
                    Vec::<curios_core::Level>::new(),
                    Vec::<curios_core::Term>::new(),
                    [nat_lit(1)],
                ),
            ),
            (Plicity::Explicit, nat_lit(3)),
        ],
    );
    let mut fixture = module(Vec::new(), call);
    fixture.declarations = curios_core::test_support::declaring(
        std::mem::take(&mut fixture.declarations),
        [],
        [(nominal("Dict"), newtype_struct("held", nat.clone()))],
        [],
    );

    let erased = erase(&fixture, nat);

    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Return Nat(3)
"
    );
}
