//! Fragments linked into programs: what an import stands for, what is interned, and what a fragment is held to through an interface.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_num::Natural,
};

fn nat(builder: &mut Builder, value: u32) -> Atom {
    Atom::Constant(builder.constant(Constant::Nat(Natural::from(value))))
}

/// A fragment defining `successor`, a function adding one to its argument, and the function's identity in it.
fn successor() -> (Module, FunctionId) {
    let mut builder = Builder::new();
    let function = builder.reserve_function();
    let n = builder.value(Some("n".into()));
    let one = nat(&mut builder, 1);
    builder.open_block();
    let sum = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![Atom::Value(n), one],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(sum)));
    builder.define_function(function, Some("successor".into()), vec![n], body);
    builder.item_functions(vec![function]);

    (
        builder.into_fragment().expect("the fragment verifies"),
        function,
    )
}

/// A fragment whose entry applies an imported function of one parameter, under `interface`, to `1`.
fn caller(interface: Interface) -> Module {
    let mut builder = Builder::new();
    let callee = builder.import_function(Some("successor".into()), 1, interface);
    let one = nat(&mut builder, 1);
    builder.open_block();
    let result = builder.let_value(
        Some("result".into()),
        Rhs::Apply {
            callee: Atom::Function(callee),
            arguments: vec![one],
        },
    );
    let entry = builder.seal_block(Terminator::Return(Atom::Value(result)));
    builder.set_entry(entry);

    builder.into_fragment().expect("the fragment verifies")
}

/// The same program built as one module, for a linked one to be held to.
fn whole() -> Module {
    let mut builder = Builder::new();
    let function = builder.reserve_function();
    let n = builder.value(Some("n".into()));
    let one = nat(&mut builder, 1);
    builder.open_block();
    let sum = builder.let_value(
        None,
        Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![Atom::Value(n), one],
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(sum)));
    builder.define_function(function, Some("successor".into()), vec![n], body);
    builder.item_functions(vec![function]);
    builder.open_block();
    let result = builder.let_value(
        Some("result".into()),
        Rhs::Apply {
            callee: Atom::Function(function),
            arguments: vec![one],
        },
    );
    let entry = builder.seal_block(Terminator::Return(Atom::Value(result)));
    builder.set_entry(entry);

    builder.finalize().expect("the program verifies")
}

#[test]
fn a_linked_program_is_the_program_built_as_one_module() {
    let (definition, function) = successor();
    let caller = caller(definition.interfaces([function])[&function].clone());

    let mut program = Module::new();
    let linked = program.link(&definition, &Resolution::default());
    program.link(
        &caller,
        &Resolution {
            functions: vec![linked.function(function)],
            ..Default::default()
        },
    );
    program.verify().expect("the linked program verifies");

    assert!(program.imports().is_empty());
    assert_eq!(shape(&program), shape(&whole()));
}

#[test]
fn a_fragment_with_imports_verifies_alone_and_is_no_program() {
    let caller = caller(Interface::default());

    assert_eq!(caller.imports().functions().len(), 1);
    assert!(matches!(
        caller.structure_fault(Entry::Required),
        Some(StructuralFault {
            rule: StructuralRule::UnresolvedImport,
            ..
        })
    ));
}

#[test]
fn a_constant_two_fragments_spell_is_one_in_the_program() {
    let (definition, function) = successor();
    let caller = caller(definition.interfaces([function])[&function].clone());

    let mut program = Module::new();
    let linked = program.link(&definition, &Resolution::default());
    program.link(
        &caller,
        &Resolution {
            functions: vec![linked.function(function)],
            ..Default::default()
        },
    );

    assert_eq!(program.constants().len(), 1);
}

/// A fragment constructing a pair over a schema of its own, bound as its one item.
fn pair() -> (Module, ProductId) {
    let mut builder = Builder::new();
    let schema = builder.product(ProductSchema {
        debug_name: Some("Pair".into()),
        fields: ProductFields::Declared(vec![Field::opaque(), Field::opaque()]),
    });
    let one = nat(&mut builder, 1);
    builder.item_value(
        None,
        Rhs::Product {
            schema,
            fields: vec![one, one],
        },
    );

    (
        builder.into_fragment().expect("the fragment verifies"),
        schema,
    )
}

#[test]
fn a_schema_is_registered_once_where_the_resolution_says_it_is_held() {
    let (first, schema) = pair();
    let (second, again) = pair();

    let mut program = Module::new();
    let linked = program.link(&first, &Resolution::default());
    program.link(
        &second,
        &Resolution {
            products: [(again, linked.product(schema))].into(),
            ..Default::default()
        },
    );
    assert_eq!(program.products().len(), 1);

    // Unresolved, the second fragment's schema is another: two structures of one shape are two schemas.
    let mut apart = Module::new();
    apart.link(&first, &Resolution::default());
    apart.link(&second, &Resolution::default());
    assert_eq!(apart.products().len(), 2);
}

/// A fragment holds of a family it imports the constructors it names, and each stands for the program's constructor at the position its import states.
#[test]
fn an_imported_constructor_stands_for_the_one_at_its_position() {
    let (declaring, family, _) = digits(5);
    let (using, imported) = digit(5, 3);
    assert_eq!(
        using
            .family(imported)
            .map(|family| family.constructors.len()),
        Some(1)
    );

    let mut program = Module::new();
    let declared = program.link(&declaring, &Resolution::default());
    program.link(
        &using,
        &Resolution {
            families: [(imported, declared.family(family))].into(),
            ..Default::default()
        },
    );

    let held = &program
        .family(declared.family(family))
        .expect("the family is the program's")
        .constructors;
    let item = *program.items().last().expect("the construction is an item");
    assert!(matches!(
        program.statement(item),
        Some(Statement::Let {
            rhs: Rhs::Construct { constructor, .. },
            ..
        }) if *constructor == held[3]
    ));
    assert_eq!(program.constructors().len(), 5);
}

#[test]
#[should_panic(expected = "an imported row is one the program holds")]
fn an_imported_row_the_program_does_not_hold_is_not_linked() {
    let (using, _) = digit(5, 3);
    Module::new().link(&using, &Resolution::default());
}

/// A module that imports rows holds a family no fragment declares at the count its readers state, with the constructors they name and no other, each read once at its position however many name it.
#[test]
fn a_row_no_fragment_declares_is_imported_at_what_its_readers_state() {
    let (third, imported) = digit(5, 3);
    let (first, also) = digit(5, 0);
    let (again, once_more) = digit(5, 3);
    let importing = Resolution {
        imports_rows: true,
        ..Default::default()
    };

    let mut module = Module::new();
    let family = module.link(&third, &importing).family(imported);
    for (fragment, held) in [(&first, also), (&again, once_more)] {
        module.link(
            fragment,
            &Resolution {
                families: [(held, family)].into(),
                imports_rows: true,
                ..Default::default()
            },
        );
    }

    let imports = module.imports();
    assert_eq!(
        imports.families().iter().collect::<Vec<_>>(),
        [(&family, &5)]
    );
    let mut positions = imports.constructors().values().copied().collect::<Vec<_>>();
    positions.sort_unstable();
    assert_eq!(positions, [0, 3]);
    assert_eq!(module.constructors().len(), 2);
    module
        .verify_fragment()
        .expect("a module that imports its rows is a fragment");
}

/// A fragment's imported product is the module's import at the width the fragment states, and lists no field.
#[test]
fn an_imported_product_is_imported_at_its_width() {
    let mut builder = Builder::new();
    let schema = builder.import_product(Some("Pair".into()), 2);
    let one = nat(&mut builder, 1);
    builder.item_value(
        None,
        Rhs::Product {
            schema,
            fields: vec![one, one],
        },
    );
    let fragment = builder.into_fragment().expect("the fragment verifies");

    let mut module = Module::new();
    let landed = module
        .link(
            &fragment,
            &Resolution {
                imports_rows: true,
                ..Default::default()
            },
        )
        .product(schema);

    assert_eq!(module.imports().products().get(&landed), Some(&2));
    assert_eq!(module.product_width(landed), Some(2));
    assert_eq!(
        module
            .product(landed)
            .map(|schema| schema.declared_fields().len()),
        Some(0)
    );
}

#[test]
fn a_fragments_rows_are_linked_without_its_items() {
    let (fragment, schema) = pair();

    let mut program = Module::new();
    let linked = program.link_rows(&fragment, &Resolution::default());

    assert_eq!(program.products().len(), 1);
    assert_eq!(linked.product(schema), ProductId(0));
    assert!(program.items().is_empty());
    assert!(program.constants().is_empty());
}

#[test]
fn an_imported_value_stands_for_the_atom_it_resolves_to() {
    let mut defining = Builder::new();
    let one = nat(&mut defining, 1);
    let bound = defining.item_value(
        Some("one".into()),
        Rhs::Operation {
            operation: Operation::NatAdd,
            operands: vec![one, one],
        },
    );
    let defining = defining.into_fragment().expect("the fragment verifies");

    let mut using = Builder::new();
    let imported = using.import_value(Some("one".into()));
    using.open_block();
    let entry = using.seal_block(Terminator::Return(Atom::Value(imported)));
    using.set_entry(entry);
    let using = using.into_fragment().expect("the fragment verifies");

    let mut program = Module::new();
    let linked = program.link(&defining, &Resolution::default());
    let resolved = linked.atom(Atom::Value(bound));
    program.link(
        &using,
        &Resolution {
            values: vec![resolved],
            ..Default::default()
        },
    );
    program.verify().expect("the linked program verifies");

    let entry = program.entry().expect("the program has an entry");
    let block = program.block(entry).expect("the entry is live");
    assert!(matches!(&block.terminator, Terminator::Return(atom) if *atom == resolved));
}

/// A fragment whose one item is a computed member initialized by applying an imported function of no parameter, under `interface`.
fn initialized_through(interface: Interface) -> Result<Module, VerifyError> {
    let mut builder = Builder::new();
    let callee = builder.import_function(Some("callee".into()), 0, interface);
    let member = builder.value(Some("member".into()));
    builder.open_block();
    let result = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(callee),
            arguments: Vec::new(),
        },
    );
    let init = builder.seal_block(Terminator::Return(Atom::Value(result)));
    let group = builder.rec_group(Vec::new(), vec![(member, init)]);
    builder.item_rec(group);

    builder.into_fragment()
}

#[test]
fn an_initializer_is_refused_for_the_effect_an_imported_callee_performs() {
    initialized_through(Interface::default()).expect("a callee that performs nothing is admitted");

    let refused = initialized_through(Interface {
        performs: true,
        applies: Vec::new(),
        answers: None,
    });
    assert!(matches!(
        refused,
        Err(VerifyError::InitializerPerformsEffect { .. })
    ));
}

/// A description is run by nothing it is handed to, so an initializer that hands an imported one to a function it was given performs nothing, where one that applies it does.
#[test]
fn an_initializer_hands_on_an_imported_description() {
    let mut builder = Builder::new();
    let description = builder.import_function(
        Some("description".into()),
        0,
        Interface {
            performs: true,
            applies: Vec::new(),
            answers: None,
        },
    );
    let pick = builder.reserve_function();
    let given = builder.value(Some("given".into()));
    let member = builder.value(Some("member".into()));

    builder.open_block();
    builder.open_block();
    let result = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(given),
            arguments: vec![Atom::Function(description)],
        },
    );
    let init = builder.seal_block(Terminator::Return(Atom::Value(result)));
    let group = builder.rec_group(Vec::new(), vec![(member, init)]);
    builder.let_rec(group);
    let body = builder.seal_block(Terminator::Return(Atom::Value(member)));
    builder.define_function(pick, Some("pick".into()), vec![given], body);
    builder.item_functions(vec![pick]);

    builder
        .into_fragment()
        .expect("a description handed on is not performed");
}

#[test]
fn a_function_that_applies_its_parameter_says_so_in_its_interface() {
    let mut builder = Builder::new();
    let function = builder.reserve_function();
    let callback = builder.value(Some("callback".into()));
    let ignored = builder.value(Some("ignored".into()));
    builder.open_block();
    let result = builder.let_value(
        None,
        Rhs::Apply {
            callee: Atom::Value(callback),
            arguments: Vec::new(),
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(result)));
    builder.define_function(function, Some("call".into()), vec![ignored, callback], body);
    builder.item_functions(vec![function]);
    let module = builder.into_fragment().expect("the fragment verifies");

    assert_eq!(
        module.interfaces([function])[&function],
        Interface {
            performs: false,
            applies: vec![1],
            answers: None,
        }
    );
}

// A constructor's own function answers its constructor on every call, which a fragment calling it reads through the interface it imports: the position within the family, `node` being its second constructor. A function returning what it is handed answers none.
#[test]
fn a_function_that_returns_a_construction_says_which_in_its_interface() {
    let mut builder = Builder::new();
    let family = builder.family(Some("Tree".into()));
    builder.constructor(family, Some("leaf".into()), Vec::new());
    let node = builder.constructor(family, Some("node".into()), Vec::new());
    let constructs = builder.reserve_function();
    builder.open_block();
    let built = builder.let_value(
        None,
        Rhs::Construct {
            constructor: node,
            fields: Vec::new(),
        },
    );
    let body = builder.seal_block(Terminator::Return(Atom::Value(built)));
    builder.define_function(constructs, Some("node".into()), Vec::new(), body);
    let passes = builder.reserve_function();
    let handed = builder.value(Some("handed".into()));
    builder.open_block();
    let body = builder.seal_block(Terminator::Return(Atom::Value(handed)));
    builder.define_function(passes, Some("pass".into()), vec![handed], body);
    builder.item_functions(vec![constructs, passes]);
    let module = builder.into_fragment().expect("the fragment verifies");

    let interfaces = module.interfaces([constructs, passes]);
    assert_eq!(interfaces[&constructs].answers, Some(1));
    assert_eq!(interfaces[&passes].answers, None);
}

#[test]
fn only_an_item_that_could_be_observable_computes() {
    let (definition, _) = successor();
    assert!(!definition.computes());

    let (constructed, _) = pair();
    assert!(!constructed.computes());

    let mut applying = Builder::new();
    let callee = applying.import_function(None, 0, Interface::default());
    applying.item_value(
        None,
        Rhs::Apply {
            callee: Atom::Function(callee),
            arguments: Vec::new(),
        },
    );
    let applying = applying.into_fragment().expect("the fragment verifies");
    assert!(applying.computes());
}
