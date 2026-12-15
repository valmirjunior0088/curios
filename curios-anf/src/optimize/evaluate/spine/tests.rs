//! The minter's bounds: what a mint that is declined leaves of itself.

use {
    super::*,
    crate::{test_support::*, *},
    curios_num::Natural,
};

/// A mint declined for the size of its copy leaves the module as it was: the copy is weighed before the spine is written, so no statement of a spine nobody will read is stranded.
#[test]
fn a_mint_declined_for_its_size_writes_nothing() {
    let mut builder = Builder::new();
    let schema = builder.product(ProductSchema {
        debug_name: Some("Held".into()),
        fields: ProductFields::Declared(vec![named_opaque("first")]),
    });
    let target = builder.reserve_function();
    let x = builder.value(Some("x".into()));
    builder.open_block();
    let body = builder.seal_block(Terminator::Return(Atom::Value(x)));
    builder.define_function(target, Some("target".into()), vec![x], body);
    builder.item_functions(vec![target]);
    let zero = builder.constant(Constant::Nat(Natural::from(0u32)));
    builder.open_block();
    let entry = builder.seal_block(Terminator::Return(Atom::Constant(zero)));
    builder.set_entry(entry);
    let mut module = builder.finalize().expect("the fixture verifies");
    let statements = module.statements().len();
    let spine = Value::Product(
        schema,
        Rc::new(vec![Value::Nat(Rc::new(Natural::from(1u32)))]),
    );
    let mut minter = Minter {
        nodes: 0,
        ..Minter::new()
    };

    assert_eq!(minter.request(&mut module, target, 0, &spine), None);
    assert_eq!(module.statements().len(), statements, "{module}");
}
