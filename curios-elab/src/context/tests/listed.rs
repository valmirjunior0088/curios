//! What a report lists of the units in scope beside a type.

use {
    crate::{context::test_support::*, test_support::filed, *},
    curios_common::Qualifier,
    curios_core::{
        Build, Definition, DefinitionKind, Definitions, Global, Intrinsic, Item, Term, Totality,
        UniverseContext,
    },
    std::rc::Rc,
};

fn name(path: &str) -> Global {
    Global::Authored(Qualifier::from([path]))
}

fn natural(path: &str) -> Item {
    Item::Let(Box::new(Definition {
        name: name(path),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: Term::type_ground(),
        body: Term::intrinsic(Intrinsic::NatType),
    }))
}

/// Set a reader of `context` whose driver says that `beside` alone stands in the module any type gives its name to.
fn set_reader_of(context: &mut Context, beside: &'static str) {
    context.set_reader(
        Box::new(|_, _, _| true),
        Box::new(move |_| vec![name(beside)]),
    );
}

/// Both listings of a type are made once: a second question is answered by the list the first one made. A reader set again is asked again.
#[test]
fn what_stands_beside_a_type_is_listed_once() {
    let scope = Definitions {
        items: vec![natural("Held"), natural("other")].into(),
    };
    let classifications = filed(&["Held", "other"].map(|path| (name(path), Totality::Total)));
    let established = Established::over(&[(&scope, &[], &classifications)]).fixed(&[true]);
    let mut context = context();
    context.read_through(&established);
    let held = name("Held");

    set_reader_of(&mut context, "first");
    let declared = context.declared_beside(&held);
    assert_eq!(*declared, [name("other")]);
    assert!(Rc::ptr_eq(&declared, &context.declared_beside(&held)));
    let named = context.in_module_of(&held);
    assert_eq!(*named, [name("first")]);
    assert!(Rc::ptr_eq(&named, &context.in_module_of(&held)));

    set_reader_of(&mut context, "second");
    assert_eq!(*context.in_module_of(&held), [name("second")]);
}
