//! What a report lists of the module of a type.

use {
    crate::{context::test_support::*, *},
    curios_common::Qualifier,
    curios_core::Global,
    curios_surface::InModule,
    std::rc::Rc,
};

fn name(path: &str) -> Global {
    Global::Authored(Qualifier::from([path]))
}

/// Set a reader of `context` whose driver says that `beside` alone stands in the module of any type.
fn set_reader_of(context: &mut Context, beside: &'static str) {
    context.set_reader(
        Box::new(|_, _, _| true),
        Box::new(move |_| InModule {
            scope: vec![name(beside)],
            own: Vec::new(),
        }),
    );
}

/// The module of a type is listed once: a second question is answered by the list the first one made. A reader set again is asked again.
#[test]
fn what_stands_in_the_module_of_a_type_is_listed_once() {
    let mut context = context();
    let held = name("Held");

    set_reader_of(&mut context, "first");
    let listed = context.in_module_of(&held);
    assert_eq!(listed.scope, [name("first")]);
    assert!(Rc::ptr_eq(&listed, &context.in_module_of(&held)));

    set_reader_of(&mut context, "second");
    assert_eq!(context.in_module_of(&held).scope, [name("second")]);
}
