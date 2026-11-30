//! What a declaration reads of one its unit published: the nodes of the one table the unit's declarations are published through.

use {
    crate::context::test_support::*,
    curios_common::Qualifier,
    curios_core::{
        Definition, DefinitionKind, Free, Global, Intrinsic, Item, RecItem, Term, UniverseContext,
    },
};

fn name(path: &str) -> Global {
    Global::Authored(Qualifier::from([path]))
}

fn member(path: &str, type_: Term, body: Term) -> Definition {
    Definition {
        name: name(path),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        island: Qualifier::empty(),
        proof: false,
        value_sort: None,
        type_,
        body,
    }
}

/// The identity of each term `term` holds.
fn children(term: &Term) -> Vec<usize> {
    let mut children = Vec::new();
    term.as_ref().any_child_term(&mut |child| {
        children.push(child.identity());
        false
    });

    children
}

/// A group's members are read as the table's nodes, as every other name is: `f` and `g`, each typed over the group's own `A`, are read at one type, and the `A` that type names is the projection `A` is read as. Opening a member's type builds anew what mentions the group, and a projection is made where it is asked for, so neither is the group's own node.
///
/// Mutation-checked: with a member's type bound as it is opened, the two types are two nodes; with its projection bound as it is made, the `A` the type names is another node than the one `A` is read as.
#[test]
fn a_groups_members_are_read_as_the_tables_nodes() {
    let (type_member, f, g) = (
        Free::local(0, Some("A")),
        Free::local(1, Some("f")),
        Free::local(2, Some("g")),
    );
    let argument = Free::local(3, Some("a"));
    let over = || {
        let carrier = Term::free_var(&type_member);

        Term::func_type([(argument, carrier.clone())], carrier)
    };
    let identity = || {
        Term::func(
            [(argument, Term::free_var(&type_member))],
            Term::free_var(&argument),
        )
    };
    let group = Item::Rec(RecItem::new(vec![
        (
            type_member,
            member(
                "A",
                Term::type_ground(),
                Term::intrinsic(Intrinsic::NatType),
            ),
        ),
        (f, member("f", over(), identity())),
        (g, member("g", over(), identity())),
    ]));

    let mut context = context();
    context.publish_adopted(&group, &[]);

    let type_of = |path| {
        context
            .declared_type(&name(path))
            .expect("a published member is declared")
            .clone()
    };
    let (f_type, g_type) = (type_of("f"), type_of("g"));
    let projection = context
        .declaration_term(&name("A"))
        .expect("a published member is defined");

    assert_eq!(f_type.identity(), g_type.identity());
    assert!(children(&f_type).contains(&projection.identity()));
}
