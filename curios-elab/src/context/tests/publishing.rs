//! What a declaration reads of another: the nodes of the compile's one table, whichever unit declares it.

use {
    crate::{context::test_support::*, *},
    curios_common::Qualifier,
    curios_core::{
        Atom, Build, Constructors, Definition, DefinitionKind, Definitions, Free, Global,
        InductDecl, InductParam, Intrinsic, Item, Nominal, Nominals, RecItem, Telescope, Term,
        UniverseContext,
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

/// A group of a type, `A`, and of two functions, `f` and `g`, of one type over it.
fn group() -> Item {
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

    Item::Rec(RecItem::new(vec![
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
    ]))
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
    let mut context = context();
    context.publish_adopted(&group(), &[]);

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

/// `Family` in the root, with one case, `case`, holding a natural.
fn family() -> Item {
    let payload = Telescope::build(
        vec![(
            Free::local(0, Some("held")),
            Term::intrinsic(Intrinsic::NatType),
        )],
        Vec::new(),
    );
    let declaration = InductDecl::new(
        UniverseContext::empty(),
        Telescope::build(
            Vec::<(Free, Term)>::new(),
            Telescope::build(Vec::<(Free, Term)>::new(), ()),
        ),
        Constructors::try_from(vec![(Atom::from("case"), InductParam::over(&[], payload))])
            .expect("one case has one tag"),
        Term::type_ground(),
        Qualifier::empty(),
        false,
    );

    Item::Nominal(Nominals::new(vec![(
        name("Family"),
        Nominal::Inductive(declaration),
    )]))
}

/// A unit in scope is read as the table's nodes, the compiler's own as any other: what its definition, its family's constructor and its group's member are read at is the node a declaration the unit publishes is read at, where the two spell one type, each built apart.
///
/// Mutation-checked: with the compiler's own units read where they stand, or the scope consed in a table apart from the context's, every pair is two nodes; with a made name left as its item makes it, the constructor's pair is, and with a member left as its group makes it, the member's.
#[test]
fn a_unit_in_scope_is_read_as_the_tables_nodes() {
    let plain = || {
        let nat = || Term::intrinsic(Intrinsic::NatType);

        Term::func_type([(Free::local(0, Some("n")), nat())], nat())
    };
    let constructor = Global::Authored(Qualifier::from(["Family", "case"]));
    let definition = |path, type_| Item::Let(Box::new(member(path, type_, Term::type_ground())));
    let scope = Definitions {
        items: vec![definition("plain", plain()), family(), group()].into(),
    };
    let classifications = Classifications::default();
    let established = Established::over(&[(&scope, &[], &classifications)]).fixed(&[true]);
    let mut context = context();
    context.read_through(&established);

    let made = family()
        .made(&constructor)
        .expect("the family makes its constructor");
    let Item::Rec(rec) = group() else {
        panic!("the group is one");
    };
    for (read, own, type_) in [
        (name("plain"), "own_plain", plain()),
        (constructor, "own_constructor", made.type_),
        (name("f"), "own_member", rec.member(1).0),
    ] {
        context.publish_adopted(&definition(own, type_), &[]);

        let identity = |name| {
            context
                .declared_type(name)
                .expect("a name is read")
                .identity()
        };
        assert_eq!(identity(&read), identity(&name(own)), "{own}");
    }
}
