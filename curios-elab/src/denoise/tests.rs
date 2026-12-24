use {
    crate::*,
    curios_common::{Qualifier, test_support::*},
    curios_core::{
        Build, DefinitionKind, Free, Global, Intrinsic, Level, Nat, RecGroup, RecMember, Subterm,
        Term, UniverseContext, UniverseParam, Universes, instantiate_universes, looks,
        test_support::BuildMatch,
    },
    std::rc::Rc,
};

/// `base` under sixty levels that each sum the one below with itself: a tree past anything a walk per path finishes, and a graph of sixty-one nodes.
fn doubled(base: Term) -> Term {
    let mut term = base;
    for _ in 0..60 {
        term = Term::intrinsic(Intrinsic::nat_add(term.clone(), term));
    }
    term
}

/// A report's term is refolded once per node of its graph, not once per path, and stays a graph.
#[test]
fn a_shared_term_is_refolded_once_per_node() {
    let refolded = super::refold_with(
        &Rc::new(Vec::new()),
        &doubled(Term::free_var(&Free::local(0, Some("a")))),
    );

    let Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) = &*refolded else {
        panic!("the walk changed the root: {refolded:?}");
    };
    assert!(std::ptr::eq::<Subterm>(&**left, &**right));
}

/// A lambda applied where it stands is contracted for display, under a binder as at the root, and a lambda no argument reaches is left: `(c) => ((a, b) => a + b)(c, 1)` is shown as `(c) => c + 1`.
#[test]
fn an_applied_lambda_is_contracted_where_it_stands() {
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let a = Free::local(0, Some("a"));
    let b = Free::local(1, Some("b"));
    let c = Free::local(2, Some("c"));
    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));

    let sum = Term::func(
        [(a, nat()), (b, nat())],
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&a), Term::free_var(&b))),
    );
    let applied = Term::func(
        [(c, nat())],
        Term::apply(sum, [Term::free_var(&c), one.clone()]),
    );
    let shown = Term::func(
        [(c, nat())],
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&c), one)),
    );

    assert_eq!(super::contract_redexes(&applied), shown);
}

/// A contraction costs the graph it is handed: twice the levels are under three times the looks, however often a level names the one below. A second contraction finds nothing left to contract.
#[test]
fn a_contraction_costs_the_graph_it_is_handed() {
    type Level<'a> = &'a dyn Fn(Term) -> Term;

    let [v, n, t, x, a, b] = [(0, "v"), (1, "n"), (2, "t"), (3, "x"), (4, "a"), (5, "b")]
        .map(|(id, name)| Free::local(id, Some(name)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let call = |arguments: Vec<Term>| Term::apply(Term::free_var(&v), arguments);
    let held = || Term::func([(x, nat())], Term::free_var(&t));
    let twice = || call(vec![held(), held()]);
    let family = Global::Authored(Qualifier::from(["Box"]));

    let applied = |below: Term| Term::apply(Term::func([(t, nat())], twice()), [below]);
    let under_a_call = |below: Term| applied(call(vec![below]));
    let curried = |below: Term| {
        let zero = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));
        Term::apply(call(vec![below]), [zero])
    };
    let payload = |below: Term| {
        Term::induct_match(
            family,
            Term::variant(family, Vec::<Term>::new(), "box", [below]),
            nat(),
            [("box", vec![t], twice())],
        )
    };
    let handed_twice = |below: Term| {
        let both = call(vec![Term::free_var(&a), Term::free_var(&b)]);
        Term::apply(
            Term::func([(a, nat()), (b, nat())], both),
            [below.clone(), below],
        )
    };

    let rows: [(&str, Level<'_>, bool); 5] = [
        ("a redex in a redex's argument", &applied, true),
        ("a redex in a call a redex is handed", &under_a_call, true),
        ("a call in the head of a call", &curried, false),
        ("a redex in a constructor's payload", &payload, true),
        ("one node handed to a redex twice", &handed_twice, true),
    ];
    for (shape, level, holds_a_redex) in rows {
        let looked = |depth: usize| {
            let term = (0..depth).fold(Term::free_var(&n), |below, _| level(below));
            let before = looks();
            let contracted = super::contract_redexes(&term);
            let looked = looks() - before;
            assert_eq!(contracted != term, holds_a_redex, "{shape}");
            assert_eq!(super::contract_redexes(&contracted), contracted, "{shape}");

            looked
        };
        let (shallow, deep) = (looked(8), looked(16));

        assert!(
            deep < 3 * shallow,
            "{shape}: {shallow} looks at eight levels and {deep} at sixteen"
        );
    }
}

/// `rec spin(n: Nat): Nat = spin(n)`: a group of one member and no level, which two names may each be defined as.
fn spin(context: &mut Context) -> RecGroup {
    let spin = context.fresh(Some("spin"));
    let n = context.fresh(Some("n"));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    RecGroup::closing(vec![RecMember {
        label: spin,
        type_: Term::func_type([(n, nat())], nat()),
        body: Term::func(
            [(n, nat())],
            Term::apply(Term::free_var(&spin), [Term::free_var(&n)]),
        ),
    }])
    .stating(true)
}

/// A group two declarations define is named by the one reduction opened it from, in either order the two are defined: what a committed term calls it follows what its own declaration unfolded, and no order the unit's declarations were elaborated in.
#[test]
fn a_group_two_names_define_is_named_by_the_one_reduction_opened() {
    let name = |label: &str| Global::Authored(Qualifier::from([label]));

    for order in [["first", "second"], ["second", "first"]] {
        let mut context = Context::new(100_000, SYNTAX);
        let group = spin(&mut context);
        for label in order {
            context.define_declaring(
                &name(label),
                &group.member_type(0),
                &Term::rec_proj(group.clone(), 0),
                &DefinitionKind::Authored,
            );
        }

        assert!(
            context
                .value_at(&name("first"), &Universes::default())
                .is_some()
        );
        assert_eq!(
            super::named_members(&context, &Term::rec_proj(group, 0)),
            Term::instance(
                Global::Authored(Qualifier::from(["first"])),
                Universes::default()
            ),
            "defined in the order {order:?}",
        );
    }
}

/// `rec sized(A: Type u): Nat = sized(A)`, whose level only sizes the parameter, declared over that one level under the name it is called by: the name, and the group as the declaration states it.
fn sized(context: &mut Context) -> (Global, RecGroup) {
    let sized = context.fresh(Some("sized"));
    let a = context.fresh(Some("A"));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let domain = || Term::type_at(Level::param(UniverseParam(0)));
    let group = RecGroup::closing(vec![RecMember {
        label: sized,
        type_: Term::func_type([(a, domain())], nat()),
        body: Term::func(
            [(a, domain())],
            Term::apply(Term::free_var(&sized), [Term::free_var(&a)]),
        ),
    }])
    .stating(true);

    let name = Global::Authored(Qualifier::from(["sized"]));
    context.declare(&name, &group.member_type(0));
    context.set_universe_context(
        &name,
        UniverseContext {
            parameter_count: 1,
            quality_count: 0,
            constraints: Vec::new(),
        },
    );
    context.define_declaration(
        &name,
        &Term::rec_proj(group.clone(), 0),
        &DefinitionKind::Authored,
    );

    (name, group)
}

/// `group`'s first member as it stands at `universes`: what reduction leaves of a call that does not compute.
fn held_at(group: &RecGroup, universes: &Universes) -> Term {
    instantiate_universes(&Term::rec_proj(group.clone(), 0), universes)
        .expect("one level for the group's one parameter")
}

/// A group a term holds at an instance of its definition is spelled by its member's name at that instance: two calls of one definition apart in a level alone are two spellings, and neither is a copy of the group.
#[test]
fn a_member_of_a_group_held_at_an_instance_is_named_at_that_instance() {
    let mut context = Context::new(100_000, SYNTAX);
    let (name, group) = sized(&mut context);

    for level in [Level::constant(1), Level::constant(2)] {
        let universes = Universes::levels(vec![level]);
        // What reduction reads where it opens the name.
        assert!(context.value_at(&name, &universes).is_some());

        assert_eq!(
            super::named_members(&context, &held_at(&group, &universes)),
            Term::instance(name, universes)
        );
    }
}

/// A group a term holds at its definition's own parameters, as a declaration generalized over the same levels reads it, is spelled by its member's name at those parameters: the group is the one the definition states, and named at no instance, the name would stand short of its scheme.
#[test]
fn a_member_of_a_group_held_at_its_own_parameters_is_named_at_them() {
    let mut context = Context::new(100_000, SYNTAX);
    let (name, group) = sized(&mut context);
    let own = Universes::levels(vec![Level::param(UniverseParam(0))]);
    assert!(context.value_at(&name, &own).is_some());

    assert_eq!(
        super::named_members(&context, &held_at(&group, &own)),
        Term::instance(name, own)
    );
}

/// An instance no reader opened is named as one a reader did: the reduction table serves a reduct at another spelling's levels, so the group a term holds may stand at levels its definition was never read at, and it is known by what it is.
#[test]
fn a_member_of_an_instance_no_reader_opened_is_named_at_its_levels() {
    let mut context = Context::new(100_000, SYNTAX);
    let (name, group) = sized(&mut context);
    assert!(
        context
            .value_at(&name, &Universes::levels(vec![Level::constant(1)]))
            .is_some()
    );

    let asked = Universes::levels(vec![Level::constant(2)]);
    assert_eq!(
        super::named_members(&context, &held_at(&group, &asked)),
        Term::instance(name, asked)
    );
}

/// A group reduction opened from no name stands as it was, at an instance as at none: the name a term is spelled by is one its declaration unfolded.
#[test]
fn an_instance_of_a_group_no_name_opened_stands_as_it_was() {
    let mut context = Context::new(100_000, SYNTAX);
    let (_, group) = sized(&mut context);

    let held = held_at(&group, &Universes::levels(vec![Level::constant(1)]));
    assert_eq!(super::named_members(&context, &held), held);
}
