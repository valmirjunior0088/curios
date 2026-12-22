//! The sort a type inhabits, remembered: what the table saves, and what ends it.

use {
    crate::*,
    curios_common::{Qualifier, test_support::*},
    curios_core::{
        Build, Definition, DefinitionKind, Free, Global, Intrinsic, Item, Level, Nat, Quality,
        Sort, Term, UniverseContext, Universes,
    },
};

/// A record of two fields at one type, `depth` deep: a graph of `depth + 1` nodes whose tree has `2^depth` fields.
fn doubled(base: Term, depth: u32) -> Term {
    (0..depth).fold(base, |type_, level| {
        let first = Free::local(2 * u64::from(level) + 100, None);
        let second = Free::local(2 * u64::from(level) + 101, None);

        Term::tuple_type([(first, type_.clone()), (second, type_)])
    })
}

/// A sort is remembered per type while the context stands as it did, so a record sixty levels deep whose two fields are one type each — a tree no walk per path finishes — is classified in the size of its graph, over a closed base and over a local alike.
#[test]
fn a_shared_type_is_classified_once_per_node() {
    let ground = Sort::type_at(Level::zero());
    let mut context = Context::with_default_budget(SYNTAX);
    let nat = Term::intrinsic(Intrinsic::NatType);
    assert_eq!(
        sort_of(&mut context, &doubled(nat, 60))
            .expect("classifies")
            .expect("reads a sort"),
        ground,
    );

    let hypothesis = Free::local(0, Some("A"));
    context.assume(&hypothesis, &Term::type_ground());
    assert_eq!(
        sort_of(&mut context, &doubled(Term::free_var(&hypothesis), 60))
            .expect("classifies")
            .expect("reads a sort"),
        ground,
    );
}

/// A remembered sort does not outlive the type its local stands at, on either side of the frame that re-types it: assuming a local is a stamped write, which empties the table at the next probe, and leaving a frame closes its binders and empties it there.
#[test]
fn a_remembered_sort_does_not_outlive_the_type_its_local_stands_at() {
    let mut context = Context::with_default_budget(SYNTAX);
    let hypothesis = Free::local(0, Some("h"));
    let type_ = Term::free_var(&hypothesis);

    context.assume(&hypothesis, &Term::type_ground());
    let before = sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");
    let shadowed = context.with_frame(|context| {
        context.assume(&hypothesis, &Term::prop());
        sort_of(context, &type_)
            .expect("classifies")
            .expect("reads a sort")
    });
    let after = sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");

    assert_eq!(before, Sort::type_at(Level::zero()));
    assert_eq!(shadowed, Sort::prop_at(Level::zero()));
    assert_eq!(after, Sort::type_at(Level::zero()));
}

/// Nor a definition landing. A fresh definition stamps nothing — it is the one ambient fact a pure run may read — and a type that was stuck on the name is classified again once the name unfolds.
#[test]
fn a_remembered_sort_does_not_outlive_a_definition_landing() {
    let mut context = Context::with_default_budget(SYNTAX);
    let proposition = Free::local(0, Some("P"));
    let alias = Free::local(1, Some("T"));
    context.assume(&proposition, &Term::prop());
    context.assume(&alias, &Term::type_ground());
    let type_ = Term::free_var(&alias);

    let stuck = sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");
    context.define(&alias, &Term::free_var(&proposition), None);
    let unfolded = sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");

    assert_eq!(stuck, Sort::type_at(Level::zero()));
    assert_eq!(unfolded, Sort::prop_at(Level::zero()));
}

/// A remembered sort lives as long as the budget does, as a reduct does: across a restore a type pays for its classification again, so a sort one declaration filed never spares the next the reduction it rests on.
#[test]
fn restoring_the_budget_forgets_a_remembered_sort() {
    let mut context = Context::with_default_budget(SYNTAX);
    let x = Free::local(0, Some("x"));
    let type_ = Term::apply(
        Term::func([(x, Term::type_ground())], Term::free_var(&x)),
        [Term::intrinsic(Intrinsic::NatType)],
    );

    sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");
    let first = context.consumed().units();
    sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");
    let second = context.consumed().units() - first;
    context.restore_budget();
    sort_of(&mut context, &type_)
        .expect("classifies")
        .expect("reads a sort");
    let after_boundary = context.consumed().units();

    assert!(first > 0, "classifying it reduces it");
    assert_eq!(second, 0);
    assert_eq!(after_boundary, first);
}

/// A type naming a binder its walk opened is read off the walk and never the table: the binder's type travels beside the walk, where no stamp sees it, so one name opened at two types by two walks is classified at each.
#[test]
fn a_type_naming_a_binder_its_walk_opened_is_not_remembered() {
    let mut context = Context::with_default_budget(SYNTAX);
    let binder = Free::local(0, Some("x"));
    let type_ = Term::free_var(&binder);
    let opened_at = |type_: Term| {
        let mut opened = Opened::default();
        opened.push(binder, type_);
        opened
    };

    let at_a_type = sort_of_in(&mut context, &mut opened_at(Term::type_ground()), &type_)
        .expect("classifies")
        .expect("reads a sort");
    let at_a_proposition = sort_of_in(&mut context, &mut opened_at(Term::prop()), &type_)
        .expect("classifies")
        .expect("reads a sort");

    assert_eq!(at_a_type, Sort::type_at(Level::zero()));
    assert_eq!(at_a_proposition, Sort::prop_at(Level::zero()));
}

/// An application of a declaration that lands in `Prop` is a proposition by that declaration, and nothing is run to learn it: the argument below is one no budget reduces, and the application is classified. A declaration into `Type` says less than its reduct, so the same argument under one is run, and refused.
///
/// The certifier's rule, held there by `curios-cert`'s `an_application_of_a_declaration_into_prop_is_a_proposition_unreduced`.
#[test]
fn an_application_of_a_declaration_into_prop_is_a_proposition_unreduced() {
    let mut context = Context::with_default_budget(SYNTAX);
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let proposition = Free::local(0, Some("P"));
    context.assume(&proposition, &Term::prop());

    let mut declare = |path: &str, sort: Term| {
        let declared = Global::Authored(Qualifier::from([path]));
        context.declare(
            &declared,
            &Term::func_type([(Free::local(80, Some("n")), nat_type.clone())], sort),
        );
        context.define_declaration(
            &declared,
            &Term::func(
                [(Free::local(81, Some("n")), nat_type.clone())],
                Term::free_var(&proposition),
            ),
            &DefinitionKind::Authored,
        );

        Term::instance(declared, Universes::default())
    };
    let into_prop = declare("F", Term::prop());
    let into_type = declare("G", Term::type_ground());

    let ten = || Term::intrinsic(Intrinsic::Nat(Nat::new(10usize)));
    let unaffordable = Term::intrinsic(Intrinsic::NatPow(
        ten(),
        Term::intrinsic(Intrinsic::NatPow(ten(), ten())),
    ));

    assert_eq!(
        sort_of(
            &mut context,
            &Term::apply(into_prop.clone(), [unaffordable.clone()])
        )
        .expect("classifies")
        .expect("reads a sort"),
        Sort::prop_at(Level::zero()),
    );
    assert!(
        sort_of(
            &mut context,
            &Term::apply(into_type.clone(), [unaffordable])
        )
        .is_err(),
        "the argument was not run",
    );
}

/// A neutral headed by an unsolved metavariable is classified by the type the metavariable was born at, which no solution changes: a family into `Prop`, applied, is a proposition before anything solves it. It is what makes the bound of a method read off a witness resolution has not answered a bound where it is inserted.
#[test]
fn an_application_of_an_unsolved_metavariable_is_classified_by_its_birth_type() {
    let mut context = Context::with_default_budget(SYNTAX);
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let three = Term::intrinsic(Intrinsic::Nat(Nat::new(3usize)));
    let into = |sort: Term| Term::func_type([(Free::local(0, Some("n")), nat_type.clone())], sort);

    let proposition = context.fresh_hole_metavar(into(Term::prop()), None);
    let family = context.fresh_hole_metavar(into(Term::type_ground()), None);

    assert_eq!(
        sort_of(&mut context, &Term::apply(proposition, [three.clone()]))
            .expect("classifies")
            .expect("reads a sort"),
        Sort::prop_at(Level::zero()),
    );
    assert_eq!(
        sort_of(&mut context, &Term::apply(family, [three]))
            .expect("classifies")
            .expect("reads a sort"),
        Sort::type_at(Level::zero()),
    );
}

/// An unsolved metavariable born at a sort is a type at that sort's level, and a former over it is sized by that level: what a list of an open element is handed to is bounded by the element's level through it. Read as zero, the list is small whatever its element comes to.
#[test]
fn an_unsolved_metavariable_is_classified_at_the_level_its_sort_states() {
    let mut context = Context::with_default_budget(SYNTAX);
    let one = Level::zero().succ().expect("one is a level");
    let element = context.fresh_hole_metavar(Term::sort_at(Quality::Type, one.clone()), None);

    assert_eq!(
        sort_of(&mut context, &element)
            .expect("classifies")
            .expect("reads a sort"),
        Sort::type_at(one.clone()),
    );
    assert_eq!(
        sort_of(&mut context, &Term::intrinsic(Intrinsic::ListType(element)))
            .expect("classifies")
            .expect("reads a sort"),
        Sort::type_at(one),
    );
}

/// No sort is made up for a type headed by a local whose type is not in hand, nor for a type built over one: the reader answers none, where it once answered `Type 0` and a function type took its level from that.
#[test]
fn a_type_headed_by_a_local_nothing_types_reads_no_sort() {
    let mut context = Context::with_default_budget(SYNTAX);
    let unknown = Free::local(0, Some("T"));
    let binder = Free::local(1, Some("x"));
    let bare = Term::free_var(&unknown);
    let over = Term::func_type(
        [(binder, bare.clone())],
        Term::intrinsic(Intrinsic::NatType),
    );

    assert_eq!(sort_of(&mut context, &bare).expect("classifies"), None);
    assert_eq!(sort_of(&mut context, &over).expect("classifies"), None);
}

/// A miss is taken for no proposition and is never remembered: the same type, asked once its local is in hand, is the proposition it is.
#[test]
fn a_miss_is_no_proposition_and_is_not_remembered() {
    let mut context = Context::with_default_budget(SYNTAX);
    let unknown = Free::local(0, Some("P"));
    let type_ = Term::free_var(&unknown);
    let asked = |context: &mut Context| {
        is_prop_under(
            context,
            &Binders::default(),
            &mut Opened::default(),
            &type_,
            SortReader::IsProp,
        )
        .expect("classifies")
    };

    let missed = asked(&mut context);
    context.assume(&unknown, &Term::prop());
    let read = asked(&mut context);

    assert!(!missed);
    assert!(read);
}

/// What a definition publishes as the sort of its value is a sort's own term, which the checker that read the value writes and nothing else does: a context handed one that is no sort stops on the invariant, where reading the type another way would answer for a record its publisher broke.
#[test]
#[should_panic(expected = "publishes a sort as the sort of its value")]
fn a_published_sort_that_is_no_sort_stops_the_reading() {
    let mut context = Context::with_default_budget(SYNTAX);
    let alias = Global::Authored(Qualifier::from(["Alias"]));
    let natural = || Term::intrinsic(Intrinsic::NatType);
    context.publish_adopted(
        &Item::Let(Box::new(Definition {
            name: alias,
            kind: DefinitionKind::Authored,
            universe_context: UniverseContext::empty(),
            proof: false,
            value_sort: Some(natural()),
            type_: Term::type_ground(),
            body: natural(),
        })),
        &[(alias, crate::test_support::total())],
    );

    let _ = sort_of(&mut context, &Term::instance(alias, Universes::default()));
}
