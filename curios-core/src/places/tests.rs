use {
    super::*,
    crate::{test_support::*, *},
    curios_common::Qualifier,
};

fn definition(name: &str) -> Definition {
    let global = Global::Authored(Qualifier::from([name]));

    Definition {
        name: global,
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        island: Qualifier::empty(),
        proof: false,
        value_sort: None,
        type_: Term::type_ground(),
        body: Term::instance(global, Universes::default()),
    }
}

fn definitions(items: Vec<Item>) -> Definitions {
    Definitions {
        items: items.into(),
    }
}

/// A name is held where its item sits, a group's member by its member.
#[test]
fn a_name_is_placed_at_the_item_and_the_member_that_declare_it() {
    let definitions = definitions(vec![
        Item::Let(Box::new(definition("first"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("even")),
            (fresh(None), definition("odd")),
        ])),
        Item::Rec(RecItem::new(vec![(fresh(None), definition("loop"))])),
    ]);
    let places = Places::of(&definitions);
    let place = |name: &str| places.place(&Global::Authored(Qualifier::from([name])));

    assert_eq!(place("first"), Some(Place::Let(LetAt(0))));
    assert_eq!(
        place("odd"),
        Some(Place::Member {
            group: GroupAt(1),
            member: 1
        }),
    );
    assert_eq!(
        place("loop"),
        Some(Place::Member {
            group: GroupAt(2),
            member: 0
        }),
    );
    assert_eq!(place("absent"), None);
}

/// A place states the kind of item it names, so the item table answers a definition at a definition's place and a group at a member's, and a group is found at the place its members are held at.
#[test]
fn a_place_reads_the_definition_or_the_group_its_item_is() {
    let name = |name: &str| Global::Authored(Qualifier::from([name]));
    let definitions = definitions(vec![
        Item::Let(Box::new(definition("first"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("even")),
            (fresh(None), definition("odd")),
        ])),
    ]);
    let places = Places::of(&definitions);

    let Some(Place::Let(at)) = places.place(&name("first")) else {
        panic!("a definition is held at a definition's place");
    };
    assert_eq!(definitions.items.definition(at).name, name("first"));

    let Some(Place::Member { group, member }) = places.place(&name("odd")) else {
        panic!("a member is held at its group's place");
    };
    let rec = definitions.items.group(group);
    assert_eq!(rec.exports()[member as usize].name, name("odd"));
    assert_eq!(places.group(&definitions, rec.group()), Some(group));
}

/// An item in hand, which no module places yet, holds each name where a module holding it alone does, and a name it does not declare nowhere.
#[test]
fn an_item_alone_holds_its_names_where_a_module_of_it_alone_does() {
    let items = [
        Item::Let(Box::new(definition("first"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("even")),
            (fresh(None), definition("odd")),
        ])),
    ];
    for item in items {
        let places = Places::of(&definitions(vec![item.clone()]));
        for name in item.declared_names() {
            assert_eq!(item.placed_alone(&name), places.place(&name));
        }
        assert_eq!(
            item.placed_alone(&Global::Authored(Qualifier::from(["absent"]))),
            None
        );
    }
}

/// A table of a module declaring a name twice would hold one of the two declarations for every reader, so none is made of it.
///
/// Mutation-checked against the assertion: with the later declaration left standing, a table is made.
#[test]
#[should_panic(expected = "a module declares one name twice")]
fn a_module_declaring_a_name_twice_has_no_places() {
    Places::of(&definitions(vec![
        Item::Let(Box::new(definition("twice"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("other")),
            (fresh(None), definition("twice")),
        ])),
    ]));
}

/// A version of a module holds every item it did not change at the place it had, and an item new to it at a place between two others; a version of a version keeps every place, and its places follow from its module's with the names of what changed placed again.
#[test]
fn a_version_keeps_the_places_of_what_it_did_not_change() {
    let name = |name: &str| Global::Authored(Qualifier::from([name]));
    let definitions = definitions(vec![
        Item::Let(Box::new(definition("first"))),
        Item::Let(Box::new(definition("second"))),
        Item::Let(Box::new(definition("third"))),
    ]);
    let mut version = Definitions {
        items: definitions.items.version(),
    };
    let first = version.items.places().next().expect("an item");
    let between = version
        .items
        .insert_after(Some(first), Item::Let(Box::new(definition("between"))))
        .expect("a place between two");
    let held = Places::of(&version);
    let names = |definitions: &Definitions| {
        definitions
            .items
            .iter()
            .flat_map(Item::declared_names)
            .collect::<Vec<_>>()
    };
    let named = |names: &[&str]| names.iter().map(|each| name(each)).collect::<Vec<_>>();
    assert_eq!(
        names(&version),
        named(&["first", "between", "second", "third"])
    );
    assert_eq!(
        held.place(&name("between")),
        Some(Place::Let(LetAt(between as u64)))
    );

    let mut later = Definitions {
        items: version.items.version(),
    };
    let second = held.place(&name("second")).expect("placed").item();
    later.items.remove(second);
    let mut carried = held.clone();
    carried.forget(&name("second"));

    assert_eq!(names(&later), named(&["first", "between", "third"]));
    assert_eq!(
        names(&version),
        named(&["first", "between", "second", "third"])
    );
    assert_eq!(carried.place(&name("third")), held.place(&name("third")));
    assert_eq!(carried.place(&name("second")), None);
    assert_eq!(
        Places::of(&later).place(&name("third")),
        held.place(&name("third"))
    );
}

/// A version made of a module that placed its items at their indices has room before its first item, where an item named before every other goes.
#[test]
fn a_version_takes_an_item_before_its_first() {
    let definitions = definitions(vec![
        Item::Let(Box::new(definition("b"))),
        Item::Let(Box::new(definition("c"))),
    ]);
    let mut items = definitions.items.version();

    let first = items.insert_after(None, Item::Let(Box::new(definition("a"))));

    assert!(first.is_some(), "a place before the first item");
    assert_eq!(first, items.places().next());
}

/// What a version changed of the items it was made from is what it replaced, put between two others and took out, and nothing it shares with them; items that are no version say nothing of what they share.
#[test]
fn a_version_says_what_it_changed_of_its_items() {
    let definitions = definitions(vec![
        Item::Let(Box::new(definition("first"))),
        Item::Let(Box::new(definition("second"))),
        Item::Let(Box::new(definition("third"))),
    ]);
    let earlier = definitions.items.version();
    let places = earlier.places().collect::<Vec<_>>();
    let mut later = earlier.clone();
    later.replace(places[1], Item::Let(Box::new(definition("second"))));
    later.remove(places[2]);
    let between = later
        .insert_after(Some(places[0]), Item::Let(Box::new(definition("between"))))
        .expect("a place between two");

    let changes = later.changed_since(&earlier).expect("two versions");

    assert_eq!(changes.replaced, [places[1]]);
    assert_eq!(changes.inserted, [between]);
    assert_eq!(changes.removed, [places[2]]);
    assert_eq!(definitions.items.changed_since(&earlier), None);
}

/// A witness the module declares at `concept` and `key`, under `module` at `place`.
fn witness(concept: &str, key: HeadKey, module: &str, place: u32) -> Definition {
    Definition {
        name: Global::Witness(WitnessId::Spelled {
            concept: Qualifier::from([concept]),
            key: WitnessKey::from([key]),
            module: Qualifier::from([module]),
            place,
        }),
        kind: DefinitionKind::Witness,
        ..definition("witness")
    }
}

/// The witnesses at one key are found among the module's by their concept and key, the others passed over, and a name a version forgets is no witness of it after.
#[test]
fn a_witness_is_found_at_its_key_until_the_module_forgets_it() {
    let shown = witness("Show", HeadKey::Nat, "first", 0);
    let shown_again = witness("Show", HeadKey::Nat, "second", 0);
    let added = witness("Add", HeadKey::Nat, "first", 0);
    let mut places = Places::of(&definitions(vec![
        Item::Let(Box::new(definition("plain"))),
        Item::Let(Box::new(shown.clone())),
        Item::Let(Box::new(added.clone())),
        Item::Let(Box::new(shown_again.clone())),
    ]));
    let at = |places: &Places| {
        places
            .witnesses_at(
                &Qualifier::from(["Show"]),
                &WitnessKey::from([HeadKey::Nat]),
            )
            .copied()
            .collect::<Vec<_>>()
    };

    assert_eq!(at(&places), [shown.name, shown_again.name]);
    assert_eq!(places.witnesses().count(), 3);

    places.forget(&shown.name);
    assert_eq!(at(&places), [shown_again.name]);
}
