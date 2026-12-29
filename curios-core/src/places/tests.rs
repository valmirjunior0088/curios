use {
    super::*,
    crate::{test_support::*, *},
    curios_common::{Authored, Qualifier},
    std::collections::BTreeMap,
};

fn definition(name: &str) -> Definition {
    let global = Global::Authored(Authored::from([name]));

    Definition {
        name: global,
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: Term::type_ground(),
        body: Term::instance(global, Universes::default()),
    }
}

fn declarations(items: Vec<Item>) -> Declarations {
    Declarations {
        items: items.into(),
    }
}

/// A name is held where its item sits, a group's member by its member.
#[test]
fn a_name_is_placed_at_the_item_and_the_member_that_declare_it() {
    let declarations = declarations(vec![
        Item::Def(Box::new(definition("first"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("even")),
            (fresh(None), definition("odd")),
        ])),
        Item::Rec(RecItem::new(vec![(fresh(None), definition("loop"))])),
    ]);
    let places = Places::of(&declarations);
    let place = |name: &str| places.place(&Global::Authored(Authored::from([name])));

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

/// A place states the kind of item it names, so the item table answers a definition at a definition's place and a group at a member's.
#[test]
fn a_place_reads_the_definition_or_the_group_its_item_is() {
    let name = |name: &str| Global::Authored(Authored::from([name]));
    let declarations = declarations(vec![
        Item::Def(Box::new(definition("first"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("even")),
            (fresh(None), definition("odd")),
        ])),
    ]);
    let places = Places::of(&declarations);

    let Some(Place::Let(at)) = places.place(&name("first")) else {
        panic!("a definition is held at a definition's place");
    };
    assert_eq!(declarations.items.definition(at).name, name("first"));

    let Some(Place::Member { group, member }) = places.place(&name("odd")) else {
        panic!("a member is held at its group's place");
    };
    let rec = declarations.items.group(group);
    assert_eq!(rec.exports()[member as usize].name, name("odd"));
}

/// An item in hand, which no module places yet, holds each name where a module holding it alone does, and a name it does not declare nowhere.
#[test]
fn an_item_alone_holds_its_names_where_a_module_of_it_alone_does() {
    let items = [
        Item::Def(Box::new(definition("first"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("even")),
            (fresh(None), definition("odd")),
        ])),
    ];
    for item in items {
        let places = Places::of(&declarations(vec![item.clone()]));
        for name in item.declared_names() {
            assert_eq!(item.placed_alone(&name), places.place(&name));
        }
        assert_eq!(
            item.placed_alone(&Global::Authored(Authored::from(["absent"]))),
            None
        );
    }
}

/// A table of a unit declaring a name twice would hold one of the two declarations for every reader, so none is made of it.
#[test]
#[should_panic(expected = "a unit declares one name twice")]
fn a_unit_declaring_a_name_twice_has_no_places() {
    Places::of(&declarations(vec![
        Item::Def(Box::new(definition("twice"))),
        Item::Rec(RecItem::new(vec![
            (fresh(None), definition("other")),
            (fresh(None), definition("twice")),
        ])),
    ]));
}

/// A version of a module holds every item it did not change at the place it had, and an item new to it at a place between two others; a version of a version keeps every place, and its places follow from its module's with the names of what changed placed again.
#[test]
fn a_version_keeps_the_places_of_what_it_did_not_change() {
    let name = |name: &str| Global::Authored(Authored::from([name]));
    let declarations = declarations(vec![
        Item::Def(Box::new(definition("first"))),
        Item::Def(Box::new(definition("second"))),
        Item::Def(Box::new(definition("third"))),
    ]);
    let mut version = Declarations {
        items: declarations.items.version(),
    };
    let first = version.items.places().next().expect("an item");
    let between = version
        .items
        .insert_after(Some(first), Item::Def(Box::new(definition("between"))))
        .expect("a place between two");
    let held = Places::of(&version);
    let names = |declarations: &Declarations| {
        declarations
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

    let mut later = Declarations {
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
    let declarations = declarations(vec![
        Item::Def(Box::new(definition("b"))),
        Item::Def(Box::new(definition("c"))),
    ]);
    let mut items = declarations.items.version();

    let first = items.insert_after(None, Item::Def(Box::new(definition("a"))));

    assert!(first.is_some(), "a place before the first item");
    assert_eq!(first, items.places().next());
}

/// An item put in place of another stands where that one did and beside the others, in a version and in a unit that is none.
#[test]
fn an_item_put_in_place_of_another_stands_where_it_did() {
    let made = declarations(vec![
        Item::Def(Box::new(definition("first"))),
        Item::Def(Box::new(definition("second"))),
    ]);
    let global = |name: &str| Global::Authored(Authored::from([name]));
    for mut items in [made.items.clone(), made.items.version()] {
        let places = items.places().collect::<Vec<_>>();

        items.replace(places[0], Item::Def(Box::new(definition("other"))));

        assert_eq!(items.places().collect::<Vec<_>>(), places);
        assert_eq!(items.names(places[0]), [global("other")]);
        assert_eq!(items.names(places[1]), [global("second")]);
    }
}

/// What a version changed of the items it was made from is what it replaced, put between two others and took out, and nothing it shares with them; items that are no version say nothing of what they share.
#[test]
fn a_version_says_what_it_changed_of_its_items() {
    let declarations = declarations(vec![
        Item::Def(Box::new(definition("first"))),
        Item::Def(Box::new(definition("second"))),
        Item::Def(Box::new(definition("third"))),
    ]);
    let earlier = declarations.items.version();
    let places = earlier.places().collect::<Vec<_>>();
    let mut later = earlier.clone();
    later.replace(places[1], Item::Def(Box::new(definition("second"))));
    later.remove(places[2]);
    let between = later
        .insert_after(Some(places[0]), Item::Def(Box::new(definition("between"))))
        .expect("a place between two");

    let changes = later.changed_since(&earlier).expect("two versions");

    assert_eq!(changes.replaced, [places[1]]);
    assert_eq!(changes.inserted, [between]);
    assert_eq!(changes.removed, [places[2]]);
    assert_eq!(declarations.items.changed_since(&earlier), None);
}

/// A witness the module declares at `concept` and `key`, under `module` at `place`.
fn witness(concept: &str, key: HeadKey, module: &str, place: u32) -> Definition {
    Definition {
        name: Global::Witness(WitnessId::Spelled {
            concept: Authored::from([concept]),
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
    let mut places = Places::of(&declarations(vec![
        Item::Def(Box::new(definition("plain"))),
        Item::Def(Box::new(shown.clone())),
        Item::Def(Box::new(added.clone())),
        Item::Def(Box::new(shown_again.clone())),
    ]));
    let at = |places: &Places| {
        places
            .witnesses_at(&Authored::from(["Show"]), &WitnessKey::from([HeadKey::Nat]))
            .copied()
            .collect::<Vec<_>>()
    };

    assert_eq!(at(&places), [shown.name, shown_again.name]);
    assert_eq!(places.witnesses().count(), 3);

    places.forget(&shown.name);
    assert_eq!(at(&places), [shown_again.name]);
}

fn name(path: &[&str]) -> Global {
    Global::Authored(
        Authored::read(Qualifier::from(path.iter().copied())).expect("a declaration's path"),
    )
}

fn written(name: &str) -> Item {
    Item::Def(Box::new(definition(name)))
}

/// The former of `owner`, a family in the root with a case of no payload for each of `tags`.
fn family(owner: &str, tags: &[&str]) -> Item {
    let case = |tag: &&str| {
        (
            Atom::from(*tag),
            InductParam::over::<Free>(
                &[],
                Telescope::build(Vec::<(Free, Term)>::new(), Vec::new()),
            ),
        )
    };
    let declaration = InductDecl::new(
        UniverseContext::empty(),
        Telescope::build(
            Vec::<(Free, Term)>::new(),
            Telescope::build(Vec::<(Free, Term)>::new(), ()),
        ),
        Constructors::try_from(tags.iter().map(case).collect::<Vec<_>>()).unwrap(),
        GroundSort::Type(Level::zero()),
        false,
    );

    Item::Nominal(Nominals::new(vec![(
        name(&[owner]),
        Nominal::Inductive(declaration),
    )]))
}

/// A declaration is one item with every name it declares: a family's former and its constructors, which no item of their own holds. A name is found at its item, which is its declaration.
#[test]
fn a_declaration_is_its_item_with_every_name_it_declares() {
    let places = Places::of(&declarations(vec![
        family("Bit", &["zero", "one"]),
        written("length"),
    ]));

    assert_eq!(places.declaration(&name(&["Bit"])), Some(0));
    assert_eq!(places.declaration(&name(&["Bit", "zero"])), Some(0));
    assert_eq!(places.declaration(&name(&["Bit", "one"])), Some(0));
    assert_eq!(places.declaration(&name(&["length"])), Some(1));
    assert_eq!(places.declaration(&name(&["absent"])), None);
}

/// Every name `places` holds, with the declaration it is found in: what two tables are compared by.
fn read(places: &Places) -> BTreeMap<Global, Option<usize>> {
    places
        .names()
        .map(|name| (*name, places.declaration(name)))
        .collect()
}

/// Places revised by what a version of their module changed are those the version makes: a family made again with a case more declares it, and one with a case fewer no longer does; a declaration taken out takes its names with it.
#[test]
fn a_revised_table_is_the_one_its_version_makes() {
    let earlier = declarations(vec![
        family("List", &["empty", "cons"]),
        written("length"),
        family("Bit", &["zero", "one"]),
        written("gone"),
    ]);
    let mut version = earlier.clone();
    version.items = version.items.version();
    let mut revised = Places::of(&version);
    let places = version.items.places().collect::<Vec<_>>();

    let mut removed = Vec::new();
    let mut placed = Vec::new();
    // A family made again with a case more, at its place.
    removed.push((places[0], version.items.names(places[0])));
    version
        .items
        .replace(places[0], family("List", &["empty", "cons", "snoc"]));
    placed.push(places[0]);
    // A family made again with a case fewer.
    removed.push((places[2], version.items.names(places[2])));
    version.items.replace(places[2], family("Bit", &["zero"]));
    placed.push(places[2]);
    // A declaration taken out.
    removed.push((places[3], version.items.names(places[3])));
    version.items.remove(places[3]);

    for (_, names) in &removed {
        for name in names {
            revised.forget(name);
        }
    }
    for &place in &placed {
        revised.place_item(&version.items, place);
    }
    let made = Places::of(&version);

    assert_eq!(read(&revised), read(&made));
    assert_eq!(revised.declaration(&name(&["gone"])), None);
    assert_eq!(revised.declaration(&name(&["Bit", "one"])), None);
    assert_eq!(
        revised.declaration(&name(&["List", "snoc"])),
        Some(places[0])
    );
}
