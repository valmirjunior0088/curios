use {
    super::*,
    crate::*,
    curios_archive::Bytes,
    curios_common::{Blob, Member, Qualifier},
};

/// A definition `name` of the ground type, whose body is `body`.
fn item(name: &str, body: Term) -> Item {
    Item::Def(Box::new(Definition {
        name: Global::Authored(Qualifier::from([name])),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: Term::type_ground(),
        body,
    }))
}

/// Two items spelling one structure apiece, and a third.
fn items() -> Vec<Item> {
    let shared = || Term::tuple([Term::type_ground(), Term::type_ground()]);

    vec![
        item("first", shared()),
        item("second", shared()),
        item(
            "third",
            Term::instance(
                Global::Authored(Qualifier::from(["first"])),
                Universes::default(),
            ),
        ),
    ]
}

/// The parts `items` are stored as, the members of one run held in `bytes`, each named by its identity.
fn parts(items: &[Item], bytes: Bytes) -> Vec<Blob> {
    items
        .iter()
        .enumerate()
        .map(|(member, item)| Blob {
            digest: ItemRun::identity(item).expect("an item archives"),
            bytes: bytes.clone(),
            member: Some(Member {
                kind: ItemRun::KIND,
                index: u32::try_from(member).expect("a few members"),
            }),
        })
        .collect()
}

/// `items` stored as the members of one run held in `bytes`.
fn stored(items: &[Item], bytes: Bytes) -> Items {
    Items::parted(
        Outlines::of(&Items::from(items.to_vec())),
        parts(items, bytes),
    )
    .expect("a part for each item")
}

/// A place is made of what a stored module's outline states of its item, so a part that restores as another kind of item is refused where it is read: here a definition where the outline states a group.
#[test]
#[should_panic(expected = "the item at 0 is another kind than its outline states")]
fn a_part_of_another_kind_than_its_outline_states_is_refused() {
    let items = items();
    let run = ItemRun::of(&items).expect("a run archives");
    let mut outlines = Outlines::default();
    for item in &items {
        outlines.push(item.declared(), true);
    }
    let stored: Items =
        Items::parted(outlines, parts(&items, Bytes::from(run))).expect("a part for each item");

    let _ = &stored[0];
}

/// Every member of a run read for one unit is restored as the item it was, out of the run read whole.
#[test]
fn a_member_of_a_run_read_is_the_item_it_was() {
    let items = items();
    let run = ItemRun::of(&items).expect("a run archives");
    let stored = stored(&items, Bytes::from(run));

    for (place, item) in items.iter().enumerate() {
        assert_eq!(&stored[place], item);
    }
}

/// Every member of a run that is a constant of the executable is restored as the item it was, through the view checked once.
#[test]
fn a_member_of_a_constant_run_is_the_item_it_was() {
    let items = items();
    let run: &'static [u8] = ItemRun::of(&items).expect("a run archives").leak();
    let stored = stored(&items, Bytes::Constant(run));

    for (place, item) in items
        .iter()
        .rev()
        .enumerate()
        .map(|(at, item)| (items.len() - 1 - at, item))
    {
        assert_eq!(&stored[place], item);
    }
}

/// An item is named by its form alone: restored out of a run it shared a table with, it is named as it was before it was stored.
#[test]
fn an_item_is_named_alike_whatever_it_was_stored_beside() {
    let items = items();
    let stored = stored(
        &items,
        Bytes::from(ItemRun::of(&items).expect("a run archives")),
    );

    for (place, item) in items.iter().enumerate() {
        assert_eq!(ItemRun::identity(&stored[place]), ItemRun::identity(item));
    }
    assert_ne!(ItemRun::identity(&items[0]), ItemRun::identity(&items[1]));
}

/// Members read alone out of a run are the items it was made of, in the order they were asked for, and a member the run does not hold is refused.
#[test]
fn members_read_alone_are_the_items_the_run_holds() {
    let items = items();
    let run = ItemRun::of(&items).expect("a run archives");

    assert_eq!(
        ItemRun::members(&run, &[2, 0]).expect("the run holds both"),
        vec![items[2].clone(), items[0].clone()]
    );
    assert_eq!(
        ItemRun::members(&run, &[3]),
        Err("a run holds no member 3".into())
    );
}
