use {
    super::*,
    curios_common::Qualifier,
    curios_core::{Build, Definition, DefinitionKind, Global, Item, Term, UniverseContext},
    std::io::Cursor,
};

/// One blob of its own bytes.
fn whole(bytes: &[u8]) -> Blob {
    Blob::of(bytes.to_vec())
}

/// Every blob a pack holds is found by its name, as the bytes it was packed as, and a name it does not hold finds nothing.
#[test]
fn a_blob_is_found_by_its_name() {
    let blobs = [b"one".as_slice(), b"two", b"three"].map(whole);
    let pack = Pack::read(Bytes::from(packed(&blobs))).expect("a pack reads back");

    assert_eq!(pack.len(), 3);
    for blob in &blobs {
        let found = pack.get(&blob.digest).expect("a blob packed");
        assert_eq!(found.bytes.as_slice(), blob.bytes.as_slice());
        assert_eq!(found.member, None);
    }
    assert!(pack.get(&Digest::of(b"four")).is_none());
}

/// Which blobs a pack holds is read off its end, in the order of their names, and a file that closes on no table names none.
#[test]
fn what_a_pack_holds_is_read_off_its_end() {
    let blobs = [b"one".as_slice(), b"two", b"three"].map(whole);
    let bytes = packed(&blobs);
    let mut names = blobs.iter().map(|blob| blob.digest).collect::<Vec<_>>();
    names.sort();

    assert_eq!(pack_names(&mut Cursor::new(&bytes)), Some(names));
    assert_eq!(
        pack_names(&mut Cursor::new(b"not a pack, longer than its end")),
        None
    );
    assert_eq!(pack_names(&mut Cursor::new(&bytes[..8])), None);
}

/// An end counting more entries than a table and its end can hold in a `usize` closes on no table: the count `u64::MAX / ENTRY` is a width the product holds and the end's bytes added to it do not.
#[test]
fn an_end_counting_past_what_a_table_can_hold_closes_on_no_table() {
    let count = u64::MAX / u64::try_from(ENTRY).expect("an entry's width is small");
    let end = [count.to_le_bytes().as_slice(), MAGIC].concat();

    assert_eq!(pack_names(&mut Cursor::new(&end)), None);
}

/// A pack is a function of what it holds: the same blobs in another order, or one handed twice, pack to the same bytes and so the same name.
#[test]
fn the_same_blobs_pack_to_the_same_name() {
    let one = packed(&[whole(b"a"), whole(b"b"), whole(b"c")]);
    let other = packed(&[whole(b"c"), whole(b"a"), whole(b"b"), whole(b"a")]);

    assert_eq!(pack_name(&one), pack_name(&other));
    assert_eq!(one, other);
}

/// Members of one run are written once, each found as the run with which member it is.
#[test]
fn members_of_one_run_share_its_bytes() {
    let run = Bytes::from(b"a run of two members".to_vec());
    let member = |form: &[u8], index| Blob {
        digest: Digest::of(form),
        bytes: run.clone(),
        member: Some(Member {
            kind: ItemRun::KIND,
            index,
        }),
    };
    let bytes = packed(&[member(b"first", 0), member(b"second", 1), whole(b"alone")]);
    let pack = Pack::read(Bytes::from(bytes.clone())).expect("a pack reads back");

    let second = pack.get(&Digest::of(b"second")).expect("a member packed");
    assert_eq!(second.bytes.as_slice(), run.as_slice());
    assert_eq!(second.member.map(|member| member.index), Some(1));
    assert_eq!(
        bytes
            .windows(run.as_slice().len())
            .filter(|window| *window == run.as_slice())
            .count(),
        1,
        "the run is written once"
    );
}

/// Bytes that are no pack are refused: another file, one cut short, or a table naming bytes past where the blobs end.
#[test]
fn bytes_that_are_no_pack_are_refused() {
    let bytes = packed(&[whole(b"one"), whole(b"two")]);

    assert!(Pack::read(Bytes::from(b"not a pack".to_vec())).is_none());
    assert!(Pack::read(Bytes::from(bytes[..bytes.len() - 1].to_vec())).is_none());
    assert!(Pack::read(Bytes::from(bytes[20..].to_vec())).is_none());
}

/// A definition `name` of the ground type, its body the ground type too.
fn item(name: &str) -> Item {
    Item::Let(Box::new(Definition {
        name: Global::Authored(Qualifier::from([name])),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: Term::type_ground(),
        body: Term::type_ground(),
    }))
}

/// A pack of `items`, each a member of one run, beside `alone`.
fn pack_of(items: &[Item], alone: &[Blob]) -> Pack {
    let run = Bytes::from(ItemRun::of(items).expect("a run archives"));
    let mut blobs = alone.to_vec();
    for (member, item) in items.iter().enumerate() {
        blobs.push(Blob {
            digest: ItemRun::identity(item).expect("an item archives"),
            bytes: run.clone(),
            member: Some(Member {
                kind: ItemRun::KIND,
                index: u32::try_from(member).expect("a few members"),
            }),
        });
    }

    Pack::read(Bytes::from(packed(&blobs))).expect("a pack reads back")
}

/// Packs merged hold every blob each held: one stored alone as it was, and every member in one run consed again, each found as the item it was.
#[test]
fn a_merge_conses_its_runs_into_one() {
    let (first, second) = ([item("a"), item("b")], [item("c")]);
    let alone = [whole(b"alone")];
    let packs = [pack_of(&first, &alone), pack_of(&second, &[])];
    let merged = repacked(packs.iter().flat_map(Pack::blobs)).expect("packs merge");
    let merged = Pack::read(Bytes::from(merged)).expect("a merge is a pack");

    assert_eq!(merged.len(), 4);
    let found = merged.get(&alone[0].digest).expect("a blob alone");
    assert_eq!(found.bytes.as_slice(), b"alone");
    let members = first
        .iter()
        .chain(&second)
        .map(|item| {
            let digest = ItemRun::identity(item).expect("an item archives");
            (item, merged.get(&digest).expect("a member merged"))
        })
        .collect::<Vec<_>>();
    let run = members[0].1.bytes.as_slice();
    for (item, member) in &members {
        assert_eq!(member.bytes.as_slice(), run, "one run holds every member");
        let read = curios_archive::from_bytes::<ItemRun>(member.bytes.as_slice())
            .expect("a run reads back");
        let at = usize::try_from(member.member.expect("a member").index).expect("a small member");
        assert_eq!(&read.items[at], *item);
    }
}
