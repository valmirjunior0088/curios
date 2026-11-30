use {
    super::OnceMap,
    std::{
        cell::Cell,
        hash::{Hash, Hasher},
        ptr,
    },
};

/// A key whose hash is every other's: told apart by its number alone.
#[derive(Debug, PartialEq, Eq)]
struct Alike(usize);

impl Hash for Alike {
    fn hash<H: Hasher>(&self, state: &mut H) {
        0u8.hash(state);
    }
}

/// A reference handed out stays good as the map grows: the entries made after it move none, and each is found again where it was made.
///
/// Mutation-checked: with each lookup hashing a key its own way, an entry past the root is looked for down another path and made again.
#[test]
fn an_entry_stays_where_it_is_as_the_map_grows() {
    let map = OnceMap::default();
    let first = map.get_or_insert_with(0, || "0".to_string());

    let made = (1..10_000usize)
        .map(|key| (key, map.get_or_insert_with(key, || key.to_string())))
        .collect::<Vec<_>>();

    assert!(ptr::eq(
        first,
        map.get_or_insert_with(0, || unreachable!("made"))
    ));
    assert_eq!(first, "0");
    for (key, held) in made {
        assert_eq!(*held, key.to_string());
        assert!(ptr::eq(
            held,
            map.get_or_insert_with(key, || unreachable!("made"))
        ));
    }
}

/// Keys of one hash are told apart, past where their path has read the whole hash.
///
/// Mutation-checked: with a filled slot answering whatever it is asked for, every key is handed the first one's entry.
#[test]
fn keys_of_one_hash_are_told_apart() {
    let map = OnceMap::default();

    for key in 0..40 {
        map.get_or_insert_with(Alike(key), || key);
    }

    for key in 0..40 {
        assert_eq!(
            *map.get_or_insert_with(Alike(key), || unreachable!("made")),
            key
        );
    }
}

/// An entry is made once, however often it is asked for.
///
/// Mutation-checked: with a key not looked for before its entry is made, each asking makes it again.
#[test]
fn an_entry_is_made_once() {
    let map = OnceMap::default();
    let made = Cell::new(0);

    for _ in 0..3 {
        map.get_or_insert_with("key", || made.set(made.get() + 1));
    }

    assert_eq!(made.get(), 1);
}

/// What makes an entry may ask the map in its turn, for another key or for the one being made: the first entry made at a key is the one kept.
///
/// Mutation-checked: with an entry made inside the cell it fills, asking the map from there panics; with its place found before it is made and not looked for again, the entry another key put there is handed back.
#[test]
fn what_makes_an_entry_may_ask_the_map() {
    let map = OnceMap::default();

    let outer = map.get_or_insert_with(Alike(0), || *map.get_or_insert_with(Alike(1), || 10) + 1);
    assert_eq!(*outer, 11);
    assert_eq!(
        *map.get_or_insert_with(Alike(1), || unreachable!("made")),
        10
    );

    let kept = map.get_or_insert_with(Alike(2), || {
        map.get_or_insert_with(Alike(2), || 20);
        21
    });
    assert_eq!(*kept, 20);
}
