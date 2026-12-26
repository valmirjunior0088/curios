use super::*;

// Hand-rolled rather than `id!`-minted: the macro's `pub` items trip `unreachable_pub` inside a test module.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct ProbeId(u32);

impl std::fmt::Display for ProbeId {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "~probe{}", self.0)
    }
}

impl ArenaId for ProbeId {
    fn from_index(index: usize) -> Self {
        Self(u32::try_from(index).expect("ProbeId identity space exhausted"))
    }

    fn index(self) -> usize {
        self.0 as usize
    }
}

#[test]
fn mint_and_get_round_trip() {
    let mut arena: Arena<ProbeId, &str> = Arena::default();
    let first = arena.mint("first");
    let second = arena.mint("second");

    assert_eq!(first.index(), 0);
    assert_eq!(second.index(), 1);
    assert_eq!(arena.get(first), Some(&"first"));
    assert_eq!(arena.get(second), Some(&"second"));
    assert_eq!(arena.slots(), [Some("first"), Some("second")]);
    assert_eq!(arena.live_count(), 2);
    assert_eq!(arena.tombstone_count(), 0);
}

#[test]
fn reserve_then_define_fills_the_slot_once() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let reserved = arena.reserve();

    assert_eq!(arena.get(reserved), None);
    arena.define(reserved, 7);
    assert_eq!(arena.get(reserved), Some(&7));
}

#[test]
#[should_panic(expected = "is already defined")]
fn define_refuses_a_live_slot() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let id = arena.mint(1);
    arena.define(id, 2);
}

#[test]
#[should_panic(expected = "is not live")]
fn set_refuses_a_reserved_slot() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let id = arena.reserve();
    arena.set(id, 2);
}

#[test]
fn remove_tombstones_without_moving_identities() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let first = arena.mint(1);
    let second = arena.mint(2);

    assert_eq!(arena.remove(first), Some(1));
    assert_eq!(arena.get(first), None);
    assert_eq!(arena.get(second), Some(&2));
    assert_eq!(arena.slots(), [None, Some(2)]);
    assert_eq!(arena.tombstone_count(), 1);

    // The identity space keeps growing past the tombstone; nothing is reused.
    let third = arena.mint(3);
    assert_eq!(third.index(), 2);
}

#[test]
fn retain_keeps_exactly_the_named_ids() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let first = arena.mint(1);
    let second = arena.mint(2);
    let third = arena.mint(3);

    arena.retain(&std::collections::BTreeSet::from([first, third]));

    assert_eq!(arena.get(first), Some(&1));
    assert_eq!(arena.get(second), None);
    assert_eq!(arena.get(third), Some(&3));
    assert_eq!(
        arena
            .iter_live()
            .map(|(_, value)| *value)
            .collect::<Vec<_>>(),
        vec![1, 3]
    );
    assert_eq!(arena.live_ids().collect::<Vec<_>>(), vec![first, third]);
}

#[test]
fn compact_packs_the_live_entries_and_answers_where_each_moved() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let first = arena.mint(1);
    let second = arena.mint(2);
    let third = arena.mint(3);
    arena.remove(second);

    let moved = arena.compact();

    assert_eq!(arena.tombstone_count(), 0);
    assert_eq!(arena.slots(), [Some(1), Some(3)]);
    assert_eq!(moved.len(), 2);
    assert_eq!(arena.get(moved[&first]), Some(&1));
    assert_eq!(arena.get(moved[&third]), Some(&3));
}

#[test]
fn an_index_answers_a_live_slots_value() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let id = arena.mint(1);
    arena[id] += 1;

    assert_eq!(arena[id], 2);
}

#[test]
#[should_panic(expected = "~probe0 names no live slot of its arena")]
fn an_index_of_a_removed_slot_panics_naming_it() {
    let mut arena: Arena<ProbeId, u32> = Arena::default();
    let id = arena.mint(1);
    arena.remove(id);
    let _ = arena[id];
}
