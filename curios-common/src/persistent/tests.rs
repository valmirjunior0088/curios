//! The persistent maps against the standard ones: the same answers over the same inserts, and a version untouched by what is inserted into another.

use {
    super::*,
    std::{
        cell::Cell,
        collections::{BTreeMap, BTreeSet, HashMap},
        rc::Rc,
    },
};

/// A seeded sequence of draws, so every run of a test meets the same operations.
struct Draws(u64);

impl Draws {
    fn next(&mut self, below: u64) -> u64 {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        (self.0 >> 33) % below
    }
}

#[test]
fn a_persistent_map_answers_as_a_hash_map_does() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let mut persistent = Persistent::new();
        let mut standard = HashMap::new();
        for step in 0..2_000 {
            let key = draws.next(300);
            match draws.next(4) {
                0 => assert_eq!(
                    persistent.remove(&key),
                    standard.remove(&key),
                    "seed {seed}"
                ),
                _ => {
                    persistent.insert(key, step);
                    standard.insert(key, step);
                }
            }
            let probe = draws.next(400);
            assert_eq!(persistent.get(&probe), standard.get(&probe), "seed {seed}");
        }
        assert_eq!(persistent.len(), standard.len());
        let mut entries = persistent
            .iter()
            .map(|(key, value)| (*key, *value))
            .collect::<Vec<_>>();
        entries.sort_unstable();
        let mut expected = standard.into_iter().collect::<Vec<_>>();
        expected.sort_unstable();
        assert_eq!(entries, expected, "seed {seed}");
    }
}

#[test]
fn an_ordered_map_answers_as_a_btree_map_does_in_its_order() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let mut ordered = Ordered::new();
        let mut standard = BTreeMap::new();
        for step in 0..2_000 {
            let position = draws.next(600) as i64 - 300;
            match draws.next(4) {
                0 => assert_eq!(ordered.remove(position), standard.remove(&position)),
                _ => {
                    ordered.insert(position, step);
                    standard.insert(position, step);
                }
            }
            assert_eq!(ordered.get(position), standard.get(&position));
        }
        assert_eq!(ordered.len(), standard.len());
        assert_eq!(
            ordered
                .iter()
                .map(|(position, value)| (position, *value))
                .collect::<Vec<_>>(),
            standard.into_iter().collect::<Vec<_>>(),
            "seed {seed}"
        );
    }
}

/// Keys that all hash alike are held together and told apart by their equality.
#[derive(Clone, PartialEq, Eq)]
struct Colliding(u32);

impl Hash for Colliding {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        state.write_u8(0);
    }
}

#[test]
fn keys_of_one_hash_are_told_apart_by_their_equality() {
    let mut map = Persistent::new();
    for key in 0..50 {
        map.insert(Colliding(key), key);
    }
    map.insert(Colliding(7), 700);

    assert_eq!(map.len(), 50);
    assert_eq!(map.get(&Colliding(7)), Some(&700));
    assert_eq!(map.get(&Colliding(8)), Some(&8));
    assert_eq!(map.get(&Colliding(50)), None);

    assert_eq!(map.remove(&Colliding(8)), Some(8));
    assert_eq!(map.remove(&Colliding(8)), None);
    assert_eq!(map.len(), 49);
    assert_eq!(map.get(&Colliding(9)), Some(&9));
}

#[test]
fn a_version_is_untouched_by_what_another_writes() {
    let mut first = Persistent::new();
    let mut positions = Ordered::new();
    for key in 0..100u32 {
        first.insert(key, key);
        positions.insert(i64::from(key), key);
    }

    let mut second = first.clone();
    let mut later = positions.clone();
    for key in 50..150u32 {
        second.insert(key, key + 1_000);
        later.insert(i64::from(key) - 200, key);
    }
    second.remove(&10);
    later.remove(10);

    assert_eq!(first.len(), 100);
    assert_eq!(first.get(&10), Some(&10));
    assert_eq!(second.get(&10), None);
    assert_eq!(positions.get(10), Some(&10));
    assert_eq!(later.get(10), None);
    assert_eq!(first.get(&60), Some(&60));
    assert_eq!(first.get(&120), None);
    assert_eq!(second.get(&60), Some(&1_060));
    assert_eq!(second.get(&120), Some(&1_120));
    assert_eq!(positions.len(), 100);
    assert_eq!(positions.iter().next(), Some((0, &0)));
    assert_eq!(later.iter().next(), Some((-150, &50)));
}

#[test]
fn a_sorted_map_answers_as_a_btree_map_does_in_its_order() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let mut sorted = Sorted::new();
        let mut standard = BTreeMap::new();
        for step in 0..2_000 {
            let key = format!("k{}", draws.next(300));
            match draws.next(4) {
                0 => assert_eq!(sorted.remove(&key), standard.remove(&key), "seed {seed}"),
                _ => {
                    sorted.insert(key.clone(), step);
                    standard.insert(key, step);
                }
            }
        }
        assert_eq!(sorted.len(), standard.len());
        assert!(
            sorted.iter().eq(standard.iter()),
            "seed {seed}: the entries in the keys' order"
        );
        assert_eq!(
            sorted.last(),
            standard.last_key_value(),
            "seed {seed}: the greatest key"
        );
    }
}

#[test]
fn a_sorted_version_is_untouched_by_what_another_takes() {
    let mut first = Sorted::new();
    for key in ["a", "b", "c"] {
        first.insert(key, key.len());
    }
    let mut second = first.clone();
    second.insert("d", 1);
    second.remove(&"a");

    assert!(first.iter().map(|(key, _)| *key).eq(["a", "b", "c"]));
    assert!(second.iter().map(|(key, _)| *key).eq(["b", "c", "d"]));
}

#[test]
fn an_ordered_map_names_the_positions_on_either_side_of_one() {
    let mut ordered = Ordered::new();
    for position in [-40, 0, 10, 30] {
        ordered.insert(position, position);
    }

    assert_eq!(ordered.before(10), Some((0, &0)));
    assert_eq!(ordered.after(10), Some((30, &30)));
    assert_eq!(ordered.before(5), Some((0, &0)));
    assert_eq!(ordered.after(5), Some((10, &10)));
    assert_eq!(ordered.before(-40), None);
    assert_eq!(ordered.after(30), None);
    assert_eq!(ordered.before(i64::MAX), Some((30, &30)));
}

/// A value changed in place is changed in the version that changes it alone, and a key held by none is left so.
#[test]
fn a_sorted_update_changes_its_own_version_alone() {
    let mut first = Sorted::new();
    for key in ["a", "b", "c"] {
        first.insert(key, vec![key]);
    }
    let mut second = first.clone();

    assert!(second.update(&"b", |held| held.push("again")));
    assert!(!second.update(&"z", |held| held.push("never")));
    assert_eq!(first.get(&"b"), Some(&vec!["b"]));
    assert_eq!(second.get(&"b"), Some(&vec!["b", "again"]));
    assert_eq!(second.get(&"z"), None);
}

#[test]
fn a_sorted_map_names_the_keys_on_either_side_of_one() {
    let mut sorted = Sorted::new();
    for key in ["b", "d", "f"] {
        sorted.insert(key, key.len());
    }

    assert_eq!(sorted.before(&"d"), Some((&"b", &1)));
    assert_eq!(sorted.after(&"d"), Some((&"f", &1)));
    assert_eq!(sorted.after(&"c"), Some((&"d", &1)));
    assert_eq!(sorted.before(&"b"), None);
    assert_eq!(sorted.after(&"f"), None);
}

/// A map read in key order, archived beside a field of its own.
#[curios_archive::archived]
struct Stored {
    #[archived_with(InKeyOrder)]
    map: Sorted<u32, String>,
}

/// A map whose values are shared, archived as their values.
#[curios_archive::archived]
struct StoredShared {
    #[archived_with(InSharedKeyOrder)]
    map: Sorted<u32, Rc<String>>,
}

/// Entries whose keys do not rise, which no map writes, are refused rather than read as the map their later entries make, whether its values are held alone or shared.
#[test]
fn a_sorted_map_whose_stored_keys_do_not_rise_is_refused() {
    use curios_archive::Proxy;

    for entries in [vec![(1, "a"), (1, "b")], vec![(2, "b"), (1, "a")]] {
        assert!(<KeyOrder as Proxy<Sorted<u32, &str>>>::from_archivable(entries.clone()).is_err());
        assert!(
            <SharedKeyOrder as Proxy<Sorted<u32, Rc<&str>>>>::from_archivable(entries).is_err()
        );
    }
}

/// A value two keys share is archived once for each and restored as a value of each.
#[test]
fn a_sorted_map_of_shared_values_is_restored_from_its_values() {
    let shared = Rc::new("shared".to_string());
    let mut map = Sorted::new();
    map.insert(2, Rc::clone(&shared));
    map.insert(1, shared);
    let bytes = curios_archive::to_bytes(&StoredShared { map }).expect("a map archives");
    let restored = curios_archive::from_bytes::<StoredShared>(&bytes).expect("a map restores");

    assert_eq!(
        restored
            .map
            .iter()
            .map(|(key, value)| (*key, value.as_str()))
            .collect::<Vec<_>>(),
        [(1, "shared"), (2, "shared")],
    );
}

/// A map read in key order is archived as its entries in that order and restored to the same entries, whatever order they were inserted in.
#[test]
fn a_sorted_map_is_restored_from_its_archive_in_key_order() {
    let mut map = Sorted::new();
    for key in [5, 1, 9, 3] {
        map.insert(key, key.to_string());
    }
    let bytes = curios_archive::to_bytes(&Stored { map }).expect("a map archives");
    let restored = curios_archive::from_bytes::<Stored>(&bytes).expect("a map restores");

    assert_eq!(
        restored
            .map
            .iter()
            .map(|(key, value)| (*key, value.clone()))
            .collect::<Vec<_>>(),
        [1, 3, 5, 9].map(|key| (key, key.to_string())),
    );
}

/// What a map holds apart from another is what the other holds otherwise or not at all, whether the other is a version of it or a map made apart, which hashes its keys by a state of its own.
#[test]
fn a_persistent_map_answers_what_it_holds_apart_from_another() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let (mut earlier, mut elsewhere) = (Persistent::new(), Persistent::new());
        for key in 0..400 {
            earlier.insert(key, key);
            elsewhere.insert(key, key);
        }
        let mut later = earlier.clone();
        for step in 0..40 {
            let key = draws.next(500);
            match draws.next(3) {
                0 => {
                    later.remove(&key);
                }
                _ => later.insert(key, 10_000 + step),
            }
        }

        let mut expected = later
            .iter()
            .filter(|(key, value)| earlier.get(key) != Some(*value))
            .map(|(key, value)| (*key, *value))
            .collect::<Vec<_>>();
        expected.sort_unstable();
        assert!(!expected.is_empty(), "seed {seed}");
        for other in [&earlier, &elsewhere] {
            let mut apart = later.apart_from(other);
            apart.sort_unstable();
            assert_eq!(apart, expected, "seed {seed}");
        }
        assert!(later.apart_from(&later.clone()).is_empty(), "seed {seed}");
    }
}

/// A diff of two versions of an ordered map reports every position at which they differ, as comparing the two entry by entry does, whatever was inserted, replaced or taken out of either.
#[test]
fn a_diff_reports_what_two_versions_hold_otherwise() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let mut earlier = Ordered::new();
        for position in 0..400 {
            earlier.insert(position * 8, Rc::new(position));
        }
        let mut later = earlier.clone();
        for step in 0..40 {
            let position = draws.next(3_400) as i64;
            match draws.next(3) {
                0 => {
                    later.remove(position);
                }
                _ => later.insert(position, Rc::new(10_000 + step)),
            }
        }

        let mut reported = Vec::new();
        later.diff(&earlier, Rc::ptr_eq, |position, then, now| {
            reported.push((position, then.cloned(), now.cloned()));
        });
        let (then, now) = (
            earlier
                .iter()
                .map(|(position, value)| (position, Rc::clone(value)))
                .collect::<BTreeMap<_, _>>(),
            later
                .iter()
                .map(|(position, value)| (position, Rc::clone(value)))
                .collect::<BTreeMap<_, _>>(),
        );
        let expected = then
            .keys()
            .chain(now.keys())
            .copied()
            .collect::<BTreeSet<_>>()
            .into_iter()
            .filter(|position| match (then.get(position), now.get(position)) {
                (Some(then), Some(now)) => !Rc::ptr_eq(then, now),
                _ => true,
            })
            .map(|position| {
                (
                    position,
                    then.get(&position).cloned(),
                    now.get(&position).cloned(),
                )
            })
            .collect::<Vec<_>>();

        assert_eq!(reported, expected, "seed {seed}");
    }
}

/// A diff passes over what two versions share: one value replaced among ten thousand compares a path's worth of values, not every one.
#[test]
fn a_diff_reads_only_what_two_versions_do_not_share() {
    let mut earlier = Ordered::new();
    for position in 0..10_000 {
        earlier.insert(position, Rc::new(position));
    }
    let mut later = earlier.clone();
    later.insert(5_000, Rc::new(-1));

    let compared = Cell::new(0);
    let mut reported = Vec::new();
    later.diff(
        &earlier,
        |then, now| {
            compared.set(compared.get() + 1);
            Rc::ptr_eq(then, now)
        },
        |position, _, _| reported.push(position),
    );

    assert_eq!(reported, [5_000]);
    assert!(compared.get() < 100, "{} values compared", compared.get());
}

/// The keys of a tree in the order a walk from its root meets them: its shape, which two trees holding one set of keys share.
fn shape<K: Clone, T>(tree: &Tree<K, T>) -> Vec<K> {
    let mut keys = Vec::new();
    let mut pending = tree.root.as_deref().into_iter().collect::<Vec<_>>();
    while let Some(node) = pending.pop() {
        keys.push(node.key.clone());
        pending.extend(node.right.as_deref());
        pending.extend(node.left.as_deref());
    }
    keys
}

/// A union holds every entry either map holds, an entry both hold at what the combiner makes of the two in the union's own order, and is the tree inserting those entries builds, whichever map was the larger.
#[test]
fn a_sorted_union_answers_as_a_merge_of_btree_maps_does() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let (mut left, mut right) = (Sorted::new(), Sorted::new());
        let (mut left_standard, mut right_standard) = (BTreeMap::new(), BTreeMap::new());
        for _ in 0..draws.next(200) {
            let key = draws.next(300);
            let value = draws.next(1_000);
            left.insert(key, value);
            left_standard.insert(key, value);
        }
        for _ in 0..draws.next(200) {
            let key = draws.next(300);
            let value = draws.next(1_000);
            right.insert(key, value);
            right_standard.insert(key, value);
        }

        let union = left.union_with(&right, |_, ours, theirs| Some(ours * 1_000 + theirs));
        let mut merged = left_standard.clone();
        for (key, value) in &right_standard {
            merged
                .entry(*key)
                .and_modify(|held| *held = *held * 1_000 + value)
                .or_insert(*value);
        }
        assert!(union.iter().eq(merged.iter()), "seed {seed}: the entries");
        assert_eq!(union.len(), merged.len(), "seed {seed}: the length");

        let mut inserted = Sorted::new();
        for (key, value) in &merged {
            inserted.insert(*key, *value);
        }
        assert_eq!(
            shape(&union.tree),
            shape(&inserted.tree),
            "seed {seed}: the shape"
        );
    }
}

/// A union that adds nothing to the larger map is the larger map, shared whole, and a map's union with itself is itself.
#[test]
fn a_sorted_union_hands_back_the_larger_where_it_adds_nothing() {
    let mut larger = Sorted::new();
    for key in 0..100 {
        larger.insert(key, ());
    }
    let mut smaller = Sorted::new();
    for key in [3, 50, 97] {
        smaller.insert(key, ());
    }

    assert!(
        larger
            .union_with(&smaller, |_, _, _| None)
            .same_version(&larger)
    );
    assert!(
        smaller
            .union_with(&larger, |_, _, _| None)
            .same_version(&larger)
    );
    assert!(
        larger
            .union_with(&larger.clone(), |_, _, _| None)
            .same_version(&larger)
    );
    assert!(
        larger
            .union_with(&Sorted::new(), |_, _, _| None)
            .same_version(&larger)
    );
    assert!(
        !larger
            .union_with(&smaller, |_, _, _| Some(()))
            .same_version(&larger)
    );
}

/// A walk from a key reads the entries at and above it, as a range of a standard map does.
#[test]
fn a_sorted_walk_from_a_key_reads_the_entries_from_it() {
    let mut sorted = Sorted::new();
    let mut standard = BTreeMap::new();
    for key in (0..400).step_by(3) {
        sorted.insert(key, key * 2);
        standard.insert(key, key * 2);
    }

    for from in [0, 1, 3, 200, 397, 399, 1_000] {
        assert!(
            sorted.iter_from(&from).eq(standard.range(from..)),
            "from {from}"
        );
    }
}

/// A walk deeper than its stack holds in place spills the rest and still reads every entry in order. The stack holds the nodes a walk went left from, and a treap of any size a test builds has fewer of them than fit, so the tree is a chain built by hand, each node the left child of the one above it.
#[test]
fn a_walk_deeper_than_its_inline_stack_reads_every_entry() {
    const KEYS: u64 = 2 * INLINE_DEPTH as u64;

    let root = (0..KEYS).fold(None, |left, key| {
        Some(Rc::new(Node {
            key,
            priority: key,
            payload: (),
            summary: (),
            left,
            right: None,
        }))
    });
    let tree = Tree { root };

    let walk = tree.iter();
    assert_eq!(walk.spilled.len(), INLINE_DEPTH);
    assert!(walk.map(|(key, ())| *key).eq(0..KEYS));

    let walk = tree.iter_from(&5);
    assert_eq!(walk.spilled.len(), INLINE_DEPTH - 5);
    assert!(walk.map(|(key, ())| *key).eq(5..KEYS));
}

/// The greatest value of a subtree: the summary the tests below keep.
#[derive(Clone, Debug, PartialEq)]
struct Greatest(u64);

impl Summary<u64> for Greatest {
    fn of(value: &u64) -> Self {
        Greatest(*value)
    }

    fn join(&self, other: &Self) -> Self {
        Greatest(self.0.max(other.0))
    }
}

/// Whether every node under `link` keeps the summary its subtree's values make, answering that summary.
fn summaries_hold(link: Option<&Node<u64, u64, Greatest>>) -> Option<u64> {
    let node = link?;
    let mut greatest = node.payload;
    for child in [node.left.as_deref(), node.right.as_deref()] {
        if child.is_some() {
            greatest = greatest.max(summaries_hold(child)?);
        }
    }
    (node.summary == Greatest(greatest)).then_some(greatest)
}

/// A summarized map keeps on every node the summary of its subtree, through inserts, replacements and removals in any order, and every version keeps its own.
#[test]
fn an_ordered_maps_summaries_are_its_subtrees_values() {
    for seed in 0..8 {
        let mut draws = Draws(seed);
        let mut ordered = Ordered::<u64, Greatest>::default();
        let mut standard = BTreeMap::new();
        let mut versions = Vec::new();
        for step in 0..2_000 {
            let position = draws.next(300) as i64;
            match draws.next(4) {
                0 => assert_eq!(ordered.remove(position), standard.remove(&position)),
                _ => {
                    let value = draws.next(10_000);
                    ordered.insert(position, value);
                    standard.insert(position, value);
                }
            }
            if step % 400 == 0 {
                versions.push((ordered.clone(), standard.values().max().copied()));
            }
        }
        for (version, greatest) in versions
            .iter()
            .chain([&(ordered.clone(), standard.values().max().copied())])
        {
            assert_eq!(
                version.summary().map(|summary| summary.0),
                *greatest,
                "seed {seed}"
            );
            if version.is_empty() {
                continue;
            }
            assert!(
                summaries_hold(version.tree.root.as_deref()).is_some(),
                "seed {seed}: a node's summary is its subtree's"
            );
        }
    }
}

/// A rewrite passes over every subtree and value its summaries rule out, copies the paths to what it changes, and hands back nothing where it changes nothing.
#[test]
fn an_ordered_rewrite_visits_what_its_summaries_do_not_rule_out() {
    let mut ordered = Ordered::<u64, Greatest>::default();
    for position in 0..1_000 {
        let value = match position % 250 {
            7 => 5_000 + position as u64,
            _ => position as u64 % 100,
        };
        ordered.insert(position, value);
    }

    let mut visited = Vec::new();
    let rewritten = ordered
        .rewritten_where(
            |Greatest(greatest)| *greatest < 1_000,
            |position, value| {
                visited.push(position);
                Some(value + 1)
            },
        )
        .expect("the large values are rewritten");
    assert_eq!(visited, [7, 257, 507, 757]);
    assert_eq!(rewritten.get(257), Some(&5_258));
    assert_eq!(rewritten.get(256), Some(&56));
    assert_eq!(rewritten.summary(), Some(&Greatest(5_758)));
    assert!(summaries_hold(rewritten.tree.root.as_deref()).is_some());
    assert!(ordered.rewritten_where(|_| false, |_, _| None).is_none());
}
