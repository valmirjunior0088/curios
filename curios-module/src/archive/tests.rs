//! A resolver map read back from its stored entries.

use {super::*, std::collections::HashMap};

/// Entries whose keys do not rise, which no map writes, are refused rather than read as the map their later entries make.
#[test]
fn stored_entries_whose_keys_do_not_rise_are_refused() {
    let read = |entries: Vec<(u32, &'static str)>| {
        <SortedEntries as Proxy<HashMap<u32, &str>>>::from_archivable(entries)
    };

    assert_eq!(
        read(vec![(1, "a"), (2, "b")]),
        Ok(HashMap::from([(1, "a"), (2, "b")]))
    );
    for entries in [vec![(1, "a"), (1, "b")], vec![(2, "b"), (1, "a")]] {
        assert_eq!(
            read(entries).err().as_deref(),
            Some("a stored map names a key that does not rise past the one before it")
        );
    }
}
