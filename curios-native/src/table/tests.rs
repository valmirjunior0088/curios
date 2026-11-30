use super::*;

#[test]
fn tokens_are_unique_never_reused_and_clear_of_the_stdio_band() {
    let mut table: Table<u32> = Table::new();

    let a = table.mint(10);
    let b = table.mint(20);

    // Distinct live handles get distinct tokens...
    assert_ne!(a.bytes(), b.bytes());
    // ...and minted tokens never collide with stdin/stdout/stderr.
    assert_ne!(a.bytes(), Handle::Stdin.bytes());
    assert_ne!(a.bytes(), Handle::Stdout.bytes());
    assert_ne!(a.bytes(), Handle::Stderr.bytes());

    assert_eq!(table.get(&a), Some(&10));
    assert_eq!(table.get(&b), Some(&20));
}

#[test]
fn use_after_close_is_a_loud_miss_never_an_alias() {
    let mut table: Table<u32> = Table::new();

    let a = table.mint(10);
    // Closing removes the entry and hands the resource back.
    assert_eq!(table.remove(&a), Some(10));
    // Use-after-close misses; double-close is a clean miss, not an alias.
    assert_eq!(table.get(&a), None);
    assert_eq!(table.remove(&a), None);

    // A later mint never reuses the closed token (the counter never wraps), and the stale handle keeps missing rather than aliasing the new entry.
    let b = table.mint(99);
    assert_ne!(b.bytes(), a.bytes());
    assert_eq!(table.get(&a), None);
    assert_eq!(table.get(&b), Some(&99));
}

#[test]
fn stdio_handles_are_never_in_the_table() {
    let table: Table<u32> = Table::new();

    assert_eq!(table.get(&Handle::Stdin), None);
    assert_eq!(table.get(&Handle::Stdout), None);
    assert_eq!(table.get(&Handle::Stderr), None);
}
