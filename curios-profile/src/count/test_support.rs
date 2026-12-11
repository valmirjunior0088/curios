//! What the counter's own suite reads of it with no recorder listening: the process's two totals, and a way to begin counting.

use {super::*, std::sync::atomic::Ordering};

/// Count every allocation from here to the end of the process.
pub fn count_allocations() {
    begin_counting();
}

/// Bytes taken while counting, counting each reallocation's growth once and never decreasing.
pub fn allocated_bytes() -> usize {
    ALLOCATED.load(Ordering::Relaxed)
}

/// Trips through the allocator while counting, never decreasing.
pub fn allocation_count() -> usize {
    ALLOCATIONS.load(Ordering::Relaxed)
}
