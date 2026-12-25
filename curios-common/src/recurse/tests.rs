use super::*;

/// Where the stack stands, to be compared with where it stands elsewhere.
fn here() -> usize {
    let local = 0_u8;
    std::ptr::from_ref(&local).addr()
}

/// How far from its caller a walk `bracket` runs stands, on a thread of `stack` bytes.
fn apart(stack: usize, bracket: fn(fn() -> usize) -> usize) -> usize {
    std::thread::Builder::new()
        .stack_size(stack)
        .spawn(move || here().abs_diff(bracket(here)))
        .expect("the thread starts")
        .join()
        .expect("the walk returns")
}

/// The outermost walk on a thread of the size Rust gives one runs where its caller stands: a reserve such a thread could not meet would map a segment and give it back around each. On a thread short of the reserve it runs on a segment, the thread an eighth of the default so that it is one: the C library hands a new thread the stack an ended one left where that is no more than four times what is asked.
#[test]
fn an_outermost_walk_takes_no_segment_on_a_thread_of_the_default_size() {
    assert!(apart(2 << 20, recurse) < 64 << 10);
    assert!(apart(256 << 10, recurse) > 64 << 10);
}

/// A stage takes one segment on a thread with less room than half of one, and a stage begun within it takes no other.
#[test]
fn a_stage_begun_within_a_stage_takes_no_segment() {
    assert!(apart(2 << 20, grown) > 64 << 10);
    assert!(grown(|| here().abs_diff(grown(here))) < 64 << 10);
}
