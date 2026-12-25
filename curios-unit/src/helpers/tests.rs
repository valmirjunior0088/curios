use super::*;

/// A walk has helpers where it has gone on for what they cost and has twice that to go, whether by many declarations or by a few long ones, and none where it is done or nearly.
#[test]
fn helpers_join_a_walk_with_enough_left_to_share() {
    let after = Duration::from_millis;

    for (elapsed, done, of, joined) in [
        // Just begun, however much there is.
        (after(1), 0, 4000, false),
        (after(49), 100, 4000, false),
        // Many short declarations.
        (after(50), 100, 4000, true),
        (after(50), 100, 300, true),
        (after(50), 100, 299, false),
        // A few long ones.
        (after(400), 1, 5, true),
        // One, before anything is finished.
        (after(400), 0, 5, true),
        // One declaration left is the walk's, however long the others took.
        (after(9000), 4, 5, false),
        (after(9000), 5, 5, false),
    ] {
        assert_eq!(
            is_worth_joining(elapsed, done, of),
            joined,
            "{done} of {of} in {elapsed:?}"
        );
    }
}
