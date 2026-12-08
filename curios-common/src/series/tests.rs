use super::*;

#[test]
fn no_items_are_nothing() {
    assert_eq!(series(&[] as &[&str], "and"), "");
}

#[test]
fn one_item_stands_alone() {
    assert_eq!(series(&["a"], "and"), "a");
}

#[test]
fn two_items_are_joined_by_the_conjunction() {
    assert_eq!(series(&["a", "b"], "or"), "a or b");
}

#[test]
fn the_items_before_the_last_are_joined_by_commas() {
    assert_eq!(series(&["a", "b", "c"], "and"), "a, b and c");
}

#[test]
fn an_item_holding_the_conjunction_puts_a_comma_before_it() {
    assert_eq!(
        series(&["a alone", "b and c as one group"], "and"),
        "a alone, and b and c as one group"
    );
}
