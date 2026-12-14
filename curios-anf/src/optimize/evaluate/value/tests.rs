use super::*;

fn bits(list: &ListWindow) -> Vec<bool> {
    list.elements()
        .iter()
        .map(|element| element.bool_().expect("the list holds booleans"))
        .collect()
}

/// Two lists that extend one hold each its own elements, and the one they extend holds what it held: the second finds the first's element past the end and writes its own in a copy.
#[test]
fn two_extensions_of_one_list_hold_each_its_own() {
    let base = ListWindow::new(vec![Value::Bool(true)]);
    assert_eq!(base.extension(1), 1);
    let first = base.extended(vec![Value::Bool(false)]);
    assert_eq!(base.extension(1), 2, "something has extended it");
    let second = base.extended(vec![Value::Bool(true)]);

    assert_eq!(bits(&base), [true]);
    assert_eq!(bits(&first), [true, false]);
    assert_eq!(bits(&second), [true, true]);
}

/// A window short of its elements' end is copied to be extended, and one that reaches it is extended where it stands.
#[test]
fn a_window_is_extended_in_place_only_where_it_reaches_the_end() {
    let list = ListWindow::new([true, false, false].map(Value::Bool).to_vec());
    let (head, rest) = (list.window(0, 2).unwrap(), list.window(1, 2).unwrap());
    assert_eq!((head.extension(1), rest.extension(1)), (3, 1));

    assert_eq!(
        bits(&head.extended(vec![Value::Bool(true)])),
        [true, false, true]
    );
    assert_eq!(
        bits(&rest.extended(vec![Value::Bool(true)])),
        [false, false, true]
    );
    assert_eq!(bits(&list), [true, false, false]);
}
