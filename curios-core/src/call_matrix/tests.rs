use crate::*;

/// A parameter every use of which is seen and that is applied nowhere is stated, as applying nothing, so a summary holding one is filed; only a part that uses every parameter otherwise states nothing.
#[test]
fn a_parameter_applied_nowhere_is_stated() {
    let nowhere = PartApplications::new(Vec::new(), vec![Some(Vec::new())], Vec::new());
    let otherwise = PartApplications::new(Vec::new(), vec![None], Vec::new());

    assert!(!nowhere.states_nothing());
    assert!(otherwise.states_nothing());
    assert!(!Applications::new(vec![nowhere]).states_nothing());
    assert!(Applications::new(vec![otherwise]).states_nothing());
}

/// What a matrix claims is read entry by entry, and a matrix retaining some of its entries claims what they did and nothing elsewhere: the two a reader of a group's calls erases by.
#[test]
fn an_entry_retained_claims_what_it_claimed_and_the_rest_nothing() {
    let mut matrix = CallMatrix::unknown(2, 2);
    matrix.set(0, 0, Size::Less);
    matrix.set(1, 0, Size::Same);
    matrix.set(1, 1, Size::Same);

    assert_eq!(
        matrix.claimed().collect::<Vec<_>>(),
        vec![(0, 0, Size::Less), (1, 0, Size::Same), (1, 1, Size::Same)]
    );
    let retained = matrix.retained(|row, column| row == column);
    assert_eq!(
        retained.claimed().collect::<Vec<_>>(),
        vec![(0, 0, Size::Less), (1, 1, Size::Same)]
    );
    assert_eq!((retained.rows(), retained.columns()), (2, 2));
}
