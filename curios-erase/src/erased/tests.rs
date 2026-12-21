//! How an erased unit's index is stored: each name by the rank of the form at its place.

use {super::*, crate::test_support::*, curios_archive::Proxy};

/// An erased form nothing reads, its bytes standing for it.
fn form(byte: u8) -> Rc<Form> {
    Rc::new(Form {
        erased: Deferred::stored(vec![byte]),
        digest: None,
    })
}

// A unit is stored by each form's rank, so a name declared where it holds none has no rank, and its place taken for one would be another form's rank or none's.
#[test]
#[should_panic(expected = "holds a form at the place it declares")]
fn a_name_declared_where_a_unit_holds_no_form_has_no_rank() {
    let mut index = ErasedIndex::default();
    index.items.insert(0, form(0));
    index.items.insert(1, form(1));
    for (name, at) in [("a", 0), ("b", 1), ("c", 2)] {
        index.declared.insert(nominal(name), at);
    }

    Ranking::to_archivable(&index);
}
