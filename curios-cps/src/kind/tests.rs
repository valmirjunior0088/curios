use super::*;

/// A row's slot takes what it is declared at and nothing else, a literal and a function among what it refuses: a row of constants is built at the start, whatever arm it stands in, and each slot casts what it is given there. The uniform slot casts nothing and takes everything.
#[test]
fn a_slot_takes_the_kind_it_is_declared_at_alone() {
    let (own, other) = (RowId(0), RowId(1));
    let kinds = [
        Kind::Number,
        Kind::Float,
        Kind::Bytes,
        Kind::List,
        Kind::Tuple,
        Kind::Row(own),
        Kind::Row(other),
        Kind::Function(1),
        Kind::Function(2),
    ];
    for (slot, taken) in [
        (Slot::Tag, vec![Kind::Number]),
        (Slot::Nat, vec![Kind::Number]),
        (Slot::Flt, vec![Kind::Float]),
        (Slot::List, vec![Kind::List]),
        (Slot::Closure(1), vec![Kind::Function(1)]),
        (Slot::Row(own), vec![Kind::Row(own)]),
        (Slot::Opaque, kinds.to_vec()),
    ] {
        let takes = kinds
            .into_iter()
            .filter(|kind| Place::Slot(slot).takes(*kind))
            .collect::<Vec<_>>();
        assert_eq!(takes, taken, "{slot:?}");
    }
}

/// A binder that states a word refuses the three constructions, which no register holds, and takes a function: a proof's binder may state a word where a run hands it one.
#[test]
fn a_binder_stated_a_word_refuses_constructions_alone() {
    let word = Place::Binder(BinderShape::Word);
    for kind in [Kind::List, Kind::Tuple, Kind::Row(RowId(0))] {
        assert!(!word.takes(kind), "{kind}");
    }
    for kind in [Kind::Number, Kind::Float, Kind::Bytes, Kind::Function(1)] {
        assert!(word.takes(kind), "{kind}");
    }
}
