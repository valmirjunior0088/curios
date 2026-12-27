//! The size order over shapes: what a tag identifies, and what carries a decrease.

use {
    super::*,
    curios_common::Qualifier,
    curios_core::{Atom, Free, Global, Size},
};

/// Two data over the same parts are of one size, whatever built each, and what holds a datum and more is larger. A proof is told by its constructor: it is no datum over the same parts, and no other family's proof, though one name spells both constructors.
#[test]
fn a_datum_is_told_by_what_it_holds_and_a_proof_by_its_constructor() {
    let part = Shape::Atom(Free::local(0, Some("part")));
    let datum = Shape::node(Tag::Datum, [part.clone()]);
    let wider = Shape::node(Tag::Datum, [part.clone(), datum.clone()]);
    let proof = |family: &str| {
        let family = Global::Authored(Qualifier::from([family]));
        Shape::node(Tag::Proof(family, Atom::from("c")), [part.clone()])
    };

    assert_eq!(part.against(&datum), Size::Less);
    assert_eq!(datum.against(&datum), Size::Same);
    assert_eq!(datum.against(&wider), Size::Less);
    assert_eq!(wider.against(&datum), Size::Unknown);

    assert_eq!(proof("Held").against(&proof("Held")), Size::Same);
    assert_eq!(proof("Held").against(&proof("Kept")), Size::Unknown);
    assert_eq!(proof("Held").against(&datum), Size::Unknown);
    assert_eq!(proof("Held").against(&wider), Size::Unknown);
    assert_eq!(datum.against(&proof("Held")), Size::Unknown);
}
