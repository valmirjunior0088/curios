use super::*;

fn anchor(name: &str) -> Anchor {
    Anchor::of(Anchored::Declaration(Qualifier::from([name])))
}

/// Two anchors of one declaration are one allocation, and anchors order by what they anchor.
#[test]
fn an_anchor_is_one_allocation_for_what_it_anchors() {
    assert_eq!(anchor("same"), anchor("same"));
    assert!(ptr::eq(
        anchor("same").anchored(),
        anchor("same").anchored()
    ));
    assert!(anchor("a") < anchor("b"));
    assert_ne!(anchor("same"), Anchor::of(Anchored::Entry));
}
