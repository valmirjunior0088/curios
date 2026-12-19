//! The rule put to every source of the tree, which holds nothing broken: no line within an item is one to resume at.

use {super::*, crate::format::test_support::*, curios_common::Source};

#[test]
fn no_item_of_the_tree_holds_a_place_to_resume_at() {
    for (path, text) in sources_of_the_tree() {
        let read = parse_for_format(&Source::inline(&text)).expect("a source that parses");
        let Some(first) = read.item_spans.first() else {
            continue;
        };
        for item in &read.item_spans {
            let place = places_past(Breakage {
                text: &text,
                first: first.start,
                began: item.start,
            })
            .next();

            assert!(
                place.is_none_or(|place| place >= item.end),
                "{}: the item at {} would be resumed within, at {place:?}",
                path.display(),
                item.start
            );
        }
    }
}
