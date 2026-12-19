//! The rule put to every source of the tree, which holds nothing broken: no line within an item is one to resume at, and no margin ends a module.

use {super::*, crate::format::test_support::*, curios_common::Source, std::path::Path};

#[test]
fn no_item_of_the_tree_holds_a_place_to_resume_at() {
    for (path, text) in sources_of_the_tree() {
        let read = parse_for_format(&Source::inline(&text)).expect("a source that parses");
        // A file's items are put to a module's rule too, since few of the tree stand in an inline one.
        for inline in [false, true] {
            holds_no_place(&path, &text, &read.module.items, &read.item_spans, inline);
        }
    }
}

/// No item of `items`, which stand at `spans`, holds a place to resume at, nor does one of an inline module among them.
fn holds_no_place(path: &Path, text: &str, items: &[TopItem], spans: &[Span], inline: bool) {
    for (item, span) in items.iter().zip(spans) {
        let place = places(
            Breakage {
                text,
                first: spans[0].start,
                began: span.start,
            },
            inline,
        )
        .next();

        assert!(
            place.is_none_or(|place| place >= span.end),
            "{}: the item at {} would be resumed within, at {place:?}",
            path.display(),
            span.start
        );
        if let TopItem::Mod(TopMod {
            module: Some(module),
            ..
        }) = item
        {
            holds_no_place(path, text, &module.items, &module.spans, true);
        }
    }
}

/// `text` with each line that begins outside a string at the margin.
fn at_the_margin(text: &str) -> String {
    let mut moved = String::new();
    let mut rest = text;
    while let Some(char) = rest.chars().next() {
        let extent = match comment_extent(rest).or_else(|| literal_extent(rest)) {
            Some(extent) => extent,
            None => char.len_utf8(),
        };
        let (read, after) = rest.split_at(extent);
        moved.push_str(read);
        rest = match read.ends_with('\n') {
            true => after.trim_start_matches([' ', '\t']),
            false => after,
        };
    }

    moved
}

/// A module's `}` ends it, and no line that stands nearer the margin than its first item: each source reads the same within one, its lines at the margin.
#[test]
fn a_source_of_the_tree_reads_the_same_at_the_margin_of_a_closed_module() {
    let mut read = 0;
    for (path, text) in sources_of_the_tree() {
        // A program's final term is no module's.
        let Ok(whole) = text.parse::<Module>() else {
            continue;
        };
        let within = format!(
            "mod m {{\n    let first : Nat = 1;\n{}\n}}\n",
            at_the_margin(&text)
        )
        .parse::<Module>()
        .unwrap_or_else(|error| panic!("{}: {}", path.display(), error.format()));

        let [
            TopItem::Mod(TopMod {
                module: Some(module),
                ..
            }),
        ] = within.items.as_slice()
        else {
            panic!("{}: one module is written", path.display());
        };
        assert!(module.items[1..] == whole.items, "{}", path.display());
        read += 1;
    }

    assert!(read > 0);
}
