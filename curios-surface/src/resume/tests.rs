//! The rule put to every source of the tree, which holds nothing broken: no line within an item is one to resume at, and no margin ends a module. Then what a broken item may have declared: what its first word says, and what another item's head says where one may stand in the text skipped.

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
            "mod m {{\n    def first : Nat = 1;\n{}\n}}\n",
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

/// What the first broken item of `text`, or of an inline module it opens with, may have declared that nothing says.
fn lost(text: &str) -> Lost {
    fn first(module: &Module) -> Option<Lost> {
        module.items.iter().find_map(|item| match item {
            TopItem::Broken(broken) => Some(broken.lost),
            TopItem::Mod(TopMod {
                module: Some(module),
                ..
            }) => first(module),
            _ => None,
        })
    }
    let module = Module::parse(&Source::inline(text)).expect("a file's head reads");
    first(&module).unwrap_or_else(|| panic!("nothing broke in {text}"))
}

const NOTHING: Lost = Lost {
    names: false,
    witnesses: false,
    modules: false,
    members: false,
};
const A_NAME: Lost = Lost {
    names: true,
    ..NOTHING
};
const A_WITNESS: Lost = Lost {
    witnesses: true,
    ..NOTHING
};
const ANYTHING: Lost = Lost {
    names: true,
    witnesses: true,
    modules: true,
    members: false,
};
const MEMBERS: Lost = Lost {
    members: true,
    ..NOTHING
};

#[test]
fn a_broken_item_may_have_declared_what_its_first_word_does_where_its_name_was_not_read() {
    for (text, expected) in [
        ("use /std/{Nat, Str\n", A_NAME),
        ("pub use /std/{Nat, Str\n", A_NAME),
        ("satisfy Show(One) { show(x) => }\n", A_WITNESS),
        ("satisfy Show( { show(x) => x }\n", A_WITNESS),
        ("pub mod = area;\n", ANYTHING),
        ("def : Nat = 1;\n", A_NAME),
        ("pub struct : pub Type { a: Nat }\n", A_NAME),
        ("foreign : Nat;\n", A_NAME),
        ("induct : Type | a() end\n", A_NAME),
        ("concept (A: Type): Type { a: A }\n", A_NAME),
        ("test => 1;\n", NOTHING),
        // A `let` was written for a declaration, whose name is not known where no name is read, or where another word may be it.
        ("let (a, b) = p;\n", A_NAME),
        ("let mut b : Nat = 1;\n", A_NAME),
        ("pub let mut b : Nat = 1;\n", A_NAME),
        ("let _ = 1;\n", A_NAME),
        ("lte y : Nat = 1;\n", ANYTHING),
        ("pub lte y : Nat = 1;\n", ANYTHING),
    ] {
        assert_eq!(lost(text), expected, "{text}");
    }
}

#[test]
fn a_broken_item_whose_name_was_read_lost_the_members_of_its_namespace_and_nothing_else() {
    for (text, expected) in [
        ("pub def x : Nat = 1 1;\n", NOTHING),
        ("pub struct T: pub Type { a: Nat, b: }\n", NOTHING),
        ("test adds => 1 1;\n", NOTHING),
        ("let b : Nat = 1;\n", NOTHING),
        ("let b(n : Nat) -> Nat => n;\n", NOTHING),
        // A definition is an item at its word, so the one before it, its value left out, passes over neither.
        ("def x : Nat =\ndef y : Nat\n", NOTHING),
        (
            "pub induct Tree: pub Type | leaf() | node(Nat end\n",
            MEMBERS,
        ),
        (
            "pub concept Size(A: Type): pub Type { size: (A) -> }\n",
            MEMBERS,
        ),
        (
            "--- A tree.\npub induct Tree: pub Type | leaf() | node(Nat end\n",
            MEMBERS,
        ),
    ] {
        assert_eq!(lost(text), expected, "{text}");
    }
}

/// Another item's head may stand in the text skipped wherever an item could begin, and is read as one though a body may go on with its word: nothing there says which it is.
#[test]
fn a_head_that_may_stand_in_the_text_of_a_broken_item_adds_what_its_word_declares() {
    for (text, expected) in [
        // Past a `;`, a `}` and an `end` on its line.
        (
            "def x : Nat = 1 1; concept Y(A: Type): Type { a: A }\n",
            A_NAME,
        ),
        (
            "def x : Nat = 1 1; satisfy Show(One) { show(x) => x }\n",
            A_WITNESS,
        ),
        ("struct T: Type { a: } def y : Nat = 2;\n", A_NAME),
        (
            "induct T: Type | a(+) end satisfy Show(One) { show(x) => x }\n",
            Lost {
                witnesses: true,
                ..MEMBERS
            },
        ),
        // A `mod` written after it, which says that a file is the unit's.
        ("def x : Nat = 1 mod area\n", ANYTHING),
        // Within a bracket nothing closes.
        ("def x : Nat = f(1; def y : Nat = 2;\n", A_NAME),
        // Where the reading failed, a `;` left out.
        ("def x : Nat = 1 def y : Nat = 2;\n", A_NAME),
        // At the start of a line, where the module's first item shares its own and tells none by its margin.
        ("mod m { def x : Nat = 1 1;\ndef y : Nat = 2; }\n", A_NAME),
        // At the margin, where the reading passes over a word that commits to nothing.
        ("def x : Nat =\nsatisfy (a)\n", A_WITNESS),
        ("  def x : Nat =\nsatisfy (a)\n  ", A_WITNESS),
        // And deeper than the first item, where the word is never a body's.
        ("def x : Nat = 1 1;\n  pub def y : Nat = 2;\n", A_NAME),
        ("def x : Nat = 1 1;\n  use /std/{Nat};\n", A_NAME),
    ] {
        assert_eq!(
            lost(&format!("{text}def z : Nat = 3;\n")),
            expected,
            "{text}"
        );
    }
}

/// A word that heads an item is none where no item could begin: within a body, a string or a comment, and at the start of a line deeper than the module's first item, where a body's own `let` stands.
#[test]
fn a_word_that_heads_an_item_where_none_could_begin_adds_nothing() {
    for text in [
        "def x : Nat = 1 1 + let;\n",
        "def x : Nat = f(\"; let y : Nat = 2;\") 1;\n",
        "def x : Nat = 1 1; -- ; let y : Nat = 2;\n",
        "def x : Nat =\n    let a = 1;\n    let b = 2;\n    a b;\n",
    ] {
        assert_eq!(lost(text), NOTHING, "{text}");
    }
}
