//! Where each contextual word that heads an item was read: what the tree keeps of `test`, `concept` and `satisfy` where each stands as a word, the word alone.

use crate::*;

/// What a word's place covers of its text, `None` where the item was built rather than read.
fn spelled(word: &WordAt) -> Option<&str> {
    word.span()
        .map(|span| &span.source.text()[span.start..span.end])
}

const ITEMS: &str = r#"concept Sized(T: Type): Type { size: (T) -> Type }

satisfy Sized(Type) { size(t) => t }

test holds => Type;
"#;

/// Each item a contextual word heads keeps where the word was read, the word alone; a reserved word, `let`, `induct` or `struct`, is one wherever it stands, and no item keeps one.
#[test]
fn each_item_keeps_where_its_contextual_word_was_read() {
    let module = ITEMS.parse::<Module>().unwrap();
    let [
        TopItem::Concept(concept),
        TopItem::Witness(witness),
        TopItem::Test(test),
    ] = module.items.as_slice()
    else {
        panic!("a concept, a witness and a test are written");
    };

    assert_eq!(spelled(&concept.word), Some("concept"));
    assert_eq!(spelled(&witness.word), Some("satisfy"));
    assert_eq!(spelled(&test.word), Some("test"));
}
