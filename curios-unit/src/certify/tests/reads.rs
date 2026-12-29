//! What is lent of a declaration: what erasure records a part it read by, the digest of it, and what lending it costs a walk.

use {
    super::test_support::*,
    crate::*,
    curios_cert::{Body, Environment, Signature, test_support::*},
    curios_common::fill,
    curios_core::{Build, Global, Term, UniverseContext, looks},
    std::collections::BTreeSet,
};

/// A lender of one body, whatever name is asked for.
struct Unfolding<'a>(Body<'a>);

impl Environment for Unfolding<'_> {
    fn signature(&self, _: &Global) -> Option<Signature<'_>> {
        None
    }

    fn body(&self, _: &Global) -> Option<Body<'_>> {
        Some(self.0)
    }

    fn believed(&self, _: &Global) -> bool {
        false
    }

    fn reached(&self, _: &Global) -> Vec<Global> {
        Vec::new()
    }
}

/// A body is handed over at an instance that states its scheme whole and at no other, so two apart in how many levels or how many sorts that is are apart to a reader, whatever they unfold to: a read of one stands over neither of the others.
#[test]
fn a_body_is_digested_with_the_counts_an_instance_states_it_by() {
    let value = Term::type_ground();
    let digests = [(0, 0), (1, 0), (0, 1)].map(|(parameter_count, quality_count)| {
        let universes = UniverseContext {
            parameter_count,
            quality_count,
            constraints: Vec::new(),
        };
        let lender = Unfolding(Body {
            value: Some(&value),
            value_sort: None,
            recursion: None,
            universes: &universes,
        });

        lent_digest(&lender, &global("scheme"), true)
            .expect("a body digests")
            .expect("the lender lends it")
    });

    assert_eq!(BTreeSet::from(digests).len(), 3, "each is told apart");
}

/// `wide`, a type of as many binders as `${binders}` spells, and the definitions `${readers}` spells.
const WIDE: &str = r#"
#{value_sort = Type}
def /wide: Type =
    ${binders}#NatType;

${readers}
"#;

/// `reader${reader}`, which names `wide` and answers a number.
const READER: &str = r#"
def /reader${reader}: #NatType =
    ((t: Type) => 0)(/wide);
"#;

/// How many nodes a walk looks at of a module declaring [`WIDE`] at `binders` binders, and `readers` definitions that name it.
fn looks_of(binders: usize, readers: usize) -> u64 {
    let binders = "(n: #NatType) -> ".repeat(binders);
    let readers = (0..readers)
        .map(|reader| fill!(READER, reader))
        .collect::<String>();
    let module = read_module(&fill!(WIDE, binders, readers));
    let before = looks();
    walked(&module);

    looks() - before
}

/// What a name opens to a judgment is gathered once a walk, however many judgments ask, so what a reader of an item costs does not follow the item's size. The control is that the walk of the item itself does.
#[test]
fn an_item_is_walked_once_however_many_judgments_name_it() {
    let [(narrow, narrow_readers), (wide, wide_readers)] = [8, 800].map(|binders| {
        let few = looks_of(binders, 4);

        (few, looks_of(binders, 8) - few)
    });

    assert!(
        wide > narrow + 800,
        "the item is walked: {narrow} and {wide}"
    );
    assert_eq!(narrow_readers, wide_readers);
}
