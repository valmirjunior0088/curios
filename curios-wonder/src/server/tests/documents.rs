//! What the editor holds: a document by its address, and the text a check reads of a file open at two.

use {
    super::test_support::*,
    crate::server::*,
    lsp_types::Uri,
    std::{collections::BTreeMap, str::FromStr},
};

fn address(text: &str) -> Uri {
    Uri::from_str(text).expect("a plain address")
}

/// Of two documents open on one file, a check reads the one opened or edited last, each keeps its own text, and closing one leaves the file to the other.
#[test]
fn a_check_reads_the_document_edited_last_of_two_on_one_file() {
    let own = address("file:///scratch.crs");
    let other = address("file:///scratch%2Ecrs");
    let reads = |text: &str| BTreeMap::from([(scratch(), text.to_string())]);
    let mut documents = Documents::default();

    documents.open(own.clone(), 1, "one".to_string());
    documents.open(other.clone(), 1, "two".to_string());
    assert_eq!(documents.texts(), reads("two"));

    assert_eq!(
        documents.edit(&own, 2, "three".to_string()),
        Some(scratch())
    );
    assert_eq!(documents.texts(), reads("three"));
    assert_eq!(
        documents.addresses(&scratch()),
        [other.clone(), own.clone()]
    );
    assert_eq!(documents.at(&other).unwrap().source.text(), "two");

    documents.close(&own);
    assert_eq!(documents.texts(), reads("two"));
}

/// An address nothing is open at is neither edited nor closed, though another document is open on its file; and one that names no local file is not opened.
#[test]
fn an_address_nothing_is_open_at_moves_nothing() {
    let mut documents = overlay("one");
    let other = address("file:///scratch%2Ecrs");

    assert_eq!(documents.edit(&other, 2, "two".to_string()), None);
    assert!(documents.close(&other).is_none());
    assert_eq!(
        documents.open(address("untitled:one"), 1, "two".to_string()),
        None
    );
    assert_eq!(documents.texts(), overlay("one").texts());
    assert_eq!(documents.version(&address("file:///scratch.crs")), Some(1));
}

/// A list says the version of the text that was checked, and none at an address that holds another text than the one read.
#[test]
fn a_version_is_said_only_of_the_text_a_check_read() {
    let own = address("file:///scratch.crs");
    let other = address("file:///scratch%2Ecrs");
    let mut documents = Documents::default();
    documents.open(own.clone(), 4, "one".to_string());
    documents.open(other.clone(), 1, "one".to_string());
    assert_eq!(
        [documents.version(&own), documents.version(&other)],
        [Some(4), Some(1)]
    );

    documents.edit(&other, 2, "two".to_string());
    assert_eq!(
        [documents.version(&own), documents.version(&other)],
        [None, Some(2)]
    );
}
