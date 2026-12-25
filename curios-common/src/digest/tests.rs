//! The content digest, and the fingerprint that finishes into one.

use {super::*, std::hash::Hasher};

/// A fingerprint is the adapter between a producer that writes into a `Hasher` and a key that is spelled as a digest, so what was written has to decide what comes out.
#[test]
fn a_fingerprint_answers_for_what_was_written_into_it() {
    let fold = |bytes: &[u8]| {
        let mut fingerprint = Fingerprint::new();
        fingerprint.write(bytes);

        fingerprint.hex()
    };

    assert_eq!(fold(b"one"), fold(b"one"), "and it is a function");
    assert_ne!(fold(b"one"), fold(b"two"));
    assert_eq!(
        fold(b"one"),
        digest(b"one"),
        "and it is the same digest a record is checked with, since both are SHA-256 over what they were given"
    );
}

/// A digest read a buffer at a time is the digest of the bytes read: a reader longer than one buffer is fed whole, in order.
#[test]
fn a_digest_read_from_a_reader_is_the_digest_of_its_bytes() {
    let bytes = (0..100_000_u32)
        .map(|index| (index % 251) as u8)
        .collect::<Vec<_>>();

    assert_eq!(digest_from(&bytes[..]).unwrap(), digest(&bytes));
}

/// A frame is what separates one part from the next, so the same bytes split differently are two keys.
#[test]
fn the_same_bytes_split_into_different_parts_are_different_keys() {
    let fold = |parts: &[&str]| {
        let mut fingerprint = Fingerprint::new();
        for part in parts {
            fingerprint.feed(part);
        }

        fingerprint.hex()
    };

    assert_ne!(fold(&["ab", "c"]), fold(&["a", "bc"]));
    assert_ne!(fold(&["abc"]), fold(&["ab", "c"]));
    assert_eq!(
        fold(&["ab", "c"]),
        fold(&["ab", "c"]),
        "and it is a function"
    );
}

/// A part read from a reader is framed as the same part handed whole, however much of it one read takes, so a tree hashed as it is read spells the key it spelled held in memory.
#[test]
fn a_part_read_from_a_reader_is_framed_as_the_part_handed_whole() {
    let part = vec![7_u8; 3 * Fingerprint::READ + 5];
    let whole = |part: &[u8]| {
        let mut fingerprint = Fingerprint::new();
        fingerprint.feed("path");
        fingerprint.feed(part);

        fingerprint.hex()
    };
    let read = |part: &[u8]| {
        let mut fingerprint = Fingerprint::new();
        fingerprint.feed("path");

        fingerprint.fed_from(part.len() as u64, part).unwrap().hex()
    };

    assert_eq!(read(&part), whole(&part));
    assert_eq!(read(b""), whole(b""));
}

/// The frame states a length before the part is read, so a part that ends short of it or runs past it is refused, and no fingerprint is handed back for a frame its part did not fill.
#[test]
fn a_part_of_another_length_than_stated_is_refused() {
    let fed = |length: u64, part: &[u8]| {
        Fingerprint::new()
            .fed_from(length, part)
            .map(Fingerprint::hex)
    };

    assert!(matches!(fed(4, b"abc"), Err(Unfed::Misframed)));
    assert!(matches!(fed(2, b"abc"), Err(Unfed::Misframed)));
    assert!(matches!(fed(0, b"a"), Err(Unfed::Misframed)));
    assert!(fed(3, b"abc").is_ok());
}

/// A digest kept as its bytes is the digest a record spells in hex, and is read back from them.
#[test]
fn a_digest_kept_as_bytes_is_the_one_spelled_in_hex() {
    let kept = Digest::of(b"one");

    assert_eq!(kept.hex(), digest(b"one"));
    assert_eq!(Digest::from_bytes(*kept.as_bytes()), kept);
}

/// A digest's hex spelling reads back as the digest, and text of another length or alphabet reads as none.
#[test]
fn a_digest_reads_back_from_its_hex() {
    let digest = Digest::of(b"one");

    assert_eq!(Digest::from_hex(&digest.hex()), Some(digest));
    assert_eq!(Digest::from_hex(&super::digest(b"one")), Some(digest));
    assert_eq!(Digest::from_hex(&digest.hex()[1..]), None);
    assert_eq!(Digest::from_hex(&"g".repeat(64)), None);
    assert_eq!(Digest::from_hex(&"+1".repeat(32)), None);
    assert_eq!(Digest::from_hex(&"é".repeat(32)), None);
}

/// Text that spells no digest is told apart from no part at all, so a damaged record is never read as a name that holds nothing.
#[test]
fn a_part_whose_digest_does_not_read_is_no_absent_part() {
    let spelled = digest(b"part");

    assert_eq!(
        part_bytes(Some(&spelled)),
        Some(Some(*Digest::of(b"part").as_bytes()))
    );
    assert_eq!(part_bytes(None), Some(None));
    assert_eq!(part_bytes(Some("not a digest")), None);
}

/// What was made from some files stands while each holds what it did: the first that does not is named, one that cannot be read any more among them.
#[test]
fn the_first_file_that_holds_something_else_is_the_one_named() {
    let made_from =
        ["one", "two", "three"].map(|text| (PathBuf::from(text), digest(text.as_bytes())));

    let holding = |changed: &str, now: Option<&str>| {
        first_changed(&made_from, |path| match path == Path::new(changed) {
            true => now.map(|now| digest(now.as_bytes())),
            false => Some(digest(path.as_os_str().as_encoded_bytes())),
        })
    };

    assert_eq!(holding("two", Some("two")), None);
    assert_eq!(holding("two", Some("three")), Some(Path::new("two")));
    assert_eq!(holding("three", None), Some(Path::new("three")));
}
