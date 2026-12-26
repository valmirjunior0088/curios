use super::*;

/// An address prints without what stands ahead of its `@`, whatever its scheme and whatever a password is made of, and says that something follows its `?` and not what; an `@` in its path signs nobody in.
#[test]
fn an_address_prints_without_what_signs_its_reader_in() {
    for (written, shown) in [
        ("https://example.org/json", "https://example.org/json"),
        ("https://t0ken@example.org/json", "https://example.org/json"),
        ("HTTP://me:p@ss@example.org", "HTTP://example.org"),
        (
            "https://me:it's@example.org/json",
            "https://example.org/json",
        ),
        (
            "ftps://ci:s3cret@example.org/m.wasm",
            "ftps://example.org/m.wasm",
        ),
        (
            "https://example.org/m.wasm?token=t0ken",
            "https://example.org/m.wasm?…",
        ),
        (
            "https://me@example.org/m?next=https://a@b/#top",
            "https://example.org/m?…#top",
        ),
        ("https://example.org/m?", "https://example.org/m?"),
        (
            "https://example.org/@me/json",
            "https://example.org/@me/json",
        ),
        ("ssh://git@example.org/json", "ssh://example.org/json"),
    ] {
        let address = Address::parse(written).unwrap();

        assert_eq!(address.to_string(), shown);
        assert_eq!(address.written(), written);
    }
}

/// A text that holds addresses, a manifest's line or what a transport said, keeps every place where it stood: an address ends at the quote it was opened by, and nothing outside one is masked.
#[test]
fn a_text_masks_what_its_addresses_state() {
    for (text, shown) in [
        (
            r#"dep = { git = "https://me:it's@example.org/json?t=1",rev="HEAD@{1}" }"#,
            r#"dep = { git = "https://*******@example.org/json?***",rev="HEAD@{1}" }"#,
        ),
        (
            "unable to access 'https://cret@127.0.0.1:1/dep/': refused",
            "unable to access 'https://****@127.0.0.1:1/dep/': refused",
        ),
        (
            "`https://example.org/json` by me@example.org",
            "`https://example.org/json` by me@example.org",
        ),
    ] {
        assert_eq!(masked(text), shown);
        assert_eq!(masked(text).len(), text.len());
    }
}

/// An address names its protocol, and a text that names none is no address, whatever a program would make of it: a host and a path, a path alone, a host alone, a transport `git` is told to run, and an option. The same place under a protocol is one.
#[test]
fn an_address_names_its_protocol() {
    for (bare, whole) in [
        ("git@example.org:json", "ssh://git@example.org/json"),
        ("example:json", "ssh://example/json"),
        ("../json", "file:///home/me/json"),
        ("/home/me/sources/json", "file:///home/me/sources/json"),
        ("example.org/m.wasm", "https://example.org/m.wasm"),
        (
            "me:s3cret@example.org/m.wasm",
            "https://me:s3cret@example.org/m.wasm",
        ),
        ("://example.org/m.wasm", "https://example.org/m.wasm"),
        (
            "ext::sh -c https://example.org",
            "git+ssh://example.org/json",
        ),
        ("--output=https://example.org", "https://example.org"),
    ] {
        let refused = Address::parse(bare).expect_err(bare).to_string();

        assert!(
            refused.starts_with("address with no protocol"),
            "{bare}: {refused}"
        );
        assert!(!refused.contains(bare), "{refused}");
        assert_eq!(Address::parse(whole).expect(whole).written(), whole);
    }
}

/// An address is asked over a network where its scheme says so, however it is cased.
#[test]
fn an_address_is_asked_over_the_scheme_it_states() {
    let network = ["https", "ssh"];

    for named in ["https://example.org/json", "SSH://example.org/json"] {
        assert!(
            Address::parse(named).unwrap().asked_over(&network),
            "{named}"
        );
    }
    for unnamed in ["http://example.org/json", "file:///home/me/json"] {
        assert!(
            !Address::parse(unnamed).unwrap().asked_over(&network),
            "{unnamed}"
        );
    }
}
