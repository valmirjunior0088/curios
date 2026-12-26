use super::*;

/// An address prints without what stands ahead of its `@`, whatever its scheme and whatever a password is made of, and says that something follows its `?` and not what; an `@` in its path signs nobody in, and a place with no scheme is shown as it is.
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
        ("git@example.org:json", "git@example.org:json"),
        ("../json", "../json"),
    ] {
        let address = Address::from(written);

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

/// An address is asked over a network where its scheme says so, and a path, a file's address, a transport `git` is told to run and a host with no scheme each say no such thing.
#[test]
fn an_address_is_asked_over_the_scheme_it_states() {
    let network = ["https", "ssh"];

    for named in ["https://example.org/json", "SSH://example.org/json"] {
        assert!(Address::from(named).asked_over(&network), "{named}");
    }
    for unnamed in [
        "http://example.org/json",
        "file:///home/me/json",
        "/dev/zero",
        "../json",
        "ext::sh -c https://example.org",
        "git@example.org:json",
        "-https://example.org",
    ] {
        assert!(!Address::from(unnamed).asked_over(&network), "{unnamed}");
    }
}
