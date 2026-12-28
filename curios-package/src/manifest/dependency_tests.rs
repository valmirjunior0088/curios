//! A manifest's dependency rows: named by a path, live or pinned, told by the one source each states, and the columns a fetchable row must state.

use {super::test_support::*, super::*, curios_common::fill};

/// A dependency key is a canonical name too, and earns the same refusal.
#[test]
fn a_dependency_named_by_no_path_is_refused() {
    let refusal = refuse(
        r#"
            name = "json"

            [dependencies]
            "my-org" = { member = true }
        "#,
    );

    assert!(refusal.contains("no name a path could spell"), "{refusal}");
}

/// The standard library is in scope with no row, so a row of its name could only replace it, under every package of the program: it is refused wherever a row is written, and whatever it names.
#[test]
fn a_dependency_named_as_the_standard_library_is_refused() {
    for manifest in [
        "name = \"json\"\n[dependencies]\nstd = { path = \"../std\" }",
        "name = \"json\"\n[dependencies]\nstd = { member = true }",
        "name = \"json\"\n[dependencies]\nstd = { git = \"https://e\", rev = \"abc\", hash = \"c1:x\" }",
        "compiler = \"0.1.0\"\nmembers = [\"json\"]\n[catalog]\nstd = { path = \"../std\" }",
    ] {
        let refusal = refuse(manifest);
        assert!(
            refusal.contains("reserved name") && refusal.contains("needs no row"),
            "{manifest}: {refusal}"
        );
    }
}

/// The library is what every package is compiled over, so its own manifest names none: a row is refused where it is written, whatever it names, and the same row stands in any other package.
#[test]
fn a_dependency_of_the_standard_library_is_refused() {
    for row in [
        "json = { path = \"../json\" }",
        "json = { member = true }",
        &format!(
            "json = {{ git = \"https://e\", rev = \"abc\", hash = \"c1:{}\" }}",
            "0".repeat(64)
        ),
    ] {
        let refused = refused(&format!("name = \"std\"\n[dependencies]\n{row}"));
        let refusal = refused.said.to_string();
        assert!(
            refusal.contains("misplaced dependency")
                && refusal.contains("and depends on no package"),
            "{row}: {refusal}"
        );
        assert_eq!(
            refused.at,
            crate::At::Entry(vec!["dependencies".into(), "json".into()]),
            "{row}"
        );

        let elsewhere = format!("name = \"app\"\n[dependencies]\n{row}");
        assert!(elsewhere.parse::<Manifest>().is_ok(), "{elsewhere}");
    }
}

/// There is no string shorthand: a revision is an opaque string, so a bare one could not be told from a source.
#[test]
fn a_string_shorthand_row_is_refused() {
    let refusal = refuse(
        r#"
            name = "json"

            [dependencies]
            http = "1.0"
        "#,
    );

    assert!(refusal.contains("`http` is a table"), "{refusal}");
}

/// Live code has no pin, so a marker row carrying one is refused rather than ignored.
#[test]
fn a_pin_on_a_live_row_is_refused() {
    let refusal = refuse(
        r#"
            name = "json"

            [dependencies]
            base = { member = true, rev = "abc123" }
        "#,
    );

    assert!(refusal.contains("takes no `rev`"), "{refusal}");
}

/// A fetchable row states both columns beside its source: the instruction that resolves it, and the criterion that accepts it; and a row that states no source names nothing to resolve.
#[test]
fn a_fetchable_row_missing_a_column_is_refused() {
    for (row, missing) in [
        (r#"{ git = "https://e", hash = "c1:x" }"#, "requires `rev`"),
        (r#"{ git = "https://e", rev = "abc" }"#, "requires `hash`"),
        (r#"{ rev = "abc", hash = "c1:x" }"#, "names no source"),
        ("{}", "names no source"),
    ] {
        let refusal = refuse(&format!("name = \"json\"\n[dependencies]\nhttp = {row}"));
        assert!(refusal.contains(missing), "{row}: {refusal}");
    }
}

/// The hash's scheme is checked where the hash is written, not where it is verified.
#[test]
fn a_malformed_hash_is_refused() {
    let refusal = refuse(
        r#"
            name = "json"

            [dependencies]
            http = { git = "https://e", rev = "abc", hash = "sha256:beef" }
        "#,
    );

    assert!(refusal.contains("names no hash scheme"), "{refusal}");
}

/// A repository's address names its protocol, in a package's row and in a catalog's: a text that names none is refused where the manifest is read, and the same row with its protocol is read.
#[test]
fn a_repository_with_no_protocol_is_refused() {
    let digest = "a".repeat(64);
    for (table, bare, whole) in [
        (
            "dependencies",
            "git@example.org:json",
            "ssh://git@example.org/json",
        ),
        ("dependencies", "example:json", "ssh://example/json"),
        ("dependencies", "../json", "file:///home/me/json"),
        ("catalog", "/home/me/json", "file:///home/me/json"),
    ] {
        let head = match table {
            "catalog" => concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nmembers = []"
            ),
            _ => "name = \"app\"",
        };
        let manifest = |address: &str| {
            fill!(
                "${head}\n\n[${table}]\njson = { git = \"${address}\", rev = \"abc\", hash = \"c1:${digest}\" }\n",
                head,
                table,
                address,
                digest
            )
        };
        let refusal = refuse(&manifest(bare));

        assert!(
            refusal.starts_with("address with no protocol\n"),
            "{refusal}"
        );
        parse(&manifest(whole));
    }
}

/// A dash in a `git` address or a `rev` is ordinary.
#[test]
fn a_dash_inside_a_fetchable_column_is_ordinary() {
    let Manifest::Package(package) = parse(&fill!(
        r#"
            name = "json"

            [dependencies]
            http = { git = "https://example/a-b", rev = "release-1.2", hash = "c1:${digest}" }
        "#,
        digest = "a".repeat(64)
    )) else {
        panic!("a manifest declaring `name` is a package");
    };

    assert!(package.dependencies.contains_key("http"));
}

/// A row's source is the one key of `git`, `path`, `member` and `catalog` it states: a second is refused, naming both, and a marker written anything but `true` names a source and denies it.
#[test]
fn a_row_states_one_source() {
    for (row, expected) in [
        (
            r#"{ git = "https://e", path = "../e", rev = "abc", hash = "c1:x" }"#,
            "conflicting fields\n  this row states `git` beside `path`",
        ),
        (
            "{ member = true, catalog = true }",
            "conflicting fields\n  this row states `catalog` beside `member`",
        ),
        (
            "{ member = false }",
            "invalid value\n  written: `false`\n  `member` is `true`",
        ),
        (
            r#"{ catalog = "yes" }"#,
            "invalid value\n  written: `\"yes\"`\n  `catalog` is a boolean",
        ),
        (
            r#"{ path = "../e", rev = "abc" }"#,
            "surplus field\n  this row's source is `path`\n  that source takes no `rev`",
        ),
    ] {
        let refusal = refuse(&format!("name = \"json\"\n[dependencies]\nhttp = {row}"));
        assert!(refusal.starts_with(expected), "{row}: {refusal}");
    }
}
