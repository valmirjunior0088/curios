use {
    super::*,
    curios_common::test_support::*,
    std::{
        ffi::OsStr,
        fs,
        os::unix::{self, ffi::OsStrExt, net::UnixListener},
    },
};

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("hash", name);

    for (path, contents) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// A well-formed `c1:` digest, round-tripping through the spelling it was written as.
#[test]
fn a_c1_hash_parses() {
    let spelling = format!("c1:{}", "0123456789abcdef".repeat(4));
    let hash = TreeHash::parse(&spelling).expect("a well-formed c1 hash");

    assert_eq!(hash.to_string(), spelling);
}

#[test]
fn an_unknown_scheme_is_refused() {
    let refusal = TreeHash::parse(&format!("c2:{}", "a".repeat(64)))
        .expect_err("a scheme this compiler does not know")
        .to_string();

    assert!(refusal.contains("names no hash scheme"), "{refusal}");
}

/// A bare digest with no scheme is the same refusal: the prefix is what lets two schemes verify during a transition, so it is never optional.
#[test]
fn a_scheme_less_digest_is_refused() {
    let refusal = TreeHash::parse(&"a".repeat(64))
        .expect_err("a digest with no scheme")
        .to_string();

    assert!(refusal.contains("names no hash scheme"), "{refusal}");
}

#[test]
fn a_short_digest_is_refused() {
    let refusal = TreeHash::parse("c1:abc")
        .expect_err("a digest of the wrong length")
        .to_string();

    assert!(refusal.contains("64 lowercase hex digits"), "{refusal}");
}

/// Uppercase is refused rather than folded, because the hash is a cabinet key and two spellings of one digest would be two directories.
#[test]
fn an_uppercase_digest_is_refused() {
    let refusal = TreeHash::parse(&format!("c1:{}", "A".repeat(64)))
        .expect_err("an uppercase digest")
        .to_string();

    assert!(refusal.contains("64 lowercase hex digits"), "{refusal}");
}

/// A pin is spelled as its tree's hash with the mark of its `rev` after it, reads back as itself, and is held to the `rev` it was taken at alone. The mark is the first digits of the digest `sha256sum` states of the revision's text.
#[test]
fn a_pin_is_held_to_the_rev_it_was_taken_at() {
    let tree = TreeHash::parse(&format!("c1:{}", "a".repeat(64))).expect("a well-formed c1 hash");
    let pin = TreePin::of(tree.clone(), "abc123");

    assert_eq!(pin.to_string(), format!("{tree}:6ca13d52ca70c883"));
    let read = TreePin::parse(&pin.to_string()).expect("a pin as it is spelled");
    assert_eq!(read, pin);
    assert_eq!(read.tree, tree);
    assert!(read.held_to("abc123").is_ok());

    let unmarked = TreePin::parse(&tree.to_string()).expect("a tree's hash alone");
    assert_eq!(unmarked.to_string(), tree.to_string());
    for (pin, rev, why) in [
        (&read, "abc124", "was taken at another `rev`"),
        (&read, "", "was taken at another `rev`"),
        (&unmarked, "abc123", "does not say at which `rev`"),
    ] {
        let refusal = pin.held_to(rev).expect_err(why).to_string();
        assert!(refusal.contains(why), "{rev}: {refusal}");
    }
}

/// What stands after a tree's digest is a mark whole or is refused: short, long, in uppercase, empty, or with more after it.
#[test]
fn a_malformed_mark_is_refused() {
    let tree = format!("c1:{}", "a".repeat(64));

    for mark in [
        "",
        "6ca13d52ca70c88",
        "6ca13d52ca70c8833",
        "6CA13D52CA70C883",
        "6ca13d52ca70c883:",
        "6ca13d52ca70c883:6ca13d52ca70c883",
    ] {
        let refusal = TreePin::parse(&format!("{tree}:{mark}"))
            .expect_err(mark)
            .to_string();

        assert!(
            refusal.contains("16 lowercase hex digits"),
            "{mark}: {refusal}"
        );
    }
}

/// **The hash.** A delivered tree verifies under `c1:`, and the same contents hash the same wherever they sit.
#[test]
fn one_tree_hashes_one_way() {
    let files = &[
        ("curios.toml", "name = \"json\"\n"),
        ("lib.crs", "pub mod parse"),
        ("parse/lexer.crs", "pub let token : Type = Type;"),
    ];

    let left = tree("hash-left", files);
    let right = tree("hash-right", files);

    let hash = TreeHash::of(&left).expect("a tree of regular files");

    assert_eq!(hash, TreeHash::of(&right).expect("the same tree elsewhere"));
    assert_eq!(TreeHash::parse(&hash.to_string()), Ok(hash));
}

/// **The scheme's bytes.** `c1:` is held to a digest computed apart from this crate: SHA-256 over each file in the order of its path, as the path's length and bytes and then the contents' length and bytes, each length a little-endian `u64`. A hash outlives any implementation, and one that moved would unpin every lock written under it.
#[test]
fn a_tree_under_c1_hashes_to_the_digest_computed_apart() {
    let files = tree(
        "hash-literal",
        &[
            ("parse/lexer.crs", "pub let token : Type = Type;"),
            ("curios.toml", "name = \"json\"\n"),
            ("lib.crs", "pub mod parse"),
        ],
    );

    assert_eq!(
        TreeHash::of(&files).unwrap().to_string(),
        "c1:88d41611ef60b083d5447ab26019e270a94e9ddc1157b4a62629ad602dd3002e"
    );
}

/// A tampered byte is a different tree, which is the whole point of accepting by hash.
#[test]
fn a_tampered_byte_is_a_different_hash() {
    let before = tree("hash-before", &[("lib.crs", "pub let x : Type = Type;")]);
    let after = tree("hash-after", &[("lib.crs", "pub let x : Type = Typo;")]);

    assert_ne!(
        TreeHash::of(&before).unwrap(),
        TreeHash::of(&after).unwrap()
    );
}

/// Both halves are length-framed, so moving a boundary between a path and its contents is a different tree.
///
/// Unframed, `ab` holding `c` and `a` holding `bc` feed the digest the identical byte sequence — two trees, one cabinet key.
#[test]
fn a_moved_boundary_is_a_different_hash() {
    let left = tree("hash-frame-left", &[("ab", "c")]);
    let right = tree("hash-frame-right", &[("a", "bc")]);

    assert_ne!(TreeHash::of(&left).unwrap(), TreeHash::of(&right).unwrap());
}

/// A tree is its files: an empty directory leaves no trace, because nothing about it could be delivered.
#[test]
fn an_empty_directory_leaves_no_trace() {
    let bare = tree("hash-bare", &[("lib.crs", "")]);
    let padded = tree("hash-padded", &[("lib.crs", "")]);
    fs::create_dir_all(padded.join("empty/deeper")).unwrap();

    assert_eq!(TreeHash::of(&bare).unwrap(), TreeHash::of(&padded).unwrap());
}

/// A name that is not UTF-8 is refused: the scheme spells paths in UTF-8, and a name it could only spell by replacing bytes is one two different files could share. Asked of the name alone, so no filesystem has to agree to hold such a name first.
#[test]
fn a_name_that_is_not_utf8_is_refused() {
    let name = OsStr::from_bytes(b"\xff.crs");

    let refusal = spelled(name, &Path::new("tree").join(name))
        .expect_err("a delivered tree may hold no name that is not UTF-8")
        .render();
    assert!(refusal.contains("spell no UTF-8"), "{refusal}");
}

/// A symlink in a delivered tree is refused: followed it reaches outside the tree, recorded it hashes a path whose meaning depends on where it is unpacked.
#[test]
fn a_symlink_in_a_delivered_tree_is_refused() {
    let root = tree("hash-symlink", &[("lib.crs", "")]);
    unix::fs::symlink("lib.crs", root.join("alias.crs")).unwrap();

    let refusal = TreeHash::of(&root)
        .map(|_| ())
        .expect_err("a delivered tree may hold no symlink")
        .render();
    assert!(
        refusal.starts_with("symbolic link\n│  a delivered tree may hold none\n"),
        "{refusal}"
    );
    assert!(refusal.ends_with("alias.crs"), "{refusal}");
}

/// Of two links the first by its name is the one a refusal names, whichever was made first: a directory lists its entries in an order of its own.
#[test]
fn a_tree_of_two_links_is_refused_for_the_first_by_name() {
    for (name, links) in [("ab", ["a.crs", "b.crs"]), ("ba", ["b.crs", "a.crs"])] {
        let root = tree(&format!("two-links-{name}"), &[("lib.crs", "")]);
        for link in links {
            unix::fs::symlink("lib.crs", root.join(link)).unwrap();
        }

        let refusal = TreeHash::of(&root)
            .map(|_| ())
            .expect_err("a delivered tree may hold no symlink")
            .render();
        assert!(refusal.ends_with("a.crs"), "{refusal}");
    }
}

/// What is neither a regular file nor a directory is refused before it is opened: a pipe would be read until a writer came. Its path must fit a socket's address, about a hundred bytes.
#[test]
fn a_special_file_in_a_delivered_tree_is_refused() {
    let root = tree("special", &[("lib.crs", "")]);
    let _bound = UnixListener::bind(root.join("s")).unwrap();

    let refusal = TreeHash::of(&root)
        .map(|_| ())
        .expect_err("a delivered tree may hold no socket")
        .render();
    assert!(
        refusal.starts_with("special file\n│  a delivered tree may hold none\n"),
        "{refusal}"
    );
    assert!(refusal.ends_with("/s"), "{refusal}");
}

/// A tree that holds a `.curios` is refused as it lies on the disk, wherever in it that stands. The control's name holds it within a longer one.
#[test]
fn products_in_a_delivered_tree_are_refused() {
    TreeHash::of(&tree("no-products", &[(".curios-notes/x", "")])).expect("a tree of sources");

    for (name, place) in [("at-the-root", ".curios"), ("beneath", "base/.curios")] {
        let root = tree(name, &[("lib.crs", ""), (&format!("{place}/x"), "")]);

        let refusal = TreeHash::of(&root)
            .map(|_| ())
            .expect_err("a delivered tree may hold no `.curios`")
            .render();
        assert!(refusal.starts_with("products in a tree\n"), "{refusal}");
        assert!(refusal.ends_with(&format!("/{place}")), "{refusal}");
    }
}

/// A tree that holds a repository is refused as it lies on the disk, so one filed before a delivery refused it is held by nobody. The control holds the same names apart.
#[test]
fn a_repository_in_a_delivered_tree_is_refused() {
    let apart = tree(
        "apart",
        &[("HEAD", ""), ("a/refs/x", ""), ("b/commondir", "")],
    );
    TreeHash::of(&apart).expect("a tree that holds no repository");

    for (name, files, sign) in [
        (
            "directory",
            [("lib.crs", ""), ("src/.git/config", "")],
            "src/.git",
        ),
        ("named", [("lib.crs", ""), (".git", "")], "/.git"),
        ("bare", [("src/HEAD", ""), ("src/refs/x", "")], "src/HEAD"),
        ("linked", [("HEAD", ""), ("commondir", "")], "/HEAD"),
    ] {
        let root = tree(name, &files);

        let refusal = TreeHash::of(&root)
            .map(|_| ())
            .expect_err("a delivered tree may hold no repository")
            .render();
        assert!(
            refusal.starts_with("repository in a tree\n│  a delivered tree may hold none\n"),
            "{refusal}"
        );
        assert!(refusal.ends_with(sign), "{refusal}");
    }
}
