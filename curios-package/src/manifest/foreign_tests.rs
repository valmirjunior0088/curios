//! A manifest's foreign rows and host tables: a carried or fetched module, one delivery a row, the exports it answers, and what the browser and native tables serve.

use {super::test_support::*, super::*, curios_common::test_support::*};

/// The two deliveries a provider states, each under its handle, and the table naming which declaration each export answers.
#[test]
fn foreign_rows_state_a_carried_module_or_a_fetched_one() {
    let Manifest::Package(package) = parse(
        r#"
            name = "crypto"

            [foreign.sha2.native]
            path = "foreign/libsha2.wasm"
            hash = "f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

            [foreign.sha2.answers]
            "digest/sha256" = "SHA256_Digest"

            [foreign.blake3]
            native = { url = "https://example.com/libblake3.wasm", hash = "f1:fedcba9876543210fedcba9876543210fedcba9876543210fedcba9876543210" }
        "#,
    ) else {
        panic!("a package");
    };

    assert_eq!(
        package.foreign["sha2"]
            .native
            .as_ref()
            .map(|native| native.module.clone()),
        Some(Module::Filed(PathBuf::from("foreign/libsha2.wasm")))
    );
    assert_eq!(
        package.foreign["sha2"]
            .answers
            .get("/crypto/digest/sha256")
            .map(String::as_str),
        Some("SHA256_Digest")
    );
    assert_eq!(
        package.foreign["blake3"]
            .native
            .as_ref()
            .map(|native| native.module.clone()),
        Some(Module::Fetched(
            Address::parse("https://example.com/libblake3.wasm").unwrap()
        ))
    );
}

/// A row answers its own package's declarations: each is named from the package's root, so a claim on another package's row, or on the standard library's, has no spelling. A path a manifest once wrote in full is refused with the spelling it has now, and one that leads elsewhere with why it names nothing here.
#[test]
fn an_export_answers_a_declaration_named_from_its_own_package() {
    const ROW: &str = "name = \"crypto\"\n\n[foreign.sha2.native]\npath = \"m.wasm\"\nhash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"\n\n[foreign.sha2.answers]\n";

    for (claim, expected) in [
        ("/crypto/digest/sha256", "write `digest/sha256`"),
        ("/std/rand/rand_word", "is no declaration of `/crypto`"),
        ("/other/give", "is no declaration of `/crypto`"),
        ("/cryptography/give", "is no declaration of `/crypto`"),
        ("digest//sha256", "it is empty"),
        ("digest/let", "it is a keyword"),
        ("../other/give", "it is no identifier"),
    ] {
        let refusal = refuse(&format!("{ROW}\"{claim}\" = \"answer\"\n"));

        assert!(refusal.contains(expected), "{claim}: {refusal}");
    }
}

/// A declaration is answered once across a package's providers: a second that names an export for it is refused where the manifest is read, naming both, in the order their handles are read, since nothing chooses between two answers. Within a provider the table is keyed by declaration, so one cannot state two.
#[test]
fn a_declaration_two_rows_answer_is_refused() {
    const PIN: &str =
        "hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"";
    let row = |name: &str, export: &str| {
        format!(
            "[foreign.{name}.native]\npath = \"{name}.wasm\"\n{PIN}\n\n[foreign.{name}.answers]\n\"digest/sha256\" = \"{export}\"\n\n"
        )
    };

    let refusal = refuse(&format!(
        "name = \"crypto\"\n\n{}{}",
        row("sha2", "SHA256_Digest"),
        row("other", "digest")
    ));

    assert!(
        refusal.contains(
            "`other` and `sha2` both name an export that answers `/crypto/digest/sha256`"
        ),
        "{refusal}"
    );
}

/// Every wrong combination of a delivery's fields, each refused by name rather than by whichever shape was tried second.
#[test]
fn a_foreign_row_states_one_delivery_and_no_half_of_another() {
    const PIN: &str =
        "hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"";

    for (row, expected) in [
        (
            format!("path = \"m.wasm\"\nurl = \"https://e.com/m.wasm\"\n{PIN}"),
            "never both",
        ),
        (PIN.to_string(), "names no file"),
        ("".to_string(), "names no file"),
        // Stated for a carried module too: the tree holding it need not be pinned, so this is the delivery the hash is load-bearing for.
        ("path = \"m.wasm\"".to_string(), "states no `hash`"),
        ("url = \"https://e.com/m.wasm\"".to_string(), "states no `hash`"),
        (
            format!("url = \"e.com/m.wasm\"\n{PIN}"),
            "address with no protocol\n  an address names one",
        ),
        (
            format!("path = \"../outside.wasm\"\n{PIN}"),
            "no plain relative path",
        ),
        (
            "url = \"https://e.com/m.wasm\"\nhash = \"c1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"".to_string(),
            "names no hash scheme",
        ),
    ] {
        let row = row.as_str();
        let refusal = refuse(&format!(
            "name = \"crypto\"\n\n[foreign.sha2.native]\n{row}\n"
        ));

        assert!(refusal.contains(expected), "{row:?} reported {refusal}");
    }
}

/// A row states its module in the native target's table, and one with no such table links nothing: refused where the manifest is read, saying where a module goes.
#[test]
fn a_foreign_row_with_no_delivery_says_where_one_goes() {
    let refusal = refuse("name = \"crypto\"\n\n[foreign.sha2]\n");

    assert!(
        refusal.contains("names no module\n  state `[foreign.sha2.native]`"),
        "{refusal}"
    );
}

/// A row's browser table names its gateway and the files the page serves beside it, and a row may state it alone: what each target links is optional, and a target reaching a row without its table is refused where it links.
#[test]
fn a_browser_table_names_a_gateway_and_what_its_page_serves() {
    let Manifest::Package(package) = parse(
        r#"
            name = "clock"

            [foreign.dom.browser]
            path = "web/dom.js"
            hash = "f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

            [foreign.dom.browser.static]
            "app" = "build/app"
            "logo.png" = "art/logo.png"
        "#,
    ) else {
        panic!("a package");
    };

    let row = &package.foreign["dom"];
    assert!(row.native.is_none());
    let gateway = row.browser.as_ref().expect("a browser table");
    assert_eq!(
        gateway.delivery.module,
        Module::Filed(PathBuf::from("web/dom.js"))
    );
    assert_eq!(
        gateway.statics,
        BTreeMap::from([
            ("app".to_string(), PathBuf::from("build/app")),
            ("logo.png".to_string(), PathBuf::from("art/logo.png")),
        ])
    );
    assert_eq!(row.delivery(Target::Browser), Some(&gateway.delivery));
    assert_eq!(row.delivery(Target::Native), None);
}

/// The page holds `index.html`, `index.js` and `index.wasm` for itself, so no package's file may stand at one: a static key, a carried gateway's path and a fetched gateway's `<row>.js` are each refused where the manifest is read.
#[test]
fn the_page_s_own_names_are_refused() {
    const PIN: &str =
        "hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"";

    for (name, table) in [
        (
            "dom",
            format!(
                "path = \"web/dom.js\"\n{PIN}\n\n[foreign.dom.browser.static]\n\"index.js\" = \"own.js\""
            ),
        ),
        ("dom", format!("path = \"index.html\"\n{PIN}")),
        (
            "index",
            format!("url = \"https://e.com/gateway.js\"\n{PIN}"),
        ),
    ] {
        let refusal = refuse(&format!(
            "name = \"clock\"\n\n[foreign.{name}.browser]\n{table}\n"
        ));

        assert!(
            refusal.contains("the page holds that path for itself"),
            "{table:?} reported {refusal}"
        );
    }
}

/// A page path may begin with a dot, as `.well-known` does, where the package keeps what is served there under another name.
#[test]
fn a_page_path_that_begins_with_a_dot_is_served_from_another_name() {
    let Manifest::Package(package) = parse(
        r#"
            name = "clock"

            [foreign.dom.browser]
            path = "web/dom.js"
            hash = "f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

            [foreign.dom.browser.static]
            ".well-known" = "well-known"
        "#,
    ) else {
        panic!("a package");
    };

    let gateway = package.foreign["dom"].browser.as_ref();
    assert_eq!(
        gateway.expect("a browser table").statics,
        BTreeMap::from([(".well-known".to_string(), PathBuf::from("well-known"))])
    );
}

/// Both sides of a `static` entry are plain relative paths naming something, and what a package keeps under a name that begins with a dot is no file a page serves.
#[test]
fn a_static_entry_names_plain_paths_to_what_the_package_does_not_hide() {
    const PIN: &str =
        "hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"";

    for (entry, expected) in [
        ("\"../up\" = \"art\"", "no plain relative path"),
        ("\"art\" = \"/etc\"", "no plain relative path"),
        ("\"\" = \"art\"", "an empty page path"),
        ("\"art\" = \"\"", "an empty package path"),
        (
            "\"art\" = \".curios/native\"",
            "begins with a dot, as `.curios` does",
        ),
        (
            "\"x\" = \".git/config\"",
            "begins with a dot, as `.git` does",
        ),
        ("\"x\" = \"web/.env\"", "begins with a dot, as `.env` does"),
    ] {
        let refusal = refuse(&format!(
            "name = \"clock\"\n\n[foreign.dom.browser]\npath = \"web/dom.js\"\n{PIN}\n\n[foreign.dom.browser.static]\n{entry}\n"
        ));

        assert!(refusal.contains(expected), "{entry:?} reported {refusal}");
    }
}

/// A path has one spelling, so every other spelling of it is refused wherever a row names a file of its package: a module's and a gateway's `path`, and both sides of a `static` entry. `index.html/` is among them, a second spelling of a name the page holds.
#[test]
fn a_second_spelling_of_a_path_is_refused_wherever_a_row_names_one() {
    const PIN: &str =
        "hash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"";

    for (spelled, expected) in [
        ("", "empty"),
        ("a//m", "its empty segment"),
        ("a/m/", "its empty segment"),
        ("a/./m", "its `.` is no plain relative path"),
        ("/m", "its leading `/`"),
        ("index.html/", "its empty segment"),
    ] {
        for table in [
            format!("[foreign.m.native]\npath = \"{spelled}\"\n{PIN}"),
            format!("[foreign.m.browser]\npath = \"{spelled}\"\n{PIN}"),
            format!(
                "[foreign.m.browser]\npath = \"m.js\"\n{PIN}\n\n[foreign.m.browser.static]\n\"{spelled}\" = \"art\""
            ),
            format!(
                "[foreign.m.browser]\npath = \"m.js\"\n{PIN}\n\n[foreign.m.browser.static]\n\"art\" = \"{spelled}\""
            ),
        ] {
            let refusal = refuse(&format!("name = \"clock\"\n\n{table}\n"));

            assert!(
                refusal.starts_with("invalid path"),
                "{table:?} reported {refusal}"
            );
            assert!(refusal.contains(expected), "{table:?} reported {refusal}");
        }
    }
}

/// A file a page serves is the browser's concern, so the native table takes no `static`.
#[test]
fn the_native_table_serves_nothing() {
    let refusal = refuse(
        "name = \"clock\"\n\n[foreign.dom.native]\npath = \"dom.wasm\"\nhash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"\n\n[foreign.dom.native.static]\n\"a\" = \"b\"\n",
    );

    assert!(refusal.contains("static"), "{refusal}");
}

/// A manifest still written as rows of `[[foreign]]` meets the reader's own refusal: an array is written where a table is read.
#[test]
fn providers_written_as_rows_are_refused_as_an_array() {
    let refusal = refuse("name = \"crypto\"\n\n[[foreign]]\nname = \"sha2\"\n");

    assert_eq!(
        refusal,
        "invalid value\n  written: an array\n  `foreign` is a table"
    );
}

/// A fetched module is the cabinet's to answer for wherever it is read: over an empty cabinet it is refused `not fetched`, and one edited in the cabinet is refused as no longer hashing to its name, each at its row and naming `curios curate`, which fetches it again; the one filed whole is read.
#[test]
fn a_fetched_module_is_read_only_where_the_cabinet_holds_it() {
    let root = Temporary::new("manifest", "fetched-module");
    fs::create_dir_all(&root).unwrap();
    let cabinet = Cabinet::of(&root, None);
    let bytes = b"\0asm\x01\0\0\0";
    let delivery = Delivery {
        module: Module::Fetched(Address::parse("https://reader:s3cret@example/m.wasm").unwrap()),
        hash: FileHash::of_bytes(bytes),
    };
    let read = || {
        delivery
            .bytes("m", Target::Native, &root, &cabinet)
            .map_err(|refused| refused.render())
    };

    let missing = read().expect_err("an empty cabinet");
    assert!(missing.starts_with("not fetched\n"), "{missing}");

    let filed = cabinet.foreign(&delivery.hash);
    fs::create_dir_all(filed.parent().unwrap()).unwrap();
    fs::write(&filed, b"\0asm\x01\0\0\0\0").unwrap();
    let altered = read().expect_err("an entry edited in the cabinet");
    assert!(altered.starts_with("hash mismatch\n"), "{altered}");
    assert!(
        altered.contains("the module filed for it in the cabinet no longer hashes to its name"),
        "{altered}"
    );

    for refusal in [&missing, &altered] {
        assert!(
            refusal.contains("the foreign module `m` is fetched from `https://example/m.wasm`"),
            "{refusal}"
        );
        assert!(refusal.contains("├─ try; curios curate"), "{refusal}");
    }

    fs::write(&filed, bytes).unwrap();
    assert_eq!(read().expect("the module filed whole"), bytes);
}

/// A provider's handle is what `curios pin` takes, a name as a package's is: `_` names nothing, and a word of the language is no name.
#[test]
fn a_provider_under_no_name_is_refused() {
    let naming = |handle: &str| {
        format!(
            "name = \"crypto\"\n\n[foreign.{handle}.native]\npath = \"m.wasm\"\nhash = \"f1:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"\n"
        )
    };

    for (handle, reason) in [("_", "it names nothing"), ("let", "it is a keyword")] {
        let refusal = refuse(&naming(handle));
        assert!(refusal.contains(reason), "{handle}: {refusal}");
    }
    parse(&naming("sha2"));
}
