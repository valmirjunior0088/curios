//! What the `document` subcommand writes, end to end: the bundle under `.curios/`, its layout, and the override.
//!
//! The record itself is covered in `curios/src/tests/document.rs`; this decides what the *subcommand* does with it — where the pages land, that a link from one page reaches another, that `--std` documents the standard library the compiler embeds, and that a package without a library is refused by name.

use {
    curios::CABINET,
    curios_common::test_support::*,
    std::{
        fs,
        os::unix,
        path::Path,
        process::{Command, Output},
    },
};

/// A directory of its own, shared with no other test and gone with it.
fn temporary(name: &str) -> Temporary {
    Temporary::new("cli-document", name)
}

fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().expect("a file written has a parent"))
        .expect("the test's directory is made");
    fs::write(path, contents).expect("the test's file is written");
}

/// A package with a described library of two modules, the child documented on its `mod`.
fn project(name: &str) -> Temporary {
    let root = temporary(name);

    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"shapes\"\ndescription = \"Shapes & their areas.\"\n"
        ),
    );
    write(
        &root,
        "lib.crs",
        concat!(
            "use /std/{Nat}\n\n",
            "--- Points.\npub mod geometry\n\n",
            "--- A shape.\npub induct Shape: pub Type\n| circle(Nat)\nend\n\n",
            "pub def area(s: Shape) -> Nat =>\n    match s | circle(r) => r * r end;\n",
        ),
    );
    write(
        &root,
        "geometry.crs",
        "use /std/{Nat}\nuse /shapes/{Shape}\n\npub def unit: Shape =\n    Shape/circle(1);\n",
    );

    root
}

/// Run the compiler in `root`, with the arguments given.
fn curios(root: &Path, arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .args(arguments)
        .output()
        .expect("run the compiler")
}

#[test]
fn document_writes_the_bundle_among_the_products() {
    let root = project("store");

    let output = curios(&root, &["document"]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(output.stdout.is_empty(), "the status line is stderr's");
    let status = String::from_utf8_lossy(&output.stderr);
    assert!(
        status.contains("Wrote `/shapes`: .curios/documentation/shapes/index.html"),
        "success names the landing page: {status}"
    );

    let bundle = root.join(".curios/documentation/shapes");
    // The landing page is the root module's page: the description, then what the root exposes, a declaration of its own whole.
    let landing = fs::read_to_string(bundle.join("index.html")).expect("a landing page");
    assert!(
        landing.contains(r#"<h1><span class="sep">/</span>shapes</h1>"#),
        "{landing}"
    );
    assert!(
        landing.contains("Shapes &#38; their areas."),
        "the manifest's description, escaped: {landing}"
    );
    assert!(landing.contains("href=\"geometry.crs.html\""), "{landing}");
    assert!(landing.contains("id=\"Shape\""), "{landing}");
    assert!(landing.contains("id=\"Shape/circle\""), "{landing}");
    assert!(
        landing.contains("<p class=\"prose\">A shape.</p>"),
        "{landing}"
    );
    assert!(
        landing.contains("<a class=\"type\" href=\"index.html#Shape\">Shape</a>"),
        "a signature links a name declared in the unit: {landing}"
    );
    assert!(
        landing.contains("<span class=\"type\">Nat</span>"),
        "a name outside the unit is painted by what it is, not linked: {landing}"
    );

    let geometry =
        fs::read_to_string(bundle.join("geometry.crs.html")).expect("the child module's page");
    assert!(
        geometry.contains("<p class=\"lead\">Points.</p>"),
        "{geometry}"
    );
    assert!(
        geometry.contains("<a class=\"type\" href=\"index.html#Shape\">Shape</a>"),
        "a link reaches the root's page from a sibling: {geometry}"
    );
    assert!(bundle.join("static/style.css").is_file());
    assert!(bundle.join("static/fonts/geist.woff2").is_file());
    assert!(
        fs::read_dir(bundle.join("static"))
            .expect("the static files")
            .all(|entry| entry.expect("a static file").path().extension() != Some("js".as_ref())),
        "a bundle holds no script"
    );
}

#[test]
fn output_names_another_directory() {
    let root = project("output");
    let site = root.join("site");

    let output = curios(&root, &["document", "-o", "site"]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(site.join("index.html").is_file());
    assert!(site.join("geometry.crs.html").is_file());
    assert!(
        !root.join(".curios/documentation").exists(),
        "`.curios/` holds nothing when the pages went elsewhere"
    );
}

/// The standard library the compiler was built with, documented off the prelude it embeds into the directory `--std` names.
#[test]
fn the_standard_library_documents_into_the_directory_std_names() {
    let root = temporary("std");
    fs::create_dir_all(&root).unwrap();

    let output = curios(&root, &["document", "--std", "site"]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let site = root.join("site");
    let landing = fs::read_to_string(site.join("index.html")).expect("a landing page");
    assert!(
        landing.contains(r#"<h1><span class="sep">/</span>std</h1>"#),
        "{landing}"
    );
    assert!(
        landing.contains("The standard library"),
        "the library's description: {landing}"
    );
    assert!(landing.contains("href=\"Result.crs.html\""), "{landing}");
    let result = fs::read_to_string(site.join("Result.crs.html")).expect("a module's page");
    // A declaration that is a module too is whole on the page of its path, its constructor anchored under the joint alone.
    assert!(result.contains("id=\"/success\""), "{result}");
    // A nested module's page climbs back to the bundle's static files and the landing page.
    let future = fs::read_to_string(site.join("Io/Future.crs.html")).expect("a nested page");
    assert!(
        future.contains("href=\"../static/style.css\"")
            && future.contains("href=\"../index.html\""),
        "{future}"
    );
    assert!(
        !root.join(".curios").exists(),
        "the standard library has no package, so nothing is written under `.curios/`"
    );
}

#[test]
fn a_package_without_a_library_is_refused_by_name() {
    let root = temporary("no-library");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"tool\"\n"
        ),
    );
    write(&root, "exe.crs", "/std/print(\"hi\")\n");

    let output = curios(&root, &["document"]);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("no library\n│  `document` takes a library\n│  `tool` declares none\n└─ [error] curios.toml"),
        "{stderr}"
    );
    assert!(!root.join(".curios/documentation").exists());
}

/// Pages are not written through a link the project holds in their place; a place `--output` names takes them.
#[test]
fn pages_are_not_written_through_a_link() {
    let root = project("linked");
    write(&root, "elsewhere/index.html", "mine");
    fs::create_dir_all(root.join(".curios/documentation")).unwrap();
    unix::fs::symlink("../../elsewhere", root.join(".curios/documentation/shapes")).unwrap();

    let refused = curios(&root, &["document"]);
    let said = String::from_utf8_lossy(&refused.stderr);
    assert!(!refused.status.success(), "{said}");
    assert!(
        said.contains("symbolic link")
            && said.contains("`--output`")
            && said.contains("[error] .curios/documentation/shapes"),
        "{said}"
    );
    let elsewhere = fs::read_to_string(root.join("elsewhere/index.html")).unwrap();
    assert_eq!(elsewhere, "mine");

    let named = curios(&root, &["document", "--output", "site"]);
    assert!(named.status.success(), "{named:?}");
}

/// Pages are written where `--output` names, through the link it is, and not through one beneath it, before any of them; one on the way to no page holds nothing up.
#[test]
fn pages_are_not_written_through_a_link_beneath_the_directory_named() {
    let root = project("beneath");
    write(&root, "elsewhere/style.css", "mine");
    fs::create_dir(root.join("site")).unwrap();
    unix::fs::symlink("../elsewhere", root.join("site/static")).unwrap();
    unix::fs::symlink("site", root.join("named")).unwrap();

    for output in ["site", "named"] {
        let refused = curios(&root, &["document", "--output", output]);
        let said = String::from_utf8_lossy(&refused.stderr);

        assert!(!refused.status.success(), "{said}");
        assert!(
            said.contains("symbolic link") && said.contains(&format!("{output}/static")),
            "{said}"
        );
        assert!(!root.join("site/index.html").exists());
    }

    fs::rename(root.join("site/static"), root.join("site/kept")).unwrap();
    let written = curios(&root, &["document", "--output", "named"]);

    assert!(written.status.success(), "{written:?}");
    assert!(root.join("site/static/style.css").exists());
    let elsewhere = fs::read_to_string(root.join("elsewhere/style.css")).unwrap();
    assert_eq!(elsewhere, "mine");
}
