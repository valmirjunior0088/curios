use {
    super::*,
    curios_common::test_support::*,
    std::{fs, os::unix},
};

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("govern", name);

    for (path, source) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// A package with no umbrella over it governs itself, and is its own governing root.
#[test]
fn a_lone_package_governs_itself() {
    let root = tree(
        "govern-lone",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"json\"\n"
                ),
            ),
            ("lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root, None).expect("a package governs the directory it is in");

    assert_eq!(governing.package.name, "json");
    assert!(governing.umbrella.is_none());
    assert!(same_directory(&governing.root, &root));
    assert_eq!(governing.manifest, root.join("curios.toml"));
}

/// **A subdirectory of a package is that package.** The nearest manifest governs, so a command run in a directory holding modules rather than a manifest means the package whose directory holds it — and names the manifest it found there.
#[test]
fn a_subdirectory_of_a_package_is_governed_by_that_package() {
    let root = tree(
        "govern-subdirectory",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"json\"\n"
                ),
            ),
            ("lib.crs", "pub mod parse"),
            ("parse/lexer.crs", ""),
        ],
    );

    for directory in ["parse", "."] {
        let governing = Governing::of(&root.join(directory), None).expect("the package above");

        assert_eq!(governing.package.name, "json", "{directory}");
        assert!(same_directory(&governing.directory, &root), "{directory}");
        assert_eq!(governing.manifest, root.join("curios.toml"), "{directory}");
    }
}

/// The first manifest found decides, so a package nested in another's directory governs its own directory and everything under it.
#[test]
fn a_nested_package_governs_its_own_directory() {
    let root = tree(
        "govern-nested",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"json\"\n"
                ),
            ),
            ("lib.crs", ""),
            (
                "tools/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"tools\"\n"
                ),
            ),
            ("tools/lib.crs", ""),
            ("tools/src/extra.crs", ""),
        ],
    );

    for directory in ["tools", "tools/src"] {
        let governing = Governing::of(&root.join(directory), None).expect("the nearer package");

        assert_eq!(governing.package.name, "tools", "{directory}");
    }
}

/// A directory with no manifest at or above it is governed by nothing, and the refusal names where the walk began, since that is where the reader stood.
#[test]
fn a_directory_no_manifest_is_above_is_governed_by_nothing() {
    let root = tree("govern-nowhere", &[("scratch.crs", "")]);

    let refusal = Governing::of(&root, None)
        .map(|_| ())
        .expect_err("no manifest at or above the tree")
        .render();
    assert!(
        refusal.contains("no `curios.toml` in this directory or any directory above it"),
        "{refusal}"
    );
    assert!(
        refusal.ends_with(&format!("└─ [error] {}", root.display())),
        "{refusal}"
    );
}

/// An umbrella governs what it enumerates, and its directory is where `.curios/` goes.
#[test]
fn an_umbrella_governs_a_member_it_enumerates() {
    let root = tree(
        "govern-member",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"json\", \"tools/cli\"]\n"
                ),
            ),
            ("json/curios.toml", "name = \"json\"\n"),
            ("json/lib.crs", ""),
            ("tools/cli/curios.toml", "name = \"cli\"\n"),
            ("tools/cli/lib.crs", ""),
        ],
    );

    // Enumeration may point deep, which is what gives deep organization with a flat manifest.
    for (member, name) in [("json", "json"), ("tools/cli", "cli")] {
        let governing = Governing::of(&root.join(member), None).expect("an enumerated member");

        assert_eq!(governing.package.name, name);
        assert!(governing.umbrella.is_some(), "{member} is enumerated");
        assert!(same_directory(&governing.root, &root), "{member}");
    }
}

/// Enumeration bounds the walk: a package sitting inside an umbrella's tree that the umbrella does not list is governed by nothing above it.
#[test]
fn an_umbrella_governs_nothing_it_does_not_enumerate() {
    let root = tree(
        "govern-unenumerated",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"json\"]\n"
                ),
            ),
            ("json/curios.toml", "name = \"json\"\n"),
            ("json/lib.crs", ""),
            (
                "scratch/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"scratch\"\n"
                ),
            ),
            ("scratch/lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root.join("scratch"), None).expect("an unenumerated package");

    assert!(governing.umbrella.is_none());
    assert!(same_directory(&governing.root, &root.join("scratch")));
}

/// An umbrella is not a package, so standing in its tree outside every member there is nothing for `run` to compile — the walk stops at the umbrella rather than passing it.
#[test]
fn an_umbrella_root_is_governed_by_no_package() {
    let root = tree(
        "govern-umbrella-root",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"json\"]\n"
                ),
            ),
            ("json/curios.toml", "name = \"json\"\n"),
            ("json/lib.crs", ""),
            ("notes/plan.md", ""),
        ],
    );

    for directory in [".", "notes"] {
        let refusal = Governing::of(&root.join(directory), None)
            .map(|_| ())
            .expect_err("an umbrella declares no package")
            .render();
        // A manifest *is* there, so the refusal names what it declares rather than reporting one missing.
        assert!(
            refusal.contains("declares an umbrella"),
            "{directory}: {refusal}"
        );
    }
}

/// An entry in `members` that no manifest answers is the umbrella's fault, and the refusal says so: the umbrella's manifest, the entry as written, and where it looked — never the operating system's word for a file the reader did not spell.
#[test]
fn a_member_with_no_manifest_is_refused_against_the_umbrella() {
    let root = tree(
        "govern-member-missing",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"bsae\"]\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { member = true }\n",
            ),
            ("app/lib.crs", ""),
            (
                "base/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"base\"\n"
                ),
            ),
            ("base/lib.crs", ""),
        ],
    );

    let refusal = Governing::of(&root.join("app"), None)
        .map(|_| ())
        .expect_err("a member nothing declares")
        .render();
    assert!(
        refusal.contains("the umbrella lists the member `bsae`"),
        "{refusal}"
    );
    assert!(refusal.contains("no `curios.toml` sits in"), "{refusal}");
    assert!(!refusal.contains("os error"), "{refusal}");
}

/// A member listed outside the umbrella's directory is refused at its entry, since the umbrella is found only above what it governs: read from the member, it would be standalone and owe its own `compiler`.
#[test]
fn a_member_outside_the_umbrella_is_refused_at_its_entry() {
    let root = tree(
        "govern-member-outside",
        &[
            (
                "umbrella/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"../lib\"]\n"
                ),
            ),
            (
                "umbrella/app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nlib = { member = true }\n",
            ),
            ("umbrella/app/lib.crs", ""),
            ("lib/curios.toml", "name = \"lib\"\n"),
            ("lib/lib.crs", ""),
        ],
    );

    let refusal = Governing::of(&root.join("umbrella/app"), None)
        .map(|_| ())
        .expect_err("a member outside the umbrella")
        .render();
    assert!(
        refusal.starts_with("member outside the umbrella"),
        "{refusal}"
    );
    assert!(
        refusal.contains("the umbrella lists the member `../lib`"),
        "{refusal}"
    );
    assert!(!refusal.contains("missing compiler version"), "{refusal}");
}

/// One member listed twice is one member, whatever the two spellings, and the refusal says the umbrella listed it twice — never that two members declare the name, which would send the reader after a second package that does not exist.
#[test]
fn a_member_listed_twice_is_refused_as_listed_twice() {
    let root = tree(
        "govern-member-twice",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"base\", \"./base\", \"app\"]\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { member = true }\n",
            ),
            ("app/lib.crs", ""),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", ""),
        ],
    );

    let refusal = Governing::of(&root.join("app"), None)
        .map(|_| ())
        .expect_err("one member listed twice")
        .render();
    assert!(
        refusal.contains("the umbrella lists `base` twice\n│  as `base` and as `./base`"),
        "{refusal}"
    );
    assert!(!refusal.contains("two members"), "{refusal}");
}

/// A link leads a rewrite no further than the project that holds it, whatever package stands where it leads: the umbrella's root for a member, and the directory it stands in for a file no package governs. A link no project holds is followed. A link of the reader's own into a project they cloned, `whole/mine`, says nothing for the links that project holds, whether the path names one, `away.crs`, or it stands where the reader's leads, `up`.
#[test]
fn a_link_leads_a_rewrite_no_further_than_the_project_that_holds_it() {
    let root = tree(
        "links",
        &[
            (
                "apps/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"json\"]\n"
                ),
            ),
            ("apps/json/curios.toml", "name = \"json\"\n"),
            ("apps/json/lib.crs", ""),
            ("apps/shared.crs", ""),
            (
                "other/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"other\"\n"
                ),
            ),
            ("other/lib.crs", ""),
            ("loose/own.crs", ""),
            (
                "whole/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"whole\"\n"
                ),
            ),
            ("whole/lib.crs", ""),
            (
                "whole/cloned/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"cloned\"\n"
                ),
            ),
            ("whole/cloned/lib.crs", ""),
        ],
    );
    for (link, leads) in [
        ("machine", "apps"),
        ("apps/json/shared.crs", "../shared.crs"),
        ("apps/json/away.crs", "../../other/lib.crs"),
        ("apps/json/other", "../../other"),
        ("loose/same.crs", "own.crs"),
        ("loose/away.crs", "../other/lib.crs"),
        ("whole/mine", "cloned"),
        ("whole/cloned/away.crs", "../lib.crs"),
        ("whole/cloned/up", ".."),
        ("whole/above", "cloned/up"),
        ("whole/round", "round"),
    ] {
        unix::fs::symlink(leads, root.join(link)).unwrap();
    }

    for (path, led) in [
        ("apps/json/lib.crs", None),
        ("apps/json/shared.crs", None),
        ("machine/json/lib.crs", None),
        ("machine/json/shared.crs", None),
        ("loose/same.crs", None),
        ("other/lib.crs", None),
        ("whole/mine/lib.crs", None),
        ("apps/json/away.crs", Some("other/lib.crs")),
        ("apps/json/other/lib.crs", Some("other/lib.crs")),
        ("machine/json/away.crs", Some("other/lib.crs")),
        ("loose/away.crs", Some("other/lib.crs")),
        ("whole/mine/away.crs", Some("whole/lib.crs")),
        ("whole/above/lib.crs", Some("whole/lib.crs")),
    ] {
        let refusal = refuse_led_out(&root.join(path), |refused, _| refused)
            .err()
            .map(|report| report.render());

        assert_eq!(refusal.is_some(), led.is_some(), "{path}: {refusal:?}");
        if let (Some(said), Some(led)) = (refusal, led) {
            let led = format!("a link leads it to {}", root.join(led).display());
            assert!(said.contains(&led), "{path}: {said}");
        }
    }

    let round = refuse_led_out(&root.join("whole/round/lib.crs"), |refused, _| refused)
        .expect_err("a link to itself leads to no file")
        .render();
    assert!(round.contains("unreadable file"), "{round}");
}
