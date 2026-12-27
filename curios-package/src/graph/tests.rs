use {
    super::*,
    crate::*,
    curios_common::{fill, test_support::*},
    std::{fs, path::PathBuf},
};

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("graph", name);

    for (path, source) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// The prefixes `directory`'s order mounts, in fold order.
fn mounts(directory: &Path) -> Result<Vec<String>, String> {
    let governing = Governing::of(directory, None).map_err(|report| report.render())?;

    Ok(order(&governing)
        .map_err(|report| report.render())?
        .into_units()
        .iter()
        .flat_map(|source| source.mounts())
        .map(|mount| mount.prefix.join())
        .collect())
}

/// A package with no dependencies is one unit: its own library, last because everything is.
#[test]
fn a_lone_package_is_one_unit() {
    let root = tree(
        "graph-lone",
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

    assert_eq!(mounts(&root).unwrap(), vec!["/json".to_string()]);
}

/// A path dependency is live and unpinned, and it lands before the package that names it.
#[test]
fn a_path_dependency_lands_before_its_dependent() {
    let root = tree(
        "graph-path",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nbase = { path = \"../base\" }\n"
                ),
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

    assert_eq!(
        mounts(&root.join("app")).unwrap(),
        vec!["/base".to_string(), "/app".to_string()]
    );
}

/// **The diamond.** Two packages depending on one package compile it once, and it lands before both.
#[test]
fn a_diamond_compiles_its_point_once() {
    let root = tree(
        "graph-diamond",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nleft = { path = \"../left\" }\nright = { path = \"../right\" }\n"
                ),
            ),
            ("app/lib.crs", ""),
            (
                "left/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"left\"\n\n[dependencies]\nbase = { path = \"../base\" }\n"
                ),
            ),
            ("left/lib.crs", ""),
            (
                "right/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"right\"\n\n[dependencies]\nbase = { path = \"../base\" }\n"
                ),
            ),
            ("right/lib.crs", ""),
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

    let mounts = mounts(&root.join("app")).unwrap();

    assert_eq!(mounts.iter().filter(|at| *at == "/base").count(), 1);
    assert_eq!(mounts.last().map(String::as_str), Some("/app"));
    assert!(
        mounts.iter().position(|at| at == "/base") < mounts.iter().position(|at| at == "/left"),
        "{mounts:?}"
    );
}

/// **The conflict**, in the form a live source can take it: two dependents resolving one name to two places, refused naming both.
#[test]
fn two_dependents_resolving_one_name_two_ways_is_refused() {
    let root = tree(
        "graph-conflict",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nleft = { path = \"../left\" }\nright = { path = \"../right\" }\n"
                ),
            ),
            ("app/lib.crs", ""),
            (
                "left/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"left\"\n\n[dependencies]\nbase = { path = \"../one\" }\n"
                ),
            ),
            ("left/lib.crs", ""),
            (
                "right/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"right\"\n\n[dependencies]\nbase = { path = \"../two\" }\n"
                ),
            ),
            ("right/lib.crs", ""),
            (
                "one/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"base\"\n"
                ),
            ),
            ("one/lib.crs", ""),
            (
                "two/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"base\"\n"
                ),
            ),
            ("two/lib.crs", ""),
        ],
    );

    let refusal = mounts(&root.join("app")).expect_err("one name, two places");
    assert!(refusal.contains("resolves two ways"), "{refusal}");
    assert!(
        refusal.contains("`left`") && refusal.contains("`right`"),
        "{refusal}"
    );
}

/// A package of nothing but programs is nothing to depend *on*, and saying so beats every one of its names arriving unbound.
#[test]
fn a_dependency_with_no_library_is_refused() {
    let root = tree(
        "graph-libraryless-dependency",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\ntool = { path = \"../tool\" }\n"
                ),
            ),
            ("app/lib.crs", ""),
            (
                "tool/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"tool\"\n\n[executables]\ntool = {}\n"
                ),
            ),
            ("tool/tool.crs", ""),
        ],
    );

    let refusal = mounts(&root.join("app")).expect_err("nothing to import");
    assert!(refusal.contains("has no library"), "{refusal}");
}

/// A package of nothing but programs holds no library, whatever it depends on: the unit compiled before its programs is a dependency's, never one asked about as the package's own.
#[test]
fn a_package_of_programs_holds_no_library_over_its_dependencies() {
    let root = tree(
        "graph-libraryless-dependent",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nbase = { path = \"../base\" }\n\n[executables]\napp = {}\n"
                ),
            ),
            ("app/app.crs", ""),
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
    let governing = Governing::of(&root.join("app"), None)
        .unwrap_or_else(|report| panic!("{}", report.render()));
    let units = order(&governing).unwrap_or_else(|report| panic!("{}", report.render()));

    assert!(units.library().is_none());

    // Its control: with a header of its own, the package's library is the unit, apart from the dependency before it.
    fs::write(root.join("app/lib.crs"), "").unwrap();
    let library = order(&governing)
        .unwrap_or_else(|report| panic!("{}", report.render()))
        .library()
        .expect("the package holds a library");
    let mounted = |unit: &RootSource| unit.mounts()[0].prefix.join();

    assert_eq!(
        library.scope.iter().map(mounted).collect::<Vec<_>>(),
        ["/base"]
    );
    assert_eq!(mounted(&library.unit), "/app");
}

/// **The conflict**, over exact pins: two dependents pinning one canonical name two ways is refused naming both dependents and both pins.
///
/// It needs only *one* materialized tree, and that is the property under test as much as the refusal is: the pin is read off the row before anything is located, so the disagreement is caught whether or not the second delivery exists. "Before any of the three elaborates" has to mean that.
#[test]
fn two_dependents_pinning_one_name_two_ways_is_refused() {
    let root = tree(
        "graph-pin-conflict",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"left\", \"right\"]\n"
                ),
            ),
            ("app/lib.crs", ""),
            ("left/lib.crs", ""),
            ("right/lib.crs", ""),
        ],
    );

    // One delivery, in the cabinet, under the hash it actually hashes to.
    let delivered = root.join("delivered");
    fs::create_dir_all(&delivered).unwrap();
    fs::write(
        delivered.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"http\"\n"
        ),
    )
    .unwrap();
    fs::write(delivered.join("lib.crs"), "").unwrap();
    let hash = TreeHash::of(&delivered).unwrap();

    let placed = crate::Cabinet::of(&root, None).source(&hash);
    fs::create_dir_all(placed.parent().unwrap()).unwrap();
    fs::rename(&delivered, &placed).unwrap();

    let row = |rev: &str, hash: &TreeHash| {
        fill!(
            "http = { git = \"https://example/http\", rev = \"${rev}\", hash = \"${hash}\" }",
            rev,
            hash = TreePin::of(hash.clone(), rev)
        )
    };
    let member = |name: &str, dependency: String| {
        format!("name = \"{name}\"\n\n[dependencies]\n{dependency}\n")
    };

    fs::write(
        root.join("app/curios.toml"),
        "name = \"app\"\n\n[dependencies]\nleft = { member = true }\nright = { member = true }\n",
    )
    .unwrap();

    // Same tree, two revisions: what "same revision" rests on when a tag moves is the hash, and disagreeing about the instruction is still a disagreement.
    fs::write(
        root.join("left/curios.toml"),
        member("left", row("abc123", &hash)),
    )
    .unwrap();
    fs::write(
        root.join("right/curios.toml"),
        member("right", row("def456", &hash)),
    )
    .unwrap();

    let refusal = mounts(&root.join("app")).expect_err("one name, two pins");
    assert!(refusal.contains("pinned two ways"), "{refusal}");
    assert!(
        refusal.contains("abc123") && refusal.contains("def456"),
        "{refusal}"
    );
    assert!(
        refusal.contains("`left`") && refusal.contains("`right`"),
        "both dependents are named: {refusal}"
    );

    // And the other half: one revision, two criteria. The second hash was never delivered, which is the point — the disagreement is caught before anything is looked for.
    let absent = TreeHash::parse(&format!("c1:{}", "e".repeat(64))).unwrap();
    fs::write(
        root.join("right/curios.toml"),
        member("right", row("abc123", &absent)),
    )
    .unwrap();

    let refusal = mounts(&root.join("app")).expect_err("one name, two hashes");
    assert!(refusal.contains("pinned two ways"), "{refusal}");
}

/// A pin reached through the catalog is a pin: a member drawing `http` from the umbrella's `[catalog]` and a member pinning it directly at another revision are refused naming both pins, before the direct one's tree exists: the pin is the catalog row's, since the marker itself states none.
#[test]
fn a_catalogued_pin_against_a_direct_pin_is_refused_as_two_pins() {
    let root = tree(
        "graph-catalog-conflict",
        &[
            ("app/lib.crs", ""),
            ("left/lib.crs", ""),
            ("right/lib.crs", ""),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nleft = { member = true }\nright = { member = true }\n",
            ),
            (
                "left/curios.toml",
                "name = \"left\"\n\n[dependencies]\nhttp = { catalog = true }\n",
            ),
        ],
    );

    // The catalogued delivery, in the cabinet under the hash it hashes to; the direct pin's never arrives.
    let delivered = root.join("delivered");
    fs::create_dir_all(&delivered).unwrap();
    fs::write(
        delivered.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"http\"\n"
        ),
    )
    .unwrap();
    fs::write(delivered.join("lib.crs"), "").unwrap();
    let hash = TreeHash::of(&delivered).unwrap();
    let placed = crate::Cabinet::of(&root, None).source(&hash);
    fs::create_dir_all(placed.parent().unwrap()).unwrap();
    fs::rename(&delivered, &placed).unwrap();
    let absent = TreeHash::parse(&format!("c1:{}", "e".repeat(64))).unwrap();

    let row = |rev: &str, hash: &TreeHash| {
        fill!(
            "http = { git = \"https://example/http\", rev = \"${rev}\", hash = \"${hash}\" }",
            rev,
            hash = TreePin::of(hash.clone(), rev)
        )
    };
    fs::write(
        root.join("curios.toml"),
        format!(
            "compiler = \"{compiler}\"\nmembers = [\"app\", \"left\", \"right\"]\n\n[catalog]\n{}\n",
            row("abc123", &hash), compiler = env!("CARGO_PKG_VERSION")),
    )
    .unwrap();
    fs::write(
        root.join("right/curios.toml"),
        format!(
            "name = \"right\"\n\n[dependencies]\n{}\n",
            row("def456", &absent)
        ),
    )
    .unwrap();

    let refusal =
        mounts(&root.join("app")).expect_err("one name, a catalogued pin and a direct one");
    assert!(refusal.contains("pinned two ways"), "{refusal}");
    assert!(
        refusal.contains("abc123") && refusal.contains("def456"),
        "{refusal}"
    );
    assert!(
        refusal.contains("`left`") && refusal.contains("`right`"),
        "both dependents are named: {refusal}"
    );
}

/// **The cycle.** A dependency cycle is refused naming the chain.
#[test]
fn a_dependency_cycle_is_refused() {
    let root = tree(
        "graph-cycle",
        &[
            (
                "a/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"a\"\n\n[dependencies]\nb = { path = \"../b\" }\n"
                ),
            ),
            ("a/lib.crs", ""),
            (
                "b/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"b\"\n\n[dependencies]\na = { path = \"../a\" }\n"
                ),
            ),
            ("b/lib.crs", ""),
        ],
    );

    let refusal = mounts(&root.join("a")).expect_err("a cycle");
    assert!(refusal.contains("cycle"), "{refusal}");
    assert!(
        refusal.contains("`a` depends on `b`\n│  `b` depends on `a` again"),
        "{refusal}"
    );
}

/// A cycle *through an already-placed name* is still a cycle.
///
/// `app` places `b` on its way in, so when `c` names `b` again the agreement branch would answer "already placed, and it agrees" and return — leaving `c` emitted before the `b` it depends on. A wrong fold order rather than a refusal is what a cycle looks like when the check runs second.
#[test]
fn a_cycle_reached_through_a_placed_name_is_refused() {
    let root = tree(
        "graph-cycle-placed",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nb = { path = \"../b\" }\n"
                ),
            ),
            ("app/lib.crs", ""),
            (
                "b/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"b\"\n\n[dependencies]\nc = { path = \"../c\" }\n"
                ),
            ),
            ("b/lib.crs", ""),
            (
                "c/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"c\"\n\n[dependencies]\nb = { path = \"../b\" }\n"
                ),
            ),
            ("c/lib.crs", ""),
        ],
    );

    let refusal = mounts(&root.join("app")).expect_err("b and c cycle");
    assert!(refusal.contains("cycle"), "{refusal}");
    assert!(
        refusal.contains("`b` depends on `c`\n│  `c` depends on `b` again"),
        "{refusal}"
    );
}

/// A package is referred to by the name it declares, so a row keyed by anything else is refused.
#[test]
fn a_row_keyed_by_the_wrong_name_is_refused() {
    let root = tree(
        "graph-misnamed",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nnope = { path = \"../base\" }\n"
                ),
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

    let refusal = mounts(&root.join("app")).expect_err("a consumer cannot rename a package");
    assert!(refusal.contains("declares itself `base`"), "{refusal}");
}

/// A pin and a live row for one name are refused as a pin against a live row, in either order: the cabinet's directory for the pinned side is the right directory and the wrong fact, and a reader sent there would be looking for a path nobody wrote.
#[test]
fn a_pin_against_a_live_row_is_refused_as_pinned_against_live() {
    // The pinned dependent and the live one, in both fold orders — dependencies fold by name, so which is placed first is the names' doing.
    for (name, pinned, live) in [
        ("graph-pin-then-live", "left", "right"),
        ("graph-live-then-pin", "right", "left"),
    ] {
        let root = tree(
            name,
            &[
                (
                    "app/curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"app\"\n\n[dependencies]\nleft = { path = \"../left\" }\nright = { path = \"../right\" }\n"
                    ),
                ),
                ("app/lib.crs", ""),
                ("left/lib.crs", ""),
                ("right/lib.crs", ""),
                (
                    "http/curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"http\"\n"
                    ),
                ),
                ("http/lib.crs", ""),
            ],
        );

        // One delivery in the cabinet, under the hash it hashes to, so the pin can be placed.
        let delivered = root.join("delivered");
        fs::create_dir_all(&delivered).unwrap();
        fs::write(
            delivered.join("curios.toml"),
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"http\"\n"
            ),
        )
        .unwrap();
        fs::write(delivered.join("lib.crs"), "").unwrap();
        let hash = TreeHash::of(&delivered).unwrap();
        let placed = crate::Cabinet::of(&root.join("app"), None).source(&hash);
        fs::create_dir_all(placed.parent().unwrap()).unwrap();
        fs::rename(&delivered, &placed).unwrap();
        let hash = TreePin::of(hash, "abc123");

        fs::write(
            root.join(pinned).join("curios.toml"),
            fill!(concat!("compiler = \"", env!("CARGO_PKG_VERSION"), "\"\nname = \"${pinned}\"\n\n[dependencies]\nhttp = { git = \"https://example/http\", rev = \"abc123\", hash = \"${hash}\" }\n"), pinned, hash),
        )
        .unwrap();
        fs::write(
            root.join(live).join("curios.toml"),
            fill!(
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"${live}\"\n\n[dependencies]\nhttp = { path = \"../http\" }\n"
                ),
                live
            ),
        )
        .unwrap();

        let refusal = mounts(&root.join("app")).expect_err(name);
        assert!(
            refusal.contains(&format!("is pinned to `abc123` (`{hash}`) by `{pinned}`")),
            "{name}: {refusal}"
        );
        assert!(
            refusal.contains(&format!("taken live by `{live}` from")),
            "{name}: {refusal}"
        );
        assert!(!refusal.contains("resolves two ways"), "{name}: {refusal}");
        assert!(!refusal.contains(".curios"), "{name}: {refusal}");
    }
}

/// **The umbrella**, all four mismatches: each marker names exactly the umbrella-side list that answers it, and each way of getting that wrong is its own refusal.
#[test]
fn the_four_marker_mismatches_are_four_refusals() {
    let shared = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nmembers = [\"app\", \"base\"]\n\n[catalog]\nvendored = { path = \"vendor/vendored\" }\n"
            ),
        ),
        ("base/curios.toml", "name = \"base\"\n"),
        ("base/lib.crs", ""),
        (
            "vendor/vendored/curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"vendored\"\n"
            ),
        ),
        ("vendor/vendored/lib.crs", ""),
        ("app/lib.crs", ""),
    ];

    let cases = [
        // A `member` row naming something no governing umbrella enumerates.
        (
            "graph-marker-unenumerated",
            "name = \"app\"\n\n[dependencies]\nabsent = { member = true }\n",
            "the governing umbrella lists no member declaring that name",
        ),
        // A `catalog` row naming something the catalog does not hold.
        (
            "graph-marker-uncatalogued",
            "name = \"app\"\n\n[dependencies]\nabsent = { catalog = true }\n",
            "the governing umbrella's `[catalog]` holds no row of that name",
        ),
        // A `catalog` row whose name is a live member.
        (
            "graph-marker-member-in-catalog",
            "name = \"app\"\n\n[dependencies]\nbase = { catalog = true }\n",
            "is a live member",
        ),
        // A direct pin of a name the umbrella enumerates.
        (
            "graph-marker-direct-member",
            "name = \"app\"\n\n[dependencies]\nbase = { path = \"../base\" }\n",
            "is a live member",
        ),
    ];

    for (name, manifest, expected) in cases {
        let mut files = shared.to_vec();
        files.push(("app/curios.toml", manifest));
        let root = tree(name, &files);

        let refusal = mounts(&root.join("app")).expect_err(name);
        assert!(refusal.contains(expected), "{name}: {refusal}");
    }
}

/// A catalog row that points nowhere is the umbrella's fault, and the refusal says so: the member wrote a marker and no path, so a refusal naming the member alone sends the reader to a file with nothing in it to fix.
#[test]
fn a_catalog_row_pointing_nowhere_is_refused_against_the_umbrella() {
    let root = tree(
        "graph-catalog-missing",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\"]\n\n[catalog]\nshape = { path = \"vendor/shape\" }\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nshape = { catalog = true }\n",
            ),
            ("app/lib.crs", ""),
        ],
    );

    let refusal = mounts(&root.join("app")).expect_err("a catalog row with nothing at its path");
    assert!(
        refusal.contains(&format!(
            "`shape` resolves to {}",
            root.join("vendor/shape").display()
        )),
        "{refusal}"
    );
    assert!(
        refusal.ends_with(&format!("└─ [error] {}:5:1", root.join(MANIFEST).display())),
        "the catalog row, in the umbrella's manifest: {refusal}"
    );
}

/// A row pointing at a directory that is not a package is refused against the row: the dependency, its dependent and where it resolved, never the operating system's word for a manifest the reader did not name.
#[test]
fn a_dependency_with_no_manifest_is_refused_against_the_row() {
    let root = tree(
        "graph-dependency-no-manifest",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nbase = { path = \"../base\" }\n"
                ),
            ),
            ("app/lib.crs", ""),
            ("base/README.md", ""),
        ],
    );

    let refusal = mounts(&root.join("app")).expect_err("a directory that is not a package");
    assert!(refusal.contains("`base` resolves to"), "{refusal}");
    assert!(refusal.contains("no `curios.toml` sits there"), "{refusal}");
    assert!(
        refusal.ends_with(&format!(
            "└─ [error] {}:5:1",
            root.join("app").join(MANIFEST).display()
        )),
        "the row, in its dependent's manifest: {refusal}"
    );
    assert!(!refusal.contains("os error"), "{refusal}");
}

/// A marker in a package no umbrella governs is refused for that, not for the name: the umbrella above may list the name asked for and omit the package asking, and a reader told the list lacks the name would check the entry that is there.
#[test]
fn a_marker_in_an_ungoverned_package_is_refused_for_the_missing_governance() {
    for (name, marker) in [
        ("graph-marker-ungoverned-member", "member"),
        ("graph-marker-ungoverned-catalog", "catalog"),
    ] {
        let root = tree(
            name,
            &[
                (
                    "curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nmembers = [\"base\"]\n\n[catalog]\nbase = { path = \"base\" }\n"
                    ),
                ),
                ("base/curios.toml", "name = \"base\"\n"),
                ("base/lib.crs", ""),
                (
                    "app/curios.toml",
                    &fill!(
                        concat!(
                            "compiler = \"",
                            env!("CARGO_PKG_VERSION"),
                            "\"\nname = \"app\"\n\n[dependencies]\nbase = { ${marker} = true }\n"
                        ),
                        marker
                    ),
                ),
                ("app/lib.crs", ""),
            ],
        );

        let refusal = mounts(&root.join("app")).expect_err(name);
        assert!(
            refusal.contains("no umbrella governs `app`"),
            "{name}: {refusal}"
        );
        assert!(
            !refusal.contains("declaring that name"),
            "{name}: {refusal}"
        );
    }
}

/// The markers that do match resolve: `member` through `members`, `catalog` through `[catalog]`.
#[test]
fn the_markers_resolve_through_the_lists_that_answer_them() {
    let root = tree(
        "graph-markers",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"base\"]\n\n[catalog]\nvendored = { path = \"vendor/vendored\" }\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { member = true }\nvendored = { catalog = true }\n",
            ),
            ("app/lib.crs", ""),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", ""),
            (
                "vendor/vendored/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"vendored\"\n"
                ),
            ),
            ("vendor/vendored/lib.crs", ""),
        ],
    );

    let mounts = mounts(&root.join("app")).unwrap();

    assert_eq!(mounts.last().map(String::as_str), Some("/app"));
    assert!(mounts.contains(&"/base".to_string()), "{mounts:?}");
    assert!(mounts.contains(&"/vendored".to_string()), "{mounts:?}");
}

/// A fetchable row states what it needs and where it goes, and says so rather than guessing while nothing has delivered it.
#[test]
fn an_unmaterialized_fetchable_row_names_curate() {
    let root = tree(
        "graph-unmaterialized",
        &[
            (
                "curios.toml",
                &fill!(
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"app\"\n\n[dependencies]\nhttp = { git = \"https://example/http\", rev = \"abc123\", hash = \"c1:${hash}:6ca13d52ca70c883\" }\n"
                    ),
                    hash = "a".repeat(64)
                ),
            ),
            ("lib.crs", ""),
        ],
    );

    let refusal = mounts(&root).expect_err("nothing has materialized it");
    assert!(refusal.contains("curios curate"), "{refusal}");
}

/// What `files` hash to, which is what a delivery of them is pinned to.
fn hashed(files: &[(&str, &str)]) -> TreeHash {
    TreeHash::of(&tree("graph-measured", files)).unwrap()
}

/// File the tree `files` make in the cabinet of the project governing `directory`, under `hash`, as `curate` files a delivery: where it stands.
fn filed(directory: &Path, hash: &TreeHash, files: &[(&str, &str)]) -> PathBuf {
    let filed = Governing::of(directory, None).unwrap().cabinet.source(hash);

    for (path, source) in files {
        let path = filed.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }

    filed
}

/// A delivered package depends on what its hash covers: a row of it that leaves its tree, by a `path` that climbs or starts at the root, or by a marker the umbrella of whoever compiles it answers, is refused at the row that pinned it, naming the package and its row, whatever stands where it leads — here a package `base` beside the tree and a member `base` of the consumer's umbrella — while the consumer's own marker resolves.
#[test]
fn a_delivered_package_depends_on_what_its_hash_covers() {
    for (row, states) in [
        (
            "base = { path = \"../base\" }",
            "`path = \"../base\"`, which climbs out of the tree",
        ),
        (
            "base = { path = \"/base\" }",
            "`path = \"/base\"`, a place outside the tree",
        ),
        (
            "base = { member = true }",
            "`member = true`, which the umbrella of whoever compiles it answers",
        ),
        (
            "shape = { catalog = true }",
            "`catalog = true`, which the umbrella of whoever compiles it answers",
        ),
    ] {
        let dep = fill!(
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"dep\"\n\n[dependencies]\n${row}\n"
            ),
            row
        );
        let files = [("curios.toml", dep.as_str()), ("lib.crs", "")];
        let hash = hashed(&files);
        let root = tree(
            "graph-uncovered",
            &[
                (
                    "curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nmembers = [\"app\", \"base\"]\n\n[catalog]\nshape = { path = \"shape\" }\n"
                    ),
                ),
                (
                    "app/curios.toml",
                    &fill!(
                        "name = \"app\"\n\n[dependencies]\nbase = { member = true }\ndep = { git = \"https://example/dep\", rev = \"v1\", hash = \"${hash}\" }\n",
                        hash = TreePin::of(hash.clone(), "v1")
                    ),
                ),
                ("app/lib.crs", ""),
                ("base/curios.toml", "name = \"base\"\n"),
                ("base/lib.crs", ""),
                (
                    "shape/curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"shape\"\n"
                    ),
                ),
                ("shape/lib.crs", ""),
            ],
        );
        let beside = filed(&root.join("app"), &hash, &files)
            .parent()
            .unwrap()
            .join("base");
        fs::create_dir_all(&beside).unwrap();
        fs::write(
            beside.join(MANIFEST),
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"base\"\n"
            ),
        )
        .unwrap();
        fs::write(beside.join(LIBRARY), "").unwrap();

        let refusal = mounts(&root.join("app")).expect_err(row);

        assert!(refusal.starts_with("uncovered dependency\n"), "{refusal}");
        assert!(
            refusal.contains(&format!(
                "`dep` was delivered, and its row `{}` states {states}",
                row.split(' ').next().unwrap()
            )),
            "{refusal}"
        );
        assert!(
            refusal.contains("app/curios.toml:"),
            "at the consumer's row: {refusal}"
        );
        assert!(!refusal.contains("try;"), "{refusal}");
    }
}

/// A delivered package whose manifest does not read is refused saying whose that manifest is, since its reader can write no row there; one reached by a `path` is the reader's own to mend, and is refused without.
#[test]
fn a_delivered_manifest_that_does_not_read_is_its_publishers() {
    let files = [
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"dep\"\n\n[dependencies]\nshape = { git = \"git@example.org:shape\", rev = \"v1\", hash = \"c1:0\" }\n"
            ),
        ),
        ("lib.crs", ""),
    ];
    let hash = TreePin::of(hashed(&files), "v1");

    for (row, delivered) in [
        (
            fill!(
                "dep = { git = \"https://example/dep\", rev = \"v1\", hash = \"${hash}\" }",
                hash
            ),
            true,
        ),
        ("dep = { path = \"dep\" }".to_string(), false),
    ] {
        let root = tree(
            "graph-unread",
            &[
                (
                    "curios.toml",
                    &fill!(
                        concat!(
                            "compiler = \"",
                            env!("CARGO_PKG_VERSION"),
                            "\"\nname = \"app\"\n\n[dependencies]\n${row}\n"
                        ),
                        row
                    ),
                ),
                ("lib.crs", ""),
                ("dep/curios.toml", files[0].1),
                ("dep/lib.crs", ""),
            ],
        );
        filed(&root, &hashed(&files), &files);

        let refusal = mounts(&root).expect_err("its row names no protocol");

        assert!(
            refusal.starts_with("address with no protocol\n"),
            "{refusal}"
        );
        assert_eq!(
            refusal.contains("`dep` was delivered, and its manifest is its publisher's"),
            delivered,
            "{refusal}"
        );
    }
}

/// A `path` that stays inside a delivered tree, to a package vendored in it, resolves as it does on the disk, and the vendored package is held to the same tree: its own row that climbs out of the tree is refused, naming it and the delivery it came in.
#[test]
fn a_package_vendored_inside_a_delivered_tree_resolves_and_is_held_to_it() {
    for (vendored, refused) in [
        ("", false),
        (
            "\n[dependencies]\nbeyond = { path = \"../../../beyond\" }\n",
            true,
        ),
    ] {
        let base = fill!(
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"base\"\n${vendored}"
            ),
            vendored
        );
        let files = [
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"dep\"\n\n[dependencies]\nbase = { path = \"vendor/base\" }\n"
                ),
            ),
            ("lib.crs", ""),
            ("vendor/base/curios.toml", base.as_str()),
            ("vendor/base/lib.crs", ""),
        ];
        let hash = hashed(&files);
        let root = tree(
            "graph-vendored",
            &[
                (
                    "curios.toml",
                    &fill!(
                        concat!(
                            "compiler = \"",
                            env!("CARGO_PKG_VERSION"),
                            "\"\nname = \"app\"\n\n[dependencies]\ndep = { git = \"https://example/dep\", rev = \"v1\", hash = \"${hash}\" }\n"
                        ),
                        hash = TreePin::of(hash.clone(), "v1")
                    ),
                ),
                ("lib.crs", ""),
            ],
        );
        filed(&root, &hash, &files);

        match (mounts(&root), refused) {
            (Ok(mounts), false) => assert_eq!(mounts, ["/base", "/dep", "/app"]),
            (Err(refusal), true) => assert!(
                refusal.contains(
                    "`base` was delivered in the tree of `dep`, and its row `beyond` states `path = \"../../../beyond\"`, which climbs out of the tree"
                ),
                "{refusal}"
            ),
            (outcome, _) => panic!("{vendored}: {outcome:?}"),
        }
    }
}

/// A row whose `rev` was edited beside a `hash` taken at another is refused where it is resolved, though the cabinet holds the tree the `hash` names, and nothing is fetched to say so; and so is one whose `hash` says of no `rev` that it was taken there. The way out is whoever writes the row's: `curios pin` for the package's own, a hand told by `curate` for a catalog's, and nobody's command for a delivered package's. The control is the row as pinned.
#[test]
fn a_row_edited_by_half_is_refused_over_the_tree_it_was() {
    let package = |name: &str, dependency: &str| {
        format!(
            "compiler = \"{compiler}\"\nname = \"{name}\"\n\n[dependencies]\n{dependency}\n",
            compiler = env!("CARGO_PKG_VERSION")
        )
    };
    let leaf = package("dep", "");
    let leaf = [("curios.toml", leaf.as_str()), ("lib.crs", "")];
    let held = hashed(&leaf);
    let row = |rev: &str, hash: &str| {
        format!("dep = {{ git = \"https://example/dep\", rev = \"{rev}\", hash = \"{hash}\" }}")
    };
    let pinned = TreePin::of(held.clone(), "v1").to_string();

    for (rev, hash, tag) in [
        ("v1", pinned.clone(), None),
        ("v2", pinned, Some("revision mismatch")),
        ("v1", held.to_string(), Some("missing revision")),
    ] {
        let mid = package("mid", &row(rev, &hash));
        let mid = [("curios.toml", mid.as_str()), ("lib.crs", "")];
        let through = hashed(&mid);

        for (at, dependency, catalog, way) in [
            (
                "app/curios.toml",
                row(rev, &hash),
                String::new(),
                "├─ try; curios pin dependency dep --refresh",
            ),
            (
                "graph-half/curios.toml",
                "dep = { catalog = true }".to_string(),
                format!("\n[catalog]\n{}\n", row(rev, &hash)),
                "├─ try; curios curate",
            ),
            (
                "mid",
                format!(
                    "mid = {{ git = \"https://example/mid\", rev = \"v1\", hash = \"{}\" }}",
                    TreePin::of(through.clone(), "v1")
                ),
                String::new(),
                "`mid` was delivered, and its manifest is its publisher's",
            ),
        ] {
            let root = tree(
                "graph-half",
                &[
                    (
                        "curios.toml",
                        &format!(
                            "compiler = \"{compiler}\"\nmembers = [\"app\"]\n{catalog}",
                            compiler = env!("CARGO_PKG_VERSION")
                        ),
                    ),
                    (
                        "app/curios.toml",
                        &format!("name = \"app\"\n\n[dependencies]\n{dependency}\n"),
                    ),
                    ("app/lib.crs", ""),
                ],
            );
            let app = root.join("app");
            filed(&app, &held, &leaf);
            filed(&app, &through, &mid);

            match (mounts(&app), tag) {
                (Ok(mounts), None) => assert!(mounts.contains(&"/dep".to_string()), "{mounts:?}"),
                (Err(refusal), Some(tag)) => {
                    assert!(refusal.starts_with(&format!("{tag}\n")), "{at}: {refusal}");
                    assert!(refusal.contains(way), "{at}: {refusal}");
                    assert_eq!(refusal.contains("try;"), at != "mid", "{at}: {refusal}");
                }
                (outcome, _) => panic!("{at}, {tag:?}: {outcome:?}"),
            }
        }
    }
}

/// A tree edited in the cabinet after it was filed is refused where it is located, before anything is compiled from it, stating what it hashes to now and naming `curios curate`, which fetches it again.
#[test]
fn a_tree_edited_in_the_cabinet_is_refused_naming_curate() {
    let files = [
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"dep\"\n"
            ),
        ),
        ("lib.crs", ""),
    ];
    let hash = hashed(&files);
    let root = tree(
        "graph-altered",
        &[
            (
                "curios.toml",
                &fill!(
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"app\"\n\n[dependencies]\ndep = { git = \"https://example/dep\", rev = \"v1\", hash = \"${hash}\" }\n"
                    ),
                    hash = TreePin::of(hash.clone(), "v1")
                ),
            ),
            ("lib.crs", ""),
        ],
    );
    let tree = filed(&root, &hash, &files);
    assert_eq!(mounts(&root).unwrap(), ["/dep", "/app"]);

    fs::write(tree.join(LIBRARY), "edited").unwrap();
    let refusal = mounts(&root).expect_err("a tree edited in the cabinet");

    assert!(refusal.starts_with("hash mismatch\n"), "{refusal}");
    assert!(
        refusal.contains("the tree filed for it in the cabinet no longer hashes to its name"),
        "{refusal}"
    );
    assert!(
        refusal.contains(&format!("obtained: `{}`", TreeHash::of(&tree).unwrap())),
        "{refusal}"
    );
    assert!(refusal.contains("├─ try; curios curate"), "{refusal}");
}
