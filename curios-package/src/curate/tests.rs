use {
    super::*,
    curios_common::{fill, test_support::*},
    std::{
        fs,
        io::{BufRead, BufReader, Write},
        net::{Ipv4Addr, TcpListener},
        os::unix,
        path::Path,
        process::{Command, Stdio},
        thread,
    },
};

/// Run `git` in `directory` as a fixture does, answering its own words where it fails.
fn git(directory: &Path, arguments: &[&str]) -> Result<(), String> {
    let output = Command::new("git")
        .current_dir(directory)
        .args(arguments)
        .output()
        .map_err(|error| error.to_string())?;

    match output.status.success() {
        true => Ok(()),
        false => Err(String::from_utf8_lossy(&output.stderr).into_owned()),
    }
}

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("curate", name);

    for (path, contents) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// **The hash.** A delivery that is not what it was pinned to is refused, and the refusal states what actually arrived — because nobody writes a hash by hand, so the only way to fix a wrong one is to be told the right one — and names the command that writes the row, where one writes it: a catalog row is written by hand, and a delivered package's row by its publisher, so their refusals name none and say why.
#[test]
fn a_delivery_failing_its_pin_is_refused_stating_what_arrived() {
    let delivered = TreeHash::parse(&format!("c1:{}", "b".repeat(64))).unwrap();

    for (keeper, table, mended) in [
        (
            Keeper::Pin,
            "dependencies",
            "├─ try; curios pin dependency http --refresh",
        ),
        (
            Keeper::Catalog,
            "catalog",
            "a catalog row is written in the umbrella's manifest by hand",
        ),
        (
            Keeper::Publisher("dep".to_string()),
            "dependencies",
            "`dep` was delivered, and its manifest is its publisher's",
        ),
    ] {
        let acquisition = Acquisition {
            name: "http".to_string(),
            url: Address::parse("https://example/http").unwrap(),
            snapshot: Snapshot {
                rev: "abc123".to_string(),
                hash: TreePin::of(
                    TreeHash::parse(&format!("c1:{}", "a".repeat(64))).unwrap(),
                    "abc123",
                ),
            },
            written: Row::of(PathBuf::from("curios.toml"), [table, "http"]),
            keeper: keeper.clone(),
        };

        let refusal = accept(&delivered, &acquisition)
            .expect_err("a tampered delivery")
            .render();

        assert!(refusal.starts_with("hash mismatch\n"), "{refusal}");
        assert!(
            refusal.contains(&format!(
                "obtained: `{}`",
                TreePin::of(delivered.clone(), "abc123")
            )),
            "what the row would state: {refusal}"
        );
        assert!(refusal.contains(mended), "{refusal}");
        assert!(
            refusal.contains("intended too if the pin was taken from a checkout, not by a fetch"),
            "a pin read from a converting checkout is mended as one that moved: {refusal}"
        );
        assert_eq!(refusal.contains("try;"), keeper == Keeper::Pin, "{refusal}");
    }
}

/// A catalog row edited by half shows two hashes and is mended by hand, so it is told which of the two to copy: what was obtained, whose tree may be the very one the row states.
#[test]
fn a_catalog_row_edited_by_half_is_told_which_hash_is_its_own() {
    let delivered = TreeHash::parse(&format!("c1:{}", "a".repeat(64))).unwrap();
    let edited = TreePin::of(delivered.clone(), "v1");
    let acquisition = |keeper: Keeper| Acquisition {
        name: "http".to_string(),
        url: Address::parse("https://example/http").unwrap(),
        snapshot: Snapshot {
            rev: "v2".to_string(),
            hash: edited.clone(),
        },
        written: Row::of(PathBuf::from("curios.toml"), ["catalog", "http"]),
        keeper,
    };

    for (keeper, told) in [(Keeper::Catalog, true), (Keeper::Pin, false)] {
        let refusal = accept(&delivered, &acquisition(keeper))
            .expect_err("a pin of another `rev`")
            .render();

        assert!(refusal.starts_with("revision mismatch\n"), "{refusal}");
        assert!(
            refusal.contains(&format!(
                "obtained: `{}`",
                TreePin::of(delivered.clone(), "v2")
            )) && refusal.contains(&format!("expected: `{edited}`")),
            "{refusal}"
        );
        assert_eq!(
            refusal.contains("its `hash` is what was obtained"),
            told,
            "{refusal}"
        );
    }
}

/// A project whose every dependency is live has nothing to fetch, so `curate` reaches its fixed point without asking `git` anything.
#[test]
fn a_live_project_acquires_nothing() {
    let root = tree(
        "curate-live",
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

    let governing = Governing::of(&root.join("app"), None).unwrap();

    assert!(curate(&governing, |_| {}).unwrap().is_empty());
}

/// A pin of a name the umbrella enumerates is refused by `order` as a direct pin of a live member; the walk declines to fetch on its behalf first, so a refused row costs no network round trip.
#[test]
fn a_pin_of_a_live_member_is_not_acquired() {
    let root = tree(
        "curate-pinned-member",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"base\"]\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { git = \"https://example/base\", rev = \"abc123\", hash = \"c1:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa:6ca13d52ca70c883\" }\n",
            ),
            ("app/lib.crs", ""),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root.join("app"), None).unwrap();

    let mut fetches = 0;
    let refused =
        curate(&governing, |_| fetches += 1).expect_err("a direct pin of a live member is refused");
    assert_eq!(fetches, 0);
    assert_eq!(
        refused.render(),
        order(&governing)
            .err()
            .expect("the graph is refused")
            .render()
    );
}

/// A manifest the walk cannot read is refused once nothing is left to fetch, as a compilation refuses it: what a graph is refused for is `order`'s to say, and `curate` asks it.
#[test]
fn a_manifest_that_does_not_read_is_refused_as_a_compilation_refuses_it() {
    let root = tree(
        "curate-unread-manifest",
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
                    "\"\nname = \"base\"\n\n[dependencies]\njson = 3\n"
                ),
            ),
            ("base/lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root.join("app"), None).unwrap();

    let refused = curate(&governing, |_| {})
        .expect_err("the dependency's manifest does not read")
        .render();
    assert!(
        refused.contains("`json` is a table"),
        "unexpected refusal: {refused}"
    );
    assert_eq!(
        refused,
        order(&governing)
            .err()
            .expect("the graph is refused")
            .render()
    );
}

/// **A fetchable catalog row is acquired.** A marker resolved *after* the dispatch that decides what to fetch would land in the cabinet at a hash nothing had put there: `curate` would acquire nothing, `order` would refuse the dependency naming `curate`, and running it would change nothing — a dead end whose error message names the command that cannot escape it.
///
/// Asserted against the walk rather than against a fetch, so it needs no `git` and no network: what is under test is which acquisitions the walk collects.
#[test]
fn a_fetchable_catalog_row_is_acquired() {
    let root = tree(
        "curate-catalog-fetchable",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\"]\n\n[catalog]\nhttp = { git = \"https://example/http\", rev = \"abc123\", hash = \"c1:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa:6ca13d52ca70c883\" }\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nhttp = { catalog = true }\n",
            ),
            ("app/lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root.join("app"), None).unwrap();
    let wanted = acquisitions(&governing).unwrap().packages;

    assert_eq!(wanted.len(), 1, "{:?}", wanted.len());
    let acquired = wanted.iter().next().unwrap();
    assert_eq!(acquired.name, "http");
    assert_eq!(acquired.url.written(), "https://example/http");
    assert_eq!(acquired.snapshot.rev, "abc123");
}

/// The other half of the same dispatch: a `path` catalog row resolves against the *umbrella's* root rather than the depending package's directory, because a relative path is relative to whoever wrote it.
#[test]
fn a_path_catalog_row_resolves_against_the_umbrella() {
    let root = tree(
        "curate-catalog-path",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\"]\n\n[catalog]\nbase = { path = \"vendor/base\" }\n"
                ),
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { catalog = true }\n",
            ),
            ("app/lib.crs", ""),
            // Reached only if the base is the umbrella's root: from `app/` this path names nothing.
            (
                "vendor/base/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"base\"\n\n[dependencies]\nhttp = { git = \"https://example/http\", rev = \"def456\", hash = \"c1:bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb:8f61ad5cfa0c471c\" }\n"
                ),
            ),
            ("vendor/base/lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root.join("app"), None).unwrap();
    let wanted = acquisitions(&governing).unwrap().packages;

    // The catalog row itself fetches nothing, but the walk descended into it and found what it depends on.
    assert_eq!(wanted.len(), 1, "{wanted:?}");
    assert_eq!(wanted.iter().next().unwrap().name, "http");
}

/// A revision this machine is serving, fetched end to end.
///
/// It shells out to `git`, as the fetch it holds does, and the remote is a `file://` URL on this machine, so it needs no network, and it exercises every step the real path takes: the bare repository, the fetch, the tree read from its commit, hashing it, and placing it under that hash.
#[test]
fn a_fetched_revision_is_verified_and_placed() {
    let files = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"http\"\n"
            ),
        ),
        ("lib.crs", "pub def get : Type = Type;"),
    ];

    // What the delivery must hash to: the same files, with no repository around them.
    let measured = tree("curate-expected", files);
    let expected = TreeHash::of(&measured).unwrap();

    let (origin, revision) = origin("curate-origin", files);

    let root = tree(
        "curate-fetch",
        &[(
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        )],
    );
    let acquisition = Acquisition {
        name: "http".to_string(),
        url: Address::parse(&format!("file://{}", origin.display())).unwrap(),
        snapshot: Snapshot {
            hash: TreePin::of(expected.clone(), &revision),
            rev: revision,
        },
        written: Row::of(PathBuf::from("curios.toml"), ["dependencies", "http"]),
        keeper: Keeper::Pin,
    };

    fetch(&Cabinet::of(&root, None), &acquisition, || {})
        .expect("a revision this machine is serving");

    let placed = Cabinet::of(&root, None).source(&expected);
    assert!(placed.join("lib.crs").is_file(), "{}", placed.display());
    assert!(
        !placed.join(".git").exists(),
        "source is what was delivered; the object store is how it arrived"
    );
}

/// A repository on this machine holding `files`, on a branch and at a tag, with the object name of its one commit.
///
/// The remote every fetching test serves from: local, so none of them needs a network.
fn origin(name: &str, files: &[(&str, &str)]) -> (Temporary, String) {
    let origin = tree(name, files);

    for arguments in [
        vec!["init", "--quiet"],
        vec!["config", "user.email", "probe@example"],
        vec!["config", "user.name", "probe"],
        vec!["add", "."],
        vec!["commit", "--quiet", "-m", "one"],
        vec!["tag", "v1"],
    ] {
        git(&origin, &arguments).expect("a repository on this machine");
    }

    let revision = String::from_utf8(
        Command::new("git")
            .current_dir(&origin)
            .args(["rev-parse", "HEAD"])
            .output()
            .unwrap()
            .stdout,
    )
    .unwrap()
    .trim()
    .to_string();

    (origin, revision)
}

/// One acquisition of `origin` at `rev`, pinned to `hash`.
fn pinned(origin: &Path, rev: &str, hash: &TreeHash) -> Acquisition {
    Acquisition {
        name: "http".to_string(),
        url: Address::parse(&format!("file://{}", origin.display())).unwrap(),
        snapshot: Snapshot {
            rev: rev.to_string(),
            hash: TreePin::of(hash.clone(), rev),
        },
        written: Row::of(PathBuf::from("curios.toml"), ["dependencies", "http"]),
        keeper: Keeper::Pin,
    }
}

/// A revision the remote does not hold is refused naming the revision, never the hash.
///
/// **The deep fetch never reaches for `FETCH_HEAD`.** A fetch of every branch and tag points `FETCH_HEAD` at whichever came first, so falling back to it would deliver *that* for any pin the shallow fetch could not serve — a wrong `rev` included. The hash would then refuse what arrived, which reads as "your hash is wrong" and sends a reader to correct the one column that is right; correcting it would pin whatever the default branch held that day.
#[test]
fn a_revision_the_remote_does_not_hold_is_refused_naming_the_revision() {
    let files = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"http\"\n"
            ),
        ),
        ("lib.crs", "pub def get : Type = Type;"),
    ];
    let measured = tree("curate-absent-expected", files);
    let expected = TreeHash::of(&measured).unwrap();
    let (origin, _) = origin("curate-absent-origin", files);

    let root = tree(
        "curate-absent",
        &[(
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        )],
    );
    let absent = "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef";

    let refusal = fetch(
        &Cabinet::of(&root, None),
        &pinned(&origin, absent, &expected),
        || {},
    )
    .expect_err("a revision this remote does not hold")
    .render();

    assert!(refusal.contains(absent), "{refusal}");
    assert!(
        !refusal.contains("is not what its row pins"),
        "the fault is the revision, not the hash: {refusal}"
    );
}

/// A pin may name a branch or a tag, not only an object, and both still deliver.
///
/// The other side of the refusal above, and the reason it is not simply a deleted fallback: a shallow fetch of a *ref* leaves no local branch of that name, so `FETCH_HEAD` is the only spelling of what it brought. Resolving by name is what the deep fetch does, and only it.
#[test]
fn a_pin_naming_a_branch_or_a_tag_is_delivered() {
    let files = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"http\"\n"
            ),
        ),
        ("lib.crs", "pub def get : Type = Type;"),
    ];
    let measured = tree("curate-refs-expected", files);
    let expected = TreeHash::of(&measured).unwrap();
    let (origin, revision) = origin("curate-refs-origin", files);

    for rev in [revision.as_str(), "v1", "master", "main"] {
        let root = tree(
            "curate-refs",
            &[(
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            )],
        );
        let cabinet = Cabinet::of(&root, None);

        // Whichever name `git init` gave the branch is the one that exists; the other is simply absent from this remote.
        if rev == "master" || rev == "main" {
            let held = git(&origin, &["rev-parse", "--verify", rev]).is_ok();
            if !held {
                continue;
            }
        }

        fetch(&cabinet, &pinned(&origin, rev, &expected), || {}).unwrap_or_else(|refusal| {
            panic!(
                "{rev} names a revision this remote holds: {}",
                refusal.render()
            )
        });
        assert!(cabinet.source(&expected).join("lib.crs").is_file(), "{rev}");
    }
}

/// A tree pinned through two mirrors is one acquisition: `app` pins `shape` through its origin and `app`'s path dependency `mid` pins the same snapshot through a bare clone of it, and `curate` fetches it once and reports it once. The set of acquisitions tells the two apart by `url`, so this is the loop's own dedup under test, not the set's.
#[test]
fn a_tree_pinned_through_two_mirrors_is_fetched_once() {
    let files = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"shape\"\n"
            ),
        ),
        ("lib.crs", "pub def message : /std/Str = \"shape\";"),
    ];
    let measured = tree("curate-mirrors-expected", files);
    let expected = TreeHash::of(&measured).unwrap();
    let (origin, revision) = origin("curate-mirrors-origin", files);
    // A directory nothing has created yet, which the bare clone creates.
    let mirror = Temporary::new("curate", "curate-mirrors-mirror");
    git(
        &origin,
        &[
            "clone",
            "--quiet",
            "--bare",
            ".",
            &mirror.display().to_string(),
        ],
    )
    .expect("a bare clone on this machine");

    let pin = |remote: &Path| {
        fill!(
            "shape = { git = \"file://${remote}\", rev = \"${revision}\", hash = \"${expected}\" }\n",
            remote = remote.display(),
            revision,
            expected = TreePin::of(expected.clone(), &revision)
        )
    };
    let root = tree(
        "curate-mirrors",
        &[
            (
                "app/curios.toml",
                &fill!(
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"app\"\n\n[dependencies]\n${pin}mid = { path = \"../mid\" }\n"
                    ),
                    pin = pin(&origin)
                ),
            ),
            ("app/lib.crs", ""),
            (
                "mid/curios.toml",
                &format!(
                    "compiler = \"{compiler}\"\nname = \"mid\"\n\n[dependencies]\n{}",
                    pin(&mirror),
                    compiler = env!("CARGO_PKG_VERSION")
                ),
            ),
            ("mid/lib.crs", ""),
        ],
    );

    let governing = Governing::of(&root.join("app"), None).unwrap();
    let fetched = curate(&governing, |_| {}).expect("a snapshot both mirrors serve");

    assert_eq!(fetched.packages.len(), 1, "{fetched:?}");
    assert!(
        governing
            .cabinet
            .source(&expected)
            .join("lib.crs")
            .is_file()
    );
}

/// A fetched module matching its pin is placed under it, keyed by the digest alone so two packages naming one module share the entry.
///
/// Delivered over `file://`, which is a transport like any other — the point of accepting by hash is that it does not matter which one carried the bytes, and it keeps this test offline.
///
/// It does mean this exercises `curl` specifically: `wget` speaks no `file://`, so on a machine with only the fallback installed this fails where the product would not. That is a property of the scheme a test can reach without a network, not of the fetch.
#[test]
fn a_fetched_module_matching_its_pin_is_placed() {
    let root = tree(
        "curate-module",
        &[(
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        )],
    );
    let module = root.join("libsha2.wasm");
    fs::write(&module, b"\0asm\x01\0\0\0").unwrap();

    let hash = FileHash::of_bytes(&fs::read(&module).unwrap());
    let acquisition = ModuleAcquisition {
        package: "crypto".to_string(),
        name: "sha2".to_string(),
        target: Target::Native,
        url: Address::parse(&format!("file://{}", module.display())).unwrap(),
        hash: hash.clone(),
        written: Row::of(PathBuf::from("curios.toml"), ["foreign", "sha2", "native"]),
        keeper: Keeper::Pin,
    };

    let cabinet = Cabinet::of(&root, None);
    fetch_module(&cabinet, &acquisition, || {}).expect("a delivery matching its pin");

    assert_eq!(
        fs::read(cabinet.foreign(&hash)).unwrap(),
        b"\0asm\x01\0\0\0"
    );
}

/// A fetched module that is not what it was pinned to is refused stating both digests, and files nothing, under the pin or under the digest it has: it is judged before it is filed.
#[test]
fn a_fetched_module_failing_its_pin_is_refused_and_files_nothing() {
    let root = tree(
        "curate-module-refuse",
        &[(
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        )],
    );
    let module = root.join("libsha2.wasm");
    fs::write(&module, b"\0asm\x01\0\0\0").unwrap();

    let pinned = FileHash::parse(&format!("f1:{}", "a".repeat(64))).unwrap();
    let acquisition = ModuleAcquisition {
        package: "crypto".to_string(),
        name: "sha2".to_string(),
        target: Target::Native,
        url: Address::parse(&format!("file://{}", module.display())).unwrap(),
        hash: pinned.clone(),
        written: Row::of(PathBuf::from("curios.toml"), ["foreign", "sha2", "native"]),
        keeper: Keeper::Pin,
    };

    let cabinet = Cabinet::of(&root, None);
    let refusal = fetch_module(&cabinet, &acquisition, || {})
        .expect_err("a delivery failing its pin")
        .render();

    assert!(refusal.starts_with("hash mismatch\n"), "{refusal}");
    assert!(
        refusal.contains(&format!(
            "obtained: `{}`",
            FileHash::of_bytes(b"\0asm\x01\0\0\0")
        )),
        "the refusal states what arrived: {refusal}"
    );
    assert!(
        refusal.contains("├─ try; curios pin foreign sha2 --target native --refresh"),
        "{refusal}"
    );
    assert!(
        !cabinet
            .foreign(&pinned)
            .try_exists()
            .expect("the cabinet is read"),
        "nothing is filed under the pin"
    );
    assert!(
        !cabinet
            .foreign(&FileHash::of_bytes(b"\0asm\x01\0\0\0"))
            .try_exists()
            .expect("the cabinet is read"),
        "nor under the digest it has"
    );
}

/// A tree that is not what its row pins is judged before a file of it is written: refused, it leaves nothing in the cabinet, under the pin or under the digest it has.
#[test]
fn a_tree_failing_its_pin_writes_nothing() {
    let (_origin, root, served) = served(
        "curate-unwritten",
        &[("lib.crs", "pub def get : Type = Type;\n")],
    );
    let arrived = served.hash().clone();
    let pin = TreeHash::parse(&format!("c1:{}", "0".repeat(64))).unwrap();
    let acquisition = Acquisition {
        snapshot: Snapshot {
            hash: TreePin::of(pin.clone(), &served.snapshot.rev),
            ..served.snapshot
        },
        ..served
    };
    let cabinet = Cabinet::of(&root, None);

    let refusal = fetch(&cabinet, &acquisition, || {})
        .expect_err("a tree its pin refuses")
        .render();

    assert!(refusal.starts_with("hash mismatch\n"), "{refusal}");
    assert!(
        !cabinet
            .source(&pin)
            .try_exists()
            .expect("the cabinet is read"),
        "nothing is filed under the pin"
    );
    assert!(
        !cabinet
            .source(&arrived)
            .try_exists()
            .expect("the cabinet is read"),
        "nor under the digest it has"
    );
}

/// A tree hashes alike as it is read from its commit and as it is written, where a directory's name sorts apart from the files beside it: `a-b`, then `a.c`, then what `a/` holds, since `-` and `.` come before `/`. A delivery hashes it one way to judge it and the other to file it, so a disagreement would refuse it.
#[test]
fn a_tree_hashes_alike_read_from_its_commit_and_as_written() {
    let (_origin, root, acquisition) = served(
        "curate-order",
        &[
            ("a/x", "in a\n"),
            ("a.c", "beside a\n"),
            ("a-b", "beside a too\n"),
        ],
    );
    let cabinet = Cabinet::of(&root, None);

    fetch(&cabinet, &acquisition, || {}).unwrap_or_else(|refusal| {
        panic!(
            "the commit's files, hashed as written: {}",
            refusal.render()
        )
    });

    assert_eq!(
        TreeHash::of(&cabinet.source(acquisition.hash())).unwrap(),
        *acquisition.hash()
    );
}

/// What a test serving `files` from a commit names: an acquisition pinned to the hash the same files have with no repository around them, in a project of its own.
fn served(name: &str, files: &[(&str, &str)]) -> (Temporary, Temporary, Acquisition) {
    let measured = tree(&format!("{name}-expected"), files);
    let expected = TreeHash::of(&measured).unwrap();
    let (origin, revision) = origin(&format!("{name}-origin"), files);
    let root = tree(
        name,
        &[(
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        )],
    );
    let acquisition = pinned(&origin, &revision, &expected);

    (origin, root, acquisition)
}

/// A file is delivered as it was committed, whatever the repository's own attributes ask a checkout to make of it: a tree read from its commit converts no line ending, so a commit has one hash on every machine.
#[test]
fn a_tree_is_delivered_as_committed_whatever_its_attributes_ask() {
    let files = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"http\"\n"
            ),
        ),
        (".gitattributes", "*.crs text eol=crlf\n"),
        ("lib.crs", "pub def get : Type = Type;\n"),
    ];
    let (_origin, root, acquisition) = served("curate-attributes", files);
    let cabinet = Cabinet::of(&root, None);

    fetch(&cabinet, &acquisition, || {})
        .unwrap_or_else(|refusal| panic!("the commit's own bytes: {}", refusal.render()));

    assert_eq!(
        fs::read_to_string(cabinet.source(acquisition.hash()).join("lib.crs")).unwrap(),
        "pub def get : Type = Type;\n"
    );
}

/// A symbolic link or a submodule in a commit is refused, named by its path in the tree and with the place it was fetched from, rather than by a path of the staging the refusal leaves behind; nothing is filed.
#[test]
fn a_symbolic_link_or_a_submodule_in_the_tree_is_refused_by_its_path() {
    let files = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"http\"\n"
            ),
        ),
        ("lib.crs", "pub def get : Type = Type;\n"),
    ];

    for (name, held, tag) in [
        ("curate-link", "alias.crs", "symbolic link"),
        ("curate-submodule", "vendored", "submodule"),
    ] {
        let (origin, root, mut acquisition) = served(name, files);
        match tag {
            "symbolic link" => {
                unix::fs::symlink("lib.crs", origin.join(held)).unwrap();
                git(&origin, &["add", held]).unwrap();
            }
            _ => git(
                &origin,
                &[
                    "update-index",
                    "--add",
                    "--cacheinfo",
                    &format!("160000,{},{held}", acquisition.snapshot.rev),
                ],
            )
            .unwrap(),
        }
        git(&origin, &["commit", "--quiet", "-m", "two"]).unwrap();
        acquisition.snapshot.rev = "HEAD".to_string();
        let cabinet = Cabinet::of(&root, None);

        let refusal = fetch(&cabinet, &acquisition, || {})
            .expect_err("a tree may hold no such entry")
            .render();

        assert!(refusal.starts_with(&format!("{tag}\n")), "{refusal}");
        assert!(
            refusal.contains(&format!(
                "the tree fetched from `{}` at `HEAD` holds `{held}`",
                acquisition.url
            )),
            "{refusal}"
        );
        assert!(!cabinet.source(acquisition.hash()).exists(), "{name}");
    }
}

/// The object `git` names where it is run with `arguments` in `directory` and handed `input`.
fn object(directory: &Path, arguments: &[&str], input: &str) -> String {
    let mut running = Command::new("git")
        .current_dir(directory)
        .args(arguments)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    running
        .stdin
        .take()
        .unwrap()
        .write_all(input.as_bytes())
        .unwrap();
    let output = running.wait_with_output().unwrap();

    assert!(output.status.success(), "git {arguments:?}");
    String::from_utf8(output.stdout).unwrap().trim().to_string()
}

/// A tree that holds two paths a file system may take for one is refused on every machine, naming both files and what clashes: two files or two directories apart in case, in letters of any script, one path listed twice, and a file with a path beneath it. Each tree is listed by hand, since a file system or an index would not hold some of them. The control's names differ by more than case.
#[test]
fn two_paths_that_clash_are_refused_naming_both() {
    let (origin, root, acquisition) = served(
        "curate-clash",
        &[("README.md", "x\n"), ("notes.md", "x\n"), ("docs/x", "x\n")],
    );
    let cabinet = Cabinet::of(&root, None);
    fetch(&cabinet, &acquisition, || {})
        .unwrap_or_else(|refusal| panic!("no two of these clash: {}", refusal.render()));

    let blob = object(&origin, &["hash-object", "-w", "--stdin"], "x\n");
    let file = |name: &str| format!("100644 blob {blob}\t{name}\n");
    let beneath = object(&origin, &["mktree"], &file("x"));
    let directory = |name: &str| format!("040000 tree {beneath}\t{name}\n");

    for (listed, [first, second], clash) in [
        (
            [file("README.md"), file("readme.md")],
            ["README.md", "readme.md"],
            "are one name: `README.md` and `readme.md`",
        ),
        (
            [directory("Docs"), directory("docs")],
            ["Docs/x", "docs/x"],
            "are one name: `Docs` and `docs`",
        ),
        (
            [file("\u{c9}t\u{e9}"), file("\u{e9}t\u{e9}")],
            ["\u{c9}t\u{e9}", "\u{e9}t\u{e9}"],
            "are one name: `\u{c9}t\u{e9}` and `\u{e9}t\u{e9}`",
        ),
        // `é` as an `e` with an accent after it: beside `É` as one scalar, which is one with it by both rules at once and by neither alone, and beside `é` as one scalar, which prints as it does.
        (
            [file("e\u{301}t"), file("\u{c9}t")],
            ["e\u{301}t", "\u{c9}t"],
            "the first is written `e\\u{301}t`, and the second `\\u{c9}t`",
        ),
        (
            [directory("e\u{301}"), directory("\u{e9}")],
            ["e\u{301}/x", "\u{e9}/x"],
            "take these for one name: `e\u{301}` and `\u{e9}`",
        ),
        (
            [file("a"), file("a")],
            ["a", "a"],
            "two entries of one name: `a`",
        ),
        (
            [file("a"), directory("a")],
            ["a", "a/x"],
            "two entries of one name: `a`",
        ),
    ] {
        let tree = object(&origin, &["mktree"], &listed.concat());
        let commit = object(&origin, &["commit-tree", "-m", "clash", &tree], "");
        git(&origin, &["update-ref", "refs/heads/clash", &commit]).unwrap();
        let clashing = pinned(&origin, "clash", acquisition.hash());

        let refusal = fetch(&cabinet, &clashing, || {})
            .expect_err("a tree may hold no such pair")
            .render();

        assert!(refusal.starts_with("path collision\n"), "{refusal}");
        assert!(
            refusal.contains(&format!("the tree holds: `{first}`\n│  and: `{second}`\n")),
            "{refusal}"
        );
        assert!(refusal.contains(clash), "{refusal}");
    }
}

/// The refusal of the tree `listed` lists, committed to `origin` on a branch of its own and fetched into `cabinet` against the pin of `acquisition`.
fn refused_listing(
    origin: &Path,
    cabinet: &Cabinet,
    acquisition: &Acquisition,
    listed: &str,
) -> String {
    let tree = object(origin, &["mktree"], listed);
    let commit = object(origin, &["commit-tree", "-m", "listed", &tree], "");
    git(origin, &["update-ref", "refs/heads/listed", &commit]).unwrap();

    fetch(
        cabinet,
        &pinned(origin, "listed", acquisition.hash()),
        || {},
    )
    .expect_err("a delivered tree may hold no such entry")
    .render()
}

/// A tree that holds a repository is refused on every machine, naming the places that show it: a `.git`, a directory or a file, in any case and any directory, and the layout of a repository with no work tree beside it, whether it holds its references or names the directory that does. Each is listed by hand, since an index holds no `.git`. The control holds each of those names with no other beside it, and `.git` within longer ones.
#[test]
fn a_tree_that_holds_a_repository_is_refused_naming_it() {
    let (origin, root, acquisition) = served(
        "curate-repository",
        &[
            ("HEAD", "x\n"),
            (".gitignore", "none\n"),
            ("dot.git/config", "x\n"),
            ("a/refs/x", "x\n"),
            ("b/commondir", "x\n"),
        ],
    );
    let cabinet = Cabinet::of(&root, None);
    fetch(&cabinet, &acquisition, || {})
        .unwrap_or_else(|refusal| panic!("none of these is a repository: {}", refusal.render()));

    let blob = object(&origin, &["hash-object", "-w", "--stdin"], "x\n");
    let file = |name: &str| format!("100644 blob {blob}\t{name}\n");
    let directory = |name: &str, listed: &str| {
        let beneath = object(&origin, &["mktree"], listed);
        format!("040000 tree {beneath}\t{name}\n")
    };

    for (listed, holds) in [
        (directory(".git", &file("config")), "`.git`"),
        (file(".git"), "`.git`"),
        (directory(".GiT", &file("config")), "`.GiT`"),
        (
            directory("src", &directory(".git", &file("config"))),
            "`src/.git`",
        ),
        (
            [file("HEAD"), directory("refs", &file("x"))].concat(),
            "`HEAD` and `refs`",
        ),
        (
            [file("HEAD"), file("commondir")].concat(),
            "`HEAD` and `commondir`",
        ),
        (
            directory(
                "src",
                &[file("head"), directory("Refs", &file("x"))].concat(),
            ),
            "`src/head` and `src/Refs`",
        ),
    ] {
        let refusal = refused_listing(&origin, &cabinet, &acquisition, &listed);

        assert!(refusal.starts_with("repository in a tree\n"), "{refusal}");
        assert!(refusal.contains(&format!("holds {holds}")), "{refusal}");
    }
}

/// A tree that holds a `.curios` is refused on every machine by its place, a directory or a file, in any case and any directory. Each is listed by hand, since a user's own ignore file may name it. The control's names hold it within longer ones.
#[test]
fn a_tree_that_holds_products_is_refused_by_their_place() {
    let (origin, root, acquisition) = served(
        "curate-products",
        &[
            (".curios-notes/x", "x\n"),
            ("curios/x", "x\n"),
            ("a.curios", "x\n"),
        ],
    );
    let cabinet = Cabinet::of(&root, None);
    fetch(&cabinet, &acquisition, || {})
        .unwrap_or_else(|refusal| panic!("none of these is a `.curios`: {}", refusal.render()));

    let blob = object(&origin, &["hash-object", "-w", "--stdin"], "x\n");
    let file = |name: &str| format!("100644 blob {blob}\t{name}\n");
    let directory = |name: &str, listed: &str| {
        let beneath = object(&origin, &["mktree"], listed);
        format!("040000 tree {beneath}\t{name}\n")
    };

    for (listed, place) in [
        (directory(".curios", &file("x")), ".curios"),
        (file(".curios"), ".curios"),
        (directory(".Curios", &file("x")), ".Curios"),
        (
            directory("base", &directory(".curios", &file("x"))),
            "base/.curios",
        ),
    ] {
        let refusal = refused_listing(&origin, &cabinet, &acquisition, &listed);

        assert!(refusal.starts_with("products in a tree\n"), "{refusal}");
        assert!(refusal.contains(&format!("holds `{place}`")), "{refusal}");
    }
}

/// A `rev` is read as what it is, whatever it begins with: one that would read as `git`'s option, and run a command it names, runs nothing and is refused as a revision that names nothing. An address begins with its protocol.
#[test]
fn a_rev_that_reads_as_an_option_runs_nothing() {
    let files = &[("lib.crs", "pub def get : Type = Type;\n")];
    let (origin, root, acquisition) = served("curate-options", files);
    let marker = root.join("ran");
    let hostile = format!("--upload-pack=touch {}; git-upload-pack", marker.display());
    let cabinet = Cabinet::of(&root, None);

    let hostile = pinned(&origin, &hostile, acquisition.hash());
    let refused = fetch(&cabinet, &hostile, || {}).expect_err("no delivery is named");

    assert!(
        !marker.exists(),
        "{hostile} ran what it named: {}",
        refused.render()
    );
}

/// Two fetches of one tree at once, by two dependents or two invocations sharing a cabinet, are both accepted: each stages where it claimed and none clears another's, and the second to file finds the first's entry, which is the same tree.
#[test]
fn two_fetches_of_one_tree_at_once_are_both_accepted() {
    let files = &[("lib.crs", "pub def get : Type = Type;\n")];
    let (_origin, root, acquisition) = served("curate-twice", files);
    let cabinet = Cabinet::of(&root, None);

    let fetched = thread::scope(|scope| {
        let fetches = [(); 4].map(|()| scope.spawn(|| fetch(&cabinet, &acquisition, || {})));

        fetches.map(|fetch| fetch.join().expect("a fetch panics nowhere"))
    });

    for outcome in fetched {
        outcome.unwrap_or_else(|refusal| panic!("one tree, fetched at once: {}", refusal.render()));
    }
    assert!(cabinet.source(acquisition.hash()).join("lib.crs").is_file());
    assert_eq!(
        fs::read_dir(cabinet.families().sources.parent().unwrap())
            .unwrap()
            .filter(|entry| entry
                .as_ref()
                .unwrap()
                .file_name()
                .to_string_lossy()
                .starts_with("staging."))
            .count(),
        0,
        "every staging is removed"
    );
}

/// A module as a publisher serves one: the least a WebAssembly module holds.
const MODULE: &[u8] = b"\0asm\x01\0\0\0";

/// The address `contents` is served at over a network, by this machine, while the test runs: what a delivered package's row must name, since one that names a file of the machine is refused before it is asked for.
fn published(contents: &'static [u8]) -> String {
    let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).unwrap();
    let port = listener.local_addr().unwrap().port();
    thread::spawn(move || {
        for peer in listener.incoming() {
            let mut peer = BufReader::new(peer.unwrap());
            let mut line = String::new();
            // The request's head ends at a blank line, and one with no body is all a fetcher asks with.
            while peer.read_line(&mut line).unwrap() > 0 && line != "\r\n" {
                line.clear();
            }
            let length = contents.len();
            let mut peer = peer.into_inner();
            write!(
                peer,
                "HTTP/1.1 200 OK\r\nContent-Length: {length}\r\nConnection: close\r\n\r\n"
            )
            .unwrap();
            peer.write_all(contents).unwrap();
        }
    });

    format!("http://127.0.0.1:{port}/m.wasm")
}

/// A project whose package `app` pins `dep`, a repository on this machine holding `files` at one commit, to what those files hash to: the repository, and the project.
fn pinning_dep(name: &str, files: &[(&str, &str)]) -> (Temporary, Temporary) {
    let expected = TreeHash::of(&tree(&format!("{name}-expected"), files)).unwrap();
    let (origin, revision) = origin(&format!("{name}-origin"), files);
    let root = tree(
        name,
        &[(
            "curios.toml",
            &fill!(
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\ndep = { git = \"file://${origin}\", rev = \"${revision}\", hash = \"${expected}\" }\n"
                ),
                origin = origin.display(),
                revision,
                expected = TreePin::of(expected, &revision)
            ),
        )],
    );

    (origin, root)
}

/// A row whose `rev` was edited and whose `hash` was not is refused over the tree the cabinet holds for it, and the refusal states what the row would: `curate` asks for the revision it names, whichever tree its `hash` still names, and takes nothing for the row as it stands. So is a row that says of no `rev` that its `hash` was taken there. What it states is then accepted, and nothing more is fetched for a tree the cabinet holds.
#[test]
fn a_row_edited_by_half_is_refused_stating_what_it_would_be() {
    let files = &[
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
    let (_origin, root) = pinning_dep("curate-half", files);
    let tree = TreeHash::of(&tree("curate-half-tree", files)).unwrap();
    let manifest = root.join("curios.toml");
    let curated = || curate(&Governing::of(&root, None).unwrap(), |_| {});
    curated().unwrap_or_else(|refusal| panic!("the row as pinned: {}", refusal.render()));
    let pinned = fs::read_to_string(&manifest).unwrap();
    let (before, row) = pinned.split_once("rev = ").expect("a row at a revision");
    let hash = row.split('"').nth(3).expect("the row's hash");
    let served = TreePin::of(tree.clone(), "v1");

    for (stated, tag) in [
        (hash.to_string(), "revision mismatch"),
        (tree.to_string(), "missing revision"),
    ] {
        fs::write(
            &manifest,
            format!("{before}rev = \"v1\", hash = \"{stated}\" }}\n"),
        )
        .unwrap();
        let refusal = curated().expect_err(tag).render();

        assert!(refusal.starts_with(&format!("{tag}\n")), "{refusal}");
        assert!(
            refusal.contains(&format!("obtained: `{served}`"))
                && refusal.contains(&format!("expected: `{stated}`")),
            "{refusal}"
        );
        assert!(
            !refusal.contains("history was rewritten"),
            "nothing of the repository's moved: {refusal}"
        );
    }

    fs::write(
        &manifest,
        format!("{before}rev = \"v1\", hash = \"{served}\" }}\n"),
    )
    .unwrap();
    assert!(
        curated()
            .unwrap_or_else(|refusal| panic!("what it stated: {}", refusal.render()))
            .is_empty()
    );
}

/// A delivered package's row that says of no `rev` that its `hash` was taken there is refused as every command refuses it, with nothing asked for it, whatever its address: its reader can write no such row, so neither the address nor what it delivers is theirs to mend, and a row of their own beside it mends nothing.
#[test]
fn a_publishers_unmarked_row_is_refused_with_nothing_fetched() {
    let hash = format!("c1:{}", "a".repeat(64));
    let delivered = fill!(
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n\n[dependencies]\nshape = { git = \"file:///shape\", rev = \"v1\", hash = \"${hash}\" }\n"
        ),
        hash
    );
    let (_origin, root) = pinning_dep(
        "curate-unmarked",
        &[("curios.toml", &delivered), ("lib.crs", "")],
    );
    let manifest = root.join("curios.toml");
    let stated = fs::read_to_string(&manifest).unwrap();

    for own in [
        String::new(),
        format!(
            "shape = {{ git = \"file:///shape\", rev = \"v1\", hash = \"{hash}:3bfc269594ef6492\" }}\n"
        ),
    ] {
        fs::write(&manifest, format!("{stated}{own}")).unwrap();
        let mut asked = Vec::new();
        let refusal = curate(&Governing::of(&root, None).unwrap(), |fetch| {
            if let Fetch::Package(acquisition) = fetch {
                asked.push(acquisition.name.clone());
            }
        })
        .expect_err("a publisher's row with no mark")
        .render();

        assert!(
            refusal.starts_with("missing revision\n"),
            "{own}: {refusal}"
        );
        assert!(
            refusal.contains("`dep` was delivered, and its manifest is its publisher's")
                && refusal.contains("only another `rev` of `dep` can state it"),
            "{own}: {refusal}"
        );
        assert!(!asked.contains(&"shape".to_string()), "{own}: {asked:?}");
    }
}

/// A row a delivered package states is fetched over a network alone: one that names a file of this machine is refused before `git` is asked for it, and a row of the project's own for the same tree, which may name one, is fetched in its place.
#[test]
fn a_delivered_packages_address_is_asked_of_a_network() {
    let shape = &[
        (
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"shape\"\n"
            ),
        ),
        ("lib.crs", ""),
    ];
    let expected = TreeHash::of(&tree("curate-network-expected", shape)).unwrap();
    let (origin, revision) = origin("curate-network-shape", shape);
    let row = fill!(
        "shape = { git = \"file://${origin}\", rev = \"${revision}\", hash = \"${expected}\" }\n",
        origin = origin.display(),
        revision,
        expected = TreePin::of(expected.clone(), &revision)
    );
    let delivered = fill!(
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n\n[dependencies]\n${row}"
        ),
        row
    );
    let (_origin, root) = pinning_dep(
        "curate-network",
        &[("curios.toml", &delivered), ("lib.crs", "")],
    );
    let governing = Governing::of(&root, None).unwrap();

    let mut asked = Vec::new();
    let refusal = curate(&governing, |fetch| {
        if let Fetch::Package(acquisition) = fetch {
            asked.push(acquisition.name.clone());
        }
    })
    .expect_err("a publisher's row that names a file")
    .render();

    assert!(refusal.starts_with("address of no network\n"), "{refusal}");
    assert!(refusal.contains("`dep` was delivered"), "{refusal}");
    assert_eq!(asked, ["dep"], "nothing is asked for the row refused");

    let manifest = root.join("curios.toml");
    let stated = fs::read_to_string(&manifest).unwrap();
    fs::write(&manifest, format!("{stated}{row}")).unwrap();
    let governing = Governing::of(&root, None).unwrap();
    let curated = curate(&governing, |_| {})
        .unwrap_or_else(|refusal| panic!("the project's own word: {}", refusal.render()));

    assert_eq!(curated.packages.len(), 1, "{curated:?}");
    assert_eq!(curated.packages[0].keeper, Keeper::Pin);
    assert!(governing.cabinet.tree(&expected).is_ok());
    assert_eq!(
        standing_in(&governing).expect("a graph that reads"),
        BTreeSet::from(["shape".to_string()]),
        "the row of one's own that `dep` needs, and not the row of `dep`"
    );
}

/// Of two publishers' rows for one tree, the one asked of a network is fetched, whichever of the two is read first.
#[test]
fn a_publishers_row_asked_of_a_network_is_fetched_ahead_of_one_that_is_not() {
    let row = |package: &str, url: &str| Acquisition {
        name: "shape".to_string(),
        url: Address::parse(url).unwrap(),
        snapshot: Snapshot {
            rev: "abc123".to_string(),
            hash: TreePin::of(
                TreeHash::parse(&format!("c1:{}", "a".repeat(64))).unwrap(),
                "abc123",
            ),
        },
        written: Row::of(PathBuf::from("curios.toml"), ["dependencies", "shape"]),
        keeper: Keeper::Publisher(package.to_string()),
    };

    for unasked in ["file:///shape", "sftp://example.org/shape"] {
        let named = BTreeSet::from([row("one", unasked), row("two", "https://example.org/shape")]);
        let [fetched]: [Acquisition; 1] = chosen(named, &REPOSITORIES, |row| {
            (&row.keeper, &row.url, row.hash().clone())
        })
        .try_into()
        .expect("one row for one tree");

        assert_eq!(
            fetched.url.written(),
            "https://example.org/shape",
            "{unasked}"
        );
    }
}

/// A fetch that fails shows its address without what signs its reader in, in what it says, in what its transport says and in the line of the manifest it quotes: `git` itself hides what stands ahead of the first `@` alone.
#[test]
fn a_failed_fetch_shows_no_password() {
    let hash = format!("c1:{}:b5180223165af358", "a".repeat(64));
    let root = tree(
        "curate-password",
        &[(
            "curios.toml",
            &fill!(
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\ndep = { git = \"https://reader:s3@cret@127.0.0.1:1/dep\", rev = \"HEAD\", hash = \"${hash}\" }\n"
                ),
                hash
            ),
        )],
    );
    let governing = Governing::of(&root, None).unwrap();

    let refusal = curate(&governing, |_| {})
        .expect_err("nothing answers there")
        .render();

    assert!(refusal.contains("https://127.0.0.1:1/dep"), "{refusal}");
    assert!(
        refusal.contains("https://**************@127.0.0.1:1/dep"),
        "the line is quoted, masked: {refusal}"
    );
    assert!(!refusal.contains("cret"), "{refusal}");
}

/// An address names one module: brackets in it are a file's name, and no list of requests.
#[test]
fn an_address_that_holds_a_pattern_names_one_module() {
    let root = tree("curate-pattern", &[]);
    let module = root.join("m[1-3].wasm");
    fs::write(&module, b"\0asm\x01\0\0\0").unwrap();
    let hash = FileHash::of_bytes(b"\0asm\x01\0\0\0");
    let acquisition = ModuleAcquisition {
        package: "app".to_string(),
        name: "m".to_string(),
        target: Target::Native,
        url: Address::parse(&format!("file://{}", module.display())).unwrap(),
        hash: hash.clone(),
        written: Row::of(PathBuf::from("curios.toml"), ["foreign", "m", "native"]),
        keeper: Keeper::Pin,
    };
    let cabinet = Cabinet::of(&root, None);

    fetch_module(&cabinet, &acquisition, || {})
        .unwrap_or_else(|refusal| panic!("one file of that name: {}", refusal.render()));

    assert!(cabinet.module(&hash).is_ok());
}

/// `curate` holds a delivered package to what its hash covers, as the order walk does: a row of it that leaves its tree is refused at the row that pinned it, naming the package and its row, and nothing is fetched for it.
#[test]
fn a_row_a_delivered_package_states_outside_its_tree_is_refused() {
    let (_origin, root) = pinning_dep(
        "curate-uncovered",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"dep\"\n\n[dependencies]\nbase = { path = \"../base\" }\n"
                ),
            ),
            ("lib.crs", ""),
        ],
    );
    let governing = Governing::of(&root, None).unwrap();

    let refusal = curate(&governing, |_| {})
        .expect_err("a row its hash does not cover")
        .render();

    assert!(refusal.starts_with("uncovered dependency\n"), "{refusal}");
    assert!(
        refusal.contains(
            "`dep` was delivered, and its row `base` states `path = \"../base\"`, which climbs out of the tree"
        ),
        "{refusal}"
    );
    assert!(!refusal.contains("try;"), "{refusal}");
}

/// A mismatch on a row of a delivered package's own manifest names no command: that manifest is its publisher's, and no command run in the consumer writes it.
#[test]
fn a_mismatch_on_a_delivered_packages_own_row_names_no_command() {
    let manifest = fill!(
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n\n[foreign.m.native]\nurl = \"${module}\"\nhash = \"f1:${wrong}\"\n"
        ),
        module = published(MODULE),
        wrong = "0".repeat(64)
    );
    let (_origin, root) = pinning_dep(
        "curate-publisher",
        &[("curios.toml", &manifest), ("lib.crs", "")],
    );
    let governing = Governing::of(&root, None).unwrap();

    let refusal = curate(&governing, |_| {})
        .expect_err("a row pinned to another hash")
        .render();

    assert!(refusal.starts_with("hash mismatch\n"), "{refusal}");
    assert!(
        refusal.contains("`dep` was delivered, and its manifest is its publisher's"),
        "{refusal}"
    );
    assert!(!refusal.contains("try;"), "{refusal}");
}

/// A tree or a module edited in the cabinet after it was filed is not held, so the `curate` after it fetches it again, replacing what was there; one held is fetched by nobody.
#[test]
fn what_is_edited_in_the_cabinet_is_fetched_again() {
    let manifest = fill!(
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n\n[foreign.m.native]\nurl = \"${module}\"\nhash = \"${hash}\"\n"
        ),
        module = published(MODULE),
        hash = FileHash::of_bytes(MODULE)
    );
    let files = [("curios.toml", manifest.as_str()), ("lib.crs", "")];
    let (_origin, root) = pinning_dep("curate-again", &files);
    let governing = Governing::of(&root, None).unwrap();
    let hash = TreeHash::of(&tree("curate-again-measured", &files)).unwrap();
    let module = FileHash::of_bytes(MODULE);

    let first = curate(&governing, |_| {}).expect("a tree and a module to fetch");
    assert_eq!((first.packages.len(), first.modules.len()), (1, 1));
    assert!(curate(&governing, |_| {}).unwrap().is_empty());

    fs::write(governing.cabinet.source(&hash).join("lib.crs"), "edited").unwrap();
    fs::write(governing.cabinet.foreign(&module), "edited").unwrap();

    let again = curate(&governing, |_| {}).expect("what was edited, fetched again");
    assert_eq!((again.packages.len(), again.modules.len()), (1, 1));
    assert!(governing.cabinet.tree(&hash).is_ok());
    assert!(governing.cabinet.module(&module).is_ok());
    assert!(curate(&governing, |_| {}).unwrap().is_empty());
}
