use {
    super::*,
    crate::{STALE, Verdicts},
    curios_common::{fill, test_support::*},
    curios_package::{
        FileHash, Governing, Pinning, Repoint, Subject, TreeHash, TreePin, order, pin,
    },
    curios_pipeline::{Fold, Judging},
    curios_surface::open_entrypoint,
    std::{fs, os::unix},
};

/// Write `contents` at `path`, the directories above it made.
fn put(path: &Path, contents: &str) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, contents).unwrap();
}

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("collection", name);
    for (path, contents) in files {
        put(&root.join(path), contents);
    }

    root
}

/// An umbrella's manifest enumerating `members`, as its TOML array spells them.
fn members(members: &str) -> String {
    format!(
        "compiler = \"{}\"\nmembers = [{members}]\n",
        env!("CARGO_PKG_VERSION")
    )
}

/// An umbrella over the members `app` and `base`, each a library of one declaration, beside an entry naming neither.
fn umbrella(name: &str) -> Temporary {
    tree(
        name,
        &[
            ("curios.toml", &members("\"app\", \"base\"")),
            ("app/curios.toml", "name = \"app\"\n"),
            ("app/lib.crs", "pub def word : /std/Str = \"app\";\n"),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", "pub def word : /std/Str = \"base\";\n"),
            ("entry.crs", "/std/print(\"\")\n"),
        ],
    )
}

/// File every unit of the graph of `member`, of the project at `root`, into the project's own cabinet, compiled for `compiled`: what a build over that graph files.
fn file(root: &Path, member: &str, compiled: Compiled) {
    let governing = Governing::of(&root.join(member), None).expect("a governed member");
    let units = order(&governing)
        .expect("a resolvable graph")
        .into_units()
        .into_iter()
        .map(|unit| match compiled {
            Compiled::Built => unit,
            Compiled::Tested => unit.tested(),
        })
        .collect::<Vec<_>>();
    let (entrypoint, loader, _) =
        open_entrypoint(&root.join("entry.crs"), None).expect("an openable entry");
    let verdicts = Verdicts::at(governing.cabinet);

    Fold::new(
        &Judging {
            budget: 1_000_000,
            ..Judging::default()
        },
        &units,
        Some(&verdicts),
    )
    .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
    .expect("a compiling program");
}

/// The objects the own cabinet of the project at `root` holds, by address.
fn objects(root: &Path) -> BTreeSet<String> {
    Cabinet::of(root, None).addresses()
}

/// A collection keeps every object a compilation of its project files: each member's graph, built and tested.
#[test]
fn a_collection_keeps_every_object_its_project_files() {
    let root = umbrella("kept");
    file(&root, "app", Compiled::Built);
    file(&root, "app", Compiled::Tested);
    file(&root, "base", Compiled::Built);
    let filed = objects(&root);

    collect_project(&root, SystemTime::now());

    assert_eq!(filed.len(), 3, "a unit a member and a kind");
    assert_eq!(objects(&root), filed);
}

/// A member the umbrella stops enumerating goes with every object only it reached, and its sibling's stay.
#[test]
fn a_member_no_longer_enumerated_goes_and_its_sibling_stays() {
    let root = umbrella("dropped");
    file(&root, "app", Compiled::Built);
    let sibling = objects(&root);
    file(&root, "base", Compiled::Built);
    put(&root.join("curios.toml"), &members("\"app\""));

    collect_project(&root, SystemTime::now());

    assert_eq!(objects(&root), sibling);
}

/// Nothing is taken where the reach cannot be read whole: with a member's manifest refused, the object of a member the umbrella stopped enumerating stays too.
#[test]
fn nothing_is_taken_where_a_manifest_is_refused() {
    let root = umbrella("refused");
    file(&root, "app", Compiled::Built);
    file(&root, "base", Compiled::Built);
    let filed = objects(&root);
    put(&root.join("curios.toml"), &members("\"app\""));
    put(&root.join("app/curios.toml"), "name = \n");

    collect_project(&root, SystemTime::now());

    assert_eq!(objects(&root), filed);
}

/// What no family of the cabinet or of `.curios/` holds goes, a staging once it is a day old: a layout moved away from is taken, and what a pin is still writing stays.
#[test]
fn what_no_family_holds_goes_and_a_staging_stays_a_day() {
    let root = umbrella("unknown");
    file(&root, "app", Compiled::Built);
    let cabinet = Cabinet::of(&root, None);
    let left = [
        root.join(".curios/stray"),
        cabinet.directory().join("verdicts/old/verdict"),
        cabinet.directory().join("collection"),
    ];
    for path in &left {
        put(path, "left behind");
    }
    let (young, old) = (
        cabinet.directory().join("pinning.1"),
        cabinet.directory().join("pinning.2"),
    );
    put(&young, "being written");
    put(&old, "stopped short");
    fs::File::options()
        .write(true)
        .open(&old)
        .and_then(|file| file.set_modified(SystemTime::now() - STALE * 2))
        .expect("a staging's time is set");

    collect_project(&root, SystemTime::now());

    for path in &left {
        assert!(!path.exists(), "{}", path.display());
    }
    assert!(!cabinet.directory().join("verdicts").exists());
    assert!(young.exists(), "a staging younger than a day stays");
    assert!(!old.exists(), "and an older one goes");
    assert_eq!(objects(&root).len(), 1, "beside the families");
}

/// A payload stays where an executable of the project, its tests or its library's tests are filed, on every target, and one filed under no such name goes, as does a target no compiler builds for.
#[test]
fn a_payload_stays_where_an_executable_or_its_tests_are_filed() {
    let compiler = env!("CARGO_PKG_VERSION");
    let root = tree(
        "payloads",
        &[
            (
                "curios.toml",
                &fill!(
                    "compiler = \"${compiler}\"\nname = \"app\"\n\n[executables]\napp = {}\n",
                    compiler
                ),
            ),
            ("lib.crs", ""),
            ("app.crs", "/std/print(\"\")\n"),
        ],
    );
    let cabinet = Cabinet::of(&root, None);
    let running = super::compiler(&cabinet).expect("a compiler that names itself");
    let filed = |name: &str, target: Target| {
        let path = cabinet.payload_for(&running, target, &payload_address("app", name));
        put(&path, name);

        path
    };
    let kept = ["app", "tests/", "tests/app"]
        .into_iter()
        .flat_map(|name| Target::ALL.map(|target| filed(name, target)))
        .collect::<Vec<_>>();
    let gone = filed("gone", Target::Native);
    let elsewhere = cabinet
        .object(&running, &payload_address("app", "app"))
        .join("wasi");
    put(&elsewhere, "for a target no compiler builds for");
    // Filed by a command that this directory was named to, for a project this one knows nothing of.
    let [beside] = cabinet
        .objects_beside(&running)
        .try_into()
        .expect("the compiler's one other name");
    let another = beside.join("0f/unit");
    put(&another, "another project's");

    collect_project(&root, SystemTime::now());

    for path in kept.iter().chain([&another]) {
        assert!(path.exists(), "{}", path.display());
    }
    assert!(!gone.exists());
    assert!(!elsewhere.exists());
}

/// A tree a manifest pins stays, and a tree and a foreign module no manifest pins any longer go, under its scheme's directory or under another.
#[test]
fn a_tree_stays_while_a_manifest_pins_it() {
    let root = Temporary::new("collection", "trees");
    let delivered = root.join("delivered");
    put(
        &delivered.join("curios.toml"),
        &format!(
            "compiler = \"{}\"\nname = \"http\"\n",
            env!("CARGO_PKG_VERSION")
        ),
    );
    put(&delivered.join("lib.crs"), "");
    let hash = TreeHash::of(&delivered).expect("a tree of regular files");
    let cabinet = Cabinet::of(&root, None);
    let pinned = cabinet.source(&hash);
    fs::create_dir_all(pinned.parent().unwrap()).unwrap();
    fs::rename(&delivered, &pinned).unwrap();
    let (compiler, hash) = (env!("CARGO_PKG_VERSION"), TreePin::of(hash, "abc123"));
    put(
        &root.join("curios.toml"),
        &fill!(
            "compiler = \"${compiler}\"\nname = \"app\"\n\n[dependencies]\nhttp = { git = \"https://example/http\", rev = \"abc123\", hash = \"${hash}\" }\n",
            compiler,
            hash
        ),
    );
    put(&root.join("lib.crs"), "");
    let unpinned = cabinet.source(&TreeHash::parse(&format!("c1:{}", "e".repeat(64))).unwrap());
    put(&unpinned.join("lib.crs"), "");
    let elsewhere = cabinet.families().sources.join("c0/tree");
    put(&elsewhere.join("lib.crs"), "");
    let module = cabinet.foreign(&FileHash::of_bytes(b"a module"));
    put(&module, "a module");

    collect_project(&root, SystemTime::now());

    assert!(pinned.join("lib.crs").is_file());
    assert!(!unpinned.exists());
    assert!(!elsewhere.exists(), "nor a scheme no pinned tree is under");
    assert!(!module.exists());
}

/// A delivered tree collects nothing: it files into the cabinet that delivered it, whose own project reaches what this one does not.
#[test]
fn a_delivered_tree_collects_nothing_of_the_cabinet_that_delivered_it() {
    let root = umbrella("delivered");
    file(&root, "app", Compiled::Built);
    let filed = objects(&root);
    let hash = TreeHash::parse(&format!("c1:{}", "d".repeat(64))).unwrap();
    let delivered = Cabinet::of(&root, None).source(&hash);
    put(
        &delivered.join("curios.toml"),
        &format!(
            "compiler = \"{}\"\nname = \"dep\"\n",
            env!("CARGO_PKG_VERSION")
        ),
    );
    put(&delivered.join("lib.crs"), "");

    collect_project(&delivered, SystemTime::now());

    assert_eq!(objects(&root), filed);
    assert!(delivered.is_dir());
}

/// Nothing is taken from what a link in the cabinet's way leads to: not where `.curios/` is one, nor where a family of the cabinet is.
#[test]
fn nothing_is_taken_through_a_link() {
    for (name, place) in [
        ("linked-products", ".curios"),
        ("linked-objects", ".curios/cabinet/objects"),
    ] {
        let root = umbrella(name);
        let elsewhere = Temporary::new("collection", "elsewhere");
        put(&elsewhere.join("keepsakes/letter"), "mine");
        put(&elsewhere.join("notes"), "mine");
        let link = root.join(place);
        fs::create_dir_all(link.parent().unwrap()).unwrap();
        unix::fs::symlink(&*elsewhere, &link).unwrap();

        collect_project(&root, SystemTime::now());

        assert!(elsewhere.join("keepsakes/letter").is_file(), "{place}");
        assert!(elsewhere.join("notes").is_file(), "{place}");
    }
}

/// The bytes of the module [`fetching`] pins.
const PROBE: &str = "\0asm\u{1}\0\0\0";

/// A package beside a module at an address of this machine, where a pin of it writes, and what the pin is to write.
fn fetching(name: &str) -> (Temporary, Pinning, Repoint) {
    let root = tree(
        name,
        &[
            (
                "curios.toml",
                &format!(
                    "compiler = \"{}\"\nname = \"app\"\n",
                    env!("CARGO_PKG_VERSION")
                ),
            ),
            ("lib.crs", ""),
            ("probe.wasm", PROBE),
        ],
    );
    let pinning =
        Pinning::found(None, &root, None, |_| Ok(())).expect("the package's own manifest");
    let url = format!("file://{}", root.join("probe.wasm").display());

    (root, pinning, Repoint::Fetched { url, rev: None })
}

/// Whether the own cabinet of the project at `root` holds the module [`fetching`] pins.
fn fetched(root: &Path) -> bool {
    Cabinet::of(root, None)
        .module(&FileHash::of_bytes(PROBE.as_bytes()))
        .is_ok()
}

/// What a pin fetched stands once the pin has ended, though a collection of the project ran at each of its steps, between its filing and its row among them.
#[test]
fn what_a_pin_fetched_stands_though_a_collection_ran_at_each_of_its_steps() {
    let (root, pinning, repoint) = fetching("at-each-step");

    let pinned = pin(
        &pinning,
        Subject::Foreign(Target::Native),
        "probe",
        &repoint,
        false,
        |_| collect_project(&root, SystemTime::now()),
    )
    .map_err(|refusal| refusal.render())
    .expect("a module at an address");

    assert!(pinned.wrote);
    assert!(fetched(&root));
}

/// A whole pin between any two steps of a collection keeps what it fetched, whether or not that stood there pinned by nothing before it. With no pin it goes, and what nothing pins goes with it wherever no row was written meanwhile.
#[test]
fn a_pin_between_any_two_steps_of_a_collection_keeps_what_it_fetched() {
    for standing in [false, true] {
        for at in [Some(0), Some(1), Some(2), Some(3), Some(4), None] {
            let case = format!("standing-{standing}-at-{}", at.unwrap_or(5));
            let (root, pinning, repoint) = fetching(&case);
            let pinned = |check| {
                pin(
                    &pinning,
                    Subject::Foreign(Target::Native),
                    "probe",
                    &repoint,
                    check,
                    |_| {},
                )
                .map_err(|refusal| refusal.render())
                .expect("a module at an address");
            };
            let step = |step| {
                if at == Some(step) {
                    pinned(false);
                }
            };
            // A pin that only checks files what it fetched, and writes no row for it.
            if standing {
                pinned(true);
            }
            let stray = Cabinet::of(&root, None).foreign(&FileHash::of_bytes(b"a stray"));
            put(&stray, "a stray");

            step(0);
            let kept = reached(&root).expect("a project read whole");
            step(1);
            let strays = strays(&kept, SystemTime::now());
            step(2);
            staged(&Cabinet::of(&root, None), |staging| {
                let aside = set_aside(strays, staging);
                step(3);
                settle(&root, &kept, aside);

                Ok(())
            })
            .map_err(|refusal| refusal.render())
            .expect("a staging in the project's own cabinet");
            step(4);

            assert_eq!(fetched(&root), at.is_some(), "{case}");
            assert_eq!(stray.exists(), matches!(at, Some(1..=3)), "{case}");
        }
    }
}

/// What a collection set aside goes back where the manifests cannot be read again, for the next one to weigh. The control leaves them as they were, and it goes.
#[test]
fn what_was_set_aside_goes_back_where_the_manifests_cannot_be_read_again() {
    for unreadable in [false, true] {
        let (root, _, _) = fetching(&format!("unreadable-{unreadable}"));
        let stray = Cabinet::of(&root, None).foreign(&FileHash::of_bytes(b"a stray"));
        put(&stray, "a stray");

        let kept = reached(&root).expect("a project read whole");
        let strays = strays(&kept, SystemTime::now());
        staged(&Cabinet::of(&root, None), |staging| {
            let aside = set_aside(strays, staging);
            if unreadable {
                put(&root.join("curios.toml"), "name = ");
            }
            settle(&root, &kept, aside);

            Ok(())
        })
        .map_err(|refusal| refusal.render())
        .expect("a staging in the project's own cabinet");

        assert_eq!(stray.exists(), unreadable);
    }
}

/// What a pin files while a collection holds an altered module of the same digest stays, where that module would go back.
#[test]
fn what_was_filed_since_stays_where_what_was_set_aside_would_go_back() {
    let (root, pinning, repoint) = fetching("filed-since");
    let cabinet = Cabinet::of(&root, None);
    let module = cabinet.foreign(&FileHash::of_bytes(PROBE.as_bytes()));
    put(&module, "altered");

    let kept = reached(&root).expect("a project read whole");
    let strays = strays(&kept, SystemTime::now());
    staged(&cabinet, |staging| {
        let aside = set_aside(strays, staging);
        pin(
            &pinning,
            Subject::Foreign(Target::Native),
            "probe",
            &repoint,
            false,
            |_| {},
        )?;
        settle(&root, &kept, aside);

        Ok(())
    })
    .map_err(|refusal| refusal.render())
    .expect("a module at an address");

    assert!(fetched(&root));
}
