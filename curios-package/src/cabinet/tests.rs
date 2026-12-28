use {
    super::*,
    crate::{Products, compiler},
    curios_common::test_support::*,
    std::os::{unix, unix::fs::PermissionsExt},
};

/// A hash's scheme is a directory of its own, which is what lets a successor sit beside `c1` rather than replace it.
#[test]
fn a_materialized_tree_files_under_its_scheme() {
    let hash = TreeHash::parse(&format!("c1:{}", "a".repeat(64))).unwrap();

    assert_eq!(
        Cabinet::of(Path::new("/w/u"), None).source(&hash),
        PathBuf::from(format!(
            "/w/u/.curios/cabinet/sources/c1/{}",
            "a".repeat(64)
        ))
    );
}

/// The families never share a namespace, so a package named `c1` cannot land on a scheme's directory, a package named `cabinet` cannot land in the cabinet, and an object cannot land on a payload.
#[test]
fn the_families_do_not_share_a_namespace() {
    let root = PathBuf::from("/w/u");
    let products = Products::at(root.clone());
    let cabinet = Cabinet::of(&root, None);
    let hash = TreeHash::parse(&format!("c1:{}", "b".repeat(64))).unwrap();

    let module = FileHash::parse(&format!("f1:{}", "b".repeat(64))).unwrap();

    let binary = products.built(Target::Native, "c1", "tool");
    let tree = cabinet.source(&hash);
    let fetched = cabinet.foreign(&module);

    assert!(!binary.starts_with(tree.parent().unwrap()));
    assert_eq!(
        fetched,
        PathBuf::from(format!(
            "/w/u/.curios/cabinet/foreign/f1/{}",
            "b".repeat(64)
        )),
        "a fetched module sits in a family of its own"
    );
    assert!(
        !fetched.starts_with(tree.parent().unwrap()),
        "one digest, a tree and a module, two places"
    );
    for product in [
        products.built(Target::Native, "cabinet", "tool"),
        products.built(Target::Browser, "cabinet", "tool"),
        products.documentation("cabinet"),
    ] {
        assert!(
            !product.starts_with(cabinet.directory()),
            "what a command emits stands beside the cabinet: {}",
            product.display()
        );
    }
    assert_eq!(
        products.documentation("c1"),
        PathBuf::from("/w/u/.curios/documentation/c1"),
        "and documentation sits beside the executables, under its package"
    );
    assert_ne!(
        cabinet.unit("compiler", "key"),
        cabinet.payload("compiler", Runs::Native { engine: "e" }, "key"),
        "one address, a unit's file and a payload's"
    );
}

/// Every path a cabinet gives, a family's and a pin's staging alike, for a test holding that one directory holds them all.
fn kept(cabinet: &Cabinet) -> [PathBuf; 9] {
    let hash = TreeHash::parse(&format!("c1:{}", "c".repeat(64))).unwrap();
    let module = FileHash::parse(&format!("f1:{}", "c".repeat(64))).unwrap();

    [
        cabinet.source(&hash),
        cabinet.foreign(&module),
        cabinet.unit("compiler", "key"),
        cabinet.replaced("compiler", "key"),
        cabinet.object("compiler", "key"),
        cabinet.payload("compiler", Runs::Native { engine: "e" }, "key"),
        cabinet.payload("compiler", Runs::Browser, "key"),
        cabinet.compiler(),
        cabinet.staging("1"),
    ]
}

/// A project's own cabinet is one directory of its `.curios/`, holding every family kept for reuse and a pin's staging, so the project shares, moves or clears it as one.
#[test]
fn a_projects_own_cabinet_holds_whole_what_is_kept() {
    let cabinet = Cabinet::of(Path::new("/w/u"), None);

    assert_eq!(cabinet.directory(), Path::new("/w/u/.curios/cabinet"));
    for path in kept(&cabinet) {
        assert!(path.starts_with(cabinet.directory()), "{}", path.display());
    }
}

/// A cabinet named for a run stands in for a project's own whole: everything kept is in the directory named, and nothing in the project's `.curios/`.
#[test]
fn a_named_cabinet_holds_whole_what_is_kept() {
    let cabinet = Cabinet::of(Path::new("/w/u"), Some(Path::new("/shared")));

    for path in kept(&cabinet) {
        assert!(path.starts_with("/shared"), "{}", path.display());
    }
}

/// A browser's payload is a module any browser runs, so it needs no engine in its address, and the two targets file two files in the executable's object, neither read for the other.
#[test]
fn each_target_files_its_payloads_apart() {
    let cabinet = Cabinet::of(Path::new("/w/u"), None);

    assert_ne!(
        cabinet.payload("compiler", Runs::Native { engine: "e" }, "key"),
        cabinet.payload("compiler", Runs::Browser, "key")
    );
    assert!(
        cabinet
            .payload("compiler", Runs::Browser, "key")
            .ends_with("objects/compiler/key/browser")
    );
    assert!(
        cabinet
            .payload("compiler", Runs::Native { engine: "e" }, "key")
            .ends_with("objects/compiler/key/native")
    );
}

/// A tree or a module is held while what is filed under its hash still hashes to it: missing before it is filed, held once it is, and altered once a file of it is edited, stating what it hashes to now.
#[test]
fn an_entry_is_held_while_it_hashes_to_its_name() {
    let root = Temporary::new("cabinet", "held");
    let made = root.join("made");
    fs::create_dir_all(&made).unwrap();
    fs::write(made.join("lib.crs"), "").unwrap();
    let hash = TreeHash::of(&made).unwrap();
    let module = FileHash::of_bytes(b"a module");
    let cabinet = Cabinet::of(&root, None);

    assert!(matches!(cabinet.tree(&hash), Err(Unheld::Missing)));
    assert!(matches!(cabinet.module(&module), Err(Unheld::Missing)));

    let tree = cabinet.source(&hash);
    fs::create_dir_all(tree.parent().unwrap()).unwrap();
    fs::rename(&made, &tree).unwrap();
    fs::create_dir_all(cabinet.foreign(&module).parent().unwrap()).unwrap();
    fs::write(cabinet.foreign(&module), "a module").unwrap();

    assert_eq!(cabinet.tree(&hash).unwrap(), tree);
    assert_eq!(cabinet.module(&module).unwrap(), b"a module");

    fs::write(tree.join("lib.crs"), "edited").unwrap();
    fs::write(cabinet.foreign(&module), "edited").unwrap();

    match cabinet.tree(&hash) {
        Err(Unheld::Altered(found)) => assert_eq!(found, TreeHash::of(&tree).unwrap()),
        held => panic!("an edited tree: {held:?}"),
    }
    match cabinet.module(&module) {
        Err(Unheld::Altered(found)) => assert_eq!(found, FileHash::of_bytes(b"edited")),
        held => panic!("an edited module: {held:?}"),
    }
}

/// A filed tree that cannot be hashed is refused for what it holds, with the command that fetches it again.
#[test]
fn a_filed_tree_that_holds_a_repository_names_curate() {
    let root = Temporary::new("cabinet", "repository");
    let cabinet = Cabinet::of(&root, None);
    let hash = TreeHash::parse(&format!("c1:{}", "a".repeat(64))).unwrap();
    fs::create_dir_all(cabinet.source(&hash).join(".git")).unwrap();

    let refusal = cabinet
        .tree(&hash)
        .expect_err("a repository in a filed tree")
        .refused(
            &Row::of(root.join("curios.toml"), ["dependencies", "dep"]),
            "x",
            "tree",
            &hash,
        )
        .render();

    assert!(refusal.starts_with("repository in a tree\n"), "{refusal}");
    assert!(refusal.contains("try; curios curate"), "{refusal}");
}

/// A delivered tree, and any package beneath it, files into the cabinet that delivered it, so nothing kept of one is written into it; a cabinet named for the run stands in for that one too. The controls stand beside a tree's place and are none.
#[test]
fn a_delivered_tree_files_into_the_cabinet_that_delivered_it() {
    let own = Cabinet::of(Path::new("/w/u"), None);
    let digest = "d".repeat(64);
    let tree = own.source(&TreeHash::parse(&format!("c1:{digest}")).unwrap());

    for project in [tree.clone(), tree.join("packages/base")] {
        assert_eq!(Cabinet::of(&project, None), own);
        assert_eq!(
            Cabinet::of(&project, Some(Path::new("/shared"))).directory(),
            Path::new("/shared")
        );
    }
    for beside in [
        own.directory().join("sources/c1"),
        own.directory().join("sources/c1/short"),
        own.directory().join("foreign/c1").join(&digest),
    ] {
        assert_eq!(Cabinet::holding(&beside), None, "{}", beside.display());
    }
}

/// A project's own cabinet is refused where a link stands at `.curios/`, at the cabinet, or at a place in it a command lists or makes a file in; the control holds a directory there. One the caller named is not asked of, unless what they named is this one.
#[test]
fn a_link_in_the_way_of_a_projects_own_cabinet_is_refused() {
    let root = Temporary::new("cabinet", "linked");
    let elsewhere = root.join("elsewhere");
    fs::create_dir_all(&elsewhere).unwrap();

    for (index, place) in [
        ".curios",
        ".curios/cabinet",
        ".curios/cabinet/compiler",
        ".curios/cabinet/staging.1.0",
        ".curios/cabinet/objects",
        ".curios/cabinet/objects/compiler",
        ".curios/cabinet/objects/compiler/address",
        ".curios/cabinet/sources/c1/digest",
    ]
    .into_iter()
    .enumerate()
    {
        let project = root.join(index.to_string());
        let standing = project.join(place);
        fs::create_dir_all(&standing).unwrap();
        Cabinet::opened(&project, None)
            .unwrap_or_else(|refusal| panic!("{place} is a directory: {}", refusal.render()));

        fs::remove_dir(&standing).unwrap();
        unix::fs::symlink(&elsewhere, &standing).unwrap();
        let refusal = Cabinet::opened(&project, None)
            .expect_err("a link leads what is filed elsewhere")
            .render();

        assert!(refusal.starts_with("symbolic link\n"), "{place}: {refusal}");
        assert!(refusal.contains("`CURIOS_CABINET`"), "{place}: {refusal}");
        assert!(
            Cabinet::opened(&project, Some(&elsewhere)).is_ok(),
            "{place}"
        );
        let named = Cabinet::opened(&project, Some(&project.join(".curios/cabinet")))
            .expect_err("a project's own cabinet is no other for being named")
            .render();
        assert!(named.starts_with("symbolic link\n"), "{place}: {named}");
    }
}

/// A compiler has one name in a project's own cabinet as long as its memo there stands, wherever the project moves. It has another in a copy, whose memo names it and so is not written again, whatever stamp stands beside the digest; and another once the memo was another compiler's.
#[test]
fn a_cabinet_is_marked_apart_from_its_copies() {
    let root = Temporary::new("cabinet", "marked");
    let of = |project: &str| Cabinet::of(&root.join(project), None);
    let name = |project: &str| compiler(&of(project)).expect("a running binary");
    let first = name("first");
    assert_eq!(name("first"), first);

    fs::rename(root.join("first"), root.join("moved")).unwrap();
    assert_eq!(name("moved"), first);

    let memo = fs::read_to_string(of("moved").compiler()).unwrap();
    let (_, digest) = memo.rsplit_once(' ').expect("a stamp and a digest");
    for (copy, came_with) in [
        ("copied", memo.clone()),
        ("published", format!("0 0 {digest}")),
    ] {
        fs::create_dir_all(of(copy).directory()).unwrap();
        fs::write(of(copy).compiler(), came_with).unwrap();
        let own = of(copy).mark().unwrap();

        assert_eq!(name(copy), format!("{digest}-{own}"), "{copy}");
        assert_eq!(of(copy).mark().unwrap(), own, "{copy}");
        assert_ne!(name(copy), first, "{copy}");
    }

    fs::write(of("moved").compiler(), "0 0 another").unwrap();
    assert_ne!(name("moved"), first);
}

/// A directory named outside the project is vouched for, and a compiler files there under its identity alone; one inside it is the project's own however it is written, before it is there and after, and a compiler's name there holds the cabinet's mark.
#[test]
fn a_cabinet_named_inside_its_project_is_the_projects_own() {
    let root = Temporary::new("cabinet", "inside");
    let project = root.join("project");
    fs::create_dir_all(project.join("below")).unwrap();
    unix::fs::symlink(&project, root.join("link")).unwrap();
    let named = |directory: PathBuf| Cabinet::of(&project, Some(&directory)).named;

    for _ in 0..2 {
        for inside in [
            project.join(".curios/cabinet"),
            project.join("below/../.curios/cabinet"),
            root.join("link/.curios/cabinet"),
            root.join("project/../project/below"),
        ] {
            assert!(!named(inside.clone()), "{}", inside.display());
        }
        assert!(named(root.join("elsewhere")));
        assert!(named(root.join("project-beside")));
        fs::create_dir_all(project.join(".curios/cabinet")).unwrap();
    }

    let name = |cabinet: &Cabinet| compiler(cabinet).expect("a running binary");
    let own = Cabinet::of(&project, None);
    let identity = name(&Cabinet::of(&project, Some(&root.join("elsewhere"))));
    assert_eq!(name(&own), format!("{identity}-{}", own.mark().unwrap()));
}

/// A link no command writes through stops nothing: one in what an interrupted delivery left, which `git` may have put there, and one in the place of an object's file, which a filing renames over.
#[test]
fn a_link_nothing_is_written_through_stops_nothing() {
    for place in [
        ".curios/cabinet/staging.1.0/repository/hooks/kept",
        ".curios/cabinet/objects/compiler/address/unit",
    ] {
        let project = Temporary::new("cabinet", "passed");
        let link = project.join(place);
        fs::create_dir_all(link.parent().unwrap()).unwrap();
        unix::fs::symlink("nowhere", &link).unwrap();

        Cabinet::opened(&project, None)
            .unwrap_or_else(|refusal| panic!("{place}: {}", refusal.render()));
    }
}

/// A directory closed to the user whole, as a `sudo` may leave one, stops nothing, since nothing is written in it; one they may enter and not list is refused, since a link in it is followed unseen.
#[test]
fn a_directory_closed_whole_stops_nothing_and_one_only_unlisted_is_refused() {
    let project = Temporary::new("cabinet", "closed");
    let objects = Cabinet::of(&project, None).families().objects;
    fs::create_dir_all(&objects).unwrap();
    let opened = |mode: u32| {
        fs::set_permissions(&objects, fs::Permissions::from_mode(mode)).unwrap();
        let opened = Cabinet::opened(&project, None);
        fs::set_permissions(&objects, fs::Permissions::from_mode(0o700)).unwrap();

        opened
    };

    assert!(opened(0o000).is_ok());
    unix::fs::symlink("nowhere", objects.join("compiler")).unwrap();
    let refusal = opened(0o300)
        .expect_err("a link in it is followed unseen")
        .render();
    assert!(refusal.starts_with("unreadable directory\n"), "{refusal}");
}
