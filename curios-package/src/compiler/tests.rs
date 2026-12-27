use {super::*, curios_common::test_support::*};

/// A cabinet of its own, in a directory that goes away with the test, beside the guard that removes it.
///
/// Hermetic by construction: the cabinet is the directory named here, so no test can reach a developer's real one. Named as for every project, so what a compiler files under in it is its identity and nothing more.
fn cabinet(name: &str) -> (Temporary, Cabinet) {
    let root = Temporary::new("compiler", name);
    fs::create_dir_all(&root).unwrap();
    let cabinet = Cabinet::of(&root.join("project"), Some(&root));

    (root, cabinet)
}

/// One compiler, one identity — and asking twice costs a `stat` and a page the second time, because the digest is memoized against the binary's stamp.
#[test]
fn a_compiler_identifies_itself_the_same_way_twice() {
    let (_root, cabinet) = cabinet("compiler-stable");

    let first = compiler(&cabinet).expect("a running binary can be stat'd and read");
    let record = cabinet.compiler();
    assert!(record.is_file(), "the digest is recorded for next time");

    let recorded = fs::read_to_string(&record).unwrap();
    assert_eq!(compiler(&cabinet), Ok(first.clone()));
    assert_eq!(
        fs::read_to_string(&record).unwrap(),
        recorded,
        "the second ask reuses the record rather than rewriting it"
    );
    assert!(recorded.ends_with(&first), "{recorded}");
}

/// The memo is staged beside its place and renamed over it, so what the cabinet holds afterwards is the memo and nothing else: no staging file outlives the write, and a reader never opens a half-written one.
#[test]
fn the_memo_is_the_only_file_left_beside_it() {
    let (_root, cabinet) = cabinet("compiler-staged");

    compiler(&cabinet).expect("a compiler that can identify itself");

    let beside = fs::read_dir(cabinet.compiler().parent().unwrap())
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(beside, vec!["compiler".to_string()]);
}

/// A stale record is not believed. Its stamp is what says which binary it describes, so a record naming a different one is recomputed rather than trusted — which is the whole reason the stamp is stored beside the digest.
#[test]
fn a_record_describing_another_binary_is_recomputed() {
    let (_root, cabinet) = cabinet("compiler-stale");
    let truth = compiler(&cabinet).expect("a running binary");

    let record = cabinet.compiler();
    fs::write(&record, "0 0 deadbeef").unwrap();

    assert_eq!(compiler(&cabinet), Ok(truth));
    assert!(
        !fs::read_to_string(&record).unwrap().contains("deadbeef"),
        "the stale record is replaced"
    );
}

/// The same build at another file, installed again or in a second place, leaves the memo as it stands, so a project's own cabinet keeps its mark and the build its name there, whichever of the two asks. Another build writes the memo again.
#[test]
fn a_build_keeps_its_name_at_another_file() {
    let root = Temporary::new("compiler", "compiler-again");
    fs::create_dir_all(&root).unwrap();
    let own = Cabinet::of(&root, None);
    let name = |file: &str, contents: &[u8]| {
        let path = root.join(file);
        fs::write(&path, contents).unwrap();
        let running = Running::at(path).unwrap();
        let identity = identity(&running, &own).expect("the file stands");

        own.name_of(identity).expect("the memo stands")
    };

    let first = name("first", b"a build");
    let memo = fs::read_to_string(own.compiler()).unwrap();
    for file in ["second", "first", "second"] {
        assert_eq!(name(file, b"a build"), first, "{file}");
    }
    assert_eq!(fs::read_to_string(own.compiler()).unwrap(), memo);

    assert_ne!(name("another", b"another build"), first);
    assert_ne!(fs::read_to_string(own.compiler()).unwrap(), memo);
}

/// Where the memo cannot be written, a named cabinet costs another digest the next time and no more, and a project's own has no mark, so its compiler has no name to file under there until it can be.
#[test]
fn a_memo_that_cannot_be_written_leaves_a_projects_own_cabinet_unmarked() {
    let root = Temporary::new("compiler", "compiler-unwritten");
    let own = Cabinet::of(&root, None);
    let named = Cabinet::of(&root.join("project"), Some(own.directory()));
    // A directory stands where the memo would be renamed to.
    fs::create_dir_all(own.compiler()).unwrap();

    compiler(&named).expect("a compiler that can identify itself");
    assert!(matches!(compiler(&own), Err(Unidentified::Unmarked(_))));

    fs::remove_dir(own.compiler()).unwrap();
    compiler(&own).expect("a cabinet that can be marked");
}

/// A compiler whose file is replaced while it runs has no identity from then on, and the cabinet's memo still names the one that ran: what it goes on to conclude is filed for no compiler, and never for the one now at its path.
#[test]
fn a_compiler_replaced_while_it_runs_has_no_identity() {
    let (root, cabinet) = cabinet("compiler-replaced");
    let path = root.join("curios");
    fs::write(&path, b"a compiler").unwrap();
    let running = Running::at(path.clone()).unwrap();
    let own = identity(&running, &cabinet).expect("the file it started from stands");

    let next = root.join("next");
    fs::write(&next, b"a compiler of a later build").unwrap();
    fs::rename(&next, &path).unwrap();

    assert_eq!(identity(&running, &cabinet), Err(Unidentified::Moved));
    assert!(
        fs::read_to_string(cabinet.compiler())
            .unwrap()
            .ends_with(&own)
    );
}

/// Two builds a read-only image gives one length and one time are told apart by how their files open: such an image keeps no time of its own, so what the system says of the two may be one. The control is one build asked twice.
#[test]
fn two_builds_the_system_says_one_thing_of_have_two_stamps() {
    let root = Temporary::new("compiler", "compiler-head");
    fs::create_dir_all(&root).unwrap();
    fs::write(root.join("one"), b"one build").unwrap();
    let said = fs::metadata(root.join("one")).unwrap();

    let of = |contents: &[u8]| stamped(&said, contents).unwrap();
    assert_ne!(of(b"one build"), of(b"two build"));
    assert_eq!(of(b"one build"), of(b"one build"));
}

/// The digest is of the contents, so two different files never share one — which is what lets a reproducible rebuild keep its cache while a behaviourally different compiler loses it.
#[test]
fn two_binaries_digest_differently() {
    let root = Temporary::new("compiler", "compiler-digest");
    fs::create_dir_all(&root).unwrap();
    fs::write(root.join("one"), b"a compiler").unwrap();
    fs::write(root.join("two"), b"a compilor").unwrap();

    let digested = |name: &str| digest(&root.join(name)).expect("a file just written");
    assert_ne!(digested("one"), digested("two"));
    assert_eq!(digested("one"), digested("one"));
}

/// A memo cut inside its digest still bears the running binary's stamp, and is made again: what is left of the digest is no compiler's name. The control is the memo whole.
#[test]
fn a_memo_cut_short_is_made_again() {
    let (_root, cabinet) = cabinet("compiler-cut");
    let truth = compiler(&cabinet).expect("a running binary");
    let record = cabinet.compiler();
    let whole = fs::read_to_string(&record).unwrap();

    for left in [whole.len() - truth.len(), whole.len() - 1, whole.len()] {
        fs::write(&record, &whole[..left]).unwrap();
        assert_eq!(compiler(&cabinet), Ok(truth.clone()), "{left}");
        assert_eq!(fs::read_to_string(&record).unwrap(), whole, "{left}");
    }
}
