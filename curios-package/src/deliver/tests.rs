//! What is written of a fetched commit, each file read from the repository it was fetched into.

use {super::*, curios_common::test_support::Temporary};

/// Two paths a file system takes for one, `é` as one letter and as two among them, are met where the second is written, since what a staging holds was written from the same tree: the refusal names the path and not the staging. One path stands for the pair here, which every file system takes for one.
#[test]
fn a_path_met_twice_is_refused_as_the_trees() {
    let staging = Temporary::new("deliver", "path-met-twice");
    fs::create_dir_all(&*staging).expect("the staging's directory is made");
    let git = Git::in_(&staging).expect("`git` runs");
    git.run(&["init", "--quiet", "--bare"])
        .expect("a repository is made");
    fs::write(staging.join("blob"), "one").expect("the blob's text is written");
    let filed = git
        .run(&["hash-object", "-w", "blob"])
        .expect("the blob is filed");
    let blob = String::from_utf8(filed)
        .expect("a hash is text")
        .trim()
        .to_string();
    let written = |name: &str, paths: [&str; 2]| {
        let tree = staging.join(name);
        fs::create_dir(&tree).expect("the tree's directory is made");
        let files = paths.map(|path| Committed {
            path: path.to_string(),
            blob: blob.clone(),
        });

        git.write(&files, &tree)
            .map_err(|refused| Report::of(None, refused.said).render())
    };

    assert_eq!(written("apart", ["one.crs", "other.crs"]), Ok(()));
    // The second is the first, or is written beneath it, or beneath a directory in it.
    for (name, second) in [
        ("met", "one"),
        ("beneath", "one/x.crs"),
        ("deeper", "one/two/x.crs"),
    ] {
        let refusal = written(name, ["one", second]).expect_err("the second is refused");
        assert!(
            refusal.starts_with("path collision\n")
                && refusal.contains(&format!("another for one name: `{second}`")),
            "{refusal}"
        );
    }
}

/// A fetcher the system will not start is told as one there is no room for, and never as a stream that would have to wait; one that is not installed settles nothing, so the next is tried.
#[test]
fn a_fetcher_the_system_will_not_start_is_told_as_no_more_to_be_had() {
    let address = Address::parse("https://example.com/lib.wasm").unwrap();
    let attempt = |kind| {
        let refused = io::Error::from(kind);

        attempted("curl", Err(refused), "a module", &address)
    };

    let refused = attempt(io::ErrorKind::WouldBlock)
        .expect("a refused start settles the fetch")
        .expect_err("nothing was fetched");
    let refusal = Report::of(None, refused.said).render();
    assert!(
        refusal.contains("the system starts no more threads or processes"),
        "{refusal}"
    );
    assert!(attempt(io::ErrorKind::NotFound).is_none());
}

/// The repository a delivery fetches into, made in `staging`, and a tree's one commit in it on no branch and under no tag: its hash, asked of a repository that is its own remote.
fn unnamed_commit(staging: &Path) -> (Git, String) {
    fs::create_dir_all(staging).expect("the staging's directory is made");
    let git = Git::in_(staging).expect("`git` runs");
    git.run(&["init", "--quiet", "--bare"])
        .expect("a repository is made");
    fs::write(staging.join("empty"), "").expect("the tree's listing is written");
    let line = |arguments: &[&str]| {
        String::from_utf8(git.run(arguments).expect("the object is filed"))
            .expect("a hash is text")
            .trim()
            .to_string()
    };
    let tree = line(&["hash-object", "-w", "-t", "tree", "empty"]);
    let commit = line(&[
        "-c",
        "user.name=author",
        "-c",
        "user.email=author@example.com",
        "commit-tree",
        "-m",
        "one",
        &tree,
    ]);

    (git, commit)
}

/// Three answers of one question, the third asked once the repository is taken away: a name that is there, one that is not, and a `git` that could not look, which is told as itself and never as a name to correct.
#[test]
fn a_git_that_fails_is_no_revision_that_names_nothing() {
    let staging = Temporary::new("deliver", "git-that-fails");
    let (git, made) = unnamed_commit(&staging);
    git.run(&["update-ref", "refs/tags/v1", &made])
        .expect("the tag is written");
    let address = Address::parse("https://example.com/lib").unwrap();
    let asked = |name: &str| {
        git.commit(name, "v2", &address)
            .map_err(|refused| Report::of(None, refused.said).render())
    };

    assert_eq!(asked("v1"), Ok(made));
    let missed = asked("FETCH_HEAD").expect_err("nothing was fetched");
    assert!(
        missed.contains("`v2` names no commit fetched from `https://example.com/lib`"),
        "{missed}"
    );

    fs::remove_dir_all(staging.join(REPOSITORY)).expect("the repository is taken away");
    let failed = asked("v1").expect_err("no repository is there");
    assert!(
        failed.contains("`git rev-parse --verify --quiet` failed")
            && failed.contains(REPOSITORY)
            && !failed.contains("names no commit"),
        "{failed}"
    );
}

/// A commit no branch or tag holds is no wrong revision, and what kept it back is the server's to say: over `git`'s first protocol a server hands out only what it names, and its refusal, which names the commit, is told beneath the miss. Over the second it hands the same commit out.
#[test]
fn a_commit_the_server_keeps_back_is_told_with_why() {
    let remote = Temporary::new("deliver", "unnamed-remote");
    let (served, commit) = unnamed_commit(&remote);
    let named = served
        .run(&[
            "-c",
            "user.name=author",
            "-c",
            "user.email=author@example.com",
            "commit-tree",
            "-m",
            "another",
            &format!("{commit}^{{tree}}"),
        ])
        .expect("the commit a branch holds is filed");
    let named = String::from_utf8(named).expect("a hash is text");
    served
        .run(&["update-ref", "refs/heads/main", named.trim()])
        .expect("the branch is made");
    let url = format!("file://{}", remote.join(REPOSITORY).display());
    let asked = |protocol: &str| {
        let staging = Temporary::new("deliver", &format!("unnamed-{protocol}"));
        fs::create_dir_all(&*staging).expect("the staging's directory is made");
        let git = Git::in_(&staging).expect("`git` runs");
        git.run(&["init", "--quiet", "--bare"])
            .expect("a repository is made");
        git.run(&["config", "protocol.version", protocol])
            .expect("the protocol is written");

        transport_tree(&staging, &Address::parse(&url).unwrap(), &commit, || ())
            .map(|transported| transported.files.len())
            .map_err(|refused| refused.said.into_parts().1)
    };

    assert_eq!(asked("2"), Ok(0));
    let reasons = asked("0").expect_err("the server keeps the commit back");
    let [missed, asked, said] = &reasons[..] else {
        panic!("the miss, what was asked first, and the answer: {reasons:?}");
    };
    assert!(missed.contains("names no commit fetched"), "{missed}");
    assert!(asked.contains("alone first"), "{asked}");
    assert!(said.contains(&commit), "{said}");
}

/// A repository that is not there is told by what was asked of it and where, with why in `git`'s words, and never by the command that asked: its reader wrote an address and a revision, and no reference map.
#[test]
fn a_fetch_that_fails_is_told_by_the_row_and_not_by_the_command() {
    let staging = Temporary::new("deliver", "nowhere");
    fs::create_dir_all(&*staging).expect("the staging's directory is made");
    let url = format!("file://{}", staging.join("nowhere").display());
    let refused = transport_tree(&staging, &Address::parse(&url).unwrap(), "v1", || ())
        .map(|_| ())
        .expect_err("no repository stands there");
    let refusal = Report::of(None, refused.said).render();

    assert!(
        refusal.starts_with(&format!(
            "fetch failed\n│  `v1` could not be fetched from `{url}` with `git`\n│  "
        )),
        "{refusal}"
    );
    assert!(!refusal.contains("refs/heads"), "{refusal}");
}

/// Where `git` fails in the middle of a file, its own words are the reason, and not that the file came out short. The same file read before its object is damaged is hashed whole.
#[test]
fn a_file_git_cannot_finish_is_told_in_its_words() {
    let staging = Temporary::new("deliver", "cut-short");
    let (git, _) = unnamed_commit(&staging);
    let text = (0..20_000_u32)
        .map(|at| at.wrapping_mul(2_654_435_761).to_string())
        .collect::<String>();
    fs::write(staging.join("long"), text).expect("the file's text is written");
    let filed = git
        .run(&["hash-object", "-w", "long"])
        .expect("the file is filed");
    let blob = String::from_utf8(filed)
        .expect("a hash is text")
        .trim()
        .to_string();
    let object = staging
        .join(REPOSITORY)
        .join("objects")
        .join(&blob[..2])
        .join(&blob[2..]);
    let files = [Committed {
        path: "long.crs".to_string(),
        blob,
    }];

    git.hashed(&files).expect("the file is read whole");

    let held = fs::read(&object).expect("the object is read");
    fs::remove_file(&object).expect("the object is taken away");
    fs::write(&object, &held[..held.len() / 2]).expect("half of it is written back");
    let (_, reasons) = git
        .hashed(&files)
        .map(|_| ())
        .expect_err("half an object is no file")
        .said
        .into_parts();
    let [failed, said, file] = &reasons[..] else {
        panic!("what failed, its words, and the file: {reasons:?}");
    };
    assert!(failed.contains("`git cat-file --batch` failed"), "{failed}");
    assert!(said.contains(&files[0].blob), "{said}");
    assert!(file.contains("`long.crs`"), "{file}");
}

/// A `git` that was killed leaves no words, and how it ended is told in their place.
#[test]
fn a_git_that_ends_without_a_word_is_told_by_how_it_ended() {
    let (_, reasons) = output(Command::new("sh").args(["-c", "kill -KILL $$"]), "fetch")
        .expect_err("it was killed")
        .said
        .into_parts();

    assert_eq!(reasons.len(), 2, "{reasons:?}");
    assert!(reasons[1].contains("signal: 9"), "{reasons:?}");
}

/// An entry another command takes away as it is looked at, and the directory over it, stop no filing: what was staged takes the place. With what was staged gone as well there is nothing to file, and that is refused.
#[test]
fn an_entry_taken_away_as_it_is_looked_at_is_filed_over() {
    for staged_too in [false, true] {
        let root = Temporary::new("deliver", &format!("taken-{staged_too}"));
        let (staged, placed) = (root.join("staged"), root.join("sources/c1/digest"));
        for (tree, contents) in [(&staged, "fetched"), (&placed, "altered")] {
            fs::create_dir_all(tree).expect("a tree");
            fs::write(tree.join("lib.crs"), contents).expect("its file");
        }

        let filed = file(&staged, &placed, &root.join("altered"), || {
            fs::remove_dir_all(root.join("sources")).expect("the entry is taken away");
            if staged_too {
                fs::remove_dir_all(&staged).expect("what was staged is taken away");
            }

            false
        });

        assert_eq!(filed.is_ok(), !staged_too);
        assert_eq!(
            fs::read_to_string(placed.join("lib.crs")).ok().as_deref(),
            (!staged_too).then_some("fetched")
        );
    }
}
