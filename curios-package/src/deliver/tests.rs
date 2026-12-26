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
                && refusal.contains(&format!("`{second}` is one name with")),
            "{refusal}"
        );
    }
}

/// Three answers of one question, the third asked once the repository is taken away: a name that is there, one that is not, and a `git` that could not look, which is told as itself and never as a name to correct.
#[test]
fn a_git_that_fails_is_no_revision_that_names_nothing() {
    let staging = Temporary::new("deliver", "git-that-fails");
    fs::create_dir_all(&*staging).expect("the staging's directory is made");
    let git = Git::in_(&staging).expect("`git` runs");
    git.run(&["init", "--quiet", "--bare"])
        .expect("a repository is made");
    let line = |printed: Vec<u8>| {
        String::from_utf8(printed)
            .expect("a hash is text")
            .trim()
            .to_string()
    };
    fs::write(staging.join("empty"), "").expect("the tree's listing is written");
    let tree = line(
        git.run(&["hash-object", "-w", "-t", "tree", "empty"])
            .expect("the tree is filed"),
    );
    let made = line(
        git.run(&[
            "-c",
            "user.name=author",
            "-c",
            "user.email=author@example.com",
            "commit-tree",
            "-m",
            "one",
            &tree,
        ])
        .expect("the commit is filed"),
    );
    git.run(&["update-ref", "refs/tags/v1", &made])
        .expect("the tag is written");
    let asked = |name: &str| {
        git.commit(name, "v2", "https://example.com/lib")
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
