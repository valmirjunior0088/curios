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
