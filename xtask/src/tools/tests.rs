//! Where a tool or data is kept and how a run gets it, from task files of the test's own whose tools are fetched for the host of a setting of the test's own, each under a root of the test's own that it removes.

use {
    super::*,
    crate::test_support::*,
    crate::tree::test_support::*,
    crate::*,
    curios_common::fill,
    std::{net::TcpListener, os::unix, process::Command},
};

/// The tree whose top declares `tools` and whose file `a` holds one step running `run`, read in `setting`.
fn tree_of(setting: &Setting, tools: &str, run: &str) -> Tree {
    tree_in(
        setting,
        &format!("what = \"The top\"\n{tools}"),
        &[(
            "a",
            &format!("what = \"A\"\n[s]\nwhat = \"S\"\nrun = [{run}]\n"),
        )],
    )
    .unwrap()
}

/// The tool `name` at version 1.0, fetched on the test's host from `url` at `digest`.
fn fetched(name: &str, url: &str, digest: &str) -> String {
    format!(
        "[tools.{name}]\nversion = \"1.0\"\nurl.{HOST} = \"{url}\"\nsha256.{HOST} = \"{digest}\"\n"
    )
}

/// An address on loopback nothing answers at, for a run that must not download.
fn unanswered(file: &str) -> String {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let address = listener.local_addr().unwrap();
    drop(listener);
    format!("http://{address}/{file}")
}

fn tool(name: &str) -> Name {
    vec!["tools".to_string(), name.to_string()]
}

/// A tool is kept by its name and version in the runner's own directory of kept things: a download kept as one executable is that file, a tarball's executable sits at its path inside, a tool another ships is found in that one's directory, and a bumped version is kept beside the old copy.
#[test]
fn a_tool_is_kept_by_its_name_and_version() {
    let setting = setting();
    let digest = "0".repeat(64);
    let tools = [
        fetched("bare", "https://example.org/bare-linux", &digest),
        fetched("packed", "https://example.org/packed.tar.gz", &digest) + "path = \"bin/packed\"\n",
        "[tools.shipped]\narchive = \".tools.packed\"\npath = \"bin/shipped\"\n".to_string(),
    ]
    .concat();
    let tree = tree_of(
        &setting,
        &tools,
        "[\"{.tools.bare}\", \"{.tools.shipped}\"]",
    );
    let kept = setting.root.join("runner/.kept/tools");

    assert_eq!(
        executable(&setting, &tree, &tool("bare")),
        kept.join("bare-1.0")
    );
    assert_eq!(
        executable(&setting, &tree, &tool("packed")),
        kept.join("packed-1.0/bin/packed")
    );
    assert_eq!(
        executable(&setting, &tree, &tool("shipped")),
        kept.join("packed-1.0/bin/shipped")
    );
    let bumped = tree_of(
        &setting,
        &fetched("bare", "https://example.org/bare-linux", &digest).replace("1.0", "1.1"),
        "[\"{.tools.bare}\"]",
    );
    assert_eq!(
        executable(&setting, &bumped, &tool("bare")),
        kept.join("bare-1.1")
    );

    let Instruction::Command { words, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };
    assert_eq!(
        Values::new(&setting, &tree, &GivenValues::new()).command(words),
        Ok(Some(vec![
            kept.join("bare-1.0").to_string_lossy().into_owned(),
            kept.join("packed-1.0/bin/shipped")
                .to_string_lossy()
                .into_owned(),
        ]))
    );
}

/// A step finds first on its `PATH` the directory of each tool it names that is kept as a directory, so a launch inside it finds what ships beside it; a tool kept as one executable has nothing beside it to find.
#[test]
fn a_step_finds_the_directory_of_each_tool_kept_as_one_first() {
    let setting = setting();
    let digest = "0".repeat(64);
    let tools = [
        fetched("engine", "https://example.org/engine.tar.gz", &digest) + "path = \"bin/engine\"\n",
        "[tools.manager]\narchive = \".tools.engine\"\npath = \"bin/manager\"\n".to_string(),
        fetched("lone", "https://example.org/lone", &digest),
    ]
    .concat();
    let tree = tree_of(
        &setting,
        &tools,
        "[\"{.tools.manager}\", \"install\"], [\"{.tools.lone}\"], [\"{.tools.engine}\"]",
    );

    assert_eq!(
        directories(&setting, &tree, 0),
        vec![tools_place(&setting).join("engine-1.0/bin")]
    );
}

/// A run on a host a tool has no download for runs nothing, naming the tool and the host.
#[test]
fn a_tool_without_a_download_for_the_host_refuses_the_run() {
    let setting = setting();
    let tools = format!(
        "[tools.elsewhere]\nversion = \"1.0\"\nurl.no-such-host = \"https://example.org/elsewhere\"\nsha256.no-such-host = \"{}\"\n",
        "0".repeat(64)
    );
    let tree = tree_of(&setting, &tools, "[\"{.tools.elsewhere}\"]");

    let refused = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    )
    .unwrap_err();

    assert!(
        refused.contains(&format!("`.tools.elsewhere` has no download for {HOST}")),
        "{refused}"
    );
    assert!(refused.ends_with("nothing run"), "{refused}");
}

/// A tool kept already is read as it stands, with nothing answering where it is published.
#[test]
fn a_tool_kept_already_is_not_fetched_again() {
    let setting = scratch("kept");
    fs::create_dir_all(tools_place(&setting)).unwrap();
    fs::write(tools_place(&setting).join("kept-1.0"), b"kept\n").unwrap();
    let tree = tree_of(
        &setting,
        &fetched("kept", &unanswered("kept"), &"0".repeat(64)),
        "[\"{.tools.kept}\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    fs::remove_dir_all(&setting.root).unwrap();
    assert_eq!(outcome, Ok(()));
}

/// A download placed by hand beside the kept tools is read before the network, checked, and kept as the executable a step runs.
#[test]
fn a_placed_download_is_checked_and_kept_as_an_executable() {
    let setting = scratch("placed");
    fs::create_dir_all(tools_place(&setting)).unwrap();
    fs::write(
        tools_place(&setting).join("placed-download"),
        b"#!/bin/sh\n",
    )
    .unwrap();
    let tree = tree_of(
        &setting,
        &fetched(
            "placed",
            &unanswered("placed-download"),
            &sha256_hex(b"#!/bin/sh\n"),
        ),
        "[\"{.tools.placed}\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    let kept = executable(&setting, &tree, &tool("placed"));
    let held = (fs::read(&kept).ok(), fs::metadata(&kept).ok());
    let _ = fs::remove_dir_all(&setting.root);
    assert_eq!(outcome, Ok(()));
    let (bytes, metadata) = held;
    assert_eq!(bytes.as_deref(), Some(&b"#!/bin/sh\n"[..]));
    assert_eq!(
        unix::fs::PermissionsExt::mode(&metadata.unwrap().permissions()) & 0o777,
        0o755
    );
}

/// A tarball is unpacked into the tool's directory, its top directory taken as the contents, so its path holds whatever the archive's top is called.
#[test]
fn a_placed_tarball_is_unpacked_into_the_tool_s_directory() {
    let setting = scratch("packed");
    let placed = tools_place(&setting).join("packed.tar.gz");
    let staging = setting.root.join("staging");
    fs::create_dir_all(tools_place(&setting)).unwrap();
    fs::create_dir_all(staging.join("packed-v1.0-linux/bin")).unwrap();
    fs::write(staging.join("packed-v1.0-linux/bin/packed"), b"binary\n").unwrap();
    let archived = Command::new("tar")
        .arg("-czf")
        .arg(&placed)
        .arg("-C")
        .arg(&staging)
        .arg("packed-v1.0-linux")
        .status()
        .unwrap();
    assert!(archived.success());
    let tree = tree_of(
        &setting,
        &(fetched(
            "packed",
            &unanswered("packed.tar.gz"),
            &sha256_hex(&fs::read(&placed).unwrap()),
        ) + "path = \"bin/packed\"\n"),
        "[\"{.tools.packed}\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    let held = fs::read(executable(&setting, &tree, &tool("packed"))).ok();
    let _ = fs::remove_dir_all(&setting.root);
    assert_eq!(outcome, Ok(()));
    assert_eq!(held.as_deref(), Some(&b"binary\n"[..]));
}

/// A placed download whose digest is not the files' is refused, and nothing is kept for a step to run.
#[test]
fn a_placed_download_whose_digest_differs_is_refused() {
    let setting = scratch("differs");
    fs::create_dir_all(tools_place(&setting)).unwrap();
    fs::write(tools_place(&setting).join("differs-download"), b"another\n").unwrap();
    let tree = tree_of(
        &setting,
        &fetched(
            "differs",
            &unanswered("differs-download"),
            &sha256_hex(b"pinned\n"),
        ),
        "[\"{.tools.differs}\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    let kept = executable(&setting, &tree, &tool("differs")).exists();
    let _ = fs::remove_dir_all(&setting.root);
    let refused = outcome.unwrap_err();
    assert!(refused.contains("sha256 mismatch"), "{refused}");
    assert!(!kept, "a refused download was kept");
}

/// A placed archive `<name>.tar.gz` beside the kept data of `setting`, whose top holds `cases/one.json` and `other/two.json` under one directory, as a forge generates one at a commit, and the digest of its `cases`.
fn archived(setting: &Setting, name: &str) -> String {
    let staging = setting.root.join("staging");
    fs::create_dir_all(data_place(setting)).unwrap();
    fs::create_dir_all(staging.join("repo-abc/cases")).unwrap();
    fs::create_dir_all(staging.join("repo-abc/other")).unwrap();
    fs::write(staging.join("repo-abc/cases/one.json"), b"[1]").unwrap();
    fs::write(staging.join("repo-abc/other/two.json"), b"[2]").unwrap();
    let archived = Command::new("tar")
        .arg("-czf")
        .arg(data_place(setting).join(format!("{name}.tar.gz")))
        .arg("-C")
        .arg(&staging)
        .arg("repo-abc")
        .status()
        .unwrap();
    assert!(archived.success());
    let digest = tree_sha256_hex(&staging.join("repo-abc/cases")).unwrap();
    fs::remove_dir_all(&staging).unwrap();

    digest
}

/// The top declaring the data `name` at commit `abc`, its archive at `url`, its directory `cases` at `digest`.
fn data_of(name: &str, url: &str, digest: &str) -> String {
    format!(
        "[data.{name}]\nversion = \"abc\"\nurl = \"{url}\"\npath = \"cases\"\nsha256 = \"{digest}\"\n"
    )
}

fn data(name: &str) -> Name {
    vec!["data".to_string(), name.to_string()]
}

/// Data a scheduled step names is kept as its one directory, with the runner's own and apart from the tools, read here from a placed archive with nothing to answer the network.
#[test]
fn data_is_kept_as_its_one_directory_of_a_placed_archive() {
    let setting = scratch("cases");
    let digest = archived(&setting, "cases");
    let tree = tree_of(
        &setting,
        &data_of("cases", &unanswered("cases.tar.gz"), &digest),
        "[\"true\", \"{.data.cases}\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    let kept = data_kept(&setting, &tree, &data("cases"));
    let one = fs::read(kept.join("one.json")).ok();
    let other = kept.join("other").exists();
    let _ = fs::remove_dir_all(&setting.root);
    assert_eq!(outcome, Ok(()));
    assert_eq!(one.as_deref(), Some(&b"[1]"[..]));
    assert_eq!(kept, setting.root.join("runner/.kept/data/cases-abc"));
    assert!(!other, "what no step reads of the archive was kept");
}

/// An archive whose directory's files are not the digest's is refused, and nothing is kept for a step to read.
#[test]
fn data_whose_files_differ_from_its_digest_is_refused() {
    let setting = scratch("differing");
    archived(&setting, "differing");
    let tree = tree_of(
        &setting,
        &data_of(
            "differing",
            &unanswered("differing.tar.gz"),
            &sha256_hex(b"another tree"),
        ),
        "[\"true\", \"{.data.differing}\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    let kept = data_kept(&setting, &tree, &data("differing")).exists();
    let _ = fs::remove_dir_all(&setting.root);
    let refused = outcome.unwrap_err();
    assert!(refused.contains("digest mismatch over cases"), "{refused}");
    assert!(!kept, "refused data was kept");
}

/// Data a build reads is kept beside the directory its table names, under its name and version, in that directory's directory of kept things, for a run none of whose steps names it: its files, published one by one, are each read here where a hand placed it, and the directory holds nothing else. Mutation-checked: with a manifest asked of the directory, the data is refused.
#[test]
fn data_a_build_reads_is_gathered_beside_its_directory_whatever_the_run_s_steps_name() {
    let setting = scratch("tables");
    let kept = setting.root.join("reader/.kept/tables-7.0");
    let placed = setting.root.join("reader/.kept/tables-7.0.placed");
    fs::create_dir_all(placed.join("deeper")).unwrap();
    fs::write(placed.join("one.txt"), b"one").unwrap();
    fs::write(placed.join("deeper/two.txt"), b"two").unwrap();
    let digest = tree_sha256_hex(&placed).unwrap();
    let tree = tree_of(
        &setting,
        &fill!(
            "[data.tables]\nversion = \"7.0\"\nurl = \"${url}\"\nfiles = [\"one.txt\", \"deeper/two.txt\"]\nsha256 = \"${digest}\"\nbeside = \"reader\"\n",
            url = unanswered("published"),
            digest
        ),
        "[\"true\"]",
    );

    let outcome = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    );

    let stated = data_kept(&setting, &tree, &data("tables"));
    let two = fs::read(kept.join("deeper/two.txt")).ok();
    let _ = fs::remove_dir_all(&setting.root);
    assert_eq!(outcome, Ok(()));
    assert_eq!(stated, kept);
    assert_eq!(two.as_deref(), Some(&b"two"[..]));
}

/// Data kept beside a directory that is not there is refused before anything is fetched, and nothing makes the directory.
#[test]
fn data_beside_no_directory_is_refused() {
    let setting = scratch("stray");
    let tree = tree_of(
        &setting,
        &fill!(
            "[data.stray]\nversion = \"7.0\"\nurl = \"${url}\"\nfiles = [\"one.txt\"]\nsha256 = \"${digest}\"\nbeside = \"no-such-directory\"\n",
            url = unanswered("published"),
            digest = "0".repeat(64)
        ),
        "[\"true\"]",
    );

    let refused = fetch(
        &setting,
        &tree,
        &Values::new(&setting, &tree, &GivenValues::new()),
        &[0],
    )
    .unwrap_err();

    let made = setting.root.join("no-such-directory").exists();
    let _ = fs::remove_dir_all(&setting.root);
    assert!(refused.contains("is no directory at the root"), "{refused}");
    assert!(!made, "the directory was made");
}
