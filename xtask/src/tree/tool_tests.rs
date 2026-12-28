//! What the reader holds a tool to: a place at the root's top, a download and a digest for each host, a URL ending in what it fetches, and an archive that ships what names it.

use {
    super::{test_support::*, *},
    crate::test_support::*,
};

const DIGEST: &str = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";

/// The tree whose root declares the tool `t`, its table holding `table`, and whose file `a` runs it.
fn with_tool(table: &str) -> Result<Tree, Refusal> {
    tree_in(
        &setting(),
        &format!("{TOP}[tools.t]\n{table}\n"),
        &[(
            "a",
            "what = \"A\"\n[s]\nwhat = \"S\"\nrun = [[\"{.tools.t}\", \"go\"]]\n",
        )],
    )
}

/// What the reader refuses the tree [`with_tool`] makes with.
fn refused_with(table: &str) -> String {
    with_tool(table).unwrap_err().headline
}

/// A tool `t` at version 1.0 fetched on one host from a URL ending in `tail`.
fn fetched(tail: &str) -> String {
    format!(
        "version = \"1.0\"\nurl.x86_64-unknown-linux-gnu = \"https://example.org/{{.tools.t.version}}/{tail}\"\nsha256.x86_64-unknown-linux-gnu = \"{DIGEST}\""
    )
}

fn tool(tree: &Tree) -> &Fetched {
    match &tree.tools[&name("tools.t")] {
        Tool::Fetched(fetched) => fetched,
        Tool::Shipped { .. } => panic!("the tool is fetched itself"),
    }
}

/// A tool's version is a value its URLs write, and a step that names the tool is handed its executable.
#[test]
fn a_tool_s_url_writes_its_version_and_a_step_names_the_tool() {
    let tree = with_tool(&fetched("t.tar.gz")).unwrap();

    let published = &tool(&tree).downloads["x86_64-unknown-linux-gnu"];
    assert!(
        published
            .url
            .fills()
            .any(|fill| *fill == Fill::Variable(name("tools.t.version")))
    );
    assert_eq!(published.sha256, DIGEST);
    let Instruction::Command { items, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };
    assert_eq!(items[0], alone(Fill::Tool(name("tools.t"))));
}

/// A download is kept by what its URL ends in: a tarball unpacked, a gzipped file decoded, anything else as it is.
#[test]
fn a_download_s_shape_is_read_off_the_end_of_its_url() {
    for (tail, shape) in [
        ("t-linux.tar.gz", Shape::Tarball),
        ("t-linux.gz", Shape::Gzipped),
        ("t-linux", Shape::Bare),
    ] {
        let tree = with_tool(&fetched(tail)).unwrap();

        assert_eq!(
            tool(&tree).downloads["x86_64-unknown-linux-gnu"].shape,
            shape,
            "{tail}"
        );
    }
}

#[test]
fn a_tool_kept_inside_a_directory_is_its_own_name_there_unless_a_path_says_otherwise() {
    let named = with_tool(&fetched("t.tar.gz")).unwrap();
    let pathed = with_tool(&format!("{}\npath = \"bin/t\"", fetched("t.tar.gz"))).unwrap();

    let on = |tree: &Tree| {
        tool(tree).downloads["x86_64-unknown-linux-gnu"]
            .path
            .clone()
    };
    assert_eq!(on(&named), "t");
    assert_eq!(on(&pathed), "bin/t");
}

/// A project that lays its download out otherwise on one host states a path for each, and for no host it has no download for.
#[test]
fn a_path_is_stated_for_every_host_or_for_each() {
    let two = format!(
        "{}\nurl.aarch64-apple-darwin = \"https://example.org/t-mac.tar.gz\"\nsha256.aarch64-apple-darwin = \"{DIGEST}\"",
        fetched("t.tar.gz")
    );
    let each = format!(
        "{two}\npath.x86_64-unknown-linux-gnu = \"bin/t\"\npath.aarch64-apple-darwin = \"T.app/t\""
    );
    let tree = with_tool(&each).unwrap();
    let paths = ["x86_64-unknown-linux-gnu", "aarch64-apple-darwin"]
        .map(|host| tool(&tree).downloads[host].path.as_str());
    assert_eq!(paths, ["bin/t", "T.app/t"]);

    let one = format!("{two}\npath.aarch64-apple-darwin = \"T.app/t\"");
    assert!(refused_with(&one).contains("has no `path.x86_64-unknown-linux-gnu`"));
    let other = format!("{each}\npath.riscv64gc-unknown-linux-gnu = \"bin/t\"");
    assert!(refused_with(&other).contains("has no `url.riscv64gc-unknown-linux-gnu`"));
}

#[test]
fn a_digest_that_is_no_sha256_is_refused() {
    for digest in ["0123", &DIGEST.to_uppercase()] {
        let table = fetched("t").replace(DIGEST, digest);

        assert!(refused_with(&table).contains("is a SHA-256"), "{digest}");
    }
}

/// Every host a tool runs on has a download and a digest, so a digest without a URL, or a URL without one, is refused.
#[test]
fn a_url_and_a_digest_stand_for_the_same_hosts() {
    let digest_alone = format!(
        "{}\nsha256.aarch64-apple-darwin = \"{DIGEST}\"",
        fetched("t")
    );
    let url_alone = format!(
        "{}\nurl.aarch64-apple-darwin = \"https://example.org/t\"",
        fetched("t")
    );

    assert!(refused_with(&digest_alone).contains("has no `url.aarch64-apple-darwin`"));
    assert!(refused_with(&url_alone).contains("has no `sha256.aarch64-apple-darwin`"));
}

/// What a download is kept as is read off the end of its URL, which a value would hide until the run.
#[test]
fn a_url_ending_in_a_value_is_refused() {
    let table = fetched("t").replace("/t\"", "/{.tools.t.version}\"");

    assert!(refused_with(&table).contains("ends in the file it names"));
}

/// An executable another tool's download holds is found beside it in the directory that download is unpacked into, which a download kept as one executable has not.
#[test]
fn a_tool_shipped_in_one_kept_as_a_lone_executable_is_refused() {
    let table = format!(
        "{}\n[tools.u]\narchive = \".tools.t\"\npath = \"bin/u\"",
        fetched("t")
    );

    assert!(refused_with(&table).contains("nothing ships beside it"));
}

#[test]
fn a_tool_shipped_in_another_names_its_path_there() {
    let table = format!("{}\n[tools.u]\narchive = \".tools.t\"", fetched("t.tar.gz"));

    assert!(refused_with(&table).contains("names its `path` there"));
}

/// Every tool is declared at the root's top, one table of them, so a subject's file declaring one is refused.
#[test]
fn a_tool_outside_the_root_is_refused() {
    assert!(
        refused(&[("a", &format!("what = \"A\"\n[tools.t]\n{}\n", fetched("t")))])
            .contains(&format!("belongs at the top of `{TOP_PATH}`"))
    );
}

#[test]
fn tools_below_a_file_s_top_are_refused() {
    assert!(
        refused(&[(
            "a",
            "what = \"A\"\n[s]\nwhat = \"S\"\nrun = [[\"true\"]]\ntools.t = { version = \"1\" }\n"
        )])
        .contains(&format!("belongs at the top of `{TOP_PATH}`"))
    );
}

/// Every download waits, and is asked again, as the top's `config` says, each naming where the wait is stated, and a file that declares one and states no wait is refused, as nobody would have chosen it.
#[test]
fn a_download_waits_as_the_top_says() {
    let tree = with_tool(&fetched("t")).unwrap();
    let patience = &tool(&tree).patience;
    assert_eq!(patience.wait.as_secs(), 60);
    assert_eq!(patience.retries, 2);
    assert_eq!(
        patience.stated,
        format!("`config.download_timeout` in `{TOP_PATH}`")
    );

    let declared = format!("what = \"The top\"\n[tools.t]\n{}\n", fetched("t"));
    let refused = tree_in(&setting(), &declared, &[]).unwrap_err().headline;
    assert!(
        refused.contains("`.tools.t` is downloaded, and no `config.download_timeout` says"),
        "{refused}"
    );
}

/// The top's `config` holds the two settings, a whole number of seconds above zero and a whole number, both stated, and stands nowhere else.
#[test]
fn a_config_of_another_key_value_or_place_is_refused() {
    for (config, reason) in [
        ("config.download_timeout = 0", "a whole number above zero"),
        ("config.download_timeout = -1", "a whole number above zero"),
        (
            "config.download_timeout = \"30s\"",
            "a whole number above zero",
        ),
        ("config.timeout = 30", "`timeout` is no key of `config`"),
        ("config = 30", "`config` is a table"),
        ("config = {}", "`config` states its `download_timeout`"),
        (
            "config.download_timeout = 30",
            "`config` states its `download_retries`",
        ),
        (
            "config.download_timeout = 30\nconfig.download_retries = -1",
            "`download_retries` is how many times more",
        ),
    ] {
        let refused = tree_in(&setting(), &format!("what = \"The top\"\n{config}\n"), &[])
            .unwrap_err()
            .headline;
        assert!(refused.contains(reason), "{config}: {refused}");
    }

    let below = refused(&[("a", "what = \"A\"\nconfig.download_timeout = 60\n")]);
    assert!(
        below.contains(&format!("`config` belongs at the top of `{TOP_PATH}`")),
        "{below}"
    );
}
