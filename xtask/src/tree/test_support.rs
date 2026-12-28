//! What the suites of the reader, the scheduler and the command line share: task files of a test's own, read in a setting of the test's own under a top holding nothing of its own but how long a download waits, so a test holds the runner's rules and no step a repository's files hold.

use {super::*, crate::test_support::*};

/// Where a test's top file is read from, as a refusal names it.
pub const TOP_PATH: &str = "plan.toml";

/// A top holding nothing of its own but the wait a file that declares a download states.
pub const TOP: &str =
    "what = \"The top\"\nconfig.download_timeout = 60\nconfig.download_retries = 2\n";

/// Where a test's group `name` is read from, as a refusal names it.
pub fn group_path(name: &str) -> String {
    format!("plan/{name}.toml")
}

/// The tree the groups `(name, text)` make under the top `top`, read in `setting`.
pub fn tree_in(setting: &Setting, top: &str, files: &[(&str, &str)]) -> Result<Tree, Refusal> {
    let paths = files
        .iter()
        .map(|(name, _)| group_path(name))
        .collect::<Vec<_>>();
    let groups = files
        .iter()
        .zip(&paths)
        .map(|((name, text), path)| (*name, path.as_str(), *text))
        .collect::<Vec<_>>();

    Tree::parse(setting, (TOP_PATH, top), &groups)
}

/// The tree the groups `(name, text)` make under [`TOP`], read in a setting rooted nowhere.
pub fn tree(files: &[(&str, &str)]) -> Result<Tree, Refusal> {
    tree_in(&setting(), TOP, files)
}

/// The message the reader refuses the files with.
pub fn refused(files: &[(&str, &str)]) -> String {
    tree(files).unwrap_err().headline
}

pub fn name(text: &str) -> Name {
    text.split('.').map(str::to_string).collect()
}

/// The item that is the value `fill` alone, `{.x}`.
pub fn alone(fill: Fill) -> Item {
    Item::Word(Word(vec![Piece::Value(fill)]))
}
