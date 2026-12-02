//! What the runner's suites share: a setting of a test's own, whose places, names and values are none of any repository's, so a test holds the runner's rules and nothing a repository states.

use {
    crate::*,
    std::{collections::BTreeMap, env, fs, path::PathBuf, process},
};

/// The host a test's setting says a run is on, which no real tool publishes a download for.
pub const HOST: &str = "test-host";

/// The setting rooted at `root`: the runner's own directory `runner`, what is fetched kept under `.kept`, the command `run` at 0.1.0, filling `{!place}` and `{!platform}`, on [`HOST`], with `build` launched as `true`.
pub fn setting_at(root: PathBuf) -> Setting {
    Setting {
        root,
        own: "runner".to_string(),
        kept: ".kept".to_string(),
        name: "run".to_string(),
        version: "0.1.0".to_string(),
        filled: BTreeMap::from([
            ("place".to_string(), "/the/place".to_string()),
            ("platform".to_string(), "test-platform".to_string()),
        ]),
        host: HOST.to_string(),
        programs: BTreeMap::from([("build".to_string(), "true".into())]),
    }
}

/// A setting rooted at the system's temporary directory, for a test that writes no file.
pub fn setting() -> Setting {
    setting_at(env::temp_dir())
}

/// A setting rooted at a directory of the test's own, made empty under the system's temporary directory and named by `label` and this process, which the test removes.
pub fn scratch(label: &str) -> Setting {
    let root = env::temp_dir().join(format!("runner-{label}-{}", process::id()));
    let _ = fs::remove_dir_all(&root);
    fs::create_dir_all(&root).unwrap();

    setting_at(root)
}
