//! What a run is performed in: every fact of a repository the runner needs, handed over by whoever runs it, so the runner's own code knows none.
//!
//! **A path a task file states is read from the root**, a command's `in`, a write's path, a produced file and a template alike. **What is fetched is kept beside what reads it**, in a directory of the one name the setting states: a tool, and data a step's command reads, in the runner's own directory's, and data a build reads in the one of the directory its table names `beside`. A value the runner fills, `{!name}`, is one the setting states, and a command whose first word the setting names launches the program it names for that word.
//!
//! Nothing here runs anything or touches a file. A path is a fact about the tree; acting on one is a step's business.

use std::{collections::BTreeMap, ffi::OsString, path::PathBuf};

/// The facts of the repository a run is performed in.
#[derive(Debug, Clone)]
pub struct Setting {
    /// The directory every path a task file states is read from.
    pub root: PathBuf,
    /// The runner's own directory, from the root, whose [`kept`](Self::kept) directory holds the tools and the data a step's command reads.
    pub own: String,
    /// The name of the directory a reader keeps what is fetched for it in, beside what reads it.
    pub kept: String,
    /// The command a person types to run a task, as its help names it.
    pub name: String,
    /// The version its help states.
    pub version: String,
    /// The values the runner fills, each written `{!name}` in a task file, by name.
    pub filled: BTreeMap<String, String>,
    /// The host the run is on, by the key a tool's downloads are each stated under: which download of each tool a run fetches.
    pub host: String,
    /// The program a command launches whose first word is named here, by that word; a command whose first word is not is launched as written, from the `PATH`.
    pub programs: BTreeMap<String, OsString>,
}

impl Setting {
    /// Where the runner keeps what it fetches for the steps: the tools, and the data a step's command reads.
    pub fn downloads(&self) -> PathBuf {
        self.kept_beside(&self.own)
    }

    /// Where what is fetched for `directory`, read from the root, is kept: beside it, in its directory of kept things.
    pub fn kept_beside(&self, directory: &str) -> PathBuf {
        self.root.join(directory).join(&self.kept)
    }
}
