//! The repository's steps, as `cargo xtask <task>`: a runner of the task files `xtask/tasks.toml` and `xtask/tasks/*.toml`.
//!
//! **The files are the plan, and this crate holds the rules any repository's runner would.** Every fact about what the repository runs — each step's commands, what it requires and consumes, the files it produces, the values its commands share, the tools they run and where each is fetched from — is written in the task files, and [`tree`] reads them, refusing before anything runs whatever is out of place or names nothing. What is left here holds for any such tree: [`schedule()`] takes what was asked and everything it runs after, in the order the files write them, [`runner`] performs the steps and reports each, [`values`] fills a command's braces, [`launch`](mod@launch) says what a command's words launch, [`tools`] keeps the tools the steps name, and [`cli`] reads the command line off the tree. Why the steps are data and the runner is rules is `README.md`'s.
//!
//! **What the runner knows of this repository is this file's.** The runner is handed a [`Setting`]: the root, where the task files are and the name the downloads are kept under, the command's name and version, the values it fills, the host, and the program `cargo` is. This file states each and reads the task files as it runs, so an edit to them needs no build.
//!
//! **A job of the repository's own is a script a step runs.** What no single command states — the release, a pin held to its grammar, the agent files' citations — is a script beside the task file of its step, reached as any program is ([`xtask`'s README](../README.md#a-job-of-this-repositorys-own-is-a-script-a-step-runs)).
//!
//! **A dependency of nothing, beside the compiler.** This crate is reached only through the `xtask` alias in `.cargo/config.toml`, and no crate may depend on it: its dependency tree exists to run the workspace's steps, not to be part of the compiler, so it is a crate of the jig the compiler's checks leave out of their selection, as they leave out the bench and the board. Why is the README's decision.

mod setting;
use setting::*;

mod commands;
use commands::*;

mod launch;
use launch::*;

mod refusal;
use refusal::*;

mod download;
use download::*;

mod tree;
use tree::*;

mod values;
use values::*;

mod tools;
use tools::*;

mod schedule;
use schedule::*;

mod runner;
use runner::*;

mod cli;
use cli::*;

use std::{
    collections::BTreeMap,
    env, fs,
    io::{self, IsTerminal},
    path::{Path, PathBuf},
    process::{Command, ExitCode},
};

#[cfg(test)]
mod test_support;

#[cfg(test)]
mod tests;

/// The top's task file, from the root.
const TOP_FILE: &str = "xtask/tasks.toml";

/// The directory whose `.toml` files are the groups under the top, each named after its file.
const GROUPS: &str = "xtask/tasks";

/// The runner's own directory, from the root, which keeps the tools and the data a step's command reads.
const OWN: &str = "xtask";

/// The name of the directory a reader keeps what is fetched for it in: the runner's own, and a crate's whose build reads data, each of which the checkout ignores.
const KEPT: &str = ".artifacts";

/// The triple this runner was built for, which is the host: the task files' `{!host_triple}`, and which download of each tool a run fetches.
const HOST_TRIPLE: &str = env!("CURIOS_HOST_TRIPLE");

/// The workspace root: this crate's manifest directory is one level below it.
fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("xtask sits one level below the workspace root")
        .to_path_buf()
}

/// The setting of this checkout, each value its task files fill computed before the run.
///
/// - `{!host_triple}`, the triple this runner was built for.
/// - `{!cargo_target_dir}`, where cargo puts what it builds, honoring the override cargo itself honors.
/// - `{!cargo_home}`, where cargo fetches what a build depends on and builds it from, honoring the same.
/// - `{!rust_sysroot}`, the toolchain's root, as the `rustc` the repository pins prints it from the root: where a toolchain's own sources stand, which a build records where they are installed.
///
/// `cargo` is the cargo that launched this run: `cargo xtask` is `cargo run`, and cargo sets `CARGO` to the binary performing the build — the toolchain's own, the rustup shim already out of the picture — so a step cannot resolve a second time and land somewhere else.
fn checkout() -> Result<Setting, String> {
    let root = root();
    let target_directory = match env::var_os("CARGO_TARGET_DIR") {
        Some(directory) => root.join(directory),
        None => root.join("target"),
    };
    let cargo_home = match env::var_os("CARGO_HOME") {
        Some(home) => PathBuf::from(home),
        None => env::home_dir().unwrap_or_default().join(".cargo"),
    };
    let sysroot = ask(&root, Command::new("rustc"), &["--print", "sysroot"]).map_err(|error| {
        format!("`{{!rust_sysroot}}` is what `rustc --print sysroot` prints: {error}")
    })?;

    Ok(Setting {
        filled: BTreeMap::from([
            ("host_triple".to_string(), HOST_TRIPLE.to_string()),
            (
                "cargo_target_dir".to_string(),
                target_directory.to_string_lossy().into_owned(),
            ),
            (
                "cargo_home".to_string(),
                cargo_home.to_string_lossy().into_owned(),
            ),
            ("rust_sysroot".to_string(), sysroot.trim().to_string()),
        ]),
        programs: env::var_os("CARGO")
            .map(|cargo| ("cargo".to_string(), cargo))
            .into_iter()
            .collect(),
        root,
        own: OWN.to_string(),
        kept: KEPT.to_string(),
        name: "cargo xtask".to_string(),
        version: env!("CARGO_PKG_VERSION").to_string(),
        host: HOST_TRIPLE.to_string(),
    })
}

/// The task files of the checkout, read as the run starts and resolved in `setting`: the top's, then each `.toml` of [`GROUPS`] by name.
fn read(setting: &Setting) -> Result<Tree, Refusal> {
    let read = |path: &str| {
        fs::read_to_string(setting.root.join(path))
            .map_err(|error| Refusal::about(path, format!("cannot be read: {error}")))
    };
    let unlisted = |error: io::Error| Refusal::about(GROUPS, format!("cannot be read: {error}"));

    let top = read(TOP_FILE)?;
    let mut names = fs::read_dir(setting.root.join(GROUPS))
        .map_err(unlisted)?
        .map(|entry| {
            entry
                .map(|entry| entry.file_name().to_string_lossy().into_owned())
                .map_err(unlisted)
        })
        .collect::<Result<Vec<_>, _>>()?;
    // A task file is a `.toml`, and what else stands beside them, as the programs a subject's steps run do, is none of the runner's: a `.toml` that does not parse is still refused where it is read.
    names.retain(|name| name.ends_with(".toml"));
    names.sort();
    let mut groups = Vec::new();
    for name in names {
        let path = format!("{GROUPS}/{name}");
        let text = read(&path)?;
        groups.push((name.trim_end_matches(".toml").to_string(), path, text));
    }

    Tree::parse(
        setting,
        (TOP_FILE, &top),
        &groups
            .iter()
            .map(|(name, path, text)| (name.as_str(), path.as_str(), text.as_str()))
            .collect::<Vec<_>>(),
    )
}

fn main() -> ExitCode {
    let setting = match checkout() {
        Ok(setting) => setting,
        Err(message) => {
            eprintln!("{message}");

            return ExitCode::FAILURE;
        }
    };
    let tree = match read(&setting) {
        Ok(tree) => tree,
        Err(refusal) => {
            // Painted where standard error is a terminal and `NO_COLOR` says nothing.
            let painted = io::stderr().is_terminal()
                && env::var_os("NO_COLOR").is_none_or(|unpainted| unpainted.is_empty());
            eprintln!("{}", refusal.rendered(painted));

            return ExitCode::FAILURE;
        }
    };

    let Asked { name, given } = asked(&command(&setting, &tree).get_matches());
    let outcome = perform(&setting, &tree, &name, &given);

    match outcome {
        Ok(true) => ExitCode::SUCCESS,
        // A run whose step failed has said so on the line that closes the step, and one held back on a line of its own.
        Ok(false) => ExitCode::FAILURE,
        Err(message) => {
            eprintln!("{message}");

            ExitCode::FAILURE
        }
    }
}
