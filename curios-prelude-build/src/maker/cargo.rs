//! What Cargo says of this program: the files it compiled it from, and whether it would build it again.

#[cfg(test)]
mod tests;

use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
    process::{Command, Stdio},
};

/// The files at the workspace's root that every crate's build reads: the manifest, the lock, and the toolchain file naming the compiler.
const ROOT_FILES: [&str; 3] = ["Cargo.toml", "Cargo.lock", "rust-toolchain.toml"];

/// Every file `program` was compiled from: those Cargo lists in the dep-info it writes beside it, which are what the compiler and the build scripts read of every crate of the workspace it links, the manifest of each of those crates, and the workspace's [`ROOT_FILES`]. What a build script generated is left out, being made of files that are listed.
pub fn sources(workspace: &Path, program: &Path) -> Result<Vec<PathBuf>, String> {
    let listing = program.with_extension("d");
    let text =
        fs::read_to_string(&listing).map_err(|error| format!("{}: {error}", listing.display()))?;
    let (_, listed) = text
        .lines()
        .next()
        .and_then(|line| line.split_once(": "))
        .ok_or_else(|| format!("{} lists no source", listing.display()))?;
    let built = program
        .parent()
        .ok_or_else(|| format!("{} is in no directory", program.display()))?;

    let mut sources = ROOT_FILES
        .iter()
        .map(|name| workspace.join(name))
        .collect::<BTreeSet<_>>();
    for source in paths(listed) {
        if source.starts_with(built) {
            continue;
        }
        let manifest = source
            .ancestors()
            .skip(1)
            .map(|directory| directory.join("Cargo.toml"))
            .find(|manifest| manifest.is_file())
            .ok_or_else(|| format!("{} is in no crate", source.display()))?;
        sources.insert(manifest);
        sources.insert(source);
    }

    Ok(sources.into_iter().collect())
}

/// The paths of a dep-info line, a space apart, a space within one written `\ `.
fn paths(listed: &str) -> Vec<PathBuf> {
    let mut paths = Vec::new();
    let mut path = String::new();
    for part in listed.split(' ') {
        match part.strip_suffix('\\') {
            Some(start) => {
                path += start;
                path.push(' ');
            }
            None => paths.push(PathBuf::from(std::mem::take(&mut path) + part)),
        }
    }

    paths
}

/// A crate Cargo built again when it was asked for this program, or `None` where what runs is of the sources as they stand: Cargo alone knows when it began to read a crate, so an edit made while the compiler was at work is one only it can tell of.
pub fn built_again(workspace: &Path) -> Result<Option<String>, String> {
    let asked = Command::new("cargo")
        .args([
            "build",
            "--message-format",
            "json-render-diagnostics",
            "--bin",
            "prelude",
        ])
        // As the steps run it: with every feature in the workspace's one build, and by itself ahead of the compiler as it ships.
        .args(match env!("CURIOS_PRELUDE_PROFILE") {
            "release" => &["--release", "--package", "curios-prelude-build"][..],
            _ => &["--all-features"],
        })
        .current_dir(workspace)
        .stderr(Stdio::inherit())
        .output()
        .map_err(|error| format!("run cargo: {error}"))?;
    if !asked.status.success() {
        return Err("cargo could not say whether this program is of its sources".to_owned());
    }
    let messages = String::from_utf8(asked.stdout)
        .map_err(|error| format!("cargo answered no text: {error}"))?;

    rebuilt(&messages)
}

/// The first crate `messages`, one a line, says was not taken as it stood.
fn rebuilt(messages: &str) -> Result<Option<String>, String> {
    messages
        .lines()
        .find(|message| message.contains("\"fresh\":false"))
        .map(|message| {
            message
                .split_once("\"package_id\":\"")
                .and_then(|(_, rest)| rest.split_once('"'))
                .map(|(package, _)| package.to_owned())
                .ok_or_else(|| format!("cargo names no package in {message}"))
        })
        .transpose()
}
