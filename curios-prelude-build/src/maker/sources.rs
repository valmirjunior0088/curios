//! What this program was compiled from: the files Cargo names, and whether one has changed since.

#[cfg(test)]
mod tests;

use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
    time::SystemTime,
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

/// The first of `sources` written after `started`, when Cargo was about to be asked for this program, or `None` where Cargo found each as it stands: by the files' times, as Cargo itself decides what it builds again. When Cargo read a file is nowhere this program can ask, so any written since is one it may have read before.
pub fn changed_since(
    sources: &[(PathBuf, String)],
    started: SystemTime,
) -> Result<Option<&Path>, String> {
    for (source, _) in sources {
        let written = fs::metadata(source)
            .and_then(|metadata| metadata.modified())
            .map_err(|error| format!("{}: {error}", source.display()))?;
        if written > started {
            return Ok(Some(source));
        }
    }

    Ok(None)
}
