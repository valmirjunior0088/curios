//! What this program was compiled from: the files Cargo names.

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
    let mut sources = ROOT_FILES
        .iter()
        .map(|name| workspace.join(name))
        .collect::<BTreeSet<_>>();
    for source in listed(program)? {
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

/// The first file `program` was compiled from that was written after it was built, where one was. The program read it as it was before, so what it makes is not of that file as it stands.
///
/// **Only what Cargo lists is asked**, which it holds by the time each was written, so the next build compiles the program again and the answer ends. A manifest it holds by what it says, and one written since may leave the program as it is for good. A file written while Cargo was compiling is older than the program, and is not told. Nor is one whose time is ahead of the clock, which a program built now would still be older than.
pub fn written_since(program: &Path) -> Result<Option<PathBuf>, String> {
    let written = |path: &Path| {
        fs::metadata(path)
            .and_then(|metadata| metadata.modified())
            .map_err(|error| format!("{}: {error}", path.display()))
    };
    let (built, now) = (written(program)?, SystemTime::now());
    for source in listed(program)? {
        let at = written(&source)?;
        if at > built && at <= now {
            return Ok(Some(source));
        }
    }

    Ok(None)
}

/// The files Cargo lists in the dep-info beside `program`, but for what a build script generated.
fn listed(program: &Path) -> Result<Vec<PathBuf>, String> {
    let listing = program.with_extension("d");
    let text =
        fs::read_to_string(&listing).map_err(|error| format!("{}: {error}", listing.display()))?;
    let (_, line) = text
        .lines()
        .next()
        .and_then(|line| line.split_once(": "))
        .ok_or_else(|| format!("{} lists no source", listing.display()))?;
    let built = program
        .parent()
        .ok_or_else(|| format!("{} is in no directory", program.display()))?;

    Ok(paths(line)
        .into_iter()
        .filter(|source| !source.starts_with(built))
        .collect())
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
