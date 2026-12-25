//! The prelude's images as the checkout keeps them: under `curios-prelude`'s `.artifacts/`, a directory for each set of flags the maker is compiled with, beside a list of what they were made from.
//!
//! **The list says whether they are current, and it is the one thing that does.** A line a file, the digest of what it held and its path under the workspace: every file the maker was compiled from, every file of the library it read, and the images themselves. They are current where each still holds what the list says, which is the one question the build script asks too before it hands them on. It is written last and whole, so images half replaced are images of no list, and its last line says that it ends, so one a stopped machine left short, or empty, is no list. Its paths are under the workspace, so a checkout elsewhere holding the same files holds current images once they are copied into it.

#[cfg(test)]
mod tests;

use {
    curios_common::{digest, first_changed, write_whole},
    std::{
        fs::{self, File},
        path::{Path, PathBuf},
    },
};

/// The file the images are listed in.
const LIST: &str = "list";

/// What a list ends on, after the line of its last file: what is missing of one cut short.
const END: &str = "\nend\n";

/// The file a maker holds while it makes them, so of two started at once the second takes what the first made.
const LOCK: &str = "lock";

/// Where the images are, and the workspace their list's paths are under.
pub struct Images<'a> {
    workspace: &'a Path,
    directory: PathBuf,
}

/// What a walk that made the images answers of them.
pub struct Made {
    /// Each file of the library it read, beside the digest of the text it read there.
    pub read: Vec<(PathBuf, String)>,
    /// The images' names, in the order the library that embeds them reads them in.
    pub made: Vec<String>,
}

impl<'a> Images<'a> {
    /// The images a maker compiled with `flags` makes in the checkout at `workspace`.
    pub fn at(workspace: &'a Path, flags: &str) -> Self {
        Self {
            workspace,
            directory: workspace
                .join("curios-prelude/.artifacts")
                .join(digest(flags.as_bytes())),
        }
    }

    /// Whether every file on the list still holds what it says. Images with no list, or one that is not a list, are not.
    pub fn current(&self) -> bool {
        let Ok(text) = fs::read_to_string(self.directory.join(LIST)) else {
            return false;
        };
        let listed = text.strip_suffix(END).and_then(|files| {
            files
                .lines()
                .map(|line| {
                    let (digest, path) = line.split_once(' ')?;

                    Some((PathBuf::from(path), digest.to_owned()))
                })
                .collect::<Option<Vec<_>>>()
        });

        listed.is_some_and(|listed| {
            first_changed(&listed, |path| {
                let held = fs::read(self.workspace.join(path)).ok()?;

                Some(digest(&held))
            })
            .is_none()
        })
    }

    /// Have `walk` make the images in the directory it is handed, and list them after `sources`, what the maker was compiled from. Nothing where another maker has made them current meanwhile.
    ///
    /// The lock is held over the walk alone, never while Cargo is asked anything: a build that holds Cargo's own may be waiting for these images.
    pub fn make(
        &self,
        sources: Vec<(PathBuf, String)>,
        walk: impl FnOnce(&Path) -> Made,
    ) -> Result<(), String> {
        let refused = |path: &Path, error| format!("{}: {error}", path.display());
        fs::create_dir_all(&self.directory).map_err(|error| refused(&self.directory, error))?;
        let path = self.directory.join(LOCK);
        let lock = File::create(&path).map_err(|error| refused(&path, error))?;
        lock.lock().map_err(|error| refused(&path, error))?;
        if self.current() {
            return Ok(());
        }

        let Made { read, made } = walk(&self.directory);
        let images = digested(made.iter().map(|name| self.directory.join(name)).collect())?;
        let list = sources
            .into_iter()
            .chain(read)
            .chain(images)
            .map(|(file, digest)| {
                // One outside the workspace, which a build script may watch, keeps the path it has.
                let path = file.strip_prefix(self.workspace).unwrap_or(&file);

                format!("{digest} {}", path.display())
            })
            .collect::<Vec<_>>()
            .join("\n")
            + END;
        let path = self.directory.join(LIST);

        write_whole(&path, list.as_bytes()).map_err(|error| refused(&path, error))
    }
}

/// Each of `files` beside the digest of what it holds.
pub fn digested(files: Vec<PathBuf>) -> Result<Vec<(PathBuf, String)>, String> {
    files
        .into_iter()
        .map(|file| {
            let held = fs::read(&file).map_err(|error| format!("{}: {error}", file.display()))?;

            Ok((file, digest(&held)))
        })
        .collect()
}
