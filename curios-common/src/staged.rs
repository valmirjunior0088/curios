//! A file written whole or not at all: its bytes go to a staging name beside it, and a rename puts them in its place.
//!
//! **A reader holds the file it opened.** A rename over a file replaces its directory entry at once: whoever holds the old one keeps reading it, a running executable among them, which a write in place is refused as a busy text file, and whoever opens the name after reads the new bytes whole, never a file being written. Two writers of one file each put a whole file in its place, and the last stands, save where the file is rewritten from what it held ([`rewrite_whole`]): one that holds something else by then is refused. The staging name is the file's own with the writing process's id and `part` after it, in its directory, so the rename stays on one file system and two processes never stage over each other.
//!
//! **What the disk refuses is heard before the rename, where a caller asks.** A disk with its quota spent, or a share, may take every write and refuse the last bytes only as the file is closed, which Rust's `File` drops. So a command that says of a file that it is written hands in how the disk is asked ([`Flush`]), at some milliseconds a file, and an error leaves what stood. A cache, made again by whoever finds it missing, is not asked for, nor are a library's pages, which are hundreds. The name is not asked for: a crash just after may leave the file that stood, or none.

#[cfg(test)]
mod tests;

use {
    crate::{About, OsError, Report, Said},
    std::{
        fs::{self, File},
        io::{self, Write},
        path::{Path, PathBuf},
    },
};

/// What a staging file's name ends with: a file written whole beside the name it is renamed onto, which nothing reads under this one.
pub const STAGING: &str = "part";

/// Asks the disk for a file just written, and answers what it could not keep.
pub type Flush = fn(&File) -> io::Result<()>;

/// Write `bytes` to `path` whole: to a staging name beside it, then renamed into its place, the disk not asked ([`Flush`]).
pub fn write_whole(path: &Path, bytes: &[u8]) -> io::Result<()> {
    write_whole_prepared(path, bytes, |_| Ok(()), |_| Ok(()))
}

/// Write `bytes`, made from the text `read`, over the file `path` names, whole: staged beside the file a symbolic link resolves to, under that file's permissions, then renamed into its place. So a link stays a link, the file keeps who may read it, and it holds the bytes it had or these, never part of either. A file closed to writing is refused as a write in place refuses it, since a rename asks only the directory's leave. A hard link to the file keeps the bytes it had.
///
/// **A file that holds neither `read` nor `bytes` is refused and left as it is**: somebody saved it since, and what was made from the older text would take their save away. Asked last, once the disk has the staged bytes, which may be long in coming: only a save made between that and the rename is lost, no rename asking what it replaces.
pub fn rewrite_whole(
    path: &Path,
    read: &[u8],
    bytes: &[u8],
    flush: impl FnOnce(&File) -> io::Result<()>,
) -> io::Result<()> {
    let resolved = fs::canonicalize(path)?;
    let permissions = fs::OpenOptions::new()
        .write(true)
        .open(&resolved)?
        .metadata()?
        .permissions();

    write_whole_prepared(
        &resolved,
        bytes,
        |staged| fs::set_permissions(staged, permissions),
        |staged| {
            flush(staged)?;

            let held = fs::read(&resolved)?;
            match held == read || held == bytes {
                true => Ok(()),
                false => Err(io::Error::other(
                    "it was changed after this command read it, and is left as it is",
                )),
            }
        },
    )
}

/// Write `bytes` to `path` whole, `prepare` handed the staged file while it is empty, before a byte is in it and before it takes the name: where an executable is made executable, so the name never names a file that cannot run, and where a file's permissions are put on what replaces it, so its bytes are never open to a reader the file was closed to. `settle` is handed it with every byte in it, last before the rename: where the disk is asked for them, and whether what stands may still be replaced.
pub fn write_whole_prepared(
    path: &Path,
    bytes: &[u8],
    prepare: impl FnOnce(&Path) -> io::Result<()>,
    settle: impl FnOnce(&File) -> io::Result<()>,
) -> io::Result<()> {
    let staged = staging(path);
    // Taken away first and made where nothing stands: a link of this name would be written through, and what a stopped write left under it is no use.
    if let Err(error) = fs::remove_file(&staged)
        && error.kind() != io::ErrorKind::NotFound
    {
        return Err(error);
    }
    let written = File::create_new(&staged)
        .and_then(|mut file| {
            prepare(&staged)?;
            file.write_all(bytes)?;
            settle(&file)
        })
        .and_then(|()| fs::rename(&staged, path));
    if written.is_err() {
        let _ = fs::remove_file(&staged);
    }

    written
}

/// Each symbolic link on the way from `directory` to `path` beneath it, the first met first and `path` itself asked last. `directory` is not asked, and there is none past a place nothing stands at.
pub fn links_on_the_way(
    directory: &Path,
    path: &Path,
) -> impl Iterator<Item = io::Result<PathBuf>> {
    let mut at = directory.to_path_buf();

    path.components().filter_map(move |component| {
        at.push(component);

        match fs::symlink_metadata(&at) {
            Ok(metadata) => metadata.file_type().is_symlink().then(|| Ok(at.clone())),
            Err(error)
                if matches!(
                    error.kind(),
                    io::ErrorKind::NotFound | io::ErrorKind::NotADirectory
                ) =>
            {
                None
            }
            Err(error) => Some(Err(error)),
        }
    })
}

/// What stopped [`write_beneath`], by the place it stopped at.
#[derive(Debug)]
pub enum Unwritten {
    /// A symbolic link on the way to a file, met before anything was written.
    Linked(PathBuf),
    /// A directory that could not be asked for links, or made.
    Directory(PathBuf, io::Error),
    /// A file whose bytes could not be had, or written.
    File(PathBuf, io::Error),
}

impl Unwritten {
    /// The report of it, about the place it stopped at.
    pub fn report(&self) -> Report {
        let about =
            |at: &Path, tag: &str| Report::about(About::Path(at.to_path_buf()), Said::line(tag));

        match self {
            Self::Linked(at) => about(at, "symbolic link")
                .stating("files are written beneath it, and a link leads them elsewhere")
                .stating("the project may have brought it, since `git` checks out links")
                .stating("nothing was written: take the link away, or name another directory"),
            Self::Directory(at, error) => {
                about(at, "unwritable directory").stating(OsError(error).to_string())
            }
            Self::File(at, error) => {
                about(at, "unwritable file").stating(OsError(error).to_string())
            }
        }
    }
}

/// Write `files`, each its path beneath `directory` and its bytes, making what directories are missing, `flush` asking the disk for each. A file replaces what stands in its own place, a link among them, and nothing else there is touched.
///
/// **A link on the way to any of them is refused before the first is written.** `directory` is followed wherever it leads, being named by whoever runs the command; what stands beneath it may have come with a project, whose link would put a file over one of its reader's. One made between the asking and the write is written through.
pub fn write_beneath<P: AsRef<Path>, B: AsRef<[u8]>>(
    directory: &Path,
    files: &[(P, B)],
    flush: Flush,
) -> Result<(), Unwritten> {
    for (path, _) in files {
        if let Some(above) = path.as_ref().parent() {
            match links_on_the_way(directory, above).next() {
                None => {}
                Some(Ok(link)) => return Err(Unwritten::Linked(link)),
                Some(Err(error)) => {
                    return Err(Unwritten::Directory(directory.join(above), error));
                }
            }
        }
    }

    for (path, bytes) in files {
        let file = directory.join(path);

        if let Some(above) = file.parent() {
            fs::create_dir_all(above)
                .map_err(|error| Unwritten::Directory(above.to_path_buf(), error))?;
        }
        write_whole_prepared(&file, bytes.as_ref(), |_| Ok(()), flush)
            .map_err(|error| Unwritten::File(file, error))?;
    }

    Ok(())
}

/// The name `path`'s bytes are staged under: its own, beside it, with this process's id and [`STAGING`] after it.
fn staging(path: &Path) -> PathBuf {
    let mut name = path.file_name().unwrap_or_default().to_os_string();
    name.push(format!(".{}.{STAGING}", std::process::id()));

    path.with_file_name(name)
}
