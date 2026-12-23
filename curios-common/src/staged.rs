//! A file written whole or not at all: its bytes go to a staging name beside it, and a rename puts them in its place.
//!
//! **A reader holds the file it opened.** A rename over a file replaces its directory entry at once: whoever holds the old one keeps reading it, a running executable among them, which a write in place is refused as a busy text file, and whoever opens the name after reads the new bytes whole, never a file being written. Two writers of one file each put a whole file in its place, and the last stands, save where the file is rewritten from what it held ([`rewrite_whole`]): one that holds something else by then is refused. The staging name is the file's own with the writing process's id and `part` after it, in its directory, so the rename stays on one file system and two processes never stage over each other.

#[cfg(test)]
mod tests;

use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
};

/// What a staging file's name ends with: a file written whole beside the name it is renamed onto, which nothing reads under this one.
pub const STAGING: &str = "part";

/// Write `bytes` to `path` whole: to a staging name beside it, then renamed into its place.
pub fn write_whole(path: &Path, bytes: &[u8]) -> io::Result<()> {
    write_whole_prepared(path, bytes, |_| Ok(()))
}

/// Write `bytes`, made from the text `read`, over the file `path` names, whole: staged beside the file a symbolic link resolves to, under that file's permissions, then renamed into its place. So a link stays a link, the file keeps who may read it, and it holds the bytes it had or these, never part of either. A file closed to writing is refused as a write in place refuses it, since a rename asks only the directory's leave. A hard link to the file keeps the bytes it had.
///
/// **A file that holds neither `read` nor `bytes` is refused and left as it is**: somebody saved it since, and what was made from the older text would take their save away. Asked as late as a stage allows, before the bytes are staged, so a save made while they are written and renamed is still lost: no rename asks what it replaces.
pub fn rewrite_whole(path: &Path, read: &[u8], bytes: &[u8]) -> io::Result<()> {
    let resolved = fs::canonicalize(path)?;
    let permissions = fs::OpenOptions::new()
        .write(true)
        .open(&resolved)?
        .metadata()?
        .permissions();

    write_whole_prepared(&resolved, bytes, |staged| {
        fs::set_permissions(staged, permissions)?;

        let held = fs::read(&resolved)?;
        match held == read || held == bytes {
            true => Ok(()),
            false => Err(io::Error::other(
                "it was changed after this command read it, and is left as it is",
            )),
        }
    })
}

/// Write `bytes` to `path` whole, `prepare` handed the staged file while it is empty, before a byte is in it and before it takes the name: where an executable is made executable, so the name never names a file that cannot run, and where a file's permissions are put on what replaces it, so its bytes are never open to a reader the file was closed to.
pub fn write_whole_prepared(
    path: &Path,
    bytes: &[u8],
    prepare: impl FnOnce(&Path) -> io::Result<()>,
) -> io::Result<()> {
    let staged = staging(path);
    // Taken away first and made where nothing stands: a link of this name would be written through, and what a stopped write left under it is no use.
    if let Err(error) = fs::remove_file(&staged)
        && error.kind() != io::ErrorKind::NotFound
    {
        return Err(error);
    }
    let written = fs::File::create_new(&staged)
        .and_then(|mut file| {
            prepare(&staged)?;
            file.write_all(bytes)
        })
        .and_then(|()| fs::rename(&staged, path));
    if written.is_err() {
        let _ = fs::remove_file(&staged);
    }

    written
}

/// The name `path`'s bytes are staged under: its own, beside it, with this process's id and [`STAGING`] after it.
fn staging(path: &Path) -> PathBuf {
    let mut name = path.file_name().unwrap_or_default().to_os_string();
    name.push(format!(".{}.{STAGING}", std::process::id()));

    path.with_file_name(name)
}
