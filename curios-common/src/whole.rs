//! A file read whole, and refused where it is no file or not as long as it says.
//!
//! **What a path leads to may have no end.** Whoever wrote a project chose its links, and a source, a manifest or a module may be one: to a device, which answers for as long as it is read; to a pipe, whose opening waits for somebody to write; or to a file the system makes up as it is read, which states no length and goes on, some of them for as long as the machine has memory. So what stands at a path is asked what it is before it is opened, and a file is read to the length it states.
//!
//! **One that goes on, or ends before, is refused.** It is no such file, or one that changed as it was read, whose bytes so far are a text nobody wrote: a delivered tree whose files change as it is hashed is refused for the same reason.

#[cfg(test)]
mod tests;

use std::{
    fs::{self, File},
    io::{self, Read},
    path::Path,
};

/// The file at `path`, opened: refused unopened where what stands there is a pipe, a socket or a device. A directory is the system's to refuse, in its own words.
///
/// For a reader that takes the parts it states of a file, as a record's does. One that takes it whole is [`read_file`]'s.
pub fn open_file(path: &Path) -> io::Result<File> {
    let kind = fs::metadata(path)?.file_type();

    match kind.is_file() || kind.is_dir() {
        true => File::open(path),
        false => Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "it is neither a file nor a directory",
        )),
    }
}

/// The bytes of the file at `path`, opened as [`open_file`] opens it, and refused where they are more or fewer than it states.
pub fn read_file(path: &Path) -> io::Result<Vec<u8>> {
    let mut file = open_file(path)?;
    let stated = file.metadata()?.len();
    let length = usize::try_from(stated).map_err(io::Error::other)?;
    let mut bytes = Vec::new();
    bytes.try_reserve_exact(length).map_err(io::Error::other)?;

    let read = file.by_ref().take(stated).read_to_end(&mut bytes)?;
    let past = io::copy(&mut file.take(1), &mut io::sink())?;
    let said = match (read == length, past) {
        (true, 0) => return Ok(bytes),
        (true, _) => "it goes on past the length it states",
        (false, _) => "it ends before the length it states",
    };

    Err(io::Error::new(io::ErrorKind::InvalidData, said))
}

/// The text of the file at `path`, read as [`read_file`] reads its bytes.
pub fn read_text(path: &Path) -> io::Result<String> {
    String::from_utf8(read_file(path)?).map_err(|_| {
        io::Error::new(
            io::ErrorKind::InvalidData,
            "stream did not contain valid UTF-8",
        )
    })
}
