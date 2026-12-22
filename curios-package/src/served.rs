//! What a `[foreign.<handle>.browser.static]` table serves, read against the disk: every file of each entry, by the page path it is served at.
//!
//! **An entry is a file or a directory of the package's own.** A file is served at its key, and a directory as every file under it, at its key joined with the file's path inside, so a page lays out a directory as the package holds it. Inside a directory a file or directory whose name starts with `.` is skipped — a `.git`, a `.DS_Store`, an editor's swap file — which a person serving a directory does not mean to publish.
//!
//! **Refused rather than followed: a symlink, wherever it stands.** A page serves the package's own files, and a link may name anything on the machine; the tree hash refuses a symlink in a delivered tree for the same reason. A pipe, a socket or a device is refused wherever it stands as well, since what a read of it answers is no file of the package's. An entry whose path names nothing is refused by the entry, and so is a name inside a directory that no page path can spell.

#[cfg(test)]
mod tests;

use {
    crate::{Gateway, MANIFEST, Refused, Row, Step},
    curios_common::{OsError, Report},
    std::{
        fs,
        path::{Path, PathBuf},
    },
};

/// One file a `static` entry serves.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Served {
    /// The entry's page path, which names it.
    pub entry: String,
    /// Where the page serves the file, from the package's root.
    pub page: String,
    /// Where the file is read.
    pub file: PathBuf,
}

impl Gateway {
    /// Every file this gateway's `static` table serves, read against `directory`, its package's own, for the foreign row `row`: in page-path order within each entry, the entries in theirs.
    pub fn served(&self, row: &str, directory: &Path) -> Result<Vec<Served>, Box<Report>> {
        let mut served = Vec::new();

        for (entry, path) in &self.statics {
            let subject = format!("the static entry `{entry}` of the foreign row `{row}`");
            // Every refusal of an entry stands at the entry, in the `static` table of the row's browser table.
            let written = Row::of(
                directory.join(MANIFEST),
                [
                    Step::key("foreign"),
                    Step::key(row),
                    Step::key("browser"),
                    Step::key("static"),
                    Step::key(entry.as_str()),
                ],
            );
            let stand = |refused: Refused| written.refuse(refused);
            let read = linkless(directory, path, &subject).map_err(stand)?;

            match fs::metadata(&read) {
                Ok(metadata) if metadata.is_dir() => {
                    walked(&read, entry, &subject, entry, &mut served).map_err(stand)?;
                }
                Ok(metadata) if metadata.is_file() => served.push(Served {
                    entry: entry.clone(),
                    page: entry.clone(),
                    file: read,
                }),
                Ok(_) => return Err(stand(special(&subject, &read))),
                Err(error) => {
                    return Err(stand(
                        Refused::of("unreadable file")
                            .stating(format_args!("{subject} reads {}", read.display()))
                            .stating(OsError(&error)),
                    ));
                }
            }
        }

        Ok(served)
    }
}

/// `path` under `directory`, refused for `subject` where it, or a directory on the way to it, is a symlink.
fn linkless(directory: &Path, path: &Path, subject: &str) -> Result<PathBuf, Refused> {
    let mut read = directory.to_path_buf();

    for component in path.components() {
        read.push(component);

        if fs::symlink_metadata(&read).is_ok_and(|metadata| metadata.file_type().is_symlink()) {
            return Err(linked(subject, &read));
        }
    }

    Ok(read)
}

/// The refusal of the symlink at `path`, which `subject` reaches.
fn linked(subject: &str, path: &Path) -> Refused {
    Refused::of("symbolic link")
        .stating(format_args!("{subject} reaches {}", path.display()))
        .stating("a page serves the package's own files, and a link may name anything")
}

/// The refusal of what stands at `path`, which `subject` reads, where it is a pipe, a socket or a device.
fn special(subject: &str, path: &Path) -> Refused {
    Refused::of("not a file")
        .stating(format_args!("{subject} reads {}", path.display()))
        .stating("it is neither a file nor a directory")
}

/// Every file under `directory`, served at `page` joined with its path inside, onto `served` for the entry `entry`, which `subject` names.
fn walked(
    directory: &Path,
    page: &str,
    subject: &str,
    entry: &str,
    served: &mut Vec<Served>,
) -> Result<(), Refused> {
    let unreadable = |error: std::io::Error| {
        Refused::of("unreadable directory")
            .stating(format_args!("{subject} reads {}", directory.display()))
            .stating(OsError(&error))
    };

    let mut children = fs::read_dir(directory)
        .map_err(unreadable)?
        .map(|child| child.map(|child| child.path()))
        .collect::<Result<Vec<_>, _>>()
        .map_err(unreadable)?;
    children.sort();

    for child in children {
        let Some(name) = child.file_name().and_then(|name| name.to_str()) else {
            return Err(Refused::of("invalid name")
                .stating(format_args!("{subject} holds {}", child.display()))
                .stating("no page path can spell its name"));
        };
        if name.starts_with('.') {
            continue;
        }

        let metadata = fs::symlink_metadata(&child).map_err(|error| {
            Refused::of("unreadable file")
                .stating(format_args!("{subject} reads {}", child.display()))
                .stating(OsError(&error))
        })?;
        let page = format!("{page}/{name}");

        if metadata.file_type().is_symlink() {
            return Err(linked(subject, &child));
        } else if metadata.is_dir() {
            walked(&child, &page, subject, entry, served)?;
        } else if metadata.is_file() {
            served.push(Served {
                entry: entry.to_string(),
                page,
                file: child,
            });
        } else {
            return Err(special(subject, &child));
        }
    }

    Ok(())
}
