//! A file's address: the path a client's address comes to, and the address a path goes out at.

use {
    curios_common::identity,
    lsp_types::{InitializeParams, Uri},
    std::{
        path::{Path, PathBuf},
        str::FromStr,
    },
};

/// A workspace folder: the directory its address comes to, and the address as the client wrote it, with no closing `/`.
#[derive(Debug, Clone)]
struct Folder {
    directory: PathBuf,
    address: String,
}

/// The workspace folders a client opened the session on, a folder inside another ahead of it.
///
/// **Two addresses may come to one file, and the client knows the one it wrote.** A path is followed through its links ([`path_of`]) so that one file is one key, whichever way it was reached; an editor follows none, so a list published at the path's own address is shown in no document opened through a link, and a definition answered at it opens the file a second time. A document goes out at the address it was opened at, and any other file at the one its folder's address leads to.
#[derive(Debug, Clone)]
pub struct Folders(Vec<Folder>);

impl Folders {
    /// The folders `params` names, one whose address is no local path left out.
    pub fn of(params: &InitializeParams) -> Self {
        let mut folders = params
            .workspace_folders
            .iter()
            .flatten()
            .filter_map(|folder| {
                let address = folder.uri.as_str();

                Some(Folder {
                    directory: path_of(&folder.uri)?,
                    address: address.strip_suffix('/').unwrap_or(address).to_string(),
                })
            })
            .collect::<Vec<_>>();
        folders.sort_by_key(|folder| std::cmp::Reverse(folder.directory.components().count()));

        Self(folders)
    }

    /// The address the file at `path` goes out at: `opened`, the one the client opened it at, where it did; else the one the nearest folder holding it leads to; else the path's own.
    pub fn address(&self, path: &Path, opened: Option<&Uri>) -> Option<Uri> {
        if let Some(opened) = opened {
            return Some(opened.clone());
        }

        let below = self.0.iter().find_map(|folder| {
            let below = path.strip_prefix(&folder.directory).ok()?;

            Some(format!("{}/{}", folder.address, encoded(below)))
        });

        Uri::from_str(&below.unwrap_or_else(|| format!("file://{}", encoded(path)))).ok()
    }
}

/// The local path a `file:` URI names, percent-decoded, or `None` for any other scheme — a document this server cannot read is one it does not check.
pub fn path_of(uri: &Uri) -> Option<PathBuf> {
    let text = uri.as_str();
    let rest = text.strip_prefix("file://")?;
    // `file:///home/...` has an empty authority; `file://host/...` names one this server is not.
    let path = match rest.strip_prefix('/') {
        Some(_) => rest,
        None => return None,
    };

    let mut bytes = Vec::with_capacity(path.len());
    let raw = path.as_bytes();
    let mut index = 0;
    while index < raw.len() {
        match raw[index] {
            b'%' if index + 2 < raw.len() => {
                let hex = &path[index + 1..index + 3];
                match u8::from_str_radix(hex, 16) {
                    Ok(byte) => {
                        bytes.push(byte);
                        index += 3;
                    }
                    Err(_) => {
                        bytes.push(b'%');
                        index += 1;
                    }
                }
            }
            byte => {
                bytes.push(byte);
                index += 1;
            }
        }
    }

    Some(identity(Path::new(
        &String::from_utf8_lossy(&bytes).into_owned(),
    )))
}

/// `path` as a `file:` URI spells it, percent-encoding what the scheme reserves.
fn encoded(path: &Path) -> String {
    let mut encoded = String::new();
    for byte in path.to_string_lossy().bytes() {
        match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' | b'/' => {
                encoded.push(byte as char)
            }
            _ => encoded.push_str(&format!("%{byte:02X}")),
        }
    }

    encoded
}
