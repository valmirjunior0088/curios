//! The documents the editor holds: each known by the address it was opened at, and of the file that address comes to.

use {
    super::path_of,
    curios_common::Source,
    lsp_types::Uri,
    std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
        sync::Arc,
    },
};

/// A document the editor holds: the address it opened it at, the file that address came to last, the version it holds, and its text, one source from an edit to the next, so that its places are found by one index of its lines.
#[derive(Debug, Clone)]
pub struct Document {
    pub address: Uri,
    pub path: PathBuf,
    pub version: i32,
    pub source: Arc<Source>,
}

impl Document {
    /// The file the address comes to now, or the one it came to last where the directory holding it is gone.
    fn settled(&self) -> PathBuf {
        path_of(&self.address)
            .filter(|path| path.parent().is_some_and(Path::is_dir))
            .unwrap_or_else(|| self.path.clone())
    }
}

/// Every document the editor holds, the one opened or edited last at the end.
///
/// **A document is its address, and its file is where that comes to.** The address is the one name the editor gives a document in every message about it, and what an address comes to moves with the disk under it: kept by its path, a document closed after a checkout took its directory away leaves its text standing for the file. So it is held by its address, and the address is followed through its links where a check of the document is asked for; one whose directory is gone keeps the file it came to last.
///
/// **Two addresses may be open on one file**, a link's and the file's own. A check reads one text a file, the one opened or edited last, which is where the editor is, and what it says goes to every address open on the file; a place is answered at each address from the text held there.
#[derive(Debug, Clone, Default)]
pub struct Documents(Vec<Document>);

impl Documents {
    /// Hold `text` at `address`, as the document opened last, and answer its path. `None` for an address that names no local file, which is not held.
    pub fn open(&mut self, address: Uri, version: i32, text: String) -> Option<PathBuf> {
        let path = path_of(&address)?;
        self.close(&address);
        self.0.push(Document {
            address,
            path: path.clone(),
            version,
            source: Source::inline(text),
        });

        Some(path)
    }

    /// Leave the document at `address` reading `text`, as the one edited last, and answer its path. `None` where nothing is open there.
    pub fn edit(&mut self, address: &Uri, version: i32, text: String) -> Option<PathBuf> {
        let document = self.close(address)?;
        let path = document.settled();
        self.0.push(Document {
            path: path.clone(),
            version,
            source: Source::inline(text),
            ..document
        });

        Some(path)
    }

    /// Let go of the document at `address`, and answer it. `None` where nothing is open there.
    pub fn close(&mut self, address: &Uri) -> Option<Document> {
        let held = self
            .0
            .iter()
            .position(|document| document.address == *address)?;

        Some(self.0.remove(held))
    }

    /// The document at `address`.
    pub fn at(&self, address: &Uri) -> Option<&Document> {
        self.0.iter().find(|document| document.address == *address)
    }

    /// The document a check reads the file at `path` from: of those open on it, the one opened or edited last.
    pub fn read_at(&self, path: &Path) -> Option<&Document> {
        self.0.iter().rev().find(|document| document.path == path)
    }

    /// The version of the document at `address` that a check read. `None` where nothing is open there, and where the file was read from a document at another address that holds another text.
    pub fn version(&self, address: &Uri) -> Option<i32> {
        let document = self.at(address)?;
        let read = self.read_at(&document.path)?;

        (read.source.text() == document.source.text()).then_some(document.version)
    }

    /// Every address open on the file at `path`.
    pub fn addresses(&self, path: &Path) -> Vec<Uri> {
        self.0
            .iter()
            .filter(|document| document.path == path)
            .map(|document| document.address.clone())
            .collect()
    }

    /// The file each document is of, each address followed anew, one open at two addresses named twice.
    pub fn settled(&mut self) -> Vec<PathBuf> {
        for document in &mut self.0 {
            document.path = document.settled();
        }

        self.0
            .iter()
            .map(|document| document.path.clone())
            .collect()
    }

    /// The text a check reads of each file open, in place of the disk's.
    pub fn texts(&self) -> BTreeMap<PathBuf, String> {
        let mut texts = BTreeMap::new();
        for document in &self.0 {
            // The later one stands, which is the one opened or edited last.
            texts.insert(document.path.clone(), document.source.text().to_string());
        }

        texts
    }
}
