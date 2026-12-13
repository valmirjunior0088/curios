//! What the editor is shown, and which subject's check said it.

use {
    crate::Asked,
    curios_package::Named,
    lsp_types::Diagnostic,
    std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
    },
};

/// What tells one subject of a session from another: what a report names it, and the manifest that declares it, two packages' libraries being free to share a name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SubjectName {
    named: Named,
    manifest: Option<PathBuf>,
}

impl SubjectName {
    /// The subject `asked` is about, a file selecting one alone.
    pub fn of(asked: &[Asked]) -> Option<Self> {
        let asked = asked.first()?;

        Some(Self {
            named: asked.named.clone()?,
            manifest: asked.manifest.clone(),
        })
    }

    /// `file` by itself, which is what a file no unit declares is asked about as.
    pub fn alone(file: &Path) -> Self {
        Self {
            named: Named::File(file.to_path_buf()),
            manifest: None,
        }
    }
}

/// What one check says of one file, beside the subject the file is of.
pub struct Spoken {
    pub of: SubjectName,
    pub diagnostics: Vec<Diagnostic>,
}

/// Whose a file the editor was sent a list for is, and whose check the list is of: one subject, but where a check stopped beneath its own, as a program's does at a library that does not check.
struct Said {
    of: SubjectName,
    by: SubjectName,
}

/// What the editor is shown of every file a check has spoken of.
///
/// **A subject answers for its own files, and another speaks of them only while it says nothing.** A check says of its subject's files all there is to say, so it replaces whatever was said of them; one that stopped beneath its subject has read less of the one it stopped at than that one's own check, a library's tests for one, and is not listened to where a document of that library is open. Kept by the document whose check said it instead, a list is replaced by a check that knows less, and stays where the document that said it is closed.
#[derive(Default)]
pub struct Shown {
    /// The subject the last check of each open document was of.
    open: BTreeMap<PathBuf, SubjectName>,
    said: BTreeMap<PathBuf, Said>,
}

impl Shown {
    /// Hold to the documents the editor has open, ahead of the checks asked of them: a subject none of them is of no longer answers for its files.
    pub fn hold(&mut self, documents: &BTreeMap<PathBuf, String>) {
        self.open.retain(|document, _| documents.contains_key(document));
    }

    /// What to send of a check of `by`, asked about `document`, that says `said` of each file it speaks of: a list for each file it is the one to speak of, and an empty one for each it no longer speaks of.
    pub fn check(
        &mut self,
        document: &Path,
        by: SubjectName,
        said: BTreeMap<PathBuf, Spoken>,
    ) -> Vec<(PathBuf, Vec<Diagnostic>)> {
        self.open.insert(document.to_path_buf(), by.clone());
        let mut sent = self.clear(|file, held| {
            (held.of == by || held.by == by) && !said.contains_key(file)
        });

        for (file, Spoken { of, diagnostics }) in said {
            if of != by && self.open.values().any(|open| *open == of) {
                continue;
            }
            let by = by.clone();
            self.said.insert(file.clone(), Said { of, by });
            sent.push((file, diagnostics));
        }

        sent
    }

    /// Every file whose list is of a subject no open document is of, each to be sent an empty one: asked once the open documents were checked again, so that a subject still open has spoken of it where it does.
    pub fn forget(&mut self) -> Vec<PathBuf> {
        let open = self.open.values().cloned().collect::<Vec<_>>();

        self.clear(|_, held| !open.contains(&held.by))
            .into_iter()
            .map(|(file, _)| file)
            .collect()
    }

    /// Drop each list `stale` answers for, and send an empty one in its place.
    fn clear(&mut self, stale: impl Fn(&Path, &Said) -> bool) -> Vec<(PathBuf, Vec<Diagnostic>)> {
        let mut cleared = Vec::new();
        self.said.retain(|file, held| {
            let stale = stale(file, held);
            if stale {
                cleared.push((file.clone(), Vec::new()));
            }

            !stale
        });

        cleared
    }
}
