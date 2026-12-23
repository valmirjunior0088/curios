//! What the editor is shown, and which subject's check said it.

use {
    crate::Asked,
    curios_package::Named,
    lsp_types::{Diagnostic, Uri},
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

/// What one check says of one file, beside the subject the file is of and the addresses it goes out at.
pub struct Spoken {
    pub of: SubjectName,
    pub at: Vec<Uri>,
    pub diagnostics: Vec<Diagnostic>,
}

/// Whose a file the editor was sent a list for is, and whose check the list is of: one subject, but where a check stopped beneath its own, as a program's does at a library that does not check. And the addresses it was sent to, which is where it is cleared, the file's having moved since where a document was opened on it or closed.
struct Said {
    of: SubjectName,
    by: SubjectName,
    at: Vec<Uri>,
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
        self.open
            .retain(|document, _| documents.contains_key(document));
    }

    /// What to send of a check of `by`, asked about `document`, that says `said` of each file it speaks of: a list for each file it is the one to speak of, and an empty one for each it no longer speaks of.
    pub fn check(
        &mut self,
        document: &Path,
        by: SubjectName,
        said: BTreeMap<PathBuf, Spoken>,
    ) -> Vec<(Uri, Vec<Diagnostic>)> {
        self.open.insert(document.to_path_buf(), by.clone());
        let mut sent =
            self.clear(|file, held| (held.of == by || held.by == by) && !said.contains_key(file));

        for (file, spoken) in said {
            let Spoken {
                of,
                at,
                diagnostics,
            } = spoken;
            if of != by && self.open.values().any(|open| *open == of) {
                continue;
            }
            let held = Said {
                of,
                by: by.clone(),
                at: at.clone(),
            };
            if let Some(before) = self.said.insert(file, held) {
                let left = before
                    .at
                    .into_iter()
                    .filter(|address| !self.stands_at(address));
                sent.extend(left.map(|address| (address, Vec::new())));
            }
            sent.extend(at.into_iter().map(|address| (address, diagnostics.clone())));
        }

        sent
    }

    /// What to send where the check of `document` stopped before it said anything: `stopped` at `at`, the document's addresses, said by the subject the document's last check was of, or by the document alone where none was. So all that subject said goes, since none of it answers for the text the check stopped on.
    pub fn stopped(
        &mut self,
        document: &Path,
        at: Vec<Uri>,
        stopped: Diagnostic,
    ) -> Vec<(Uri, Vec<Diagnostic>)> {
        let by = self
            .open
            .get(document)
            .cloned()
            .unwrap_or_else(|| SubjectName::alone(document));
        let said = BTreeMap::from([(
            document.to_path_buf(),
            Spoken {
                of: by.clone(),
                at,
                diagnostics: vec![stopped],
            },
        )]);

        self.check(document, by, said)
    }

    /// Where each list of a subject no open document is of was sent, each to be sent an empty one: asked once the open documents were checked again, so that a subject still open has spoken of it where it does.
    pub fn forget(&mut self) -> Vec<Uri> {
        let open = self.open.values().cloned().collect::<Vec<_>>();

        self.clear(|_, held| !open.contains(&held.by))
            .into_iter()
            .map(|(at, _)| at)
            .collect()
    }

    /// Whether a list stands at `address`, of whichever file: one address comes to another file where a link or a directory moved under it.
    fn stands_at(&self, address: &Uri) -> bool {
        self.said.values().any(|held| held.at.contains(address))
    }

    /// Drop each list `stale` answers for, and send an empty one in its place where none stands at its address by another.
    fn clear(&mut self, stale: impl Fn(&Path, &Said) -> bool) -> Vec<(Uri, Vec<Diagnostic>)> {
        let mut cleared = Vec::new();
        self.said.retain(|file, held| {
            let stale = stale(file, held);
            if stale {
                cleared.append(&mut held.at);
            }

            !stale
        });
        cleared.retain(|address| !self.stands_at(address));

        cleared
            .into_iter()
            .map(|address| (address, Vec::new()))
            .collect()
    }
}
