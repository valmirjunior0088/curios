//! Writing one row into a manifest: what `curios pin` computes, and the only place a `curios.toml` is written back.
//!
//! **Pinning is the act, and adding is what it does the first time — which is why there is no `add` verb.** A row that names where its subject comes from and does not say what it must hash to is a row nothing can refuse a substitution against, so the hash is computed from the delivery at the moment the row is written; a row that did not exist is simply one with nothing to keep. Nothing here accepts bytes against a pin, it *derives* one — the single operation in this toolchain that trusts what arrived, which is the whole reason `--refresh` is spelled separately and reports before it overwrites.
//!
//! **The document is edited, never regenerated.** `toml_edit` writes back every byte it was not asked to change, so a manifest keeps its comments, its ordering and its formatting; and before anything is written the edited document is compared key by key against the one that was read, so a row written here cannot have disturbed a row it was not asked about. A regenerating writer would have to be trusted not to; this is checked.

#[cfg(test)]
mod tests;

use {
    crate::{
        Cabinet, FileHash, MANIFEST, Manifest, Refused, Row, Step, Target, TreeHash, deliver,
        deliver_module, misshapen, nearest_manifest, plain, umbrella_over, unwritable,
    },
    curios_common::{Code, OsError, Report, Source, identity, rewrite_whole},
    std::{
        fs,
        path::{Path, PathBuf},
    },
    toml_edit::{DocumentMut, InlineTable, Item, Table, TableLike, Value},
};

/// Where `curios pin` writes: the manifest it was named or stands nearest, the directory a carried path is read from, and the cabinet a delivery is filed in.
///
/// **Located without reading the manifest's rows**, since the row a pin is asked to repair — one missing its `hash`, or its table — is one the manifest cannot be read with yet: a governing package is a manifest read whole, which would refuse the very row the pin writes. What is held to the manifest's rules is what [`pin`] would write.
pub struct Pinning {
    /// The manifest written.
    manifest: PathBuf,
    /// Where the manifest sits, which a carried path is relative to.
    directory: PathBuf,
    /// The cabinet a fetched delivery is filed in: the one whoever ran the pin named, or the governing root's own — the umbrella's directory when one enumerates the package, and the package's otherwise.
    cabinet: Cabinet,
}

impl Pinning {
    /// What a pin writes: the manifest `manifest` names where it names one, and the one nearest `directory` otherwise, as a command governed by it would find it, filing into the cabinet `cabinet` names or the governing root's own.
    pub fn found(
        manifest: Option<&Path>,
        directory: &Path,
        cabinet: Option<&Path>,
    ) -> Result<Self, Box<Report>> {
        let manifest = match manifest {
            Some(manifest) => identity(manifest),
            None => {
                let directory = directory.canonicalize().map_err(|error| {
                    Refused::of("unreadable directory")
                        .stating(OsError(&error))
                        .about_path(directory)
                })?;

                nearest_manifest(&directory)
                    .ok_or_else(|| {
                        Refused::of("no manifest")
                            .stating(format_args!(
                                "no `{MANIFEST}` in this directory or any directory above it"
                            ))
                            .stating("`curios pin` writes a row into a package's manifest")
                            .about_path(&directory)
                    })?
                    .join(MANIFEST)
            }
        };
        let directory = manifest
            .parent()
            .expect("a manifest's path names the directory it sits in")
            .to_path_buf();
        let root = umbrella_over(&directory)?.map_or_else(|| directory.clone(), |(_, root)| root);

        Ok(Self {
            manifest,
            directory,
            cabinet: Cabinet::of(&root, cabinet),
        })
    }
}

/// Where a delivery lands before the digest that will name it is known, removed however this ends.
///
/// The removal is what a failed or interrupted delivery needs: the path is not a digest, so nothing would ever read it, but leaving a half-fetched tree in the cabinet is untidy at best. A delivery that succeeds is *renamed away* from here, so the drop finds nothing.
struct Staged(PathBuf);

impl Staged {
    /// Stage a path in `cabinet`, with nothing at it.
    fn new(cabinet: &Cabinet) -> Result<Self, Box<Report>> {
        let path = cabinet.staging(&std::process::id().to_string());

        let _ = fs::remove_dir_all(&path);
        let _ = fs::remove_file(&path);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).map_err(|error| unwritable(parent, &error))?;
        }

        Ok(Self(path))
    }

    fn path(&self) -> &Path {
        &self.0
    }
}

/// File what was staged at `staged` at `placed`, which is the digest it was just found to have: the staging itself for a module, and the tree a delivery wrote inside it for a package.
///
/// Another process may have placed the identical bytes meanwhile. Content-addressed means they are the same bytes, so losing the race costs nothing but the work — the same reading `curate` makes of the same situation.
fn file(staged: &Path, placed: &Path) -> Result<(), Box<Report>> {
    if let Some(parent) = placed.parent() {
        fs::create_dir_all(parent).map_err(|error| unwritable(parent, &error))?;
    }

    match fs::rename(staged, placed) {
        Ok(()) => Ok(()),
        Err(_) if placed.exists() => Ok(()),
        Err(error) => Err(unwritable(placed, &error)),
    }
}

impl Drop for Staged {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
        let _ = fs::remove_file(&self.0);
    }
}

/// Which of a manifest's two pinned tables a row belongs to.
///
/// The two differ in what their name *is*, which is why they are one command's two subjects rather than one operation over a table name. A foreign provider's key is a local handle nothing in Curios source refers to, so it is the user's to choose; a `[dependencies]` key is the package's mount prefix and the only way anything refers to it, so it is the dependency's to declare and the user's only to state. [`Subject::Dependency`] therefore checks the name it was given against the delivery, where [`Subject::Foreign`] has nothing to check it against.
///
/// A foreign provider is pinned for one target at a time: what it says lands in that target's table, `[foreign.<handle>.native]` or `[foreign.<handle>.browser]`, and the other's is left as it was.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Subject {
    Foreign(Target),
    Dependency,
}

impl Subject {
    /// The subject as a refusal and a report name it.
    fn noun(self) -> &'static str {
        match self {
            Self::Foreign(_) => "foreign module",
            Self::Dependency => "dependency",
        }
    }

    /// The table a row of this subject is written in.
    fn table(self) -> &'static str {
        match self {
            Self::Foreign(_) => "foreign",
            Self::Dependency => "dependencies",
        }
    }

    /// The keys that lead to its row `name` in a manifest: a dependency's in `[dependencies]`, and a foreign provider's table of its target.
    fn path(self, name: &str) -> Vec<&str> {
        match self {
            Self::Foreign(target) => vec![self.table(), name, target.spelled()],
            Self::Dependency => vec![self.table(), name],
        }
    }

    /// Where its row `name` is written in `manifest`. A refusal of a pin stands there, and at the manifest where the row is not written yet.
    fn written(self, manifest: &Path, name: &str) -> Row {
        Row::of(manifest.to_path_buf(), self.path(name))
    }

    /// The `curios pin` invocation that reaches its row `name`, for a refusal to spell the command that would work: the subcommand and the row, and for a foreign row the target whose table it is.
    pub(crate) fn invocation(self, name: &str) -> String {
        match self {
            Self::Foreign(target) => {
                format!("curios pin foreign {name} --target {}", target.spelled())
            }
            Self::Dependency => format!("curios pin dependency {name}"),
        }
    }

    /// The flag that points its row at a fetched delivery, named for the key it writes: a module's `--url`, a repository's `--git`.
    fn fetched_by(self) -> &'static str {
        match self {
            Self::Foreign(_) => "--url",
            Self::Dependency => "--git",
        }
    }
}

/// Where a row is to point after this.
///
/// [`Repoint::Refresh`] and [`Repoint::Revised`] both keep part of what the row already says, which is what makes them edits of an existing row rather than ways of writing one — a row that does not exist yet is refused under either, naming the form that would create it.
#[derive(Debug, Clone)]
pub enum Repoint {
    /// A file the package carries, or for a dependency the live sibling it reaches, at a path relative to the manifest.
    Carried(PathBuf),
    /// One fetched from a URL. A dependency states the revision too; a foreign module has none to state.
    Fetched { url: String, rev: Option<String> },
    /// A dependency's existing URL at a new revision.
    Revised(String),
    /// Whatever the row already names, delivered again and re-pinned to what arrives.
    Refresh,
}

impl Repoint {
    /// Whether this form edits a row that must already exist, rather than writing one that need not.
    fn edits_existing(&self) -> bool {
        matches!(self, Self::Revised(_) | Self::Refresh)
    }
}

/// What a module's delivery turned out to be, for whoever pins it to read before believing the pin derived from it.
///
/// **A report rather than a check, and it says so.** Nothing verified these bytes — deriving a pin is exactly the step where there is no pin to verify against — so what this offers is a description of what arrived and, for a fetch, the reminder that a description is all it is.
///
/// This crate can read the leading magic and nothing further: naming what a module exports needs a WebAssembly implementation, which lives above here. [`Probe::at`] is how that reader is let in — the delivery is already on disk under its digest, so a caller that *has* such an implementation opens it and says more, and one that does not still has everything below.
#[derive(Debug, Clone)]
pub struct Probe {
    /// What arrived, in bytes.
    pub bytes: u64,
    /// What the bytes look like: a WebAssembly module by its magic, or what could be said instead.
    pub kind: String,
    /// Whether a caller that can read a WebAssembly module's exports should: a native delivery that opens with the magic. Bytes that are not a module at all have already been answered by [`Probe::kind`], and asking a WebAssembly implementation to confirm it earns a byte-by-byte report of the mismatch and no new fact; a browser delivery is a JavaScript gateway, whose exports are held to its rows where the page loads it.
    pub magic: bool,
    /// Whether these bytes came over the network, which is what nothing vouched for. A module the package carries is a file already in the project.
    pub fetched: bool,
    /// Where the delivery now sits — filed under its digest when fetched, and where the row names it when carried.
    pub at: PathBuf,
}

impl Probe {
    /// Describe `bytes`, delivered for `target`, by their leading magic, which is as far as this crate can read them.
    fn of(bytes: &[u8], fetched: bool, at: PathBuf, target: Target) -> Self {
        // The four bytes every WebAssembly module opens with. Enough to tell a module from an HTML error page a fetcher saved without being asked, which is the mistake worth catching even where nothing can read further.
        let wasm = bytes.starts_with(b"\0asm");
        let (kind, magic) = match (target, wasm) {
            (Target::Native, true) => ("a WebAssembly module".to_string(), true),
            (Target::Native, false) => (
                "not a WebAssembly module — its first bytes are not the `\\0asm` magic".to_string(),
                false,
            ),
            (Target::Browser, true) => (
                "a WebAssembly module, which a browser does not link: a provider's `browser` table names a JavaScript gateway".to_string(),
                false,
            ),
            (Target::Browser, false) => (
                "a JavaScript gateway, whose exports are held to the row where the page loads it".to_string(),
                false,
            ),
        };

        Self {
            bytes: bytes.len() as u64,
            kind,
            magic,
            fetched,
            at,
        }
    }
}

/// The one part of a pin that waits on something else, the transport a delivery is fetched through, as whoever narrates the pin is told of it. A pin of what the package carries, or of a sibling on disk, fetches nothing and tells nothing.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Transport {
    /// The transport is about to be asked.
    Asked,
    /// It delivered, and nothing has judged what it brought yet.
    Answered,
}

/// What one `curios pin` settled.
#[derive(Debug)]
pub struct Pinned {
    /// The row's name, as it is keyed in the manifest.
    pub name: String,
    /// Whether the row was there before this.
    pub existed: bool,
    /// Each key this set, with what it said before when it said anything. Empty when the row already said all of it, which is what makes a second identical `pin` write nothing.
    pub fields: Vec<(String, Option<String>, String)>,
    /// Whether the manifest was written. False under `--check`, and false when nothing differed.
    pub wrote: bool,
    /// What a module's delivery turned out to be, fetched or carried, for a report to print above what was recorded. `None` for a dependency.
    pub probe: Option<Probe>,
}

impl Pinned {
    /// Whether this would have written, which is what `--check` turns its exit code on.
    pub fn would_write(&self) -> bool {
        !self.fields.is_empty()
    }
}

/// Write what `repoint` says the row `name` should state, answering what changed, `told` of the delivery it fetches where it fetches one.
///
/// **Nothing is written when nothing differs**, so pinning a row to what it already says is a no-op that reports one, and `check` turns the whole thing into a question — the delivery still happens, because what a row *should* say cannot be known without it, and only the write is withheld.
///
/// **What is held to the manifest's rules is the manifest as the pin leaves it**, read before it is written: a pin repairs a row the manifest could not be read with — a `hash` it lacks, a table it names no file in — and never writes one that no command could read.
pub fn pin(
    pinning: &Pinning,
    subject: Subject,
    name: &str,
    repoint: &Repoint,
    check: bool,
    mut told: impl FnMut(Transport),
) -> Result<Pinned, Box<Report>> {
    let written = subject.written(&pinning.manifest, name);
    let text = fs::read_to_string(&pinning.manifest).map_err(|error| {
        Refused::of("unreadable file")
            .stating(OsError(&error))
            .about_path(&pinning.manifest)
    })?;
    let before = text.parse::<DocumentMut>().map_err(|error| {
        let refused = Refused::of("syntax error").stating(error.message());

        match error.span() {
            Some(range) => refused.range(range),
            None => refused,
        }
        .located_at(&pinning.manifest)
    })?;

    let existed = present(&before, subject, name);
    if repoint.edits_existing() && !existed {
        return Err(Refused::of("unknown row")
            .stating(format_args!(
                "there is no {} `{name}` in this manifest to re-pin",
                subject.noun()
            ))
            .trying(format!(
                "{} {} <URL>",
                subject.invocation(name),
                subject.fetched_by()
            ))
            .about_path(&pinning.manifest));
    }

    // Where the row is written, found before anything is delivered: a table on its way that is another kind of value is refused where it stands, as the manifest's reader refuses it, and before a fetch rather than after one.
    let mut after = before.clone();
    let mut row = row_mut(&mut after, subject, name)
        .map_err(|refused| refused.located_at(&pinning.manifest))?;

    let settled = match subject {
        Subject::Foreign(target) => {
            settled_foreign(pinning, target, name, repoint, &before, &written, &mut told)?
        }
        Subject::Dependency => {
            settled_dependency(pinning, name, repoint, &before, &written, &mut told)?
        }
    };

    // What the row says now, against what it would say — so a second identical pin has nothing to write and says so.
    let fields = settled
        .fields
        .iter()
        .filter_map(|(key, value)| {
            let said = stated(&before, subject, name, key);

            (said.as_deref() != Some(value.as_str())).then(|| (key.clone(), said, value.clone()))
        })
        .collect::<Vec<_>>();

    let cleared = settled
        .cleared
        .iter()
        .any(|key| stated(&before, subject, name, key).is_some());

    let pinned = Pinned {
        name: name.to_string(),
        existed,
        fields,
        wrote: false,
        probe: settled.probe,
    };

    for (key, value) in &settled.fields {
        row.set(key, value);
    }
    for key in &settled.cleared {
        row.clear(key);
    }

    undisturbed(&before, &after, subject, name).map_err(|refused| written.refuse(refused))?;

    // What is written is what every later command reads, so it is read here first: a manifest a pin leaves is one each of them can read, whatever the one it found could not.
    let left = after.to_string();
    left.parse::<Manifest>().map_err(|refused: Refused| {
        // Placed in the text the pin would leave, which is the text the refusal is of: the lines it shows are no file's yet.
        Box::new(
            refused
                .stating("this is the manifest as the pin would leave it")
                .stating("nothing was written")
                .located(&Source::held(&pinning.manifest, left.clone())),
        )
    })?;

    if check || (!pinned.would_write() && !cleared && existed) {
        return Ok(pinned);
    }

    rewrite_whole(&pinning.manifest, left.as_bytes()).map_err(|error| {
        Refused::of("unwritable file")
            .stating(OsError(&error))
            .about_path(&pinning.manifest)
    })?;

    Ok(Pinned {
        wrote: true,
        ..pinned
    })
}

/// Refuse a write that changed anything but the row it was asked about.
///
/// **The write is checked rather than trusted.** `toml_edit` reproduces every byte it was not asked to change, which is why it is the writer here — but "is supposed to" is not evidence, and a manifest is the file a project cannot afford to have quietly rearranged. Comparing the two documents key by key is cheap and makes the guarantee this crate's rather than the library's.
fn undisturbed(
    before: &DocumentMut,
    after: &DocumentMut,
    subject: Subject,
    name: &str,
) -> Result<(), Refused> {
    let touched = subject.table();

    let rendered = |document: &DocumentMut, key: &str| document.get(key).map(ToString::to_string);

    for key in before.iter().map(|(key, _)| key.to_string()).chain(
        after
            .iter()
            .map(|(key, _)| key.to_string())
            .filter(|key| before.get(key).is_none()),
    ) {
        if key != touched && rendered(before, &key) != rendered(after, &key) {
            return Err(Refused::of("compiler fault")
                .stating(format_args!(
                    "writing the {} `{name}` would have changed `{key}`",
                    subject.noun()
                ))
                .stating("the pin was not asked about it")
                .stating("nothing was written"));
        }
    }

    // Inside the touched table, every row but this one is the same text it was.
    let others = |document: &DocumentMut| -> Vec<(String, String)> {
        document
            .get(touched)
            .and_then(Item::as_table_like)
            .map(|table| {
                table
                    .iter()
                    .filter(|(keyed, _)| *keyed != name)
                    .map(|(keyed, item)| (keyed.to_string(), item.to_string()))
                    .collect()
            })
            .unwrap_or_default()
    };

    match others(before) == others(after) {
        true => Ok(()),
        false => Err(Refused::of("compiler fault")
            .stating(format_args!(
                "writing the {} `{name}` would have changed another row in `{touched}`",
                subject.noun()
            ))
            .stating("nothing was written")),
    }
}

/// One table — a row, or a table on the way to one — in whichever of TOML's two spellings it was written.
///
/// Both, because a manifest is somebody's file: `json = { git = "…", … }` is what the reference shows and what this writes, and `[dependencies.json]` is the same row written the other way. A writer that understood only its own spelling would silently add a second row beside the one already there.
enum RowMut<'a> {
    Table(&'a mut Table),
    Inline(&'a mut InlineTable),
}

impl RowMut<'_> {
    /// Say `value` for `key`.
    fn set(&mut self, key: &str, value: &str) {
        match self {
            Self::Table(table) => {
                table.insert(key, toml_edit::value(value));
            }
            Self::Inline(inline) => {
                inline.insert(key, value.into());
            }
        }
    }

    /// Say nothing for `key`, which is what repointing a row from one delivery to the other has to do with the key it is leaving behind.
    fn clear(&mut self, key: &str) {
        match self {
            Self::Table(table) => {
                table.remove(key);
            }
            Self::Inline(inline) => {
                inline.remove(key);
            }
        }
    }
}

/// A module's path as a row may state it: plain and relative, as an executable's `path` is, and spelled as it was given, since a manifest is text and the path is the file's own name.
///
/// A module the package *carries* is inside it, so the spelling is checked here rather than by the reader that would refuse it later. A dependency's `path` is held to nothing of the sort — it names a live sibling, and `../shape` is what that looks like.
fn carried_path(path: &Path, name: &str) -> Result<String, Refused> {
    let pinned_at = || {
        Refused::of("invalid path").stating(format_args!(
            "the foreign module `{name}` would be pinned at `{}`",
            path.display()
        ))
    };
    let spelled = path
        .to_str()
        .ok_or_else(|| pinned_at().stating("it spells no UTF-8, and a manifest is UTF-8 text"))?;

    match plain(spelled) {
        Ok(_) => Ok(spelled.to_string()),
        Err(unplain) => Err(pinned_at()
            .stating(unplain)
            .stating("a row names a file inside the package by its path from the manifest, with no `.`, `..`, empty segment or leading `/`")),
    }
}

/// Fetch `url` and file it under the digest it turns out to have, answering that digest and what arrived, described for `target`.
fn fetched_module(
    cabinet: &Cabinet,
    url: &str,
    subject: &str,
    target: Target,
    written: &Row,
    told: &mut dyn FnMut(Transport),
) -> Result<(FileHash, Probe), Box<Report>> {
    let staged = Staged::new(cabinet)?;

    told(Transport::Asked);
    deliver_module(staged.path(), url, subject).map_err(|refused| written.refuse(refused))?;
    told(Transport::Answered);

    let bytes = fs::read(staged.path()).map_err(|error| {
        written.refuse(
            Refused::of("unreadable file")
                .stating(format_args!(
                    "what was fetched from `{url}` could not be read"
                ))
                .stating(OsError(&error)),
        )
    })?;
    let hash = FileHash::of_bytes(&bytes);

    let placed = cabinet.foreign(&hash);
    file(staged.path(), &placed)?;

    Ok((hash, Probe::of(&bytes, true, placed, target)))
}

/// Fetch `rev` of `url` and file the tree under the digest it turns out to have, answering that digest and the package it declares itself to be.
fn fetched_tree(
    cabinet: &Cabinet,
    url: &str,
    rev: &str,
    written: &Row,
    told: &mut dyn FnMut(Transport),
) -> Result<(TreeHash, String), Box<Report>> {
    let staged = Staged::new(cabinet)?;

    fs::create_dir_all(staged.path()).map_err(|error| unwritable(staged.path(), &error))?;
    told(Transport::Asked);
    let tree = deliver(staged.path(), url, rev, || told(Transport::Answered))
        .map_err(|refused| written.refuse(refused))?;

    let hash = TreeHash::of(&tree)?;
    let declared = declares(&tree, written)?;

    file(&tree, &cabinet.source(&hash))?;

    Ok((hash, declared))
}

/// The name the package at `directory` declares for itself.
///
/// What makes a dependency's positional name checkable at all: a `[dependencies]` key is the package's mount prefix and the only way anything refers to it, so it is the dependency's to declare and the user's only to state. Reading it here means a disagreement is refused before a row is written, rather than by the resolver once one has been.
fn declares(directory: &Path, written: &Row) -> Result<String, Box<Report>> {
    match Manifest::from_path(&directory.join(MANIFEST))? {
        Manifest::Package(package) => Ok(package.name),
        Manifest::Umbrella(_) => Err(written.refuse(
            Refused::of("not a package")
                .stating(format_args!("{} declares an umbrella", directory.display()))
                .stating("a dependency is a package"),
        )),
    }
}

/// Read one field of the row `name` keys — of a foreign provider, a field of its target's table — without borrowing it mutably.
fn stated(document: &DocumentMut, subject: Subject, name: &str, key: &str) -> Option<String> {
    let mut table: &dyn TableLike = document.as_table();
    for step in subject.path(name) {
        table = table.get(step)?.as_table_like()?;
    }

    Some(table.get(key)?.as_str()?.to_string())
}

/// Whether the row `name` keys is in `document` at all: a dependency's row, or a foreign provider whichever of its targets' tables it states.
fn present(document: &DocumentMut, subject: Subject, name: &str) -> bool {
    document
        .get(subject.table())
        .and_then(Item::as_table_like)
        .is_some_and(|table| table.contains_key(name))
}

/// What a row is to say after this, and what the delivery was.
///
/// The keys a form does not set are the keys it *clears*: repointing a row from a carried module to a fetched one has to remove the `path` it is leaving behind, or the manifest states two deliveries and is refused for it.
struct Settled {
    fields: Vec<(String, String)>,
    cleared: Vec<&'static str>,
    probe: Option<Probe>,
}

/// What a foreign provider's table of its target is to say.
fn settled_foreign(
    pinning: &Pinning,
    target: Target,
    name: &str,
    repoint: &Repoint,
    document: &DocumentMut,
    written: &Row,
    told: &mut dyn FnMut(Transport),
) -> Result<Settled, Box<Report>> {
    let cabinet = &pinning.cabinet;
    let carried = |path: &Path| -> Result<Settled, Box<Report>> {
        let spelled = carried_path(path, name).map_err(|refused| written.refuse(refused))?;
        let at = pinning.directory.join(path);
        let bytes = fs::read(&at).map_err(|error| {
            written.refuse(
                Refused::of("unreadable file")
                    .stating(format_args!(
                        "the foreign module `{name}` is read from {}",
                        at.display()
                    ))
                    .stating(OsError(&error)),
            )
        })?;

        Ok(Settled {
            fields: vec![
                ("path".to_string(), spelled),
                ("hash".to_string(), FileHash::of_bytes(&bytes).to_string()),
            ],
            cleared: vec!["url"],
            // Described like any other delivery — what it exports is worth seeing whichever way it arrived — but not flagged as fetched: a carried module is a file already in the project.
            probe: Some(Probe::of(&bytes, false, at, target)),
        })
    };

    let mut fetched = |url: &str| -> Result<Settled, Box<Report>> {
        let (hash, probe) = fetched_module(
            cabinet,
            url,
            &format!("the foreign module `{name}`"),
            target,
            written,
            told,
        )?;

        Ok(Settled {
            fields: vec![
                ("url".to_string(), url.to_string()),
                ("hash".to_string(), hash.to_string()),
            ],
            cleared: vec!["path"],
            probe: Some(probe),
        })
    };

    match repoint {
        Repoint::Carried(path) => carried(path),
        Repoint::Fetched { url, .. } => fetched(url),
        Repoint::Revised(_) => Err(written.refuse(
            Refused::of("no revision")
                .stating(format_args!(
                    "the foreign module `{name}` has no revision to set"
                ))
                .stating("a module is one file, pinned by the hash of its bytes")
                .trying(format!(
                    "{} --url <URL>",
                    Subject::Foreign(target).invocation(name)
                ))
                .trying(format!(
                    "{} --refresh",
                    Subject::Foreign(target).invocation(name)
                )),
        )),
        // Whichever delivery the row already states, performed again. A row stating both keeps its `path`, and its `url` is cleared: a pin reads the row before the manifest's rules are asked of it.
        Repoint::Refresh => {
            match (
                stated(document, Subject::Foreign(target), name, "path"),
                stated(document, Subject::Foreign(target), name, "url"),
            ) {
                (Some(path), _) => carried(Path::new(&path)),
                (None, Some(url)) => fetched(&url),
                (None, None) => Err(written.refuse(
                    Refused::of("missing field")
                        .stating(format_args!(
                            "the foreign module `{name}` states neither `path` nor `url`"
                        ))
                        .stating("there is nothing to deliver again"),
                )),
            }
        }
    }
}

/// What a `[dependencies]` row is to say.
///
/// Every form checks the name it was given against the name the delivery declares, which is the check [`Subject`] exists to make.
fn settled_dependency(
    pinning: &Pinning,
    name: &str,
    repoint: &Repoint,
    document: &DocumentMut,
    written: &Row,
    told: &mut dyn FnMut(Transport),
) -> Result<Settled, Box<Report>> {
    let cabinet = &pinning.cabinet;
    let agreed = |declared: &str, at: &str| -> Result<(), Box<Report>> {
        match declared == name {
            true => Ok(()),
            // The resolver's own sentence, made at the moment a row would be written rather than the moment one is read.
            false => Err(written.refuse(
                Refused::of("name mismatch")
                    .stating(format_args!("`{name}` resolves to {at}"))
                    .stating(format_args!("that package declares itself `{declared}`"))
                    .stating("a package is referred to by the name it declares"),
            )),
        }
    };

    let mut fetched = |url: &str, rev: &str| -> Result<Settled, Box<Report>> {
        let (hash, declared) = fetched_tree(cabinet, url, rev, written, told)?;
        agreed(&declared, &format!("{url} at {rev}"))?;

        Ok(Settled {
            fields: vec![
                ("git".to_string(), url.to_string()),
                ("rev".to_string(), rev.to_string()),
                ("hash".to_string(), hash.to_string()),
            ],
            cleared: vec!["path", "member", "catalog"],
            probe: None,
        })
    };

    // The existing row's own URL, for the two forms that keep it.
    let url_of = |key: &str| {
        stated(document, Subject::Dependency, name, "git").ok_or_else(|| {
            written.refuse(
                Refused::of("no repository")
                    .stating(format_args!("`{name}` states no `git`"))
                    .stating(format_args!(
                        "there is no repository for `--{key}` to deliver from"
                    ))
                    .stating("only a `git` row is pinned to a revision"),
            )
        })
    };

    match repoint {
        // Not held to a plain relative path, unlike a module: a module is inside this package, while a `path` dependency reaches a separate project on disk — so `../shape` is exactly what it is for. A package of this project's own is a `member` of its umbrella, which is a marker row and nothing this writes.
        Repoint::Carried(path) => {
            // Spelled as it was given, since the path is the directory's own name: a `\\` is a character of it, and a name that spells no UTF-8 is none a manifest can state.
            let spelled = path.to_str().map(str::to_string).ok_or_else(|| {
                written.refuse(
                    Refused::of("invalid path")
                        .stating(format_args!(
                            "the dependency `{name}` would be pinned at `{}`",
                            path.display()
                        ))
                        .stating("it spells no UTF-8, and a manifest is UTF-8 text"),
                )
            })?;
            let at = pinning.directory.join(path);
            agreed(&declares(&at, written)?, &at.display().to_string())?;

            Ok(Settled {
                // A live sibling on disk has no pin, deliberately: live code has nothing to be pinned to.
                fields: vec![("path".to_string(), spelled)],
                cleared: vec!["git", "rev", "hash", "member", "catalog"],
                probe: None,
            })
        }
        Repoint::Fetched { url, rev } => {
            let rev = rev.as_deref().ok_or_else(|| {
                written.refuse(
                    Refused::of("missing revision")
                        .stating(format_args!(
                            "`{name}` is fetched from a repository, which is pinned to a revision"
                        ))
                        .trying(format!(
                            "curios pin dependency {name} --git {url} --rev <REV>"
                        )),
                )
            })?;

            fetched(url, rev)
        }
        Repoint::Revised(rev) => fetched(&url_of("rev")?, rev),
        Repoint::Refresh => {
            let rev = stated(document, Subject::Dependency, name, "rev").ok_or_else(|| {
                written.refuse(
                    Refused::of("no revision")
                        .stating(format_args!("`{name}` states no `rev`"))
                        .stating("only a row pinned to a revision has a delivery to perform again"),
                )
            })?;

            fetched(&url_of("refresh")?, &rev)
        }
    }
}

/// The row `name` keys — of a foreign provider, its target's table — created empty with every table on the way to it where it is not there yet, or the refusal of a value on the way that is not the table a manifest states there.
///
/// A table missing under one written inline is created inline. Under one written with a header, a dependency row is created inline, which is how the reference spells one and so how one written here reads beside one written by hand, and every other table implicit, so only a table holding keys is written with a header: a new provider reads `[foreign.sha2.native]`, and `[dependencies]` gains its header with its first row.
///
/// **A value of another kind is refused, never overwritten.** A pin reads only its row, so nothing has held the manifest's shape before this, and overwriting `dependencies = 3` or `json = "1.0"` would discard whatever somebody meant by it: it is refused at the value, in the words the manifest's reader refuses it with.
fn row_mut<'a>(
    document: &'a mut DocumentMut,
    subject: Subject,
    name: &str,
) -> Result<RowMut<'a>, Refused> {
    let path = subject.path(name);
    let steps = |depth: usize| path[..=depth].iter().copied().map(Step::key).collect();

    let mut table = RowMut::Table(document.as_table_mut());
    for (depth, key) in path.iter().enumerate() {
        let inline = subject == Subject::Dependency && depth + 1 == path.len();
        table = table.child(key, steps(depth), inline)?;
    }

    Ok(table)
}

impl<'a> RowMut<'a> {
    /// The table `key` holds in this one, which `at` leads to, created empty where it is missing — inline where `inline` asks for it or this table is inline itself, and an implicit table otherwise — or refused as a value of another kind.
    fn child(self, key: &str, at: Vec<Step>, inline: bool) -> Result<RowMut<'a>, Refused> {
        let item = match self {
            Self::Table(table) => table.entry(key).or_insert_with(|| match inline {
                true => Item::Value(Value::InlineTable(InlineTable::new())),
                false => {
                    let mut fresh = Table::new();
                    fresh.set_implicit(true);
                    Item::Table(fresh)
                }
            }),
            Self::Inline(table) => TableLike::entry(table, key)
                .or_insert(Item::Value(Value::InlineTable(InlineTable::new()))),
        };

        match item {
            Item::Table(table) => Ok(RowMut::Table(table)),
            Item::Value(Value::InlineTable(inline)) => Ok(RowMut::Inline(inline)),
            other => Err(misshapen(&described(other), "a table", at)),
        }
    }
}

/// What `item` is, as a refusal of a value of another kind says what was written, in the words the manifest's reader uses of one: a table or an array by its kind, a scalar as it reads.
fn described(item: &Item) -> String {
    match item {
        Item::Table(_) | Item::Value(Value::InlineTable(_)) => "a table".to_string(),
        Item::ArrayOfTables(_) | Item::Value(Value::Array(_)) => "an array".to_string(),
        Item::Value(Value::String(string)) => Code(format!("{:?}", string.value())).to_string(),
        Item::Value(Value::Integer(integer)) => Code(integer.value()).to_string(),
        Item::Value(Value::Float(float)) => Code(float.value()).to_string(),
        Item::Value(Value::Boolean(boolean)) => Code(boolean.value()).to_string(),
        Item::Value(Value::Datetime(datetime)) => Code(datetime.value()).to_string(),
        Item::None => "nothing".to_string(),
    }
}
