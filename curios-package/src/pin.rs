//! Writing one row into a manifest: what `curios pin` computes, and the only place a `curios.toml` is written back.
//!
//! **Pinning is the act, and adding is what it does the first time — which is why there is no `add` verb.** A row that names where its subject comes from and does not say what it must hash to is a row nothing can refuse a substitution against, so the hash is computed from the delivery at the moment the row is written; a row that did not exist is simply one with nothing to keep. Nothing here accepts bytes against a pin, it *derives* one — the single operation in this toolchain that trusts what arrived, which is the whole reason `--refresh` is spelled separately and reports before it overwrites.
//!
//! **The document is edited, never regenerated.** `toml_edit` writes back every byte it was not asked to change, so a manifest keeps its comments, its ordering and its formatting; and before anything is written the edited document is compared key by key against the one that was read, so a row written here cannot have disturbed a row it was not asked about. A regenerating writer would have to be trusted not to; this is checked.

#[cfg(test)]
mod tests;

use {
    crate::{
        A_PLAIN_PATH_HAS_NONE, A_ROW_NAMES_A_FILE, Address, Cabinet, Delivered, Delivering,
        FileHash, MANIFEST, Manifest, Package, Probe, Refused, Row, Step, Target, TreePin,
        deliver_module, deliver_tree, misshapen, nearest_manifest, plain, published,
        refuse_led_out, signless, umbrella_over,
    },
    curios_common::{
        Code, DEFECT_LINE, Flush, OsError, Report, Source, grown, identity, read_file, read_text,
        rewrite_whole,
    },
    std::{
        fs, io,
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
    /// How the disk is asked for the manifest once it is written.
    flush: Flush,
}

impl Pinning {
    /// What a pin writes: the manifest `manifest` names where it names one, and the one nearest `directory` otherwise, as a command governed by it would find it, filing into the cabinet `cabinet` names or the governing root's own.
    pub fn found(
        manifest: Option<&Path>,
        directory: &Path,
        cabinet: Option<&Path>,
        flush: Flush,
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
        // Read before the directory over it is taken, as `Governing::at` reads the manifest it is handed, and for its text alone: one that cannot be read is refused in the system's words, a path with nothing over it among them, since no such path is a file.
        read(&manifest)?;
        let directory = manifest
            .parent()
            .expect("a manifest that was read sits in a directory")
            .to_path_buf();
        let root = umbrella_over(&directory)?.map_or_else(|| directory.clone(), |(_, root)| root);

        Ok(Self {
            manifest,
            directory,
            cabinet: Cabinet::opened(&root, cabinet)?,
            flush,
        })
    }
}

/// The text of the manifest at `manifest`, or the refusal of one that cannot be read, in the system's words.
fn read(manifest: &Path) -> Result<String, Box<Report>> {
    read_text(manifest).map_err(|error| {
        Refused::of("unreadable file")
            .stating(OsError(&error))
            .about_path(manifest)
    })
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

    /// The flags that point its row at a fetched delivery, each named for the key it writes, with a placeholder for its value: a module's `--url`, and a repository's `--git` beside the `--rev` it requires.
    fn fetched_by(self) -> &'static str {
        match self {
            Self::Foreign(_) => "--url <URL>",
            Self::Dependency => "--git <URL> --rev <REV>",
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

/// What one `curios pin` settled.
#[derive(Debug)]
pub struct Pinned {
    /// The row's name, as it is keyed in the manifest.
    pub name: String,
    /// What the pin changes of the row.
    pub change: Change,
    /// Whether the manifest was written. False under `--check`, and false when nothing differed.
    pub wrote: bool,
}

impl Pinned {
    /// Whether this would have written: what `--check` turns its exit code on, read off the change the write itself is decided by, so the two never answer apart.
    pub fn would_write(&self) -> bool {
        !self.change.is_empty()
    }
}

/// What a pin changes of a row, computed once: the keys it sets, those it clears and whether the row is new. `--check`, the write and the report each read it.
#[derive(Debug)]
pub struct Change {
    /// Each key this sets, with what it said before when it said anything. Empty when the row already says all of it, which is what makes a second identical `pin` write nothing.
    pub set: Vec<(String, Option<String>, String)>,
    /// Each key the row states that this removes, with what it said: the source a row repointed leaves behind, or a second one it stated beside the one kept.
    pub cleared: Vec<(String, String)>,
    /// Whether the row was not there before this.
    pub new: bool,
}

impl Change {
    /// Whether the row says already all it is to say, and nothing else.
    pub fn is_empty(&self) -> bool {
        self.set.is_empty() && self.cleared.is_empty() && !self.new
    }

    /// Take in what a second pin of the same row set, so that the two are told as the one change they come to: a revision that moved between the two is pinned to another hash.
    fn followed(&mut self, again: Self) {
        for (key, said, value) in again.set {
            match self.set.iter_mut().find(|(set, ..)| *set == key) {
                Some((_, _, set)) => *set = value,
                None => self.set.push((key, said, value)),
            }
        }
    }
}

/// Write what `repoint` says the row `name` should state, answering what changed, `told` of the delivery it fetches where it fetches one and of the module it describes, fetched or carried, before anything is written.
///
/// **Nothing is written when nothing differs**, so pinning a row to what it already says is a no-op that reports one, and `check` turns the whole thing into a question — the delivery still happens, because what a row *should* say cannot be known without it, and only the write is withheld.
///
/// **What a pin fetched stands once it ends.** It is filed before the row is written, so no reader meets a row whose tree is not there yet, and a collection that reads the manifest between the two takes it for something nothing pins. So the pin looks again once its row is written: a collection that moves it later than that reads the row, and puts it back (`curios-verdict`'s `collect_project`), and what one moved earlier is gone by now, and is pinned again.
///
/// **What is held to the manifest's rules is the manifest as the pin leaves it**, read before it is written: a pin repairs a row the manifest could not be read with — a `hash` it lacks, a table it names no file in — and never writes one that no command could read.
pub fn pin(
    pinning: &Pinning,
    subject: Subject,
    name: &str,
    repoint: &Repoint,
    check: bool,
    told: impl FnMut(Delivering<'_>),
) -> Result<Pinned, Box<Report>> {
    // The document is held from its read to its write, and toml_edit parses, copies, writes and drops one by native recursion, as deep as a manifest's own read (`Manifest::from_str`).
    grown(|| pin_within(pinning, subject, name, repoint, check, told))
}

/// [`pin`], with room for the deepest document toml_edit reads.
fn pin_within(
    pinning: &Pinning,
    subject: Subject,
    name: &str,
    repoint: &Repoint,
    check: bool,
    mut told: impl FnMut(Delivering<'_>),
) -> Result<Pinned, Box<Report>> {
    // Refused before anything is delivered. A manifest named outright is held by the file it leads to, so only one that was found is behind a link here.
    if !check {
        refuse_led_out(&pinning.manifest, |refused, _| {
            refused.stating("`--manifest` writes the file it names, through a link too")
        })?;
    }

    let written = subject.written(&pinning.manifest, name);
    let text = read(&pinning.manifest)?;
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
                "{} {}",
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

    // What the row says now, against what it would say — so a second identical pin has nothing to write and says so. A cleared key is one the row holds whatever kind of value it holds there: `member = true` is as much a source as `path` is.
    let change = Change {
        set: settled
            .fields
            .iter()
            .filter_map(|(key, value)| {
                let said = stated(&before, subject, name, key);

                (said.as_deref() != Some(value.as_str()))
                    .then(|| (key.clone(), said, value.clone()))
            })
            .collect(),
        cleared: settled
            .cleared
            .iter()
            .filter_map(|key| Some((key.to_string(), held(&before, subject, name, key)?)))
            .collect(),
        new: !existed,
    };
    let pinned = Pinned {
        name: name.to_string(),
        change,
        wrote: false,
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

    if check || !pinned.would_write() {
        return Ok(pinned);
    }

    rewrite_whole(
        &pinning.manifest,
        text.as_bytes(),
        left.as_bytes(),
        pinning.flush,
    )
    .map_err(|error| {
        Refused::of("unwritable file")
            .stating(OsError(&error))
            .about_path(&pinning.manifest)
    })?;

    let mut pinned = Pinned {
        wrote: true,
        ..pinned
    };
    if settled
        .filed
        .is_some_and(|filed| fs::symlink_metadata(filed).is_err())
    {
        let again = pin_within(pinning, subject, name, &Repoint::Refresh, false, told).map_err(
            |refusal| {
                Box::new(
                    refusal
                        .stating("the row is written, and what was fetched for it is gone")
                        .stating("a command that read the manifest without the row removed it")
                        .trying("curios curate"),
                )
            },
        )?;
        pinned.change.followed(again.change);
    }

    Ok(pinned)
}

/// Refuse a write that changed anything but the row it was asked about: the crate's own defect, refused rather than raised since nothing was written and the manifest stands as it was.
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
            return Err(Refused::of("pin refusal")
                .stating(format_args!(
                    "writing the {} `{name}` would have changed `{key}`",
                    subject.noun()
                ))
                .stating("the pin was not asked about it")
                .stating("nothing was written")
                .stating(DEFECT_LINE));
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
        false => Err(Refused::of("pin refusal")
            .stating(format_args!(
                "writing the {} `{name}` would change another row in `{touched}`",
                subject.noun()
            ))
            .stating("nothing was written")
            .stating(DEFECT_LINE)),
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
            .stating(A_ROW_NAMES_A_FILE)
            .stating(A_PLAIN_PATH_HAS_NONE)),
    }
}

/// The package `manifest` is of, the one at `directory`, for the name it declares for itself and for the rows it states.
///
/// What makes a dependency's positional name checkable at all: a `[dependencies]` key is the package's mount prefix and the only way anything refers to it, so it is the dependency's to declare and the user's only to state. Reading it here means a disagreement is refused before a row is written, rather than by the resolver once one has been.
fn declares(manifest: Manifest, directory: &Path, written: &Row) -> Result<Package, Box<Report>> {
    match manifest {
        Manifest::Package(package) => Ok(package),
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

/// What one key of the row `name` keys holds, of whatever kind, as a report spells it: a string as its text, and any other value as TOML writes it.
fn held(document: &DocumentMut, subject: Subject, name: &str, key: &str) -> Option<String> {
    let mut table: &dyn TableLike = document.as_table();
    for step in subject.path(name) {
        table = table.get(step)?.as_table_like()?;
    }

    Some(match table.get(key)? {
        Item::Value(Value::String(text)) => text.value().clone(),
        item => item.to_string().trim().to_string(),
    })
}

/// Whether the row `name` keys is in `document` at all: a dependency's row, or a foreign provider whichever of its targets' tables it states.
fn present(document: &DocumentMut, subject: Subject, name: &str) -> bool {
    document
        .get(subject.table())
        .and_then(Item::as_table_like)
        .is_some_and(|table| table.contains_key(name))
}

/// What a row is to say after this.
///
/// The keys a form does not set are the keys it *clears*: repointing a row from a carried module to a fetched one has to remove the `path` it is leaving behind, or the manifest states two deliveries and is refused for it.
struct Settled {
    fields: Vec<(String, String)>,
    cleared: Vec<&'static str>,
    /// Where what was fetched is filed, where the row is of something fetched.
    filed: Option<PathBuf>,
}

/// What a foreign provider's table of its target is to say.
fn settled_foreign(
    pinning: &Pinning,
    target: Target,
    name: &str,
    repoint: &Repoint,
    document: &DocumentMut,
    written: &Row,
    told: &mut dyn FnMut(Delivering<'_>),
) -> Result<Settled, Box<Report>> {
    let cabinet = &pinning.cabinet;
    let carried =
        |path: &Path, told: &mut dyn FnMut(Delivering<'_>)| -> Result<Settled, Box<Report>> {
            let spelled = carried_path(path, name).map_err(|refused| written.refuse(refused))?;
            let at = pinning.directory.join(path);
            let unreadable = |error: io::Error| {
                written.refuse(
                    Refused::of("unreadable file")
                        .stating(format_args!(
                            "the foreign module `{name}` is read from {}",
                            at.display()
                        ))
                        .stating(OsError(&error)),
                )
            };
            let hash = FileHash::of_bytes(&read_file(&at).map_err(unreadable)?);
            // Described like any other delivery — what it exports is worth seeing whichever way it arrived — but not flagged as fetched: a carried module is a file already in the project.
            told(Delivering::Described(
                &Probe::of(at.clone(), false, target).map_err(unreadable)?,
            ));

            Ok(Settled {
                fields: vec![
                    ("path".to_string(), spelled),
                    ("hash".to_string(), hash.to_string()),
                ],
                cleared: vec!["url"],
                filed: None,
            })
        };

    let fetched = |url: &str,
                   told: &mut dyn FnMut(Delivering<'_>)|
     -> Result<Settled, Box<Report>> {
        let address = Address::parse(url).map_err(|said| written.refuse(Refused::saying(said)))?;
        let hash = deliver_module(
            cabinet,
            &address,
            target,
            &format!("the foreign module `{name}`"),
            written,
            |_| Ok(()),
            told,
        )?;

        Ok(Settled {
            fields: vec![
                ("url".to_string(), url.to_string()),
                ("hash".to_string(), hash.to_string()),
            ],
            cleared: vec!["path"],
            filed: Some(cabinet.foreign(&hash)),
        })
    };

    match repoint {
        Repoint::Carried(path) => carried(path, told),
        Repoint::Fetched { url, .. } => fetched(url, told),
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
                (Some(path), _) => carried(Path::new(&path), told),
                (None, Some(url)) => fetched(&url, told),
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
    told: &mut dyn FnMut(Delivering<'_>),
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
        let address = Address::parse(url).map_err(|said| {
            written.refuse(
                Refused::saying(said)
                    .stating("name a package on this machine, at no revision, by `--path`"),
            )
        })?;
        let (hash, manifest) = deliver_tree(
            cabinet,
            &address,
            rev,
            written,
            |_| Ok(()),
            |tree| read_text(&tree.join(MANIFEST)),
            &mut *told,
        )?;
        let filed = cabinet.source(&hash);
        let package = Manifest::of_text(&filed.join(MANIFEST), manifest)
            .and_then(|manifest| declares(manifest, &filed, written))
            .map_err(|refusal| Box::new(refusal.stating(published(name))))?;
        agreed(&package.name, &format!("{address} at {rev}"))?;
        // What the walks of the graph will refuse of the package, refused before its pin is written: a row it states that its hash does not cover.
        let delivered = Delivered::of(name, written.clone());
        for (stated, row) in &package.dependencies {
            delivered.follow(&package.name, stated, row)?;
        }

        Ok(Settled {
            fields: vec![
                ("git".to_string(), url.to_string()),
                ("rev".to_string(), rev.to_string()),
                ("hash".to_string(), TreePin::of(hash, rev).to_string()),
            ],
            cleared: vec!["path", "member", "catalog"],
            filed: Some(filed),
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
            let package = declares(Manifest::from_path(&at.join(MANIFEST))?, &at, written)?;
            agreed(&package.name, &at.display().to_string())?;

            Ok(Settled {
                // A live sibling on disk has no pin, deliberately: live code has nothing to be pinned to.
                fields: vec![("path".to_string(), spelled)],
                cleared: vec!["git", "rev", "hash", "member", "catalog"],
                filed: None,
            })
        }
        Repoint::Fetched { url, rev } => {
            let rev = rev.as_deref().ok_or_else(|| {
                written.refuse(
                    Refused::of("missing revision")
                        .stating(format_args!(
                            "`{name}` is fetched from a repository, so its row pins a revision"
                        ))
                        .trying(format!(
                            "curios pin dependency {name} --git {} --rev <REV>",
                            signless(url)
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
