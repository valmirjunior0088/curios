//! The cabinet: what `.curios/` keeps for reuse — materialized sources, fetched foreign modules, objects, a judged unit's with the blobs it names and an executable's with its precompiled payloads, and the compiler's memo — and where each family stands in it. Its families and their place in `.curios/` are [`crate::PRODUCTS`]'s map; the addresses a unit and a payload are filed under are `curios-verdict`'s, beside the record each is verified against.

#[cfg(test)]
mod tests;

#[cfg(any(test, feature = "test-support"))]
mod test_support;

use {
    crate::{FileHash, PRODUCTS, Refused, Row, Target, TreeHash, refuse_links},
    curios_common::{Code, OsError, Report, identity, read_file},
    std::{
        fmt, fs, io,
        os::unix::fs::MetadataExt,
        path::{self, Path, PathBuf},
    },
};

/// The directory of `.curios/` a project's own cabinet is, where nothing names another.
const OWN: &str = "cabinet";

/// The family of materialized source trees, a directory for each hash scheme.
const SOURCES: &str = "sources";

/// The family of fetched foreign modules, a directory for each hash scheme.
const FOREIGN: &str = "foreign";

/// The family of what a compiler filed, as the cabinet keeps it: a directory for the compiler, and in it an object a directory, a judged unit's or an executable's payloads'.
const OBJECTS: &str = "objects";

/// The file of an object holding its record and its index.
const UNIT: &str = "unit";

/// The file of an object holding the record its `unit` replaced, and that record's index.
const REPLACED: &str = "replaced";

/// The file of this machine's memo of its compiler's digest, which marks a project's own cabinet ([`Cabinet::mark`]).
const COMPILER: &str = "compiler";

/// What a delivery's staging is named by, ahead of the one claim ([`Cabinet::staging`]).
const STAGED: &str = "staging.";

/// What a project keeps for reuse: three families and its compiler's memo, in a directory it shares with every project that names the same one.
///
/// **The cabinet is not arbitrary, and it follows from the keys.** A materialized tree is named by its `c1:` hash, a fetched foreign module by its `f1:` hash, a judged unit's object by an address over its mounts, what it declared and its kind, the blobs it names by that address and their own digests, and a precompiled payload by an address over the executable's identity — none of them says anything about *which* project asked, so each names the same thing wherever it is computed and all of them are shareable. A unit's address says nothing about *which source*, either, which is why opening its object verifies the files it was compiled from and refuses any that the asking compilation could not itself have read; a payload is opened the same way. A built executable and a package's documentation are named by the package that declared them and belong to the project that built them, so they are [`Products`](crate::Products) and stay local. Content-derived keys are what make a shared cabinet possible at all; a path-keyed one could only ever have been local.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cabinet {
    /// The directory the families stand in.
    directory: PathBuf,
    /// Whether whoever ran the command named it, for every project they work on, and so vouches for what it holds. A project's own is somebody's word only as far as it was filled where it stands ([`Cabinet::mark`]).
    named: bool,
}

impl Cabinet {
    /// The cabinet the project at `project` files into: the directory `named` names, where whoever ran the command named one for every project it sees, which is the project's own all the same where it stands inside the project; the cabinet that delivered it, where the project is a delivered tree or stands in one ([`holding`](Self::holding)); and the project's own otherwise.
    ///
    /// Named by the caller and never looked for: what names one is the command line's to read, so no cabinet a suite opens is any but the one it names.
    pub fn of(project: &Path, named: Option<&Path>) -> Self {
        match named {
            Some(directory) => Self {
                directory: directory.to_path_buf(),
                named: !stands_in(directory, project),
            },
            None => Self::holding(project).unwrap_or_else(|| Self {
                directory: project.join(PRODUCTS).join(OWN),
                named: false,
            }),
        }
    }

    /// The cabinet that holds the delivered tree `directory` is, or stands in, read off the path as [`source`](Self::source) lays one out. `None` where no directory at or above it is a tree's place.
    ///
    /// **Nothing is written into a delivered tree**, since it is held only while it hashes to its name: what a command keeps of one goes where the tree came from, whose keys say nothing of which project asked, and what a command emits has no place there.
    pub fn holding(directory: &Path) -> Option<Self> {
        directory.ancestors().find_map(|tree| {
            let digest = tree.file_name()?.to_str()?;
            let scheme = tree.parent()?.file_name()?.to_str()?;
            let hash = TreeHash::parse(&format!("{scheme}:{digest}")).ok()?;
            let cabinet = Self {
                directory: tree.ancestors().nth(3)?.to_path_buf(),
                named: false,
            };

            (cabinet.source(&hash) == tree).then_some(cabinet)
        })
    }

    /// The cabinet [`of`](Self::of) names, for a command that files into it or collects it: a project's own, or the one that delivered it, is refused where a link stands in its way (`refuse_links`). One the caller named outside the project is where they placed it, links and all.
    ///
    /// **Asked of each directory a command makes a file in or lists**, so an entry of a family is asked itself and not listed. A delivered tree's hash refuses a link wherever it is read, and an object holds files alone, each renamed into its place, which replaces a link and writes through none. A delivery's staging is asked itself too: the delivery made it, what `git` put in it may hold links, and a refusal would keep the collection from ever taking away one that was interrupted.
    pub fn opened(project: &Path, named: Option<&Path>) -> Result<Self, Box<Report>> {
        let cabinet = Self::of(project, named);
        if !cabinet.named {
            let elsewhere = "`CURIOS_CABINET` names another directory for what is kept for reuse";
            let families = cabinet.families();
            let kinds = [families.sources, families.foreign, families.objects];
            let passed = |at: &Path| {
                let staging = at.parent() == Some(cabinet.directory.as_path())
                    && at
                        .file_name()
                        .is_some_and(|name| name.as_encoded_bytes().starts_with(STAGED.as_bytes()));

                staging
                    || at
                        .ancestors()
                        .nth(2)
                        .is_some_and(|over| kinds.iter().any(|kind| kind == over))
            };

            refuse_links(&project.join(PRODUCTS), |_| true, elsewhere)?;
            refuse_links(&cabinet.directory, passed, elsewhere)?;
        }

        Ok(cabinet)
    }

    /// The directory the families stand in: what names this cabinet again where a governing root is opened anew, as a program's graph is walked again to link it.
    pub fn directory(&self) -> &Path {
        &self.directory
    }

    /// Where a delivery is staged while the digest that will name it is still being computed, before what it brought is renamed onto that digest.
    ///
    /// Every delivery stages here, `curate`'s and `pin`'s alike, since none has its digest until it has hashed what arrived, and a collection holds here what it takes out of its place until it has read the manifests again; `what` names the one claim, the process's id and a count, made by creating the directory ([`staged`](crate::staged)).
    ///
    /// In the cabinet beside the families, so the rename onto a digest is within one filesystem wherever the cabinet stands. What it brings is filed rather than hashed and thrown away, save what `curate` refuses by its pin, which goes with the staging: the bytes that were just fetched are the bytes the next command wants, and filing them is sound because the digest is computed *from* the delivery, so the entry it is renamed onto holds bytes that hash to its own name by construction. A tree and a module are hashed again wherever they are read ([`Cabinet::tree`], [`Cabinet::module`]), since an entry may be edited after it is filed.
    pub fn staging(&self, what: &str) -> PathBuf {
        self.directory.join(format!("{STAGED}{what}"))
    }

    /// Where a materialized source tree is placed, keyed by the hash it was accepted against.
    ///
    /// The scheme is a directory of its own rather than part of the leaf name, which is what lets a successor scheme sit beside `c1` during a transition instead of replacing it.
    pub fn source(&self, hash: &TreeHash) -> PathBuf {
        let (scheme, digest) = hash.split();

        self.directory.join(SOURCES).join(scheme).join(digest)
    }

    /// Where a fetched foreign module is placed, keyed by the hash it was accepted against.
    ///
    /// Beside `sources` rather than within it, and for the reason the two are different kinds: a source is a tree a package *is*, a foreign module is one file a package *names*. Both are content-keyed and both live in the cabinet, so one machine sharing one fetches a module once however many projects reach for it — which is what makes a module too large to commit affordable to depend on.
    ///
    /// A module the package carries has no entry here at all: it is read where it lies in its package and held to its row's hash there, since no tree hash covers it where that package is the entry or a `path` or `member` dependency.
    pub fn foreign(&self, hash: &FileHash) -> PathBuf {
        let (scheme, digest) = hash.split();

        self.directory.join(FOREIGN).join(scheme).join(digest)
    }

    /// The tree filed under `hash`, where what is filed there still hashes to it; otherwise what keeps the cabinet from holding it.
    ///
    /// **Hashed wherever it is read**, as a module is: a tree edited after it was filed would otherwise be compiled as if it had been accepted, and fetched again by nobody, since its directory is there.
    pub fn tree(&self, hash: &TreeHash) -> Result<PathBuf, Unheld<TreeHash>> {
        let tree = self.source(hash);
        if let Err(error) = fs::symlink_metadata(&tree)
            && error.kind() == io::ErrorKind::NotFound
        {
            return Err(Unheld::Missing);
        }

        match TreeHash::of(&tree) {
            Ok(found) if &found == hash => Ok(tree),
            Ok(found) => Err(Unheld::Altered(found)),
            Err(refused) => Err(Unheld::Unhashed(refused)),
        }
    }

    /// The bytes of the module filed under `hash`, where they still hash to it; otherwise what keeps the cabinet from holding it.
    pub fn module(&self, hash: &FileHash) -> Result<Vec<u8>, Unheld<FileHash>> {
        let module = self.foreign(hash);

        match read_file(&module) {
            Ok(bytes) => match FileHash::of_bytes(&bytes) {
                found if &found == hash => Ok(bytes),
                found => Err(Unheld::Altered(found)),
            },
            Err(error) if error.kind() == io::ErrorKind::NotFound => Err(Unheld::Missing),
            Err(error) => Err(Unheld::Unhashed(
                Refused::of("unreadable file")
                    .stating(OsError(&error))
                    .about_path(&module),
            )),
        }
    }

    /// What tells a project's own cabinet from every copy of it: the inode of its compiler's memo, and that file's change time, which the kernel writes and nothing else can set. Read once the memo stands and names the compiler that asks ([`compiler`](fn@crate::compiler)).
    ///
    /// **Whoever wrote a project cannot say what its cabinet's is.** A clone, an unpacked archive and a copy each make the file anew, whatever else they set of it, so what a cabinet came with lies under a mark nobody asks for; the memo that came with it is believed where it names this compiler, and marks the copy as itself. A file system somebody else made is the one that keeps what they saw: a disk image is its author's word.
    ///
    /// **It moves with the compiler alone**, the memo being written again only where another one is running, whose filing takes away what the mark before it marked.
    ///
    /// A file's change time rather than its directory's time of creation, which unpacking an archive sets on macOS, which not every file system keeps, and which a container's first write moves.
    fn mark(&self) -> io::Result<String> {
        let memo = fs::symlink_metadata(self.compiler())?;
        if !memo.is_file() {
            return Err(io::Error::other(format!("`{COMPILER}` in it is no file")));
        }

        Ok(format!(
            "{}-{}-{}",
            memo.ino(),
            memo.ctime(),
            memo.ctime_nsec()
        ))
    }

    /// Whether whoever ran the command named it, for every project they work on ([`Cabinet::of`]).
    pub(crate) fn is_named(&self) -> bool {
        self.named
    }

    /// The name the compiler of `identity` files under here: its identity alone in a cabinet named for every project, and followed by the cabinet's [`mark`](Self::mark) in a project's own.
    ///
    /// Nothing prints one with a mark in it: what a project's cabinet holds under it is believed, and a later commit could bring files under a name its author had read.
    pub(crate) fn name_of(&self, identity: String) -> io::Result<String> {
        match self.named {
            true => Ok(identity),
            false => Ok(format!("{identity}-{}", self.mark()?)),
        }
    }

    /// The directories of the objects the compiler that files here as `compiler` may have under another name: this one directory is a project's own to one command and named to another, and neither takes away the objects the other filed. A tree or a module goes by one name for both, so what another project had delivered here goes as this one collects.
    pub fn objects_beside(&self, compiler: &str) -> Vec<PathBuf> {
        let identity = compiler
            .split_once('-')
            .map_or(compiler, |(identity, _)| identity);
        // A cabinet with no mark to read has no objects under one.
        let marked = self.mark().map(|mark| format!("{identity}-{mark}"));

        [Some(identity.to_string()), marked.ok()]
            .into_iter()
            .flatten()
            .filter(|name| name != compiler)
            .map(|name| self.objects_of(&name))
            .collect()
    }

    /// The directory the objects `compiler` filed are kept in: the family's own for that compiler, by the name [`compiler`](fn@crate::compiler) gives it here.
    ///
    /// A directory for each compiler rather than a mark on what it filed, because what a compiler files is laid out as that compiler lays it out: one that reads under its own name alone reads nothing another archived, with no lock and whichever of two files first. A cabinet keeps one compiler's objects, and what takes another's away is `curios-verdict`'s.
    pub fn objects_of(&self, compiler: &str) -> PathBuf {
        self.directory.join(OBJECTS).join(compiler)
    }

    /// The object `compiler` keeps a judged unit as at `address`, which its mounts, what it declared and its kind decide: one directory, holding its [`unit`](Self::unit) file and the one that file [`replaced`](Self::replaced), beside the packs of the blobs they name, which `curios-verdict` names.
    ///
    /// A directory for each address rather than a family for each kind of file, because an address is a unit's through every edit and a unit's baseline is its own object: what an object names is in its own directory, so finding it lists one directory, collecting it lists the same one, and two units never write one.
    pub fn object(&self, compiler: &str, address: &str) -> PathBuf {
        self.objects_of(compiler).join(address)
    }

    /// Where the [`object`](Self::object) `compiler` keeps at `address` keeps its unit: one file, holding the record of what it was compiled *from* ahead of the unit's index, verified when the object is opened rather than spelled here.
    pub fn unit(&self, compiler: &str, address: &str) -> PathBuf {
        self.object(compiler, address).join(UNIT)
    }

    /// Where the [`object`](Self::object) `compiler` keeps at `address` keeps the unit file its [`unit`](Self::unit) replaced: the filing before the last, laid out as the last is.
    pub fn replaced(&self, compiler: &str, address: &str) -> PathBuf {
        self.object(compiler, address).join(REPLACED)
    }

    /// Where `compiler` files an executable's precompiled payload, at the `address` its own identity decides: an [`object`](Self::object) as a unit's is, holding one file for each target, named for it and laid out as a unit's file is, with what it was compiled *from* verified when the payload is opened.
    ///
    /// In the cabinet rather than the products, for the reason the type states: the address says nothing about which project asked. A build stays local because its identity *is* project-relative; the payload inside it is not.
    pub fn payload(&self, compiler: &str, runs: Runs<'_>, address: &str) -> PathBuf {
        self.payload_for(compiler, runs.target(), address)
    }

    /// [`payload`](Self::payload) by the target alone: where the payload for `target` stands in its object, whatever engine runs it.
    pub fn payload_for(&self, compiler: &str, target: Target, address: &str) -> PathBuf {
        self.object(compiler, address).join(target.spelled())
    }

    /// Where this machine's memo of its compiler's digest lives — a fact about the machine, so it belongs beside the things every project shares.
    pub fn compiler(&self) -> PathBuf {
        self.directory.join(COMPILER)
    }

    /// Every entry the cabinet holds of its own, each where it stands. Anything else in it is a staging on its way into a family ([`Cabinet::staging`]), or what a layout moved away from left behind.
    pub fn families(&self) -> Families {
        Families {
            sources: self.directory.join(SOURCES),
            foreign: self.directory.join(FOREIGN),
            objects: self.directory.join(OBJECTS),
            compiler: self.compiler(),
        }
    }
}

/// Whether `directory` stands in `project`, as it is written or as the system resolves as much of it as is there. One no system can place is taken to, which believes less.
fn stands_in(directory: &Path, project: &Path) -> bool {
    let Ok(written) = path::absolute(directory) else {
        return true;
    };
    let project = identity(project);
    let resolved = written.ancestors().find_map(|there| {
        let missing = written.strip_prefix(there).ok()?;

        Some(there.canonicalize().ok()?.join(missing))
    });

    written.starts_with(&project) || resolved.is_some_and(|resolved| resolved.starts_with(&project))
}

/// Why the cabinet does not hold the entry a hash names ([`Cabinet::tree`], [`Cabinet::module`]): nothing is filed under it, what is filed there hashes to another, or it cannot be hashed.
#[derive(Debug)]
pub enum Unheld<H> {
    /// Nothing is filed under the hash.
    Missing,
    /// What is filed under the hash hashes to this one.
    Altered(H),
    /// What is filed under the hash cannot be hashed, as this says, about the entry.
    Unhashed(Box<Report>),
}

impl<H: fmt::Display> Unheld<H> {
    /// The refusal of the row `written`, whose delivery this is: `fetched` says what the row fetches and from where, `filed` what kind of entry it is, and `expected` the hash it is filed under. What is missing is `not fetched`, and what no longer hashes to its name a mismatch, both mended by `curios curate`, which fetches either again; what cannot be hashed is refused as the hash refuses it, about the entry, with the same way out.
    pub fn refused(
        self,
        written: &Row,
        fetched: impl fmt::Display,
        filed: &str,
        expected: &H,
    ) -> Box<Report> {
        match self {
            Self::Missing => written.refuse(
                Refused::of("not fetched")
                    .stating(fetched)
                    .stating("nothing has materialized it")
                    .stating(format_args!(
                        "the delivered {filed} must hash to {}",
                        Code(expected)
                    ))
                    .trying("curios curate"),
            ),
            Self::Altered(found) => written.refuse(
                Refused::of("hash mismatch")
                    .stating(fetched)
                    .stating(format_args!(
                        "the {filed} filed for it in the cabinet no longer hashes to its name"
                    ))
                    .stating(format_args!("obtained: {}", Code(&found)))
                    .stating(format_args!("expected: {}", Code(expected)))
                    .trying("curios curate"),
            ),
            Self::Unhashed(refused) => Box::new(refused.trying("curios curate")),
        }
    }
}

/// Where each family of a cabinet stands, and the compiler's memo beside them ([`Cabinet::families`]).
pub struct Families {
    /// Materialized source trees, a directory for each hash scheme ([`Cabinet::source`]).
    pub sources: PathBuf,
    /// Fetched foreign modules, a directory for each hash scheme ([`Cabinet::foreign`]).
    pub foreign: PathBuf,
    /// Judged units and precompiled payloads, a directory for the compiler that filed them ([`Cabinet::objects_of`]).
    pub objects: PathBuf,
    /// This machine's memo of its compiler's digest ([`Cabinet::compiler`]).
    pub compiler: PathBuf,
}

impl Families {
    /// Each of them.
    pub fn all(self) -> [PathBuf; 4] {
        [self.sources, self.foreign, self.objects, self.compiler]
    }
}

/// What runs a precompiled payload, which is half its address: machine code one engine runs, named by that engine's fingerprint, or a module any browser runs, which needs no fingerprint. Each target's payload is a file of its own in the executable's object, so neither is read for the other.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Runs<'a> {
    Native { engine: &'a str },
    Browser,
}

impl Runs<'_> {
    /// The target the payload is built for.
    pub fn target(self) -> Target {
        match self {
            Runs::Native { .. } => Target::Native,
            Runs::Browser => Target::Browser,
        }
    }
}
