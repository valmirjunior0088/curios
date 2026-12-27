//! The criteria a delivery is accepted against, and the keys the cabinet files them under: [`TreeHash`] for a source tree, [`FileHash`] for one file beside it; and [`TreePin`], the tree a row accepts with the revision it was taken at.

#[cfg(test)]
mod tests;

use {
    crate::{PRODUCTS, Refused},
    curios_common::{Code, Fingerprint, OsError, Report, Said, Unfed, digest, digest_from},
    std::{
        ffi::OsStr,
        fmt,
        fs::{self, DirEntry, File},
        io,
        path::{Path, PathBuf},
    },
};

/// The scheme a delivered source tree is accepted against.
const TREE_SCHEME: &str = "c1:";

/// The scheme one delivered file is accepted against.
const FILE_SCHEME: &str = "f1:";

/// The digits a SHA-256 digest spells in hex.
const DIGITS: usize = 64;

/// The digits a [`TreePin`] marks its `rev` by, the first of that text's digest. What it tells is a row edited by half and no attack, since whoever writes one half of a pin writes the other: two revisions share a mark once in 2^64.
const MARK_DIGITS: usize = 16;

/// What shows `git` a repository, each a set of names one directory holds together: a `.git`, a directory or a file, and the layout of a repository with no work tree beside it, which holds its references itself or names the directory that does.
///
/// Names alone, and fewer than `git` asks for: it reads what `HEAD` holds as well, and a rule that followed it there would have every change of its reading to keep up with.
pub const REPOSITORY_SIGNS: [&[&str]; 3] = [&[".git"], &["HEAD", "refs"], &["HEAD", "commondir"]];

/// The digest `spelling` states under `scheme`, or why it states none — the shape both schemes share, so neither can drift from the other about what a well-formed hash looks like.
fn parse_under(spelling: &str, scheme: &str) -> Result<String, Said> {
    let Some(digest) = spelling.strip_prefix(scheme) else {
        return Err({
            let mut said = Said::line("unknown hash scheme");
            said.stating(format_args!(
                "{} names no hash scheme this compiler knows",
                Code(format!("{spelling:?}"))
            ));
            said.stating(format_args!("the scheme is `{scheme}`"));
            said
        });
    };

    match is_hex(digest, DIGITS) {
        true => Ok(spelling.to_string()),
        false => Err({
            let mut said = Said::line("invalid hash");
            said.stating(format_args!(
                "{} is no `{scheme}` hash",
                Code(format!("{spelling:?}"))
            ));
            said.stating(format_args!(
                "the scheme takes {DIGITS} lowercase hex digits"
            ));
            said
        }),
    }
}

/// Whether `spelling` is `digits` digits of lowercase hex. Lowercase is part of the spelling rather than a normalization, because a hash is a cabinet key: two spellings of one digest would be two directories.
fn is_hex(spelling: &str, digits: usize) -> bool {
    spelling.len() == digits
        && spelling
            .chars()
            .all(|digit| matches!(digit, '0'..='9' | 'a'..='f'))
}

/// A hash over one delivered file — a foreign module or a browser's gateway, carried or fetched — doing the two jobs [`TreeHash`] does for a tree: the criterion the delivery is accepted against, and for a fetched one the key the cabinet files it under.
///
/// **`f1:` is plain SHA-256 over the file's bytes, and deliberately nothing more.** A tree hash has to frame its parts because a tree is many files and two of them could otherwise share a spelling; one file has no parts to separate. Leaving it unframed is what lets a publisher compute the digest with `sha256sum` and a consumer read the same string back — which matters, because unlike a `rev` this is a number somebody writes into a manifest by hand or reads out of a release's checksum file.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FileHash(String);

impl FileHash {
    /// The hash `spelling` states, or why it states none.
    pub fn parse(spelling: &str) -> Result<Self, Said> {
        parse_under(spelling, FILE_SCHEME).map(Self)
    }

    /// The hash of `bytes`, as a delivery is checked against.
    pub fn of_bytes(bytes: &[u8]) -> Self {
        Self(format!("{FILE_SCHEME}{}", digest(bytes)))
    }

    /// The hash of everything `part` reads, as [`FileHash::of_bytes`] hashes it, with no more of it held at once than a buffer.
    pub fn of_reader(part: impl io::Read) -> io::Result<Self> {
        Ok(Self(format!("{FILE_SCHEME}{}", digest_from(part)?)))
    }

    /// The scheme and the digest, apart — the cabinet files a file under its scheme as a directory of its own, as it does a tree.
    pub fn split(&self) -> (&str, &str) {
        self.0
            .split_once(':')
            .expect("a well-formed hash carries its scheme")
    }
}

impl fmt::Display for FileHash {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.0)
    }
}

/// A hash over a delivered source tree, doing two jobs at once: the criterion a delivery is accepted against, and the key the content-addressed cabinet files it under, uniformly across source kinds.
///
/// `c1:` is SHA-256 over the tree's regular files sorted by relative path, each contributing its path and its contents. Permissions and timestamps do not exist for it, and a symlink in a delivered tree is refused. The scheme prefix is carried rather than assumed, because a hash outlives any implementation: a successor is `c2:`, and the prefix is what lets both verify during a transition.
///
/// Nobody writes one by hand — `curios pin` derives it from the delivery and writes it, and `curate` refuses a delivery that hashes to something else, stating what it hashes to. This type only ever holds a well-formed spelling, so everything downstream compares rather than validates.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TreeHash(String);

impl TreeHash {
    /// The hash `spelling` states, or why it states none.
    pub fn parse(spelling: &str) -> Result<Self, Said> {
        parse_under(spelling, TREE_SCHEME).map(Self)
    }

    /// The scheme and the digest, apart.
    ///
    /// The cabinet files a tree under its scheme as a directory of its own, which is what lets a successor scheme sit beside `c1` during a transition rather than replacing it. Splitting here rather than at the cabinet keeps the spelling's shape this type's business.
    pub fn split(&self) -> (&str, &str) {
        self.0
            .split_once(':')
            .expect("a well-formed hash carries its scheme")
    }

    /// The hash of the tree rooted at `directory`.
    ///
    /// **What goes into it, exactly.** Every regular file the tree holds, sorted by relative path, each contributing its path and then its contents. Paths are spelled with `/` whatever the platform, so a tree delivered to Windows hashes as it did on the machine that published it. Nothing else exists for the scheme: not permissions, not timestamps, not directories — an empty one leaves no trace, because a tree is its files.
    ///
    /// **Both halves are length-framed**, which the scheme has to do and [`Fingerprint::feed`] is how: without it a file `ab` holding `c` and a file `a` holding `bc` feed the digest identical bytes, and two different trees would share a cabinet key. The frame is the byte length as a little-endian `u64` before each half, the one frame every key in the workspace uses.
    ///
    /// **No file is held whole.** The paths are sorted alone, and each file is then fed as it is read, under the length the walk read for it ([`Fingerprint::fed_from`]). One whose bytes run to another length changed while the tree was hashed, and the tree is refused rather than hashed as neither of its states.
    ///
    /// A symlink is refused rather than followed or recorded. Following one lets a delivered tree reach outside itself; recording one puts a path in the hash whose meaning depends on where it is unpacked. Neither is a criterion a delivery can be accepted against. A pipe, a socket or a device is refused as well: it is no file, and reading one may never end. A name that is not UTF-8 is refused for the same reason: the scheme spells every path in UTF-8 whatever the platform, so a name it cannot spell is one it could only hash by replacing bytes, and two names that differ only in the bytes replaced would share a key.
    ///
    /// **A repository or a `.curios` is refused, as this file system answers for one** (`REPOSITORY_SIGNS`): a package is delivered as its sources, and neither is one of them. Each directory is asked for the names themselves, so a volume that takes another spelling for one of them is answered for with no list of spellings kept here. A delivery is refused by the names of its commit before it is written; this finds what those do not show, and a tree filed before they were asked.
    pub fn of(directory: &Path) -> Result<Self, Box<Report>> {
        let mut files = Vec::new();
        collect(directory, &mut Vec::new(), &mut files)?;
        files.sort_by(|left, right| left.spelling.cmp(&right.spelling));

        let mut hashing = TreeHashing::new();
        for Leaf {
            spelling,
            path,
            length,
        } in &files
        {
            let file =
                File::open(path).map_err(|error| unreadable("unreadable file", path, error))?;
            hashing = hashing
                .file(spelling, *length, file)
                .map_err(|unfed| match unfed {
                    Unfed::Unread(error) => unreadable("unreadable file", path, error),
                    Unfed::Misframed => Refused::of("changed file")
                        .stating("this file's length changed while its tree was hashed")
                        .stating("a tree is accepted by the hash of one state of it")
                        .about_path(path),
                })?;
        }

        Ok(hashing.hash())
    }
}

/// A [`TreeHash`] as a tree's files are fed into it, each its `/`-spelled path from the tree's root and then its contents, in the order `String` sorts the paths: the one statement of what `c1:` covers, which [`TreeHash::of`] feeds from a directory and a delivery from the blobs of a commit.
///
/// The order is its caller's to keep. A path fed twice, or out of order, hashes to a digest no tree has, which no pin was derived from.
pub struct TreeHashing(Fingerprint);

impl TreeHashing {
    /// A tree hash with no file fed yet.
    pub fn new() -> Self {
        Self(Fingerprint::new())
    }

    /// Fed the file `spelling`, whose `length` bytes `contents` reads: refused where they run to another length, as [`Fingerprint::fed_from`] refuses.
    pub fn file(
        mut self,
        spelling: &str,
        length: u64,
        contents: impl io::Read,
    ) -> Result<Self, Unfed> {
        self.0.feed(spelling);

        Ok(Self(self.0.fed_from(length, contents)?))
    }

    /// The hash of every file fed.
    pub fn hash(self) -> TreeHash {
        TreeHash(format!("{TREE_SCHEME}{}", self.0.hex()))
    }
}

/// A regular file of a tree being hashed: its `/`-spelled path relative to the tree's root, where it lies, and the length the walk read for it.
struct Leaf {
    spelling: String,
    path: PathBuf,
    length: u64,
}

/// The refusal of a tree for what could not be read at `path`, under `tag`, with what the system said.
fn unreadable(tag: &str, path: &Path, error: io::Error) -> Box<Report> {
    Refused::of(tag).stating(OsError(&error)).about_path(path)
}

/// Every regular file under `directory` ([`Leaf`]), read in the order of their names, so a tree refused for two of them is refused for one on every machine. `at` is the path from the root to `directory`, one checked segment per component, which is what lets the spelling be joined rather than converted.
fn collect(
    directory: &Path,
    at: &mut Vec<String>,
    files: &mut Vec<Leaf>,
) -> Result<(), Box<Report>> {
    let mut entries = fs::read_dir(directory)
        .and_then(Iterator::collect::<io::Result<Vec<_>>>)
        .map_err(|error| unreadable("unreadable directory", directory, error))?;
    entries.sort_by_cached_key(DirEntry::file_name);

    if let Some(place) = standing(directory, &[PRODUCTS])? {
        return Err(Refused::of("products in a tree")
            .stating("a delivered tree may hold none")
            .stating(format_args!("`{PRODUCTS}` is what the toolchain makes of a package, and an earlier compiler may have made it here"))
            .about_path(&place));
    }
    for names in REPOSITORY_SIGNS {
        if let Some(sign) = standing(directory, names)? {
            return Err(Refused::of("repository in a tree")
                .stating("a delivered tree may hold none")
                .stating("a package is delivered as its sources, and a repository is none of them")
                .about_path(&sign));
        }
    }

    for entry in entries {
        let path = entry.path();

        // `symlink_metadata` rather than `metadata`, because the question is what the entry *is*, not what it points at.
        let metadata = fs::symlink_metadata(&path)
            .map_err(|error| unreadable("unreadable file", &path, error))?;
        let kind = metadata.file_type();

        if kind.is_symlink() {
            return Err(Refused::of("symbolic link")
                .stating("a delivered tree may hold none")
                .stating("following one reaches outside the tree")
                .stating(
                    "recording one hashes a path whose meaning depends on where it is unpacked",
                )
                .about_path(&path));
        }

        if !kind.is_dir() && !kind.is_file() {
            return Err(Refused::of("special file")
                .stating("a delivered tree may hold none")
                .stating("this is neither a regular file nor a directory, so it holds no contents to hash")
                .about_path(&path));
        }

        at.push(spelled(&entry.file_name(), &path)?);

        match kind.is_dir() {
            true => collect(&path, at, files)?,
            false => files.push(Leaf {
                spelling: at.join("/"),
                length: metadata.len(),
                path,
            }),
        }

        at.pop();
    }

    Ok(())
}

/// The first of `names` in `directory`, where this file system answers for them all, whatever spelling it holds them under. `None` where it does not.
fn standing(directory: &Path, names: &[&str]) -> Result<Option<PathBuf>, Box<Report>> {
    let mut first = None;
    for name in names {
        let place = directory.join(name);
        match fs::symlink_metadata(&place) {
            Ok(_) => first = first.or(Some(place)),
            Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
            Err(error) => return Err(unreadable("unreadable file", &place, error)),
        }
    }

    Ok(first)
}

/// The UTF-8 spelling of `name`, the entry at `path`, or the refusal a delivered tree earns for a name the scheme cannot spell.
///
/// Decided apart from the walk, because it is a question about the name alone: whether a filesystem will even hold a name that spells no UTF-8 is that filesystem's business, and a check that needed one to exist first could not be exercised on a filesystem that refuses to create it.
fn spelled(name: &OsStr, path: &Path) -> Result<String, Box<Report>> {
    name.to_str().map(str::to_string).ok_or_else(|| {
        Refused::of("invalid name")
            .stating("this file is named by bytes that spell no UTF-8, and a delivered tree may hold none")
            .stating("the hash spells every path in UTF-8 whatever the platform")
            .stating("a name it cannot spell is one it cannot verify")
            .about_path(path)
    })
}

impl fmt::Display for TreeHash {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.0)
    }
}

/// What a `git` row's `hash` states: the tree the row accepts, and a mark of the `rev` that tree was taken at, `c1:<the tree's digest>:<the mark>`.
///
/// **The two halves are read apart.** The tree alone is what a delivery is held to, what the cabinet files it under and what a fetch is chosen by, so one tree at two revisions is fetched and held once; two dependents that pin one name agree on the whole [`Snapshot`](crate::Snapshot). The mark is held to the `rev` beside it and to nothing else, a text against a text: a `rev` edited with its `hash` left standing would otherwise find the tree it was, which the cabinet holds, and compile it under the name of the one it asks for.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct TreePin {
    tree: TreeHash,
    /// `None` where the row states no mark, as none did before a pin wrote one.
    mark: Option<String>,
}

impl TreePin {
    /// The pin of `tree`, taken at `rev`.
    pub fn of(tree: TreeHash, rev: &str) -> Self {
        Self {
            tree,
            mark: Some(mark_of(rev)),
        }
    }

    /// The tree the row accepts.
    pub fn tree(&self) -> &TreeHash {
        &self.tree
    }

    /// The pin `spelling` states, or why it states none.
    pub fn parse(spelling: &str) -> Result<Self, Said> {
        let (tree, mark) = match spelling.match_indices(':').nth(1) {
            Some((at, _)) => {
                let (tree, mark) = spelling.split_at(at);
                (tree, mark.strip_prefix(':'))
            }
            None => (spelling, None),
        };
        let tree = TreeHash::parse(tree)?;

        if let Some(mark) = mark
            && !is_hex(mark, MARK_DIGITS)
        {
            let mut said = Said::line("invalid hash");
            said.stating(format_args!(
                "{} marks no `rev`",
                Code(format!("{spelling:?}"))
            ));
            said.stating(format_args!(
                "what stands after the tree's digest is the mark of the `rev` it was taken at, {MARK_DIGITS} lowercase hex digits"
            ));
            said.stating("leave it out, and `curios curate` says what it is");
            return Err(said);
        }

        Ok(Self {
            tree,
            mark: mark.map(str::to_string),
        })
    }

    /// Hold this pin to the `rev` of its own row: refused where it was taken at another, and where it does not say at which.
    pub fn held_to(&self, rev: &str) -> Result<(), Said> {
        let (tag, why) = match &self.mark {
            Some(mark) if *mark == mark_of(rev) => return Ok(()),
            Some(_) => (
                "revision mismatch",
                "this row's `hash` was taken at another `rev` than the one it states",
            ),
            None => (
                "missing revision",
                "this row's `hash` does not say at which `rev` it was taken",
            ),
        };
        let mut said = Said::line(tag);
        said.stating(why);

        Err(said)
    }
}

impl fmt::Display for TreePin {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", self.tree)?;

        match &self.mark {
            Some(mark) => write!(formatter, ":{mark}"),
            None => Ok(()),
        }
    }
}

/// The mark of `rev`: a digest and not the text again, which an editor that replaces the one everywhere would replace with it.
fn mark_of(rev: &str) -> String {
    digest(rev.as_bytes()).chars().take(MARK_DIGITS).collect()
}
