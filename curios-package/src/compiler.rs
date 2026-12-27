//! Which compiler produced a verdict.
//!
//! A cached verdict is keyed by two things: the terms it was reached about, and the compiler that reached it. This module is the second half.
//!
//! **Why the binary's contents, and not its version.** A version string does not move while a compiler is being developed, so keying on it would let a verdict outlive the certifier that reached it — the direction that *admits*, and the only one of the two that is a soundness question. GHC, Coq and Lean all tie their interface files to a version, which works because their users receive releases; it does not work for the machine the compiler is being written on.
//!
//! **Why not a per-build nonce.** It is trivially sound and it throws away every cache hit a reproducible rebuild should have kept, which for a compiler whose certification is the expensive step is most of the point. A digest moves exactly when the binary does and no more.
//!
//! **Why not a fingerprint over chosen sources.** That is a list somebody maintains, and the failure of forgetting an entry is silent admission. There is nothing to forget here.
//!
//! **Why it is memoized.** Digesting a compiler binary, hundreds of megabytes in a debug build, costs more per compile than the certification it saves, which a language server would pay on every keystroke, so the digest is recorded in the cabinet against a stamp of the binary, and recomputed only when the stamp moves. The common path is one `stat` and one page read.
//!
//! **What the stamp identifies, and why size and modification time are not enough.** Those two alone are what `sccache` uses, and they are forgeable by the ordinary means of moving a binary about: `cp -p`, `rsync -a`, `tar -x` and a restored artifact cache all preserve a modification time, so two builds that happen to agree on length would share a stamp and the second would be handed the first's digest — a verdict believed on behalf of a compiler that never reached it, which is the one direction that admits. The stamp therefore also carries the inode and the *status change* time, which the kernel writes on every modification and no copying tool can set. It carries no number of the device the file stands on: a file system with no device of its own, as Btrfs is, is numbered anew at each start of the machine, so a stamp that held one would move with nothing changed. A read-only image keeps no such time: squashfs answers the modification time for it, and an image of a system's files may hold both at nought for every file, as ostree's composefs does, so there two compilers of one length could agree in all four, each on an image of its own. So it carries a digest of the file's first page as well, where the headers state the size of each part and a linker writes the identifier it gives a build. What is identified is the file this compiler is running from, not merely how large it is and when someone says it was written.
//!
//! **Why the file is noted as the process starts.** A process knows the file it runs from by a path, and a build or an upgrade puts another compiler at that path while a language server started before it goes on running. The path is therefore stamped once, at the start ([`note_running`]), and names the compiler only while the file there has that stamp. Asked for its stamp anew at each question, it would name the replacement, and what the old certifier reached would be believed as the new one's.

#[cfg(test)]
mod tests;

use {
    crate::Cabinet,
    curios_common::{Digest, Fingerprint, read_text, write_whole},
    std::{
        fmt,
        fs::{self, File, Metadata},
        hash::Hasher,
        io::{self, Read},
        os::unix::fs::MetadataExt,
        path::{Path, PathBuf},
        sync::{LazyLock, OnceLock},
        time::UNIX_EPOCH,
    },
};

/// The file this process runs from: where it is, its stamp as the process first read it, and its digest once a cabinet's memo did not answer it.
struct Running {
    path: PathBuf,
    stamp: String,
    digest: OnceLock<String>,
}

impl Running {
    /// The file at `path`, as it stands now.
    fn at(path: PathBuf) -> io::Result<Self> {
        Ok(Self {
            stamp: stamp(&path)?,
            path,
            digest: OnceLock::new(),
        })
    }

    /// The digest of the file, worked out once in this process however many cabinets ask.
    fn digest(&self) -> Result<&String, Unidentified> {
        if let Some(digest) = self.digest.get() {
            return Ok(digest);
        }

        let digest = digest(&self.path);
        // The digest reads the file by its path, so it is the running compiler's only where the file still stands once it has been read.
        self.stands()?;
        let digest = digest.map_err(Unidentified::unread)?;

        Ok(self.digest.get_or_init(|| digest))
    }

    /// That the file at the path is still the one the process runs from, or why it is not said to be: another is there or none is, or the system would not answer.
    fn stands(&self) -> Result<(), Unidentified> {
        match stamp(&self.path) {
            Ok(now) if now == self.stamp => Ok(()),
            Ok(_) => Err(Unidentified::Moved),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Err(Unidentified::Moved),
            Err(error) => Err(Unidentified::unread(error)),
        }
    }
}

/// Why a compiler has no identity.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Unidentified {
    /// The file it runs from could not be found or read, for this reason.
    Unread(String),
    /// The file at its path is no longer the one it runs from.
    Moved,
    /// The project's own cabinet could not be marked as this one and no copy, for this reason: what it holds is nobody's word, and what is filed in it would be believed of nobody.
    Unmarked(String),
}

impl Unidentified {
    fn unread(error: io::Error) -> Self {
        Self::Unread(error.to_string())
    }
}

impl fmt::Display for Unidentified {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Unread(why) => {
                write!(formatter, "the compiler could not read its own file: {why}")
            }
            Self::Moved => formatter
                .write_str("the compiler's own file was replaced, changed or removed as it ran"),
            Self::Unmarked(why) => write!(
                formatter,
                "the project's cabinet could not be told from a copy of it: {why}"
            ),
        }
    }
}

static RUNNING: LazyLock<Result<Running, Unidentified>> = LazyLock::new(|| {
    std::env::current_exe()
        .and_then(Running::at)
        .map_err(Unidentified::unread)
});

/// Note which file this process runs from. A product that outlives one question calls it before anything else: until it is called, a file put in that one's place is taken for it, and [`compiler`] notes the file itself where nothing has.
pub fn note_running() {
    LazyLock::force(&RUNNING);
}

/// The name the compiler running now files under in `cabinet`, or why it has none: its identity, and in a project's own cabinet the cabinet's mark after it ([`Cabinet::objects_of`]). It has none where the file it runs from could not be read, or has been replaced or changed since it was noted ([`note_running`]), and where the cabinet could not be marked.
///
/// Having none is an answer, and the answer is *do not cache*: a verdict recorded under an identity nobody can reproduce is a verdict that would later be believed on behalf of a different compiler. Failing closed here costs a re-certification; failing open costs soundness.
///
/// The identity is the *running* binary, which is exactly right for the compiler and coarse for an embedder: linked into somebody's application, the running binary is their application, so their rebuild invalidates verdicts this compiler would still stand behind. That is over-invalidation — the safe direction — and it is not fixable from here, because nothing can point at the compiler-shaped part of another program.
pub fn compiler(cabinet: &Cabinet) -> Result<String, Unidentified> {
    let identity = identity(RUNNING.as_ref().map_err(Clone::clone)?, cabinet)?;

    cabinet
        .name_of(identity)
        .map_err(|error| Unidentified::Unmarked(error.to_string()))
}

fn identity(running: &Running, cabinet: &Cabinet) -> Result<String, Unidentified> {
    running.stands()?;

    let record = cabinet.compiler();
    let recorded = read_text(&record).ok();
    let named = recorded
        .as_deref()
        .and_then(|recorded| recorded.rsplit_once(' '))
        // A memo cut short is no memo: what is left of its digest is no compiler's name.
        .filter(|(_, digest)| Digest::from_hex(digest).is_some());
    if let Some((seen, digest)) = named
        && seen == running.stamp
    {
        return Ok(digest.to_string());
    }

    let digest = running.digest()?.clone();
    // Written again only for another compiler: the same build at another file, installed again or in a second place, is named by the memo as it stands, which marks a project's own cabinet ([`Cabinet::mark`]) and would mark it anew. The price is a digest in each process until another compiler writes it.
    if named.is_some_and(|(_, named)| named == digest) {
        return Ok(digest);
    }

    // Renamed into place rather than written in place, as every file in the cabinet is. Two compilers sharing a cache would otherwise interleave their writes, and a torn memo pairs a stamp with a digest no binary ever had together — which fails safe, since a stamp nobody matches costs one digest, but the cabinet's one rule is cheaper than the reasoning that it does.
    let written = fs::create_dir_all(cabinet.directory())
        .and_then(|()| write_whole(&record, format!("{} {digest}", running.stamp).as_bytes()));

    match written {
        // A project's own cabinet is marked by the memo, so nothing is kept there without one.
        Err(error) if !cabinet.is_named() => Err(Unidentified::Unmarked(error.to_string())),
        // Best-effort: a named cabinet that cannot be written costs the next compile another digest, and nothing else. It must not cost the verdict.
        _ => Ok(digest),
    }
}

/// How much of a file its stamp reads, from the start: the headers of an ELF file and the note its linker writes the build's identifier in, or the load commands of a Mach-O file, which hold its own.
const HEAD: u64 = 4096;

/// What tells the file at `path` from every other and from itself once written again: its length, modification time, inode and status-change time, and a digest of its first page.
fn stamp(path: &Path) -> io::Result<String> {
    let file = File::open(path)?;

    stamped(&file.metadata()?, file)
}

/// The stamp of the file `metadata` is of, which holds `contents`.
fn stamped(metadata: &Metadata, contents: impl Read) -> io::Result<String> {
    let mut head = Vec::new();
    contents.take(HEAD).read_to_end(&mut head)?;
    let mut fingerprint = Fingerprint::new();
    fingerprint.write(&head);

    Ok(format!(
        "{} {} {} {}.{} {}",
        metadata.len(),
        metadata
            .modified()?
            .duration_since(UNIX_EPOCH)
            .map_err(io::Error::other)?
            .as_nanos(),
        metadata.ino(),
        metadata.ctime(),
        metadata.ctime_nsec(),
        fingerprint.hex(),
    ))
}

/// SHA-256 over a file, read in chunks rather than into memory — a compiler binary is large enough that the difference matters and small enough that reading it once per compiler does not.
fn digest(path: &Path) -> io::Result<String> {
    let mut file = File::open(path)?;
    let mut fingerprint = Fingerprint::new();
    let mut buffer = [0_u8; 64 * 1024];

    loop {
        match file.read(&mut buffer)? {
            0 => break,
            read => fingerprint.write(&buffer[..read]),
        }
    }

    Ok(fingerprint.hex())
}
