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
//! **Why it is memoized.** Digesting a compiler binary, hundreds of megabytes in a debug build, costs more per compile than the certification it saves, which a language server would pay on every keystroke, so the digest is recorded in the cabinet against a stamp of the binary, and recomputed only when the stamp moves. The common path is one `stat`.
//!
//! **What the stamp identifies, and why size and modification time are not enough.** Those two alone are what `sccache` uses, and they are forgeable by the ordinary means of moving a binary about: `cp -p`, `rsync -a`, `tar -x` and a restored artifact cache all preserve a modification time, so two builds that happen to agree on length would share a stamp and the second would be handed the first's digest — a verdict believed on behalf of a compiler that never reached it, which is the one direction that admits. The stamp therefore also carries the inode and the *status change* time, which the kernel writes on every modification and no copying tool can set. What is identified is the file this compiler is running from, not merely how large it is and when someone says it was written.
//!
//! **Why the file is noted as the process starts.** A process knows the file it runs from by a path, and a build or an upgrade puts another compiler at that path while a language server started before it goes on running. The path is therefore stamped once, at the start ([`note_running`]), and names the compiler only while the file there has that stamp. Asked for its stamp anew at each question, it would name the replacement, and what the old certifier reached would be believed as the new one's.

#[cfg(test)]
mod tests;

use {
    crate::Cabinet,
    curios_common::Fingerprint,
    std::{
        fs::{self, File},
        hash::Hasher,
        io::Read,
        os::unix::fs::MetadataExt,
        path::{Path, PathBuf},
        sync::LazyLock,
        time::UNIX_EPOCH,
    },
};

/// The file this process runs from: where it is, and its stamp as the process first read it.
struct Running {
    path: PathBuf,
    stamp: String,
}

impl Running {
    /// Whether the file at the path is still the one the process runs from.
    fn stands(&self) -> bool {
        stamp(&self.path).is_some_and(|now| now == self.stamp)
    }
}

static RUNNING: LazyLock<Option<Running>> = LazyLock::new(|| {
    let path = std::env::current_exe().ok()?;
    let stamp = stamp(&path)?;

    Some(Running { path, stamp })
});

/// Note which file this process runs from. A product that outlives one question calls it before anything else: until it is called, a file put in that one's place is taken for it, and [`compiler`] notes the file itself where nothing has.
pub fn note_running() {
    LazyLock::force(&RUNNING);
}

/// The identity of the compiler running now, or `None` when it cannot identify itself, or where the file it runs from has been replaced or changed since it was noted ([`note_running`]).
///
/// `None` is an answer, and the answer is *do not cache*: a verdict recorded under an identity nobody can reproduce is a verdict that would later be believed on behalf of a different compiler. Failing closed here costs a re-certification; failing open costs soundness.
///
/// The identity is the *running* binary, which is exactly right for the compiler and coarse for an embedder: linked into somebody's application, the running binary is their application, so their rebuild invalidates verdicts this compiler would still stand behind. That is over-invalidation — the safe direction — and it is not fixable from here, because nothing can point at the compiler-shaped part of another program.
pub fn compiler(cabinet: &Cabinet) -> Option<String> {
    identity(RUNNING.as_ref()?, cabinet)
}

fn identity(running: &Running, cabinet: &Cabinet) -> Option<String> {
    if !running.stands() {
        return None;
    }

    let stamp = &running.stamp;
    let record = cabinet.compiler();
    if let Ok(recorded) = fs::read_to_string(&record)
        && let Some((seen, digest)) = recorded.rsplit_once(' ')
        && seen == stamp
    {
        return Some(digest.to_string());
    }

    let digest = digest(&running.path)?;
    // The digest reads the file by its path, so it is the running compiler's only where the file still stands once it has been read.
    if !running.stands() {
        return None;
    }

    // Best-effort: a cabinet that cannot be written costs the next compile another digest, and nothing else. It must not cost the verdict.
    //
    // Renamed into place rather than written in place, as every file in the cabinet is. Two compilers sharing a cache would otherwise interleave their writes, and a torn memo pairs a stamp with a digest no binary ever had together — which fails safe, since a stamp nobody matches costs one digest, but the cabinet's one rule is cheaper than the reasoning that it does.
    if let Some(parent) = record.parent() {
        let _ = fs::create_dir_all(parent);
    }
    let staged = record.with_extension(std::process::id().to_string());
    if fs::write(&staged, format!("{stamp} {digest}")).is_ok()
        && fs::rename(&staged, &record).is_err()
    {
        let _ = fs::remove_file(&staged);
    }

    Some(digest)
}

/// What tells the file at `path` from every other and from itself once written again: its length, modification time, device, inode and status-change time.
fn stamp(path: &Path) -> Option<String> {
    let metadata = fs::metadata(path).ok()?;

    Some(format!(
        "{} {} {} {} {}.{}",
        metadata.len(),
        metadata
            .modified()
            .ok()?
            .duration_since(UNIX_EPOCH)
            .ok()?
            .as_nanos(),
        metadata.dev(),
        metadata.ino(),
        metadata.ctime(),
        metadata.ctime_nsec(),
    ))
}

/// SHA-256 over a file, read in chunks rather than into memory — a compiler binary is large enough that the difference matters and small enough that reading it once per compiler does not.
fn digest(path: &Path) -> Option<String> {
    let mut file = File::open(path).ok()?;
    let mut fingerprint = Fingerprint::new();
    let mut buffer = [0_u8; 64 * 1024];

    loop {
        match file.read(&mut buffer).ok()? {
            0 => break,
            read => fingerprint.write(&buffer[..read]),
        }
    }

    Some(fingerprint.hex())
}
