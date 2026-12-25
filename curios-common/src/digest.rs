//! SHA-256 as the workspace's one content digest: the hex digest of some bytes, the [`Digest`] a cabinet names a [`Blob`] by, and a [`Hasher`] that finishes into one.
//!
//! Every digest a record is checked against, every cabinet key and every tree hash is spelled through here, and every part of a key is framed the one way [`Fingerprint::feed`] states — so no crate above this one calls the algorithm, and no two keys can disagree about how their parts are separated. The one other caller is beside it rather than above: `curios-native` checks a bundled executable's tail against its digest itself, since the launcher takes nothing of the compiler's. One names it: a page's integrity attribute opens with `sha256-` (`curios-browser`), so a digest of another algorithm changes it too.

#[cfg(test)]
mod tests;

use {
    curios_archive::Bytes,
    sha2::Sha256,
    std::{
        fmt,
        hash::Hasher,
        io,
        path::{Path, PathBuf},
    },
};

/// The digest of `bytes`, for a caller checking one thing against a record of it.
///
/// Deliberately not `curios-package`'s `TreeHash`: that answers what a delivered tree *is*, and carries a scheme prefix because it is written into manifests and compared across machines. This answers whether some bytes are the bytes something was made from, is never published, and would be a lie in the other's spelling.
pub fn digest(bytes: &[u8]) -> String {
    let mut fingerprint = Fingerprint::new();
    fingerprint.write(bytes);

    fingerprint.hex()
}

/// The [`digest`] of everything `part` reads, a buffer at a time, for bytes a reader holds rather than a slice in hand.
pub fn digest_from(mut part: impl io::Read) -> io::Result<String> {
    let mut unframed = Unframed(Fingerprint::new());
    io::copy(&mut part, &mut unframed)?;

    Ok(unframed.0.hex())
}

/// A fingerprint written as a stream, each write unframed as [`digest`] writes its bytes, for `io::copy` to feed ([`digest_from`]).
struct Unframed(Fingerprint);

impl io::Write for Unframed {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        Hasher::write(&mut self.0, bytes);

        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// The first of `files`, each beside the digest of what it held when something was made from it, that no longer holds that; `None` where each still does, so what was made stands.
///
/// `held` answers the digest of what a file holds now, and nothing for one that cannot be read: a file that has since vanished is a change like any other.
pub fn first_changed(
    files: &[(PathBuf, String)],
    held: impl Fn(&Path) -> Option<String>,
) -> Option<&Path> {
    files
        .iter()
        .find(|(path, recorded)| held(path).as_ref() != Some(recorded))
        .map(|(path, _)| path.as_path())
}

/// The digest of some bytes as its thirty-two bytes, for a caller that keeps many and compares them: what [`digest`] spells in hex, and what a cabinet names a blob by.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Digest([u8; Digest::LENGTH]);

impl Digest {
    /// How many bytes a digest is.
    pub const LENGTH: usize = 32;

    /// The digest of `bytes`.
    pub fn of(bytes: &[u8]) -> Self {
        Self(<Sha256 as sha2::Digest>::digest(bytes).into())
    }

    /// The digest whose thirty-two bytes are `bytes`, as a table that keeps digests spells them.
    pub fn from_bytes(bytes: [u8; Self::LENGTH]) -> Self {
        Self(bytes)
    }

    /// The thirty-two bytes of this digest.
    pub fn as_bytes(&self) -> &[u8; Self::LENGTH] {
        &self.0
    }

    /// This digest in the hex [`digest`] spells it in.
    pub fn hex(&self) -> String {
        self.0.iter().map(|byte| format!("{byte:02x}")).collect()
    }

    /// The digest `hex` spells, as [`Digest::hex`] does: `None` for text that spells none.
    pub fn from_hex(hex: &str) -> Option<Self> {
        let mut bytes = [0; Self::LENGTH];
        if hex.len() != 2 * bytes.len() {
            return None;
        }
        let digit = |written: u8| char::from(written).to_digit(16);
        for (byte, pair) in bytes.iter_mut().zip(hex.as_bytes().chunks(2)) {
            *byte = u8::try_from(16 * digit(pair[0])? + digit(pair[1])?).ok()?;
        }

        Some(Self(bytes))
    }
}

impl fmt::Debug for Digest {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", &self.hex()[..12])
    }
}

/// A value as a cabinet keeps it, beside the digest it is found by: the bytes it was stored as, or the bytes of several values stored together with which of them it is. A value restored from a cabinet keeps the blob it was read from, so storing it again digests nothing.
#[derive(Debug, Clone)]
pub struct Blob {
    pub digest: Digest,
    pub bytes: Bytes,
    /// Which of the values `bytes` holds together this one is: `None` where they hold it alone.
    pub member: Option<Member>,
}

/// Which of the values a run holds together a blob is, and what kind of run it is: what says how the run is read, by whoever merges it with another of its kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Member {
    pub kind: u8,
    pub index: u32,
}

impl Blob {
    /// `bytes` as a blob holding one value alone, digested now.
    pub fn of(bytes: impl Into<Bytes>) -> Self {
        let bytes = bytes.into();

        Self {
            digest: Digest::of(bytes.as_slice()),
            bytes,
            member: None,
        }
    }
}

/// A [`Hasher`] that finishes into a digest, for a key part whose producer speaks `std::hash` and whose consumer speaks SHA-256.
///
/// One part of the payload address is not a string anybody here can build: the engine compatibility stamp, which only `curios-cranelift` can describe and which it hands over by *writing into* a hasher rather than by returning a digest — keeping `sha2` out of that crate and `wasmtime` out of the one that assembles the address. This is the adapter between the two vocabularies, and it lives beside [`digest`] because what it produces is one.
///
/// [`Hasher::finish`] is not how a value is taken out of this. It has to exist, and a `u64` is not what a cabinet key is spelled in, so it answers with the leading eight bytes of the digest so far and [`Fingerprint::hex`] is what a caller uses. Nothing in `std::hash` calls `finish` on the caller's behalf — `Hash::hash` only ever writes — so the narrow answer is never the one that reaches a key.
pub struct Fingerprint(Sha256);

impl Fingerprint {
    /// How many bytes of a part read from a reader are held at once ([`Fingerprint::fed_from`]).
    const READ: usize = 64 * 1024;

    /// A fingerprint with nothing folded into it yet.
    pub fn new() -> Self {
        Self(Sha256::default())
    }

    /// One length-framed part of a key: the part's byte length as a little-endian `u64`, then its bytes.
    ///
    /// The frame is what keeps two sequences of parts from sharing a spelling — `ab` then `c` and `a` then `bc` feed identical bytes without it, and two different keys would collide. Every cabinet key and the tree hash frame their parts this way, and this is the one place the frame is spelled.
    pub fn feed(&mut self, part: impl AsRef<[u8]>) {
        let part = part.as_ref();

        sha2::Digest::update(&mut self.0, (part.len() as u64).to_le_bytes());
        sha2::Digest::update(&mut self.0, part);
    }

    /// [`Fingerprint::feed`] for a part read from `part`, whose `length` in bytes its caller states: the same frame, the length and then the bytes, with no more of the part held at once than one buffer of it.
    ///
    /// The frame is written before the first byte is read, so a part that ends short of `length` or runs past it has spent the fingerprint: this takes it, and hands it back only where the part was what its caller stated ([`Unfed`]).
    pub fn fed_from(mut self, length: u64, mut part: impl io::Read) -> Result<Self, Unfed> {
        sha2::Digest::update(&mut self.0, length.to_le_bytes());

        let mut buffer = vec![0; Self::READ];
        let mut owed = length;
        loop {
            let read = match part.read(&mut buffer) {
                Ok(0) => break,
                Ok(read) => read,
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                Err(error) => return Err(Unfed::Unread(error)),
            };
            owed = owed.checked_sub(read as u64).ok_or(Unfed::Misframed)?;
            sha2::Digest::update(&mut self.0, &buffer[..read]);
        }

        match owed {
            0 => Ok(self),
            _ => Err(Unfed::Misframed),
        }
    }

    /// Everything written so far, as the hex digest a key part is spelled in.
    pub fn hex(self) -> String {
        Digest(sha2::Digest::finalize(self.0).into()).hex()
    }
}

impl Default for Fingerprint {
    fn default() -> Self {
        Self::new()
    }
}

/// The thirty-two bytes of a part's digest as [`digest`] spells it: `None` within where there is no such part, and `None` where the text spells no digest, which is one nothing can be compared with.
pub fn part_bytes(digest: Option<&str>) -> Option<Option<[u8; Digest::LENGTH]>> {
    match digest {
        Some(hex) => Digest::from_hex(hex).map(|digest| Some(*digest.as_bytes())),
        None => Some(None),
    }
}

/// Why a part read from a reader was not fed ([`Fingerprint::fed_from`]).
#[derive(Debug)]
pub enum Unfed {
    /// The reader failed, with what it said.
    Unread(io::Error),
    /// The part ended short of the length its caller stated, or ran past it.
    Misframed,
}

impl Hasher for Fingerprint {
    fn write(&mut self, bytes: &[u8]) {
        sha2::Digest::update(&mut self.0, bytes);
    }

    fn finish(&self) -> u64 {
        let digest = sha2::Digest::finalize(self.0.clone());

        u64::from_le_bytes(digest[..8].try_into().expect("a digest is 32 bytes wide"))
    }
}
