//! The bundled-executable tail format, shared by the `curios` bundler (which appends a program's payload, the modules answering its `foreign` declarations, and what names them) and the launcher stub (which recovers all three at startup). Defining the layout once here is what keeps the two sides in lockstep — neither crate hand-rolls the byte layout.
//!
//! **One archive, not a frame of counted segments.** The tail is a single [`Bundle`], so the payloads, the wire signatures and the export mapping are one value behind one length rather than an arithmetic both sides would have to agree on separately. rkyv is built `unaligned` for this workspace, so the archive is read where it lands: a bundled executable's tail begins wherever the launcher image happens to end, and nothing pads to move it.
//!
//! **The store travels because a `.cwasm` cannot answer for it.** The rows a program's `ffi` imports are typed by live in the compilation, not in the artifact: `Nat` and `Int` both cross as an `i64`, so re-deriving a signature from the module's import types would lose which of the two a row declares, which is what the run holds each answer to. `curios-verdict` files the store beside a payload for exactly that reason, and this carries the same value the rest of the way — to a machine that has no store, no manifest and no sources.
//!
//! **The tail is checked whole before any of it is read.** Bytecheck holds the archive's structure and the engine each payload's header, but the machine code past a header is run on trust, which is [`MachineCode::deserialize`](crate::MachineCode::deserialize)'s `unsafe`: a byte damaged after the compiler wrote it would run as code nobody compiled. So the archive's SHA-256 digest is written beside it and compared before the archive is read, and a damaged tail is a `corrupt bundle` and nothing else. One digest of the whole archive rather than one a payload, since the rows it carries are trusted too: a `Nat` damaged into an `Int` crosses as the same `i64`, and nothing else would tell. It holds against damage, not against whoever rewrites the digest with the bytes, which is the image's own provenance, as the launcher's code is.

use {
    crate::Stop,
    curios_abi::ForeignStore,
    sha2::{Digest, Sha256},
    std::collections::BTreeMap,
};

/// Magic trailing the footer, marking an image as a bundled Curios executable.
///
/// The trailing digit names the tail's format, not a compatibility surface: `curios` embeds the launcher with `include_bytes!`, so the launcher that reads a tail is always the one appended to it, and no build ever meets another's layout.
const MAGIC: &[u8; 8] = b"CRSEXEC3";

/// The archive's digest's length, SHA-256's.
const DIGEST_LEN: usize = 32;

/// The archive's length's, a little-endian `u64`.
const LEN_LEN: usize = 8;

/// Footer length: the archive's digest, its length and [`MAGIC`].
const FOOTER_LEN: usize = DIGEST_LEN + LEN_LEN + MAGIC.len();

/// One module travelling in a bundle: what it is, which declarations its exports answer, and the precompiled payload implementing them.
#[curios_archive::archived]
pub struct BundledPlugin {
    /// The package whose manifest declared the row, for a refusal to name.
    pub package: String,
    /// The row's own name, likewise.
    pub name: String,
    /// The export that answers each declaration, as `fully qualified name -> export`.
    pub answers: BTreeMap<String, String>,
    /// The module, already compiled, by `curios-cranelift` before anything is bundled; the launcher only deserializes, which is what lets a plugin travel without a backend travelling with it.
    pub payload: Vec<u8>,
}

/// Everything a bundled executable carries past its launcher image.
#[curios_archive::archived]
pub struct Bundle {
    /// The program itself, precompiled.
    pub program: Vec<u8>,
    /// The `ffi` rows it imports, with the signatures each binding's marshalling is typed by.
    pub foreigns: ForeignStore,
    /// The modules answering those rows. Empty for the overwhelming majority of programs, which declare no `foreign`.
    pub plugins: Vec<BundledPlugin>,
}

/// Append `bundle` and a `digest ++ (len: u64 LE) ++ MAGIC` footer to `image`, forming the tail [`extract_bundle`] recovers.
pub fn append_bundle(image: &mut Vec<u8>, bundle: &Bundle) {
    let archived = curios_archive::to_bytes(bundle).unwrap_or_else(|error| {
        panic!("a bundle the compiler made could not be archived: {error}")
    });

    image.extend_from_slice(&archived);
    image.extend_from_slice(&Sha256::digest(&archived));
    image.extend_from_slice(&(archived.len() as u64).to_le_bytes());
    image.extend_from_slice(MAGIC);
}

/// Recover the [`Bundle`] that [`append_bundle`] appended to `image`.
///
/// Errors if the footer is absent, carries the wrong magic, claims a length larger than the image body, holds a digest the archive does not have, or does not validate as a bundle. Validation is bytecheck's, which is what makes reading bytes off a file on disk sound rather than a reinterpretation of whatever is there.
pub fn extract_bundle(image: &[u8]) -> Result<Bundle, Stop> {
    let unbundled = || Stop::of("not a bundle", "this executable holds no Curios payload");
    if image.len() < FOOTER_LEN {
        return Err(unbundled());
    }

    let (body, footer) = image.split_at(image.len() - FOOTER_LEN);
    let (digest, rest) = footer.split_at(DIGEST_LEN);
    let (len_bytes, magic) = rest.split_at(LEN_LEN);

    if magic != MAGIC {
        return Err(unbundled());
    }

    let len = u64::from_le_bytes(
        len_bytes
            .try_into()
            .expect("a footer's length is the eight bytes past its digest"),
    ) as usize;

    if len > body.len() {
        return Err(Stop::of(
            "corrupt bundle",
            "this executable states a payload longer than itself",
        ));
    }

    let archived = &body[body.len() - len..];
    if Sha256::digest(archived).as_slice() != digest {
        return Err(Stop::of(
            "corrupt bundle",
            "this executable's payload is not what it was written with",
        ));
    }

    curios_archive::from_bytes::<Bundle>(archived)
        .map_err(|error| Stop::of("corrupt bundle", error))
}
