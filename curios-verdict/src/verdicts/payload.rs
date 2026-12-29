//! What an invocation consults before compiling a program it has already compiled.
//!
//! **The same address-and-record split the unit family states for itself, one level up.** An address names a place — this executable's object, where each target's payload is a file — and carries no file contents, no unit and no compiler, so a source edit changes what the payload is verified against rather than where it is looked for. Who built it is the directory its object lies in, and what it was made from rides in a [`Record`] ahead of it: the entry file, every file the entry's loader read, the prefixes the entry declared, what each predecessor contained, and the digests of the payload and of the rows it is linked by.
//!
//! **Taking a payload from here is believing a whole compilation, judgment included.** The entry's certifier recheck is skipped on the strength of the record exactly as a reused unit's is, and the argument for that is [Reused payloads](../../../documentation/design/soundness/reused-payloads.md), which extends [Cached verdicts](../../../documentation/design/soundness/cached-verdicts.md) rather than restating it.
//!
//! **Two things the unit family has no counterpart for.** The entry's own header is never read through a loader — the caller parsed it before any resolution happened — so it is recorded separately, and from the text that was parsed rather than from a re-read of the path: re-reading races an edit landing between the parse and the digest, which records newer text against an older artifact, the one direction that admits stale. And a native payload is machine code, so the engine that will run it is named in its record — handed in by the caller, since the crate that can describe an engine is the one that links it — where a browser's is a module any browser runs; see [`Verdicts::payload_get`].

#[cfg(test)]
mod tests;

use {
    super::{AFTER_UNPLACED, READ_FOR_NO_PACKAGE, resolved, skipped, unserialized},
    crate::{Verdicts, opened, payload_address, replace, sweep, unchanged},
    curios_abi::ForeignStore,
    curios_common::{Qualifier, SourceName, digest},
    curios_lower::UnitSource,
    curios_package::Runs,
    curios_pipeline::Took,
    curios_surface::RootSource,
    curios_unit::recorded,
    std::{collections::BTreeSet, io, time::SystemTime},
};

/// What a payload is filed for: the executable it builds, and the entry it builds from.
///
/// One bundle rather than a parameter each, because they are one subject. The two names decide the *address* and the rest decide the *record*, which is the same split the whole scheme rests on. The engine is not among them: it is a fact about this process rather than about the program, computed once by the crate that owns the runtime and handed to [`Verdicts::payload_get`] and [`Verdicts::payload_put`] beside this.
pub struct Program<'a> {
    /// The package declaring the executable. Its name and the executable's are together the one identity in a compilation that cannot collide, which is why the address carries them instead of a path.
    pub package: &'a str,
    /// The executable, by the name its manifest row gives it.
    pub executable: &'a str,
    /// The `.crs` file the program is compiled from, by the name its package gives it: a program filed here is one a package declares.
    pub entry: &'a SourceName,
    /// The text that was parsed from it — the parsed text, never a re-read.
    pub text: &'a str,
    /// The loader the entry's own `mod` declarations resolve through, and afterwards the log of what they read.
    pub loader: &'a RootSource,
    /// The prefixes a test program schedules the tests at or under — `None` for a program, which schedules none. Part of what the payload is verified against rather than of where it is filed, so a run under another selection replaces the subject's one payload rather than filing a second.
    pub tests: Option<&'a [Qualifier]>,
}

/// What a stored payload must still be true of to be believed, and the one thing it needs beside it to be used.
///
/// **Every field is held to something.** What the compilation depended on, and the address deliberately does not carry, is compared with the invocation asking ([`agrees`], [`engine`]); what it made, the machine code and the rows, is held to its digest. Verification is all of them or nothing, and a record that cannot be read or disagrees anywhere is a miss.
///
/// `foreigns` is an *output* of the compilation rather than an input it rested on. It is here because a reused payload still has to be linked, and the rows a program's `ffi` imports are typed by cannot be recovered from the module: `Nat` and `Int` both cross as an `i64`, and `Bytes` and `Handle` share one reference type, so a re-derivation from the wasm import types would lose what a result is boxed as. Filing what the compilation already computed is the only reading that cannot disagree with itself.
#[curios_archive::archived]
struct Record {
    /// The entry file, by the name its package gives it and the digest of the text that was parsed from it ([`entered`]).
    ///
    /// Checked for equality: the asking invocation knows exactly which file it opened, so a manifest that points its executable at another file is a miss whatever the file the record names still holds.
    entry: (SourceName, String),
    /// Each file the entry's loader read, by the name its package gives it, with the digest of the text that was parsed from it, as a unit's record names its reads (`curios_unit::recorded`).
    reads: Vec<(SourceName, String)>,
    /// What each unit of the compilation contained, in fold order — the digest of the bytes its object holds.
    predecessors: Vec<String>,
    /// The prefixes the program's tests were scheduled under, spelled and in order ([`selection`]), or `None` for a program.
    tests: Option<Vec<String>>,
    /// The prefixes the entry declared a dependency on, spelled and in the order its loader holds them ([`declared`]), or `None` where it declared nothing: what decides which of its references resolve, and which a unit's address keys its own unit by, so a manifest that stops declaring a dependency the fold still holds is a miss.
    declares: Option<Vec<String>>,
    /// The engine the payload is machine code for, by its fingerprint, or `None` for a module any browser runs ([`engine`]): a payload compiled on one machine is none on another whose engine differs, which neither the compiler's identity nor any source covers.
    engine: Option<String>,
    /// The payload's own digest, so a damaged artifact is a miss here rather than a failure to deserialize at run time — or, for a flipped byte inside a function's code, machine code that runs wrong. Its segment of the payload's file is exactly the byte string a bundled executable carries and `curios_native::MachineCode::deserialize` deserializes.
    payload: String,
    /// The `ffi` rows the program imports, which is what a link types its marshalling by and holds each answer to: the standard library's that it reaches, which the host answers, and any of a package's own. Archived on their own, so that their bytes are held to a digest before they are read.
    foreigns: Vec<u8>,
    /// The digest of `foreigns`, so a damaged row is a miss rather than what a link is typed by: a `Nat` damaged into an `Int` crosses as the same `i64`, and nothing else would tell.
    rows: String,
}

impl Verdicts {
    /// The payload filed for `program` after `units`, when everything it was made from still agrees.
    ///
    /// **Decidable without deserializing anything.** The units are verified through `Verdicts::chain` — the same address and record checks the fold makes, minus the decode a payload hit has no use for — and the payload itself is bytes to hand on, not a structure to read. A stale unit is a miss by construction, since it is about to recompile into bytes no record could match.
    ///
    /// Consulting this does not enter the fold's chain: a hit means no fold runs at all, and a miss leaves the fold to place its own units.
    ///
    /// `runs` is what runs the payload: its target, which the file it is filed as names, and natively the engine, which its record names and which decides whether a payload compiled on this machine runs on another, since a payload, unlike a unit, is machine-dependent; in a browser, nothing of the machine. A unit is a judgment and travels wherever the compiler binary does; this is machine code emitted for the host's ISA — the one input neither the compiler digest nor any recorded source file covers. The crate that owns the runtime describes its engine, `curios-common`'s `Fingerprint` turns the description into a digest, and this crate records it, so nothing here names wasmtime and nothing there names `sha2`.
    pub fn payload_get(
        &self,
        program: &Program<'_>,
        units: &[UnitSource<'_>],
        runs: Runs<'_>,
    ) -> Option<(Vec<u8>, ForeignStore)> {
        let units = self.chain(units)?;

        // A file that is not framed, or a stored record that will not read back, is ignored, never a compile to fail.
        let path = self.cabinet.as_ref()?.payload(
            self.compiler()?,
            runs,
            &payload_address(program.package, program.executable),
        );
        let opened = opened(&path)?;
        let record = curios_archive::from_bytes::<Record>(opened.record()).ok()?;
        // A record is judged before its artifact is read: one for another engine, or of another compilation, is not worth reading past.
        if record.engine.as_deref() != engine(runs) || !agrees(program, &record, &units) {
            return None;
        }
        if record.rows != digest(&record.foreigns) {
            return None;
        }
        let foreigns = curios_archive::from_bytes::<ForeignStore>(&record.foreigns).ok()?;
        let bytes = opened.artifact()?;

        match record.payload == digest(&bytes) {
            true => Some((bytes, foreigns)),
            false => None,
        }
    }

    /// File `bytes` as `program`'s payload, against what the fold just filed each of `units` as.
    ///
    /// Called after the fold, which is what makes the units it took the right ones to record: each with what it was filed as in *this* compilation, whether it was reused or compiled. Best effort, exactly as a unit's write is — a payload that is not filed costs the next invocation the work it would have saved and nothing else, and why it is not is answered to the caller.
    ///
    /// **`units` is taken so this can skip a compilation one of whose units has no place, and it is the same slice [`Verdicts::payload_get`] probes with.** The probe verifies each unit through `Verdicts::chain`, which refuses any unit `Verdicts::address` declines, so no payload filed over such a unit is ever found: not a stale answer, but an object rewritten by every build and found by none. Withholding the record is free, since the compilation it came from is correct either way, and why it is withheld is answered.
    pub fn payload_put(
        &self,
        program: &Program<'_>,
        units: &[UnitSource<'_>],
        bytes: &[u8],
        foreigns: &ForeignStore,
        runs: Runs<'_>,
    ) -> io::Result<Took> {
        let Some(cabinet) = &self.cabinet else {
            return Ok(Took::Nowhere);
        };
        // Asked first, since it is why no unit has a place either: one reason is said once.
        let compiler = match self.identified(cabinet) {
            Ok(compiler) => compiler,
            Err(unidentified) => return skipped(unidentified),
        };

        // What every unit of the compilation was filed as: a payload vouches for the whole of it, so a unit with no place leaves nothing to file.
        let Some(filed) = self.filed() else {
            return skipped(AFTER_UNPLACED);
        };
        if filed.len() != units.len() {
            return skipped("the units compiled are not the ones it stands on");
        }

        // A loader that read a file for no package has nothing a record can name it by.
        let Some(reads) = recorded(&program.loader.reads()) else {
            return skipped(READ_FOR_NO_PACKAGE);
        };

        let path = cabinet.payload(
            compiler,
            runs,
            &payload_address(program.package, program.executable),
        );
        let record = curios_archive::to_bytes(foreigns).and_then(|rows| {
            curios_archive::to_bytes(&Record {
                entry: entered(program),
                reads,
                predecessors: filed,
                tests: selection(program),
                declares: declared(program),
                engine: engine(runs).map(str::to_string),
                payload: digest(bytes),
                rows: digest(&rows),
                foreigns: rows.to_vec(),
            })
        });
        let record = match record {
            Ok(record) => record,
            Err(why) => return unserialized(why),
        };
        let filed = replace(&path, &record, bytes).map_err(|error| self.unfiled(error));

        // What an interrupted filing left staged in the executable's object, swept by the filing that lands a payload there: each is a whole executable, and no other process renames it. Best effort, as the filing is.
        if let Some(object) = path.parent() {
            let _ = sweep(object, SystemTime::now());
        }

        filed.map(|()| Took::Stored)
    }
}

/// The engine `runs` names, by its fingerprint: the one a native payload is machine code for, and none for a module any browser runs.
fn engine(runs: Runs<'_>) -> Option<&str> {
    match runs {
        Runs::Native { engine } => Some(engine),
        Runs::Browser => None,
    }
}

/// Whether `record` still describes the world: each unit of the compilation is filed as what it was, the entry is the same file holding the same text, and every file its loader read still holds the text it was read as.
///
/// All of it or nothing. The files are opened last, so a record that disagrees of anything else spares the reading.
fn agrees(program: &Program<'_>, record: &Record, units: &[String]) -> bool {
    record.predecessors == units
        && record.tests == selection(program)
        && record.declares == declared(program)
        && record.entry == entered(program)
        && resolved(&program.loader.packages(), &record.reads)
            .is_some_and(|reads| unchanged(&reads, None))
}

/// The prefixes `program`'s tests are scheduled under, as a record holds them: spelled, sorted and each once, since a selection is a set and two orders of one are one program.
fn selection(program: &Program<'_>) -> Option<Vec<String>> {
    program.tests.map(|prefixes| {
        prefixes
            .iter()
            .map(Qualifier::join)
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect()
    })
}

/// The prefixes `program`'s entry declared, as a record holds them: spelled, in the order its loader holds them, as a unit's address keys them.
fn declared(program: &Program<'_>) -> Option<Vec<String>> {
    program
        .loader
        .declared()
        .map(|prefixes| prefixes.iter().map(Qualifier::join).collect())
}

/// The entry of `program` as a record spells it: by the name its package gives it, with the digest of the text that was parsed from it.
fn entered(program: &Program<'_>) -> (SourceName, String) {
    (program.entry.clone(), digest(program.text.as_bytes()))
}
