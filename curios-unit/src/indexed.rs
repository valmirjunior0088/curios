//! A unit as it is stored: its index, and the blobs the index names, each entry of a kind a member of one run of it where a filing writes it.

use {
    crate::{Certification, Verdict, rerun},
    curios_archive::Bytes,
    curios_common::{Blob, Digest, Member, Recorded},
    curios_core::{Declarations, Global, ItemRun},
    curios_elab::{HeldTrace, TraceTable, Traces},
    curios_erase::{AskedItems, AskedTable, HeldAsked},
    curios_lower::PreparedText,
    curios_surface::{Anchors, Imports},
    std::{borrow::Cow, collections::BTreeSet, rc::Rc},
};

/// A unit as it is stored: its index, which every compilation after the unit restores and which names each blob the unit stores on its own by its digest alone, and those blobs ([`Indexed::blobs`]).
///
/// **The index is a function of what was compiled**, since it names a blob by what the blob holds and never by where it is kept: a recompile files the index a whole compile files, and a record digests the index alone and so vouches for every blob it names.
pub struct Indexed {
    index: Vec<u8>,
    /// The blobs stored alone: the lowered items and the erased forms.
    alone: Vec<Blob>,
    /// The entries stored as members of runs, a kind at a time.
    kinds: Vec<Kind>,
}

impl Indexed {
    /// A unit stored as `index`, which names `alone` and every entry of `kinds` and nothing else.
    pub(crate) fn new(index: Vec<u8>, alone: Vec<Blob>, kinds: Vec<Kind>) -> Self {
        Self {
            index,
            alone,
            kinds,
        }
    }

    /// The index: what every compilation after the unit restores it from, and what a record digests.
    pub fn index(&self) -> &[u8] {
        &self.index
    }

    /// The digest of every blob the index names.
    pub fn digests(&self) -> impl Iterator<Item = &Digest> {
        self.alone
            .iter()
            .map(|blob| &blob.digest)
            .chain(self.kinds.iter().flat_map(Kind::digests))
    }

    /// The blobs the index names that `wanted` asks for: each stored alone as it is, and the entries of each kind, each once, as the members of one run of it, so a node or a name two of them hold is stored once.
    pub fn blobs(&self, wanted: impl Fn(&Digest) -> bool) -> Result<Vec<Blob>, String> {
        let mut blobs = self
            .alone
            .iter()
            .filter(|blob| wanted(&blob.digest))
            .cloned()
            .collect::<Vec<_>>();
        for kind in &self.kinds {
            blobs.extend(kind.blobs(&wanted)?);
        }

        Ok(blobs)
    }
}

/// The entries of one kind a unit names, each by its digest, as a filing writes the ones the cabinet lacks.
pub enum Kind {
    /// Entries a unit restored and holds as the blobs it found them as: written again, where the cabinet lacks them, as a run of their kind ([`rerun`]).
    Stored(Vec<Blob>),
    /// The elaborated items of `core`, at each place with its digest.
    Items {
        core: Rc<Declarations>,
        named: Vec<(usize, Digest)>,
    },
    /// Declarations' traces, each with its digest and the name it is filed under.
    Traces(Vec<(Digest, Global, HeldTrace)>),
    /// What erasing items read, each record with its digest and the name it is filed under.
    Asked(Vec<(Digest, Global, HeldAsked)>),
    /// The verdicts `certification` holds of the items of `core`, each at its item's place by the name a cabinet keeps it under.
    Verdicts {
        core: Rc<Declarations>,
        certification: Rc<Certification>,
        named: Vec<(usize, Digest)>,
    },
    /// The records and scans of a lowering's baseline half, each stored alone, by their digests.
    Lowering {
        text: Rc<PreparedText>,
        digests: Vec<Digest>,
    },
    /// The import scopes of a lowering, each body's imports and each module's offer stored alone, by their digests.
    Imports {
        text: Rc<PreparedText>,
        digests: Vec<Digest>,
    },
    /// Where a lowering's declarations lie, each source's texts stored alone, by their digests.
    Anchors {
        text: Rc<PreparedText>,
        digests: Vec<Digest>,
    },
    /// What a lowering minted, the declarations of each module stored alone, by their digests.
    Minted {
        text: Rc<PreparedText>,
        digests: Vec<Digest>,
    },
}

impl Kind {
    /// The digest of each entry, in the order the index names them.
    pub fn digests(&self) -> Box<dyn Iterator<Item = &Digest> + '_> {
        match self {
            Kind::Stored(blobs) => Box::new(blobs.iter().map(|blob| &blob.digest)),
            Kind::Items { named, .. } | Kind::Verdicts { named, .. } => {
                Box::new(named.iter().map(|(_, digest)| digest))
            }
            Kind::Traces(entries) => Box::new(entries.iter().map(|(digest, ..)| digest)),
            Kind::Asked(entries) => Box::new(entries.iter().map(|(digest, ..)| digest)),
            Kind::Lowering { digests, .. }
            | Kind::Imports { digests, .. }
            | Kind::Anchors { digests, .. }
            | Kind::Minted { digests, .. } => Box::new(digests.iter()),
        }
    }

    /// The entries `wanted` asks for, each once, as the members of one run of their kind.
    pub fn blobs(&self, wanted: &dyn Fn(&Digest) -> bool) -> Result<Vec<Blob>, String> {
        let mut seen = BTreeSet::new();
        let mut fresh = |digest: &Digest| wanted(digest) && seen.insert(*digest);
        match self {
            Kind::Stored(blobs) => {
                let wanted = blobs
                    .iter()
                    .filter(|blob| fresh(&blob.digest))
                    .cloned()
                    .collect::<Vec<_>>();
                match wanted.first().and_then(|blob| blob.member) {
                    Some(member) => rerun(member.kind, &wanted),
                    None => Ok(wanted),
                }
            }
            Kind::Items { core, named } => {
                let named = named
                    .iter()
                    .filter(|(_, digest)| fresh(digest))
                    .collect::<Vec<_>>();
                if named.is_empty() {
                    return Ok(Vec::new());
                }
                let run = ItemRun::of(named.iter().map(|(place, _)| &core.items[*place]))?;

                members(ItemRun::KIND, named.iter().map(|(_, digest)| *digest), run)
            }
            Kind::Traces(entries) => {
                let entries = entries
                    .iter()
                    .filter(|(digest, ..)| fresh(digest))
                    .collect::<Vec<_>>();
                if entries.is_empty() {
                    return Ok(Vec::new());
                }
                let run = TraceTable::run(
                    entries
                        .iter()
                        .map(|(_, name, held)| (name, &****held, held.concluded(), held.made())),
                )?;

                members(
                    TraceTable::KIND,
                    entries.iter().map(|(digest, ..)| *digest),
                    run,
                )
            }
            Kind::Asked(entries) => {
                let entries = entries
                    .iter()
                    .filter(|(digest, ..)| fresh(digest))
                    .collect::<Vec<_>>();
                if entries.is_empty() {
                    return Ok(Vec::new());
                }
                let run = AskedTable::run(
                    entries
                        .iter()
                        .map(|(_, name, held)| (name, &***held, held.made())),
                )?;

                members(
                    AskedTable::KIND,
                    entries.iter().map(|(digest, ..)| *digest),
                    run,
                )
            }
            Kind::Lowering { text, digests } => {
                let wanted = digests
                    .iter()
                    .filter(|digest| fresh(digest))
                    .collect::<BTreeSet<_>>();

                text.baseline_blobs(&|digest| wanted.contains(digest))
            }
            Kind::Imports { text, digests } => {
                let wanted = digests
                    .iter()
                    .filter(|digest| fresh(digest))
                    .collect::<BTreeSet<_>>();

                imports(text)?.blobs(&|digest| wanted.contains(digest))
            }
            Kind::Anchors { text, digests } => {
                let wanted = digests
                    .iter()
                    .filter(|digest| fresh(digest))
                    .collect::<BTreeSet<_>>();

                anchors(text)?.blobs(&|digest| wanted.contains(digest))
            }
            Kind::Minted { text, digests } => {
                let wanted = digests
                    .iter()
                    .filter(|digest| fresh(digest))
                    .collect::<BTreeSet<_>>();

                text.minted().blobs(&|digest| wanted.contains(digest))
            }
            Kind::Verdicts {
                core,
                certification,
                named,
            } => {
                let named = named
                    .iter()
                    .filter(|(_, digest)| fresh(digest))
                    .collect::<Vec<_>>();
                if named.is_empty() {
                    return Ok(Vec::new());
                }
                let verdicts = named
                    .iter()
                    .map(|(place, _)| {
                        certification
                            .verdict(&core.items.names(*place))
                            .ok_or_else(|| "an item is filed with no verdict".to_string())
                    })
                    .collect::<Result<_, _>>()?;

                members(
                    Verdict::KIND,
                    named.iter().map(|(_, digest)| *digest),
                    Verdict::run(verdicts)?,
                )
            }
        }
    }
}

/// The blobs `digests` name, in their order, as the members of the run of `kind` that `run` is.
fn members(
    kind: u8,
    digests: impl IntoIterator<Item = Digest>,
    run: Vec<u8>,
) -> Result<Vec<Blob>, String> {
    let run = Bytes::from(run);
    digests
        .into_iter()
        .enumerate()
        .map(|(index, digest)| {
            Ok(Blob {
                digest,
                bytes: run.clone(),
                member: Some(Member {
                    kind,
                    index: u32::try_from(index).map_err(|error| error.to_string())?,
                }),
            })
        })
        .collect()
}

/// What a certified unit stores of its verdicts beside its certification: the keys, and each verdict by the name a cabinet keeps it under.
pub fn verdicts_indexed<'c>(
    core: &Rc<Declarations>,
    certification: &'c Rc<Certification>,
) -> Result<(Cow<'c, [u8]>, Kind), String> {
    if let Some((table, verdicts)) = certification.recorded().as_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(verdicts.to_vec()),
        ));
    }
    let table = curios_archive::to_bytes(certification.recorded().get()?)?.to_vec();
    let named = core
        .items
        .places()
        .map(|place| {
            let keyed = core
                .items
                .names(place)
                .first()
                .and_then(|name| certification.keyed(name))
                .ok_or("an item is filed under no key")?;

            Ok((place, Verdict::name(&Digest::from_bytes(keyed.item))))
        })
        .collect::<Result<_, String>>()?;

    Ok((
        Cow::Owned(table),
        Kind::Verdicts {
            core: Rc::clone(core),
            certification: Rc::clone(certification),
            named,
        },
    ))
}

/// What a unit stores of the lowering's baseline half `text` holds: its own part and the kind of its entries, what it was restored from where it was and its own otherwise.
pub fn lowering_indexed(text: &Rc<PreparedText>) -> Result<(Cow<'_, [u8]>, Kind), String> {
    if let Some((table, entries)) = text.baseline_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(entries.to_vec()),
        ));
    }

    Ok((
        Cow::Owned(text.baseline_table()?),
        Kind::Lowering {
            text: Rc::clone(text),
            digests: text.baseline_digests()?,
        },
    ))
}

/// The import scopes `text` holds.
fn imports(text: &PreparedText) -> Result<&Imports, String> {
    text.imports_recorded().get()
}

/// What a unit stores of the import scopes `text` holds: their own part and the kind of their entries, what they were restored from where they were and their own otherwise.
pub fn imports_indexed(text: &Rc<PreparedText>) -> Result<(Cow<'_, [u8]>, Kind), String> {
    if let Some((table, entries)) = text.imports_recorded().as_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(entries.to_vec()),
        ));
    }
    let held = imports(text)?;

    Ok((
        Cow::Owned(curios_archive::to_bytes(held)?.to_vec()),
        Kind::Imports {
            text: Rc::clone(text),
            digests: held.digests()?,
        },
    ))
}

/// Where the declarations `text` lowered lie.
fn anchors(text: &PreparedText) -> Result<&Anchors, String> {
    text.anchors_recorded().get()
}

/// What a unit stores of where the declarations `text` lowered lie: its own part and the kind of its entries, what it was restored from where it was and its own otherwise.
pub fn anchors_indexed(text: &Rc<PreparedText>) -> Result<(Cow<'_, [u8]>, Kind), String> {
    if let Some((table, entries)) = text.anchors_recorded().as_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(entries.to_vec()),
        ));
    }
    let held = anchors(text)?;

    Ok((
        Cow::Owned(curios_archive::to_bytes(held)?.to_vec()),
        Kind::Anchors {
            text: Rc::clone(text),
            digests: held.digests()?,
        },
    ))
}

/// What a unit stores of what `text`'s lowering minted: its own part and the kind of its entries, what it was restored from where it was and its own otherwise.
pub fn minted_indexed(text: &Rc<PreparedText>) -> Result<(Cow<'_, [u8]>, Kind), String> {
    if let Some((table, entries)) = text.minted_recorded().as_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(entries.to_vec()),
        ));
    }
    let held = text.minted();

    Ok((
        Cow::Owned(held.table()?),
        Kind::Minted {
            text: Rc::clone(text),
            digests: held.digests()?,
        },
    ))
}

/// What a unit stores of the elaborator's traces `recorded`: their own part and the kind of their entries, what they were restored from where they were and their own otherwise, each record by the digest it is stored under, as elaboration's ([`curios_elab::TraceRecord::digest`]).
pub fn traces_indexed(recorded: &Recorded<Traces>) -> Result<(Cow<'_, [u8]>, Kind), String> {
    if let Some((table, entries)) = recorded.as_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(entries.to_vec()),
        ));
    }
    let traces = recorded.get()?;
    let table = curios_archive::to_bytes(traces)?.to_vec();
    let entries = traces
        .declarations()
        .map(|(name, held)| {
            let digest = held.digest(name)?;

            Ok((digest, *name, Rc::clone(held)))
        })
        .collect::<Result<_, String>>()?;

    Ok((Cow::Owned(table), Kind::Traces(entries)))
}

/// What erasing a unit's items read, as a unit stores it: the table archived with the unit, and each item's record an entry of erasure's kind, by the digest it is stored under. A record restored is stored again as the blob it was found as.
pub fn asked_indexed(recorded: &Recorded<AskedItems>) -> Result<(Cow<'_, [u8]>, Kind), String> {
    if let Some((table, entries)) = recorded.as_stored() {
        return Ok((
            Cow::Borrowed(table.as_slice()),
            Kind::Stored(entries.to_vec()),
        ));
    }
    let asked = recorded.get()?;
    let table = curios_archive::to_bytes(asked)?.to_vec();
    let entries = asked
        .records()
        .map(|(name, held)| {
            let digest = held.digest(name)?;

            Ok((digest, *name, Rc::clone(held)))
        })
        .collect::<Result<_, String>>()?;

    Ok((Cow::Owned(table), Kind::Asked(entries)))
}
