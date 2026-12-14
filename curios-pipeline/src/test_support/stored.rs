//! What a unit stores, which the suites comparing two stored units and the bench's measurements of one both read: each of its halves as it is stored, a unit stored and restored, the filings a cabinet would offer as candidates, held in memory, and what two units are stored apart in.

use {
    crate::complete_records,
    curios_common::{Blob, Candidates, Digest, Facet, candidate_prefix},
    curios_core::{Global, Sharing},
    curios_elab::{TraceTable, Traces},
    curios_erase::{AskedItems, AskedTable},
    curios_module::PreparedText,
    curios_unit::{Pack, Unit, packed},
    std::{cell::RefCell, collections::BTreeMap, rc::Rc},
};

/// What a unit stores of the lowering's baseline half `text` holds: its own part, then each record and scan, each stored alone.
pub fn lowering_stored(text: &PreparedText) -> Vec<u8> {
    let mut bytes = text.baseline_table().expect("a baseline half serializes");
    for blob in text
        .baseline_blobs(&|_| true)
        .expect("a baseline half serializes")
    {
        bytes.extend_from_slice(blob.bytes.as_slice());
    }

    bytes
}

/// What a unit stores of `traces`: the rest of them, then each declaration's trace, all in one run.
pub fn traces_stored(traces: &Traces) -> Vec<u8> {
    let mut bytes = curios_archive::to_bytes(traces)
        .expect("a unit's traces serialize")
        .to_vec();
    bytes.extend(
        TraceTable::run(
            traces
                .declarations()
                .map(|(name, held)| (name, &****held, held.concluded(), held.made())),
        )
        .expect("a unit's traces serialize"),
    );

    bytes
}

/// What a unit stores of `asked`, what erasing its items read: the rest of it, then each item's record, all in one run.
pub fn asked_stored(asked: &AskedItems) -> Vec<u8> {
    let mut bytes = curios_archive::to_bytes(asked)
        .expect("what erasing a unit read serializes")
        .to_vec();
    bytes.extend(
        AskedTable::run(
            asked
                .records()
                .map(|(name, held)| (name, &***held, held.made())),
        )
        .expect("what erasing a unit read serializes"),
    );

    bytes
}

/// `unit` stored and restored, the blobs its index names found in one pack of their own, as a cabinet keeps them beside an object's unit file.
pub fn restored(unit: &Unit) -> Unit {
    let stored = unit.stored().expect("a unit serializes");
    let blobs = stored.blobs(|_| true).expect("a unit's blobs serialize");
    let pack =
        Pack::read(curios_archive::Bytes::from(packed(&blobs))).expect("a unit's blobs pack");

    Unit::restored(stored.index(), |digest| pack.get(digest)).expect("a stored unit restores")
}

/// What a cabinet holds of the units filed into it, by name, and the name of every blob a compile read out of it: a cabinet's candidates, held in memory.
#[derive(Default)]
pub struct Filings {
    blobs: BTreeMap<Digest, Blob>,
    read: RefCell<Vec<Digest>>,
}

impl Filings {
    /// File `unit`: every blob it names, each once, its records completed as a cabinet's filing completes them.
    pub fn file(&mut self, unit: &Unit) {
        complete_records(unit);
        let stored = unit.stored().expect("a unit serializes");
        for blob in stored.blobs(|_| true).expect("a unit's blobs are made") {
            self.blobs.entry(blob.digest).or_insert(blob);
        }
    }

    /// The name of every blob a compile read out of them, in the order it was read.
    pub fn read(&self) -> Vec<Digest> {
        self.read.borrow().clone()
    }
}

impl Candidates for Filings {
    fn candidates(&self, facet: Facet, input: &Digest) -> Vec<Blob> {
        let prefix = candidate_prefix(facet, input);
        self.blobs
            .values()
            .filter(|blob| blob.digest.as_bytes().starts_with(&prefix))
            .cloned()
            .collect()
    }

    fn blob(&self, digest: &Digest) -> Option<Blob> {
        self.read.borrow_mut().push(*digest);
        self.blobs.get(digest).cloned()
    }
}

/// What two units are stored apart in ([`stored_apart`]).
pub struct StoredApart {
    /// The parts the two store differently, each by what it is.
    pub parts: Vec<&'static str>,
    /// The declarations whose records, what each asked and concluded, the two name apart, and those only one of them holds a record of.
    pub records: Vec<Global>,
}

/// What `incremental` is filed otherwise than `whole` in, and nothing where the two are filed as one unit: each with its records completed as a filing completes them ([`complete_records`]), the same index, which names each blob by its digest.
///
/// A unit is stored with its elaborated module consed up to spelling under no position ([`Unit::stored`]), so what is left to differ is what the two compilations concluded.
pub fn stored_apart(whole: &Unit, incremental: &Unit) -> Option<StoredApart> {
    complete_records(whole);
    complete_records(incremental);
    let stored = |unit: &Unit| unit.stored().expect("a unit serializes").index().to_vec();
    if stored(whole) == stored(incremental) {
        return None;
    }

    let consed = |unit: &Unit| {
        curios_archive::to_bytes(&unit.core().shared(&Sharing::new())).expect("a module serializes")
    };
    let judgments = |unit: &Unit| {
        unit.certification()
            .records()
            .map(|(name, record)| record.digest(name).ok())
            .collect::<Vec<_>>()
    };
    let baseline =
        |unit: &Unit| lowering_stored(unit.text().expect("a program's unit holds its lowering"));
    let text = |unit: &Unit| {
        curios_archive::to_bytes(unit.text().expect("a program's unit holds its lowering"))
            .expect("a lowering serializes")
            .to_vec()
    };
    let forms = |unit: &Unit| {
        curios_archive::to_bytes(unit.erased())
            .expect("the erased forms serialize")
            .to_vec()
    };
    let erasures = |unit: &Unit| {
        asked_stored(
            unit.erased()
                .recorded()
                .get()
                .expect("what erasing a unit read restores"),
        )
    };
    let reads = |unit: &Unit| {
        let recorded = unit.certification().recorded();
        curios_archive::to_bytes(recorded.get().expect("what judging a unit read restores"))
            .expect("what judging a unit read serializes")
            .to_vec()
    };
    let items = |unit: &Unit| {
        unit.text()
            .expect("a program's unit holds its lowering")
            .items_blobs()
            .expect("the lowered items serialize")
            .iter()
            .map(|blob| blob.digest)
            .collect::<Vec<_>>()
    };
    let anchors = |unit: &Unit| {
        curios_archive::to_bytes(unit.anchors())
            .expect("the anchors serialize")
            .to_vec()
    };
    let imports = |unit: &Unit| {
        curios_archive::to_bytes(
            unit.text()
                .expect("a program's unit holds its lowering")
                .imports(),
        )
        .expect("the imports serialize")
        .to_vec()
    };
    let minted = |unit: &Unit| {
        Rc::clone(
            unit.text()
                .expect("a program's unit holds its lowering")
                .minted(),
        )
    };
    let lints = |unit: &Unit| {
        unit.lints()
            .iter()
            .map(|lint| format!("{lint:?}"))
            .collect::<Vec<_>>()
    };
    let parts = [
        (
            "the text's baseline half",
            baseline(whole) == baseline(incremental),
        ),
        (
            "what its declarations asked",
            traces_stored(whole.traces()) == traces_stored(incremental.traces()),
        ),
        (
            "what its erasures asked",
            erasures(whole) == erasures(incremental),
        ),
        ("the text stage's part", text(whole) == text(incremental)),
        (
            "the elaborated module",
            consed(whole)[..] == consed(incremental)[..],
        ),
        ("the erased forms", forms(whole) == forms(incremental)),
        (
            "the certifier's record",
            whole.certification() == incremental.certification(),
        ),
        (
            "the names of the certifier's records",
            judgments(whole) == judgments(incremental),
        ),
        (
            "what its judgments read",
            reads(whole) == reads(incremental),
        ),
        ("its lowered items", items(whole) == items(incremental)),
        ("its anchors", anchors(whole) == anchors(incremental)),
        ("its imports", imports(whole) == imports(incremental)),
        (
            "what its lowering minted",
            minted(whole) == minted(incremental),
        ),
        ("its lints", lints(whole) == lints(incremental)),
    ];
    let named = |unit: &Unit| {
        unit.traces()
            .declarations()
            .map(|(name, held)| (*name, held.digest(name).ok()))
            .collect::<BTreeMap<_, _>>()
    };
    let (ours, theirs) = (named(whole), named(incremental));
    let records = ours
        .iter()
        .filter(|(name, digest)| theirs.get(*name) != Some(*digest))
        .map(|(name, _)| *name)
        .chain(
            theirs
                .keys()
                .filter(|name| !ours.contains_key(*name))
                .copied(),
        )
        .collect();

    Some(StoredApart {
        parts: parts
            .into_iter()
            .filter(|(_, alike)| !alike)
            .map(|(part, _)| part)
            .collect(),
        records,
    })
}
