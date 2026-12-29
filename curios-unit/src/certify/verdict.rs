//! What the certifier concluded of an item, named by the item and all it reaches: what a walk leaves for a later one, a cabinet's or one run beside it, to take.
//!
//! **Nothing is said of what was read.** A verdict is found under one digest, its item's key ([`Keys`](super::Keys)), and says no more than what was concluded under it. Where anything the item reaches moved, the item has another key, and this verdict is not found.

use {
    curios_common::Digest,
    curios_core::{Applications, Polarity, Totality, Variance},
};

/// What the certifier concluded of one item: whoever takes it holds the key it was reached under to the key of the item in hand, whole ([`Verdict::under`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Verdict {
    /// The key of the item judged.
    pub key: [u8; 32],
    /// Whether judging the item withdrew a refused arm, one no reduction takes.
    pub withdrew: bool,
    /// What was concluded of each name the item declares, in the order it declares them.
    pub concluded: Vec<Concluded>,
}

/// What the certifier concluded of one name.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Concluded {
    /// `Unfounded` where its item's recursion does not descend, and otherwise closed over what it rests on ([`curios_core::Definition::closed_over`]).
    pub totality: Totality,
    /// How it applies its parameters ([`Applications`]).
    pub applications: Applications,
    /// The polarity and the variance vector of the registry entry it is the former of, where it is a former.
    pub vectors: Option<(Vec<Polarity>, Vec<Variance>)>,
}

/// Verdicts as a run of the cabinet holds them, each a member of it.
#[curios_archive::archived]
struct VerdictRun {
    verdicts: Vec<Verdict>,
}

impl Verdict {
    /// The kind a pack's entry names for a member of a run of verdicts ([`curios_common::Member`]).
    pub const KIND: u8 = 3;

    /// What was concluded of an item under `key`.
    pub fn new(key: &Digest, withdrew: bool, concluded: Vec<Concluded>) -> Self {
        Self {
            key: *key.as_bytes(),
            withdrew,
            concluded,
        }
    }

    /// Whether it was reached under `key`, held to the whole of it.
    pub fn under(&self, key: &Digest) -> bool {
        self.key == *key.as_bytes()
    }

    /// What a cabinet names the verdict reached under `key` by.
    pub fn name(key: &Digest) -> Digest {
        let mut bytes = b"judgment".to_vec();
        bytes.extend_from_slice(key.as_bytes());

        Digest::of(&bytes)
    }

    /// The bytes of a run of `verdicts`, in their order.
    pub fn run(verdicts: Vec<Verdict>) -> Result<Vec<u8>, String> {
        curios_archive::to_bytes(&VerdictRun { verdicts }).map(|bytes| bytes.to_vec())
    }

    /// The verdicts of the run `bytes` holds. `Err` is bytes that hold none.
    pub fn read(bytes: &[u8]) -> Result<Vec<Verdict>, String> {
        curios_archive::from_bytes::<VerdictRun>(bytes).map(|run| run.verdicts)
    }

    /// The verdict the run `bytes` holds as its member `member`, nothing else of the run restored.
    pub fn member(bytes: &[u8], member: u32) -> Result<Verdict, String> {
        let run = curios_archive::access::<ArchivedVerdictRun>(bytes)?;
        let verdict = usize::try_from(member)
            .ok()
            .and_then(|member| run.verdicts.get(member))
            .ok_or_else(|| format!("a run of verdicts holds no member {member}"))?;

        curios_archive::deserialize::<Verdict>(verdict)
    }
}
