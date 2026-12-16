//! Reading a free-monoid value for the folds that take it apart: the pieces of a window over a value measured whole, the runs a closed value spells, and one generator read out of a run or into one.
//!
//! **Two readers here stay one per carrier, for reasons that are not drift.** [`bytes_piece`] and [`list_piece`] differ in what they need from outside the value: [`bytes_piece`] needs nothing, while a `List`'s element type is a *term* [`FreeMonoid`] does not carry, and every narrowed piece has to restate it.

use {
    super::as_index,
    crate::{Build, Cost, FreeMonoid, Intrinsic, Piece, ReduceError, Reducer, Subterm, Term},
    curios_num::Binary,
};

/// One piece of a located `Bytes` window, as a value.
///
/// Every segment the carrier's own spine walk admits is a literal run, so a narrowed edge is narrowed *here* — `Binary::slice` is an O(1) window into the same payload — rather than rebuilt as a `BytesSlice` node for the next pass to fold into exactly this. Same value, same operation, one round trip earlier, and the window arm then constructs no bounded node at all.
pub fn bytes_piece(piece: Piece<'_>) -> Term {
    match piece {
        Piece::Whole(operand) => operand.clone(),
        Piece::Part(operand, lo, hi) => match &**operand {
            Subterm::Intrinsic(Intrinsic::Bytes(run)) => {
                let narrowed = run
                    .slice(lo, hi)
                    .expect("a window's piece lies inside the run it was located in");

                Term::intrinsic(Intrinsic::Bytes(narrowed))
            }
            _ => unreachable!("a located window's segments are literal runs"),
        },
    }
}

/// The literal runs a reduced `Bytes` value spells, left to right: the value itself where it is one run, and each operand of a concatenation of runs, which [`crate::FUSION_CAP`] leaves standing rather than recopying. `None` where any operand is not a literal run.
pub fn bytes_runs(value: &Term) -> Option<Vec<Binary>> {
    // Answered before the window, which locates no piece in an empty run.
    if let Subterm::Intrinsic(Intrinsic::Bytes(run)) = &**value {
        return Some(vec![run.clone()]);
    }

    let measure = FreeMonoid::Bytes.measure(value)?;
    let pieces = FreeMonoid::Bytes.measured_window(value, 0, measure)?.ok()?;

    Some(
        pieces
            .into_iter()
            .map(|piece| match &*bytes_piece(piece) {
                Subterm::Intrinsic(Intrinsic::Bytes(run)) => run.clone(),
                _ => unreachable!("a located window's segments are literal runs"),
            })
            .collect(),
    )
}

/// One run holding `runs` in order, charged before it is built: twice the fused payload, per the price list's last paragraph, because `Binary::concat` fills a `Vec<u8>` and then converts it into an `Arc<[u8]>`, which allocates a second buffer of the same length. The operation costs two payloads even though one survives.
pub fn bytes_fused(reducer: &mut impl Reducer, runs: &[&Binary]) -> Result<Binary, ReduceError> {
    let bytes = runs
        .iter()
        .map(|run| run.len() as u64)
        .fold(0u64, u64::saturating_add);
    reducer.spend(Cost::packed_bytes(bytes).saturating_mul(2))?;

    Ok(Binary::concat(runs.iter().copied()))
}

/// The generator a located index names, read straight out of the literal run holding it: a `Byte`, read here and nowhere else.
pub fn element_of_run(run: &Binary, local: usize) -> Option<Subterm> {
    run.byte(local)
        .map(|byte| Subterm::Intrinsic(Intrinsic::Byte(byte)))
}

/// One generator, read out of the term an element reduced to.
///
/// The other direction of [`element_of_run`]'s seam. Naming the generator separates the two steps the append arm needs kept apart, because the budget is charged between them: the read decides whether there is work to do, and the charge has to precede the copy that does it.
pub enum Generator {
    Byte(u8),
}

impl Generator {
    /// The generator a reduced element names, or `None` where it is no literal byte.
    pub fn read(element: &Subterm) -> Option<Self> {
        match element {
            Subterm::Intrinsic(Intrinsic::Byte(byte)) => Some(Self::Byte(*byte)),
            _ => None,
        }
    }

    /// The run with this generator appended.
    pub fn appended_to(self, run: &Binary) -> Binary {
        match self {
            Self::Byte(byte) => run.append_byte(byte),
        }
    }

    /// `count` copies of this generator, as a run of its own: the fill partner of [`Generator::appended_to`], beside it because both directions of the seam belong in one place.
    pub fn replicated(self, count: usize) -> Binary {
        match self {
            Self::Byte(byte) => Binary::replicate(byte, count),
        }
    }
}

impl FreeMonoid {
    /// The single generator of a value whose measure is exactly one, or `None` for anything else.
    ///
    /// **Why this rather than an inner `get`.** A located one-operand window gives `get(v, i) = get(w, 0)`, and rebuilding that inner read would need a proof that `0 < len(w)` — a proposition the caller's own bound does not state, and one a reducer may not construct: [`crate::Intrinsic::signature`]'s module documentation records that a reducer emitting proofs is the defect the bound fields exist to remove. Reading the generator out of the two shapes a one-element value takes needs no proof at all, and declining every other shape costs reductions and never an answer.
    ///
    /// Lives here rather than beside the carrier's other readers because reading a generator *out* is this module's seam ([`element_of_run`]), which is reduction's rather than the term representation's.
    pub(super) fn single_generator(self, operand: &Term) -> Option<Term> {
        match (self, &**operand) {
            (FreeMonoid::Bytes, Subterm::Intrinsic(Intrinsic::Bytes(run))) if run.len() == 1 => {
                element_of_run(run, 0).map(Term::from)
            }
            (
                FreeMonoid::Bytes,
                Subterm::Intrinsic(Intrinsic::BytesAppend {
                    bytes: base,
                    element,
                }),
            ) => match &**base {
                Subterm::Intrinsic(Intrinsic::Bytes(run)) if run.is_empty() => {
                    Some(element.clone())
                }
                _ => None,
            },
            (
                FreeMonoid::List,
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }),
            ) => match elems.as_slice() {
                [only] => Some(only.clone()),
                _ => None,
            },
            (
                FreeMonoid::List,
                Subterm::Intrinsic(Intrinsic::ListAppend {
                    element: _,
                    list: base,
                    item,
                }),
            ) => match &**base {
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }) if elems.is_empty() => Some(item.clone()),
                _ => None,
            },
            _ => None,
        }
    }
}

/// What a window over a value measured whole came to: the pieces whose concatenation *is* it, or past the end. A window past the end is past the domain its bound states, so the caller leaves its read stuck.
pub enum Windowed {
    Parts(Vec<Term>),
    Past,
}

impl FreeMonoid {
    /// The window of `count` generators at `start` over a value measured whole, each a number — or `None` where the value is not, or either is not, which is where the caller falls through to its own steps on the value's front.
    ///
    /// Closed computation: every operand is a literal run, so the window is placed by counting. An operand it covers whole is handed back untouched and shares its payload; only the two at the edges are narrowed, and everything outside the window is dropped without being read. A narrowed edge is narrowed *here* rather than rebuilt as a bounded node for the next pass to fold into exactly this.
    ///
    /// `piece` is the one thing the carrier does not itself hold: a narrowed piece must restate a `List`'s element type.
    pub(super) fn window(
        self,
        reducer: &mut impl Reducer,
        value: &Term,
        start: &Term,
        count: &Term,
        piece: impl Fn(Piece<'_>) -> Term,
    ) -> Result<Option<Windowed>, ReduceError> {
        let (Some(start), Some(count)) = (as_index(start), as_index(count)) else {
            return Ok(None);
        };

        Ok(match self.measured_window(value, start, count) {
            Some(Ok(pieces)) => {
                let parts = pieces.into_iter().map(piece).collect::<Vec<Term>>();
                reducer.spend(Cost::collection(parts.len() as u64))?;

                Some(Windowed::Parts(parts))
            }
            Some(Err(_)) => Some(Windowed::Past),
            None => None,
        })
    }
}

/// [`bytes_piece`] over the element carrier, restoring the element type every `List` value carries.
pub fn list_piece(element: &Term, piece: Piece<'_>) -> Term {
    match piece {
        Piece::Whole(operand) => operand.clone(),
        Piece::Part(operand, lo, hi) => match &**operand {
            Subterm::Intrinsic(Intrinsic::List { element: _, items }) => {
                Term::intrinsic(Intrinsic::List {
                    element: element.clone(),
                    items: items[lo..hi].to_vec().into(),
                })
            }
            _ => unreachable!("a located window's segments are literal runs"),
        },
    }
}
