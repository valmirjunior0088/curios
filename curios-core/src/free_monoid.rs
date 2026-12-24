//! The free-monoid destructors. `Nat`, `Bytes`, and `List` are the native intrinsics that are free monoids on their generators (the unary unit, bytes, elements). Their structural eliminator (`Cases::FreeMonoid`) reduces by a one-step decode — peel the empty identity or a single leading generator off the scrutinee — and that decode is `uncons`; the eliminator's step, in `curios-analysis`'s weak-head loop and in the closed machine, consumes the `Layer` it returns and never inspects the carrier's representation again. The eliminator-side analogue of `spine::peel_intrinsic`: a new free-monoid carrier is one `FreeMonoid` variant and its `uncons` arm.
//!
//! For `Bytes` and `List`, the same front decode also feeds the operation level: `Bytes/get`/`Bytes/slice` and `List/get`/`List/slice` peel one generator at a time via `peel_first_atom`/`peel_first_elem`. Every one of them reads the value through one traversal ([`Reading`]); `Bytes` reflects the peeled head two ways — a `Byte` for the eliminator, a one-byte `Bytes` chunk for the operations — while `List`'s head is the element term for both.
//!
//! Beside the destructors, this module owns the free monoid's *product*, its *measure* and its *front*, because all three are walks over the same spine. [`normalize_concat`] is the product: it reads away the empty operands a concatenation's definition on its first operand does and fuses literal operands up to [`FUSION_CAP`], past which a value keeps its `Concat` node rather than being recopied into a longer run. The measure is how many generators a value read whole carries, folded off the spine and counted once for each node of it ([`Lengths`]): `get` and `slice` locate a window through [`FreeMonoid::measured_window`], which enters only the operands an edge falls in, while `len` goes through [`FreeMonoid::measure`], which answers for strictly more values because a length can be known where a generator cannot. The front is the generators a value opens with ([`Sequence::counted`], [`Sequence::items`], [`fronts`]): a concatenation is read as `x1 ++ (x2 ++ …)`, its generators those of `x1` and, where `x1` is read to its end, of what follows it, which is the definition's two equations, `[] ++ b` is `b` and `[h, ..t] ++ b` is `[h, ..(t ++ b)]`, and nothing a law of the monoid adds. None takes a [`crate::Reducer`]: measuring or reading cannot re-enter reduction, and that is enforced by the signatures rather than asserted in a comment. [`fronts`] alone is handed what to pay with: a measure enters a part once, and two values read together are read a generator at a time.
//!
//! **No law of the free monoid is read here.** Associativity, the right unit and a length's sum over a concatenation are lemmas of `/std`'s `List` and `Bytes` subjects, proved by induction from the equations these readers compute, and a reader that took one would hold two values one that no step of a definition does.

use {
    super::{Build, Cost, Intrinsic, ListItems, Nat, Subterm, Term},
    curios_algebra::{Concatenated, Joining, Span, holding, join, locate},
    curios_common::recurse,
    curios_num::{Binary, Natural},
    std::{
        collections::{HashMap, HashSet},
        mem, slice,
    },
};

/// The one-step decode of a free-monoid scrutinee — a carrier's signature functor made concrete. `Empty` is the identity form (`0x[]`, `[]`, `0`); `Cons` peels a generator: its `head` is the payload reflected into the element type — a `Byte` for `Bytes`, the element term itself for `List`, and `None` for `Nat`, whose unary successor carries no payload — over the symbolic tail the cons arm binds; `Stuck` is a scrutinee exposing neither form (a variable, a non-cons symbolic concatenation), where the eliminator rebuilds.
pub enum Layer {
    Empty,
    Cons { head: Option<Term>, tail: Term },
    Stuck(Subterm),
}

/// A native intrinsic that is the free monoid on a generator set, named by its generator: `Unary` is `Nat` on the unit, `Bytes` is `Bytes` on its bytes, `List` is `List` on its elements. A closed set — the value-level twin of the `Carrier` the eliminator already carries. `uncons` is the only seam the structural eliminator needs; the step around it is carrier-generic.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum FreeMonoid {
    /// The free monoid on one payload-less generator: the unary naturals. `succ` peels to its predecessor with no head.
    Unary,
    /// The free monoid on bytes. Its generator is a byte, reflected back into the eliminator as a `Byte`.
    Bytes,
    /// The free monoid on its elements. Its generator is the element term itself.
    List,
}

impl FreeMonoid {
    /// Decode one constructor layer off an already-reduced scrutinee — the values live as `Subterm`s, so the carrier is the only thing dispatched on.
    pub fn uncons(self, scrutinee: Subterm) -> Layer {
        match self {
            FreeMonoid::Unary => Self::uncons_unary(scrutinee),
            FreeMonoid::Bytes | FreeMonoid::List => Self::uncons_sequence(scrutinee),
        }
    }

    fn uncons_unary(scrutinee: Subterm) -> Layer {
        let term = scrutinee.into();

        match Nat::peel_succ(&term) {
            // Peel one successor off the spine; the predecessor is the tail, and the unary generator carries no head. A spine count `> 1` keeps the rest as a shorter `Succ`, which is [`Nat::rebuild`]'s job rather than this one's.
            Some(tail) => Layer::Cons { head: None, tail },
            // The identity is zero; a count carrying no floor at all is a scrutinee with no layer to give.
            None => match Nat::is_zero(&term) {
                true => Layer::Empty,
                false => Layer::Stuck(Term::unwrap_or_clone(term)),
            },
        }
    }

    /// A `Bytes` or `List` scrutinee's first generator and what follows it, read off its front ([`Reading`]): `Empty` where it is read to its end with none, and `Stuck` where it opens with an operand no generator is read off.
    fn uncons_sequence(scrutinee: Subterm) -> Layer {
        let term: Term = scrutinee.into();
        let layer = match &*term {
            Subterm::Intrinsic(intrinsic) => Sequence::of(intrinsic).and_then(|sequence| {
                let reading = Reading::of(&term);
                match reading.ended() {
                    true => Some(Layer::Empty),
                    false => reading.head(&sequence).map(|(head, tail)| Layer::Cons {
                        head: Some(head),
                        tail,
                    }),
                }
            }),
            _ => None,
        };

        layer.unwrap_or_else(|| Layer::Stuck(Term::unwrap_or_clone(term)))
    }
}

/// Split the first byte off a reduced `Bytes` value, returning a length-1 head chunk and the residual tail: the cons head `Bytes/get` and `Bytes/slice` rebuild as `head ++ tail`. A literal byte's chunk is the run of that byte, and a symbolic one's stays `append(0x[], c)`, the head `0x[c, ..t]` lowers to.
pub fn peel_first_atom(bytes: &Term) -> Option<(Term, Term)> {
    let (head, tail) = Reading::of(bytes).head(&Sequence::Bytes)?;
    let chunk = match &*head {
        Subterm::Intrinsic(Intrinsic::Byte(byte)) => {
            Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![*byte])))
        }
        _ => Term::intrinsic(Intrinsic::bytes_append(
            Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
            head,
        )),
    };

    Some((chunk, tail))
}

/// Split the first element off a reduced `List` value, returning the head element and the residual tail — the element-typed twin of [`peel_first_atom`]. Lets `List/get` and `List/slice` peel a symbolic cons one element at a time, exactly as `Bytes/get`/`Bytes/slice` do.
pub fn peel_first_elem(list: &Term) -> Option<(Term, Term)> {
    let Subterm::Intrinsic(intrinsic) = &**list else {
        return None;
    };

    Reading::of(list).head(&Sequence::of(intrinsic)?)
}

// `cons` injects a byte at the front as `append(0x[], c)` (a one-byte `Bytes`); a reading recognises that encoding as the value of one symbolic generator.
fn is_empty_bytes(term: &Term) -> bool {
    matches!(&**term, Subterm::Intrinsic(Intrinsic::Bytes( bytes)) if bytes.is_empty())
}

/// Whether `part` is a value of one symbolic byte.
fn symbolic_byte(part: &Subterm) -> bool {
    matches!(part, Subterm::Intrinsic(Intrinsic::BytesAppend { bytes, .. }) if is_empty_bytes(bytes))
}

/// One node of a measured spine: a literal run of that many generators, or a concatenation's operands to walk into.
enum Spine<'a> {
    Run(usize),
    Operands(&'a [Term]),
}

impl FreeMonoid {
    /// How this carrier reads one node of a measured spine — `None` for a value whose length it cannot read off, which is a variable, an append, a window, or a node of another carrier.
    ///
    /// **The one place a carrier says what a measured node is.** The walks below are one walk over this, as the structural eliminator is one recursion over [`FreeMonoid::uncons`]: a carrier that could be measured differently by `get` than by `slice` is the shape this removes. `Unary` answers `None` throughout — its spine carries the value rather than operands, and nothing indexes into it.
    ///
    /// **Deliberately narrow: literal runs and their concatenations, nothing else.** A window is read *into* its operands, and only a literal run can be narrowed where an edge falls inside it — `reduce::intrinsic`'s `bytes_piece` and `list_piece` hold every narrowed piece to that — so anything else answers `None`, and every caller then falls back to the rule it uses otherwise. A window is the near miss: its length is the count it was cut to, which is a lemma of `/std`, but its contents are not in hand to be narrowed. It costs nothing here, since an accumulation's spine is literals.
    fn spine<'a>(self, value: &'a Term) -> Option<Spine<'a>> {
        match (self, &**value) {
            (FreeMonoid::Bytes, Subterm::Intrinsic(Intrinsic::Bytes(run))) => {
                Some(Spine::Run(run.len()))
            }
            (FreeMonoid::Bytes, Subterm::Intrinsic(Intrinsic::BytesConcat { operands })) => {
                Some(Spine::Operands(operands))
            }
            (
                FreeMonoid::List,
                Subterm::Intrinsic(Intrinsic::List {
                    element: _,
                    items: elems,
                }),
            ) => Some(Spine::Run(elems.len())),
            (
                FreeMonoid::List,
                Subterm::Intrinsic(Intrinsic::ListConcat {
                    element: _,
                    operands,
                }),
            ) => Some(Spine::Operands(operands)),
            _ => None,
        }
    }

    /// How many generators an already-reduced value carries, `None` where it is not wholly measurable.
    ///
    /// **The free monoid's measure.** Over a value already in normal form and read whole, a length is a *fold over the spine*: no reduction, no rebuilding, no budget, where building `Bytes/length(operand)` terms and handing them back to the reducer would cost a full re-walk of each sub-spine. It takes no [`crate::Reducer`], and that is the enforcement: a function that cannot reach the reducer cannot re-enter reduction, spend budget or rebuild a term to ask about it.
    ///
    /// **It answers for more values than [`FreeMonoid::measured_window`] reads into**, crediting an operation whose result's length is fixed by the operation rather than by any operand. That is `Flt/to_le_bytes` alone, which writes eight bytes for every float, NaN and both zeros included. The length is the one thing about such a node knowable without observing the float: a *literal* operand is folded by `reduce::intrinsic` before it reaches here, and over a symbolic one `Bytes/length(Flt/to_le_bytes(x))` is still `8`, without which `Flt/of_le_bytes`'s length precondition is undischargeable over the very operation it inverts. A window credits no such node: locating an index would hand it back to `Bytes/get` as the operand holding that index, which re-enters this same node and never ends.
    pub(crate) fn measure(self, value: &Term) -> Option<Natural> {
        Lengths::crediting(self, |part| {
            matches!(part, Subterm::Intrinsic(Intrinsic::FltToLeBytes(_))).then_some(8)
        })
        .of(value)
    }

    /// The parts a `count`-long window at `start` spans, each already narrowed to its overlap — the pieces whose concatenation *is* the window. `None` when the value is not literal runs throughout; `Err` carries the measured total when the window runs past the end.
    ///
    /// The point of returning pieces rather than a value: a part the window covers whole, a run or a concatenation, is handed back untouched and shares its payload, and only the two runs at the edges are narrowed. A window therefore costs a count of the value and the operands met on the way to its two edges, where peeling one generator at a time costs a walk of the whole spine per generator read.
    pub(crate) fn measured_window<'a>(
        self,
        value: &'a Term,
        start: &Natural,
        count: &Natural,
    ) -> Option<Result<Vec<Piece<'a>>, Natural>> {
        let mut pieces = Vec::new();
        let placed =
            Lengths::of_runs(self).window(slice::from_ref(value), start, count, &mut pieces)?;

        Some(placed.map(|()| pieces))
    }

    /// The run that holds the generator at `index` of a value, and the concatenations it stands in. `None` when the value is not literal runs throughout; `Err` carries the measured total when the index is past the end.
    pub(crate) fn holding<'a>(
        self,
        value: &'a Term,
        index: &Natural,
    ) -> Option<Result<Holding<'a>, Natural>> {
        let mut lengths = Lengths::of_runs(self);
        let mut levels = Vec::new();
        let mut operands = slice::from_ref(value);
        let mut index = index.clone();

        loop {
            let (at, within) = match holding(&lengths.each(operands)?, &index) {
                Ok(held) => held,
                Err(total) => return Some(Err(total)),
            };
            let part = &operands[at];
            levels.push((operands, at));
            index = within;
            match self.spine(part)? {
                Spine::Run(_) => {
                    // The first level is the value itself, no concatenation's operands.
                    levels.remove(0);
                    return Some(Ok(Holding {
                        levels,
                        run: part,
                        at: index,
                    }));
                }
                Spine::Operands(inner) => operands = inner,
            }
        }
    }
}

/// The length of each part of one value, a concatenation counted once however many paths lead to it: a value that names one part twice at every level has a path for each generator and a node for each level, and nothing here spends a budget that would end a walk of the paths.
struct Lengths<'a> {
    carrier: FreeMonoid,
    /// How long a part is that is neither a run nor a concatenation, where that is known.
    credit: fn(&Subterm) -> Option<usize>,
    /// By node identity, each beside the node itself, so no identity outlives its node.
    concatenations: HashMap<usize, (&'a Term, Option<Natural>)>,
}

impl<'a> Lengths<'a> {
    /// The lengths of literal runs and their concatenations, and of nothing else.
    fn of_runs(carrier: FreeMonoid) -> Self {
        Self::crediting(carrier, |_| None)
    }

    fn crediting(carrier: FreeMonoid, credit: fn(&Subterm) -> Option<usize>) -> Self {
        Self {
            carrier,
            credit,
            concatenations: HashMap::new(),
        }
    }

    /// How many generators `part` carries, `None` where that is not known of every operand of it.
    fn of(&mut self, part: &'a Term) -> Option<Natural> {
        let operands = match self.carrier.spine(part) {
            Some(Spine::Run(length)) => return Some(length.into()),
            Some(Spine::Operands(operands)) => operands,
            None => return (self.credit)(part).map(Natural::from),
        };
        if let Some((_, length)) = self.concatenations.get(&part.identity()) {
            return length.clone();
        }
        let length = recurse(|| {
            operands.iter().try_fold(Natural::zero(), |total, operand| {
                Some(total + self.of(operand)?)
            })
        });
        self.concatenations
            .insert(part.identity(), (part, length.clone()));

        length
    }

    /// The length of each of `operands`, `None` where one is not known.
    fn each(&mut self, operands: &'a [Term]) -> Option<Vec<Natural>> {
        operands.iter().map(|operand| self.of(operand)).collect()
    }

    /// Puts in `pieces` what a `count`-long window at `start` over the concatenation of `operands` spans ([`FreeMonoid::measured_window`]): a part it covers whole as it stands, a run it covers in part narrowed, and a concatenation it covers in part entered.
    fn window(
        &mut self,
        operands: &'a [Term],
        start: &Natural,
        count: &Natural,
        pieces: &mut Vec<Piece<'a>>,
    ) -> Option<Result<(), Natural>> {
        let spans = match locate(&self.each(operands)?, start, count) {
            Ok(spans) => spans,
            Err(total) => return Some(Err(total)),
        };
        for span in spans {
            let (part, range) = match span {
                Span::Whole(operand) => {
                    pieces.push(Piece::Whole(&operands[operand]));
                    continue;
                }
                Span::Part { operand, range } => (&operands[operand], range),
            };
            match self.carrier.spine(part)? {
                Spine::Run(_) => {
                    let inside = |at: &Natural| {
                        usize::try_from(at).expect("a place inside a run is a machine word's")
                    };
                    pieces.push(Piece::Part(part, inside(&range.start), inside(&range.end)));
                }
                Spine::Operands(inner) => {
                    let count = &range.end - &range.start;
                    if let Err(total) =
                        recurse(|| self.window(inner, &range.start, &count, pieces))?
                    {
                        return Some(Err(total));
                    }
                }
            }
        }

        Some(Ok(()))
    }
}

/// One part a window spans: whole, or a run narrowed to the half-open range within it.
pub enum Piece<'a> {
    Whole(&'a Term),
    Part(&'a Term, usize, usize),
}

/// Where a value holds one generator ([`FreeMonoid::holding`]).
pub struct Holding<'a> {
    /// The operands of each concatenation the run stands in, outermost first, and which of them it stands in.
    pub levels: Vec<(&'a [Term], usize)>,
    pub run: &'a Term,
    /// The generator's place in the run.
    pub at: Natural,
}

/// The largest literal operand reduction will fuse, in the carrier's own generators — bytes for `Bytes`, elements for `List`.
///
/// **Fusion is an optimization for small runs, not a normalization obligation.** [`normalize_concat`] copies every operand it fuses, so an accumulation that appends to its own result recopies everything accumulated so far on every step: a linear number of transitions performing a quadratic volume of construction. Declining to fuse past this size leaves the `Concat` node standing instead, and each step is then one node over operands it shares rather than copies. `curios`'s `tests::reduction` measures both halves; `tests::runtime`'s `accumulation_loops_are_linear_by_construction` is the same loop at runtime, where a rope has always made it linear.
///
/// **The cap is by *operand*, and that is the load-bearing half.** Under a cap on the *result* an accumulator is re-copied within every chunk, so the cost stays quadratic in the chunk size and is merely divided by the number of chunks. Under an operand cap the accumulator stops being fusible after a handful of steps whatever its chunk size, every later step is one node, and the leaves of a loop appending the same run share one payload.
///
/// **Chosen from a census, not picked.** Counted at `9c543476a`, in a scratch copy where each of the two `merge` closures appends a line to a file a variable names at every call — its carrier, its operand count, its largest operand and their total — and a second variable lifts the cap. Run over a prelude build (its two build scripts: the elaboration, then the certification, of every `/sys` and `/std` module), over each of `curios`'s tests run alone, and over `curios run` of `tests::reduction`'s `bytes_growing(800)`, which appends ten bytes to its own result 800 times under a bound that evaluates it:
///
/// | Corpus | Fusing concatenations | Largest operand |
/// | --- | --- | --- |
/// | Prelude build, elaboration | 18 — 10 `Bytes`, 8 `List` | 1 generator |
/// | Prelude build, certification | 26 — 13 `Bytes`, 13 `List` | 1 generator |
/// | `curios`'s tests, but the five that accumulate to the cap | 1146 — 334 `Bytes`, 812 `List` | 7 generators |
/// | The five that accumulate to the cap | 119 — 98 `Bytes`, 21 `List` | 60 generators |
/// | `bytes_growing(800)`, the cap lifted | 2400 — 800 for each of the elaborator, the certifier and erasure | 7990 generators |
///
/// So the corpus fuses little, and what it does fuse is one to seven generators; the pathological case is unbounded. Any cap of eight or more leaves every normal form the rest of the corpus reaches untouched, and this one clears the observed maximum by nine times while stopping the accumulation within a handful of steps: the five tests that accumulate (`tests::reduction`'s two, `tests::numeric::bound`' two and `tests::runtime`'s `accumulation_loops_are_linear_by_construction`) fuse no operand past 60, and `bytes_growing(800)` at the cap fuses seven times a walk. The last row is the whole defect in one line: operands of 10, 20, 30 … 7990, the accumulator recopied every step.
///
/// **What declining to fuse costs is completeness, not soundness.** It removes a normalization step rather than adding an equation, so the risk is a proof that would close by literal equality failing to close. It does not: [`fronts`] reads a value a stretch at a time, so a capped spelling and the literal it would have fused to are read as the same generators. `curios-core`'s `spine` tests state that per carrier, `curios`'s `tests::aggregates::monoid::a_literal_run_is_the_same_value_however_it_is_grouped` states it where both checkers see it, and a workspace build — which elaborates, erases and certifies the whole standard library — is the detector for anything they miss.
pub const FUSION_CAP: usize = 64;

/// The literal run a normalized concatenation inspects — each carrier's own representation of a generator sequence (`Binary` for `Bytes`, the element vector for `List`), exposing only the emptiness [`normalize_concat`] drops.
pub trait Run {
    fn is_empty(&self) -> bool;
}

impl Run for Binary {
    fn is_empty(&self) -> bool {
        Binary::is_empty(self)
    }
}

impl Run for ListItems<Term> {
    fn is_empty(&self) -> bool {
        self.as_slice().is_empty()
    }
}

/// The free monoid's normalising *product* — the constructor dual of [`FreeMonoid::uncons`] (the destructor) — shared by `BytesConcat` and `ListConcat` reduction. Normalize a concatenation's already-reduced `operands` as its definition on the first operand computes them: read away the empty operands it reads away (`curios-algebra`'s `join` states which), fuse an all-*fusible*-literal survivor set into one literal, and collapse a lone surviving operand to itself (an `n`-ary concat of one *is* that one). `literal` lends an operand's run when it is a literal this may fuse (`None` for a symbolic chunk *or* for a literal past [`FUSION_CAP`], which is how the cap is applied without this function knowing the carrier's size unit); `whole` says of any other operand whether it is read to its end ([`FreeMonoid::whole`]); `merge` fuses the runs in the carrier's own representation — `Binary::concat`'s bulk copy, `List`'s flatten — and must fuse zero runs to the empty literal; `into_concat` rebuilds the surviving mixed operands.
///
/// **A nesting stays as it is written.** `x1 ++ (x2 ++ x3)` and the three operands in a row are one reading, and `(x1 ++ x2) ++ x3` is another only a law holds one with it where `x1` is standing; neither is respelled here, since every reader takes a concatenation a stretch at a time and an accumulation that appends to its own result would otherwise recopy its operands at every step.
///
/// **`merge` is fallible and the other two are not**, and the asymmetry is the price list's rather than this function's: fusing is the only branch that *constructs* anything, so it is the only one that has to charge before it does. Dropping an empty operand and rebuilding the survivors both hand back storage that already exists. That makes this function fallible for its caller.
pub fn normalize_concat<C: Run, E>(
    mut operands: Vec<Term>,
    literal: impl Fn(&Term) -> Option<&C>,
    whole: impl Fn(&Term) -> bool,
    merge: impl FnOnce(Vec<&C>) -> Result<Subterm, E>,
    into_concat: impl FnOnce(Vec<Term>) -> Subterm,
) -> Result<Subterm, E> {
    let mut joining = operands
        .iter()
        .map(|operand| match literal(operand) {
            Some(run) if run.is_empty() => Joining::Empty,
            Some(_) => Joining::Fusible,
            None => Joining::Standing,
        })
        .collect::<Vec<_>>();
    // Whether an operand is read whole decides one thing, whether an empty operand ending the concatenation is read away after it, so only the operand kept before one is walked: a recursion building `[h, ..rest]` would otherwise walk all it built at every step.
    if let [before @ .., Joining::Empty] = joining.as_slice()
        && let Some(at) = before
            .iter()
            .rposition(|joining| *joining != Joining::Empty)
        && joining[at] == Joining::Standing
        && whole(&operands[at])
    {
        joining[at] = Joining::Whole;
    }
    match join(&joining) {
        Concatenated::Fused(kept) => merge(
            kept.iter()
                .map(|&at| literal(&operands[at]).expect("a fused operand is a literal"))
                .collect(),
        ),
        Concatenated::Lone(at) => Ok(Term::unwrap_or_clone(operands.swap_remove(at))),
        Concatenated::Kept(kept) => {
            let mut operands = operands.into_iter().map(Some).collect::<Vec<_>>();
            Ok(into_concat(
                kept.iter()
                    .map(|&at| operands[at].take().expect("each operand is kept once"))
                    .collect(),
            ))
        }
    }
}

impl FreeMonoid {
    /// Whether an already-reduced `value` is read to its end: a literal run of any length, a value of one symbolic byte, a fill of a counted length, and a concatenation of such. A walk over a worklist, a concatenation's depth being data-shaped as [`Reading`] states.
    pub(crate) fn whole(self, value: &Term) -> bool {
        // Each concatenation entered once, by its node, however many paths lead to it.
        let mut entered = HashSet::new();
        let mut pending = vec![value];
        while let Some(term) = pending.pop() {
            match (self, &**term) {
                (FreeMonoid::Bytes, Subterm::Intrinsic(Intrinsic::Bytes(_)))
                | (FreeMonoid::List, Subterm::Intrinsic(Intrinsic::List { .. })) => {}
                (FreeMonoid::Bytes, Subterm::Intrinsic(Intrinsic::BytesAppend { bytes, .. }))
                    if is_empty_bytes(bytes) => {}
                (
                    FreeMonoid::Bytes,
                    Subterm::Intrinsic(Intrinsic::BytesReplicate { count, .. }),
                ) if matches!(&**count, Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(_, inner))) if Nat::is_zero(inner)) =>
                    {}
                (FreeMonoid::Bytes, Subterm::Intrinsic(Intrinsic::BytesConcat { operands }))
                | (FreeMonoid::List, Subterm::Intrinsic(Intrinsic::ListConcat { operands, .. })) => {
                    if entered.insert(term.identity()) {
                        pending.extend(operands.iter());
                    }
                }
                _ => return false,
            }
        }

        true
    }
}

/// A sequence carrier with what a value of it restates: a `List`'s element type, which every value rebuilt carries.
#[derive(Clone)]
pub enum Sequence {
    Bytes,
    List(Term),
}

impl Sequence {
    /// The carrier `intrinsic` is a value of, where it is a form a front is read off: a literal, a concatenation, a fill, or the byte appended to a run, which stands reduced only over the empty one. `None` for any other intrinsic, a window and an image among them, which are compared as the operations they are.
    pub fn of(intrinsic: &Intrinsic) -> Option<Self> {
        match intrinsic {
            Intrinsic::Bytes(_)
            | Intrinsic::BytesConcat { .. }
            | Intrinsic::BytesAppend { .. }
            | Intrinsic::BytesReplicate { .. } => Some(Sequence::Bytes),
            Intrinsic::List { element, .. } | Intrinsic::ListConcat { element, .. } => {
                Some(Sequence::List(element.clone()))
            }
            _ => None,
        }
    }

    /// The carrier's destructor.
    pub fn carrier(&self) -> FreeMonoid {
        match self {
            Sequence::Bytes => FreeMonoid::Bytes,
            Sequence::List(_) => FreeMonoid::List,
        }
    }

    /// The type a value is of.
    pub fn type_(&self) -> Term {
        match self {
            Sequence::Bytes => Term::intrinsic(Intrinsic::BytesType),
            Sequence::List(element) => Term::intrinsic(Intrinsic::list_type(element.clone())),
        }
    }

    /// The type a generator is of.
    pub fn generator(&self) -> Term {
        match self {
            Sequence::Bytes => Term::intrinsic(Intrinsic::ByteType),
            Sequence::List(element) => element.clone(),
        }
    }

    /// The empty value.
    pub fn empty(&self) -> Term {
        match self {
            Sequence::Bytes => Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
            Sequence::List(element) => Term::intrinsic(Intrinsic::List {
                element: element.clone(),
                items: Vec::new().into(),
            }),
        }
    }

    /// `operands` in order as one value: the empty value of none, the operand of one, and the concatenation of more.
    pub fn concat(&self, mut operands: Vec<Term>) -> Term {
        match (operands.len(), self) {
            (0, _) => self.empty(),
            (1, _) => operands.pop().expect("one operand"),
            (_, Sequence::Bytes) => Term::intrinsic(Intrinsic::BytesConcat { operands }),
            (_, Sequence::List(element)) => Term::intrinsic(Intrinsic::ListConcat {
                element: element.clone(),
                operands,
            }),
        }
    }

    /// How many generators an already-reduced `value` opens with, and what follows them: `length`'s own steps taken together, `length([h, ..t])` being `length(t) + 1`. `None` where it opens with none. A part read to its end is counted in one go, and once however many paths lead to it (`Lengths`); only a concatenation that is not is entered.
    pub fn counted(&self, value: &Term) -> Option<(Natural, Term)> {
        let mut lengths =
            Lengths::crediting(self.carrier(), |part| symbolic_byte(part).then_some(1));
        let mut count = Natural::zero();
        let mut reading = Reading::before(value);
        while let Some(part) = reading.following() {
            match (lengths.of(part), &**part) {
                (Some(length), _) => count += length,
                (
                    None,
                    Subterm::Intrinsic(
                        Intrinsic::BytesConcat { operands }
                        | Intrinsic::ListConcat { operands, .. },
                    ),
                ) => reading.levels.push(operands),
                (None, _) => {
                    reading.stuck = Some(part);
                    break;
                }
            }
        }
        // A fill of a count that stands on a floor opens with that many of its atom, which no part read to its end holds.
        match reading.filled(self) {
            Some((floor, rest)) => Some((count + floor, rest)),
            None => (!count.is_zero()).then(|| (count, reading.rest(self))),
        }
    }

    /// The elements an already-reduced list opens with, one for each path to it: as many as [`Sequence::counted`] says, which a caller charges first.
    pub fn items(value: &Term) -> Vec<Term> {
        let mut reading = Reading::of(value);
        let mut items = Vec::new();
        while let Some(Stretch::Items(run, at)) = &reading.stretch {
            let length = run.len() - at;
            items.extend(run[*at..].iter().cloned());
            reading.skip(length);
        }

        items
    }

    /// What an already-reduced value certainly holds: the generators it opens with that are terms, whether it opens with any, and what follows them where anything does. A concatenation is entered once however many paths lead to it: one met again was read to its end, since the reading stops where one is not.
    pub fn spelled(&self, value: &Term) -> (Vec<Term>, bool, Option<Term>) {
        let mut entered = HashSet::new();
        let mut elements = Vec::new();
        let mut spelled = false;
        let mut reading = Reading::before(value);
        while let Some(part) = reading.following() {
            match &**part {
                Subterm::Intrinsic(Intrinsic::Bytes(run)) => spelled |= !run.is_empty(),
                Subterm::Intrinsic(Intrinsic::List { items, .. }) => {
                    spelled |= !items.is_empty();
                    elements.extend(items.iter().cloned());
                }
                Subterm::Intrinsic(Intrinsic::BytesAppend { element, .. })
                    if symbolic_byte(part) =>
                {
                    spelled = true;
                    elements.push(element.clone());
                }
                Subterm::Intrinsic(
                    Intrinsic::BytesConcat { operands } | Intrinsic::ListConcat { operands, .. },
                ) => {
                    if entered.insert(part.identity()) {
                        reading.levels.push(operands);
                    }
                }
                _ => {
                    reading.stuck = Some(part);
                    break;
                }
            }
        }
        let rest = (!reading.ended()).then(|| reading.rest(self));

        (elements, spelled, rest)
    }
}

/// One stretch of generators a reduced sequence opens with.
#[derive(Clone)]
enum Stretch<'a> {
    /// A literal run of bytes, from an offset inside it.
    Bytes(&'a Binary, usize),
    /// A literal run of elements, from an offset inside it.
    Items(&'a ListItems<Term>, usize),
    /// One symbolic byte, a one-generator value's.
    Atom(&'a Term),
}

/// A reduced sequence read from its front, a stretch at a time, down to the operand no generator is read off.
///
/// A concatenation is `x1 ++ (x2 ++ …)`, so its generators are `x1`'s and, where `x1` is read to its end, those of what follows it: an empty operand met on the way holds none, and a concatenation met as an operand is entered as any other, what follows it waiting a level out. The reading stops at the first operand that is neither a literal, a one-generator value nor a concatenation, and whatever stands after that operand is never read, at any level.
///
/// **The descent is explicit rather than recursive because a reading is put down and taken up again.** It stands at a stretch between one call and the next, with what follows it at every level it entered, which a native frame would lose; and that depth is *data*-shaped, since `FUSION_CAP` stops an accumulation fusing, so what it builds is a concatenation nested as deeply as the loop is long. `curios-emit`'s `$<carrier>/force` walks the same shape on the same kind of explicit worklist.
#[derive(Clone)]
struct Reading<'a> {
    /// What follows the operand being read, innermost last: at each concatenation entered, its operands after that one.
    levels: Vec<&'a [Term]>,
    /// The stretch in hand, never an empty one.
    stretch: Option<Stretch<'a>>,
    /// The operand the reading stopped at.
    stuck: Option<&'a Term>,
    /// How many operands it took up that are not paid for yet ([`fronts`]).
    taken: u64,
}

impl<'a> Reading<'a> {
    fn of(value: &'a Term) -> Self {
        let mut reading = Reading {
            levels: Vec::new(),
            stretch: None,
            stuck: None,
            taken: 0,
        };
        reading.enter(value);

        reading
    }

    /// A reading that has yet to take `value`, which is what follows.
    fn before(value: &'a Term) -> Self {
        Reading {
            levels: vec![slice::from_ref(value)],
            stretch: None,
            stuck: None,
            taken: 0,
        }
    }

    /// Stands at the first generator of `value`, or of what follows it where it holds none, or at the operand that stops the reading.
    fn enter(&mut self, mut value: &'a Term) {
        loop {
            match &**value {
                Subterm::Intrinsic(Intrinsic::Bytes(run)) => {
                    if !run.is_empty() {
                        self.stretch = Some(Stretch::Bytes(run, 0));
                        return;
                    }
                }
                Subterm::Intrinsic(Intrinsic::List { items, .. }) => {
                    if !items.is_empty() {
                        self.stretch = Some(Stretch::Items(items, 0));
                        return;
                    }
                }
                Subterm::Intrinsic(Intrinsic::BytesAppend { bytes, element })
                    if is_empty_bytes(bytes) =>
                {
                    self.stretch = Some(Stretch::Atom(element));
                    return;
                }
                Subterm::Intrinsic(
                    Intrinsic::BytesConcat { operands } | Intrinsic::ListConcat { operands, .. },
                ) => {
                    if let Some((first, rest)) = operands.split_first() {
                        self.levels.push(rest);
                        self.taken += 1;
                        value = first;
                        continue;
                    }
                }
                _ => {
                    self.stuck = Some(value);
                    return;
                }
            }
            match self.following() {
                Some(next) => value = next,
                None => return,
            }
        }
    }

    /// The operand after the one read to its end, at the innermost level that holds one.
    fn following(&mut self) -> Option<&'a Term> {
        while let Some(level) = self.levels.last_mut() {
            let operands: &'a [Term] = level;
            if let Some((first, rest)) = operands.split_first() {
                *level = rest;
                self.taken += 1;
                return Some(first);
            }
            self.levels.pop();
        }

        None
    }

    /// Whether the value is read to its end.
    fn ended(&self) -> bool {
        self.stretch.is_none() && self.stuck.is_none()
    }

    /// Reads `count` generators of the stretch in hand, no more than it holds, and stands at what follows where that ends it.
    fn skip(&mut self, count: usize) {
        self.pass(count);
        self.stand();
    }

    /// Stands a reading that is between two parts at what follows.
    fn stand(&mut self) {
        if self.ended()
            && let Some(next) = self.following()
        {
            self.enter(next);
        }
    }

    /// Reads `count` generators of the stretch in hand, no more than it holds, and is between two parts where that ends it.
    fn pass(&mut self, count: usize) {
        let ended = match &mut self.stretch {
            Some(Stretch::Bytes(run, at)) => {
                *at += count;
                *at == run.len()
            }
            Some(Stretch::Items(items, at)) => {
                *at += count;
                *at == items.len()
            }
            Some(Stretch::Atom(_)) => true,
            None => return,
        };
        if ended {
            self.stretch = None;
        }
    }

    /// What is still to read, as one value.
    fn rest(&self, sequence: &Sequence) -> Term {
        let inner = match (&self.stretch, self.stuck) {
            (Some(Stretch::Bytes(run, at)), _) => Some(Term::intrinsic(Intrinsic::Bytes(
                run.slice(*at, run.len()).expect("an offset inside its run"),
            ))),
            (Some(Stretch::Items(items, at)), _) => Some(match sequence {
                Sequence::List(element) => Term::intrinsic(Intrinsic::List {
                    element: element.clone(),
                    items: items.from_start(*at),
                }),
                Sequence::Bytes => unreachable!("a run of elements is a list's"),
            }),
            (Some(Stretch::Atom(atom)), _) => Some(Term::intrinsic(Intrinsic::bytes_append(
                Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
                (*atom).clone(),
            ))),
            (None, Some(stuck)) => Some(stuck.clone()),
            (None, None) => None,
        };

        self.around(sequence, inner)
    }

    /// `inner`, the value in the place of what is being read, with what follows it at each level: the levels entered are a concatenation's operands each, so the innermost's stand after it first.
    fn around(&self, sequence: &Sequence, mut inner: Option<Term>) -> Term {
        for level in self.levels.iter().rev() {
            if level.is_empty() {
                continue;
            }
            let mut operands = Vec::with_capacity(level.len() + 1);
            operands.extend(inner);
            operands.extend(level.iter().cloned());
            inner = Some(sequence.concat(operands));
        }

        inner.unwrap_or_else(|| sequence.empty())
    }

    /// How many generators a reading stopped at a fill opens with, and what follows them: a fill of `n + k` is `k` of its atom before a fill of `n`, `replicate`'s second equation taken `k` times.
    fn filled(&self, sequence: &Sequence) -> Option<(Natural, Term)> {
        let Subterm::Intrinsic(Intrinsic::BytesReplicate { count, atom }) = &**self.stuck? else {
            return None;
        };
        let (floor, inner) = Nat::decompose(count);
        if floor.is_zero() {
            return None;
        }
        let shorter = Term::intrinsic(Intrinsic::BytesReplicate {
            count: inner,
            atom: atom.clone(),
        });

        Some((floor, self.around(sequence, Some(shorter))))
    }

    /// The generator a reading stopped at a fill opens with, and what follows it: a fill of a successor count is its atom before a fill one shorter, `replicate`'s second equation.
    fn fill(&self, sequence: &Sequence) -> Option<(Term, Term)> {
        let Subterm::Intrinsic(Intrinsic::BytesReplicate { count, atom }) = &**self.stuck? else {
            return None;
        };
        let shorter = Term::intrinsic(Intrinsic::BytesReplicate {
            count: Nat::peel_succ(count)?,
            atom: atom.clone(),
        });

        Some((atom.clone(), self.around(sequence, Some(shorter))))
    }

    /// The generator the reading stands at, as a term, and what follows it.
    fn head(&self, sequence: &Sequence) -> Option<(Term, Term)> {
        let head = match &self.stretch {
            Some(Stretch::Bytes(run, at)) => Term::intrinsic(Intrinsic::Byte(run.byte(*at)?)),
            Some(Stretch::Items(items, at)) => items.get(*at)?.clone(),
            Some(Stretch::Atom(atom)) => (*atom).clone(),
            None => return self.fill(sequence),
        };
        let mut after = self.clone();
        after.skip(1);

        Some((head, after.rest(sequence)))
    }
}

/// Stands two readings at their next generators, and answers whether it passed over any: where both are between parts, a concatenation both hold next as one term is passed over whole where it is read to its end, since a value that names one part twice at every level has a path for each generator. Two that are two terms are entered a level at a time, so the parts they share are met.
fn abreast<'a>(this: &mut Reading<'a>, that: &mut Reading<'a>, lengths: &mut Lengths<'a>) -> bool {
    let mut passed = false;
    while this.ended() && that.ended() {
        let (one, other) = match (this.following(), that.following()) {
            (Some(one), Some(other)) => (one, other),
            (one, other) => {
                one.into_iter().for_each(|part| this.enter(part));
                other.into_iter().for_each(|part| that.enter(part));
                break;
            }
        };
        let (Some(Spine::Operands(here)), Some(Spine::Operands(there))) =
            (lengths.carrier.spine(one), lengths.carrier.spine(other))
        else {
            this.enter(one);
            that.enter(other);
            continue;
        };
        // The length before the equality, which walks two equal terms built apart: a part of no known length would be walked again at every level.
        if one.structural_hash() == other.structural_hash()
            && let Some(length) = lengths.of(one)
            && one == other
        {
            passed |= !length.is_zero();
            continue;
        }
        this.levels.push(here);
        that.levels.push(there);
    }
    this.stand();
    that.stand();

    passed
}

/// The generators two stretches share where they start, and whether the first past those is a byte against a different one. Two literal bytes are compared as values; any other two generators are one only as written where `symbols` says so, and otherwise shared by none.
fn shared(this: &Stretch<'_>, that: &Stretch<'_>, symbols: bool) -> (usize, bool) {
    match (this, that) {
        (Stretch::Bytes(one, here), Stretch::Bytes(other, there)) => {
            let length = (one.len() - here).min(other.len() - there);
            let agreed = (0..length)
                .take_while(|at| one.byte(here + at) == other.byte(there + at))
                .count();

            (agreed, agreed < length)
        }
        (Stretch::Items(one, here), Stretch::Items(other, there)) if symbols => (
            one[*here..]
                .iter()
                .zip(other[*there..].iter())
                .take_while(|(this, that)| this == that)
                .count(),
            false,
        ),
        (Stretch::Atom(one), Stretch::Atom(other)) if symbols && one == other => (1, false),
        _ => (0, false),
    }
}

/// What two reduced values of one sequence carrier come to, read together from their fronts.
pub enum Fronts {
    /// Each generator of one is the other's, and both end together or go on as one term.
    Equal,
    /// A byte faces a different one, or a generator faces the end.
    Apart,
    /// Generators came off both, and these follow them.
    Rest(Term, Term),
    /// Each opens with a generator the reading holds one with the other's by nothing: the two, and what follows each.
    Heads {
        heads: (Term, Term),
        tails: (Term, Term),
    },
    /// Each is a concatenation opening with an operand no generator is read off: the two operands, and what follows each. The two values are one where these are, and may be one where they are not, as `[a] ++ [b, c]` and `[a, b] ++ [c]` are.
    Operands {
        firsts: (Term, Term),
        rests: (Term, Term),
    },
    /// Nothing is read off the two together.
    Undecided,
}

/// Two reduced values of `sequence` read together from their fronts: a free monoid's generators are constructors, so `[a, ..u]` and `[b, ..v]` are one exactly where `a` and `b` are and `u` and `v` are, a generator and the end are apart, and two ends are one.
///
/// `symbols` says whether two generators that are terms are held one where they are one term, as conversion holds them; without it only two literal bytes are compared, which is all a fold that decides may read. Only `Bytes` is read without it.
///
/// **What is read is paid for once it is read**, a stretch at a time, through `spend`: a step for each operand either reading takes up, a part passed over whole among them, a unit for eight bytes compared and a step for each other pair of generators. A value that names one part twice at every level holds a generator for each path, which nothing charged when it was built. The two terms alone tell the charge: a part both hold is passed over because it is equal, never because it is one node. What a step answers for is bounded by what was built and not by the step: a part passed over is measured and compared whole, a walk of its nodes, whatever its length.
///
/// What is handed back is smaller than what was read wherever anything is: a `Rest` lost a generator at least, a `Heads` splits one generator off each side, and an `Operands` splits one operand off each, so a reader that carries on with them ends.
pub fn fronts<E>(
    sequence: &Sequence,
    left: &Term,
    right: &Term,
    symbols: bool,
    spend: &mut impl FnMut(Cost) -> Result<(), E>,
) -> Result<Fronts, E> {
    let (mut this, mut that) = (Reading::before(left), Reading::before(right));
    // A symbolic byte is one with itself only where the comparison reads symbols.
    let mut lengths = Lengths::crediting(
        sequence.carrier(),
        match symbols {
            true => |part| symbolic_byte(part).then_some(1),
            false => |_| None,
        },
    );
    let mut read = false;
    loop {
        read |= abreast(&mut this, &mut that, &mut lengths);
        let taken = mem::take(&mut this.taken) + mem::take(&mut that.taken);
        spend(Cost::STEP.saturating_mul(taken))?;
        let (Some(one), Some(other)) = (&this.stretch, &that.stretch) else {
            break;
        };
        let (count, apart) = shared(one, other, symbols);
        let compared = count.max(1) as u64;
        spend(match one {
            Stretch::Bytes(..) => Cost::read_bytes(compared),
            Stretch::Items(..) | Stretch::Atom(_) => Cost::STEP.saturating_mul(compared),
        })?;
        if apart {
            return Ok(Fronts::Apart);
        }
        if count == 0 {
            break;
        }
        this.pass(count);
        that.pass(count);
        read = true;
    }

    match (this.ended(), that.ended()) {
        (true, true) => return Ok(Fronts::Equal),
        // A generator against the end, a fill's atom as a run's byte.
        (true, false) if that.head(sequence).is_some() => return Ok(Fronts::Apart),
        (false, true) if this.head(sequence).is_some() => return Ok(Fronts::Apart),
        _ => {}
    }
    if read {
        let (left, right) = (this.rest(sequence), that.rest(sequence));
        // What follows the generators read is one term on both sides, which a reader that holds a term one with itself takes as read.
        return Ok(match symbols && left == right {
            true => Fronts::Equal,
            false => Fronts::Rest(left, right),
        });
    }
    if let (Some((head, tail)), Some((other_head, other_tail))) =
        (this.head(sequence), that.head(sequence))
    {
        return Ok(Fronts::Heads {
            heads: (head, other_head),
            tails: (tail, other_tail),
        });
    }

    // A concatenation is its first operand before what follows it, so two that each open with a standing operand are one where the operands are and what follows them is.
    let parted = |value: &Term| match &**value {
        Subterm::Intrinsic(
            Intrinsic::BytesConcat { operands } | Intrinsic::ListConcat { operands, .. },
        ) => match operands.split_first() {
            Some((first, rest)) if !rest.is_empty() => {
                Some((first.clone(), sequence.concat(rest.to_vec())))
            }
            _ => None,
        },
        _ => None,
    };
    Ok(
        match (this.stuck, that.stuck, parted(left), parted(right)) {
            (Some(_), Some(_), Some((first, rest)), Some((other_first, other_rest))) => {
                Fronts::Operands {
                    firsts: (first, other_first),
                    rests: (rest, other_rest),
                }
            }
            _ => Fronts::Undecided,
        },
    )
}

#[cfg(test)]
mod tests;
