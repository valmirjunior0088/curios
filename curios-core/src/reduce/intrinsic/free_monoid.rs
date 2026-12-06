//! Folding an operation that distributes over a free-monoid spine.
//!
//! A `Bytes`, a `List` and a `Nat` are all a concatenation of pieces, and an operation that is a homomorphism over that concatenation reduces piecewise — so a symbolic tail does not block the literal pieces around it. [`Shape`] is the peeled spine, and [`reduce_homomorphism`] is the fold over it that every such operation shares.
//!
//! **Two readers here stay one per carrier, for reasons that are not drift.** [`bytes_shape`] and [`list_shape`] answer different types — `Shape<u8>` against `Shape<Term>` — and only the first is fallible, because only it materializes a run to charge for. [`bytes_piece`] and [`list_piece`] differ in what they need from outside the value: [`bytes_piece`] needs nothing, while a `List`'s element type is a *term* [`FreeMonoid`] does not carry, and every narrowed piece has to restate it. The readers that did fold into the carrier — the spine walk, the joined walk, the one-generator read — needed nothing from outside that the carrier did not already hold, which is the line between the two groups.

use {
    super::as_index,
    crate::{
        Build, Cost, FreeMonoid, Intrinsic, Nat, Piece, ReduceError, Reducer, Sequence, Subterm,
        Term, Words,
    },
    curios_algebra::{Alphabet, Seam, seam_window},
    curios_num::Binary,
};

/// The free-monoid product structure of a reduced carrier value, the view a monoid homomorphism (`len`/`map`) distributes over: a literal run of generators `L` (bytes for `Bytes`, elements for `List`), an n-ary `Concat` of operands to recurse on, an `Append` of a base and one appended generator, a `Window` cut from a base with the bound that placed it, or an `Opaque` node (a variable) the homomorphism leaves neutral. `Empty` is just `Literal(∅)`.
///
/// **A window is a shape, not an opaque node, because its length is known without its contents.** `slice` states `start + length <= len(base)` as its precondition, so a window's own `length` operand is its measure at every well-typed instance, and a homomorphism that reads only the count (`len`) or passes through elementwise (`map`) has a law over it — `len(slice(b, s, n)) = n` and `map(f, slice(b, s, n)) = slice(map(f, b), s, n)` — that filing the slice as opaque left stuck even at literal bounds. What a window does *not* give a reader is a bound on its base for a position inside it, which is why `get` and `slice` through a window are not laws here: the outer bound is a proposition no term in hand proves, and a reducer may not invent one.
pub enum Shape<L> {
    Literal(Vec<L>),
    Concat(Vec<Term>),
    Append(Term, Term),
    Window {
        base: Term,
        start: Term,
        length: Term,
        within: Term,
    },
    Opaque(Term),
}

/// Classify a reduced `Bytes` value into its product shape (generators are bytes).
///
/// **The literal arm materializes the whole run**, one `u8` per generator. An operation whose result is a single `Nat` therefore allocates its entire subject to compute it, and that is why this takes a reducer: the buffer is charged before it is filled. `Bytes/length` of a wholly-literal value answers from the free monoid's measure without reaching here, but every symbolic shape falls through to the homomorphism and pays this.
pub fn bytes_shape(reducer: &mut impl Reducer, value: Term) -> Result<Shape<u8>, ReduceError> {
    Ok(match Term::unwrap_or_clone(value) {
        Subterm::Intrinsic(Intrinsic::Bytes(value)) => {
            reducer.spend(Cost::buffer(value.len() as u64))?;

            Shape::Literal(value.to_bytes())
        }
        Subterm::Intrinsic(Intrinsic::BytesConcat { operands }) => Shape::Concat(operands),
        Subterm::Intrinsic(Intrinsic::BytesAppend {
            bytes: base,
            element: atom,
        }) => Shape::Append(base, atom),
        Subterm::Intrinsic(Intrinsic::BytesSlice {
            bytes: base,
            start,
            length,
            within,
        }) => Shape::Window {
            base,
            start,
            length,
            within,
        },
        other => Shape::Opaque(other.into()),
    })
}

/// Classify a reduced `List` value into its product shape (generators are elements).
///
/// No charge: every arm hands back storage the value already held. The literal arm moves the element vector out of a uniquely-held node, or clones its reference slots out of a shared one — which is the sharing case, since the elements themselves are reference-count bumps rather than rebuilt terms.
pub fn list_shape(value: Term) -> Shape<Term> {
    match Term::unwrap_or_clone(value) {
        Subterm::Intrinsic(Intrinsic::List {
            element: _,
            items: elems,
        }) => Shape::Literal(elems),
        Subterm::Intrinsic(Intrinsic::ListConcat {
            element: _,
            operands,
        }) => Shape::Concat(operands),
        Subterm::Intrinsic(Intrinsic::ListAppend {
            element: _,
            list: base,
            item: elem,
        }) => Shape::Append(base, elem),
        Subterm::Intrinsic(Intrinsic::ListSlice {
            element: _,
            list: base,
            start,
            length,
            within,
        }) => Shape::Window {
            base,
            start,
            length,
            within,
        },
        other => Shape::Opaque(other.into()),
    }
}

/// The shared driver for a free-monoid homomorphism `h` — the one place its distribution law lives, so a carrier physically cannot forget a case. A literal run maps via `literal`; a concatenation recurses `h` over its operands and folds the images with `combine`; an append combines `h(base)` with the appended generator via `append`; a window is answered by `window` from its base, bounds and proof, which is where `len` reads the count alone and `map` moves inside; an opaque value stays neutral, rebuilt by `node` (which also builds `h(sub)` to recurse). `len` and `map` differ only in those five slots. The built image is reduced, so the homomorphism is eager.
pub fn reduce_homomorphism<L>(
    reducer: &mut impl Reducer,
    shape: Shape<L>,
    literal: impl Fn(Vec<L>) -> Term,
    combine: impl Fn(Vec<Term>) -> Term,
    append: impl Fn(Term, Term) -> Term,
    window: impl Fn(Term, Term, Term, Term) -> Term,
    node: impl Fn(Term) -> Term,
) -> Result<Subterm, ReduceError> {
    let built = match shape {
        Shape::Literal(run) => literal(run),
        Shape::Concat(operands) => {
            // One rebuilt image node per operand, collected into one vector — the homomorphism's whole allocation, and the only arm of the five that scales with anything.
            reducer.spend(
                Cost::collection(operands.len() as u64)
                    .saturating_add(Cost::term(1).saturating_mul(operands.len() as u64)),
            )?;

            combine(operands.into_iter().map(node).collect())
        }
        Shape::Append(base, generator) => append(node(base), generator),
        Shape::Window {
            base,
            start,
            length,
            within,
        } => window(base, start, length, within),
        Shape::Opaque(value) => return Ok(Term::unwrap_or_clone(node(value))),
    };

    reducer.reduce(built).map(Term::unwrap_or_clone)
}

/// `Σ` over a run of `Nat` images — the `combine` of the `len` homomorphism into `(ℕ, +, 0)`. `NatAdd`'s successor peeling carries the count out of a symbolic spine.
pub fn nat_sum(images: Vec<Term>) -> Term {
    images
        .into_iter()
        .rev()
        .fold(Term::intrinsic(Intrinsic::Nat(Nat::Zero)), |acc, image| {
            Term::intrinsic(Intrinsic::nat_add(image, acc))
        })
}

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

/// What a window came to: the pieces whose concatenation *is* it, the last operand it lies inside with the distance into that operand, or past the end of a value it measured.
///
/// `Past` is the concrete strategy's alone — the symbolic one never learns a total, so a window it cannot place is simply not found. A window past the end is past the domain its bound states, so the caller leaves its read stuck.
///
/// `Inside` is the symbolic strategy's, and it is the one answer that names an operand *without* covering it whole: the caller rebuilds its own operation over that operand at `start`, with the same count and the same bound. The bound is reused, not derived — `curios-algebra`'s `seam_window` states why it proves the narrowed proposition.
pub enum Windowed {
    Parts(Vec<Term>),
    Inside { operand: Term, start: Term },
    Past,
}

impl FreeMonoid {
    /// The window of `count` generators at `start`, by whichever strategy reaches it — or `None` where neither does, which is where the caller falls through to its cons peel.
    ///
    /// **Two strategies, one entry, and that is the point.** They decide different things: the concrete one measures every operand, so it can validate the whole range and *split* the two at the edges, while the symbolic one never learns a total and can only take operands whole at exact seams. Written out at each call site they drifted — `ListGet` had the first and not the second where `ListSlice` had both, so a window at a symbolic seam was located and an index at the same seam was not. An arm that asks here cannot have one without the other.
    ///
    /// **The concrete strategy runs first and spends nothing**, which is what keeps a measurable value off the budget: `FreeMonoid::segments` reads each operand's length rather than reducing a `len` term for it. Only the fallback charges, one measure per operand, and only once the first has declined.
    ///
    /// `piece` and `words` are the two things the carrier does not itself hold — a narrowed piece must restate a `List`'s element type, and a measure is spelled in the carrier's own `len`, which the words' alphabet builds.
    pub(super) fn window<S: Sequence>(
        self,
        reducer: &mut impl Reducer,
        value: &Term,
        start: &Term,
        count: &Term,
        piece: impl Fn(Piece<'_>) -> Term,
        words: &Words<S>,
    ) -> Result<Option<Windowed>, ReduceError> {
        // Every operand it covers whole is handed back untouched and shares its payload; only the two at the edges are narrowed, and everything outside the window is dropped without being read. A narrowed edge is narrowed *here* rather than rebuilt as a bounded node for the next pass to fold into exactly this, which is also what leaves this arm constructing no bounded node at all.
        if let (Some(start), Some(count)) = (as_index(start), as_index(count)) {
            match self.measured_window(value, start, count) {
                Some(Ok(pieces)) => {
                    let parts = pieces.into_iter().map(piece).collect::<Vec<Term>>();
                    reducer.spend(Cost::collection(parts.len() as u64))?;

                    return Ok(Some(Windowed::Parts(parts)));
                }
                Some(Err(_)) => return Ok(Some(Windowed::Past)),
                None => {}
            }
        }

        // A window on the seams of a symbolic concatenation, or inside its last operand — `curios-algebra`'s `seam_window`, each operand measured by reducing its `len` as the walk reaches it, one measure per operand and nothing else. An append is one of those concatenations, which `FreeMonoid::concatenated` is what says.
        let Some(operands) = self.concatenated(value) else {
            return Ok(None);
        };
        let seam = seam_window(words, &operands, start, count, |operand| {
            reducer.reduce_forced(words.measure(operand))
        })?;
        Ok(seam.map(|seam| match seam {
            Seam::Parts(range) => Windowed::Parts(operands[range].to_vec()),
            Seam::Inside { operand, start } => Windowed::Inside {
                operand: operands[operand].clone(),
                start,
            },
        }))
    }

    /// The operand of a juxtaposition that holds the generator at `start`, with every operand kept, for a located operation that rewrites that one alone — or `None` where neither of [`FreeMonoid::window`]'s strategies reaches it.
    ///
    /// **The same two strategies, so an update lands wherever a read does, and a narrowed bound is the caller's own.** The concrete one runs only where every part measures, each by its own measure, so a part of unknown length declines it and is never counted as empty; an append's one-generator part is no spine node, so the parts all measure exactly where the whole does, and there both the caller's bound and the narrowed one close to `True`; the symbolic one narrows into the last operand alone, where the consumed prefix taken off both sides of the caller's bound is the bound on that operand, as `seam_window` states.
    pub(super) fn locate<S: Sequence>(
        self,
        reducer: &mut impl Reducer,
        value: &Term,
        start: &Term,
        words: &Words<S>,
    ) -> Result<Option<Located>, ReduceError> {
        let Some(operands) = self.concatenated(value) else {
            return Ok(None);
        };
        let lengths = operands
            .iter()
            .map(|operand| self.measure(operand))
            .collect::<Option<Vec<_>>>();
        if let (Some(start), Some(lengths)) = (as_index(start), lengths) {
            let mut before = 0;
            for (at, length) in lengths.into_iter().enumerate() {
                // `before` is never past `start`, so the parts' total need not fit a `usize`.
                let within = start - before;
                if within < length {
                    reducer.spend(Cost::collection(operands.len() as u64))?;
                    let start = Term::intrinsic(Intrinsic::Nat(Nat::new(within)));
                    return Ok(Some(Located::Inside {
                        operands,
                        at,
                        start,
                    }));
                }
                before += length;
            }
            return Ok(Some(Located::Past));
        }

        let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));
        let seam = seam_window(words, &operands, start, &one, |operand| {
            reducer.reduce_forced(words.measure(operand))
        })?;
        Ok(match seam {
            Some(Seam::Parts(range)) if range.len() == 1 => Some(Located::Whole {
                at: range.start,
                operands,
            }),
            Some(Seam::Inside { operand, start }) => Some(Located::Inside {
                operands,
                at: operand,
                start,
            }),
            _ => None,
        })
    }
}

/// Where [`FreeMonoid::locate`] found a generator among a juxtaposition's `operands`.
pub enum Located {
    /// The operand at `at` is the generator alone, a window of one at its seams.
    Whole { operands: Vec<Term>, at: usize },
    /// The generator is `start` into the operand at `at`.
    Inside {
        operands: Vec<Term>,
        at: usize,
        start: Term,
    },
    /// Past the end of a value measured whole.
    Past,
}

/// [`bytes_piece`] over the element carrier, restoring the element type every `List` value carries.
pub fn list_piece(element: &Term, piece: Piece<'_>) -> Term {
    match piece {
        Piece::Whole(operand) => operand.clone(),
        Piece::Part(operand, lo, hi) => match &**operand {
            Subterm::Intrinsic(Intrinsic::List { element: _, items }) => {
                Term::intrinsic(Intrinsic::List {
                    element: element.clone(),
                    items: items[lo..hi].to_vec(),
                })
            }
            _ => unreachable!("a located window's segments are literal runs"),
        },
    }
}
