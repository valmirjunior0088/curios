//! What conversion does when two intrinsics meet, stated once for both checkers.
//!
//! Two intrinsics are equal when they are the same operation applied to convertible operands — a congruence, since both sides arrived reduced and a foldable operation would have folded. Before that congruence, the carriers' algebra decides what no operand-by-operand comparison can: a commuted sum, a window of a window. [`convert_intrinsics`] runs that chain in one order for both checkers:
//!
//! 1. the driver's preparation of each side ([`IntrinsicDriver::prepare`]);
//! 2. a stuck product distributed, where neither side is a literal;
//! 3. the peels, the product-factor pairing first;
//! 4. where step 3 decided nothing, the pair's atoms handed back to be classed ([`Pass::Atoms`]), and step 3 read once more with each atom spelled as its class's representative ([`convert_classed`]);
//! 5. the elaborator's solving views ([`IntrinsicDriver::solving_view`]);
//! 6. two applications of one operation compared as values of what they produce;
//! 7. the congruence, each operand at the type its operation declares.
//!
//! **A comparison is in no step.** `<=` and `==` compute by their defining equations, and two that do not compute to one form are one where their operands convert, `==` with its two in either order; what else one proposition of the order says of another is a lemma of `/std`.
//!
//! `Bool`'s operators are in no step: each is a definition of `/std`'s, a match on its first operand, and what one is equal to past that is a law `/std` states.
//!
//! **The chain decides; each checker discharges.** What it cannot settle comes back — a residual pair, the congruence's operands, or the atoms it needs classed before it can read on — rather than being compared here, because the two checkers compare differently and must: the elaborator enqueues and may solve, while the certifier compares in order, inside the pairs its goal stands in. Nothing here calls a judgment.
//!
//! **Shared on the terms `curios-analysis` already states for itself.** The chain is algebra over the representation — the peels and the laws are `curios-core`'s and `curios-algebra`'s, trusted by both checkers alike — and a second copy of it would be a second transcription of one function rather than a second opinion. What stays each checker's own is what does differ between them: the terms they are handed, how a residual is compared, and how levels are.
//!
//! **Two applications of one operation are one value where the reader of the carrier they produce holds them one** (step 6), wherever its values hold no type: a number through the cancellation, which reads every summand as written, so a bare pair is held one as the same pair inside a sum is. What conversion holds one besides, one call at two instances among them, is the classing's to find.

use {
    crate::{By, Classes, atoms_of, classable, classed},
    curios_algebra::{Carrier, Conclusion, Integral},
    curios_core::{
        Build, Fronts, Hearing, Intrinsic, Nat, Operand, Probe, Produced, ReduceError, Reducer,
        Signature, Subterm, Term, Visit, int_has_stuck_product, int_normalize, int_same,
        paired_fronts, peel_commutative, peel_monomial, peel_spine,
    },
    curios_tracing::judged,
};

/// What a checker supplies to [`convert_intrinsics`] beyond its reduction.
pub trait IntrinsicDriver: Reducer {
    /// An intrinsic as this checker reads it before any peel does. The elaborator substitutes the metavariables it has solved, since two occurrences of one sum pair only once their witness metavariables are spliced; the certifier, handed finished terms, reads it as it is.
    fn prepare(&mut self, intrinsic: Intrinsic) -> Intrinsic;

    /// The elaborator's solving views, each splitting a pair no congruence relates into goals the driver holds: a `Bytes` literal against an `append` or `concat` spine, at the spine's known lengths, and two lists that lead with written elements, one of them going on past its own, element by element. `Some(true)` once those goals are the driver's, `Some(false)` on a length clash no solution can repair, and `None` where no view applies. The certifier has none, since it compares what the elaborator's solutions already made agree by reduction.
    fn solving_view(&mut self, this: &Intrinsic, that: &Intrinsic) -> Option<bool>;
}

/// What the chain's first pass over a pair came to.
pub enum Pass {
    /// Settled as far as the chain settles anything: the outcome to discharge.
    Settled(Outcome),
    /// Nothing decided, and some two of the pair's atoms may be one: the checker classes them by its own conversion ([`Classes::of`]) and enters [`convert_classed`].
    Atoms(Vec<Term>),
}

/// What the chain concluded, for the checker to act on.
pub enum Outcome {
    Equal,
    Unequal,
    /// Two terms to compare by a lookup ([`By::Lookup`]): a residual a peel left, or a pair a demand took out of intrinsic form, of the carrier the two sides were.
    Residual(Term, Term),
    /// The two sides as one operation: what is left is its congruence.
    Congruence(Congruence),
    /// The two sides as two sequences that each open with a generator, the two generators and what follows each: the sides are one exactly where both pairs are, a generator being a constructor.
    ///
    /// This and [`Outcome::Joined`] are told from a congruence for the elaborator, which keeps what has one answer. The certifier, with nothing to solve, reads the three alike.
    Heads([Obligation; 2]),
    /// The two sides as two concatenations that each open with an operand no generator is read off, the two operands and what follows each: the sides are one where both pairs are, and may be one where neither is. Where the first pair is one, they are one exactly where the second is.
    Joined([Obligation; 2]),
    /// The two sides as one commutative operation with no operand of one paired with an operand of the other. To the certifier, which is handed finished terms, they are unequal; to the elaborator they are unequal unless a metavariable still stands in one, which may pair them once it is solved.
    Unpaired,
}

/// A congruence to discharge: each operand pair in order.
pub struct Congruence {
    /// `None` where the two sides are not one operation, which is unequal.
    pub operands: Option<Vec<Obligation>>,
}

/// One operand pair of a congruence, and what to compare it by: the type its operation demands of it, a sort for a type operand, and a lookup for a function, whose type would need a binder minted to state it.
///
/// A proof operand is therefore compared at its proposition, where proof irrelevance discharges it without reading either side, which is what lets two differently derived proofs of one bound convert. Nothing here is a rule about bounds: the demand comes off `Intrinsic::signature`.
pub struct Obligation {
    pub by: By,
    pub this: Term,
    pub that: Term,
}

/// What an operand pair is compared by, as `demand` says of it. An operand past the signature's has no demand, and its type is looked up.
fn demanded(demand: Option<Operand>) -> By {
    match demand {
        Some(Operand::At(type_)) => By::Type(type_),
        Some(Operand::IsType) => By::sort(),
        Some(Operand::Function { .. }) | None => By::Lookup,
    }
}

/// The operands of two intrinsics that are one operation, each side's in order, and `None` where they are two: the shapes carry everything that is not a term — which operation, which literal, which successor floor — so comparing them settles the operation's identity in one derived equality.
fn one_operation(this: &Intrinsic, that: &Intrinsic) -> Option<[Vec<Term>; 2]> {
    let (this_shape, this_operands) = decompose(this);
    let (that_shape, that_operands) = decompose(that);

    (this_shape == that_shape && this_operands.len() == that_operands.len())
        .then_some([this_operands, that_operands])
}

/// Each operand of one side beside the other side's in its place, compared by what `signature` demands of it.
fn paired(signature: &Signature, [these, those]: [Vec<Term>; 2]) -> Vec<Obligation> {
    these
        .into_iter()
        .zip(those)
        .enumerate()
        .map(|(index, (this, that))| Obligation {
            by: demanded(signature.operands.get(index).cloned()),
            this,
            that,
        })
        .collect()
}

/// Two applications of one operation as they are written, before any rule rewrites either: the operand pairs the chain's last step would compare them by, and `None` where they are not one operation, or where the law table declares it commutative, whose operands no reader pairs by position. What a reader asks that learns from the operands and decides nothing by them.
pub fn written_congruence(this: &Intrinsic, that: &Intrinsic) -> Option<Vec<Obligation>> {
    if this.commutative().is_some() {
        return None;
    }
    let operands = one_operation(this, that)?;

    Some(paired(&this.signature(), operands))
}

/// Whether `this` and `that`, two intrinsics both checkers reached conversion with, are the same value — the chain the module documentation lays out, up to what only the driver can discharge, and stopping at step 4 where the pair has atoms to class.
pub fn convert_intrinsics(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
) -> Result<Pass, ReduceError> {
    chain(driver, this, that, None)
}

/// [`convert_intrinsics`] entered again with the partition its atoms were classed into: the whole chain, step 4 reading the pair as the partition spells it.
pub fn convert_classed(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
    classes: &mut Classes,
) -> Result<Outcome, ReduceError> {
    match chain(driver, this, that, Some(classes))? {
        Pass::Settled(outcome) => Ok(outcome),
        // The chain hands its atoms back only where it was given no partition.
        Pass::Atoms(_) => Ok(Outcome::Unequal),
    }
}

/// The chain over one pair: with no partition it stops at step 4 where there are atoms a checker could class, and with one it reads through.
///
/// **A pass is one judgment of the rule both checkers share** ([`Hearing::ALGEBRA`]), written through the driver's hearing: the pair, what the chain concluded, and the step that concluded it. A residual, a congruence's operands and atoms to class are what it hands back, which the checker judges after it, beside it.
fn chain(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
    classes: Option<&mut Classes>,
) -> Result<Pass, ReduceError> {
    let judged = driver.hearing().map(|hearing| {
        judged!(
            Hearing::ALGEBRA,
            hearing.converts(
                &Term::intrinsic(this.clone()),
                &Term::intrinsic(that.clone()),
                None
            )
        )
    });
    let chained = chained(driver, this, that, classes);
    if let Some(judged) = judged {
        match &chained {
            Ok((pass, step)) => {
                judged.outcome(pass.concluded());
                judged.step(step);
            }
            Err(_) => judged.outcome(curios_tracing::Outcome::Failed),
        }
    }

    chained.map(|(pass, _)| pass)
}

impl Pass {
    /// What this pass concluded, in the words a judgment is written in: a verdict where the chain reached one, and handed back where what is left is the checker's to judge.
    fn concluded(&self) -> curios_tracing::Outcome {
        match self {
            Pass::Settled(Outcome::Equal) => curios_tracing::Outcome::Holds,
            Pass::Settled(
                Outcome::Unequal
                | Outcome::Unpaired
                | Outcome::Congruence(Congruence { operands: None }),
            ) => curios_tracing::Outcome::Mismatch,
            Pass::Settled(
                Outcome::Residual(..)
                | Outcome::Congruence(_)
                | Outcome::Heads(_)
                | Outcome::Joined(_),
            )
            | Pass::Atoms(_) => curios_tracing::Outcome::Reduced,
        }
    }
}

/// [`chain`], and the step that ended it.
fn chained(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
    classes: Option<&mut Classes>,
) -> Result<(Pass, &'static str), ReduceError> {
    let (this, that) = match prepared(driver, this, that)? {
        Prepared::Pair(pair) => *pair,
        Prepared::Residual(this, that) => {
            return Ok((Pass::Settled(Outcome::Residual(this, that)), "distribution"));
        }
    };

    // Step 3 reads the pair through the carriers' algebra ([`read`]); what it leaves undecided is handed back for its atoms to be classed, and read once more as its partition spells it (step 4, [`read_classed`]), and what that leaves undecided goes on to the congruence as it stands.
    if let Some((outcome, step)) = read(driver, &this, &that)? {
        return Ok((Pass::Settled(outcome), step));
    }
    let mut unasked = Classes::default();
    let classes = match classes {
        Some(classes) => classes,
        None => {
            let atoms = atoms_of(
                driver,
                &Term::intrinsic(this.clone()),
                &Term::intrinsic(that.clone()),
            )?;
            if classable(&atoms) {
                return Ok((Pass::Atoms(atoms), "atoms"));
            }
            // No two of the pair's atoms could be one to a checker, so nothing is handed back: the pair is read once more as the readers class its nodes.
            &mut unasked
        }
    };
    if let Some((outcome, step)) = read_classed(driver, &this, &that, classes)? {
        return Ok((Pass::Settled(outcome), step));
    }

    if let Some(view) = driver.solving_view(&this, &that) {
        let outcome = match view {
            true => Outcome::Equal,
            false => Outcome::Unequal,
        };
        return Ok((Pass::Settled(outcome), "solving view"));
    }

    let operands = match one_operation(&this, &that) {
        None => None,
        Some(operands) => {
            let signature = this.signature();
            if same_value(&signature.produced, &this, &that) {
                return Ok((Pass::Settled(Outcome::Equal), "same value"));
            }
            // A commutative operation's operands are paired by the readers above, never compared by position: the order a term holds them in is a spelling or a hash, and a verdict or a solution that followed it would move with either. What reaches here has no operand paired.
            if this.commutative().is_some() {
                return Ok((Pass::Settled(Outcome::Unpaired), "pairing"));
            }
            Some(paired(&signature, operands))
        }
    };

    Ok((
        Pass::Settled(Outcome::Congruence(Congruence { operands })),
        "congruence",
    ))
}

/// A pair as steps 1 and 2 leave it.
enum Prepared {
    /// Each side as its driver reads it, a stuck product distributed where neither side is a literal.
    Pair(Box<(Intrinsic, Intrinsic)>),
    /// A distribution took a side out of intrinsic form: the two terms, to compare by a lookup.
    Residual(Term, Term),
}

/// Steps 1 and 2 over one pair: the driver's preparation of each side, and a stuck product distributed.
fn prepared(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
) -> Result<Prepared, ReduceError> {
    let this = driver.prepare(this);
    let that = driver.prepare(that);

    // **A pair of `Nat`s decides how much of itself to build.** Both sides arrived head-forced, not merged. A literal against a sum with nothing left to force clashes from the head — a stuck symbolic summand is not definitionally a literal — where distributing first can build over a million monomials, over a ten-definition web, to reach the same answer. Anything else is forced to its linear combination first, and the peels read the pair that produced.
    // **Two symbolic `Nat`s are distributed before they are peeled.** The fold leaves a product of two symbolic sums as a stuck node, so `(a + b) · (c + d)` and its expansion arrive as two shapes the peel cannot cancel against each other; normalizing both sides is the one demand that relates them. `Int` draws the same line at its own product, and each normalizer leaves the other carrier's terms untouched. A literal on either side needs nothing: sums and differences are already merged and cancelled by the fold, so a side with a symbolic summand is never a literal, and distributing it would build the polynomial to answer what the first summand settles.
    if literal(&this) || literal(&that) || !(stuck(&this) || stuck(&that)) {
        return Ok(Prepared::Pair(Box::new((this, that))));
    }

    // Both normalizers are demands where the fold's comparison asks them and probes here, where the chain can compare a side as it arrived: one with no value at the type level is left undistributed.
    let this = Term::intrinsic(this);
    let that = Term::intrinsic(that);
    let this = Nat::normalize(driver, this.clone())
        .probed()?
        .unwrap_or(this);
    let that = Nat::normalize(driver, that.clone())
        .probed()?
        .unwrap_or(that);
    let this = int_normalize(driver, this.clone())
        .probed()?
        .unwrap_or(this);
    let that = int_normalize(driver, that.clone())
        .probed()?
        .unwrap_or(that);
    Ok(match (as_intrinsic(&this), as_intrinsic(&that)) {
        (Some(this), Some(that)) => Prepared::Pair(Box::new((this, that))),
        _ => Prepared::Residual(this, that),
    })
}

/// Whether the carriers' readers hold two intrinsics equal outright: one intrinsic twice, or steps 1 to 3 of the chain deciding the pair equal, with nothing left for a checker to discharge. A residual, a congruence and a clash are each `false` here — a comparison still to make, or a verdict nothing asked for — so `false` says nothing of the pair.
///
/// What a case equation's lookup asks ([`answers`](crate::answers)): it runs inside reduction, where no judgment may be called, and the readers call none.
pub fn intrinsics_agree(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
) -> Result<bool, ReduceError> {
    if this == that {
        return Ok(true);
    }
    let Prepared::Pair(pair) = prepared(driver, this, that)? else {
        return Ok(false);
    };
    let (this, that) = *pair;
    Ok(matches!(
        read(driver, &this, &that)?,
        Some((Outcome::Equal, _))
    ))
}

/// Step 3 over one pair: what the peels decide of it, with the step that decided it as a judgment of the chain names it, and `None` where they decide nothing. It reduces nothing, so the classification holds a node to another by it ([`agree`](crate::agree)) as the chain reads a pair by it.
pub fn read(
    reducer: &mut impl Reducer,
    this: &Intrinsic,
    that: &Intrinsic,
) -> Result<Option<(Outcome, &'static str)>, ReduceError> {
    // Two values of `Bytes` or of `List` are no other rule's shape below, so what their generators come to is the whole answer.
    if let Some((sequence, read)) = paired_fronts(this, that, &mut |cost| reducer.spend(cost))? {
        let parts = |read: Fronts| {
            let parts = read.parts(&sequence)?;
            Some(parts.map(|(type_, this, that)| Obligation {
                by: By::Type(type_),
                this,
                that,
            }))
        };
        return Ok(match read {
            Fronts::Equal => Some((Outcome::Equal, "peel")),
            Fronts::Apart => Some((Outcome::Unequal, "peel")),
            Fronts::Rest(left, right) => Some((Outcome::Residual(left, right), "peel")),
            read @ Fronts::Heads { .. } => {
                parts(read).map(|parts| (Outcome::Heads(parts), "sequence"))
            }
            read @ Fronts::Operands { .. } => {
                parts(read).map(|parts| (Outcome::Joined(parts), "sequence"))
            }
            Fronts::Undecided => None,
        });
    }

    // `Nat` is a free monoid, so two values of it are equal exactly when they agree after what they share is peeled off. This decides `x + 2 ≡ y + 2` by comparing `x` with `y` rather than two opaque literals. `Undecided` falls through to the congruence, which still compares like-shaped operands, so a peel can only strengthen conversion. A sufficient residual is compared exactly as an equivalent one is: conversion establishes the equation by establishing it, and a residual that fails leaves the pair to the refusal it would have met anyway.
    // The sufficient pairing is asked before the list because a peel of it answers undecided for a pair it takes apart, and an answer ends the asking: `Int`'s reads a product as one summand.
    if let Some(conclusion) =
        peel_monomial(this, that).or_else(|| peel_spine(this, that).map(Conclusion::from))
    {
        match conclusion {
            Conclusion::Equal => return Ok(Some((Outcome::Equal, "peel"))),
            Conclusion::Impossible => return Ok(Some((Outcome::Unequal, "peel"))),
            Conclusion::Equivalent((left, right)) | Conclusion::Sufficient((left, right)) => {
                return Ok(Some((Outcome::Residual(left, right), "peel")));
            }
            Conclusion::Undecided => {}
        }
    }

    // A commutative operation with one operand paired on each side: the other two are what is left to compare. Asked last, since every reader above pairs more than one operand where it pairs any.
    if let Some(Conclusion::Sufficient((left, right))) = peel_commutative(this, that) {
        return Ok(Some((Outcome::Residual(left, right), "commutative")));
    }

    Ok(None)
}

/// Step 4's second reading: `this` and `that` read once more as the classification spells them, each opaque atom as its class's representative and each node as the first node its readers hold it one with — `None` where that moved neither side, or the classed pair decided nothing either — with the step that decided it, the classes themselves where they spell the two as one.
///
/// **Every reader above keys an atom on its spelling**, so two atoms that convert without being identical — `f(a + b)` and `f(b + a)`, one call under two proofs of its bound, or `Int/and(i, j)` and `Int/and(j, i)` under a sum — are two atoms to all of them, though the checker's conversion decides the first pairs the moment it compares them and the bitwise operation's own reader the last. Left there, such a pair falls to the congruence, which compares operands in the order the term holds them, so one equation would hold or fail with the order its operands were written in or its binders declared in. The partition is the checker's answer to which opaque atoms are one, and it is asked for only where the pair as it stood decided nothing.
///
/// **The congruence still meets the spelling it was handed.** A classed pair that decides nothing is dropped, so no respelled term reaches a checker's comparison; one that decides hands on an outcome whose residuals are the classed spelling's, a pair definitionally equal to the one asked about. Two sides spelled as one term are one.
fn read_classed(
    driver: &mut impl IntrinsicDriver,
    this: &Intrinsic,
    that: &Intrinsic,
    classes: &mut Classes,
) -> Result<Option<(Outcome, &'static str)>, ReduceError> {
    let this = Term::intrinsic(this.clone());
    let that = Term::intrinsic(that.clone());
    let Some((this, that)) = classed(driver, &this, &that, classes)? else {
        return Ok(None);
    };
    if this == that {
        return Ok(Some((Outcome::Equal, "classes")));
    }
    // A node is spelled as a node of its operation, and an atom as the atom of its class, so both sides are still intrinsics.
    let (Some(this), Some(that)) = (as_intrinsic(&this), as_intrinsic(&that)) else {
        return Ok(None);
    };
    read(driver, &this, &that)
}

/// Whether two applications of one operation are one value as terms, wherever the carrier they produce a value of holds no type, and a number through the cancellation as well, which reads every summand as written.
fn same_value(produced: &Produced, this: &Intrinsic, that: &Intrinsic) -> bool {
    let Produced::Fixed(type_) = produced else {
        return false;
    };
    let carrier = match &**type_ {
        Subterm::Intrinsic(former) => match former.values_carrier() {
            Some(carrier) if !carrier.holds_types() => carrier,
            _ => return false,
        },
        _ => return false,
    };
    let (this, that) = (Term::intrinsic(this.clone()), Term::intrinsic(that.clone()));
    match carrier {
        Carrier::Integral(Integral::Natural) => Nat::same(&this, &that),
        Carrier::Integral(Integral::Integer) => int_same(&this, &that),
        Carrier::Boolean | Carrier::Byte | Carrier::Float | Carrier::Bytes | Carrier::List => {
            this == that
        }
    }
}

fn as_intrinsic(term: &Term) -> Option<Intrinsic> {
    match &**term {
        Subterm::Intrinsic(intrinsic) => Some(intrinsic.clone()),
        _ => None,
    }
}

fn stuck(intrinsic: &Intrinsic) -> bool {
    let term = Term::intrinsic(intrinsic.clone());
    Nat::has_stuck_product(&term) || int_has_stuck_product(&term)
}

fn literal(intrinsic: &Intrinsic) -> bool {
    matches!(intrinsic, Intrinsic::Nat(value) if value.to_natural().is_some())
        || matches!(intrinsic, Intrinsic::Int(_))
}

/// Split an intrinsic into its shape — itself, with every term operand stood down to one placeholder — and those operands in traversal order. Both halves come from `Intrinsic::traverse`, the single definition of what an intrinsic's operands are, so nothing here enumerates operations and nothing can forget one.
fn decompose(intrinsic: &Intrinsic) -> (Intrinsic, Vec<Term>) {
    let mut visit = Visit::masking(Term::type_ground());
    let shape = intrinsic.traverse(&mut visit);

    (shape, visit.take_masked_children())
}
