//! What conversion does when two intrinsics meet, stated once for both checkers.
//!
//! **Two intrinsics are one where they are one operation applied to convertible operands**, each in its place, and where a constructor decides them. Both sides arrived reduced, so what their equations compute is computed, and conversion adds no law to it: `a + b` and `b + a` are two terms, whose equation is a theorem of `/std` a proof cites or `prove()` writes. [`convert_intrinsics`] runs one chain for both checkers:
//!
//! 1. the driver's preparation of each side ([`IntrinsicDriver::prepare`]);
//! 2. the constructors: two sequences read together from their fronts, two literals, the successors two naturals share, and nought against a successor;
//! 3. a product of a successor against a sum, stepped once (`nat_product_step`): the one step reduction leaves standing, since it lays no constructor bare, and which `(k + 1) * n` and `n + k * n` are one by;
//! 4. the elaborator's solving views ([`IntrinsicDriver::solving_view`]);
//! 5. the congruence, each operand at the type its operation declares.
//!
//! **The chain decides; each checker discharges.** What it cannot settle comes back — a residual pair or the congruence's operands — rather than being compared here, because the two checkers compare differently and must: the elaborator enqueues and may solve, while the certifier compares in order, inside the pairs its goal stands in. Nothing here calls a judgment.
//!
//! **Shared on the terms `curios-analysis` already states for itself.** The chain is a reading of the representation, and a second copy of it would be a second transcription of one function rather than a second opinion. What stays each checker's own is what does differ between them: the terms they are handed, how a residual is compared, and how levels are.

use {
    crate::By,
    curios_core::{
        Build, Deduction, Fronts, Hearing, Intrinsic, Operand, ReduceError, Reducer, Signature,
        Term, Visit, nat_product_step, paired_fronts, peel_intrinsic,
    },
    curios_tracing::judged,
};

/// What a checker supplies to [`convert_intrinsics`] beyond its reduction.
pub trait IntrinsicDriver: Reducer {
    /// An intrinsic as this checker reads it before the chain does. The elaborator substitutes the metavariables it has solved, since two spellings of one sequence pair their generators only once a solved one is spliced; the certifier, handed finished terms, reads it as it is.
    fn prepare(&mut self, intrinsic: Intrinsic) -> Intrinsic;

    /// The elaborator's solving views, each splitting a pair no congruence relates into goals the driver holds: a `Bytes` literal against an `append` or `concat` spine, at the spine's known lengths, and two lists that lead with written elements, one of them going on past its own, element by element. `Some(true)` once those goals are the driver's, `Some(false)` on a length clash no solution can repair, and `None` where no view applies. The certifier has none, since it compares what the elaborator's solutions already made agree by reduction.
    fn solving_view(&mut self, this: &Intrinsic, that: &Intrinsic) -> Option<bool>;
}

/// What the chain concluded, for the checker to act on.
pub enum Outcome {
    Equal,
    Unequal,
    /// Two terms to compare by a lookup ([`By::Lookup`]), of the carrier the two sides were: what is left of a pair once the constructors both have are taken off.
    Residual(Term, Term),
    /// The two sides as one operation: what is left is its congruence, each operand pair in order. `None` where they are not one operation, which is unequal.
    Congruence(Option<Vec<Obligation>>),
    /// The two sides as two sequences that each open with a generator, the two generators and what follows each: the sides are one exactly where both pairs are, a generator being a constructor.
    ///
    /// This and [`Outcome::Joined`] are told from a congruence for the elaborator, which keeps what has one answer. The certifier, with nothing to solve, reads the three alike.
    Heads([Obligation; 2]),
    /// The two sides as two concatenations that each open with an operand no generator is read off, the two operands and what follows each: the sides are one where both pairs are, and may be one where neither is. Where the first pair is one, they are one exactly where the second is.
    Joined([Obligation; 2]),
}

impl Outcome {
    /// What the chain concluded, in the words a judgment is written in: a verdict where it reached one, and handed back where what is left is the checker's to judge.
    fn concluded(&self) -> curios_tracing::Outcome {
        match self {
            Outcome::Equal => curios_tracing::Outcome::Holds,
            Outcome::Unequal | Outcome::Congruence(None) => curios_tracing::Outcome::Mismatch,
            Outcome::Residual(..)
            | Outcome::Congruence(Some(_))
            | Outcome::Heads(_)
            | Outcome::Joined(_) => curios_tracing::Outcome::Reduced,
        }
    }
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

/// Two applications of one operation as they are written, before any rule rewrites either: the operand pairs the chain's last step would compare them by, and `None` where they are not one operation. What a reader asks that learns from the operands and decides nothing by them.
pub fn written_congruence(this: &Intrinsic, that: &Intrinsic) -> Option<Vec<Obligation>> {
    let operands = one_operation(this, that)?;

    Some(paired(&this.signature(), operands))
}

/// Whether `this` and `that`, two intrinsics both checkers reached conversion with, are the same value: the chain the module documentation lays out, up to what only the driver can discharge.
///
/// **It is one judgment of the rule both checkers share** ([`Hearing::OPERATION`]), written through the driver's hearing: the pair, what the chain concluded, and the step that concluded it. A residual and a congruence's operands are what it hands back, which the checker judges after it, beside it.
pub fn convert_intrinsics(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
) -> Result<Outcome, ReduceError> {
    let judged = driver.hearing().map(|hearing| {
        judged!(
            Hearing::OPERATION,
            hearing.converts(
                &Term::intrinsic(this.clone()),
                &Term::intrinsic(that.clone()),
                None
            )
        )
    });
    let chained = chained(driver, this, that);
    if let Some(judged) = judged {
        match &chained {
            Ok((outcome, step)) => {
                judged.outcome(outcome.concluded());
                judged.step(step);
            }
            Err(_) => judged.outcome(curios_tracing::Outcome::Failed),
        }
    }

    chained.map(|(outcome, _)| outcome)
}

/// [`convert_intrinsics`]'s chain, and the step that ended it.
fn chained(
    driver: &mut impl IntrinsicDriver,
    this: Intrinsic,
    that: Intrinsic,
) -> Result<(Outcome, &'static str), ReduceError> {
    let this = driver.prepare(this);
    let that = driver.prepare(that);
    if this == that {
        return Ok((Outcome::Equal, "peel"));
    }

    // Two values of `Bytes` or of `List` are no other rule's shape below, so what their generators come to is the whole answer.
    if let Some((sequence, read)) = paired_fronts(&this, &that, &mut |cost| driver.spend(cost))? {
        let parts = |read: Fronts| {
            read.parts(&sequence).map(|parts| {
                parts.map(|(type_, this, that)| Obligation {
                    by: By::Type(type_),
                    this,
                    that,
                })
            })
        };
        let read = match read {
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
        };
        if let Some(read) = read {
            return Ok(read);
        }
    }

    match peel_intrinsic(&this, &that) {
        Some(Deduction::Equal) => return Ok((Outcome::Equal, "peel")),
        Some(Deduction::Impossible) => return Ok((Outcome::Unequal, "peel")),
        Some(Deduction::Equivalent((left, right))) => {
            return Ok((Outcome::Residual(left, right), "peel"));
        }
        Some(Deduction::Undecided) | None => {}
    }

    if let Some(summands) = stepped(&this, &that) {
        return Ok((Outcome::Congruence(Some(summands)), "product"));
    }

    if let Some(view) = driver.solving_view(&this, &that) {
        let outcome = match view {
            true => Outcome::Equal,
            false => Outcome::Unequal,
        };
        return Ok((outcome, "solving view"));
    }

    Ok((
        Outcome::Congruence(written_congruence(&this, &that)),
        "congruence",
    ))
}

/// A product of a successor against a sum, as the two sums they are once the product takes its step: the pairs of summands, each in its place.
fn stepped(this: &Intrinsic, that: &Intrinsic) -> Option<Vec<Obligation>> {
    let sum = |intrinsic: &Intrinsic| match intrinsic {
        Intrinsic::NatAdd(left, right) => Some([left.clone(), right.clone()]),
        _ => None,
    };
    let product = |intrinsic: &Intrinsic| match intrinsic {
        Intrinsic::NatMul(left, right) => nat_product_step(left, right),
        _ => None,
    };
    let (these, those) = match (sum(this), sum(that)) {
        (None, Some(those)) => (product(this)?, those),
        (Some(these), None) => (these, product(that)?),
        (None, None) | (Some(_), Some(_)) => return None,
    };
    let natural = || By::Type(Term::intrinsic(Intrinsic::NatType));

    Some(
        these
            .into_iter()
            .zip(those)
            .map(|(this, that)| Obligation {
                by: natural(),
                this,
                that,
            })
            .collect(),
    )
}

/// Split an intrinsic into its shape — itself, with every term operand stood down to one placeholder — and those operands in traversal order. Both halves come from `Intrinsic::traverse`, the single definition of what an intrinsic's operands are, so nothing here enumerates operations and nothing can forget one.
fn decompose(intrinsic: &Intrinsic) -> (Intrinsic, Vec<Term>) {
    let mut visit = Visit::masking(Term::type_ground());
    let shape = intrinsic.traverse(&mut visit);

    (shape, visit.take_masked_children())
}

/// An intrinsic's operands, in the order [`Intrinsic::traverse`] meets them.
pub fn operands(intrinsic: &Intrinsic) -> Vec<Term> {
    decompose(intrinsic).1
}
