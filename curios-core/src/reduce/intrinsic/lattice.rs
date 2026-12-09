//! The folds of `min` and `max` over `Nat` and `Int`, and what a comparison reads of one.
//!
//! **A semilattice with a successor.** A tree of one operation is a set of leaves ([`Extremum::leaves`]): the fold drops each leaf another answers for, by the plain comparison's verdict (`curios-algebra`'s `Lattice::keeps`), and stands the least literal offset its leaves share outside the node, as a sum stands its floor. So `min(x, x + y)` is `x`, `max(x, 0)` is `x`, `min(a + 1, b + 1)` is `min(a, b) + 1`, and two literals fold to one.
//!
//! **A leaf is dropped where its order to another is decided, an arm's equations included.** `min(a, b)` is defined by a match on `a <= b`, and `max` on the same test, so where `compare_nat` and `compare_int` leave two leaves undecided and an arm's equation is in force, the test is put to reduction each way round, as a stuck dispatch puts its keys' tests ([Case equations and their key](../../../../documentation/design/soundness/case-equations-and-their-key.md)): under a guard on `a <= b`, `min(a, b)` is `a` in the arm where it holds and `b` in the arm where it fails. The question is asked of each pair of leaves and not of a node's two operands, so a tree is one value under a guard whichever way it is commuted or associated, as it is outside one.
//!
//! **A node the fold changes nothing of keeps its spelling.** Where no leaf is dropped and no offset hoisted the node stands as written over its reduced operands; the operation's commutation, association and idempotence are decided where two trees are compared, by their leaf sets, and no fold sorts a tree.

use {
    super::{Asked, compare_int, compare_nat, operand_bound},
    crate::{Build, Cost, Extremum, Intrinsic, Offset, ReduceError, Reducer, Subterm, Term},
    curios_algebra::{Carrier, Comparison, Kept, Lattice, Operation},
    curios_num::{Integer, Natural},
};

/// What the carrier's plain comparison decides of two terms.
fn compare(
    reducer: &mut impl Reducer,
    carrier: Carrier,
    left: Term,
    right: Term,
) -> Result<Comparison, ReduceError> {
    Ok(match carrier {
        Carrier::Natural => compare_nat(reducer, left, right)?.0,
        _ => compare_int(reducer, left, right)?.0,
    })
}

/// What the arms in force say of the order of two leaves the comparison left undecided: `first <= second` put to reduction, and `second <= first` where that stays stuck. `Stuck` where no equation is in force or none answers.
fn tested(
    reducer: &mut impl Reducer,
    carrier: Carrier,
    first: &Term,
    second: &Term,
) -> Result<Comparison, ReduceError> {
    if !reducer.equations_in_force() {
        return Ok(Comparison::Stuck);
    }
    Ok(match answered(reducer, carrier, first, second)? {
        Some(true) => Comparison::Le,
        Some(false) => Comparison::Gt,
        None => match answered(reducer, carrier, second, first)? {
            Some(true) => Comparison::Ge,
            Some(false) => Comparison::Lt,
            None => Comparison::Stuck,
        },
    })
}

/// What reduction makes of `low <= high` at `carrier`: its answer, or `None` where the test stays stuck.
fn answered(
    reducer: &mut impl Reducer,
    carrier: Carrier,
    low: &Term,
    high: &Term,
) -> Result<Option<bool>, ReduceError> {
    let test = Intrinsic::comparison(carrier, Operation::AtMost, low.clone(), high.clone())
        .expect("a `min` or a `max` is over `Nat` or `Int`, each with its `<=`");
    Ok(match &*reducer.reduce(Term::intrinsic(test))? {
        Subterm::Intrinsic(Intrinsic::Bool(holds)) => Some(*holds),
        _ => None,
    })
}

/// Reduce a `min` or a `max`: its operands reduced, two literals folded, and otherwise the tree's leaves with each one another answers for dropped and the least offset they share stood outside. A node nothing is dropped from or hoisted out of is rebuilt over its reduced operands as it was written.
pub fn reduce_extremum(
    reducer: &mut impl Reducer,
    extremum: Extremum,
    left: &Term,
    right: &Term,
) -> Result<Subterm, ReduceError> {
    let left = reducer.reduce_forced(left.clone())?;
    let right = reducer.reduce_forced(right.clone())?;
    if let Some(folded) = folded(reducer, extremum, &left, &right)? {
        return Ok(folded);
    }

    let mut leaves = extremum.leaves(&left);
    leaves.extend(extremum.leaves(&right));
    let pairs = (leaves.len() as u64).saturating_mul(leaves.len() as u64);
    reducer.spend(Cost::collection(pairs))?;

    let mut kept: Vec<Term> = Vec::new();
    let mut dropped = false;
    'leaves: for leaf in leaves {
        let mut at = 0;
        while at < kept.len() {
            let verdict = match compare(reducer, extremum.carrier, kept[at].clone(), leaf.clone())?
            {
                Comparison::Stuck | Comparison::Ne => {
                    tested(reducer, extremum.carrier, &kept[at], &leaf)?
                }
                decided => decided,
            };
            match extremum.lattice.keeps(verdict) {
                Kept::First => {
                    dropped = true;
                    continue 'leaves;
                }
                Kept::Second => {
                    dropped = true;
                    kept.remove(at);
                }
                Kept::Both => at += 1,
            }
        }
        kept.push(leaf);
    }
    if let [only] = kept.as_slice() {
        return Ok(Term::unwrap_or_clone(only.clone()));
    }

    match extremum.carrier {
        Carrier::Natural => stood::<Natural>(reducer, extremum, kept, dropped, [left, right]),
        _ => stood::<Integer>(reducer, extremum, kept, dropped, [left, right]),
    }
}

/// The tree `kept`, two leaves or more none of which answers for another, with the least literal offset they share stood outside it at the carrier's own type ([`Offset`]): each leaf less that offset, which none is below, the tree of them, and the offset added back. Where no leaf was `dropped` and the leaves share no offset, the node as it was written, over its reduced `operands`.
fn stood<O: Offset>(
    reducer: &mut impl Reducer,
    extremum: Extremum,
    kept: Vec<Term>,
    dropped: bool,
    [left, right]: [Term; 2],
) -> Result<Subterm, ReduceError> {
    let parts = kept.iter().map(O::read).collect::<Vec<_>>();
    let least = parts
        .iter()
        .map(|(offset, _)| offset)
        .min()
        .expect("a node has two operands, so at least two leaves stand")
        .clone();
    if !dropped && least.is_zero() {
        return Ok(Subterm::Intrinsic(extremum.node(left, right)));
    }

    reducer.spend(Cost::term(2).saturating_mul(kept.len() as u64))?;
    let tree = parts
        .into_iter()
        .map(|(offset, rest)| O::put(rest, &offset.less(&least)))
        .reduce(|tree, leaf| Term::intrinsic(extremum.node(tree, leaf)))
        .expect("a node has two operands, so at least two leaves stood before one was dropped");
    Ok(Term::unwrap_or_clone(O::put(tree, &least)))
}

/// The literal two literal operands fold to, charged by their sizes as every closed fold is.
fn folded(
    reducer: &mut impl Reducer,
    extremum: Extremum,
    left: &Term,
    right: &Term,
) -> Result<Option<Subterm>, ReduceError> {
    let least = extremum.lattice == Lattice::Meet;
    Ok(match extremum.carrier {
        Carrier::Natural => {
            let (Some(this), Some(that)) = (
                left.as_nat().and_then(|value| value.to_natural()),
                right.as_nat().and_then(|value| value.to_natural()),
            ) else {
                return Ok(None);
            };
            reducer.spend(operand_bound(this.bits(), that.bits()))?;
            let first = (this <= that) == least;
            Some(Term::unwrap_or_clone(match first {
                true => left.clone(),
                false => right.clone(),
            }))
        }
        _ => {
            let (Some(this), Some(that)) = (left.as_int(), right.as_int()) else {
                return Ok(None);
            };
            reducer.spend(operand_bound(this.bits(), that.bits()))?;
            let first = (this <= that) == least;
            Some(Term::unwrap_or_clone(match first {
                true => left.clone(),
                false => right.clone(),
            }))
        }
    })
}

/// What the lattice forces of `left` against `right`, each a reduced term of `carrier`: a `min` is at most each of its leaves and at least what is at most all of them, and a `max` the mirror, each read over the verdicts the plain comparison reaches of the leaves (`curios-algebra`'s `Lattice::below` and `Lattice::above`). `Stuck` where neither side is a `min` or a `max` under a literal offset, or the leaves' verdicts force nothing.
///
/// Each verdict asked is of a leaf, a strict subterm of the side it stands in, so the reading ends, and each is asked of `asked`, the comparison this one is part of.
pub fn lattice_verdict(
    reducer: &mut impl Reducer,
    asked: &mut Asked,
    carrier: Carrier,
    left: &Term,
    right: &Term,
) -> Result<Comparison, ReduceError> {
    let forward = at_most(reducer, asked, carrier, left, right)?;
    if forward == Some(Comparison::Lt) {
        return Ok(Comparison::Lt);
    }
    let backward = at_most(reducer, asked, carrier, right, left)?;
    Ok(match (forward, backward) {
        (_, Some(Comparison::Lt)) => Comparison::Gt,
        (Some(_), Some(_)) => Comparison::Eq,
        (Some(_), None) => Comparison::Le,
        (None, Some(_)) => Comparison::Ge,
        (None, None) => Comparison::Stuck,
    })
}

/// `Lt` or `Le` where the lattice forces `lower` at most `upper`, and `None` where it forces nothing.
fn at_most(
    reducer: &mut impl Reducer,
    asked: &mut Asked,
    carrier: Carrier,
    lower: &Term,
    upper: &Term,
) -> Result<Option<Comparison>, ReduceError> {
    for lattice in [Lattice::Meet, Lattice::Join] {
        let extremum = Extremum { carrier, lattice };
        if extremum.operands(lower).is_some() {
            let leaves = extremum.leaves(lower);
            reducer.spend(Cost::collection(leaves.len() as u64))?;
            let mut verdicts = Vec::new();
            for leaf in leaves {
                verdicts.push(asked.verdict(reducer, carrier, leaf, upper.clone())?);
            }
            if let Some(forced) = lattice.below(&verdicts) {
                return Ok(Some(forced));
            }
        }
        if extremum.operands(upper).is_some() {
            let leaves = extremum.leaves(upper);
            reducer.spend(Cost::collection(leaves.len() as u64))?;
            let mut verdicts = Vec::new();
            for leaf in leaves {
                verdicts.push(asked.verdict(reducer, carrier, lower.clone(), leaf)?);
            }
            if let Some(forced) = lattice.above(&verdicts) {
                return Ok(Some(forced));
            }
        }
    }
    Ok(None)
}
