//! What proves a bound: the fill, [`trivially_inhabited`], which writes the one inhabitant a decided proposition has, and, where that has no answer, the procedure that proves it from the facts in scope.
//!
//! **The procedure writes a proof and elaborates it as written code is.** Both checkers recheck what it wrote, so a wrong proof is a term that does not check and the procedure's mistakes are refusals: nothing it adds is trusted. It changes no conversion rule, no refinement and no solving choice, and assigns only the hole it was asked about, with a term whose type is the hole's.
//!
//! **It runs only where the elaborator would otherwise report the bound, or the case a match leaves to no arm, and ahead of the fill for a bound in the right side of a `&&` or a `||`, on what stands outside it**: at a leaf no arm reaches, with its case's refinements live, as the matrix compiler enters it; at insertion, with the arm's refinements live, and at a parked bound's retry once its statement waits on nothing, and again as what its scope holds is solved, under the refinements its slot was born under — which is what re-validation judges a solution by, so a guard is a fact for a bound born in its arm and not for one born outside it. A bound waiting only on the slot a recursion's member is known by while the group is checked is asked at both, and stays parked if refused: the slot's solution is the body the bound sits in, and a proof from the facts is written over the member's name rather than its slot. It does not run after an item closes, which would lose the guards, since a guard here is a refinement and not a binder.
//!
//! **What it proves.**
//!
//! - A proposition a fact in scope states outright — a hypothesis, a proof field one level down, or a conjunct of a conjunction either of them or a live guard's true arm states, its heads opened or, where the search finds no proof either, its reduct read, whose statement converts with the bound with nothing solved: [`stated_by_a_fact`]. The fact is the proof, whatever the proposition is: a decision the linear view reads nothing in, or an inductive proposition the procedure never opens, such as an equation.
//! - A `Nat` or `Int` comparison that follows from the facts in scope ([`Reader`]) by linear arithmetic over the rationals, a strict integer fact strengthened to its successor, within the search's cap ([`refute`]): a `<` or a `<=` as it stands, a disequality through the equation its negation is, and an equality through the two cases its negation makes ([`negated`]), `Bool/not` of each read as the comparison true exactly where it fails, in a fact, a guard or the goal alike.
//! - Through the operations whose definitions are linear facts: a truncated subtraction through the case split `omega` makes and an `Int`'s `abs` through the split on its operand's sign, each opened only where the search needs it ([`plan`]) — a subtraction being asked first through what both of its cases state, so a sum of them that turns on no case opens none. A shift and a power are read as the atoms they are, at either carrier: a shift's bounds and that a power is positive are facts an author brings, `/std/Nat/shr/bounds`'s and `/std/Int/shr/bounds`'s and `/std/Nat/pow/positive`'s.
//! - Where linear arithmetic finds an assignment, through the products of pairs of facts and the negated goal, as `nlinarith` does, each two that the numbers they name tie together and to a product ([`multiply`]): what a multiplier that is no literal needs, `Nat/div_mod`'s among them. A case a split opens multiplies its own facts by them and by one another, so the fact a case adds — each order the disequality an equality goal is refuted through makes — enters a product as an order's negated goal does; and a case within a case by those of the one it stands in.
//! - Where the products leave one too, through the disequalities the scope states, each as the strict bound its sides' order makes of it ([`disequalities`]): `total / (n + m)` under `Holds(n != 0)`. Asked after the facts and their products, so a bound they prove is proved as it was before a disequality was read at all.
//! - Where all of those leave one, through the bounds the facts give over the integers alone: a row whose coefficients share a factor its constant does not, rounded where the values found break it, and split on ([`roundings`]): `2 * a != 3`, which no fact is needed for. A consequence no such bound gives is refused, as `omega` without its dark and grey shadows refuses it.
//! - Where every one of those leaves one, through the values a decision chooses, each read as the two it is chosen between, off what it computes to and under no name ([`choices`]): `Nat/min(x, y) <= x`, and a bound through a clamp a program wrote. Asked after them, since each such value doubles the cases.
//! - Where that leaves one too, through Euclid's two facts of the quotients and remainders met, `/std/Nat/DivMod/of`'s and `/std/Int/DivMod/of`'s ([`divisions`]): `x % 5 < 5`, and `code / 0x40 < 0x20` where `code < 0x800`. Read of a division whose quotient or remainder the values found give another number than it comes to, those the facts join to the bound first, and of [`DIVISIONS`] at most. By a divisor that is no literal the remainder's bound alone is, the other fact naming a product, and that one an author brings.
//! - Where every one of those leaves one, through the proof fields of the values the bound and the facts are read out of, at any depth, a local's name looked through ([`fields_beneath`]): the whole search again, with them.
//! - Where that leaves one too, through the statements that one of two decisions comes out one way, `a || b` where it holds and `a && b` where it fails, each a split whose cases the two are ([`disjunctions`]): the whole search again, over them. Asked after all of those, since a bound that turns on several is a case for each way they fall. One that runs out of the cap says so: the values found before it may be some the statement rules out.
//! - Where that leaves one too, through the laws units publish of the bound's unknowns, each one call over another, `List/length([..xs, x])` ([`laws()`]): the whole search again, with what each says as a fact.
//! - An empty proposition the facts refute: a bound at `False`, which is what `prove(@False)` asks for and what closes a leaf of a match no arm reaches.
//! - Anything at all where the facts refute each other, by taking apart what they prove of `False` ([`by_a_contradiction`]): asked last and once, of a bound whose refusal says that the facts were not searched.
//! - A conjunction of any of these, conjunct by conjunct, the proofs joined by `and/both` ([`conjoined`]), or, where the second needs the first, by a match on the first ([`halved`]). `&&`, `||` and `Bool/not` are read at the match each unfolds to, so a match a program writes itself is read as they are.
//! - An equation at a type that decides its equality, through the decision: `Eq()(a, b)` where `a == b` has a witness and the laws of that equality resolve is asked as `Holds(a == b)`, a bound of its own proved as any of these is, and answered by `Eql/Lawful`'s law over that proof ([`equated`]). Where none resolve, the refusal names them. A type with no witness, as `Flt`, states no decision, and its equation is read as any proposition the procedure reads nothing in.
//! - A term equal to itself, `Holds(a == a)`, by the one `==` its own comes to, as `a.one == a.one` is where the type holds one field, where nothing above proves it ([`by_its_part`]), and then by a law of the recursion being elaborated ([`equal_to_itself`]): the law may be the proof under way, so a proof the facts give, or a part's law, is taken ahead of it.
//! - An equation whose two sides convert with nothing solved, at any type, by `Eq/refl()`, where nothing above proves it ([`asked_last`]). One whose sides are one as written never comes here: it is the fill's.
//! - Any of these that no fact read as its arm holds it proves, from the facts of the arms as hypotheses, and from the conditions of a fact, an arm's or one the scope holds, that the search could not read apart, the proof a function of them applied where the bound stands ([`from_hypotheses`]).
//! - A match on a truth value that is one of the operators once its arms are computed, `a == yes(0)` where `yes(0)` is `true`, as that operator, where nothing above proves it ([`by_its_arms`]).
//! - A disjunction of comparisons, refuted whole: every side but the last read as failing and the last the goal, the proof split on each side in turn ([`disjoined`]). A side that is a match saying `||` or `Bool/not` is read as the operator.
//!
//! **A claim nothing of this proves is taken apart** ([`or_by_cases`]): the match it is stopped at is written for it, and the claim asked again in each arm; and two values it equates are shown to be one member by member.
//!
//! **A proof stands however a metavariable is solved, and a refusal does not.** The search reads the bound's statement and everything its scope holds, so a bound it refused is asked again while any of them holds a metavariable not yet solved ([`HeldFrames::terms`](crate::HeldFrames::terms)).
//!
//! **What failure is.** The bound's refusal, as the fill leaves it, naming the facts the procedure considered, those it could not read, and — where the search produced one — an assignment of the atoms that satisfies the facts and falsifies the goal, or, where a proof it wrote did not check, what the check said, or the call of the recursion being elaborated that no proof is checked over yet ([`Refusal`]).
//!
//! **What it is not.** The fill stays what its documentation says it is, a unique answer and no search. This procedure is a separate, fallible step after it.

mod cases;
use cases::*;
pub use cases::{CASES, Splitting};

mod facts;
use facts::*;
pub use facts::{Origin, conjoins, disjoins};

mod hypotheses;
use hypotheses::*;
pub use hypotheses::{equates_proofs, is_proof_of, proved_as};

mod indexed;
use indexed::*;

mod laws;
use laws::*;

mod rewriting;
use rewriting::*;
pub use rewriting::{holds_a_call, unfolded_where, unfolding, value_or_closed};

mod proof;
use proof::*;

mod report;
use report::*;
pub use report::{
    Again, Answer, Case, Conclusion, EqualCalls, Half, MemberName, MemberWanted, Noted, Refusal,
    Stands, ToldConditions, UnshownMember, Valued, equal_by_law,
};

mod search;
pub use search::Rational;
use search::*;

#[cfg(test)]
mod tests;

use {
    crate::{
        Atoms, Context, Error, Expectation, LinearForm, Mode, Monomial, Reported, called_at,
        convert, elaborate, enter_value_case, expect, is_prop, one_once_joined, reduce_with,
        resolves, unfolded_to, unfolded_with, zonk_solved_term_metas,
    },
    curios_common::{InfixOp, Plicity, Said, recurse},
    curios_core::{
        Apply, Build, Cost, Exhaustion, Field, Free, Global, Instance, Intrinsic, Probe, Proj,
        Subterm, Term, Universes,
    },
    curios_rules::WeakHeadHost,
    curios_surface::{Embed, EqlSyntax, Lowered, SyntaxName, embed},
    curios_tracing::{profile, sample},
};

/// What the procedure concluded about a bound.
pub enum Entailed {
    /// A proof of the bound, elaborated against it.
    Proved(Term),
    /// No proof, and why: what the report the hole becomes says beside the bound.
    Refused(Box<Refusal>),
}

/// What a bound asks for, read off its reduct.
enum Goal {
    /// `Holds(e)`: the decision `e` is `true`.
    Decision(Term),
    /// A proposition nothing proves, a decision that fails or a family with no constructor: the facts must refute each other.
    Absurd,
    /// `Holds(e)` of a disjunction `e`: refuted whole, its last side the goal and every other side's failure a fact.
    Disjunction(Disjunction),
}

/// What a proposition says of a decision, where it is the equation of one with `true`, as `Holds(b)` is.
enum Decision {
    /// The decision is `true`.
    Held,
    /// The decision is `false`, so the proposition has no proof.
    Refuted,
    /// The decision reduces to neither: as the equation states it, and as it reduces.
    Open { stated: Term, reduced: Term },
}

/// What `proposition`, in weak head normal form, says of a decision: `None` where it is no equation of one with `true`, which its right side says as it stands ([`stands_for_true`]). The decision alone is computed: an equation is in that form whatever its sides are.
fn read_decision(context: &mut Context, proposition: &Term) -> Result<Option<Decision>, Error> {
    let equality = Global::Authored(context.syntax().equality.family.authored());
    let Some([_, left, right]) = equation_of(equality, proposition) else {
        return Ok(None);
    };
    if !stands_for_true(context, right)? {
        return Ok(None);
    }
    let reduced = reduce_with(context, left)?;

    Ok(Some(match &*reduced {
        Subterm::Intrinsic(Intrinsic::Bool(true)) => Decision::Held,
        Subterm::Intrinsic(Intrinsic::Bool(false)) => Decision::Refuted,
        _ => Decision::Open {
            stated: left.clone(),
            reduced,
        },
    }))
}

/// Whether `side` is `true` as it stands: the value, or a name that stands for it, which a solved hole, a local a guard or a `let` gives its value, and a definition each are.
///
/// Names are followed and nothing else is computed. A hypothesis is read at every search its scope is in, so a side that is long to compute would otherwise be paid for by a bound that has nothing to do with it.
fn stands_for_true(context: &Context, side: &Term) -> Result<bool, Error> {
    let mut read = side.clone();
    loop {
        context.spend(Cost::STEP).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(side.clone(), refusal)
            })
        })?;
        let named = match &*read {
            Subterm::Intrinsic(Intrinsic::Bool(value)) => return Ok(*value),
            Subterm::Var(_) | Subterm::Metavar(_) => WeakHeadHost::stands_for(context, &read),
            Subterm::Instance(Instance { name, universes }) => {
                context.declared_value(name, universes)
            }
            _ => None,
        };
        match named {
            Some(value) => read = value,
            None => return Ok(false),
        }
    }
}

/// The goal `reduced` states, or `None` for a proposition the procedure reads nothing in.
fn goal_of(context: &mut Context, reduced: &Term) -> Result<Option<Goal>, Error> {
    Ok(match read_decision(context, reduced)? {
        Some(Decision::Open { reduced, .. }) => Some(Goal::Decision(reduced)),
        Some(Decision::Refuted) => Some(Goal::Absurd),
        Some(Decision::Held) => None,
        None => is_empty(context, reduced).then_some(Goal::Absurd),
    })
}

/// Whether `reduced` is a proposition with no constructor.
fn is_empty(context: &Context, reduced: &Term) -> bool {
    let Subterm::InductType(induct) = &**reduced else {
        return false;
    };

    context
        .induct_decl(&induct.name)
        .expect("a former a term in hand names is in hand")
        .constructor_order()
        .next()
        .is_none()
}

/// What [`trivially_inhabited`] makes of a proposition.
pub enum Trivial {
    /// Its proof.
    Proof(Term),
    /// No proof, and what the proposition reduced to: what a caller that mints a hole for an undischarged bound records for the report that hole becomes, where it tells a reader more than the bound does. A decision is named as the library names it, `False` where it fails and `Holds(b)` where it is open, and never as the equation either is.
    Reduct(Term),
}

/// The canonical inhabitant of `type_`, when it has exactly one and no argument is needed to build it, or the reflexivity it states.
///
/// **An equality of a term with itself is proved as written**, a decision by `Eql/Lawful`'s `refl` and an equation by `Eq/refl()` ([`equal_to_itself`]), before the proposition is reduced: `Holds(length(xs) == length(xs))` reads no list, here or in the certifier. Not by a law of the recursion being elaborated, which may be the very proof under way: [`entail`] asks that one, last.
///
/// **This is not proof search.** The answer is unique, so there is no choice to make, nothing to backtrack over, and no incompleteness to reason about — it is the introduction-side counterpart of the singleton condition `singleton_eliminable` applies to elimination, and of proof irrelevance, which already holds that every inhabitant of a proposition is interchangeable. This rule only says that where exactly one exists and it takes no arguments, the elaborator may write it down.
///
/// Recognised narrowly: the goal must reduce to the equation of a decision with `true`, and the decision to `true` ([`read_decision`]). That covers every *decided* proposition, which is the whole family `/sys`'s preconditions are drawn from, however it is written. Another equation whose sides reduce to one term is the procedure's, asked last, since telling that they do may compute them whole; and a user's own single-nullary-constructor proposition is not discharged.
///
/// A *spent* budget is not an answer. A decision failing to reach `true` because it ran out of steps is not evidence that the proposition is untrue, so the failure propagates instead of collapsing into `None`: the caller's fallback mints a hole, and a hole minted here reports as an uninferred implicit against a caller who may well have established the bound. That reads as the user's fault at the argument rather than as the resource limit it is, and it is the one place where an exhausted budget could be mistaken for a judgment.
///
/// **A search beside it, not in it.** Where this answers nothing, [`entail`] may still prove the bound from the facts in scope — a separate, fallible step with its own contract, after which this remains a unique answer or none.
pub fn trivially_inhabited(context: &mut Context, type_: &Term) -> Result<Trivial, Error> {
    if let Some(proof) = equal_to_itself(context, type_, LawOf::Another)? {
        return Ok(Trivial::Proof(proof));
    }
    let reduced = reduce_with(context, type_)?;

    Ok(match read_decision(context, &reduced)? {
        Some(Decision::Held) => Trivial::Proof(reflexivity_of(context, &reduced)),
        Some(Decision::Refuted) => {
            let empty = Global::Authored(context.syntax().proof.false_type.authored());

            Trivial::Reduct(Term::instance(empty, Universes::default()))
        }
        // One written as an equation is handed on as it is written.
        Some(Decision::Open { stated, .. }) if !matches!(&**type_, Subterm::InductType(_)) => {
            Trivial::Reduct(held_as(context, &stated))
        }
        Some(Decision::Open { .. }) | None => Trivial::Reduct(reduced),
    })
}

/// `Eq/refl()` of the equation `reduced`, whose left side comes to its right as it is written: at the instance the equation stands at, its two arguments written, so nothing of it is left to solve.
fn reflexivity_of(context: &Context, reduced: &Term) -> Term {
    let Subterm::InductType(equation) = &**reduced else {
        unreachable!("reflexivity is asked of an equation");
    };
    let refl = Global::Authored(context.syntax().equality.refl.authored());

    Term::apply_marked(
        Term::instance(refl, equation.universes.clone()),
        [
            (Plicity::Implicit, equation.params[0].clone()),
            (Plicity::Implicit, equation.indices[1].clone()),
        ],
    )
}

/// Whether `reduct`, what a bound reduced to ([`Trivial::Reduct`]), is a proposition nothing proves: the library's `False`, or a family with no constructors, as `/std/Cli/Refused` names a declaration's problems. A bound no proof discharges, whatever the facts in scope, so its report advises writing none.
pub fn reduces_to_false(context: &Context, reduct: &Term) -> bool {
    match &**reduct {
        Subterm::Instance(named) => {
            named.name == Global::Authored(context.syntax().proof.false_type.authored())
        }
        Subterm::InductType(family) => context
            .induct_decl(&family.name)
            .is_some_and(|family| family.constructors().is_empty()),
        _ => false,
    }
}

/// The decision `reduced` states is `true`, or `None` where it states none still open.
fn decision_of(context: &mut Context, reduced: &Term) -> Result<Option<Term>, Error> {
    Ok(match goal_of(context, reduced)? {
        Some(Goal::Decision(decision)) => Some(decision),
        Some(Goal::Absurd | Goal::Disjunction(_)) | None => None,
    })
}

/// A proof of `bound`, whose reduct `reduced` the fill found no inhabitant in, from the facts in scope — under whatever refinements are live, which the caller has made the ones a solution for the bound's slot is judged under.
///
/// An exhausted budget propagates: running out is not evidence the bound is false, and collapsing it into a refusal would report the author's fault at the argument for what is the resource limit. A guard is read on allowances of its own ([`Guards`]): the search goes on without one that runs out, and is made again on more only where it proves nothing so. A refusal that names a guard still not computed is the budget's too ([`Refusal::uncomputed`]).
///
/// **A refused search leaves nothing behind.** The statements it elaborates solve metavariables of their own, which a proof is written over and a refusal is not. Kept, they would say that something moved each time a refused bound is asked again, and the drain, which asks until nothing does, would not end. What the refusal shows of them is materialized before they are undone.
///
/// Asked by a program or in a case, and not by a search for something else, a bound this refuses is proved by cases where it can be ([`or_by_cases`]). That is asked last: whether the scope contradicts itself is one search where the cases are one each, and in each it is asked again, over what the case adds.
pub fn entail(context: &mut Context, bound: &Term, reduced: &Term) -> Result<Entailed, Error> {
    let entailed = match entail_part(context, bound, reduced)? {
        Entailed::Refused(refusal) => by_a_contradiction(context, bound, refusal)?,
        proved => proved,
    };

    or_by_cases(context, bound, entailed)
}

/// [`entail`], of a bound another is proved by: a conjunct, the decision of an equation, a bound as it reads computed or over hypotheses. Whether the scope contradicts itself is asked once, of the bound whole ([`by_a_contradiction`]).
fn entail_part(context: &mut Context, bound: &Term, reduced: &Term) -> Result<Entailed, Error> {
    let guards = Guards::up_to_the_budget(context);

    entailed(context, bound, reduced, true, guards)
}

/// What the facts in scope contradicting one another makes of `bound`, which the procedure refused with `refusal`: a proof, by taking apart what they prove of `False` ([`contradiction`]), or the refusal. No value reaches such a place, so what is asked there follows whatever it is, a claim the search reads nothing in among them.
///
/// - **Asked only where the refusal says that the facts were not searched.** A comparison is proved by refuting its negation beside them, which finds what they refute without it.
/// - **Asked last, once, and of the bound whole**, but of two conditions the second of which needs the first, where each asks it of itself: so what a fact proves is proved as it was, and the scope, which is one for every part of the bound, is read once more and no oftener.
/// - **Asked once nothing the bound or its scope holds waits**, a refused bound being asked again as each metavariable is solved, and never inside an asking of the procedure's own.
/// - **Asked by an attempt that may stand.** One that read a declaration before it finished is made again whatever it comes to ([`Context::need`]), as often as it meets another, and is refused what a value of that declaration may prove outright.
/// - **On a budget of its own**, as large as a declaration's, since it only helps. A run out is told ([`Conclusion::Unfinished`]), and so is a bound of its own that the search stopped at ([`Refusal::leave_cut_short`]). In a case of a claim it is on what the claim's cases have, which is all they may take together.
fn by_a_contradiction(
    context: &mut Context,
    bound: &Term,
    mut refusal: Box<Refusal>,
) -> Result<Entailed, Error> {
    let unsearched = matches!(
        refusal.conclusion(),
        Conclusion::Unsearched | Conclusion::Lawless(_)
    );
    let within = context.entailing() || context.asking_again() || context.is_on_hypotheses();
    if !unsearched || within || !context.needs_nothing() {
        return Ok(Entailed::Refused(refusal));
    }
    let frames = context.hold_frames();
    if context.any_unsolved_past_its_group(frames.terms().chain([bound])) {
        return Ok(Entailed::Refused(refusal));
    }
    if asked_by_halves(context, bound)? {
        return Ok(Entailed::Refused(refusal));
    }

    let around = context.set_noted(Noted::default());
    let ask = |context: &mut Context| {
        let refuted = match contradiction(context)? {
            Entailed::Proved(refuted) => refuted,
            refused => return Ok(refused),
        };
        let proof = eliminate(context, embed(&refuted));

        Ok::<_, Error>(match submit(context, &proof, bound)? {
            Some(proof) => Entailed::Proved(proof),
            None => Entailed::Refused(Box::default()),
        })
    };
    let in_a_case = context.splitting().is_some();
    let proved = context.kept_where(
        |context| beside_the_budget(context, ask),
        |proved| matches!(proved, Entailed::Proved(_)),
    );
    let mut entailed = match proved {
        Ok(Entailed::Refused(searched)) => {
            refusal.leave_cut_short(*searched);

            Ok(Entailed::Refused(refusal))
        }
        Err(error) if error.is_exhausted() && !in_a_case => {
            Ok(Entailed::Refused(Box::new(refusal.unfinished())))
        }
        proved => proved,
    };
    leave_noted(context, around, &mut entailed);

    entailed
}

/// Whether `bound` is two conditions the second of which needs the first, and is taken apart: each is then a claim of its own ([`half_proved`]), which asks by itself whether the facts contradict one another.
fn asked_by_halves(context: &mut Context, bound: &Term) -> Result<bool, Error> {
    if !is_taken_apart(context, bound) {
        return Ok(false);
    }
    let Some(decision) = held(context, bound)? else {
        return Ok(false);
    };

    Ok(leaning(context, &decision)?.is_some())
}

/// What `ask`, a question that only helps, answers on a budget of its own, as large as a declaration's; in a case of a claim, on what the claim's cases have, which is all they may take together.
fn beside_the_budget<R>(context: &mut Context, ask: impl FnOnce(&mut Context) -> R) -> R {
    match context.splitting().is_some() {
        true => ask(context),
        false => context.aside_whole(ask),
    }
}

/// What asking the facts in scope where the context stands for `False` comes to: a proof of it where they contradict one another, or the search's refusal, which says nothing where `False` is not to be named there.
fn contradiction(context: &mut Context) -> Result<Entailed, Error> {
    profile!("entailment::contradiction");
    let unasked = || Ok(Entailed::Refused(Box::default()));
    let empty = context.syntax().proof.false_type;
    if !in_scope(context, &[empty]) {
        return unasked();
    }
    let Some(stated) = stated(context, &global(empty))? else {
        return unasked();
    };
    let Trivial::Reduct(reduced) = trivially_inhabited(context, &stated)? else {
        return unasked();
    };

    entail_part(context, &stated, &reduced)
}

/// [`entail`], made once, each guard read on `allowance`, and not asked again with the facts of its arms as hypotheses: for a question whose asker has guards of its own to ask between one search and the next, a case no arm takes, and asks it again after the last ([`entail_again`]).
pub fn entail_within(
    context: &mut Context,
    bound: &Term,
    reduced: &Term,
    allowance: u64,
) -> Result<Entailed, Error> {
    entailed(context, bound, reduced, true, Guards::once(allowance))
}

/// `refused`, what the last [`entail_within`] of `bound` came to, or what asking the bound again with the facts of its arms as hypotheses makes of it. Once and not at each search: the facts are the same at every one, and so is the allowance they are asked on.
pub fn entail_again(
    context: &mut Context,
    bound: &Term,
    refused: Entailed,
) -> Result<Entailed, Error> {
    let entailment = context.open_entailment(bound);
    let around = context.set_noted(Noted::default());
    let mut entailed = context.searching(|context| asked_again(context, bound, refused));
    leave_noted(context, around, &mut entailed);
    context.close_entailment(entailment, &mut entailed);

    entailed
}

/// [`entail`], of a question a derived law asks ([`MetavarOrigin::Law`](curios_core::MetavarOrigin::Law)): the law under way, at the value the question is of, is the question, so it is no answer to it. A part of the question is a bound like any other.
pub fn entail_law(context: &mut Context, bound: &Term, reduced: &Term) -> Result<Entailed, Error> {
    let guards = Guards::up_to_the_budget(context);

    entailed(context, bound, reduced, false, guards)
}

/// [`entail`], its guards read as `guards` says, and with a law of the recursion being elaborated for an answer where `by_this_law`.
///
/// Whatever comes back to it comes back through here: each half of a conjunction, the one `==` a term's own comes to, a bound with its arms computed. A program nests each as deep as it likes, so all of them are asked on a stack that grows. Each is asked for the sake of the bound around it, so none is taken apart by itself ([`Context::searching`]).
fn entailed(
    context: &mut Context,
    bound: &Term,
    reduced: &Term,
    by_this_law: bool,
    guards: Guards,
) -> Result<Entailed, Error> {
    recurse(|| {
        context.searching(|context| proved_or_refused(context, bound, reduced, by_this_law, guards))
    })
}

/// [`entailed`], on the stack at hand.
fn proved_or_refused(
    context: &mut Context,
    bound: &Term,
    reduced: &Term,
    by_this_law: bool,
    mut guards: Guards,
) -> Result<Entailed, Error> {
    profile!("entailment::entail");
    let entailment = context.open_entailment(bound);
    let around = context.set_noted(Noted::default());
    // Whoever reads the guards again itself asks the bound again itself.
    let asks_again = guards.reads_to_the_last();
    let mut entailed = loop {
        // `None` where the guards are to be read on more, nothing this reading solved left behind.
        let read = context.kept_where(
            |context| {
                let (searched, left) = context.reading_calls(guards.allowance(), |context| {
                    searched(context, bound, reduced, &mut guards)
                });
                guards.leave_calls(left);
                let mut refusal = match searched? {
                    Entailed::Refused(refusal) => refusal,
                    proved => return Ok(Some(proved)),
                };
                if guards.read_on_more(context) {
                    return Ok(None);
                }
                refusal.leave_calls(guards.take_calls());
                if let Some(uncomputed) = guards.take_uncomputed() {
                    refusal.leave_uncomputed(uncomputed);
                }
                // A fact and an atom are written as the statement they were read from states them, where a metavariable elaboration has since solved may still stand — an operator's witness in a local definition's annotation among them: substituted, as it is in the bound the report names above it.
                for term in refusal.terms_mut() {
                    term.rewrite(|held| zonk_solved_term_metas(context, held));
                }

                Ok(Some(Entailed::Refused(refusal)))
            },
            |read| matches!(read, Some(Entailed::Proved(_))),
        );
        if let Some(entailed) = read.transpose() {
            break entailed;
        }
    };
    if by_this_law && matches!(entailed, Ok(Entailed::Refused(_))) {
        match asked_last(context, bound) {
            Ok(Some(proof)) => entailed = Ok(Entailed::Proved(proof)),
            Ok(None) => {}
            Err(error) => entailed = Err(error),
        }
    }
    if asks_again {
        entailed = entailed.and_then(|entailed| asked_again(context, bound, entailed));
    }
    leave_noted(context, around, &mut entailed);
    context.close_entailment(entailment, &mut entailed);

    entailed
}

/// End a search that came to `entailed`: where it was refused, its refusal says what the search met ([`Noted`]), and so does the search it was made inside of, `around` being what that one had met before it. One that proved its bound needed nothing it was denied, and no proof that did not check.
fn leave_noted(context: &Context, around: Noted, entailed: &mut Result<Entailed, Error>) {
    let noted = context.set_noted(around);
    if let Ok(Entailed::Refused(refusal)) = entailed {
        refusal.leave_noted(noted);
        context.note(refusal.noted_outside());
    }
}

/// `entailed`, what a search for `bound` came to, or where that was a refusal what asking the bound again with the facts of its arms as hypotheses makes of it ([`from_hypotheses`]), and then with its own arms computed ([`by_its_arms`]): a proof, or the refusal with what the first of the two came to.
///
/// A search that ran out of its cap is refused for what it costs, and is not made again. A conjunct's refusal has been asked again as that conjunct, and its conjunction is refused with it; a decision's says nothing of the equation it was asked for, which a fact may state.
fn asked_again(
    context: &mut Context,
    bound: &Term,
    mut entailed: Entailed,
) -> Result<Entailed, Error> {
    if let Entailed::Refused(refusal) = &mut entailed
        && !matches!(refusal.conclusion(), Conclusion::Exhausted)
        && !(refusal.conjunct().is_some() && refusal.again().is_some())
        && !context.entailing()
    {
        // On a reading of its own, as what follows is: a call it leaves is one the refusal names already, and told to the search this bound is a conjunct of would have that one made again for it, and so each around that.
        let (asked, _) = context.reading_calls(context.first_allowance(), |context| {
            from_hypotheses(context, bound, refusal)
        });
        if let Some(proof) = asked? {
            return Ok(Entailed::Proved(proof));
        }
    }
    // Not within an asking of its own, which has more to ask of the bound as it stands on the same allowance: what the bound is read as is asked again itself.
    if let Entailed::Refused(refusal) = &mut entailed
        && !context.entailing()
        && !context.asking_again()
    {
        let (computed, _) = context.reading_calls(context.first_allowance(), |context| {
            by_its_arms(context, bound)
        });
        match computed? {
            Some(Entailed::Proved(proof)) => return Ok(Entailed::Proved(proof)),
            // The bound may follow all the same, so its refusal says so.
            Some(Entailed::Refused(computed)) => {
                if let Some(again @ Again::RanOut(_)) = computed.again() {
                    refusal.asked_again(again);
                }
            }
            None => {}
        }
    }

    Ok(entailed)
}

/// What asking for the two conditions of `bound` comes to, where it is a conjunction whose second needs its first ([`leaning`]), as a check a program names is, `i < List/length(xs) && List/get(xs, i) == 0`: a proof, or the refusal of the one not proved. `None` where it is none, and where the two proofs prove no `bound`.
///
/// **The second is asked where the first holds, and nowhere else**, stating nothing outside that arm. So the two proofs are not joined by `and/both`, as [`conjoined`] joins those of two that stand, but by the match a reader writes, `match i < List/length(xs) | true => prove() | false => g end`, `g` being the proof of the first, which refutes the other arm.
///
/// **Asked after what reads the bound whole**, so one that a fact states, as it stands or once an equation is read, is proved by that fact.
fn halved(context: &mut Context, bound: &Term) -> Result<Option<Entailed>, Error> {
    let Some(decision) = held(context, bound)? else {
        return Ok(None);
    };
    let Some([first, second]) = leaning(context, &decision)? else {
        return Ok(None);
    };
    let stated = held_as(context, &first);
    let at_false = match half_proved(context, Half::First, &first, &stated, None)? {
        Ok(proof) => zonk_solved_term_metas(context, &proof),
        Err(refusal) => return Ok(Some(Entailed::Refused(refusal))),
    };
    let case = Term::intrinsic(Intrinsic::Bool(true));
    let at_true = context.with_frame(|context| {
        enter_value_case(context, &first, &case)?;
        let stated = held_as(context, &second);
        let proof = under_first(context, &first, |context| {
            half_proved(context, Half::Second, &second, &stated, None)
        })?;

        Ok::<_, Error>(proof.map(|proof| zonk_solved_term_metas(context, &proof)))
    })?;
    let at_true = match at_true {
        Ok(proof) => proof,
        Err(mut refusal) => {
            let first = zonk_solved_term_metas(context, &first);
            refusal.leave_out(|from, _| {
                matches!(from, Origin::Guard { written, .. }
                    if zonk_solved_term_metas(context, written.held()) == first)
            });

            return Ok(Some(Entailed::Refused(refusal)));
        }
    };

    // Written as it is, none of its conditions under a name: what the second holds rests on the match on the first ([`conditions_named`]).
    let goal = Lowered::hole(context.mint_metavar());
    let joined = Lowered::bool_match(embed(&first), goal, embed(&at_false), embed(&at_true));
    let Some(proof) = proved_as(context, bound, joined)? else {
        return Ok(None);
    };
    context.credit(&proof);

    Ok(Some(Entailed::Proved(proof)))
}

/// A proof of `conjunct`, the `half` of a conjunction it is, as `stated` states it, or the refusal that names it. `refused` is what a search of it already came to, which is not made again.
///
/// It is a bound of its own, asked of the fill first as every bound is: conversion may decide it, as it decides `9216 <= 9216 + c`, where the conjunction it stands in was decided by neither. Of a claim that is taken apart it is a claim of its own too, proved by cases where nothing else proves it ([`or_by_cases`]).
fn half_proved(
    context: &mut Context,
    half: Half,
    conjunct: &Term,
    stated: &Term,
    refused: Option<Refusal>,
) -> Result<Result<Term, Box<Refusal>>, Error> {
    let entailed = match refused {
        Some(refused) => on_half(context, half, conjunct, |context| {
            or_by_cases(context, stated, Entailed::Refused(Box::new(refused)))
        })?,
        None => match trivially_inhabited(context, stated)? {
            Trivial::Proof(proof) => return Ok(Ok(proof)),
            Trivial::Reduct(reduct) => on_half(context, half, conjunct, |context| {
                match context.is_searching() {
                    true => entail_part(context, stated, &reduct),
                    false => entail(context, stated, &reduct),
                }
            })?,
        },
    };
    let refusal = match entailed {
        Entailed::Proved(proof) => return Ok(Ok(proof)),
        Entailed::Refused(refusal) => refusal,
    };
    let conjunct = zonk_solved_term_metas(context, conjunct);

    Ok(Err(Box::new(refusal.of_conjunct(half, &conjunct))))
}

/// What asking for `bound`, a decision that is a conjunction, a disjunction or a negation once its arms are computed ([`with_arms_computed`]), by that one comes to: a bound of its own, asked of the fill and then of this procedure. `None` where it is none, and where its proof does not prove `bound`. Without a proof nothing solved is left behind, as a refused search leaves nothing ([`entail`]).
///
/// **Asked after everything else.** Read so, `odd(n) == yes(0)` is `odd(n)`, and a fact that states it whole, whose own arms nothing computes, states no `odd(n)`. So the bound is first asked as it stands in every way there is of asking it. An equation proved through its decision has ways of its own, which come after this one and are left what it did not spend.
fn by_its_arms(context: &mut Context, bound: &Term) -> Result<Option<Entailed>, Error> {
    context.kept_where(
        |context| as_computed(context, bound),
        |entailed| matches!(entailed, Some(Entailed::Proved(_))),
    )
}

/// [`by_its_arms`], with what it solved left in place.
fn as_computed(context: &mut Context, bound: &Term) -> Result<Option<Entailed>, Error> {
    let reduced = reduce_with(context, bound)?;
    let reduced = unfolded_with(context, &reduced)?;
    let Some(decision) = decision_of(context, &reduced)? else {
        return Ok(None);
    };
    let Some(computed) = with_arms_computed(context, &decision)? else {
        return Ok(None);
    };
    let stated = held_as(context, &computed);
    let proof = match trivially_inhabited(context, &stated)? {
        Trivial::Proof(proof) => proof,
        Trivial::Reduct(reduct) => match entail_part(context, &stated, &reduct)? {
            Entailed::Proved(proof) => proof,
            refused => return Ok(Some(refused)),
        },
    };

    Ok(submit(context, &embed(&proof), bound)?.map(Entailed::Proved))
}

/// What proves a `bound` the search refused, asked last so that what the facts prove they prove without it: of a term equal to itself, what proves its part so, then a law of the recursion being elaborated, which may be the proof under way and is none where it goes round, and then `Eq/refl()`, of an equation whose two sides convert with nothing solved.
fn asked_last(context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
    if let Some(proof) = by_its_part(context, bound)? {
        return Ok(Some(proof));
    }
    if !context.group_members().is_empty()
        && let Some(proof) = equal_to_itself(context, bound, LawOf::ThisRecursion)?
    {
        return Ok(Some(proof));
    }
    if let Some(Headed::Equation(_, left, right)) = headed(context, bound)?
        && converted(context, &left, &right, bound)?
    {
        return reflexive(context, bound);
    }
    Ok(None)
}

/// The proof of `bound`, that a term equals itself, by the one `==` its own comes to, `a.one == a.one` of `a == a` ([`unfolded_to`]): a bound of its own, asked of the fill and then of this procedure, as each conjunct is where it comes to more than one ([`conjoined`]). `None` where `bound` states anything else, where what it comes to is no `==` of a term with itself, and where nothing proves that.
fn by_its_part(context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
    let Some(Headed::Decision(decision)) = headed(context, bound)? else {
        return Ok(None);
    };
    let decision = zonk_solved_term_metas(context, &decision);
    let equality = Global::Authored(context.syntax().eql.eql.concept.authored());
    let compared = |decision: &Term| compared_with_itself(equality, decision).is_some();
    if !compared(&decision) {
        return Ok(None);
    }
    let part = unfolded_to(context, &decision, compared).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(decision.clone(), refusal)
        })
    })?;
    let Some(part) = part else {
        return Ok(None);
    };
    let Some(stated) = holding(context, bound, &part)? else {
        return Ok(None);
    };
    let proof = match trivially_inhabited(context, &stated)? {
        Trivial::Proof(proof) => proof,
        Trivial::Reduct(reduct) => match entail_part(context, &stated, &reduct)? {
            Entailed::Proved(proof) => proof,
            Entailed::Refused(_) => return Ok(None),
        },
    };

    submit(context, &embed(&proof), bound)
}

/// The search [`entail_part`] makes, with what it elaborated on the way left in place.
fn searched(
    context: &mut Context,
    bound: &Term,
    reduced: &Term,
    guards: &mut Guards,
) -> Result<Entailed, Error> {
    if context.entailing() {
        return Ok(Entailed::Refused(Box::default()));
    }
    // The bound's reduct is handed over under the library's name for it ([`Trivial::Reduct`]), so it is reduced to the equation that is, which its decision and a conjunct's bound (`over`) are read off; and where reduction kept a call, as of a definition of a proposition, it is read at the stuck `match` that unfolds to.
    let reduced = reduce_with(context, reduced)?;
    let reduced = &unfolded_with(context, &reduced)?;
    // What the search reads in the bound, where it reads anything: a fact that states the bound proves it either way.
    let goal = goal_of(context, reduced)?;
    // The decision as the bound spells it, which the proof is written over where the bound's reduct is only read.
    let stated = held(context, bound)?;
    // A conjunction is proved conjunct by conjunct, each by this procedure, and the proofs joined as a reader would join them.
    if let Some(Goal::Decision(decision)) = &goal
        && let Some(halves) = conjunction(context, stated.as_ref().unwrap_or(decision))?
    {
        return conjoined(context, bound, reduced, &halves.first, &halves.second, None);
    }
    // An equation at a type that decides its equality is proved as the decision is, and crossed by the laws of that equality.
    if goal.is_none()
        && let Some(entailed) = equated(context, bound, reduced)?
    {
        return Ok(entailed);
    }
    // A disjunction is refuted whole, as `omega` refutes a goal's negation: the sides' failures are read together and the proof splits on each side in turn.
    let goal = match goal {
        Some(Goal::Decision(decision)) => {
            match disjunction(context, stated.as_ref().unwrap_or(&decision))? {
                Some(tree) => Some(Goal::Disjunction(tree)),
                None => Some(Goal::Decision(decision)),
            }
        }
        goal => goal,
    };

    let entailed = context.with_entailing(|context| -> Result<Entailed, Error> {
        if let Some(entailed) = stated_by_a_fact(context, bound, StatedBy::Heads, guards)? {
            return Ok(entailed);
        }
        let (refused, left) = match &goal {
            Some(goal) => match linear(context, goal, stated.as_ref(), bound, guards)? {
                Linear::Answered(Entailed::Refused(refusal)) => (refusal, None),
                Linear::Answered(proved) => return Ok(proved),
                Linear::Open(refusal, left) => (refusal, Some((goal, left))),
            },
            None => (Box::default(), None),
        };
        // After the search, so a bound proved without a fact's reduct costs nothing for it.
        if let Some(entailed) = stated_by_a_fact(context, bound, StatedBy::Reduct, guards)? {
            return Ok(entailed);
        }
        // Last, so a bound proved without the fields beneath its facts' values, and with no case of what they state of one of two things, is proved as it was.
        match left {
            Some((goal, left)) => beneath(context, goal, stated.as_ref(), bound, *left, refused),
            None => Ok(Entailed::Refused(refused)),
        }
    })?;
    // The binders the proof reads are used, though the author wrote no reference to them.
    if let Entailed::Proved(proof) = &entailed {
        context.credit(proof);
    }

    Ok(entailed)
}

/// The facts in scope a report names beside a bound that holds, each with where it came from: what the procedure reads of the hypotheses, their proof fields and the live guards, as a refusal names the facts it considered ([`considered`]).
pub fn facts_in_scope(context: &mut Context) -> Result<Vec<(Origin, Reported)>, Error> {
    profile!("entailment::facts_in_scope");
    // Each guard on as much as the report has, so one that never ends costs the report itself alone.
    let mut guards = Guards::once(context.budget());
    let facts = context.with_entailing(|context| {
        loop {
            let mut atoms = Atoms::default();
            if let Some(facts) = Reader::new(&mut atoms).collect(context, None, &mut guards)? {
                break Ok::<_, Error>(facts);
            }
        }
    })?;
    Ok(considered(&facts)
        .into_iter()
        .map(|(from, mut statement)| {
            statement.rewrite(|held| zonk_solved_term_metas(context, held));
            (from, statement)
        })
        .collect())
}

/// Whether the local `name`, assumed at `type_`, may give a search a fact: something it states ([`statements`]) is a proposition, which may be the bound itself, or at any sort a decision or an empty family, which the search reads.
pub fn states_a_fact(context: &mut Context, name: &Free, type_: &Term) -> Result<bool, Error> {
    states_one(context, name, type_, |_| true)
}

/// Whether the local `name`, assumed at `type_`, may give a search a fact a report names ([`states_a_fact`], [`Origin::is_reported`]): what a goal's scope lists though its reader wrote no name for it.
pub fn states_a_told_fact(context: &mut Context, name: &Free, type_: &Term) -> Result<bool, Error> {
    states_one(context, name, type_, Origin::is_reported)
}

/// [`states_a_fact`], of the statements whose origin `among` takes.
fn states_one(
    context: &mut Context,
    name: &Free,
    type_: &Term,
    among: fn(&Origin) -> bool,
) -> Result<bool, Error> {
    for Statement { stated, origin, .. } in statements(context, name, type_)? {
        if !among(&origin) {
            continue;
        }
        if is_prop(context, &stated)? {
            return Ok(true);
        }
        let reduced = reduce_with(context, &stated)?;
        if goal_of(context, &reduced)?.is_some() {
            return Ok(true);
        }
    }

    Ok(false)
}

/// What the fact that states `bound` outright makes of it, its proof where that checks: the first hypothesis, whole or by a proof field one level down, or conjunct of a conjunction either states, in the order [`binders`] hands them, and then the first conjunct a live guard's true arm decides ([`conjuncts`], [`stated_by_a_guard`]), whose statement converts with the bound and checks against it.
///
/// **Conversion alone, and nothing solved.** A statement is put to the bound only where the two convert with no metavariable assigned, each level still open between them joined, so the step makes no solving choice: a bound still waiting on its subject is stated by no fact yet, and is asked again once the subject is known. Congruence and a fact's consequences are no part of it — within its fragment they are the linear half's, and past it the author's — but a conjunct is no consequence: a conjunction its heads open to, or its reduct is, states each conjunct as its own statement, at any type, as the linear half reads it for its comparisons. The reducts are read by an asking of their own ([`StatedBy`]), which leaves out the statements the first compared whole.
///
/// **Any proposition.** The bound need be nothing the search reads: a proposition is proof-irrelevant, so the fact that states it is as good a proof as any, and which fact is taken decides nothing.
///
/// **A proof that does not check ends the search.** The procedure wrote the fact's proof, so a check that refuses it is the procedure's mistake, answered as a refusal that says what the check said ([`Refusal::rejected`]), as a certificate's is: no later fact is asked in its place.
fn stated_by_a_fact(
    context: &mut Context,
    bound: &Term,
    stated_by: StatedBy,
    guards: &mut Guards,
) -> Result<Option<Entailed>, Error> {
    profile!("entailment::stated_by_a_fact");
    let about = truth_value_of(context, bound)?;
    let about = about.as_ref();
    // A value read by its fields states its own type as well, which only a bound that is a tuple's or a structure's can be.
    let reduced = reduce_with(context, bound)?;
    let by_fields =
        stated_by == StatedBy::Heads && matches!(layout(context, &reduced)?, Layout::Fields(..));
    for (name, type_) in binders(context) {
        if by_fields {
            let whole = itself(context, &name, &type_);
            if let Some(entailed) = stating(context, &whole, bound, about)? {
                return Ok(Some(entailed));
            }
        }
        for statement in statements(context, &name, &type_)? {
            if stated_by == StatedBy::Heads
                && let Some(entailed) = stating(context, &statement, bound, about)?
            {
                return Ok(Some(entailed));
            }
            for conjunct in conjuncts(context, &statement, stated_by)? {
                if let Some(entailed) = stating(context, &conjunct, bound, about)? {
                    return Ok(Some(entailed));
                }
            }
        }
    }
    let stated = stated_by_a_guard(context, stated_by, guards, |context, conjunct| {
        states(context, &conjunct.stated, bound, about)
    })?;
    match stated {
        Some(conjunct) => proved_by(context, &conjunct, bound).map(Some),
        None => Ok(None),
    }
}

/// What `statement` makes of `bound` where it states it ([`states`]): what [`proved_by`] answers.
fn stating(
    context: &mut Context,
    statement: &Statement,
    bound: &Term,
    about: Option<&Term>,
) -> Result<Option<Entailed>, Error> {
    match states(context, &statement.stated, bound, about)? {
        true => proved_by(context, statement, bound).map(Some),
        false => Ok(None),
    }
}

/// Whether one of `told`, what the conditions told of the facts in scope state ([`ToldConditions::standing`]), states `bound`: a search for it made here is told the same, and proves it by that one, so none is made.
pub fn stated_by_a_condition(
    context: &mut Context,
    told: &[Term],
    bound: &Term,
) -> Result<bool, Error> {
    if told.is_empty() {
        return Ok(false);
    }
    let about = truth_value_of(context, bound)?;
    for stated in told {
        if states(context, stated, bound, about.as_ref())? {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Whether `stated`, what a fact states, converts with `bound` with nothing solved.
///
/// **What both are about is asked first.** `about` is the truth value the bound says something of ([`truth_value_of`]), and a statement about another one is not the bound whatever it says: the other side of its equation may be anything to compute, and nothing asks for it.
fn states(
    context: &mut Context,
    stated: &Term,
    bound: &Term,
    about: Option<&Term>,
) -> Result<bool, Error> {
    if let Some(about) = about
        && let Some(value) = truth_value_of(context, stated)?
        && !converted(context, &value, about, bound)?
    {
        return Ok(false);
    }

    converted(context, stated, bound, bound)
}

/// The proof of `statement`, which states `bound`, checked against it, or what the check said where it refuses.
fn proved_by(
    context: &mut Context,
    statement: &Statement,
    bound: &Term,
) -> Result<Entailed, Error> {
    Ok(match check(context, &statement.proof, bound)? {
        Ok(proof) => Entailed::Proved(proof),
        Err(checked) => Entailed::Refused(Box::new(Refusal::of_unchecked(context, bound, checked))),
    })
}

/// Whether `this` and `that`, compared for a proof of `bound`, are one ([`one_once_joined`]), a join left to the check of the proof against the bound, which makes it as a line of the program would.
fn converted(context: &mut Context, this: &Term, that: &Term, bound: &Term) -> Result<bool, Error> {
    one_once_joined(context, this, that, false).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(bound.clone(), refusal)
        })
    })
}

/// A bound that is a conjunction, proved by a fact that states it whole or by a proof of each conjunct joined with `and/both` — the proof a reader writes, `Bool/and/both(a, b, prove(), prove())`. Each conjunct is a bound of its own, stated as `bound` states its decision where that opens to `Holds`, and otherwise as `reduced` is, the equation of its decision with `true`, over the conjunct. A conjunct not proved refuses the whole with its own refusal, which names it; with `and/both` out of scope the bound is refused as it would be with no procedure. `refused` is what a search of the whole came to, which is not made again of the half it was refused for.
fn conjoined(
    context: &mut Context,
    bound: &Term,
    reduced: &Term,
    first: &Term,
    second: &Term,
    refused: Option<&Refusal>,
) -> Result<Entailed, Error> {
    let both = context.syntax().conjunction.both;
    // Once: a guard too long to compute here states each conjunct as well, and the search for each reads it on more.
    let mut guards = Guards::once(context.first_allowance());
    let stated = context
        .with_entailing(|context| stated_by_a_fact(context, bound, StatedBy::Heads, &mut guards))?;
    let proof = match stated {
        Some(Entailed::Proved(proof)) => proof,
        Some(refused) => return Ok(refused),
        None => {
            if !in_scope(context, &[both]) {
                return Ok(Entailed::Refused(Box::default()));
            }
            let mut halves = Vec::with_capacity(2);
            for (half, conjunct) in [(Half::First, first), (Half::Second, second)] {
                let stated = match holding(context, bound, conjunct)? {
                    Some(stated) => stated,
                    None => over(reduced, conjunct),
                };
                let refused = refused.and_then(|refused| refused.of_half(half));
                let proof = match half_proved(context, half, conjunct, &stated, refused)? {
                    Ok(proof) => proof,
                    Err(refusal) => return Ok(Entailed::Refused(refusal)),
                };
                halves.push((stated, proof));
            }
            let decision = Term::intrinsic(Intrinsic::BoolType);
            let conjuncts = [first, second].map(|conjunct| (decision.clone(), conjunct.clone()));
            match applied(context, both, conjuncts.into_iter().chain(halves), bound)? {
                Ok(proof) => proof,
                Err(checked) => return Ok(Entailed::Refused(Box::new(Refusal::rejected(checked)))),
            }
        }
    };
    context.credit(&proof);
    Ok(Entailed::Proved(proof))
}

/// A bound that is an equation at a type that decides its equality, proved by a fact that states it or through the decision — the proof a reader writes, `Eql/Lawful/eq(a, b, prove())`: `Holds(a == b)` is a bound of its own, asked of the fill and then of this procedure, and the law of `Eql/Lawful` takes its proof to the equation. `None` where `reduced` is no equation, where the law is not in scope, and where `==` has no witness at the type, as at `Flt`: the equation is then read as any proposition the procedure reads nothing in.
fn equated(context: &mut Context, bound: &Term, reduced: &Term) -> Result<Option<Entailed>, Error> {
    let equality = Global::Authored(context.syntax().equality.family.authored());
    let Some([carrier, left, right]) = equation_of(equality, reduced) else {
        return Ok(None);
    };
    if !crossing_in_scope(context) {
        return Ok(None);
    }
    let mut guards = Guards::up_to_the_budget(context);
    if let Some(stated) = stated_whole(context, bound, &mut guards)? {
        return Ok(Some(stated));
    }
    let mut answered = through_its_decision(context, bound, [carrier, left, right])?;
    // What a guard states is an equation at `Bool` too, so one too long for the first reading may state this one, where its decision is proved by nothing.
    while matches!(answered, Some(Entailed::Refused(_))) && guards.read_on_more(context) {
        if let Some(stated) = stated_whole(context, bound, &mut guards)? {
            answered = Some(stated);
        }
    }

    Ok(answered)
}

/// What the fact that states `bound` outright, by its heads, makes of it, the binders its proof reads credited.
fn stated_whole(
    context: &mut Context,
    bound: &Term,
    guards: &mut Guards,
) -> Result<Option<Entailed>, Error> {
    let stated = context
        .with_entailing(|context| stated_by_a_fact(context, bound, StatedBy::Heads, guards))?;
    if let Some(Entailed::Proved(proof)) = &stated {
        context.credit(proof);
    }

    Ok(stated)
}

/// [`equated`], of an equation no fact read so far states.
fn through_its_decision(
    context: &mut Context,
    bound: &Term,
    [carrier, left, right]: [&Term; 3],
) -> Result<Option<Entailed>, Error> {
    // The decision, written as a program writes it and elaborated as one, its witness the one the sides' type resolves.
    let holds = context.syntax().proof.holds;
    let decision = Lowered::infix(InfixOp::Eql, embed(left), embed(right));
    let Some(decided) = stated(context, &Lowered::apply(global(holds), [decision]))? else {
        return Ok(None);
    };
    // Asked for before the decision is proved: without them a proof of it crosses to nothing, and the crossing written would be refused as the procedure's mistake.
    let Some(laws) = laws_at(context, carrier)? else {
        return Ok(None);
    };
    if !resolves(context, &laws, &embed(carrier))? {
        return Ok(Some(Entailed::Refused(Box::new(Refusal::lawless(laws)))));
    }
    let proof = match trivially_inhabited(context, &decided)? {
        Trivial::Proof(proof) => proof,
        Trivial::Reduct(reduct) => match entail_part(context, &decided, &reduct)? {
            Entailed::Proved(proof) => proof,
            Entailed::Refused(refusal) => return Ok(Some(Entailed::Refused(refusal))),
        },
    };
    let crossed = crossed(context, carrier, left, right, embed(&proof));
    Ok(Some(match check(context, &crossed, bound)? {
        Ok(proof) => {
            context.credit(&proof);
            Entailed::Proved(proof)
        }
        Err(checked) => Entailed::Refused(Box::new(Refusal::rejected(checked))),
    }))
}

/// The equation `left = right` at `carrier`, from `proof` that `left == right` holds: the law of `Eql/Lawful` applied as a program applies it, the crossing of an equation the procedure proves ([`equated`]), at whatever type, through the dictionary `==` resolves where it is asked; an equality a carrier's own `==` decides, which a fact states, is crossed through the laws the table holds at the carrier ([`Reader`]). The call names the type, which the law's witness is one at. Where it may be written is [`crossing_in_scope`]'s.
fn crossed(
    context: &Context,
    carrier: &Term,
    left: &Term,
    right: &Term,
    proof: Lowered,
) -> Lowered {
    Lowered::apply_marked(
        Lowered::registered_method(context.syntax().eql.lawful.eq),
        [
            (Plicity::Implicit, embed(carrier)),
            (Plicity::Explicit, embed(left)),
            (Plicity::Explicit, embed(right)),
            (Plicity::Explicit, proof),
        ],
    )
}

/// `Eql/Lawful(carrier)`, elaborated as a program writes it, so the dictionary its laws are of is the one `==` resolves at `carrier`: `None` where `==` has no witness there.
fn laws_at(context: &mut Context, carrier: &Term) -> Result<Option<Term>, Error> {
    let laws = global(context.syntax().eql.lawful.eq.concept);
    stated(context, &Lowered::apply(laws, [embed(carrier)]))
}

/// The type `dictionary`, a witness of `Eql`, is one at: the argument its type gives the concept.
fn carrier_of(context: &mut Context, dictionary: &Term) -> Result<Option<Term>, Error> {
    let typed = context.with_oracle(|context| elaborate(context, &embed(dictionary), Mode::Infer));
    let Some((_, type_)) = typed.probed()? else {
        return Ok(None);
    };
    Ok(match &*reduce_with(context, &type_)? {
        Subterm::StructType(concept) => concept.params.first().cloned(),
        _ => None,
    })
}

/// Whose law [`equal_to_itself`] proves a bound by.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LawOf {
    /// A finished declaration's, and `Eq/refl()`, which is no witness's.
    Another,
    /// The recursion's being elaborated, a lone witness's own among them: read through a member, which may be the proof the bound is asked for.
    ThisRecursion,
}

/// The proof of a bound that states a term equal to itself, its two sides one term as written, with nothing of the term computed: of `Holds(a == a)`, `Eql/Lawful`'s `refl` applied as a program applies it, and of `Eq()(a, a)`, at any type, `Eq/refl()`. One but for universe levels, since two occurrences of a declaration each take a level of their own, which no value reads and the proof's check joins: `length(xs)` beside `length(xs)` in the bound a `zip` of one list with itself asks. `None` where `bound` states anything else, and, of a decision, where the type has no laws in scope, as `Flt` has none, and where those in scope are of another dictionary than the bound's: what it reduces to answers it there.
///
/// The carrier is read off the dictionary `==` was resolved to, so the law's witness is asked for as [`crossed`]'s is, where it is born.
///
/// **Only by the law `of` names**, `None` where the one found is another's. An answer of `None` leaves nothing solved behind, as a refused search leaves nothing ([`entail`]).
fn equal_to_itself(context: &mut Context, bound: &Term, of: LawOf) -> Result<Option<Term>, Error> {
    context.kept_where(
        |context| {
            reflexivity(context, bound).map(|proof| {
                proof.filter(|proof| {
                    let own = read_through_a_member(context, proof);

                    own == (of == LawOf::ThisRecursion)
                })
            })
        },
        Option::is_some,
    )
}

/// Whether the dictionary `proof`, a call of a method, reads its method off names a member of the recursion being elaborated, as its witness or as a premise of it. What the method is handed is not asked: a value may name a member under another declaration's law.
fn read_through_a_member(context: &Context, proof: &Term) -> bool {
    let proof = zonk_solved_term_metas(context, proof);
    let method = match &*proof {
        Subterm::Apply(apply) => &apply.head,
        _ => &proof,
    };

    context
        .group_members()
        .iter()
        .any(|(_, member)| method.mentions_free(member))
}

/// The proof of `bound` ([`equal_to_itself`]), whosever law it is by.
fn reflexivity(context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
    let decision = match headed(context, bound)? {
        Some(Headed::Decision(decision)) => zonk_solved_term_metas(context, &decision),
        Some(Headed::Equation(_, left, right)) => {
            let [left, right] = [left, right].map(|side| zonk_solved_term_metas(context, &side));

            return match one_as_written(&left, &right) {
                true => reflexive(context, bound),
                false => Ok(None),
            };
        }
        None => return Ok(None),
    };
    let EqlSyntax { eql, lawful } = context.syntax().eql;
    let equality = Global::Authored(eql.concept.authored());
    let Some((dictionary, itself)) = compared_with_itself(equality, &decision) else {
        return Ok(None);
    };
    if !crossing_in_scope(context) {
        return Ok(None);
    }
    let Some(carrier) = carrier_of(context, dictionary)? else {
        return Ok(None);
    };
    let Some(laws) = laws_at(context, &carrier)? else {
        return Ok(None);
    };
    if !resolves(context, &laws, &embed(&carrier))? {
        return Ok(None);
    }
    let proof = Lowered::apply_marked(
        Lowered::registered_method(lawful.refl),
        [
            (Plicity::Implicit, embed(&carrier)),
            (Plicity::Explicit, embed(itself)),
        ],
    );
    as_spelled(context, &proof, bound)
}

/// The dictionary `decision` compares by and the term it compares, where it is a call of the method of `equality` on one term as written twice, `a == a`. `None` for any other.
fn compared_with_itself(equality: Global, decision: &Term) -> Option<(&Term, &Term)> {
    let Subterm::Apply(Apply { head, arguments }) = &**decision else {
        return None;
    };
    let Subterm::Proj(Proj {
        head: dictionary,
        field: Field::Struct(concept, _),
    }) = &**head
    else {
        return None;
    };
    match arguments.as_slice() {
        [left, right] if *concept == equality && one_as_written(&left.term, &right.term) => {
            Some((dictionary, &left.term))
        }
        _ => None,
    }
}

/// Whether `left` and `right` are one term as they are written, but for the levels their occurrences take.
fn one_as_written(left: &Term, right: &Term) -> bool {
    left.level_differences(right, |_| false, &()).is_some()
}

/// `Eq/refl()` as a proof of `bound`, an equation whose two sides are one. Whether a proof may name it is not asked: a bound that states an equation names `Eq`, which its constructor is declared with. `None` where the check refuses it, as where the levels of the two sides cannot be joined.
fn reflexive(context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
    let same = Lowered::apply(
        global(context.syntax().equality.refl),
        Vec::<Lowered>::new(),
    );

    context.kept_where(
        |context| {
            let checked = context
                .with_oracle(|context| {
                    elaborate(context, &same, Mode::Check(Expectation::own(bound.clone())))
                })
                .probed()?;

            Ok(checked.map(|(proof, _)| proof))
        },
        Option::is_some,
    )
}

/// Elaborate `candidate` as written code is and hold its type and `bound` one by an equation: [`check`]'s answer for a candidate that states the bound as it is spelled. A check subsumes the one type to the other, which reads both reduced before it reads them as written, so it would compute the term [`equal_to_itself`] leaves alone; an equation joins two spellings' levels first and is done. `None` where either half refuses, what the attempt solved undone.
fn as_spelled(
    context: &mut Context,
    candidate: &Lowered,
    bound: &Term,
) -> Result<Option<Term>, Error> {
    context.kept_where(
        |context| {
            let inferred = context
                .with_oracle(|context| elaborate(context, candidate, Mode::Infer))
                .probed();

            match inferred {
                Ok(Some((proof, type_))) => convert(context, &Term::type_ground(), &type_, bound)
                    .map(|one| one.then_some(proof))
                    .map_err(|error| {
                        Error::from_reduce(error, |refusal| {
                            Error::convert_exhausted(type_.clone(), bound.clone(), refusal)
                        })
                    }),
                Ok(None) => Ok(None),
                Err(error) => Err(error),
            }
        },
        Option::is_some,
    )
}

/// Whether [`crossed`] may be written: `Eql/Lawful` is a declaration the proof may name.
fn crossing_in_scope(context: &Context) -> bool {
    in_scope(context, &[context.syntax().eql.lawful.eq.concept])
}

/// `written`, a proposition or a proof as a program writes it, elaborated as one under the refinements live now: `None` where it does not elaborate, an `==` at a type with no witness among them. What it solved is kept where it elaborates and undone where it does not, as [`check`] keeps a candidate's.
fn stated(context: &mut Context, written: &Lowered) -> Result<Option<Term>, Error> {
    let inferred = inferred(context, written)?;

    Ok(inferred.map(|(statement, _)| statement))
}

/// [`stated`], beside its type.
fn inferred(context: &mut Context, written: &Lowered) -> Result<Option<(Term, Term)>, Error> {
    context.kept_where(
        |context| {
            let result = context.with_oracle(|context| elaborate(context, written, Mode::Infer));

            result.probed()
        },
        Option::is_some,
    )
}

/// Whether `written` elaborates where it stands ([`stated`]), with nothing left of the types its parts settled at: the statement goes nowhere, so nothing reads them, and a fact taken apart asks this of all that is left of it at every step.
fn elaborates(context: &mut Context, written: &Lowered) -> Result<bool, Error> {
    let recorded = context.checked_mark();
    let stands = stated(context, written)?.is_some();
    context.truncate_checked(recorded);

    Ok(stands)
}

/// `reduced`, the equation of a decision with `true`, over `decision` in place of the one it states.
fn over(reduced: &Term, decision: &Term) -> Term {
    let Subterm::InductType(equation) = &**reduced else {
        unreachable!("a bound that states a decision is the equation of it with `true`");
    };
    let mut equation = equation.clone();
    equation.indices[0] = decision.clone();

    Term::from(Subterm::InductType(equation))
}

/// What the search over the facts in scope came to.
enum Linear {
    /// A proof, or a refusal more facts are no way past: a goal it reads nothing in, a cap run out, a proof that did not check.
    Answered(Entailed),
    /// Values that satisfy the facts and falsify the goal, with what a search over more facts goes on from.
    Open(Box<Refusal>, Box<Left>),
}

/// A search that ended in values, as it stood before its first stage.
struct Left {
    atoms: Atoms,
    target: Option<Target>,
    facts: Facts,
}

/// What a search over some facts came to, nothing it wrote being checked.
enum Sought {
    /// The proof its certificate stands for, with the facts it was written over.
    Proof(Box<Unchecked>),
    Refused(Box<Refusal>),
}

/// A proof as written, which [`checked`] judges.
struct Unchecked {
    candidate: Lowered,
    facts: Facts,
}

/// The search `left` made again, with what the values its facts are read out of state by their own proof fields ([`fields_beneath`]), and where that leaves values too, with the cases of what its facts state of one of two decisions ([`disjunctions`]), and then with the laws of the bound's unknowns ([`laws()`]): the proof they give, and otherwise the refusal to report, which is `refused` where there is none of them.
///
/// **On a budget of its own**, but in a case of a claim ([`beside_the_budget`]): the bound may be proved yet, by what is asked of it once its scope is known, and a type that holds as many values as a numeral says would spend that first. A run out is no proof, and is told as what it is ([`Conclusion::Unfinished`]), since what is not read may rule out the values found without it. The proof it finds is checked on the declaration's, once the search has closed: the certifier checks every proof of a declaration on one budget, so a declaration that holds more of them than it can pay for is refused here first, as far as the two charge alike.
fn beneath(
    context: &mut Context,
    goal: &Goal,
    stated: Option<&Term>,
    bound: &Term,
    left: Left,
    refused: Box<Refusal>,
) -> Result<Entailed, Error> {
    let Left {
        mut atoms,
        target,
        mut facts,
    } = left;
    let target = target.as_ref();
    let mut unsaid = Vec::new();
    let in_a_case = context.splitting().is_some();
    let searched = beside_the_budget(context, |context| {
        let mut searched = None;
        if fields_beneath(context, &mut atoms, &mut facts, target)? {
            let mut facts = facts.clone();
            facts.leave_disjunctions();
            match sought(context, goal, stated, bound, &mut atoms, target, facts)? {
                Sought::Refused(refusal) if ended_in_values(&refusal) => {
                    searched = Some(Sought::Refused(refusal));
                }
                answered => return Ok(Some(answered)),
            }
        }
        let mut opened = false;
        while disjunctions(context, &mut atoms, &mut facts, target)? {
            opened = true;
            // The values a case names state facts by their own fields as the scope's do, and those may be of one of two decisions in turn.
            fields_beneath(context, &mut atoms, &mut facts, target)?;
        }
        if opened {
            let facts = facts.clone();
            match sought(context, goal, stated, bound, &mut atoms, target, facts)? {
                Sought::Refused(refusal) if ended_in_values(&refusal) => {
                    searched = Some(Sought::Refused(refusal));
                }
                answered => return Ok(Some(answered)),
            }
        }
        let laws = laws(context, &mut atoms, &mut facts, target)?;
        unsaid = laws.unsaid;
        if !laws.read {
            return Ok(searched);
        }
        sought(context, goal, stated, bound, &mut atoms, target, facts).map(Some)
    });
    let telling = |mut refusal: Box<Refusal>| {
        refusal.leave_unsaid(unsaid);

        Ok(Entailed::Refused(refusal))
    };

    match searched {
        Ok(Some(Sought::Proof(unchecked))) => {
            checked(context, goal, stated, bound, &atoms, &unchecked)
        }
        Ok(Some(Sought::Refused(refusal))) => telling(refusal),
        Ok(None) => telling(refused),
        Err(error) if error.is_exhausted() && !in_a_case => {
            Ok(Entailed::Refused(Box::new(refused.unfinished())))
        }
        Err(error) => Err(error),
    }
}

/// Whether the search `refusal` tells of ended in values, which alone are gone on from: one that ran out is no better off with more to read, and a proof that did not check is the procedure's mistake, which is said.
fn ended_in_values(refusal: &Refusal) -> bool {
    matches!(
        refusal.conclusion(),
        Conclusion::Counterexample(_) | Conclusion::Undecided
    )
}

/// The linear half: the goal and the facts read by one reader, the search over them and the negated goal, and the proof the certificate stands for. An absurd goal has no target and no negation: the facts must refute each other alone. Made again without a guard that ran out as it was read, what the reading before it solved undone.
fn linear(
    context: &mut Context,
    goal: &Goal,
    stated: Option<&Term>,
    bound: &Term,
    guards: &mut Guards,
) -> Result<Linear, Error> {
    loop {
        let answered = context.kept_where(
            |context| linear_over(context, goal, stated, bound, guards),
            Option::is_some,
        );
        if let Some(linear) = answered? {
            return Ok(linear);
        }
    }
}

/// [`linear`], over one reading of the scope: `None` where one of `guards` ran out in it.
fn linear_over(
    context: &mut Context,
    goal: &Goal,
    stated: Option<&Term>,
    bound: &Term,
    guards: &mut Guards,
) -> Result<Option<Linear>, Error> {
    let unread = || Ok(Some(Linear::Answered(Entailed::Refused(Box::default()))));
    let mut atoms = Atoms::default();
    let mut reader = Reader::new(&mut atoms);
    // A decision that is no `Nat` or `Int` comparison is not a goal of the fragment. The goal is read first, so its atoms are handed out before any fact's.
    let target = match goal {
        Goal::Decision(decision) => match reader.target(context, stated, decision)? {
            Some(target) => Some(target),
            None => return unread(),
        },
        Goal::Absurd => None,
        // Its last side is the goal and every other side's failure a fact, each read as a guard's false arm is; a side that is no comparison of the fragment leaves the disjunction no goal of it.
        Goal::Disjunction(tree) => {
            let entailment = context.syntax().entailment;
            if !in_scope(context, &[entailment.or_first, entailment.or_second]) {
                return unread();
            }
            let sides = tree.sides();
            let Some((&(last, _), others)) = sides.split_last() else {
                return unread();
            };
            let Some(target) = reader.target(context, Some(last), last)? else {
                return unread();
            };
            for &(side, case) in others {
                if !reader.failing(context, side, case)? {
                    return unread();
                }
            }
            Some(target)
        }
    };
    let Some(mut facts) = reader.collect(context, target.as_ref(), guards)? else {
        return Ok(None);
    };
    let left = facts.clone();
    // Read with the fields beneath, once every way a bound is proved without them has been asked.
    facts.leave_disjunctions();
    let searched = sought(
        context,
        goal,
        stated,
        bound,
        &mut atoms,
        target.as_ref(),
        facts,
    )?;
    Ok(Some(match searched {
        Sought::Proof(unchecked) => {
            Linear::Answered(checked(context, goal, stated, bound, &atoms, &unchecked)?)
        }
        Sought::Refused(refusal) if ended_in_values(&refusal) => {
            let facts = left;
            Linear::Open(
                refusal,
                Box::new(Left {
                    atoms,
                    target,
                    facts,
                }),
            )
        }
        Sought::Refused(refusal) => Linear::Answered(Entailed::Refused(refusal)),
    }))
}

/// The search over `facts` and the goal's negation, stage by stage, and the proof the certificate stands for, unchecked.
fn sought(
    context: &mut Context,
    goal: &Goal,
    stated: Option<&Term>,
    bound: &Term,
    atoms: &mut Atoms,
    target: Option<&Target>,
    mut facts: Facts,
) -> Result<Sought, Error> {
    // What a refutation sums beside the facts: the other order of a `<` or a `<=`, the equation's two bounds of a `!=`, and of an `==` nothing, its disequality being the first split.
    let negated = match target {
        Some(target) => negated(context, atoms, target, &mut facts)?,
        None => Vec::new(),
    };

    // Each stage searches under a cap of its own: the facts and their splits, their products, the disequalities, the roundings, the values a decision chooses, the products of what those read, what the divisions state. A stage asked where the one before it left an assignment says nothing of the bound by running out, so one that does is passed over, and the next reads what the stage before it read. Where none proves the bound, the report says that one ran out, unless a program takes the values left.
    let mut derived = Derived::default();
    // How what was multiplied is tied, by which a later stage multiplies what it ties: none where no product is asked for, or where they ran out.
    let mut groups = None;
    // How it was tied where products were first asked for, by which the last stage multiplies what the others read.
    let mut asked = None;
    // Whether the disequalities ran out, so that the values found may break one.
    let mut unread_apart = false;
    let searched = match staged(&facts, &negated, &mut derived) {
        Plan::Certified(certificate) => Ok(certificate),
        Plan::Exhausted => Err(SearchOutcome::Exhausted),
        // Where linear arithmetic finds an assignment, the facts' products are asked. The linear assignment is the one reported: a product search reads a product as an unknown, so its own assignment may be no values of the atoms at all.
        Plan::Satisfied(assignment) => {
            let Assignment {
                values,
                mut rounded,
            } = assignment;
            let mut left = Some(values);
            // The facts as the linear search read them, which the disequalities are read over where the products run out.
            let unmultiplied = facts.clone();
            // A bound asked again is asked for no product: a match hands over two bounds as a hypothesis where its arm's equation adds none, so the facts' pairs are many times those the first asking has multiplied.
            let mut multiplied = !context.asking_again()
                && multiply(context, atoms, &mut facts, &negated, &mut groups)?;
            let with_products = multiplied.then(|| staged(&facts, &negated, &mut derived));
            if matches!(with_products, Some(Plan::Exhausted)) {
                facts = unmultiplied;
                multiplied = false;
                groups = None;
            }
            asked = groups.clone();
            match with_products {
                Some(Plan::Certified(certificate)) => Ok(certificate),
                products @ (Some(Plan::Satisfied(_) | Plan::Exhausted) | None) => {
                    if let Some(Plan::Satisfied(assignment)) = products {
                        rounded = assignment.rounded;
                    }
                    // What the scope's disequalities add: read only where nothing above settles the search, so a bound the facts prove is proved as it was before a disequality was read at all.
                    let unread = facts.clone();
                    let apart = match disequalities(context, atoms, &mut facts, target)? {
                        true => {
                            let (plan, tied) = staged_later(
                                context,
                                atoms,
                                &mut facts,
                                &negated,
                                &mut groups,
                                &mut derived,
                            )?;
                            multiplied |= tied;
                            Some(plan)
                        }
                        false => None,
                    };
                    // A product is an unknown of its own to the search, so the atoms' values are those of a search over no product — and not the linear search's, which read none of what the later stages add and may give one the lie.
                    let values = |facts: &Facts, found, derived: &mut Derived| match multiplied {
                        true => valued(facts, &negated, derived),
                        false => Some(found),
                    };
                    let settled = match apart {
                        Some(Plan::Certified(certificate)) => Some(Ok(certificate)),
                        // Passed over, as the products are.
                        Some(Plan::Exhausted) => {
                            facts = unread;
                            facts.pass_over_disequalities();
                            unread_apart = true;
                            None
                        }
                        Some(Plan::Satisfied(assignment)) => {
                            left = values(&facts, assignment.values, &mut derived);
                            rounded = assignment.rounded;
                            None
                        }
                        None => None,
                    };
                    // Last, what only whole numbers refute, where the values found break a bound the facts give over them.
                    match settled {
                        Some(settled) => settled,
                        None => match roundings(
                            context,
                            atoms,
                            &mut facts,
                            &negated,
                            rounded,
                            &mut derived,
                        )? {
                            Some(Plan::Certified(certificate)) => Ok(certificate),
                            Some(Plan::Satisfied(assignment)) => {
                                let found = values(&facts, assignment.values, &mut derived);
                                Err(SearchOutcome::Counterexample(found))
                            }
                            Some(Plan::Exhausted) | None => {
                                Err(SearchOutcome::Counterexample(left))
                            }
                        },
                    }
                }
            }
        }
    };
    // After every other stage over these facts, the values a decision chooses, `Nat/min(a, b)` among them: a split a value, so asked of nothing the stages above prove.
    let searched = match searched {
        Err(SearchOutcome::Counterexample(found))
            if choices(context, atoms, &mut facts, target)? =>
        {
            let (searched, _) = searched_again(
                context,
                atoms,
                &mut facts,
                &negated,
                &mut groups,
                &mut derived,
                found,
            )?;

            searched
        }
        searched => searched,
    };
    // Then the products of what those stages read, with one another and with the facts that stood before them, of numbers tied already, which none of them asks for.
    let mut searched = searched_late(
        context,
        atoms,
        &mut facts,
        &negated,
        asked.as_ref(),
        &mut derived,
        searched,
    )?;
    // Last, what the divisions the values found break state, and again those the values that leaves break: each is read once, and [`DIVISIONS`] at most, so this ends. Every stage above was asked without them, so what those prove is proved as it was.
    let mut divided = false;
    let mut searched = loop {
        let found = match searched {
            Err(SearchOutcome::Counterexample(found)) => found,
            searched => break searched,
        };
        match divisions(context, atoms, &mut facts, target, found.as_deref())? {
            Divided::Read => divided = true,
            Divided::Nothing => break Err(SearchOutcome::Counterexample(found)),
            Divided::Capped(left) => {
                derived.capped.division = Some(left);
                break Err(SearchOutcome::Counterexample(found));
            }
        }
        let (again, ran_out) = searched_again(
            context,
            atoms,
            &mut facts,
            &negated,
            &mut groups,
            &mut derived,
            found,
        )?;
        // More facts are no way past a cap.
        if ran_out {
            break again;
        }
        searched = again;
    };
    // And the products once more, what the divisions state among them.
    if divided {
        searched = searched_late(
            context,
            atoms,
            &mut facts,
            &negated,
            asked.as_ref(),
            &mut derived,
            searched,
        )?;
    }
    // What the cap is set against: the rows one bound's stages derived, products and cases included.
    sample!("entailment::derived", derived.rows);
    let certificate = match searched {
        Ok(certificate) => certificate,
        Err(outcome) => {
            let outcome = match outcome {
                SearchOutcome::Counterexample(_) if unread_apart => {
                    SearchOutcome::Counterexample(None)
                }
                outcome => outcome,
            };
            let mut refusal = refusal(context, goal, stated, bound, atoms, &facts, outcome);
            if let Some(target) = target {
                refusal.leave_joining(&facts, target, atoms);
            }
            refusal.leave_capped(derived.capped);
            return Ok(Sought::Refused(Box::new(refusal)));
        }
    };
    // What the certificate proves: the bound, and of a disjunction its last side.
    let statement = match goal {
        Goal::Disjunction(_) => match target {
            Some(last) => case_of(context, embed(&last.decision), true),
            None => embed(bound),
        },
        Goal::Decision(_) | Goal::Absurd => embed(bound),
    };
    let written = match (
        goal,
        write(
            context,
            atoms,
            &facts,
            &statement,
            target,
            &negated,
            &certificate,
        )?,
    ) {
        (Goal::Disjunction(tree), Written::Proof(last)) => {
            Written::Proof(disjoined(context, tree, last, &facts.respelling()))
        }
        (_, written) => written,
    };
    let candidate = match written {
        // Each operand with the metavariables elaboration has solved substituted, and a recursive member's slot as its name: an operand as stated may still hold the metavariable an operator's witness resolved, and the proof writes its readings as the operands stated beside them where it names them (`Respelling`).
        Written::Proof(candidate) => {
            let mut embedded = Embed::default();

            candidate.map_core(|operand| embedded.embed(&zonk_solved_term_metas(context, operand)))
        }
        Written::Unwritten => {
            let outcome = SearchOutcome::Unwritten;
            let refusal = refusal(context, goal, stated, bound, atoms, &facts, outcome);
            return Ok(Sought::Refused(Box::new(refusal)));
        }
    };
    // What a written proof costs its checkers grows with its size: the nodes of each proof, as written and before either checks it.
    sample!("entailment::written", candidate.distinct_nodes());
    Ok(Sought::Proof(Box::new(Unchecked { candidate, facts })))
}

/// The proof `unchecked` holds, judged against `bound` on the declaration's budget, as the certifier judges it: a search may be on a budget of its own, and what it wrote is the declaration's.
fn checked(
    context: &mut Context,
    goal: &Goal,
    stated: Option<&Term>,
    bound: &Term,
    atoms: &Atoms,
    unchecked: &Unchecked,
) -> Result<Entailed, Error> {
    let Unchecked { candidate, facts } = unchecked;

    Ok(match check(context, candidate, bound)? {
        Ok(proof) => Entailed::Proved(proof),
        // A certificate whose proof does not check is the procedure's mistake, surfaced as the refusal it has to be and named as what it is.
        Err(said) => {
            let outcome = SearchOutcome::Rejected(said);
            Entailed::Refused(Box::new(refusal(
                context, goal, stated, bound, atoms, facts, outcome,
            )))
        }
    })
}

/// The refusal a search over `facts` that ended in `outcome` is.
///
/// What the search left is held, and what the report asks past it waits until a report is made ([`Refusal::show`]): a bound may be proved yet, by what is asked after the search or once its scope is known, and then nobody reads why this search refused it.
fn refusal(
    context: &mut Context,
    goal: &Goal,
    stated: Option<&Term>,
    bound: &Term,
    atoms: &Atoms,
    facts: &Facts,
    outcome: SearchOutcome,
) -> Refusal {
    let absurd = matches!(goal, Goal::Absurd);
    // The decision a guard would write, as the bound states it, so a guard is written as the claim is and never as its reduct, which unfolds what the claim names.
    let decided = match goal {
        Goal::Decision(decision) => Some(stated.unwrap_or(decision).clone()),
        Goal::Absurd | Goal::Disjunction(_) => None,
    };
    Refusal::of(context, bound, facts, atoms, outcome, absurd).of_goal(decided)
}

/// What the stages of a bound's search derived.
#[derive(Default)]
struct Derived {
    rows: usize,
    /// What they ran out of.
    capped: Capped,
}

/// One stage of a bound's search: `facts`, their splits and the negated goal's, under a cap of its own, what it derived added to `derived`.
fn staged(facts: &Facts, negated: &[Fact], derived: &mut Derived) -> Plan {
    let mut budget = DERIVED_ROWS;
    let plan = search(facts, negated, &mut budget);
    derived.rows += DERIVED_ROWS - budget;
    if matches!(plan, Plan::Exhausted) {
        derived.capped.rows = Some(DERIVED_ROWS);
    }
    plan
}

/// [`staged`], of a stage that comes after the products and has read more into `facts`: over them as they stand and, where that leaves values and what was read ties facts that were apart, over the products of those too ([`multiply`]). What the search came to, and whether `facts` gained a product by it.
///
/// Products that run out of the stage's rows are passed over, as the first ones are, and `groups` is then none, so no stage after it asks for more.
fn staged_later(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    groups: &mut Option<Groups>,
    derived: &mut Derived,
) -> Result<(Plan, bool), Error> {
    let plan = staged(facts, negated, derived);
    if groups.is_none() || !matches!(plan, Plan::Satisfied(_)) {
        return Ok((plan, false));
    }
    let apart = facts.clone();
    if !multiply(context, atoms, facts, negated, groups)? {
        return Ok((plan, false));
    }

    Ok(match staged(facts, negated, derived) {
        Plan::Exhausted => {
            *facts = apart;
            *groups = None;
            (plan, false)
        }
        tied => (tied, true),
    })
}

/// What the search comes to over `facts`, which gained some since `found` was left, and whether it ran out of its rows. It is passed over then, as every stage asked after an assignment is, and the report names `found` where it leaves no values of its own.
fn searched_again(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    groups: &mut Option<Groups>,
    derived: &mut Derived,
    found: Option<Vec<(Monomial, Rational)>>,
) -> Result<(Result<Certificate, SearchOutcome>, bool), Error> {
    let (plan, _) = staged_later(context, atoms, facts, negated, groups, derived)?;
    let assignment = match plan {
        Plan::Certified(certificate) => return Ok((Ok(certificate), false)),
        Plan::Exhausted => return Ok((Err(SearchOutcome::Counterexample(found)), true)),
        Plan::Satisfied(assignment) => assignment,
    };
    let values = valued(facts, negated, derived);
    let rounded = roundings(context, atoms, facts, negated, assignment.rounded, derived)?;
    let ran_out = matches!(rounded, Some(Plan::Exhausted));

    Ok(match rounded {
        Some(Plan::Certified(certificate)) => (Ok(certificate), false),
        Some(Plan::Satisfied(_) | Plan::Exhausted) | None => (
            Err(SearchOutcome::Counterexample(values.or(found))),
            ran_out,
        ),
    })
}

/// `searched`, what the search came to, or where that is values the proof the products of what its later stages read give, of numbers `asked` ties ([`multiply_late`]): none where no product was asked for. Products that prove nothing are taken back, and told of as what was found before them.
fn searched_late(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    asked: Option<&Groups>,
    derived: &mut Derived,
    searched: Result<Certificate, SearchOutcome>,
) -> Result<Result<Certificate, SearchOutcome>, Error> {
    let (Err(SearchOutcome::Counterexample(_)), Some(asked)) = (&searched, asked) else {
        return Ok(searched);
    };
    let apart = facts.clone();
    if multiply_late(context, atoms, facts, negated, asked.clone())?
        && let Plan::Certified(certificate) = staged(facts, negated, derived)
    {
        return Ok(Ok(certificate));
    }
    *facts = apart;

    Ok(searched)
}

/// The search over `facts` with a split on each bound they give over whole numbers that the values the search before it left break, `rounded` the first: one at a time, since the next values say which is worth opening, and under one cap, what it derived added to `derived`. `None` where there is no such bound to open.
///
/// **Each bound costs the cap a row**, beside the rows its search derives, so the stage ends whatever the bounds are. None is asked twice: the row it was rounded from refutes the case where it fails, and in the other the values keep it.
fn roundings(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    mut rounded: Option<LinearForm>,
    derived: &mut Derived,
) -> Result<Option<Plan>, Error> {
    let mut budget = DERIVED_ROWS;
    let mut last = None;
    while let Some(form) = rounded {
        if budget == 0 {
            last = Some(Plan::Exhausted);
            break;
        }
        budget -= 1;
        if !rounding(context, atoms, facts, &form)? {
            break;
        }
        let plan = search(facts, negated, &mut budget);
        rounded = match &plan {
            Plan::Satisfied(assignment) => assignment.rounded.clone(),
            Plan::Certified(_) | Plan::Exhausted => None,
        };
        last = Some(plan);
    }
    derived.rows += DERIVED_ROWS - budget;
    if matches!(last, Some(Plan::Exhausted)) {
        derived.capped.rows = Some(DERIVED_ROWS);
    }
    Ok(last)
}

/// Search `facts`, their splits and the negated goal's, spending from `budget`.
fn search(facts: &Facts, negated: &[Fact], budget: &mut usize) -> Plan {
    plan(
        &forms_of(facts.facts()),
        &forms_of(negated),
        &forms_of(facts.common()),
        &arms_of(facts.splits()),
        budget,
    )
}

/// The values a search over `facts` less their products leaves the atoms at, under a cap of its own, the rows it derived added to `derived`: what a refusal reports where the search over the products left an assignment, a product being an unknown of its own there. Nothing where the cap runs out first.
fn valued(
    facts: &Facts,
    negated: &[Fact],
    derived: &mut Derived,
) -> Option<Vec<(Monomial, Rational)>> {
    let linear = facts
        .facts()
        .iter()
        .filter(|fact| !fact.is_product())
        .map(|fact| fact.form.clone())
        .collect::<Vec<_>>();
    let common = forms_of(facts.common());
    let mut budget = DERIVED_ROWS;
    let searched = plan(
        &linear,
        &forms_of(negated),
        &common,
        &arms_of(facts.splits()),
        &mut budget,
    );
    derived.rows += DERIVED_ROWS - budget;
    match searched {
        Plan::Satisfied(assignment) => Some(assignment.values),
        Plan::Exhausted => None,
        Plan::Certified(_) => unreachable!(
            "the facts less their products refute what the search over all of them left satisfied, and what refutes the fewer refutes the more"
        ),
    }
}

/// The forms of `facts`, in their order.
fn forms_of(facts: &[Fact]) -> Vec<LinearForm> {
    facts.iter().map(|fact| fact.form.clone()).collect()
}

/// The case splits `splits`, as the forms each case adds and the splits that stand in it.
fn arms_of(splits: &[Split]) -> Vec<Arms> {
    let branch = |case: &SplitCase| Branch {
        forms: forms_of(&case.facts),
        splits: recurse(|| arms_of(&case.splits)),
    };

    splits
        .iter()
        .map(|split| Arms {
            holds: branch(split.holds()),
            fails: branch(split.fails()),
        })
        .collect()
}

/// `law` applied to `parts`, each judged already at the type beside it, as a proof of `bound` ([`answered`]).
///
/// **No part is read again.** What is asked is that each part's type is the one the law's parameter states, and that what the law answers of them is `bound`. Elaborated with its parts in it, as [`check`] elaborates a candidate, a proof that joins others would be read again by each that joins it.
fn applied(
    context: &mut Context,
    law: SyntaxName,
    parts: impl IntoIterator<Item = (Term, Term)>,
    bound: &Term,
) -> Result<Result<Term, Said>, Error> {
    answered(context, |context| {
        let named = global(law);
        let (head, signature) = elaborate(context, &named, Mode::Infer)?;
        let signature = called_at(context, &head, &signature)?;
        let mut asked = signature.telescope.cursor();
        for (stated, part) in parts {
            let parameter = asked.entry().expect("a law takes every part").domain;
            expect(context, &named, &stated, &parameter)?;
            asked.advance(part);
        }
        let answered = asked.body().expect("a law is handed every part");
        expect(context, &named, &answered, bound)?;

        Ok(Term::apply(head, asked.into_args()))
    })
}

/// Elaborate `candidate` against `bound` as written code is, under the refinements live now ([`judged`]), each condition it writes more than once under a name ([`conditions_named`]).
///
/// Asked as an oracle ([`Context::with_oracle`]), so a candidate that leaves something waiting is refused and leaves none of it behind, and representation privacy is not re-adjudicated for the operands a candidate carries over from the bound and the facts, which elaboration already judged. The fields a fact projects are read only where the item may open them ([`Reader`]).
fn check(
    context: &mut Context,
    candidate: &Lowered,
    bound: &Term,
) -> Result<Result<Term, Said>, Error> {
    profile!("entailment::check");
    let candidate = conditions_named(context, candidate);

    judged(
        context,
        &candidate,
        Mode::Check(Expectation::own(bound.clone())),
    )
}

/// [`check`] of a proof the search goes on without where its check refuses it, as another may stand: `None` there, and what the check said noted for the report of a bound nothing else proves ([`Refusal::unchecked`]).
fn submit(context: &mut Context, candidate: &Lowered, bound: &Term) -> Result<Option<Term>, Error> {
    match check(context, candidate, bound)? {
        Ok(proof) => Ok(Some(proof)),
        Err(checked) => {
            // Whether the bound says anything where the context stands is a question, and no is an answer. Where it does, the candidate is this module's mistake.
            if elaborates(context, &embed(bound))? {
                context.note_unchecked(checked);
            }

            Ok(None)
        }
    }
}

/// [`submit`], of a proof whose statement is read off it.
fn submit_inferred(context: &mut Context, proof: &Lowered) -> Result<Option<Term>, Error> {
    let checked = judged(context, proof, Mode::Infer)?;

    Ok(noting(context, checked))
}

/// The proof its check accepted, or `None` with what the check said noted.
fn noting(context: &Context, checked: Result<Term, Said>) -> Option<Term> {
    match checked {
        Ok(proof) => Some(proof),
        Err(checked) => {
            context.note_unchecked(checked);

            None
        }
    }
}

/// What `written` elaborates to in `mode`, as an oracle judges it, or what its refusal says, with what it solved undone.
fn judged(
    context: &mut Context,
    written: &Lowered,
    mode: Mode,
) -> Result<Result<Term, Said>, Error> {
    answered(context, |context| {
        let (proof, _) = elaborate(context, written, mode)?;

        Ok(proof)
    })
}

/// The proof `question` answers, asked as an oracle, keeping what it solved where it answers and undoing it where it does not: the proof, or what its refusal said, and an exhausted budget propagated.
///
/// **A refusal is said where the attempt stands, in Curios/Core proper.** The procedure wrote the proof, so its refusal is the compiler's fault and the one account of what did not convert, read about the compiler as a certifier refusal is: said before what the attempt solved is undone, and with core's own names, every universe shown ([`Error::faithfully_said`]).
fn answered(
    context: &mut Context,
    question: impl FnOnce(&mut Context) -> Result<Term, Error>,
) -> Result<Result<Term, Said>, Error> {
    context.kept_where(
        |context| match context.with_oracle(question) {
            Ok(proof) => Ok(Ok(proof)),
            Err(refusal) if refusal.is_exhausted() => Err(refusal),
            Err(refusal) => Ok(Err(refusal
                .shown(context)
                .faithfully_said(&context.syntax()))),
        },
        Result::is_ok,
    )
}

/// That `bound`, a local of type `type_` that stands for `term`, is `value`, the equation as a program states it, and the proof of it that computes, both read beneath `bound`. `None` where the two do not convert.
pub fn equal_to_value(
    context: &mut Context,
    (bound, type_, term): (&Free, &Term, &Term),
    value: &Term,
) -> Result<Option<(Term, Term)>, Error> {
    context.with_frame(|context| {
        context.define_assuming(bound, type_, term);

        equal_by_computing(context, Lowered::free_var(bound), value)
    })
}

/// That `handed`, which `guard` is to conversion with each local it names handed back ([`overturned`](crate::overturned)), is `case`, the equation as a program states it, and a proof of it, where the arm that assumed `guard` to be `case` is in force: the two under a name are what a `let` there keeps of the arm, whatever a match inside it solves. `None` where nothing proves it.
///
/// **Proved over the locals and not at them**, `((x: Msg, equal: Eq()(urgent(x), true)) => equal)(x, Eq/refl())` at `Eq()(urgent(((x: Msg) => x)(x)), true)`: the guard is `case` by its own equation, as it is written, and `handed` is the guard for any value of the locals. Compared at the locals themselves, what the two stop at is put to every guard that names one, and one of those may never end. Where the function does not check, as where the guard holds a proof that rests on another guard, the two are compared there after all.
pub fn equal_in_its_arm(
    context: &mut Context,
    guard: &Term,
    handed: &Term,
    case: &Term,
) -> Result<Option<(Term, Term)>, Error> {
    let [guard, handed, case] =
        [guard, handed, case].map(|side| zonk_solved_term_metas(context, side));
    let Some(stated) = equated_to(context, embed(&handed), &case)? else {
        return Ok(None);
    };
    let proof = match over_its_locals(context, &guard, &handed, &case, &stated)? {
        Some(proof) => Some(proof),
        None => reflexive(context, &stated)?,
    };

    Ok(proof.map(|proof| (stated, proof)))
}

/// The proof of `stated`, that `handed` is `case`, by the function that proves it of any value of the locals `guard` names from a proof that `guard` is `case` ([`equal_in_its_arm`]). `None` where that function does not check.
fn over_its_locals(
    context: &mut Context,
    guard: &Term,
    handed: &Term,
    case: &Term,
    stated: &Term,
) -> Result<Option<Term>, Error> {
    let equality = context.syntax().equality;
    let guard = context.by_value(guard);
    let mentioned = guard.mentions();
    // In the order they are bound, since the type of one may name those before it. A type is left as it stands, as it is where the guard is handed back.
    let locals = context
        .birth_telescope()
        .iter()
        .filter(|(name, _)| mentioned.contains(name))
        .map(|(name, type_)| (*name, zonk_solved_term_metas(context, type_)))
        .filter(|(_, type_)| !matches!(&**type_, Subterm::Sort(_)))
        .collect::<Vec<_>>();
    let called = |name| Lowered::apply(global(name), Vec::<Lowered>::new());
    let equated = |side: &Term| Lowered::apply(called(equality.family), [embed(side), embed(case)]);
    let [equal, answer] = [(); 2].map(|()| context.fresh(None));
    let function = Lowered::func(
        locals
            .iter()
            .map(|(name, type_)| (*name, embed(type_)))
            .chain([(equal, equated(&guard))]),
        Lowered::let_(
            &answer,
            equated(handed),
            Lowered::free_var(&equal),
            Lowered::free_var(&answer),
        ),
    );
    let arguments = locals
        .iter()
        .map(|(name, _)| Lowered::free_var(name))
        .chain([called(equality.refl)]);

    submit(context, &Lowered::apply(function, arguments), stated)
}

/// The equation of `this` and `value` as a program states it, and `Eq/refl()` as its proof. `None` where either names what is not in scope, and where the two do not convert.
pub fn equal_by_computing(
    context: &mut Context,
    this: Lowered,
    value: &Term,
) -> Result<Option<(Term, Term)>, Error> {
    let Some(stated) = equated_to(context, this, value)? else {
        return Ok(None);
    };
    let proof = reflexive(context, &stated)?;

    Ok(proof.map(|proof| (stated, proof)))
}

/// The equation of `this` and `value` as a program states it. `None` where either names what is not in scope, and where the equality or its proof is not.
fn equated_to(context: &mut Context, this: Lowered, value: &Term) -> Result<Option<Term>, Error> {
    let equality = context.syntax().equality;
    if !in_scope(context, &[equality.family, equality.refl]) {
        return Ok(None);
    }
    let family = Lowered::apply(global(equality.family), Vec::<Lowered>::new());

    stated(context, &Lowered::apply(family, [this, embed(value)]))
}

/// Whether a proof form may apply every name in `names` ([`Context::proof_may_apply`]): a proof form writes only names in scope, which is how a declaration of `/std` the vocabulary reads behaves as it would with no procedure.
pub fn in_scope(context: &Context, names: &[SyntaxName]) -> bool {
    names
        .iter()
        .all(|name| may_apply(context, &Global::Authored(name.authored())))
}

/// Whether a proof form may apply `name`, a miss noted where `name` was refused: the search under way was denied it ([`Refusal::denied`]).
fn may_apply(context: &Context, name: &Global) -> bool {
    let applies = context.proof_may_apply(name);
    if !applies && context.is_refused_lemma(name) {
        context.note_denied();
    }

    applies
}

/// Whether a conjunction in scope may be taken apart, `and/first` and `and/second` being in scope. Every search asks it, ahead of looking for a conjunction, which may take a reduction, so a miss says nothing of the bound and is not noted as one of [`in_scope`] is.
fn takes_conjunctions_apart(context: &Context) -> bool {
    let conjunction = context.syntax().conjunction;

    [conjunction.first, conjunction.second]
        .into_iter()
        .all(|name| context.proof_may_apply(&Global::Authored(name.authored())))
}

/// A reference to the global `name` spells.
fn global(name: SyntaxName) -> Lowered {
    Lowered::written(Global::Authored(name.authored()))
}
