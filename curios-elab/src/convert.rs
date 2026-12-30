mod asked;
pub use asked::{ClassAsked, ClassFound};

mod inhabited;
use inhabited::*;

mod intrinsic;

mod neutral;
use neutral::*;
pub use neutral::{
    Binders, Opened, SortReader, apply_param_types, at_one_instance, hold_at_one_instance,
    may_be_at_one_instance, synth_neutral,
};

mod occurrence;
use occurrence::*;
pub use occurrence::{
    PartAtType, abstract_occurrences, children, with_parts_at_types, written_size,
};

mod pairs;
pub use pairs::*;

mod sort;
pub use sort::*;

mod steps;
use steps::*;
pub use steps::{run_out, unfolded_to};

#[cfg(test)]
pub mod test_support;
#[cfg(test)]
mod tests;

use {
    super::{Context, applied_head, check, kept_unfolding, normalize_past, reduce, reduce_forced},
    crate::{
        Applied, Conversion, Converted, Error, FiledVerdict, FunctionAsked, HeldFrames, Met,
        Occurrence, PassedOver, Scoped, Sought, Stated, arm_spelling, function_stated,
        last_arguments, locals_outside_spines, metavar_origins, metavar_spines,
        read_outside_spines, zonk_solved_term_metas,
    },
    curios_common::{Keyed, Plicity, recurse},
    curios_core::{
        Advance, Apply, ArgumentSite, Atom, Bound, Build, CalleeId, Carrier, Cases, Cost, Cursor,
        Entry, Exhaustion, Extent, Families, Free, Func, FuncType, Global, Hearing, InductInstance,
        InductType, Instance, Intrinsic, Level, Lockstep, Match, Member, Mention, Mentions,
        Metavar, MetavarId, MetavarOrigin, Paired, Probe, Proj, Quality, RecGroup, ReduceError,
        Reducer, Scope, Sort, Step, Struct, StructType, Subterm, Telescope, Term, Tuple, TupleType,
        Two, UniverseConstraintOrigin, UniverseError, Universes, Variance, Variant, keys_paired,
        paired,
    },
    curios_rules::{By, arm_heads, member_named, restuck, unfold_kept_call, unfold_rec_apply},
    curios_surface::embed,
    curios_tracing::{Judgment, judged, profile, sample},
    std::{
        collections::{HashMap, HashSet, VecDeque},
        mem,
        rc::Rc,
    },
};

/// `rigid` as a variable's application, a family that is a parameter, where `flex`, headed by a metavariable, stands for it at fewer arguments. At as many, the pair is its congruence ([`Convert::compare_apply`]).
fn applied_past(flex: &Apply, rigid: &Apply) -> Option<Applied> {
    let past = as_metavar(&flex.head).is_some() && flex.arguments.len() < rigid.arguments.len();

    past.then(|| Applied::of_variable(rigid)).flatten()
}

/// The outcome of attempting to solve a metavariable against a candidate.
enum Solved {
    /// Committed `m := t`.
    Done,
    /// Not yet solvable (an embedded unsolved metavariable, or a candidate re-validation could not judge yet): the problem is parked on the `blocked` queue and retried after later progress.
    Postponed,
    /// Unsolvable: occurs-check, scope-check, or re-validation failure.
    Failed,
}

/// What a candidate offered a metavariable came to: whether it solved it, and the check that held it back or refused it where one did, with the name the scope check found out of scope where that check was it.
struct Candidacy {
    solved: Solved,
    check: Option<&'static str>,
    out_of_scope: Option<Mention>,
}

impl Candidacy {
    /// The candidate solved the metavariable, no check holding it back.
    fn solved() -> Self {
        Self {
            solved: Solved::Done,
            check: None,
            out_of_scope: None,
        }
    }

    /// The check named `check` held the candidate back or refused it, as `solved` says.
    fn checked(solved: Solved, check: &'static str) -> Self {
        Self {
            solved,
            check: Some(check),
            out_of_scope: None,
        }
    }

    /// The scope check found `name` out of the metavariable's scope, holding the candidate back or refusing it as `solved` says.
    fn out_of_scope(solved: Solved, name: Mention) -> Self {
        Self {
            solved,
            check: Some("scope check"),
            out_of_scope: Some(name),
        }
    }
}

/// `name` as a term writes it: a local's variable, or the declaration at no instance.
fn mention_term(name: &Mention) -> Term {
    match name {
        Mention::Local(local) => Term::free_var(local),
        Mention::Declaration(declaration) => Term::instance(*declaration, Universes::default()),
    }
}

/// What re-validation made of a candidate against its metavariable's frozen type.
enum Revalidated {
    /// It checks, and this is the term the check rebuilt.
    Fits(Term),
    /// The check left something waiting: a type it met still waits on a metavariable, and nothing has been judged.
    Undecided,
    /// It does not check, and this is the check's refusal.
    Refused(Error),
}

/// A candidate conversion found for a metavariable, which the check where the metavariable was born refused: the occurrence it was offered at, the candidate in that occurrence's names, and the check's refusal. The problem that offered it is then no pair found apart, and its report is this candidate's ([`Beside::Rejected`]).
#[derive(Debug)]
pub struct Rejected {
    pub metavar: Metavar,
    pub candidate: Term,
    pub error: Error,
}

/// A candidate conversion found for a metavariable that names a binder out of the metavariable's scope: the occurrence it was offered at, the candidate in that occurrence's names, and the binder. The problem that offered it is then no pair found apart, and what is refused is a solution that would carry the binder out of the term that binds it.
#[derive(Debug)]
pub struct Escaping {
    pub metavar: Metavar,
    pub candidate: Term,
    pub binder: Mention,
}

/// What a conversion run says beside a mismatch, of the problem the run ended on.
#[derive(Debug)]
pub enum Beside {
    /// The candidate it found and the metavariable's birth refused: the two sides it was comparing were not found apart, and what is refused is a solution.
    Rejected(Box<Rejected>),
    /// The candidate it found names a binder out of the metavariable's scope: the two sides it was comparing were not found apart, and what is refused is a solution.
    Escaping(Box<Escaping>),
}

/// The binders a candidate lambda abstracts: each one's mark, its label and its domain.
type CandidateBinders = Vec<(Plicity, Free, Term)>;

pub fn convert(
    context: &mut Context,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    // The strict boolean-oracle view: "not yet decidable" is *not* "equal". Everything that needs a definite yes/no (re-validation, the inverter, type-level dispatch) uses this; only the elaboration turnaround (`expect`) may treat `Blocked` as provisional success by parking it.
    Ok(matches!(
        convert_outcome(context, type_, this, that)?,
        Outcome::Converts
    ))
}

/// Whether `this` and `that` are apart at `type_`, whatever is still open: compared as an ordinary check compares them, levels joined and unknown terms solved on the way, and everything that wrote undone. [`Outcome::Mismatch`] is the one answer that says so. Two that cannot yet be told apart are not apart.
///
/// **No answer of [`same_uncommitted`] is this one.** It asks whether two terms are one with nothing committed, so its no covers two that a level equation or a solution would make one, and tells no two apart.
pub fn differ(
    context: &mut Context,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    let outcome = compared(context, type_, this, that)?;

    Ok(matches!(outcome, Outcome::Mismatch(_)))
}

/// What an ordinary check comes to of `this` and `that` at `type_`, everything that wrote undone.
fn compared(
    context: &mut Context,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<Outcome, ReduceError> {
    context.retracting(|context| convert_outcome(context, type_, this, that))
}

/// Whether `this` and `that` convert, compared by a lookup, with no solution and no universe constraint committed: the comparison runs in the bracket a witness probe uses and is rolled back whatever it found, so a pair that would need a metavariable solved is not one, and asking commits nothing. Nor is a level equation tried: two levels the store does not already read as one are withheld ([`Context::withholds`]), so the step that would have joined them does not hold and the pair is read by its value, as the certifier reads two instances it finds apart, by unfolding. Two occurrences of one definition, each at an open level of its own that the value does not read, are one term here whatever the two levels close at. A weak equation is no commitment: it requires nothing of its two levels, a nominal family being irrelevant in them, and one met here is passed over ([`Context::meet_weakly`]). What a classing asks of two atoms (`intrinsic`'s `classes`), and what reduction asks of two stuck forms (`reduce`'s `asked_classes` and `asked_scrutinee`).
pub fn same_uncommitted(
    context: &mut Context,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    Ok(found_uncommitted(context, &Pairs::default(), this, that)? == ClassFound::One)
}

/// [`same_uncommitted`] for a pair asked about inside the unfolding of `pairs`, told apart from a pair an open level or sort stood between ([`ClassFound::Withheld`]): what a comparison asks of a part of the problem it has in hand. A pair a term metavariable stood between is apart, since no join solves one.
fn found_uncommitted(
    context: &mut Context,
    pairs: &Pairs,
    this: &Term,
    that: &Term,
) -> Result<ClassFound, ReduceError> {
    // Two told apart with their levels joined are apart as they stand, with nothing withheld and nothing for a solver to change ([`joined`]).
    if context.knows_apart() {
        let [this, that] = [this, that].map(|term| zonk_solved_term_metas(context, term));
        if context.known_apart(&this, &that) {
            context.spend(Cost::STEP)?;
            return Ok(ClassFound::Apart);
        }
    }
    // A question asked again in the quiet stretch it was answered in, on a path that reads the unfoldings around it as deciding it did, is answered as it was, at the transition every question spends, and declined again where a solver could move the answer.
    let conversion = Keyed::new(Conversion {
        by: By::Lookup,
        this: this.clone(),
        that: that.clone(),
        relation: Relation::Equal,
    });
    if let Some(filed) = remembered(context, &conversion, &Binders::default(), pairs) {
        context.rest_on(&filed.converted.rested);
        context.spend(Cost::STEP)?;
        if filed.is_open() {
            context.note_declined();
        }
        return Ok(match filed.converted.verdict {
            Some(true) => ClassFound::One,
            Some(false) | None if filed.withheld => ClassFound::Withheld,
            Some(false) | None => ClassFound::Apart,
        });
    }
    let asked = context.asked_at();
    context.begin_rested();

    let solutions = context.solutions_committed();
    let (outcome, rested, passed_over, solved, constrained) = context.retracting(|context| {
        let universes = context.universes().state_token();
        let outer = context.withhold(Some(PassedOver::default()));
        let outcome = context.inside_question(|context| {
            convert_under(context, &Binders::default(), pairs, &By::Lookup, this, that)
        });
        let rested = context.end_rested();
        let passed_over = context
            .withhold(outer)
            .expect("the question entered above is the one left");
        let solved = context.solutions_committed() != solutions;
        let constrained = !context
            .universes()
            .state_token()
            .requires_the_same_as(&universes);

        (outcome, rested, passed_over, solved, constrained)
    });
    let withheld = passed_over.withheld > 0;
    let mismatch = matches!(outcome, Ok(Outcome::Mismatch(_)));
    let converts = outcome.map(|outcome| matches!(outcome, Outcome::Converts));
    let committed = solved || constrained;
    // How many pairs were asked about, and how many of them a solution or a level constraint stood between: an answer of the second kind can change once the solver moves, so whatever reduction is in progress remembers nothing taken across it.
    sample!("convert::same_uncommitted", u64::from(committed));
    // An answer other than yes reached past a withheld level equation can change the same way; a yes reached past one holds at every level.
    if committed || (withheld && !matches!(converts, Ok(true))) {
        context.note_declined();
    }
    let same = converts? && !committed;
    let verdict = match (same, mismatch) {
        (true, _) => Some(true),
        (false, true) => Some(false),
        (false, false) => None,
    };
    let binders = read_binders(&Binders::default(), conversion.key());
    context.remember_same(
        &asked,
        conversion,
        Converted {
            verdict,
            binders,
            rested: Rc::new(pairs.resting(&rested)),
        },
        passed_over,
    );
    Ok(match same {
        true => ClassFound::One,
        false if (withheld || constrained) && !solved => ClassFound::Withheld,
        false => ClassFound::Apart,
    })
}

/// What the elaborator's conversion answers a question of the prover's classes of atoms: whether two atoms are one with nothing committed, and of atoms an open level or sort stood between, whether they are one once those are joined, the join committed where `asked` is [`ClassAsked::Joined`]. Whoever has two terms alone asks [`one_once_joined`].
pub fn asked_of_atoms(
    context: &mut Context,
    asked: ClassAsked<'_>,
) -> Result<ClassFound, ReduceError> {
    let pairs = Pairs::default();
    match asked {
        ClassAsked::One(this, that) => found_uncommitted(context, &pairs, this, that),
        ClassAsked::OnceJoined(this, that) => joined(context, this, [that], false),
        ClassAsked::Joined(first, others) => joined(context, first, others, true),
    }
}

/// Whether `this` and `that` are one with no term metavariable solved, once each level and sort still open between them is joined, the join kept where they are one and `kept` asks for it, and nothing committed otherwise.
///
/// **Joined, and not read as the levels stand.** Each written call of a polymorphic definition takes an instance of its own, and a match on one answers a call at another by joining the two ([`hold_at_one_instance`]). So two terms read as their levels stand would be one or not by whether something asked before had joined them. Who compares the two again afterwards, as a proof is checked against its bound, leaves the join to that; who puts one for the other keeps it.
///
/// **What the arm spells alike is one, asked first.** An index a case solves and what the case has for it are one name in its arm. Conversion reads such a name against every call an arm around holds to its case, and each of those through the others, which a match beneath many matches would pay for at each.
pub fn one_once_joined(
    context: &mut Context,
    this: &Term,
    that: &Term,
    kept: bool,
) -> Result<bool, ReduceError> {
    if arm_spelling(context, this) == arm_spelling(context, that) {
        return Ok(true);
    }
    let pairs = Pairs::default();
    let found = match found_uncommitted(context, &pairs, this, that)? {
        ClassFound::Withheld => joined(context, this, [that], kept)?,
        found => found,
    };

    Ok(found == ClassFound::One)
}

/// Whether `others` each convert with `first` once their open levels and sorts are joined, with no term metavariable solved: each compared with `first` as an ordinary check compares them, nothing withheld, and everything that wrote undone unless `commit` asks for the join and every one is one with `first` by it. A join the solver refuses is no join: the atoms are not one, and nothing of the attempt stands. Nor is one that leaves the levels no model, which is asked here, since an equation is recorded without asking it ([`UniverseSolver::add_eq`](crate::UniverseSolver::add_eq)): two uses a line above has put one over the other are two, as they are to a key's hit. A store with no model before the join keeps no two apart, its conflict being the declaration's to report.
///
/// **A join kept is noted as a question put to conversion**, as a key's hit is ([`hold_at_one_instance`]): a scope rolled back past it withdraws the equations, and with them every reduct taken meanwhile. Asked inside a question that commits nothing, it joins all the same, and the question sees its store moved and answers no, as it does wherever answering yes would commit.
///
/// **Two told apart here are apart for good** ([`Context::remember_apart`]), where the run found them unequal whatever is open ([`Outcome::Mismatch`]) and declined nothing on the way: every level between them was joined, so no level makes them one, no type was read while its sort was open ([`is_prop_under`]), and none of it waited on a metavariable. Nor was a question put to conversion on the way ([`Context::note_question`]): where an arm knows one call at two levels, the fact met first takes the open level for its own and answers, and once the level is solved to the other's, the other does. A stuck sum asks after its parts at each fold, and would ask this again at each. Filed once the attempt is taken back, since it is an answer about the two as they stood before it, and of the first of `others` alone, a later one being compared under the joins of the ones before it. No unfolding stands around it, so a pair it left apart was left so inside an unfolding of its own.
fn joined<'t>(
    context: &mut Context,
    first: &Term,
    others: impl IntoIterator<Item = &'t Term>,
    commit: bool,
) -> Result<ClassFound, ReduceError> {
    let solutions = context.solutions_committed();
    let universes = context.universes().state_token();
    let waited = (
        context.declined(),
        context.unsolved_met(),
        context.questions(),
    );
    let (apart, one, modelled) = context.kept_where(
        |context| {
            let outer = context.withhold(None);
            let (found, apart) = context.inside_question(|context| {
                let mut found = Ok(true);
                let mut apart = None;
                for (at, other) in others.into_iter().enumerate() {
                    match convert_under(
                        context,
                        &Binders::default(),
                        &Pairs::default(),
                        &By::Lookup,
                        first,
                        other,
                    ) {
                        Ok(Outcome::Converts) => {}
                        Ok(outcome) => {
                            apart = (at == 0 && matches!(outcome, Outcome::Mismatch(None)))
                                .then_some(other);
                            found = Ok(false);
                        }
                        Err(ReduceError::Universe(_)) => found = Ok(false),
                        Err(error) => found = Err(error),
                    }
                    if found != Ok(true) {
                        break;
                    }
                }

                (found, apart)
            });
            context.withhold(outer);
            let one = found == Ok(true) && context.solutions_committed() == solutions;
            let modelled = !one
                || context
                    .universes()
                    .state_token()
                    .requires_the_same_as(&universes)
                || context.universes().consistent();

            found.map(|_| (apart, one, modelled))
        },
        |(_, one, modelled)| *one && *modelled && commit,
    )?;
    if one && modelled && commit {
        context.note_question();
    }
    if let Some(other) = apart
        && (
            context.declined(),
            context.unsolved_met(),
            context.questions(),
        ) == waited
    {
        let [this, that] = [first, other].map(|term| zonk_solved_term_metas(context, term));
        context.remember_apart(this, that);
    }

    Ok(ClassFound::from(
        one && (modelled || !context.universes().consistent()),
    ))
}

pub fn convert_outcome(
    context: &mut Context,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<Outcome, ReduceError> {
    convert_under(
        context,
        &Binders::default(),
        &Pairs::default(),
        &By::Type(type_.clone()),
        this,
        that,
    )
}

/// [`convert_outcome`] for a pair posed under `binders` and inside the unfolding of `pairs`: a comparison conversion makes of its own, of a part of the problem it has in hand.
fn convert_under(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<Outcome, ReduceError> {
    let problem = Problem {
        by: by.clone(),
        this: this.clone(),
        that: that.clone(),
        binders: binders.clone(),
        pairs: pairs.clone(),
        relation: Relation::Equal,
        flow: None,
    };

    problem_outcome(context, problem, None, None)
}

/// Whether a term of type `lower` may stand where `upper` is wanted: the two types posed at [`Relation::Below`], under no binder. `extent` is the term's, and `site` the slot of the callee `upper` is the type of, where it is one: what a level bound raised on the way says of where it was raised.
pub fn subsume_outcome(
    context: &mut Context,
    lower: &Term,
    upper: &Term,
    extent: Option<Extent>,
    site: Option<&ArgumentSite>,
) -> Result<Outcome, ReduceError> {
    let problem = Problem {
        by: By::sort(),
        this: lower.clone(),
        that: upper.clone(),
        binders: Binders::default(),
        pairs: Pairs::default(),
        relation: Relation::Below,
        flow: None,
    };

    problem_outcome(context, problem, extent, site)
}

/// Decide `problem` at the relation it carries: a question asked afresh, and the retry of a goal an earlier run surrendered, which resumes as what it was asked, for the slot it was asked for.
pub fn problem_outcome(
    context: &mut Context,
    problem: Problem,
    extent: Option<Extent>,
    site: Option<&ArgumentSite>,
) -> Result<Outcome, ReduceError> {
    profile!("convert::problem_outcome");
    // The outermost judgment of a comparison: every problem posed afresh and every retry of a surrendered one is decided here. Two identical sides are reflexivity, which needs no rule and is no judgment a hearing writes, as the certifier writes none.
    let judged = context
        .hearing()
        .filter(|_| problem.this != problem.that)
        .map(|hearing| (hearing.number(), judgment(&hearing, &problem)));
    let enclosing = judged
        .as_ref()
        .map(|(number, judged)| context.enter_judgment(*number, judged.held()));
    let mut outcome = remembered_run(context, problem, judged.is_some(), extent, site.cloned());
    if let Some(enclosing) = enclosing {
        context.leave_judgment(enclosing);
    }
    if let Some((_, judged)) = judged {
        // What waits still is taken up again after this judgment ends: a flow out of its end leads to each problem that waited in its own step, the rest being reached out of the attempts inside it that waited ([`Problem::flow`]).
        if let Ok(Outcome::Blocked(problems)) = &mut outcome {
            for problem in problems.iter_mut().filter(|problem| problem.flow.is_none()) {
                problem.flow = context.flow_out(&judged.held());
            }
        }
        judged.outcome(match &outcome {
            Ok(Outcome::Converts) => curios_tracing::Outcome::Holds,
            Ok(Outcome::Mismatch(_)) => curios_tracing::Outcome::Mismatch,
            Ok(Outcome::Blocked(_)) => curios_tracing::Outcome::Blocked,
            Err(_) => curios_tracing::Outcome::Failed,
        });
    }

    outcome
}

/// The judgment of `problem`, by the rule of the relation it is asked at, ending the flow that leads to it where one does ([`Problem::flow`]).
fn judgment(hearing: &Hearing, problem: &Problem) -> Judgment {
    let question = problem.asked(hearing);
    match problem.relation {
        Relation::Equal => judged!(Hearing::CONVERSION, question, flow_in = problem.flow),
        Relation::Below => judged!(Hearing::SUBSUMPTION, question, flow_in = problem.flow),
    }
}

/// The binders posed `conversion` can read: those outward from the newest label its sides and the type it is compared at name ([`Binders::named_by`]).
fn read_binders(binders: &Binders, conversion: &Conversion) -> Binders {
    let Conversion { by, this, that, .. } = conversion;
    match by {
        By::Type(type_) => binders.named_by(&[this, that, type_]),
        By::Lookup | By::Structure => binders.named_by(&[this, that]),
    }
}

/// What the elaborator's table of comparisons remembers of `conversion` posed under `binders` and inside `pairs` ([`Context::remembered_same`]): a verdict reached where the binders it can read stood as they stand here, on a path that reads the unfoldings around it as deciding it did. A comparison answered by it rests on what that derivation unfolded.
fn remembered(
    context: &mut Context,
    conversion: &Keyed<Conversion>,
    binders: &Binders,
    pairs: &Pairs,
) -> Option<FiledVerdict> {
    context
        .remembered_same(conversion)
        .filter(|filed| stands(&filed.converted, conversion, binders, pairs))
}

/// Whether `converted`, an answer remembered of `conversion`, stands where it is posed under `binders` and inside `pairs`: the binders it can read stand as they stood, and its derivation would read these unfoldings as it read those.
fn stands(
    converted: &Converted,
    conversion: &Keyed<Conversion>,
    binders: &Binders,
    pairs: &Pairs,
) -> bool {
    read_binders(binders, conversion.key()).same(&converted.binders)
        && pairs.read_alike(&converted.rested)
}

/// Whether an argument of one call converts with the argument in its place in another, by whatever that solves. `None` where the pair waits, which one beside it may still answer. In a question asked with spines held, a pair that did not is not asked again ([`asked_once`]): an argument is met again inside the body it is handed to, at every step two calls are unfolded.
fn argument_converts(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<Option<bool>, ReduceError> {
    if !context.holds_spines() {
        return Ok(answered(&convert_under(
            context, binders, pairs, by, this, that,
        )?));
    }

    let conversion = Conversion {
        by: by.clone(),
        this: this.clone(),
        that: that.clone(),
        relation: Relation::Equal,
    };
    asked_once(
        context,
        binders,
        pairs,
        Met::Arguments,
        conversion,
        |context, Conversion { by, this, that, .. }| {
            Ok(answered(&convert_under(
                context, binders, pairs, by, this, that,
            )?))
        },
    )
}

/// `conversion` with what is solved in it spelled, which is what a question asked with spines held remembers a pair by.
fn as_solved(context: &Context, conversion: &Conversion) -> Keyed<Conversion> {
    let solved = |term: &Term| zonk_solved_term_metas(context, term);

    Keyed::new(Conversion {
        by: match &conversion.by {
            By::Type(type_) => By::Type(solved(type_)),
            By::Lookup | By::Structure => conversion.by.clone(),
        },
        this: solved(&conversion.this),
        that: solved(&conversion.that),
        relation: conversion.relation,
    })
}

/// The answer the question in hand remembers of `conversion`, a pair that did not agree as what it was `met` as, where it stands here ([`stands`]), and `None` where it remembers none. One taken so costs a step, and what takes it rests on the pairs it was reached by unfolding.
fn disagreed(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    met: Met,
    conversion: &Keyed<Conversion>,
) -> Result<Option<Option<bool>>, ReduceError> {
    let remembered = context
        .disagreement(met, conversion)
        .filter(|converted| stands(converted, conversion, binders, pairs))
        .map(|converted| (converted.verdict, converted.rested.clone()));
    let Some((verdict, rested)) = remembered else {
        return Ok(None);
    };
    context.rest_on(&rested);
    context.spend(Cost::STEP)?;

    Ok(Some(verdict))
}

/// Whether two arguments with nothing left to solve, their type included, were refused where the question in hand asked them before ([`asked_once`]). Nothing solved beside them moves that answer. It is read off what the question remembers, so nothing is compared for it, and outside such a question nothing is remembered.
fn refused_before(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    if !context.holds_spines() || context.any_unsolved([this, that].into_iter().chain(by.type_())) {
        return Ok(false);
    }

    let conversion = as_solved(
        context,
        &Conversion {
            by: by.clone(),
            this: this.clone(),
            that: that.clone(),
            relation: Relation::Equal,
        },
    );
    let answer = disagreed(context, binders, pairs, Met::Arguments, &conversion)?;

    Ok(answer == Some(Some(false)))
}

/// What `ask` answers of the two sides of `conversion`, spelled with what is solved, in a question asked with spines held: whether they agree as what they are `met` as, by whatever that solves. A pair that did not agree is answered as it was until something in it is solved ([`HeldSpines`](crate::HeldSpines)).
fn asked_once(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    met: Met,
    conversion: Conversion,
    ask: impl FnOnce(&mut Context, &Conversion) -> Result<Option<bool>, ReduceError>,
) -> Result<Option<bool>, ReduceError> {
    let conversion = as_solved(context, &conversion);
    if let Some(verdict) = disagreed(context, binders, pairs, met, &conversion)? {
        return Ok(verdict);
    }

    context.begin_rested();
    let answer = ask(context, conversion.key());
    let rested = context.end_rested();
    let verdict = answer?;
    if verdict == Some(true) {
        return Ok(verdict);
    }
    let binders = read_binders(binders, conversion.key());
    context.note_disagreement(
        met,
        conversion,
        Converted {
            verdict,
            binders,
            rested: Rc::new(pairs.resting(&rested)),
        },
    );

    Ok(verdict)
}

/// What `outcome` says of the pair it was asked of, `None` where it waits.
fn answered(outcome: &Outcome) -> Option<bool> {
    match outcome {
        Outcome::Converts => Some(true),
        Outcome::Mismatch(_) => Some(false),
        Outcome::Blocked(_) => None,
    }
}

/// Whether the two sides of `conversion` are one, where the table of comparisons answers yes or no for it here ([`remembered`]). One reached past an equation of levels answers inside a question asked with nothing committed alone ([`FiledVerdict::passed_over`]); and what it passed over, or a solver could move, is noted on what asks again.
fn recalled(
    context: &mut Context,
    conversion: &Keyed<Conversion>,
    binders: &Binders,
    pairs: &Pairs,
) -> Option<bool> {
    let filed = remembered(context, conversion, binders, pairs)?;
    let verdict = filed.converted.verdict?;
    if filed.passed_over() && !context.withholding() {
        return None;
    }
    context.rest_on(&filed.converted.rested);
    if filed.withheld {
        context.note_withheld();
    }
    if filed.weak {
        context.note_weak();
    }
    if filed.declined {
        context.note_declined();
    }
    Some(verdict)
}

/// `problem` decided as a run of its own: answered from the table of comparisons where it is there for this path ([`recalled`]), and filed there where the run reached a verdict of the two terms alone ([`Context::remember_same`]), with what its derivation read of the unfoldings around it. A mismatch the run gives a reason for is filed nowhere, since the reason is what a refusal reports.
///
/// **A mismatch files each pair it was reached through** ([`Owed::apart_with_it`]), and not the one asked about alone. Two operations stacked `n` high that differ at the foot are apart at each of their `n` stories, and a question of the two one story up meets the next pair answered; with the outermost alone on file it would walk to the foot again, as would each question of a table of such atoms.
fn remembered_run(
    context: &mut Context,
    problem: Problem,
    handed: bool,
    extent: Option<Extent>,
    site: Option<ArgumentSite>,
) -> Result<Outcome, ReduceError> {
    let conversion = Keyed::new(Conversion {
        by: problem.by.clone(),
        this: problem.this.clone(),
        that: problem.that.clone(),
        relation: problem.relation,
    });
    if let Some(same) = recalled(context, &conversion, &problem.binders, &problem.pairs) {
        context.spend(Cost::STEP)?;
        return Ok(match same {
            true => Outcome::Converts,
            false => Outcome::Mismatch(None),
        });
    }
    let binders = read_binders(&problem.binders, conversion.key());
    let asked = context.asked_at();
    context.begin_rested();
    let pairs = problem.pairs.clone();
    let mut run = Convert::new(problem, handed, extent, site);
    let outcome = run.outcome(context);
    let rested = context.end_rested();
    let verdict = match &outcome {
        Ok(Outcome::Converts) => Some(true),
        Ok(Outcome::Mismatch(None)) => Some(false),
        Ok(Outcome::Mismatch(Some(_)) | Outcome::Blocked(_)) | Err(_) => None,
    };
    let passed_over = context.passed_over_since(&asked);
    if let Some(verdict) = verdict {
        let file = |context: &mut Context,
                    conversion: Keyed<Conversion>,
                    binders: Binders,
                    pairs: &Pairs| {
            let rested = Rc::new(pairs.resting(&rested));
            context.remember_same(
                &asked,
                conversion,
                Converted {
                    verdict: Some(verdict),
                    binders,
                    rested,
                },
                passed_over,
            );
        };
        if !verdict {
            for (posed, binders) in run.owed.apart_with_it() {
                let conversion = Conversion {
                    by: posed.by,
                    this: posed.this,
                    that: posed.that,
                    relation: posed.relation,
                };
                let binders = read_binders(&binders, &conversion);
                file(context, Keyed::new(conversion), binders, &posed.pairs);
            }
        }
        file(context, conversion, binders, &pairs);
    }
    outcome
}

/// Whether what holding spines equal solves stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Spines {
    /// A completing term's question of a conversion it awaits: what holding the spines inside it equal would solve, withdrawn once read.
    Offered,
    /// The term's answer: the spines held equal, and what that solves committed.
    Held,
}

/// What a conversion asked again with spines held came to, where that decided anything of it ([`hold_spines`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HeldConversion {
    /// What it solved, each solution as it is spelled once all are in.
    pub solved: Vec<(MetavarId, Term)>,
    /// What is left of it undecided, which stands for it from here on: nothing where it converts, and otherwise the pairs that still wait, as the arguments of an imitated application do where both sides of one are open.
    pub left: Vec<Problem>,
}

/// Ask `problem` again with spines held, for what is `sought` of it: two calls of one head met in deciding it, at any depth and at any step of their unfolding, agree where their arguments can be made to, by whatever that solves ([`Convert::agree_at_a_step`]), and where any solution is sought an application of an unsolved metavariable met against a type former's node is imitated ([`Context::seeks_solution`]). It is what the term that awaits a parked conversion asks of it once it has read its parts. Answers what that came to, and `None` where the problem is no further decided so, or is refused: a refusal of a guess says nothing of the problem. What it solved is an answer whether it converts by that or waits still. A head that carries an instance is read as a monomorphic one is: what a call infers does not follow a level the definition's body holds.
pub fn hold_spines(
    context: &mut Context,
    problem: &Problem,
    sought: Sought,
    reading: Spines,
) -> Result<Option<HeldConversion>, ReduceError> {
    let committed = context.solutions_committed();
    context.kept_where(
        |context| {
            let mut run = Convert::new(problem.clone(), false, None, None);
            let outcome = context.holding_spines(sought, |context| run.outcome(context))?;
            let solved = context
                .solutions_since(committed)
                .into_iter()
                .map(|(id, solution)| (id, zonk_solved_term_metas(context, &solution)))
                .collect::<Vec<_>>();
            Ok(match outcome {
                Outcome::Converts => Some(HeldConversion {
                    solved,
                    left: Vec::new(),
                }),
                Outcome::Blocked(left) if !solved.is_empty() => {
                    Some(HeldConversion { solved, left })
                }
                _ => None,
            })
        },
        |held| held.is_some() && reading != Spines::Offered,
    )
}

/// What two answers offered for the metavariable `id` come to, apart where it is a mismatch, as [`differ`] reads one: compared at the type it was born at, under the context and the refinements it was born under, as an oracle.
pub fn compare_answers(
    context: &mut Context,
    id: MetavarId,
    one: &Term,
    another: &Term,
) -> Result<Outcome, ReduceError> {
    let entry = context
        .metavar_entry(id)
        .expect("a metavariable offered an answer has a birth record");
    let telescope = entry.telescope().clone();
    let scoped = entry.scoped();
    let born = entry.frames().clone();
    let result = entry.result().clone();

    context.at_birth(&born, |context| {
        context.with_frame(|context| {
            context.assume_birth_scope(&telescope, scoped, &born);

            context.comparing(|context| compared(context, &result, one, another))
        })
    })
}

/// `candidate` with every `let`'s local that the occurrence `metavar` does not name read as its value, the solutions a value holds materialized as the candidate's are.
///
/// A block offers its type for a metavariable born outside it, an implicit of the call the block is an argument of, and that type names the block's local, which the metavariable's context does not hold. The local stands for its value, so the candidate is that value's: read otherwise, the scope check fails it, and the call is admitted with the block read after the argument that gives the implicit and refused with it read before. So is the candidate a problem parked in a block offers the stand-in its metavariable was restricted to where the block ended ([`Context::block_restriction`]): the block's frame stands again for the retry, and the stand-in's spine names none of its labels. A recursive group's member stands for no value, its label being defined as the slot its body fills, and is left to the scope check.
fn by_value(context: &Context, metavar: &Metavar, mut candidate: Term) -> Term {
    if !candidate.has_local_free() {
        return candidate;
    }
    // What the occurrence's spine names: each binder of the telescope, where the spine is the identity over one its birth frames bind, which those frames answer for without the spine being read.
    let birth = context
        .metavar_entry(metavar.id)
        .filter(|entry| metavar.spine.is_identity() && entry.scoped() == Scoped::Held)
        .map(|entry| entry.frames().clone());
    let named = match birth {
        Some(_) => Mentions::empty(),
        None => metavar.spine.mentions(),
    };
    let names = |name: &Free| match &birth {
        Some(frames) => frames.binds_locally(name),
        None => named.contains(name),
    };

    // A value names only the bindings before its own, so each round reads the latest away, and the rounds end where one reads nothing: a local that only an embedded metavariable's spine names is not gathered, since it stands there ([`read_outside_spines`]), and that metavariable is restricted to the occurrence's context or holds the candidate back.
    loop {
        let values = locals_outside_spines(&candidate)
            .into_iter()
            .filter(|name| !names(name))
            .filter_map(|name| {
                let value = context.definition_body(&name)?;

                Some((name, value.clone()))
            })
            .collect::<Vec<_>>();
        let read = zonk_solved_term_metas(context, &read_outside_spines(&candidate, &values));
        if read == candidate {
            return candidate;
        }
        candidate = read;
    }
}

/// `candidate` past `name`, which the scope it would be solved in does not hold: each part that names it read as what it comes to where the metavariable was born, under the frames `born`, so `List(K(k))` is `List(Nat)` where `K` answers `Nat` whatever it is handed. Where that names it still, or is not what the arms here say ([`stands_here`]), each part is read as the first form it takes without the name. `None` where neither will do, and it is then the name that leaves its scope.
///
/// **The value first**: it is the smallest, and what a guard in force there answers, which the first form is opened past.
///
/// **What the arms deny is proposed, and last.** Where the side is an argument a step compares ([`Convert::agree_at_a_step`]), the two calls are asked again with what it is solved to, where the arms stand. A definition may drop the part an arm denies, as a type computed from one half of a pair does, and the calls are then one though their arguments are not. So where neither reading is what the arms say, the value is handed over for the calls to judge; where one is, it is that one, since a definition that reads the part holds the calls apart at the other.
///
/// Asked only of a candidate the scope check would refuse, so every other solution stays the term the problem writes, and this one keeps as written each part that does not name it.
fn past_name(
    context: &mut Context,
    born: &HeldFrames,
    candidate: &Term,
    name: &Mention,
) -> Result<Option<Term>, ReduceError> {
    let mut proposed = None;
    for first in [false, true] {
        let read = context
            .at_birth(born, |context| {
                normalize_past(context, candidate.clone(), name, first)
            })
            .probed()?;
        let Some(read) = read.filter(|read| !read.mentions_name(name)) else {
            continue;
        };
        if stands_here(context, born, candidate, &read)? {
            return Ok(Some(read));
        }
        if context.proposes() {
            proposed = proposed.or(Some(read));
        }
    }

    Ok(proposed)
}

/// Whether `read`, what `side` comes to where a metavariable was born under the frames `born`, is one with it where its problem stands, nothing committed by asking. An arm around the problem may key an operator or a recursion's call that computes there to another spelling, `n` for what the arm says is `j`. Asked only where the two places read other refinements; a pair an open level stands between is let through.
fn stands_here(
    context: &mut Context,
    born: &HeldFrames,
    side: &Term,
    read: &Term,
) -> Result<bool, ReduceError> {
    if context.reads_the_refinements_of(born) {
        return Ok(true);
    }

    Ok(found_uncommitted(context, &Pairs::default(), read, side)? != ClassFound::Apart)
}

/// What a reading of two sides as two applications of one global definition came to.
enum Spun {
    /// The sides are no such pair, or their spines differ with no metavariable for a solution to change, or the name is a type former's, whose node keeps its arguments.
    Apart,
    /// Their spines do not agree under the reading, and one holds a metavariable nothing has solved, so they may yet; and the definition is one reduction unfolds, so what is left of the pair once reduced holds neither call.
    Open,
    /// As [`Spun::Open`], and their spines agree by what that would solve: the two calls are equal there, so whatever their reduction comes to they are not apart.
    Solvable,
    /// They agree.
    Agreed,
}

/// What two applications of one recursive member came to ([`Convert::compare_same_rec_apply`]), or two of one operation ([`Convert::convert_intrinsic`]).
enum Settled {
    /// Decided, or handed on as problems of this run: whether the pair still holds.
    Decided(bool),
    /// Undecided until the term that awaits it asks for what it would solve: the pair waits whole, under its raw spelling.
    Waits,
}

/// The verdict of a conversion run, distinguishing "provably unequal" from "not yet decidable".
#[derive(Debug)]
pub enum Outcome {
    /// Definitionally equal.
    Converts,
    /// A hard structural mismatch — provably unequal, no solution can help — beside what the problem that ended the run declined to compare, where it declined anything, or the candidate it found and saw refused: the report then says the two sides were not compared rather than found different, or is that candidate's.
    Mismatch(Option<Beside>),
    /// Quiesced with constraints still blocked on unsolved metavariables: undecided either way. The blocked problems are surrendered to the caller — the elaboration turnaround parks them on the `Context` to be retried when a watched metavariable is solved.
    Blocked(Vec<Problem>),
}

/// The relation a conversion problem is asked at.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Relation {
    /// `this ≡ that`.
    Equal,
    /// `this ≤ that`, subsumption: a term of type `this` may stand where `that` is wanted. It differs from equal between two sorts and in a function type's codomain, and is conversion everywhere else (`documentation/design/theory/subsumption-is-a-relation-not-a-traversal-order.md`).
    Below,
}

/// Which side of a pair a term stands on. What a literal is opened to by its eta is posed on the literal's side, so a pair beneath reads its two sides as the pair above does, and a mismatch states what was found before what was expected however deep it parted.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Side {
    This,
    That,
}

impl Side {
    /// `term`, which stands on this side, and `other`, which stands on the other, in the order of the pair they are.
    fn pair(self, term: Term, other: Term) -> [Term; 2] {
        match self {
            Side::This => [term, other],
            Side::That => [other, term],
        }
    }
}

/// Which side of a problem at below a metavariable stands on: the direction a level of its own is bounded in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Standing {
    /// `?m ≤ t`: the metavariable is the lower side.
    Under,
    /// `t ≤ ?m`: the metavariable is the upper side.
    Over,
}

/// One conversion constraint, `this ≡ that` compared by `by`, or `this ≤ that` between two types (comparison is type-directed: the type both sides have drives η-expansion and proof irrelevance, and [`By`] says where it comes from). Public because a [`Outcome::Blocked`] verdict surrenders its still-blocked problems to the caller, which parks them on the [`Context`] (as `ParkedWork::Conversion`) for retry once a watched metavariable is solved.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Problem {
    pub by: By,
    pub this: Term,
    pub that: Term,
    /// The binders this problem is posed under, which a retry of it is posed under too.
    pub binders: Binders,
    /// The unfoldings it stands inside, which a retry of it stands inside too.
    pub pairs: Pairs,
    /// The relation it is asked at, which a problem that waits keeps: one parked at below resumes at below.
    pub relation: Relation,
    /// The flow its judgment ends, where a hearing drew one: out of the step that posed it, or out of the attempt that waited on it, where it is taken up after that one ended, which reads it beneath itself ([`Opening::flow_in`](curios_tracing::Opening::flow_in)). One taken up inside the judgment that posed it is read beneath that one with none, and one parked hands its flow to the retry that runs it again ([`Context::retrying`]).
    pub flow: Option<u64>,
}

impl Problem {
    /// The terms this problem may wait on a metavariable of: its two sides, and the type they are compared at.
    pub fn terms(&self) -> impl Iterator<Item = &Term> {
        [&self.this, &self.that].into_iter().chain(self.by.type_())
    }

    /// What a judgment of this problem asks, by the relation it is asked at.
    pub fn asked(&self, hearing: &Hearing) -> String {
        match self.relation {
            Relation::Equal => hearing.converts(&self.this, &self.that, self.by.type_()),
            Relation::Below => hearing.subsumes(&self.this, &self.that),
        }
    }
}

/// A problem as a run remembers having posed it: what it is compared by, its two sides, the relation it is asked at and the unfoldings it stands inside. The binders it is posed under are no part of it: a label is minted once and at one type, so two problems equal in their terms stand under the same binders.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Posed {
    by: By,
    this: Term,
    that: Term,
    relation: Relation,
    pairs: Pairs,
}

/// `problem` as a run remembers having posed it, keyed.
fn posed(problem: &Problem) -> Keyed<Posed> {
    Keyed::new(Posed {
        by: problem.by.clone(),
        this: problem.this.clone(),
        that: problem.that.clone(),
        relation: problem.relation,
        pairs: problem.pairs.clone(),
    })
}

/// What a run owes: each problem it has posed, and what taking that one up posed in its place.
///
/// A run holds where each of its problems does, so one posed again adds nothing the run does not already owe, and is taken up once: what lets the walk take two equal graphs built apart in their size. A problem that needs itself is another matter. Nothing but itself would hold it, and no derivation of it ends, so it is apart. What each problem posed is kept to tell the two ([`Owed::closes_on_itself`]), whichever rule led it back: a recursion unfolded, or an equation whose value holds its own key.
#[derive(Debug, Default)]
struct Owed {
    /// The place of each problem posed, in the order they were.
    places: HashMap<Keyed<Posed>, usize>,
    /// What the problem at each place posed when it was taken up.
    owes: Vec<Vec<usize>>,
    /// The binders the problem at each place was posed under.
    binders: Vec<Binders>,
    /// The place of the problem in hand.
    now: Option<usize>,
    /// Whether a problem was posed again: where none was, none needs itself.
    again: bool,
    /// The place of the problem whose step found it apart, which ended the run.
    refused: Option<usize>,
}

impl Owed {
    /// The problem in hand owes `problem`, posed under `binders`. Answers whether it was posed for the first time.
    fn pose(&mut self, problem: Keyed<Posed>, binders: &Binders) -> bool {
        let next = self.owes.len();
        let place = *self.places.entry(problem).or_insert(next);
        let first = place == next;
        if first {
            self.owes.push(Vec::new());
            self.binders.push(binders.clone());
        }
        self.again |= !first;
        if let Some(now) = self.now {
            self.owes[now].push(place);
        }

        first
    }

    /// The problem in hand left `problem` waiting. One that waits as it was posed owes itself nothing: it is taken up again.
    fn wait(&mut self, problem: &Problem) {
        let waiting = posed(problem);
        if self.now.is_none() || self.places.get(&waiting).copied() != self.now {
            self.pose(waiting, &problem.binders);
        }
    }

    /// The step of the problem in hand found it apart.
    fn refuse(&mut self) {
        self.refused = self.now;
    }

    /// The problem a step found apart, and each posed before it that owes it, through whatever it posed: every one of them holds only where that one does, so each is as apart as it is. Each beside the binders it was posed under, and none where no step found one apart.
    fn apart_with_it(self) -> Vec<(Posed, Binders)> {
        let Some(refused) = self.refused else {
            return Vec::new();
        };
        let mut apart = vec![false; refused + 1];
        apart[refused] = true;
        // A problem is posed after the one it was first posed by, so one walk back from the refused one meets each after all it owes.
        for place in (0..refused).rev() {
            apart[place] = self.owes[place]
                .iter()
                .any(|owed| *owed <= refused && apart[*owed]);
        }

        self.places
            .into_iter()
            .filter(|(_, place)| *place <= refused && apart[*place])
            .map(|(posed, place)| (posed.key().clone(), self.binders[place].clone()))
            .collect()
    }

    /// `problem`, one the run posed, is the problem in hand.
    fn take_up(&mut self, problem: &Problem) {
        self.now = Some(
            *self
                .places
                .get(&posed(problem))
                .expect("a problem taken up was posed, or left waiting"),
        );
    }

    /// Whether some problem posed needs itself: whether, taking away each that owes nothing still there, any is left.
    fn closes_on_itself(&self) -> bool {
        if !self.again {
            return false;
        }
        let mut needed_by = vec![Vec::new(); self.owes.len()];
        let mut left = Vec::with_capacity(self.owes.len());
        for (place, owes) in self.owes.iter().enumerate() {
            left.push(owes.len());
            for owed in owes {
                needed_by[*owed].push(place);
            }
        }
        let mut settled = (0..left.len())
            .filter(|place| left[*place] == 0)
            .collect::<Vec<_>>();
        let mut count = 0;
        while let Some(place) = settled.pop() {
            count += 1;
            for needing in &needed_by[place] {
                left[*needing] -= 1;
                if left[*needing] == 0 {
                    settled.push(*needing);
                }
            }
        }

        count < left.len()
    }
}

/// One step of the route a refused comparison takes when it is asked again ([`parted`]): the pair it took up, the two it reduced the pair to where it reduced it, which of its sides it opened a definition of to pose what it posed, and the binders the pair is posed under.
#[derive(Debug, Clone)]
pub struct RouteStep {
    pub this: Term,
    pub that: Term,
    pub reduced: Option<[Term; 2]>,
    pub opened: [bool; 2],
    pub binders: Binders,
}

/// The route of a comparison asked again ([`parted`]): every step its run took up, in the order it took them, each beside the step that posed its pair.
#[derive(Debug, Default)]
struct Route {
    steps: Vec<(Option<usize>, RouteStep)>,
    /// The step that posed each problem the run has posed, keyed as the run keys what it posed: the first to pose one, since a problem posed again is not posed.
    posers: HashMap<Keyed<Posed>, usize>,
    /// The step being taken up.
    now: Option<usize>,
    /// The step whose refusal ended the run, where one did: the innermost, since a step refused because a run it handed its pair to was refused is refused at that run's step.
    refused: Option<usize>,
}

impl Route {
    /// Enter the step that takes `problem` up.
    fn enter(&mut self, problem: &Problem) -> usize {
        let poser = self.posers.get(&posed(problem)).copied();
        self.steps.push((
            poser,
            RouteStep {
                this: problem.this.clone(),
                that: problem.that.clone(),
                reduced: None,
                opened: [false; 2],
                binders: problem.binders.clone(),
            },
        ));
        let step = self.steps.len() - 1;
        self.now = Some(step);
        self.refused = None;

        step
    }

    /// Each of `problems` posed by `step`, where no step posed it before.
    fn posed_by<'a>(&mut self, step: usize, problems: impl IntoIterator<Item = &'a Problem>) {
        for problem in problems {
            self.posers.entry(posed(problem)).or_insert(step);
        }
    }

    /// The step being taken up.
    fn in_hand(&mut self) -> Option<&mut RouteStep> {
        let now = self.now?;

        Some(&mut self.steps[now].1)
    }
}

/// The comparison of `this` and `that` by `by` at `relation`, asked once more for the report of its refusal, and the route from it to the step that refused it, outermost first; `None` where it is not refused when asked again. It is a question a report puts ([`Context::asking`]): what it solves is rolled back, the hearing is out of force, so a declaration's judgments are written once, and what it unfolds is no part of what a comparison around it rests on. A refusal the table of comparisons remembers is read past, since a refusal recalled has no route.
pub fn parted(
    context: &mut Context,
    by: By,
    relation: Relation,
    this: &Term,
    that: &Term,
) -> Result<Option<Vec<RouteStep>>, ReduceError> {
    let problem = Problem {
        by,
        this: this.clone(),
        that: that.clone(),
        binders: Binders::default(),
        pairs: Pairs::default(),
        relation,
        flow: None,
    };
    let mut run = Convert::new(problem, false, None, None);
    run.route = Some(Route::default());
    let heard = context.set_hearing_aside();
    let outcome = context.asking_comparison(|context| {
        context.begin_rested();
        let outcome = run.outcome(context);
        context.end_rested_aside();

        outcome
    });
    context.hear(heard);
    let Outcome::Mismatch(_) = outcome? else {
        return Ok(None);
    };
    let Route { steps, refused, .. } = run.route.expect("a run asked again keeps its route");
    let mut route = Vec::new();
    let mut at = refused;
    while let Some(index) = at {
        let (poser, step) = &steps[index];
        route.push(step.clone());
        at = *poser;
    }
    route.reverse();

    Ok(Some(route))
}

/// The solution `problem` comes to that would carry a binder out of its scope, where that is what left it undecided: asked once more for the report of a conversion nothing can decide any more, with spines held, as the last resort of one that waits ([`hold_spines`]), and a candidate over a binder its metavariable never reaches refused where any other run lets it wait. `None` where it comes to anything else, a name some entry of the occurrence still mentions among them.
///
/// **An offer read and withdrawn, and no oracle's question as [`parted`] is.** The escape often stands behind a guess, `?F(?m)` against `Key(n)`, that the last resort made, saw refused and took back, so it is met only where the guess is made again, and an oracle holds none of the spines its asker does ([`Context::holding_spines`]). A guess among several is not made (`Convert::imitate_flex_apply`): another may solve the pair, so what that one would carry out of its scope is no reason to give.
pub fn escape_of(
    context: &mut Context,
    problem: &Problem,
) -> Result<Option<Escaping>, ReduceError> {
    let mut run = Convert::new(problem.clone(), false, None, None);
    run.telling = true;
    let heard = context.set_hearing_aside();
    let told = context.retracting(|context| {
        let outcome = context.holding_spines(Sought::Guess, |context| run.outcome(context));

        outcome.map(|outcome| match outcome {
            Outcome::Mismatch(Some(Beside::Escaping(escaping))) => {
                Some(told_of_the_restricted(context, *escaping))
            }
            _ => None,
        })
    });
    context.hear(heard);

    told
}

/// `escaping`, told of the metavariable a reader wrote no argument for. A candidate is refused at a stand-in where the metavariable it was found for had been restricted to another's context ([`Context::restrict_metavar`]), and what cannot be is that other one: what a body answers is what cannot name the body's binder, not the action inside it.
fn told_of_the_restricted(context: &mut Context, escaping: Escaping) -> Escaping {
    let refused = escaping.metavar.id;
    // Spelled while what the run solved stands: it is withdrawn once the offer has been read.
    let candidate = zonk_solved_term_metas(context, &escaping.candidate);
    let mut metavar = escaping.metavar.clone();
    while let Some(into) = context
        .metavar_entry(metavar.id)
        .and_then(|entry| entry.stands_in_for().cloned())
    {
        metavar = into;
    }
    if metavar.id == refused {
        return Escaping {
            candidate,
            ..escaping
        };
    }
    // What the other metavariable came to is spelled with the candidate in the stand-in's place.
    context.solve_metavar(refused, candidate);
    let candidate = zonk_solved_term_metas(context, &Term::from(Subterm::Metavar(metavar.clone())));

    Escaping {
        metavar,
        candidate,
        binder: escaping.binder,
    }
}

#[derive(Debug)]
struct Convert {
    // What this run has posed, and what each of it owes.
    owed: Owed,
    /// The route the run takes, where it is a comparison asked again for a report ([`parted`]).
    route: Option<Route>,
    /// Whether the run is asked for what an escape leaves undecided ([`escape_of`]).
    telling: bool,
    pending: VecDeque<Problem>,
    // Constraints postponed because a side is flexible but not yet solvable (flex–flex with distinct heads, or a candidate carrying an unsolved metavariable). Retried whenever a fresh solution lands.
    blocked: Vec<Problem>,
    // Whether a metavariable was solved since the last `blocked` sweep — the signal that retrying `blocked` could make further progress.
    progress: bool,
    // The candidate the problem in hand found for a metavariable and saw refused where the metavariable was born. Cleared as each problem is taken up, so one that is parked leaves nothing behind and only the problem a mismatch ends on speaks in its report.
    rejected: Option<Box<Rejected>>,
    // The candidate the problem in hand found for a metavariable that names a binder out of the metavariable's scope. Cleared as each problem is taken up, as a refused one is.
    escaping: Option<Box<Escaping>>,
    // Whether whoever handed this run its problem wrote that problem's judgment, which is written no second time: what its step poses or leaves waiting is taken up inside it, read beneath it with no flow.
    handed: bool,
    // Whether the problem in hand posed a problem to judge in its place, afresh or one already posed: what its judgment concludes where it neither waits nor refuses. Cleared as each problem is taken up, as what it declined is.
    reduced: bool,
    // The binders the problem in hand is posed under, and those this step has opened since: what a problem enqueued now is posed under.
    binders: Binders,
    // The unfoldings the problem in hand stands inside, and the one this step has opened since: what a problem enqueued now stands inside.
    pairs: Pairs,
    // The level pairs the levels-only shortcut left to a curried head's type, in the order it met them. Nothing compares the two levels of one where the run goes on to hold its sides one, so each is a weak equation then and nothing where it does not.
    apart: Vec<(Level, Level)>,
    // The extent of the term this run was asked for, where it was asked for one, and the slot of the callee whose type it holds that term to, where it is one: what a level bound raised at below says of where it was raised.
    extent: Option<Extent>,
    site: Option<ArgumentSite>,
}

/// Whether `side` is a member of a recursive group read through its slot, applied or not.
fn reads_a_slot(context: &Context, side: &Term) -> bool {
    matches!(&**applied_head(side), Subterm::Metavar(Metavar { id, .. }) if context.is_rec_slot(*id))
}

/// Whether `type_` comes to no sort and no function type, whatever it is computed from and under any refinement: told by its text, with nothing computed ([`arm_heads`]).
fn ends_in_no_sort(context: &Context, type_: &Term) -> bool {
    arm_heads(context, type_).is_some_and(|heads| !heads.sort && !heads.function)
}

impl Convert {
    /// Commit `left` and `right` equal, as conversion holds two instances or two sorts one, answering whether they are held. A question asked with nothing committed joins no two levels ([`Context::withholds`]), so there a pair the store does not already read as one is not held, and the step that needed it does not hold: the reduced comparison after a spine and the structural path after the levels-only shortcut read the pair by its value.
    fn join_levels(
        context: &mut Context,
        left: &Level,
        right: &Level,
    ) -> Result<bool, ReduceError> {
        if context.withholds(left, right)? {
            return Ok(false);
        }
        context
            .universes_mut()
            .add_eq(
                left.clone(),
                right.clone(),
                UniverseConstraintOrigin::Converted,
            )
            .map_err(ReduceError::Universe)?;

        Ok(true)
    }

    fn compare_levels(
        context: &mut Context,
        left: &[Level],
        right: &[Level],
    ) -> Result<bool, ReduceError> {
        if left.len() != right.len() {
            return Ok(false);
        }
        for (left, right) in left.iter().zip(right) {
            if !Self::join_levels(context, left, right)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Whether two instances are one: the sorts they state held the same ([`Context::same_quality`]), then [`Self::compare_levels`] over their levels.
    fn compare_universes(
        context: &mut Context,
        left: &Universes,
        right: &Universes,
    ) -> Result<bool, ReduceError> {
        Ok(Self::compare_qualities(context, left, right)
            && Self::compare_levels(context, &left.levels, &right.levels)?)
    }

    /// Whether two instances state the same sorts, an unsolved one solved to the other: two instances apart in a sort are two types, whatever their levels.
    fn compare_qualities(context: &mut Context, left: &Universes, right: &Universes) -> bool {
        left.qualities.len() == right.qualities.len()
            && left
                .qualities
                .iter()
                .zip(&right.qualities)
                .all(|(left, right)| context.same_quality(*left, *right))
    }

    /// [`Self::compare_levels`] for two instances of `name`, a family or a definition applied in full: one equation per level its vector calls invariant, and a weak one where it is irrelevant, two instances apart in such a level alone being one term. The weak equation refuses nothing; it is what lets the declaration's closing hold the two occurrences at one instance where it can ([`UniverseSolver::add_weak_eq`](crate::UniverseSolver::add_weak_eq)).
    fn compare_instance_levels(
        context: &mut Context,
        name: &Global,
        left: &Universes,
        right: &Universes,
    ) -> Result<bool, ReduceError> {
        if left.levels.len() != right.levels.len() || !Self::compare_qualities(context, left, right)
        {
            return Ok(false);
        }
        for (index, (left, right)) in left.levels.iter().zip(&right.levels).enumerate() {
            if context.variance(name, index) == Variance::Irrelevant {
                context.meet_weakly(left.clone(), right.clone());
                continue;
            }
            if !Self::join_levels(context, left, right)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// A run handed `problem`, of which its caller wrote the judgment already where `handed`.
    fn new(
        problem: Problem,
        handed: bool,
        extent: Option<Extent>,
        site: Option<ArgumentSite>,
    ) -> Self {
        let mut run = Self::under(problem.binders.clone(), problem.pairs.clone(), extent, site);
        run.handed = handed;
        run.owed.pose(posed(&problem), &problem.binders);
        run.pending.push_back(problem);

        run
    }

    /// A run with nothing posed yet: what it is handed to compare is posed under `binders` and inside `pairs`.
    fn under(
        binders: Binders,
        pairs: Pairs,
        extent: Option<Extent>,
        site: Option<ArgumentSite>,
    ) -> Self {
        Self {
            owed: Owed::default(),
            route: None,
            telling: false,
            binders,
            pairs,
            pending: VecDeque::new(),
            blocked: Vec::new(),
            progress: false,
            rejected: None,
            escaping: None,
            handed: false,
            reduced: false,
            apart: Vec::new(),
            extent,
            site,
        }
    }

    /// Why a sort this run puts below another is put there: the term it was asked for, held where its slot expects it, at a sort of `quality`. In the check of a solution, the term that offered the solution ([`Context::solved_for`]): `h(k)` holds the type of `k` to the level of `h`'s `@A`, and `k` is what its reader wrote.
    fn held(&self, context: &Context, quality: Quality) -> UniverseConstraintOrigin {
        let (extent, site) = match context.solved_for() {
            Some((extent, site)) => (Some(*extent), site.clone()),
            None => (self.extent, self.site.clone()),
        };

        UniverseConstraintOrigin::Held {
            extent,
            proposition: quality == Quality::Prop,
            site,
        }
    }

    /// Mint a fresh label for opening scopes under structural comparison, recording the type its position gives it, where it gives one, for the lookups that meet the label under it ([`Binders`]). The label itself is ordinary entropy freshness — recording changes nothing about the terms conversion builds.
    fn opening(&mut self, context: &mut Context, hint: Option<&str>, type_: Option<Term>) -> Free {
        let binder = context.fresh(hint);
        if let Some(type_) = type_ {
            self.binders = self.binders.opening(binder, type_);
        }
        binder
    }

    /// Open every binder of `telescope` at a fresh label recorded at its domain, and hand back the labels and what the telescope ends in.
    fn open_telescope<B: Bound>(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<B>,
    ) -> Result<(Vec<Term>, B), ReduceError> {
        telescope.walk_producing(|_, _, domain| {
            Ok(Term::free_var(&self.opening(context, None, Some(domain))))
        })
    }

    /// A cons arm's binders, at the carrier's own domains.
    fn cons_binders(&mut self, context: &mut Context, domains: Vec<Term>) -> Vec<Term> {
        domains
            .into_iter()
            .map(|domain| Term::free_var(&self.opening(context, None, Some(domain))))
            .collect()
    }

    pub fn enqueue(&mut self, by: By, this: Term, that: Term) {
        self.enqueue_at(Relation::Equal, by, this, that);
    }

    /// Say of this run's refusal what a run inside it was refused beside.
    fn refused_beside(&mut self, beside: Option<Beside>) {
        match beside {
            Some(Beside::Rejected(rejected)) => self.rejected = Some(rejected),
            Some(Beside::Escaping(escaping)) => self.escaping = Some(escaping),
            None => {}
        }
    }

    /// [`Self::enqueue`] at `relation`.
    fn enqueue_at(&mut self, relation: Relation, by: By, this: Term, that: Term) {
        self.reduced = true;
        let posed = Keyed::new(Posed {
            by: by.clone(),
            this: this.clone(),
            that: that.clone(),
            relation,
            pairs: self.pairs.clone(),
        });
        if !self.owed.pose(posed, &self.binders) {
            return;
        }

        self.pending.push_back(Problem {
            by,
            this,
            that,
            binders: self.binders.clone(),
            pairs: self.pairs.clone(),
            relation,
            flow: None,
        });
    }

    /// Stand what this step poses from here on inside one more unfolding: of `this` against `that` where both were opened, and of the one that was where the other has nothing to open. Every step that opens a recursive definition poses what it opened through here, so a problem posed inside an unfolding is never the problem posed outside it ([`Posed`]).
    fn unfolded(&mut self, context: &mut Context, this: Option<&Term>, that: Option<&Term>) {
        self.note_opened([this.is_some(), that.is_some()]);
        self.pairs = match (this, that) {
            (Some(this), Some(that)) => {
                // What the comparison in hand rests on, where the path does not hold the pair already, as the certifier's pairs record it: met again and not re-stuck, a pair is unfolded as it would be on a path that does not hold it.
                if !self.pairs.hold(this, that) {
                    context.note_unfolded(this, that);
                }
                self.pairs.unfolding(this.clone(), that.clone())
            }
            (Some(head), None) | (None, Some(head)) => self.pairs.opening(head.clone()),
            (None, None) => return,
        };
    }

    /// The step in hand reduced its pair to `this` and `that`, where the run keeps a route.
    fn note_reduced(&mut self, this: &Term, that: &Term) {
        if let Some(step) = self.route.as_mut().and_then(Route::in_hand) {
            step.reduced = Some([this.clone(), that.clone()]);
        }
    }

    /// The step in hand opened a definition of each side `opened` marks to pose what it posed, where the run keeps a route.
    fn note_opened(&mut self, opened: [bool; 2]) {
        if let Some(step) = self.route.as_mut().and_then(Route::in_hand) {
            step.opened = [0, 1].map(|side| step.opened[side] || opened[side]);
        }
    }

    /// Enqueue the bodies of two two-binder cons arms (`Bytes`/`List`) for comparison, opened under shared fresh binders for `(head, tail)` at the carrier's domains ([`Convert::cons_binders`]).
    fn compare_cons_two(
        &mut self,
        context: &mut Context,
        domains: Vec<Term>,
        this: Scope<Two>,
        that: Scope<Two>,
    ) {
        let o = self.cons_binders(context, domains);
        self.enqueue(
            By::Lookup,
            this.open(&[&o[0], &o[1]]),
            that.open(&[&o[0], &o[1]]),
        );
    }

    fn dequeue(&mut self, context: &Context) -> Result<Option<Problem>, ReduceError> {
        context.spend(Cost::STEP)?;

        Ok(self.pending.pop_front())
    }

    /// Two function types, the domains as equations whatever is asked of the types, and the codomains at `codomain`: below where the two types are, which is what makes subsumption a relation over the function type and no property of who walks it.
    fn compare_func_type(
        &mut self,
        context: &mut Context,
        this: FuncType,
        that: FuncType,
        codomain: Relation,
    ) -> Result<bool, ReduceError> {
        // Plicity is part of a function type's identity and calling convention: an explicit slot and an implicit/witness slot are *not* convertible even when their domains and results are, so that a convertible annotation or alias can never reinterpret which binders elaboration inserts. Compare the whole plicity vector (arity included) up front — the telescope walk below then compares the dependent domains.
        if !this.telescope.same_marks(&that.telescope) {
            return Ok(false);
        }
        // Both telescopes opened at one shared variable per binder, each entry once, so the dependent domains speak of the same binder without either side's tail being rewritten per binder.
        let mut walk = Lockstep::new(&this.telescope, &that.telescope);
        loop {
            match walk.step() {
                Step::Entries { left, right, .. } => {
                    let domain = left.clone();
                    self.enqueue(By::sort(), left, right);
                    walk.advance_fresh(|hint| self.opening(context, hint, Some(domain.clone())));
                }
                Step::Bodies(left, right) => {
                    self.enqueue_at(codomain, By::sort(), left, right);
                    return Ok(true);
                }
                Step::Mismatch => return Ok(false),
            }
        }
    }

    /// η-frame at a lambda: open its telescope at fresh argument variables (recorded openings — see [`Convert::opening`]), each at the domain the lambda annotates it with, and recover the codomain after instantiating them where the goal is compared at a function type, and a lookup where it is not. Hands back the variables, the lambda's body at them, and what the body is compared by.
    fn func_eta_args(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<Term>,
        by: &By,
    ) -> Result<(Vec<Term>, Term, By), ReduceError> {
        let (ys, body) = self.open_telescope(context, telescope)?;
        let output = match by.type_().map(|type_| &**type_) {
            Some(Subterm::FuncType(FuncType { telescope, .. })) => {
                By::Type(telescope.open(&ys.iter().collect::<Vec<_>>()))
            }
            _ => By::Lookup,
        };
        Ok((ys, body, output))
    }

    fn compare_func(
        &mut self,
        context: &mut Context,
        this: Func,
        that: Func,
        by: By,
    ) -> Result<bool, ReduceError> {
        // Plicity is part of a function's canonical identity. Well-typed functions compared at the same function type necessarily agree, but the explicit check preserves the Core invariant and rejects malformed or pre-elaboration terms that reach conversion unexpectedly.
        if !this.telescope.same_marks(&that.telescope) {
            return Ok(false);
        }
        if by.type_().is_none() {
            return self.compare_bare_func(context, &this.telescope, &that.telescope);
        }
        let (ys, this_body, output) = self.func_eta_args(context, &this.telescope, &by)?;
        let y_refs = ys.iter().collect::<Vec<_>>();
        self.enqueue(output, this_body, that.telescope.open(&y_refs));

        Ok(true)
    }

    /// Two lambdas a position compares at no type: their bodies under one shared set of binders, where each binder's two annotations may be one type's. The certifier compares the annotations there too, where at a function type neither checker reads them, the binder standing at that type's domain.
    ///
    /// **Two annotations are apart where neither is a type below the other**, as a check holds an annotation to its domain, since a check may have raised a universe in one of the two. Two apart in nothing but levels are left to their function type, as two instances of a definition passed bare are, and a pair not decided yet is not told apart: what is asked here solves nothing and joins no level.
    ///
    /// What tells two apart is an arm's case, since two lambdas that meet are of one type, but where an equation is asked about, which answers no function but its key: `Tag(k + 1)`, as the arm on `n` around one of them spells its domain, beside `Tag(n)`.
    fn compare_bare_func(
        &mut self,
        context: &mut Context,
        this: &Telescope<Term>,
        that: &Telescope<Term>,
    ) -> Result<bool, ReduceError> {
        let mut walk = Lockstep::new(this, that);
        loop {
            match walk.step() {
                Step::Entries { left, right, .. } => {
                    if left != right
                        && left.level_differences(&right, |_| false, &()).is_none()
                        && !self.may_be_below(context, &left, &right)?
                        && !self.may_be_below(context, &right, &left)?
                    {
                        return Ok(false);
                    }
                    walk.advance_fresh(|hint| self.opening(context, hint, Some(left.clone())));
                }
                Step::Bodies(left, right) => {
                    self.enqueue(By::Lookup, left, right);
                    return Ok(true);
                }
                Step::Mismatch => return Ok(false),
            }
        }
    }

    /// Whether nothing tells `lower` from a type below `upper`, asked as a problem of its own under this run's binders and inside its unfoldings, with everything that wrote undone.
    fn may_be_below(
        &self,
        context: &mut Context,
        lower: &Term,
        upper: &Term,
    ) -> Result<bool, ReduceError> {
        let problem = Problem {
            by: By::sort(),
            this: lower.clone(),
            that: upper.clone(),
            binders: self.binders.clone(),
            pairs: self.pairs.clone(),
            relation: Relation::Below,
            flow: None,
        };
        let outcome = context.retracting(|context| problem_outcome(context, problem, None, None));

        Ok(!matches!(outcome?, Outcome::Mismatch(_)))
    }

    /// The relation's own rules, for a problem at below, both sides read forced as the certifier's `subsumes` reads them: two sorts of one quality add `lower ≤ upper`, and two function types of one plicity vector pose each domain as an equation and their codomains at below. Answers whether they decided the problem. A `Prop` against a `Type` is none of them, so it goes on as the equation it is not.
    ///
    /// **A sort left to inference takes the quality of the first sort it meets.** The sort of a type the elaborator left to inference — an unannotated binder's, the goal of a match nothing expects a type of, a parked term's — has a quality nothing has stated ([`UniverseMutation::fresh_sort`](crate::UniverseMutation::fresh_sort)), and holding it to a `Prop` or to a `Type` solves it ([`Context::same_quality`]), as holding it to another such sort makes the two one. The certifier has no such rule and needs none: a quality still open where its declaration closes is a type's, so no elaborated term holds one.
    ///
    /// Any other pair is the equation it is, taken from its written spelling through every step an equation takes: that is sufficient for a subsumption, and it is the whole of one wherever neither side can come to a sort or a function type. A problem those steps leave waiting on a metavariable keeps the relation it was asked at, so it resumes here.
    fn decide_below(
        &mut self,
        context: &mut Context,
        this: &Term,
        that: &Term,
    ) -> Result<bool, ReduceError> {
        let lower = reduce_forced(context, this.clone())?;
        let upper = reduce_forced(context, that.clone())?;
        self.note_reduced(&lower, &upper);

        match (&*lower, &*upper) {
            (
                Subterm::Sort(Sort {
                    quality: below,
                    level: lower,
                }),
                Subterm::Sort(Sort {
                    quality: above,
                    level: upper,
                }),
            ) => {
                // No proposition stands where a type is wanted: two sorts are related where they are one quality, which solves one still open, and each is cumulative in its own levels.
                if !context.same_quality_at(*below, *above, self.extent) {
                    return Ok(false);
                }
                // What is put below is named for the report: a proposition's level and a type's are told apart by nothing else on the path.
                let origin = self.held(context, context.universes().quality(*below));
                context
                    .universes_mut()
                    .add_leq(lower.clone(), upper.clone(), origin)
                    .map_err(ReduceError::Universe)?;

                Ok(true)
            }
            // Plicity is part of a function type's identity, so two of different marks are no codomain question: they go on as the equation, which refuses them.
            (Subterm::FuncType(lower), Subterm::FuncType(upper))
                if lower.telescope.same_marks(&upper.telescope) =>
            {
                self.compare_func_type(context, lower.clone(), upper.clone(), Relation::Below)
            }
            _ => Ok(false),
        }
    }

    /// The value a folded recursive application forces to, or the one-step unfolding when forcing reaches no value — `None` only when neither moves.
    ///
    /// Forcing first is what the certifier does on both sides of every comparison, and on a closed call it is one machine run. The fallback keeps what the one-step rule bought: a call restuck on a variable comes back folded from the force, and unfolding it once still lets the comparison meet a written body.
    fn force_folded_call(context: &mut Context, apply: Apply) -> Result<Option<Term>, ReduceError> {
        let folded: Term = Subterm::Apply(apply.clone()).into();
        let forced = reduce_forced(context, folded.clone())?;
        if forced != folded {
            return Ok(Some(forced));
        }

        unfold_rec_apply(context, apply)
    }

    fn compare_apply(
        &mut self,
        context: &mut Context,
        this: Apply,
        that: Apply,
    ) -> Result<bool, ReduceError> {
        if this.arguments.len() != that.arguments.len() {
            return Ok(false);
        }

        self.enqueue(By::Structure, this.head.clone(), that.head.clone());
        self.compare_spines(context, this, that)?;

        Ok(true)
    }

    /// [`Self::compare_apply`] of two stuck applications, taken at once where neither waits on a metavariable, and otherwise asked in a run of its own, `waiting` being the pair under its raw spelling.
    ///
    /// **A congruence under a head a metavariable holds stuck is sufficient and never necessary.** `?w.eql(x, y)` against `d.eql(x.root, y.root)` are one once `?w` is solved as a record's witness, whose method unfolds to the other side, and posed argument by argument they are apart at `x` against `x.root`, which no solution repairs. So where the run holds, what it solved stays. Where it leaves an argument undecided the pair waits whole, what the run solved standing: an argument's pair waiting alone is refused once the metavariable is solved and the arguments are apart, whatever the head makes of them, as `?v.add(?v.add(a, b), c)` against `?w.add(a, ?w.add(b, c))` are one once both are `Int`'s witness, and apart at `?v.add(a, b)` against `a`. And where it finds the two apart the pair waits whole, what the run solved on its way there withdrawn with it, and is refused once the metavariable is solved and the two are apart still.
    ///
    /// **Under a head that is an unsolved metavariable it is a choice.** `?f(a)` is `g(b)` where `?f` is `g` and `a` is `b`, and wherever else `?f` comes to it: `?f(?f(?a))` against `g(g(g(g(c))))` gives `?a` as `g(g(c))` where `?f` applies `g` twice to `c`. So what it solves is kept where such an application may be imitated ([`Context::imitates`]), by the term that awaits the pair, once nothing it reads can say otherwise, or by a `!` reading its region's monad, and nowhere before.
    fn compare_stuck_apply(
        &mut self,
        context: &mut Context,
        this: Apply,
        that: Apply,
        waiting: Option<Problem>,
    ) -> Result<bool, ReduceError> {
        let Some(waiting) = waiting else {
            return self.compare_apply(context, this, that);
        };

        let guessed = [&this.head, &that.head].into_iter().any(|head| {
            matches!(
                &*zonk_solved_term_metas(context, applied_head(head)),
                Subterm::Metavar(_)
            )
        });
        let committed = context.solutions_committed();
        let (outcome, chosen) = context.kept_where(
            |context| {
                let mut run = Self::under(
                    self.binders.clone(),
                    self.pairs.clone(),
                    self.extent,
                    self.site.clone(),
                );
                let outcome = match run.compare_apply(context, this, that)? {
                    true => run.outcome(context)?,
                    false => Outcome::Mismatch(None),
                };
                let chosen =
                    guessed && !context.imitates() && context.solutions_committed() != committed;

                Ok::<_, ReduceError>((outcome, chosen))
            },
            |(outcome, chosen)| !chosen && !matches!(outcome, Outcome::Mismatch(_)),
        )?;
        self.progress |= !chosen && context.solutions_committed() != committed;
        match outcome {
            Outcome::Converts if !chosen => {}
            Outcome::Converts | Outcome::Blocked(_) | Outcome::Mismatch(_) => {
                self.blocked.push(waiting);
            }
        }

        Ok(true)
    }

    /// [`Self::convert_intrinsic`] of two operations, taken at once where neither is `stuck` on a metavariable, and otherwise asked in a run of its own.
    ///
    /// **A congruence under an operation a metavariable holds stuck is sufficient and never necessary**, as one under a head is ([`Self::compare_stuck_apply`]). `?w.add(4, j - 4) % 4` against `(j - 4) % 4` are one once `?w` is solved as `Nat`'s witness, where the left operand is `j - 4 + 4` and its remainder is the right side's, and posed operand by operand they are apart at `j - 4 + 4` against `j - 4`, which no solution repairs. So where the run holds, what it solved stays, which is what has one answer ([`Self::convert_intrinsic`]). Where an operand is undecided, or would solve something, the pair waits whole: an operand's pair waiting alone is refused once the metavariable is solved and the operands are apart, whatever the operation makes of them. And where it finds the two apart the pair waits whole, what the run solved on its way there withdrawn with it, and is refused once the metavariable is solved and the two are apart still.
    ///
    /// **But what constructors tell apart is apart whatever a metavariable is solved to**: `[1, ..?l]` is no `[]`, and `?n + 5` no `3`. Such a pair is refused where it is first met, and a reader is told the two and never that `?l` was not solved. What is left once a shared constructor is off both sides is no such pair, though it holds exactly where the two do: `f(?x) + 1` against `1` leaves `f(?x)` against `0`, which in an arm on `small(3)`, `small(n)` being `f(n)`, is apart as it is met and one once `?x` is `3`.
    fn convert_stuck_intrinsic(
        &mut self,
        context: &mut Context,
        this: Intrinsic,
        that: Intrinsic,
        stuck: bool,
    ) -> Result<Settled, ReduceError> {
        if !stuck {
            return self.convert_intrinsic(context, this, that);
        }

        let mut run = Self::under(
            self.binders.clone(),
            self.pairs.clone(),
            self.extent,
            self.site.clone(),
        );
        let former = this.is_type_former();
        let read = run.read_intrinsics(context, this, that)?;
        if matches!(read, curios_rules::Outcome::Unequal) {
            return Ok(Settled::Decided(false));
        }

        let committed = context.solutions_committed();
        let outcome = context.kept_where(
            |context| match run.settle_intrinsics(context, former, read) {
                Ok(Settled::Decided(true)) => run.outcome(context),
                Ok(Settled::Decided(false)) => Ok(Outcome::Mismatch(None)),
                Ok(Settled::Waits) => Ok(Outcome::Blocked(Vec::new())),
                Err(error) => Err(error),
            },
            |outcome| !matches!(outcome, Outcome::Mismatch(_)),
        );
        self.progress |= context.solutions_committed() != committed;
        Ok(match outcome? {
            Outcome::Converts => Settled::Decided(true),
            Outcome::Blocked(_) | Outcome::Mismatch(_) => Settled::Waits,
        })
    }

    /// The arguments of two applications of one length, each pair posed at the type the left head's telescope gives it: what is left of two applications whose heads are posed, or held one.
    fn compare_spines(
        &mut self,
        context: &mut Context,
        this: Apply,
        that: Apply,
    ) -> Result<(), ReduceError> {
        // Recover the real argument types from the head's function type so η fires at the correct type (e.g. a unit-typed argument is compared at `()`, where proof irrelevance makes distinct neutrals equal). Where the head's type is unavailable, each is compared by a lookup ([`argument_by`]).
        let param_types = apply_param_types(context, &self.binders, &this.head, &this.arguments)?;

        for (i, (a, b)) in this
            .arguments
            .into_iter()
            .map(|argument| argument.term)
            .zip(that.arguments.into_iter().map(|argument| argument.term))
            .enumerate()
        {
            self.enqueue(argument_by(param_types.as_deref(), i), a, b);
        }

        Ok(())
    }

    /// What two recursive groups are, compared as the binders they are ([`Self::compare_rec`]): member for member their types and their bodies, every member of both opened at one shared label, so no member is unfolded and nothing recurs. It is asked in a run of its own, under the binders and inside the pairs of the problem that asks, so a pair it does not hold leaves nothing behind and goes on to what its caller does next; a group binds no universe, so both sides' members spell the levels of the declaration this comparison is judged in and no width is consulted, as the certifier asks it. A run that ends blocked has decided nothing, and says so: its caller neither holds the pair nor refuses it on that.
    fn two_groups(
        context: &mut Context,
        binders: &Binders,
        pairs: &Pairs,
        this: &Member,
        that: &Member,
    ) -> Result<Outcome, ReduceError> {
        context.kept_where(
            |context| {
                let mut run = Self::under(binders.clone(), pairs.clone(), None, None);
                let one = run.compare_rec(
                    context,
                    &this.recursion().group(),
                    &that.recursion().group(),
                )?;

                match one {
                    true => run.outcome(context),
                    false => Ok(Outcome::Mismatch(None)),
                }
            },
            |outcome| matches!(outcome, Outcome::Converts),
        )
    }

    /// Two applications of one global definition decided by their spines, on the spellings before either side is reduced, each read as solved: a side a solved metavariable stands for is the call it was solved to, so the verdict does not follow whether an implicit was stated or inferred. Two calls whose arguments are equal are equal, and reduction, which unfolds a `let`-defined head into its body on both sides, may leave the two where no rule sees it: the calls may run longer than the budget, or the body may put an argument where no type reaches it. A recursive member's application survives reduction as a folded neutral and reaches [`Self::compare_same_rec_apply`], which compares spines before it unfolds and solves nothing by them until its term holds them; this is the same rule for a head that may not survive, so what a program's conversion accepts cannot depend on whether a definition happened to name itself (a fold through `; ih` names nothing, and `/std/Bytes/to_nat` is one). Congruence is sufficient and never necessary: agreeing spines decide the problem, and a spine that mismatches or blocks decides nothing — the problem falls through to the reduced comparison, where a genuinely different argument may still produce the same value.
    ///
    /// **The spines decide a pair only where they agree with no metavariable solved.** `trim(?t)` against `trim(X)` holds at `?t := X`, and wherever else `trim` takes that value: one answer among those a function that is not injective has, so a choice, and a choice is the pair's term's to take where it has read its parts. Taken where the pair is first met, of two pairs that give one implicit two answers the first would decide the call. So a pair whose spines hold a metavariable and do not agree as they stand answers [`Spun::Open`]: what it reduces to is decided as a run of its own, which solves what it forces — a definition that unfolds to a type former gives its arguments back — and where that is undecided the pair parks whole, under its raw spelling. The term that awaits it asks it again with spines held ([`hold_spines`], [`Context::holding_spines`]), and the two calls are then the first step of their own unfolding, whose arguments may agree by what they solve, under an instance head as under a monomorphic one ([`Convert::agree_at_a_step`]).
    ///
    /// A `use` slot still open is never the spines' to solve: it would take whatever dictionary the other spine names, and under a definition that drops its premise — `def Shelf(b: Bool, use Key(Pick(b))) -> Type = List(Pick(b));` — that is a dictionary the same call takes no notice of where its implicit is written (`documentation/design/surface/concepts-resolve-with-global-coherence.md`). Where spines are held it is passed over ([`arguments_agree`]), and the pair is decided by reduction. Left open, the slot is resolved as every other is; and where the definition keeps its dictionary the reduced types hold it, and comparing them solves the slot there.
    ///
    /// Nor may accepting a pair depend on whether the definition is universe-polymorphic, which one mentioning `Eq` is: its occurrences are instances of one global at levels minted per occurrence. So an instance head qualifies too, on two conditions that keep it an acceptance. Nothing in either spine may be flexible where spines are not held, because extending the rule to every polymorphic function and type former changes what `/std` elaborates to. And the heads are identified *after* the spines, because identifying two instances commits their levels equal — a commitment made only once the spines have earned it, never on the strength of an attempt that falls through, which is the reading `documentation/design/soundness/case-equations-and-their-key.md` gives a speculative match. The certifier compares such a pair by its spines too, before it unfolds either side, and reads further along a call's path than this rule does, through every curried step and through a field read off a call. A method read off a global is no call of a definition to either, and both unfold it.
    fn compare_same_global_apply(
        context: &mut Context,
        binders: &Binders,
        pairs: &Pairs,
        this_term: &Term,
        that_term: &Term,
    ) -> Result<Spun, ReduceError> {
        let (Subterm::Apply(this), Subterm::Apply(that)) = (&**this_term, &**that_term) else {
            return Ok(Spun::Apart);
        };
        if this.arguments.len() != that.arguments.len() {
            return Ok(Spun::Apart);
        }
        let global = |head: &Term| match &**applied_head(head) {
            Subterm::Instance(Instance { name, .. }) => Some(*name),
            _ => None,
        };
        let (Some(this_global), Some(that_global)) = (global(&this.head), global(&that.head))
        else {
            return Ok(Spun::Apart);
        };
        if this_global != that_global {
            return Ok(Spun::Apart);
        }
        // Spines that do not agree may yet, where one holds a metavariable nothing has solved; one that is solved is what it was solved to, so that an implicit inferred is read as one stated is. A type former's are not read so: its node keeps its arguments, so what reduction leaves of the pair is each argument against its own, and each waits as what it is.
        let flexible = |context: &Context| context.any_unsolved([this_term, that_term]);
        let former = context.induct_decl(&this_global).is_some()
            || context.struct_decl(&this_global).is_some();
        let open = |context: &Context| !former && flexible(context);
        let apart = |context: &Context| match open(context) {
            true => Spun::Open,
            false => Spun::Apart,
        };
        // Nothing here solves a metavariable. Where spines are held, the two calls are the first step of their own unfolding, which asks what they agree on ([`Convert::agree_at_a_step`]).
        if (!context.holds_spines() && flexible(context))
            || (context.takes_steps() && open(context))
        {
            return Ok(apart(context));
        }

        let committed = context.solutions_committed();
        let spun = context.kept_where(
            |context| {
                let arguments = arguments_agree(context, binders, pairs, this, that)?;
                // Agreement reached by solving a metavariable is one answer among those a function that is not injective has, and no verdict of conversion's. It does say the two calls are not apart.
                let solved = context.solutions_committed() != committed;
                let converts = arguments != Arguments::Differ
                    && !solved
                    && Self::one_instance(context, this_term, that_term)?;

                Ok::<_, ReduceError>((arguments, solved, converts))
            },
            |(_, _, converts)| *converts,
        );
        let (arguments, solved, converts) = spun?;

        // Past an open slot the spines have decided nothing of the pair.
        Ok(match arguments {
            Arguments::Agree if converts => Spun::Agreed,
            Arguments::Agree if solved && !former => Spun::Solvable,
            Arguments::Agree | Arguments::AgreePastSlot | Arguments::Differ => apart(context),
        })
    }

    /// Whether two calls of one definition whose arguments convert are one at the instances their heads state. A family's name applied in full by one spine is the node it builds, and a definition's is its value at those arguments: the two instances are identified by the name's vector. A curried head is identified as two heads are, and where that declines, the pair goes on to reduction and meets as what it reduces to.
    fn one_instance(
        context: &mut Context,
        this_term: &Term,
        that_term: &Term,
    ) -> Result<bool, ReduceError> {
        let (Subterm::Apply(this), Subterm::Apply(that)) = (&**this_term, &**that_term) else {
            return Ok(false);
        };
        let instances = this_term
            .applied_in_full(&*context)
            .zip(that_term.applied_in_full(&*context))
            .filter(|_| matches!(&*this.head, Subterm::Instance(_)))
            .map(|((name, this), (_, that))| (*name, this.clone(), that.clone()));

        match instances {
            Some((name, this, that)) => Self::compare_instance_levels(context, &name, &this, &that),
            None => {
                Ok(
                    identify_universe_levels(context, &this.head, &that.head, Curried::Declined)?
                        == Identification::Identified,
                )
            }
        }
    }

    /// Compare applications of the same structural recursive member without assuming that member is injective, by the rule [`Self::compare_same_global_apply`] states of a global definition's: so what a program's conversion accepts cannot depend on whether a definition names itself. Spines that convert with nothing solved establish the result by congruence. Spines that agree only by solving a metavariable, or that wait on one, decide nothing until the pair's term holds them ([`hold_spines`]): the pair is decided by its one symmetric delta step as a run of its own, and waits whole where that leaves it undecided ([`Self::open_rec_apply`]). A genuinely different spine triggers the same delta step in this run: distinct arguments may still produce equal results for a recursive function.
    fn compare_same_rec_apply(
        &mut self,
        context: &mut Context,
        this: Apply,
        that: Apply,
        by: By,
        relation: Relation,
    ) -> Result<Settled, ReduceError> {
        if this.arguments.len() != that.arguments.len() {
            return Ok(Settled::Decided(false));
        }

        let holding = context.holds_spines();
        let param_types = apply_param_types(context, &self.binders, &this.head, &this.arguments)?;
        let this_params = this.params().cloned().collect::<Vec<_>>();
        let that_params = that.params().cloned().collect::<Vec<_>>();
        let committed = context.solutions_committed();
        let compared = context.kept_where(
            |context| {
                let mut blocked = false;
                for (index, (a, b)) in this_params.iter().zip(&that_params).enumerate() {
                    let argument = argument_by(param_types.as_deref(), index);
                    match convert_under(context, &self.binders, &self.pairs, &argument, a, b)? {
                        Outcome::Converts => {}
                        Outcome::Blocked(_) => blocked = true,
                        Outcome::Mismatch(_) => return Ok(None),
                    }
                }
                // Agreement reached by solving a metavariable, or spines that wait on one, is one answer among those a recursion that is not injective has: no verdict of conversion's, until the pair's term holds its spines.
                let solved = context.solutions_committed() != committed;

                Ok::<_, ReduceError>(Some((blocked, holding || !(blocked || solved))))
            },
            |compared| matches!(compared, Some((_, true))),
        );
        match compared? {
            Some((true, true)) => Ok(Settled::Decided(self.compare_apply(context, this, that)?)),
            Some((false, true)) => Ok(Settled::Decided(true)),
            Some((_, false)) => self.open_rec_apply(context, this, that, by, relation),
            None => {
                let (this_head, that_head) = (this.head.clone(), that.head.clone());
                let held = self
                    .pairs
                    .hold(&this_head, &that_head)
                    .then(|| (this.clone(), that.clone()));
                let this = unfold_rec_apply(context, this)?;
                let that = unfold_rec_apply(context, that)?;
                Ok(Settled::Decided(match (this, that) {
                    (Some(this), Some(that)) => {
                        // A pair of calls met again inside its own unfolding is apart where both unfoldings re-stick: unfolded again it poses what its first unfolding posed one binder further in. Where one takes its match apart, the unfolding is taken again.
                        let apart = match &held {
                            Some((this_call, that_call)) => {
                                both_restuck(context, [(this_call, &this), (that_call, &that)])?
                            }
                            None => false,
                        };
                        if apart {
                            context.note_met_again(&this_head, &that_head);
                        } else {
                            self.unfolded(context, Some(&this_head), Some(&that_head));
                            self.enqueue(by, this, that);
                        }
                        !apart
                    }
                    _ => false,
                }))
            }
        }
    }

    /// Two calls of one recursive member whose spines may yet agree, decided by their one symmetric delta step as a run of its own, as an open pair of a global definition's calls is decided by what it reduces to: what the step forces is solved, and where it leaves the pair undecided the pair waits whole, for the term that awaits it to hold its spines. Spines that agree by what a solution would give, or that wait on one, are equal at some solution, so where the step finds the two apart the refusal is reduction's, which reads a recursion stuck on `?a % 3` as no `1`, and the pair waits the same way; and so does a pair met again inside its own unfolding, which a metavariable keeps undecided where it would otherwise be apart.
    fn open_rec_apply(
        &mut self,
        context: &mut Context,
        this: Apply,
        that: Apply,
        by: By,
        relation: Relation,
    ) -> Result<Settled, ReduceError> {
        if self.pairs.hold(&this.head, &that.head) {
            context.note_met_again(&this.head, &that.head);
            return Ok(Settled::Waits);
        }
        let pairs = self.pairs.unfolding(this.head.clone(), that.head.clone());
        context.note_unfolded(&this.head, &that.head);
        let (Some(this), Some(that)) = (
            unfold_rec_apply(context, this)?,
            unfold_rec_apply(context, that)?,
        ) else {
            return Ok(Settled::Waits);
        };

        let committed = context.solutions_committed();
        let outcome = context.kept_where(
            |context| {
                let opened = Problem {
                    by,
                    this,
                    that,
                    binders: self.binders.clone(),
                    pairs,
                    relation,
                    flow: None,
                };

                remembered_run(context, opened, false, self.extent, self.site.clone())
            },
            |outcome| !matches!(outcome, Outcome::Mismatch(_)),
        );
        self.progress |= context.solutions_committed() != committed;
        Ok(match outcome? {
            Outcome::Converts => Settled::Decided(true),
            Outcome::Blocked(_) | Outcome::Mismatch(_) => Settled::Waits,
        })
    }

    fn compare_tuple_type(
        &mut self,
        context: &mut Context,
        this: TupleType,
        that: TupleType,
    ) -> Result<bool, ReduceError> {
        // Field labels are part of a tuple type's identity: `{ a : Nat } ≢ { Nat } ≢ { b : Nat }` (the unlabeled "" is just another label). This is deliberately tuple-only — function-type parameter names stay alpha-convertible (see `compare_func_type`, where the hint feeds freshness, never equality). Equal label lists also settle the arity, so the walk below never meets a mismatch.
        if this.telescope.labels() != that.telescope.labels() {
            return Ok(false);
        }
        let mut walk = Lockstep::new(&this.telescope, &that.telescope);
        while let Step::Entries { left, right, .. } = walk.step() {
            let field = left.clone();
            self.enqueue(By::sort(), left, right);
            walk.advance_fresh(|hint| self.opening(context, hint, Some(field.clone())));
        }
        Ok(true)
    }

    fn compare_tuple(&mut self, this: Tuple, that: Tuple, by: By) -> Result<bool, ReduceError> {
        let n = this.fields.len();
        if n != that.fields.len() {
            return Ok(false);
        }

        let cur = match by.type_().map(|type_| &**type_) {
            Some(Subterm::TupleType(TupleType { telescope, .. })) if telescope.len() == n => {
                Some(telescope.clone())
            }
            _ => None,
        };

        self.enqueue_fields(this.fields, that.fields, cur);

        Ok(true)
    }

    fn compare_proj(&mut self, this: Proj, that: Proj) -> Result<bool, ReduceError> {
        if this.field != that.field {
            return Ok(false);
        }
        self.enqueue(By::Structure, this.head, that.head);
        Ok(true)
    }

    fn compare_induct_type(
        &mut self,
        context: &mut Context,
        this: InductType,
        that: InductType,
    ) -> Result<bool, ReduceError> {
        if this.name != that.name
            || this.params.len() != that.params.len()
            || this.indices.len() != that.indices.len()
        {
            return Ok(false);
        }
        if !Self::compare_instance_levels(context, &this.name, &this.universes, &that.universes)? {
            return Ok(false);
        }

        // Recover the declared types from the registry so each argument compares at its own type rather than by a lookup alone. When an index is a proof, that type is a proposition and irrelevance applies — two instances of a family indexed by a proof convert whatever the proofs. Each is compared by a lookup if the inductive is somehow absent or arity-mismatched. The family's arity alone is read, at this side's universes.
        let arity = context
            .induct_facet(&this.name, &this.universes, |at| at.arity())
            .transpose()
            .map_err(ReduceError::Universe)?;
        // The parameters against the arity, then the indices against the telescope it terminates in — the same order the arguments are compared in below.
        let arg_types = match arity {
            Some(arity) if arity.len() == this.params.len() => {
                let mut types = Vec::with_capacity(this.params.len() + this.indices.len());
                let indices = arity.walk(&this.params, |_, _, ty| -> Result<(), ReduceError> {
                    types.push(ty.clone());
                    Ok(())
                })?;

                match indices.len() == this.indices.len() {
                    true => {
                        indices.walk(&this.indices, |_, _, ty| -> Result<(), ReduceError> {
                            types.push(ty.clone());
                            Ok(())
                        })?;
                        Some(types)
                    }
                    false => None,
                }
            }
            _ => None,
        };

        let args = this
            .params
            .into_iter()
            .chain(this.indices)
            .zip(that.params.into_iter().chain(that.indices));
        for (i, (a, b)) in args.enumerate() {
            self.enqueue(argument_by(arg_types.as_deref(), i), a, b);
        }

        Ok(true)
    }

    /// Enqueue each `this`/`that` pair at the type the telescope assigns it (each `rest` opened at the left value), by a lookup once the telescope is exhausted or absent. What the fields of a constructor's value, a struct and a tuple are compared through, and a declaration's parameters: η and proof irrelevance fire at each one's own type.
    fn enqueue_fields<B: Bound>(
        &mut self,
        this: Vec<Term>,
        that: Vec<Term>,
        telescope: Option<Telescope<B>>,
    ) {
        self.enqueue_fields_at(Side::This, this, that, telescope);
    }

    /// [`Self::enqueue_fields`] with each `rest` opened at the values of `read`, which stand on `side` of each pair.
    fn enqueue_fields_at<B: Bound>(
        &mut self,
        side: Side,
        read: Vec<Term>,
        beside: Vec<Term>,
        telescope: Option<Telescope<B>>,
    ) {
        let mut cursor = telescope.as_ref().map(Telescope::cursor);
        for (a, b) in read.into_iter().zip(beside) {
            let domain = cursor
                .as_ref()
                .and_then(Cursor::entry)
                .map(|entry| entry.domain);
            let by = match (domain, cursor.as_mut()) {
                (Some(ty), Some(cursor)) => {
                    cursor.advance(a.clone());
                    By::Type(ty)
                }
                _ => By::Lookup,
            };
            let [this, that] = side.pair(a, b);
            self.enqueue(by, this, that);
        }
    }

    /// Enqueue two nominal structs' parameters at the types their declaration assigns them, as the certifier compares them.
    fn enqueue_struct_params(
        &mut self,
        context: &mut Context,
        name: &Global,
        universes: &Universes,
        this: Vec<Term>,
        that: Vec<Term>,
    ) -> Result<(), ReduceError> {
        let parameters = context
            .struct_facet(name, universes, |at| at.parameters())
            .transpose()
            .map_err(ReduceError::Universe)?;
        self.enqueue_fields(this, that, parameters);

        Ok(())
    }

    fn compare_variant(
        &mut self,
        context: &mut Context,
        this: Variant,
        that: Variant,
    ) -> Result<bool, ReduceError> {
        if this.name != that.name
            || this.tag != that.tag
            || this.params.len() != that.params.len()
            || this.payload.len() != that.payload.len()
        {
            return Ok(false);
        }
        if !Self::compare_instance_levels(context, &this.name, &this.universes, &that.universes)? {
            return Ok(false);
        }

        // Recover the payload types from the constructor's registry telescope (instantiated at this side's parameters) so each payload field compares at its own type — η and proof irrelevance fire per field. Same recovery `erase` uses; each is compared by a lookup if the inductive is somehow absent. That one constructor of the family is read, at this side's universes, and the family's arity for its parameters, as the certifier compares them.
        let telescope = context
            .induct_facet(&this.name, &this.universes, |at| {
                at.payload(&this.tag, &this.params).transpose()
            })
            .transpose()
            .map_err(ReduceError::Universe)?
            .flatten();
        let parameters = context
            .induct_facet(&this.name, &this.universes, |at| at.arity())
            .transpose()
            .map_err(ReduceError::Universe)?;

        self.enqueue_fields(this.params, that.params, parameters);
        self.enqueue_fields(this.payload, that.payload, telescope);

        Ok(true)
    }

    fn compare_struct_type(
        &mut self,
        context: &mut Context,
        this: StructType,
        that: StructType,
    ) -> Result<bool, ReduceError> {
        if this.name != that.name || this.params.len() != that.params.len() {
            return Ok(false);
        }
        if !Self::compare_instance_levels(context, &this.name, &this.universes, &that.universes)? {
            return Ok(false);
        }

        self.enqueue_struct_params(
            context,
            &this.name,
            &this.universes,
            this.params,
            that.params,
        )?;

        Ok(true)
    }

    fn compare_struct(
        &mut self,
        context: &mut Context,
        this: Struct,
        that: Struct,
    ) -> Result<bool, ReduceError> {
        if this.name != that.name
            || this.params.len() != that.params.len()
            || this.fields.len() != that.fields.len()
        {
            return Ok(false);
        }
        if !Self::compare_instance_levels(context, &this.name, &this.universes, &that.universes)? {
            return Ok(false);
        }

        // Recover the field types from the registry (instantiated at this side's parameters) so each field compares at its own type — η and proof irrelevance fire per field, as `compare_tuple` does with the tuple type's telescope. Each is compared by a lookup if the struct is somehow absent.
        let telescope = match context.struct_decl(&this.name).cloned() {
            Some(struct_decl) => Some(
                struct_decl
                    .universe_context
                    .read_at(&struct_decl.arity, &this.universes)
                    .map_err(ReduceError::Universe)?
                    .open(&this.params.iter().collect::<Vec<_>>()),
            ),
            None => None,
        };

        self.enqueue_struct_params(
            context,
            &this.name,
            &this.universes,
            this.params,
            that.params,
        )?;

        self.enqueue_fields(this.fields, that.fields, telescope);

        Ok(true)
    }

    /// The binders an arm of `tag`'s case is opened at: its constructor's telescope over the scrutinee's parameters, where a lookup typed the scrutinee as `family` and the family states a constructor of the arm's `arity`, and binders with no type otherwise.
    fn arm_payload(
        &mut self,
        context: &mut Context,
        family: Option<(&Global, &Universes, &[Term])>,
        tag: &Atom,
        arity: usize,
    ) -> Result<Vec<Term>, ReduceError> {
        let signature = match family {
            Some((name, universes, params)) => {
                declared_facet(context, name, universes, params, |at| {
                    at.payload(tag, params).transpose()
                })?
                .flatten()
            }
            None => None,
        }
        .filter(|signature| signature.len() == arity);

        Ok(match signature {
            Some(signature) => self.open_telescope(context, &signature)?.0,
            None => (0..arity)
                .map(|_| Term::free_var(&self.opening(context, None, None)))
                .collect(),
        })
    }

    /// Two stuck eliminations, part by part. The arms' binders are opened at the types their position gives them, read off the left elimination's scrutinee, which the right one's is posed as equal to: a constructor's arm at its telescope over the scrutinee's parameters, and a cons arm at its carrier's domains ([`Convert::cons_binders`]). So a proof an arm binds is one where the arm's body is compared, as it is in the certifier. Where no lookup types the scrutinee, or its family states no constructor of the arm's arity, the binders carry no type. An arm's body is compared by a lookup: with its binders typed, a lookup reads what a type directs between two neutrals in it, a literal opens its own eta, and two literals are compared by their parts.
    fn compare_match(
        &mut self,
        context: &mut Context,
        this: Match,
        that: Match,
    ) -> Result<bool, ReduceError> {
        let head = this.head.clone();
        // Where the two matches state the instance they eliminate, the instances are posed as equal, the scrutinees at the instance, a typed position where two proofs are one unread, and the instance is the scrutinee's type with no lookup, as the certifier takes it. One that states an instance and one that states none are two terms.
        let scrutinee = match (this.cases.stated().cloned(), that.cases.stated().cloned()) {
            (Some(this_stated), Some(that_stated)) => {
                self.enqueue(By::sort(), this_stated.clone(), that_stated);
                self.enqueue(By::Type(this_stated.clone()), this.head, that.head);

                Some(reduce_forced(context, this_stated)?)
            }
            (None, None) => {
                let scrutinee = match looked_up(context, &self.binders, &head)? {
                    Some(type_) => Some(reduce_forced(context, type_)?),
                    None => None,
                };
                self.enqueue(By::Lookup, this.head, that.head);

                scrutinee
            }
            _ => return Ok(false),
        };

        self.enqueue(By::sort(), this.goal, that.goal);

        match (this.cases, that.cases) {
            (
                Cases::Bool {
                    false_case: this_false,
                    true_case: this_true,
                },
                Cases::Bool {
                    false_case: that_false,
                    true_case: that_true,
                },
            ) => {
                self.enqueue(By::Lookup, this_false, that_false);
                self.enqueue(By::Lookup, this_true, that_true);
                Ok(true)
            }

            // A key one side writes no arm for is its catch-all's there, and every key neither writes is both catch-alls' ([`keys_paired`]).
            (
                Cases::Switch {
                    keys: this_keys,
                    default: this_default,
                },
                Cases::Switch {
                    keys: that_keys,
                    default: that_default,
                },
            ) => {
                let Some(compared) =
                    keys_paired((&this_keys, &this_default), (&that_keys, &that_default))
                else {
                    return Ok(false);
                };
                for (this, that) in compared {
                    self.enqueue(By::Lookup, this.clone(), that.clone());
                }

                Ok(true)
            }

            // The pattern is elaboration-time data, fully reflected in the arm's scope once checked — convertibility ignores it. A catch-all stands for each constructor its own arms do not name, so it is compared with the arm the other writes for it ([`paired`]).
            (
                Cases::Induct {
                    cases: this_cases,
                    default: this_default,
                    ..
                },
                Cases::Induct {
                    cases: that_cases,
                    default: that_default,
                    ..
                },
            ) => {
                let family = match scrutinee.as_deref() {
                    Some(Subterm::InductType(InductType {
                        name,
                        universes,
                        params,
                        ..
                    })) => Some((name, universes, params.as_slice())),
                    _ => None,
                };
                let Some(compared) = paired(
                    (&this_cases, this_default.as_ref()),
                    (&that_cases, that_default.as_ref()),
                    || {
                        let (name, ..) = family?;
                        Some(context.induct_decl(name)?.constructors().len())
                    },
                ) else {
                    return Ok(false);
                };

                for pair in compared {
                    let (this, that) = match pair {
                        Paired::Arms(tag, this_arm, that_arm) => {
                            if this_arm.arity() != that_arm.arity() {
                                return Ok(false);
                            }
                            let payload =
                                self.arm_payload(context, family, tag, this_arm.arity())?;
                            let payload = payload.iter().collect::<Vec<_>>();
                            (this_arm.open(&payload), that_arm.open(&payload))
                        }
                        Paired::ArmAndDefault(tag, arm, default) => {
                            let payload = self.arm_payload(context, family, tag, arm.arity())?;
                            (
                                arm.open(&payload.iter().collect::<Vec<_>>()),
                                default.clone(),
                            )
                        }
                        Paired::DefaultAndArm(tag, default, arm) => {
                            let payload = self.arm_payload(context, family, tag, arm.arity())?;
                            (
                                default.clone(),
                                arm.open(&payload.iter().collect::<Vec<_>>()),
                            )
                        }
                        Paired::Defaults(this, that) => (this.clone(), that.clone()),
                    };
                    self.enqueue(By::Lookup, this, that);
                }

                Ok(true)
            }

            (
                Cases::FreeMonoid {
                    carrier: this_carrier,
                },
                Cases::FreeMonoid {
                    carrier: that_carrier,
                },
            ) => {
                let domains = this_carrier.cons_domains();

                match (this_carrier, that_carrier) {
                    (
                        Carrier::Nat {
                            empty_case: this_empty,
                            cons_case: this_cons,
                        },
                        Carrier::Nat {
                            empty_case: that_empty,
                            cons_case: that_cons,
                        },
                    ) => {
                        self.enqueue(By::Lookup, this_empty, that_empty);

                        // The unary cons arm binds the predecessor alone; open both under a shared fresh binder and compare the bodies.
                        let o = self.cons_binders(context, domains);
                        self.enqueue(
                            By::Lookup,
                            this_cons.open(&[&o[0]]),
                            that_cons.open(&[&o[0]]),
                        );

                        Ok(true)
                    }
                    (
                        Carrier::Bytes {
                            empty_case: this_empty,
                            cons_case: this_cons,
                            ..
                        },
                        Carrier::Bytes {
                            empty_case: that_empty,
                            cons_case: that_cons,
                            ..
                        },
                    ) => {
                        self.enqueue(By::Lookup, this_empty, that_empty);
                        self.compare_cons_two(context, domains, this_cons, that_cons);

                        Ok(true)
                    }
                    (
                        Carrier::List {
                            elem: this_elem,
                            empty_case: this_empty,
                            cons_case: this_cons,
                        },
                        Carrier::List {
                            elem: that_elem,
                            empty_case: that_empty,
                            cons_case: that_cons,
                        },
                    ) => {
                        self.enqueue(By::sort(), this_elem, that_elem);
                        self.enqueue(By::Lookup, this_empty, that_empty);
                        self.compare_cons_two(context, domains, this_cons, that_cons);

                        Ok(true)
                    }
                    // Distinct carriers are never structurally convertible.
                    _ => Ok(false),
                }
            }

            // Unreachable under the dispatch guard (same `Cases` discriminant); distinct kinds are never structurally convertible.
            _ => Ok(false),
        }
    }

    fn compare_rec(
        &mut self,
        context: &mut Context,
        this: &RecGroup,
        that: &RecGroup,
    ) -> Result<bool, ReduceError> {
        if this.length() != that.length() {
            return Ok(false);
        }

        let names = (0..this.length())
            .map(|_| self.opening(context, None, None))
            .collect::<Vec<_>>();
        let labels = names.iter().map(Term::free_var).collect::<Vec<_>>();
        let labels = labels.iter().collect::<Vec<_>>();
        // Each member at the type the group states for it, which may name every member.
        for (name, member) in names.iter().zip(this.iter()) {
            self.binders = self.binders.opening(*name, member.type_.open(&labels));
        }

        for (this_member, that_member) in this.iter().zip(that.iter()) {
            let (this_type, this_body) = (&this_member.type_, &this_member.body);
            let (that_type, that_body) = (&that_member.type_, &that_member.body);
            self.enqueue(By::sort(), this_type.open(&labels), that_type.open(&labels));
            self.enqueue(
                By::Type(this_type.open(&labels)),
                this_body.open(&labels),
                that_body.open(&labels),
            );
        }

        Ok(true)
    }

    /// Whether `literal` is opened against `other`: at its own type, which the goal states, and where the goal's type still waits on an unsolved metavariable, the literal then being what may solve it. There nothing holds the two sides to one type yet, so `other` has to be a side a lookup types, which a term whose head says its type is not: a literal with no field would convert with anything.
    ///
    /// No other goal takes a literal's eta, as none does in the certifier, which reads no metavariable. A pair no type directs is compared at the one a lookup gives it ([`own_type`]). Nor does a literal that is not opened end its pair: a recursive member or a folded call beside it is unfolded before the two are apart.
    fn opens(
        &self,
        context: &mut Context,
        literal: &Subterm,
        other: &Term,
        by: &By,
    ) -> Result<bool, ReduceError> {
        let Some(at) = by.type_() else {
            return Ok(false);
        };

        Ok(literal.is_literal_of(at)
            || (blocked_on_unsolved_metavar(context, at)
                && synth_neutral(context, &self.binders, &Opened::default(), other)?.is_some()))
    }

    fn eta_expand_func(
        &mut self,
        context: &mut Context,
        side: Side,
        func: Func,
        other: Term,
        by: By,
    ) -> Result<bool, ReduceError> {
        let (ys, body, output) = self.func_eta_args(context, &func.telescope, &by)?;
        let [this, that] = side.pair(body, Term::apply(other, ys));
        self.enqueue(output, this, that);
        Ok(true)
    }

    fn eta_expand_tuple(
        &mut self,
        side: Side,
        tuple: Tuple,
        other: Term,
        by: By,
    ) -> Result<bool, ReduceError> {
        let n = tuple.fields.len();
        let cur = match by.type_().map(|type_| &**type_) {
            Some(Subterm::TupleType(TupleType { telescope, .. })) if telescope.len() == n => {
                Some(telescope.clone())
            }
            Some(Subterm::TupleType(_)) => return Ok(false),
            _ => None,
        };

        let projections = (0..n)
            .map(|i| Term::proj(other.clone(), i))
            .collect::<Vec<_>>();
        self.enqueue_fields_at(side, tuple.fields, projections, cur);

        Ok(true)
    }

    fn eta_expand_struct(
        &mut self,
        context: &mut Context,
        side: Side,
        struct_: Struct,
        other: Term,
        by: By,
    ) -> Result<bool, ReduceError> {
        let n = struct_.fields.len();

        // Recover the field types from the registry, exactly as `compare_struct` does — a `Struct` value carries no telescope of its own, unlike a `Tuple`'s inline `TupleType`.
        let cur = match by.type_().map(|type_| &**type_) {
            Some(Subterm::StructType(StructType {
                name,
                universes,
                params,
            })) if *name == struct_.name => match context.struct_decl(name).cloned() {
                Some(struct_decl) => Some(
                    struct_decl
                        .universe_context
                        .read_at(&struct_decl.arity, universes)
                        .map_err(ReduceError::Universe)?
                        .open(&params.iter().collect::<Vec<_>>()),
                ),
                None => None,
            },
            _ => None,
        };

        let projections = (0..n)
            .map(|i| Term::proj_struct(other.clone(), struct_.name, i))
            .collect::<Vec<_>>();
        self.enqueue_fields_at(side, struct_.fields, projections, cur);

        Ok(true)
    }

    fn eta_expand_neutral(
        &mut self,
        context: &mut Context,
        this: Term,
        that: Term,
        by: &By,
    ) -> Result<bool, ReduceError> {
        let Some(type_) = by.type_() else {
            return Ok(false);
        };
        match Term::unwrap_or_clone(type_.clone()) {
            Subterm::FuncType(FuncType { telescope, .. }) => {
                let (ys, output_type) = self.open_telescope(context, &telescope)?;
                self.enqueue(
                    By::Type(output_type),
                    Term::apply(this, ys.clone()),
                    Term::apply(that, ys),
                );
                Ok(true)
            }
            // Each projection at the type its field has, opened at the left side's preceding projections, as the certifier's Σ eta compares them: a field at a proposition or at a type with no field is decided by that type, where their heads alone never meet.
            Subterm::TupleType(TupleType { telescope, .. }) => {
                let n = telescope.len();
                let projections = |term: &Term| {
                    (0..n)
                        .map(|i| Term::proj(term.clone(), i))
                        .collect::<Vec<_>>()
                };
                self.enqueue_fields(projections(&this), projections(&that), Some(telescope));
                Ok(true)
            }
            // A struct the elaborator has judged, each projection at the type its field has, opened at the left side's preceding projections, as the certifier's eta at a struct compares them: the formation rules refused a struct that reaches itself through the positions this opens, so the problems it poses end.
            Subterm::StructType(StructType {
                name,
                universes,
                params,
            }) => {
                profile!("convert::eta_struct");
                let Some(struct_decl) = context.struct_decl(&name).cloned() else {
                    return Ok(false);
                };
                if struct_decl.param_count() != params.len() {
                    return Ok(false);
                }
                let fields = struct_decl
                    .universe_context
                    .read_at(&struct_decl.arity, &universes)
                    .map_err(ReduceError::Universe)?
                    .open(&params.iter().collect::<Vec<_>>());
                let n = fields.len();
                let projections = |term: &Term| {
                    (0..n)
                        .map(|i| Term::proj_struct(term.clone(), name, i))
                        .collect::<Vec<_>>()
                };
                self.enqueue_fields(projections(&this), projections(&that), Some(fields));
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    /// Solve `?id[spine] ≈ t` (the rigid side, already in weak-head normal form). Implements the pattern fragment: embedded-metavariable guard, occurs check, spine-as-renaming inversion (which subsumes the scope check), and re-validation against the frozen birth context, before committing the solution in birth-named form.
    fn solve(
        &mut self,
        context: &mut Context,
        metavar: &Metavar,
        t: &Term,
    ) -> Result<Solved, ReduceError> {
        profile!("convert::solve");
        let judged = context.hearing().map(|hearing| {
            judged!(
                Hearing::SOLUTION,
                hearing.solves(&Term::from(Subterm::Metavar(metavar.clone())), t)
            )
        });
        let candidacy = self.solved(context, metavar, t);
        if let Some(judged) = judged {
            judged.outcome(match &candidacy {
                Ok(Candidacy {
                    solved: Solved::Done,
                    ..
                }) => curios_tracing::Outcome::Holds,
                Ok(Candidacy {
                    solved: Solved::Postponed,
                    ..
                }) => curios_tracing::Outcome::Blocked,
                Ok(Candidacy {
                    solved: Solved::Failed,
                    ..
                }) => curios_tracing::Outcome::Mismatch,
                Err(_) => curios_tracing::Outcome::Failed,
            });
            if let Ok(candidacy) = &candidacy {
                if let Some(check) = candidacy.check {
                    judged.check(check);
                }
                if let (Some(name), Some(hearing)) = (&candidacy.out_of_scope, context.hearing()) {
                    judged.name(&hearing.term(&mention_term(name)));
                }
            }
        }

        // A candidate the scope check refused is what the problem comes to where nothing else solves it: the binder it would carry out of its scope is said beside the mismatch.
        if let Ok(Candidacy {
            solved: Solved::Failed,
            out_of_scope: Some(binder),
            ..
        }) = &candidacy
        {
            self.escaping = Some(Box::new(Escaping {
                metavar: metavar.clone(),
                candidate: t.clone(),
                binder: *binder,
            }));
        }

        candidacy.map(|candidacy| candidacy.solved)
    }

    /// [`Self::solve`] past its judgment, beside the check that held the candidate back or refused it, where one did.
    fn solved(
        &mut self,
        context: &mut Context,
        metavar: &Metavar,
        t: &Term,
    ) -> Result<Candidacy, ReduceError> {
        let id = metavar.id;
        // No unknown of conversion's: a recursive group fills its slot and a parked problem its placeholder, and a problem that meets either waits for it.
        if context.owner_fills(id) {
            return Ok(Candidacy::checked(Solved::Postponed, "its owner fills it"));
        }

        // Materialize committed solutions in the candidate before any analysis. A solved metavariable's occurrence still spells the metavariable, and its spine names the frame it was born under — which may hold binders `id`'s frame lacks. Left unmaterialized, those spine names surface in `mentions` and the scope check refuses a candidate whose *resolution* is perfectly scoped (a ground `Future(Option(Nat))` refused for a continuation binder riding an already-solved metavariable's spine — `a_solved_metavariable_in_a_candidate_does_not_strand_the_wake_cascade` holds the case). Materializing also lets the occurs check see a cycle hidden behind a solved metavariable's solution, which the raw spelling conceals.
        // And read by value the `let`'s locals the occurrence does not name ([`by_value`]), ahead of the scope check that would fail the candidate for them.
        let t = &by_value(context, metavar, zonk_solved_term_metas(context, t));
        let metavars = t.metavars();

        // Occurs check: a candidate mentioning `id` itself is an infinite solution. A written `?` stays spelled as it is once solved, as a report shows it, so what it came to is asked too.
        if context
            .unsolved_among(metavars.iter().copied())
            .contains(&id)
        {
            return Ok(Candidacy::checked(Solved::Failed, "occurs check"));
        }

        // Embedded-metavariable guard: any *other* unsolved metavariable in the candidate may carry a wider context than `id`'s, so solving now could let the solution escape its scope. A metavariable whose birth context is *contained* in `id`'s provably cannot smuggle a name out: everything it can ever inject — its spine entries now, its own solution's names later, arriving only through that scope-checked spine — lies inside `id`'s scope already. The exemption is what lets a settle-synthesized lambda type, whose unannotated domains are metavariables minted at the settling expectation's own scope, commit instead of stranding.
        //
        // Nor can one whose birth context goes past `id`'s only by binders the candidate binds itself at each occurrence ([`Context::metavar_bound_by_candidate`]): the occurrence sits where the metavariable was born, so what it comes to names nothing the candidate does not bind. That is a settled lambda's codomain, born under the lambda's binders so that the body's type may name them, in the function type the lambda states.
        //
        // One not contained is *restricted* to `id`'s context instead of holding the candidate back ([`Context::metavar_restriction`]): solved to a stand-in born over `id`'s binders, under the refinements both were born under, and the candidate solved again through it — contained, so the retry does not come back here. Waiting would be for a solution that, once `id` embeds it, could only escape: an implicit minted under a match arm's `v` and embedded in the match's type would leave that type open until a later `read!` pinned it to the region's monad. What cannot be restricted still waits, and so does a candidate the retry does not commit, which leaves no restriction behind.
        let blocking = metavars
            .iter()
            .copied()
            .filter(|other| {
                context.metavar_solution(*other).is_none()
                    && !context.metavar_context_contained(*other, id)
                    && !context.metavar_bound_by_candidate(*other, &metavar_spines(t, *other), id)
            })
            .collect::<Vec<_>>();
        if !blocking.is_empty() {
            let occurrences = metavar_origins(&[t]);
            let restrictions = blocking
                .iter()
                .map(|other| {
                    let provenance = occurrences.get(other)?;
                    let spines = metavar_spines(t, *other);
                    let restriction =
                        context.metavar_restriction(*other, &provenance.0, &spines, metavar)?;
                    Some((*other, provenance.clone(), restriction))
                })
                .collect::<Option<Vec<_>>>();
            if let Some(restrictions) = restrictions {
                let retried = context.kept_where(
                    |context| {
                        for (other, provenance, restriction) in restrictions {
                            context.restrict_metavar(other, provenance, restriction, Some(metavar));
                        }

                        self.solve(context, metavar, t)
                    },
                    |retried| matches!(retried, Solved::Done),
                );
                if matches!(retried?, Solved::Done) {
                    return Ok(Candidacy::solved());
                }
            }

            // Record what blocked this candidate before postponing. A metavariable that never solves is reported by the item drain, and the drain has only the goal's own terms to look at — the blocker rides inside a definition body it cannot see, so the edge must be kept here or the cause is lost.
            context.note_solve_blockers(
                id,
                metavars
                    .iter()
                    .filter(|other| context.metavar_solution(**other).is_none())
                    .filter_map(|other| {
                        occurrences
                            .get(other)
                            .map(|(origin, extent)| (*other, origin.clone(), *extent))
                    })
                    .collect(),
            );

            return Ok(Candidacy::checked(
                Solved::Postponed,
                "embedded metavariable",
            ));
        }

        let Some(entry) = context.metavar_entry(id) else {
            // No birth record (e.g. a synthesis-position hole that never reached a checking site): nothing to validate against, cannot solve.
            return Ok(Candidacy::checked(Solved::Failed, "no birth record"));
        };
        let telescope = entry.telescope().clone();
        let scoped = entry.scoped();
        let born = entry.frames().clone();
        let result = entry.result().clone();

        // Every birthed occurrence carries its full spine: `elaborate_apply` opens telescopes with rebuilt arguments, so no lowered bare copy of a birthed hole survives into compared types. (An empty telescope's identity spine is legitimately empty.)
        assert_eq!(
            metavar.spine.len(),
            telescope.len(),
            "metavariable spine arity diverged from its birth telescope"
        );

        // An identity spine over a telescope its birth frames bind names each birth binder as itself: the candidate is in birth names as it stands, no entry is a subject, and the round trip is the candidate. What is left is the scope check, each free name a binder those frames bind or a declaration's, and an inversion that reads the spine would cost every solve the scope the metavariable was born in.
        let inverted = if metavar.spine.is_identity() && scoped == Scoped::Held {
            for name in &t.mentions() {
                if context.stands_for(name, |local| born.binds_locally(local)) {
                    continue;
                }
                return match past_name(context, &born, t, name)? {
                    Some(read) => self.solved(context, metavar, &read),
                    None => Ok(Candidacy::out_of_scope(Solved::Failed, *name)),
                };
            }

            t.clone()
        } else {
            // Materialize *solved-metavariable* occurrences in the entries too — a solved entry stands for its (possibly variable) value, chains terminate because the occurs check forbids solution cycles, and a deep solved occurrence must take the same spelling the materialized candidate now carries or the abstraction subjects below would never match it. Entries are otherwise deliberately unreduced: a name backed by a definition must stay that name, or an obviously-invertible renaming looks flexible.
            let entries = metavar
                .spine
                .iter()
                .map(|term| zonk_solved_term_metas(context, term))
                .collect::<Vec<_>>();

            // Invert the spine through its *pattern* entries — a syntactic free variable whose name no other entry shares. A non-variable or duplicated entry is simply not invertible; the solution then may not depend on that slot, which the scope check below enforces — pruning in its simplest form.
            //
            // Each entry's multiplicity is counted once, over the spine, rather than by rescanning the spine per entry: a spine is as long as the birth telescope, which is every binder in scope, and a region a hundred `let`s deep solves a metavariable per `!` — rescanning would be a cubic term in a long chain's elaboration.
            let image: Vec<_> = {
                let names = entries
                    .iter()
                    .map(|term| match &**term {
                        Subterm::Var(var) => var.as_free(),
                        _ => None,
                    })
                    .collect::<Vec<_>>();
                let mut multiplicity = HashMap::<&Free, usize>::new();
                for name in names.iter().flatten() {
                    *multiplicity.entry(name).or_default() += 1;
                }

                names
                    .iter()
                    .zip(telescope.iter())
                    .filter_map(|(name, (birth, _))| {
                        let name = (*name)?;
                        // A duplicated image name is ambiguous to invert.
                        let unique = multiplicity.get(name) == Some(&1);
                        unique.then_some((*name, birth))
                    })
                    .collect()
            };
            let mut entry_multiplicity = HashMap::<&Term, usize>::new();
            for entry in &entries {
                *entry_multiplicity.entry(entry).or_default() += 1;
            }

            // Non-pattern entries that are meta-free and pairwise distinct become *abstraction subjects*: every occurrence of the entry inside the candidate rewrites to the entry's birth binder, extending inversion beyond the pattern fragment (the practical "abstracting over non-variable terms" move; the choice of all occurrences is checked by the round-trip verification below and by re-validation). An entry embedding a metavariable, or equal to another entry, stays ambiguous, and the candidate may not depend on it. Each subject contributes both its spellings — as written, and as the reducer exposes it at a whnf position (the candidate's root arrives reduced while deep positions do not) — except a reduced form that is a bare variable, which would collide with the renaming machinery.
            let mut subjects = Vec::new();
            for (entry, (birth, _)) in entries.iter().zip(telescope.iter()) {
                if matches!(&**entry, Subterm::Var(_))
                    || !entry.metavars().is_empty()
                    || entry_multiplicity.get(entry) != Some(&1)
                {
                    continue;
                }

                subjects.push((entry.clone(), *birth));

                // An entry the type level may not reduce (an effectful scrutinee, say) simply contributes no reduced spelling.
                let Some(reduced) = reduce(context, entry.clone()).probed()? else {
                    continue;
                };
                let ambiguous = matches!(&*reduced, Subterm::Var(_))
                    || entries.contains(&reduced)
                    || subjects.iter().any(|(s, _)| *s == reduced);
                if !ambiguous {
                    subjects.push((reduced, *birth));
                }
            }

            let abstracted = match subjects.is_empty() {
                true => t.clone(),
                false => abstract_occurrences(t, &subjects),
            };

            // Scope check, through the inversion: every free variable of the (abstracted) candidate must correspond to exactly one birth binder. A name that is no entry at all can never become one — out of scope; a name only reachable through a non-pattern or duplicated slot is not provably determined — postpone.
            let allowed = image
                .iter()
                .map(|(name, _)| *name)
                .chain(subjects.iter().map(|(_, birth)| *birth))
                .collect::<HashSet<_>>();
            for name in &abstracted.mentions() {
                // A declaration is in scope everywhere and absent from Γ's spine by construction (Γ holds only local binders); a solution may mention one freely. This is what lets an item elaborate independently of the ambient prelude.
                if context.stands_for(name, |local| allowed.contains(local)) {
                    continue;
                }
                // A binder the arms around refined to what stands in its place here still names it: the occurrence is written at the arms' cases and the candidate in its author's names, `At(w)` for a hole handed `a` where an arm solved `w` to `a`, or to what an arm inside solved to `a`. The round trip below holds the two one, and which of two variables one entry stands for is the author's word. Asked of a name the candidate holds alone, since asking reads the arm that refined it, which an idle match is told by.
                if let Mention::Local(binder) = name
                    && let Some(place) = telescope.iter().position(|(birth, _)| birth == binder)
                    && context.refinement_of(binder).is_some()
                {
                    let [named, handed] = [&Term::free_var(binder), &entries[place]].map(|term| {
                        zonk_solved_term_metas(context, &context.spelled_as_refined(term))
                    });
                    if named == handed {
                        continue;
                    }
                }
                if let Some(read) = past_name(context, &born, t, name)? {
                    return self.solved(context, metavar, &read);
                }
                // An occurrence over no binder never reaches the name either, and its candidate waits all the same: what a held conversion solved beside it stands ([`hold_spines`]), and the report says why the rest does not.
                let mentioned = (entries.is_empty() && !self.telling)
                    || entries.iter().any(|entry| entry.mentions_name(name));
                let solved = match mentioned {
                    true => Solved::Postponed,
                    false => Solved::Failed,
                };
                return Ok(Candidacy::out_of_scope(solved, *name));
            }

            // Invert, storing the solution in birth-named form. The identity renaming (every invertible entry still its own birth binder, and nothing abstracted) skips the rewrite — from the abstracted candidate, never the raw one.
            let inverted = if subjects.is_empty() && image.iter().all(|(img, birth)| img == *birth)
            {
                abstracted.clone()
            } else {
                let binders = image.iter().map(|(name, _)| name).collect::<Vec<_>>();
                let birth_vars = image
                    .iter()
                    .map(|(_, birth)| Term::free_var(birth))
                    .collect::<Vec<_>>();
                let refs = birth_vars.iter().collect::<Vec<_>>();
                abstracted.capture(&binders).instantiate(&refs)
            };

            // The equation must hold by construction: resolving the candidate solution back through this occurrence's spine must reproduce the candidate. This guards the whole abstraction/inversion pair — a missed occurrence or an unfaithful rename postpones instead of committing a wrong solution. Syntactic equality is the fast path; an abstraction that matched a *reduced* spelling resolves back to the raw one, so the fallback criterion is definitional — a strict conversion, which cannot solve anything here since past the embedded guard the sides carry at most context-contained metavariables, and an undecided verdict postpones.
            if !metavar.spine.is_empty() {
                let binders = telescope.iter().map(|(name, _)| name).collect::<Vec<_>>();
                let refs = entries.iter().collect::<Vec<_>>();
                let resolved = inverted.capture(&binders).instantiate(&refs);
                let reproduced = resolved == *t
                    || matches!(
                        convert_under(
                            context,
                            &Binders::default(),
                            &Pairs::default(),
                            &By::Lookup,
                            &resolved,
                            t
                        )?,
                        Outcome::Converts
                    );
                if !reproduced {
                    return Ok(Candidacy::checked(
                        Solved::Postponed,
                        "inversion round trip",
                    ));
                }
            }

            inverted
        };

        // Re-validation: the (inverted) candidate must *check* against the metavariable's frozen result type, under its birth context Γ and the refinements it was born under — nothing of an arm it is solved in, all of the arm it was born in — as an *oracle* (`Context::with_oracle`). Stable definitions are kept. Checking (rather than synthesizing then converting) admits candidates that are checkable but not inferable — a bare lambda whose domain only `result` knows, an unannotated tuple — which are still the correct solution at the frozen type. What is committed is the term the check rebuilt, as everywhere elaboration checks a term: the check compares a lambda's annotation with the domain it is checked at by subsumption and rebuilds the lambda at that domain, while the certifier compares the two by conversion, so a candidate committed as it came keeps an annotation the certifier refuses — `(T: Type 0) => Io(T)`, the reduct of `Io` at one instance, standing where `(Type 1) -> Type 1` is wanted — and which side of a problem solved the metavariable would decide whether the program certifies. The validation run itself can solve *other* metavariables (inference may mint and pin fresh implicits); the mark/rollback bracket unwinds those if the candidate is rejected, so a failed oracle leaves no fingerprints.
        //
        // **A candidate refused with a guard set aside is asked again with none in sight.** The key of a guard set aside stands as it is spelled, so that a spelling committed there is one the guard can answer; a check commits none, and a type it reads may rest on what the call computes to whatever the guard says, as `Slot(next(n))` rests on `next(n)` being a successor. So the second reading is the certifier's, which sets no guard aside, and it is asked where the first refused alone. Its other answers stand as any check's do: a candidate it leaves undecided waits, and a budget it spends is the refusal, since whether the candidate fits was not found out.
        let revalidate = |context: &mut Context| {
            context.with_frame(|context| {
                context.assume_birth_scope(&telescope, scoped, &born);

                // The check has three answers. A candidate that checks fits. One whose check leaves something waiting ([`Error::is_undecided`]) has not been judged: a type it met — the frozen type itself, while the metavariable's own type is unsolved, or one inside it — still waits on a metavariable. Read as a rejection, that would make the verdict follow the order parked work is retried in, a candidate refused one retry short of the solution that types it. Any other failure is a meta-free, well-scoped candidate that is not validly typed here. The check is a [`Probe`]: a candidate it could not afford is no rejected candidate, and the budget's refusal propagates instead.
                let checked = context.with_oracle(|context| {
                    context.solving_for(self.extent, self.site.as_ref(), |context| {
                        check(context, &embed(&inverted), result.clone())
                    })
                });
                let error = match checked {
                    Ok(rebuilt) => return Ok(Revalidated::Fits(rebuilt)),
                    Err(error) => error,
                };
                if let Some(refusal) = error.refusal() {
                    return Err(refusal.clone());
                }

                // The refusal is what explains a rejected candidate that looks correct where it was offered, and the report of the problem that offered it ([`Rejected`]).
                Ok(match error.is_undecided() {
                    true => Revalidated::Undecided,
                    false => Revalidated::Refused(error),
                })
            })
        };
        let validated = context.kept_where(
            |context| {
                let revalidated = context.kept_where(
                    |context| context.at_birth(&born, revalidate),
                    |revalidated| !matches!(revalidated, Revalidated::Refused(_)),
                )?;
                let revalidated = match revalidated {
                    Revalidated::Refused(error) if context.has_scrutinee_refinements() => {
                        match context.standing_alone_on(&born, revalidate)? {
                            Revalidated::Refused(_) => Revalidated::Refused(error),
                            alone => alone,
                        }
                    }
                    revalidated => revalidated,
                };
                let Revalidated::Fits(rebuilt) = revalidated else {
                    return Ok(revalidated);
                };

                // The check writes a match on a value whose case it reads as that case's arm, `match n + 1 | 0 => 0 | p + 1 => p end` as `n`, which an arm around the problem may not say it is: under one that takes `n + 1` for `j + 1` the match is `j`. The candidate is then committed as it was checked.
                let stands = match rebuilt == inverted {
                    true => true,
                    false => {
                        let binders = telescope.iter().map(|(name, _)| name).collect::<Vec<_>>();
                        let entries = metavar.spine.iter().collect::<Vec<_>>();
                        let read = rebuilt.capture(&binders).instantiate(&entries);

                        stands_here(context, &born, t, &read)?
                    }
                };

                Ok::<_, ReduceError>(Revalidated::Fits(match stands {
                    true => rebuilt,
                    false => inverted.clone(),
                }))
            },
            |validated| matches!(validated, Revalidated::Fits(_)),
        );
        let solved = match validated? {
            Revalidated::Fits(solution) => {
                context.solve_metavar(id, solution);
                self.progress = true;
                return Ok(Candidacy::solved());
            }
            Revalidated::Undecided => Solved::Postponed,
            Revalidated::Refused(error) => {
                self.rejected = Some(Box::new(Rejected {
                    metavar: metavar.clone(),
                    candidate: t.clone(),
                    error,
                }));
                Solved::Failed
            }
        };
        Ok(Candidacy::checked(solved, "re-validation"))
    }

    /// Park a problem from inside a structural arm, as it is written. Returns `Ok(true)` — a blocked problem is undecided, never a mismatch.
    fn block(&mut self, problem: Problem) -> Result<bool, ReduceError> {
        self.blocked.push(problem);
        Ok(true)
    }

    /// The binders a candidate for `metavar` applied to `arity` arguments abstracts: those of its type where it stands, its birth type read through the occurrence's spine (`Context::metavar_type_at`), each opened at a fresh label under the mark that type gives it — plicity is part of a function's identity (see `compare_func`), so a candidate convertible with that type copies them. `None` where there is no birth record, or the type does not reduce to a function type of that arity.
    fn birth_binders(
        context: &mut Context,
        metavar: &Metavar,
        arity: usize,
    ) -> Result<Option<CandidateBinders>, ReduceError> {
        let Some(type_) = context.metavar_type_at(metavar) else {
            return Ok(None);
        };
        let result = reduce_forced(context, type_)?;
        let Subterm::FuncType(func_type) = &*result else {
            return Ok(None);
        };
        let plicities = func_type.plicities();
        if plicities.len() != arity {
            return Ok(None);
        }

        // Peeling opens each binder as a free variable of its own label (elaborated labels are entropy-fresh), so dependent domains stay well-scoped.
        let mut domains = Vec::with_capacity(arity);
        let mut cursor = func_type.telescope.cursor();
        for plicity in plicities {
            let Entry { domain: ty, .. } =
                cursor.entry().expect("plicities parallel the telescope");
            let binder = cursor.advance_fresh(|hint| context.fresh(hint));
            domains.push((plicity, binder, ty));
        }

        Ok(Some(domains))
    }

    /// Whether `rigid`, reduced under the refinements in view, is a spelling `metavar` may be solved from: where those are not its birth's, the spelling its birth's alone give `rigid_raw` must be the same. The invariant [`Self::solve_at_birth`] protects, for a rule that builds its candidate from the rigid side where that one offers the side itself: a solution must not be derived from a spelling that holds only under refinements the metavariable was not born under.
    fn spelled_at_birth(
        context: &mut Context,
        metavar: &Metavar,
        rigid: &Term,
        rigid_raw: &Term,
    ) -> Result<bool, ReduceError> {
        let Some(birth) = context
            .metavar_entry(metavar.id)
            .map(|entry| entry.frames().clone())
        else {
            return Ok(true);
        };
        if context.reads_the_refinements_of(&birth) {
            return Ok(true);
        }
        let at_birth = context.at_birth(&birth, |context| reduce(context, rigid_raw.clone()))?;

        Ok(at_birth == *rigid)
    }

    /// Flex-apply abstraction — the pattern rule under an application: for `?m(x₁ … xₖ) ≡ t` where each `xᵢ` is a distinct local variable `?m`'s own spine does not carry ([`pattern_variables`]), `?m := λx₁…xₖ. t` is the one solution, and it is offered to [`Self::solve`] over the binders of `?m`'s type where it stands ([`Self::birth_binders`]). `None` where `flex` is no such pattern, or no candidate can be built for it — no such type of that arity, a spelling that holds only under refinements `?m` was not born under — and the pair then goes on to the rules that stood before this one.
    ///
    /// Ahead of [`Self::imitate_flex_apply`], which stays the rule for arguments that are no such variables. For a pattern the abstraction is what the equation states and imitation a guess at it: against `Option(Nat)`, `?m(n)` is imitated as `(n) => Option(n)`, which then holds `n` to `Nat`.
    fn abstract_flex_apply(
        &mut self,
        context: &mut Context,
        flex: &Term,
        rigid: &Term,
        rigid_raw: &Term,
        standing: Option<Standing>,
    ) -> Result<Option<Solved>, ReduceError> {
        let Subterm::Apply(apply) = &**flex else {
            return Ok(None);
        };
        let Some(metavar) = as_metavar(&apply.head).cloned() else {
            return Ok(None);
        };
        if context.owner_fills(metavar.id) {
            return Ok(None);
        }
        let Some(variables) = pattern_variables(context, &metavar, apply) else {
            return Ok(None);
        };
        if !Self::spelled_at_birth(context, &metavar, rigid, rigid_raw)? {
            return Ok(None);
        }
        let Some(domains) = Self::birth_binders(context, &metavar, variables.len())? else {
            return Ok(None);
        };

        // The body at levels of its own where the pair is asked at below, as a bare metavariable's candidate is ([`Self::sorts_of_its_own`]), minted in the transaction that offers it.
        let solved = context.kept_where(
            |context| {
                let own = match standing {
                    Some(standing) => self.sorts_of_its_own(context, &metavar, rigid, standing),
                    None => Ok(None),
                };

                own.and_then(|own| {
                    let binders = domains
                        .iter()
                        .map(|(_, binder, _)| Term::free_var(binder))
                        .collect::<Vec<_>>();
                    let body = own
                        .as_ref()
                        .unwrap_or(rigid)
                        .capture(&variables.iter().collect::<Vec<_>>())
                        .instantiate(&binders.iter().collect::<Vec<_>>());
                    let candidate = Term::func_marked(domains, body);

                    self.solve(context, &metavar, &candidate)
                })
            },
            |solved| matches!(solved, Solved::Done),
        );

        solved.map(Some)
    }

    /// Flex-apply imitation — the restricted higher-order rule: for `?m(a₁ … aₖ) ≡ T(b̄)` where `T` is a nominal (inductive or struct) type constructor or a unary intrinsic type former (`List`, `Box`), commit the *imitation* solution `?m := λx₁…xₖ. T(c̄)`, each `cᵢ` an argument the function's value stands in or `bᵢ` as the rigid side has it, and equate the arguments of the first kind. This is what unifies `?M(?A) ≡ Option(Nat)` for higher-kinded concepts — the same commitment Lean's first-order approximation and Agda's constructor-headed unification make.
    ///
    /// **Which arguments the value stands in is what the goals waiting on `?m` state** ([`function_stated`]): `Monad(?M)` waits, and `Monad` is declared at `(A) => Back(A, S)`, so `?M(?A)` against `Back(Nat, Bool)` is `(A) => Back(A, Bool)` at `Nat`. A premise in scope states its own as a declared witness does, where that function is the rigid side. Two goals that state two functions leave the pair to wait.
    ///
    /// Taken only where it is asked for ([`Context::imitates`]): by a completing term over the conversions it awaits, each having offered its answer first, or by a `!` reading its region's monad. Anywhere else the pair blocks as it is written, since a later part of the term may state the function the imitation would guess at, and `?m(a)` against `T(b, a)` is as well answered by `(x) => T(x, a)`. So a pair met before the goal that states its function needs no wait of its own: that goal is parked by the time the term completes.
    ///
    /// Deliberate restrictions (cf. the guards in `solve`):
    /// - **right-biased where nothing states the function** — for a spine of `k` arguments against `n` rigid arguments, `k < n` commits `?m := λx₁…xₖ. T(b₁, …, b_{n−k}, x₁, …, xₖ)`, the conventional choice kind-currying makes (it is why `Monad (Either e)` works in Haskell). The kept arguments are taken from the rigid side, which a telescope's left-to-right dependency order keeps well-scoped, and `k` is never guessed: it is the spine's own length, checked against `?m`'s frozen birth arity. An equation whose intended solution abstracts another argument is guessed wrong and blocked, and a kind-wrong split (abstracting an index the birth type sorts differently) is refused by the re-validation below before it commits;
    /// - imitation only — the constant (`?m := λ_. T(b̄)`) and projection (`?m := λx. x`) solutions are produced where a witness states them and never guessed;
    /// - a nominal `T` is imitated at an occurrence of its own ([`Self::occurrence_of`]), so the candidate is what a written `(x̄) => T(c̄)` elaborates to and not a function of the one instance it was solved from;
    /// - rigid heads only — nominal constructors and the unary intrinsic formers (`List`, `Box`), whose argument rides inside the `Intrinsic` node, and a variable applied past the spine ([`applied_past`]), a family that is a parameter, which is imitated where a goal states the function and never by the guess;
    /// - flex–flex stays blocked (dispatched before the structural match);
    /// - a rejected or postponed guess *blocks* the problem, never hard-fails it: refuting the imitation does not prove the equation unsatisfiable (a constant solution could still exist), and blocking preserves the drain's retry semantics — a permanently blocked problem surfaces as a type mismatch at its origin.
    ///
    /// The callers' arms fire for *any* `Apply` against a type former's node, and for one a metavariable heads against a variable's; the unsolved-bare-metavariable-head test lives here, and its else branch is the `eta_expand_neutral` fallthrough every other pair takes.
    fn imitate_flex_apply(
        &mut self,
        context: &mut Context,
        flex: Apply,
        rigid: Applied,
        rigid_raw: &Term,
        problem: Problem,
    ) -> Result<bool, ReduceError> {
        let Some(metavar) = as_metavar(&flex.head).cloned() else {
            return self.eta_expand_neutral(context, problem.this, problem.that, &problem.by);
        };
        // An imitation is one function among those the application may stand for, so it is no rule of conversion's: the pair waits as it is written for the term that awaits it, which imitates where it completes, as a `!` does for its region.
        if !context.imitates() {
            return self.block(problem);
        }

        // One transaction: what the goals' witnesses are opened at, the instance the candidate stands at and its equations go with a candidate that is not committed, `solve` bracketing its own re-validation alone.
        let imitated = context.kept_where(
            |context| self.imitated(context, &metavar, &flex, &rigid, rigid_raw),
            |imitated| *imitated,
        );

        match imitated? {
            true => Ok(true),
            false => self.block(problem),
        }
    }

    /// Commit `metavar` to its imitation of `rigid` ([`Self::imitate_flex_apply`]), and pose what is left to hold: each argument the value stands in, read at the spine, against the rigid side's. `false` where no candidate is built, or `solve` does not commit it: nothing is posed then, and the caller undoes what was minted for it.
    fn imitated(
        &mut self,
        context: &mut Context,
        metavar: &Metavar,
        flex: &Apply,
        rigid: &Applied,
        rigid_raw: &Term,
    ) -> Result<bool, ReduceError> {
        // The candidate's binders come from `?m`'s type where it stands, which must itself reduce to a function type of the spine's arity.
        let Some(domains) = Self::birth_binders(context, metavar, flex.arguments.len())? else {
            return Ok(false);
        };
        let values = domains
            .iter()
            .map(|(plicity, binder, _)| (*plicity, *binder))
            .collect::<Vec<_>>();
        let arguments = flex
            .arguments
            .iter()
            .map(|argument| (argument.plicity, argument.term.clone()))
            .collect::<Vec<_>>();

        // What cannot be read yet, a witness still to elaborate among it, leaves the pair undecided, as two goals that state two functions do.
        let stated = FunctionAsked::all(context, metavar.id)
            .and_then(|asked| function_stated(context, &asked, rigid, &values, &arguments))
            .probed_refusal()?
            .unwrap_or(Stated::Apart);
        // One function among several: the type has arguments beside the one the value is taken for.
        let guessed =
            matches!(stated, Stated::Nothing) && values.len() == 1 && rigid.arguments().len() > 1;
        let places = match stated {
            Stated::Places(places) => Some(places),
            // Asked for what an escape leaves undecided ([`escape_of`]), a guess among several is not made: with an argument kept, another function may solve the pair, at another of the arguments or as the argument itself, so what this one would carry out of its scope is no reason. `?M(In(n, Nat))` against `In(n, ?A)` is answered by `(X) => X`, `?A` being `Nat`, as by the `(X) => In(n, X)` guessed.
            Stated::Nothing if self.telling && values.len() < rigid.arguments().len() => None,
            // A variable's application is imitated where a goal states the function, and is never guessed at: it waits for whatever else may state it.
            Stated::Nothing if rigid.is_a_variables() => None,
            Stated::Nothing => last_arguments(rigid.arguments().len(), &values),
            Stated::Apart => None,
        };
        let Some(places) = places else {
            return Ok(false);
        };

        // The invariant `solve_at_birth` protects, upheld here by hand ([`Self::spelled_at_birth`]): where the spelling at `?m`'s birth differs, the nominal shape may be the other refinements' doing — postpone rather than commit.
        if !Self::spelled_at_birth(context, metavar, rigid.type_(), rigid_raw)? {
            return Ok(false);
        }

        let instance = match rigid.family() {
            Some((name, universes)) => Some(Self::occurrence_of(context, name, universes)?),
            None => None,
        };
        // A family among the arguments kept, a transformer's base monad, is at an occurrence of its own as the node is ([`Self::family_arguments`]).
        let kept = rigid
            .arguments()
            .iter()
            .zip(&places)
            .filter(|(_, place)| place.is_none())
            .map(|(argument, _)| argument.clone())
            .collect::<Vec<_>>();
        let mut kept = Self::family_arguments(context, &kept)?.into_iter();
        let arguments = places
            .iter()
            .map(|place| match place {
                Some(place) => place.clone(),
                None => kept
                    .next()
                    .expect("an argument is kept where no value stands"),
            })
            .collect();
        let candidate = Term::func_marked(domains.clone(), rigid.at(instance, arguments));

        // `solve` supplies the occurs check, the embedded-metavariable guard, the spine inversion and scope check (against `?m`'s own birth spine), and re-validation: the candidate is `check`ed against the frozen birth type under the birth context, which is what rejects an ill-kinded imitation before it commits.
        if !matches!(self.solve(context, metavar, &candidate)?, Solved::Done) {
            return Ok(false);
        }

        if guessed {
            context.mark_guessed(metavar.id);
        }
        // At the candidate telescope's domain where the argument is the value itself (mirroring `compare_apply`'s recovered argument types), and by a lookup where the value stands inside it. An argument kept needs no equation: after substitution both sides carry it verbatim.
        let applied = flex.params().collect::<Vec<_>>();
        let binders = values.iter().map(|(_, binder)| binder).collect::<Vec<_>>();
        for (rigid_arg, place) in rigid.arguments().iter().zip(&places) {
            let Some(place) = place else {
                continue;
            };
            let value = values
                .iter()
                .position(|(_, binder)| *place == Term::free_var(binder));
            let (by, flex_arg) = match value {
                Some(value) => (By::Type(domains[value].2.clone()), applied[value].clone()),
                None => (By::Lookup, place.capture(&binders).instantiate(&applied)),
            };
            self.enqueue(by, flex_arg, rigid_arg.clone());
        }

        Ok(true)
    }

    /// The instance a candidate imitating `name`'s node is built at: a fresh occurrence of the family, paired with the instance `universes` the rigid side stands at as conversion pairs two instances, an equation at each level the family is invariant in and a weak one where it is irrelevant.
    ///
    /// Built at the rigid side's own instance, the candidate holds `?m`'s binders to the levels of the one occurrence `?m` happened to be solved from: `?M(?A)` against `Result.{0,0}(Str, Nat)` makes `M` a monad of small payloads alone, and a region that binds a larger one through `Monad/bind` written out is refused where the same region written with `!`, which is handed its monad, is accepted. The weak equation keeps the rigid side's instance wherever it served: the declaration's closing joins the two unless the candidate's binders need the level elsewhere.
    ///
    /// A family still inside its own group stands at levels its unfinished scheme does not count, and one no registry holds has no scheme to instantiate; either is imitated at the rigid side's instance, every level of it being compared there.
    fn occurrence_of(
        context: &mut Context,
        name: &Global,
        universes: &Universes,
    ) -> Result<Universes, ReduceError> {
        let scheme = context
            .induct_decl(name)
            .map(|declaration| declaration.universe_context().clone())
            .or_else(|| {
                context
                    .struct_decl(name)
                    .map(|declaration| declaration.universe_context.clone())
            })
            .filter(|scheme| {
                scheme.parameter_count == universes.levels.len()
                    && scheme.quality_count == universes.qualities.len()
            });
        let Some(scheme) = scheme else {
            return Ok(universes.clone());
        };

        // An occurrence no term wrote: the family is named for a conflict its scheme closes, and placed nowhere.
        let occurrence = Occurrence {
            instantiated: *name,
            extent: None,
        };
        let fresh = context
            .universes_mut()
            .instantiate(&scheme, occurrence)
            .map_err(ReduceError::Universe)?;
        Self::compare_instance_levels(context, name, &fresh, universes)?;

        Ok(fresh)
    }

    /// [`Self::solve`] with a candidate read off a problem's rigid side, at levels of its own: a family among them taken at an occurrence of its own ([`Self::family_at_its_own_occurrence`]), and, where the problem is asked at below, a side that ends in a sort taken with that sort at a level of its own ([`Self::sorts_of_its_own`]). The levels are minted and the candidate offered in one transaction, so one `solve` postpones or refuses leaves no level standing with no term to hold it.
    fn solve_rigid(
        &mut self,
        context: &mut Context,
        metavar: &Metavar,
        candidate: &Term,
        standing: Option<Standing>,
    ) -> Result<Solved, ReduceError> {
        let solved = context.kept_where(
            |context| {
                let own = match standing {
                    Some(standing) => {
                        self.sorts_of_its_own(context, metavar, candidate, standing)?
                    }
                    None => None,
                };
                let own = match own {
                    Some(own) => Some(own),
                    None => Self::family_at_its_own_occurrence(context, candidate)?,
                };

                own.map(|own| self.solve(context, metavar, &own))
                    .transpose()
            },
            |solved| matches!(solved, Some(Solved::Done) | None),
        );
        match solved? {
            Some(solved) => Ok(solved),
            None => self.solve(context, metavar, candidate),
        }
    }

    /// `term` with the sort it ends in at a level of its own, where it ends in one: a `Type` or a `Prop`, or a function type whose codomain ends in one, each read forced as the relation reads it. `None` where it ends in anything else, and the candidate is then the term as it stands.
    ///
    /// A metavariable met at below is held to an inequality, and the other side's own sort is only the nearest solution of it. Solved to that, `S` in `both(@S, f: (Bool) -> S, g: (Bool) -> S)` is the first argument's sort and the second is held to it: the call is admitted in one order and refused in the other, and a declaration that makes it bounds its own callers by that order. The fresh level is bounded by the one it copies in the problem's direction, so the problem holds as asked and a later bound moves the copy alone, the declaration's closing taking the join. It stands for the sort the program would have written at the implicit and takes that level's provenance ([`UniverseSolver::fresh_beside`](crate::UniverseSolver::fresh_beside)), so the call elaborates to what it does with `@Type` or `@Prop` written. The copy is a sort of the kind it copies: a proposition stands for no type, so a metavariable met at `Prop` is a `Prop`. Rocq's `refresh_universes` gives an evar met under cumulativity the same copy, for a universe that cannot move.
    ///
    /// A term none of whose arms is a sort or a function type ends in no sort whatever it is computed from and under any refinement, and is told so by its text, nothing computed ([`ends_in_no_sort`]).
    ///
    /// Each reading is under the refinements `metavar` was born under and no others, for the reason [`Self::solve_at_birth`] gives, and is taken where it is one with the side as the arms here read it ([`stands_here`]). The caller holds the transaction: a level minted and bounded here goes with a candidate `solve` does not commit.
    fn sorts_of_its_own(
        &mut self,
        context: &mut Context,
        metavar: &Metavar,
        term: &Term,
        standing: Standing,
    ) -> Result<Option<Term>, ReduceError> {
        if ends_in_no_sort(context, term) {
            return Ok(None);
        }

        let birth = context
            .metavar_entry(metavar.id)
            .map(|entry| entry.frames().clone());
        let forced = match &birth {
            Some(birth) => {
                context.at_birth(birth, |context| reduce_forced(context, term.clone()))?
            }
            None => reduce_forced(context, term.clone())?,
        };
        // An arm may say otherwise of what the sort is read off: `Fam(pred(n + 2))`, a sort at every successor, is one there and is `Fam(j)` under an arm that takes `n + 2` for `j + 1`. The candidate is then the term as it stands.
        if let Some(birth) = &birth
            && matches!(&*forced, Subterm::Sort(_) | Subterm::FuncType(_))
            && !stands_here(context, birth, term, &forced)?
        {
            return Ok(None);
        }

        match &*forced {
            Subterm::Sort(Sort { quality, level }) => {
                // What is put below is named for the report, as the relation's own rule names it.
                let origin = self.held(context, context.universes().quality(*quality));
                let own = context
                    .universes_mut()
                    .fresh_beside(level, Some(origin.clone()))
                    .map_err(ReduceError::Universe)?;
                let (lower, upper) = match standing {
                    Standing::Over => (level.clone(), own.clone()),
                    Standing::Under => (own.clone(), level.clone()),
                };
                context
                    .universes_mut()
                    .add_leq(lower, upper, origin)
                    .map_err(ReduceError::Universe)?;

                Ok(Some(Term::sort_at(*quality, own)))
            }
            Subterm::FuncType(FuncType { telescope }) => {
                let mut binders = Vec::with_capacity(telescope.len());
                let mut cursor = telescope.cursor();
                while let Some(Entry { mark, domain, .. }) = cursor.entry() {
                    let binder = cursor.advance_fresh(|hint| context.fresh(hint));
                    binders.push((mark, binder, domain));
                }
                let codomain = cursor.body().expect("a cursor past every entry");

                Ok(self
                    .sorts_of_its_own(context, metavar, &codomain, standing)?
                    .map(|own| Term::func_type_marked(binders, own)))
            }
            _ => Ok(None),
        }
    }

    /// `term` at an occurrence of the family's own ([`Self::occurrence_of`]) where it is a family, and `None` where it is anything else or stands at such an occurrence already. A family arrives in two spellings: its name with no argument, and a lambda over a nominal type, which is the name as reduction spells it, each family among that type's parameters taken the same way.
    ///
    /// A type's instance is the one the two sides of its problem are compared at. A family is a function, and what stands at its irrelevant levels is each application's to choose: committed at the instance it was read off, the metavariable is a family of the one occurrence it was solved from. `?M` against the `Option` of an action at `Over(Option, Str, Type)`, `Over` a transformer, made the base monad one of payloads at that action's level alone, and a region binding a larger one through `Over/bind` or `Monad/bind` written out was refused where `!`, which is handed its monad, accepted it. At an occurrence of its own the family is what `Option` or `(A) => Over(Option, Str, A)` written there elaborates to, held to the instance it was read off by an equation where the family is invariant and by a weak one where it is not.
    fn family_at_its_own_occurrence(
        context: &mut Context,
        term: &Term,
    ) -> Result<Option<Term>, ReduceError> {
        if let Some((name, levels)) = Self::bare_family(context, term) {
            let fresh = Self::occurrence_of(context, &name, &levels)?;

            return Ok((fresh != levels).then(|| Term::instance(name, fresh)));
        }

        let Subterm::Func(Func { telescope, .. }) = &**term else {
            return Ok(None);
        };
        let mut binders = Vec::with_capacity(telescope.len());
        let mut cursor = telescope.cursor();
        while let Some(Entry {
            mark,
            domain: annotation,
            ..
        }) = cursor.entry()
        {
            let binder = cursor.advance_fresh(|hint| context.fresh(hint));
            binders.push((mark, binder, annotation));
        }
        let body = cursor.body().expect("a cursor past every entry");

        let family = match &*body {
            Subterm::Func(_) => Self::family_at_its_own_occurrence(context, &body)?,
            Subterm::InductType(node) => {
                let universes = Self::occurrence_of(context, &node.name, &node.universes)?;
                let params = Self::family_arguments(context, &node.params)?;
                (universes != node.universes || params != node.params).then(|| {
                    Subterm::InductType(InductType {
                        universes,
                        params,
                        ..node.clone()
                    })
                    .into()
                })
            }
            Subterm::StructType(node) => {
                let universes = Self::occurrence_of(context, &node.name, &node.universes)?;
                let params = Self::family_arguments(context, &node.params)?;
                (universes != node.universes || params != node.params).then(|| {
                    Subterm::StructType(StructType {
                        universes,
                        params,
                        ..node.clone()
                    })
                    .into()
                })
            }
            _ => None,
        };

        Ok(family.map(|body| Term::func_marked(binders, body)))
    }

    /// The family `term` is the bare name of, with the instance it stands at: a name of a family that takes a parameter, written with no argument. A family that takes none is a type under its bare name, and its instance is compared.
    fn bare_family(context: &Context, term: &Term) -> Option<(Global, Universes)> {
        let Subterm::Instance(Instance { name, universes }) = &**term else {
            return None;
        };
        let name = *name;
        let parameters = context
            .induct_decl(&name)
            .map(|declaration| declaration.param_count() + declaration.index_count())
            .or_else(|| {
                context
                    .struct_decl(&name)
                    .map(|declaration| declaration.param_count())
            })?;

        (parameters > 0).then(|| (name, universes.clone()))
    }

    /// `arguments`, the parameters a family's node is applied to, each one that is itself a family at an occurrence of its own ([`Self::family_at_its_own_occurrence`]), as a transformer's base monad is.
    ///
    /// A family among a node's parameters is compared at its function type, whose domain is the level it was written at, so the node holds that level for every application of the candidate as the node's own instance would.
    fn family_arguments(
        context: &mut Context,
        arguments: &[Term],
    ) -> Result<Vec<Term>, ReduceError> {
        arguments
            .iter()
            .map(|argument| {
                Ok(Self::family_at_its_own_occurrence(context, argument)?
                    .unwrap_or_else(|| argument.clone()))
            })
            .collect()
    }

    /// The metavariable one side of a pair is, where nothing has solved it and the other side is none, with the side it stands on. A side is reduced only where it is written as a metavariable, which an arm may say something of.
    fn hole_beside(
        context: &mut Context,
        this: &Term,
        that: &Term,
    ) -> Result<Option<(Metavar, Standing)>, ReduceError> {
        let mut hole = |side: &Term| match as_metavar(side) {
            Some(_) => reduce(context, side.clone()).map(|reduced| as_metavar(&reduced).cloned()),
            None => Ok(None),
        };

        Ok(match (hole(this)?, hole(that)?) {
            (Some(metavar), None) => Some((metavar, Standing::Under)),
            (None, Some(metavar)) => Some((metavar, Standing::Over)),
            (Some(_), Some(_)) | (None, None) => None,
        })
    }

    /// Solve flex–rigid with the rigid side as the problem writes it, and otherwise with a candidate spelled under the refinements the metavariable was born under.
    ///
    /// **The rigid side as written, wherever reduction changed it and that spelling passes every check.** The problem says the metavariable is that term, so it is a solution whatever refinements stand, and it keeps what reduction unfolded: a call rather than what it computes, a projection off a local definition rather than off what the definition computes, a dictionary by its name rather than its methods. That is what a report shows of the solution, what re-validation elaborates again and what the certifier receives. A raw side headed by a solved metavariable spells what that one was solved to: an implicit another call hands on, as `Eq/sym` does each side of the equation it turns, holds the name its reduct no longer shows.
    ///
    /// **Otherwise the reduct, under the birth's refinements** — a written side out of scope where the metavariable was born, or one that does not re-check there. The drain reduces problems under the live frame, where the refinements of the arm the problem sits in apply — sound for discharging a problem, but not for committing a solution: a metavariable must not be pinned to a value that holds only inside an arm it was not born in (`?k := 0` because the nil arm refined `n := 0`). Where the refinements in view are its birth's — the metavariable solved in the arm it was born in — the reduct is committed as reduced; otherwise the original rigid term is re-reduced under its birth's alone and solved against that spelling. That spelling is committed only where it is one with the side as the arms here read it ([`stands_here`]): an arm keys an operator or a recursion's call to a spelling of its own, which the same term computes past at the birth. A problem whose verdict changes at the birth's refinements is the other refinements' doing — nothing is globally forced, so it postpones rather than failing or committing.
    ///
    /// `offered` is what the side as written came to where it was offered ahead of its reduction ([`Self::take_up`]), so it is not offered again.
    fn solve_at_birth(
        &mut self,
        context: &mut Context,
        metavar: &Metavar,
        rigid: &Term,
        rigid_raw: &Term,
        standing: Option<Standing>,
        offered: Option<Solved>,
    ) -> Result<Solved, ReduceError> {
        let birth = match context.metavar_entry(metavar.id) {
            Some(entry) => entry.frames().clone(),
            // No birth record: `solve` refuses it, as it refuses any.
            None => return self.solve_rigid(context, metavar, rigid, standing),
        };

        // A side headed by a filled recursive slot is a reading of a group member through its slot, which reads through only once its group is settled and descends (`Settling`). Solved with that spelling, the metavariable could carry the member past where it stands for nothing, so it is solved with the reduct where the reduct names no slot, and waits where it does: a slot left in the reduct is one of a group not yet settled, or of one that does not descend.
        if reads_a_slot(context, rigid_raw) {
            return match rigid.any_metavar(&mut |id| context.is_rec_slot(id)) {
                false => self.solve_rigid(context, metavar, rigid, standing),
                true => Ok(Solved::Postponed),
            };
        }

        let behind = match &**applied_head(rigid_raw) {
            Subterm::Metavar(Metavar { id, .. }) if context.metavar_solution(*id).is_some() => {
                Some(zonk_solved_term_metas(context, rigid_raw))
            }
            _ => None,
        };
        let written = behind.as_ref().unwrap_or(rigid_raw);
        if written != rigid
            && offered.is_none()
            && let Solved::Done = self.solve_rigid(context, metavar, written, standing)?
        {
            return Ok(Solved::Done);
        }

        let at_birth = match context.reads_the_refinements_of(&birth) {
            true => rigid.clone(),
            false => context.at_birth(&birth, |context| reduce(context, rigid_raw.clone()))?,
        };

        // The refinements beyond the birth's are none or made no difference for this term: the unguarded path, hard verdicts included. A side that reduction left as it is written may have had its verdict already.
        if at_birth == *rigid {
            return match offered.filter(|_| written == rigid) {
                Some(solved) => Ok(solved),
                None => self.solve_rigid(context, metavar, rigid, standing),
            };
        }

        // The spelling at birth is itself flexible — only the other refinements made the side look rigid. Undecided.
        if as_metavar(&at_birth).is_some() {
            return Ok(Solved::Postponed);
        }

        // What it comes to there may be another term than the arms here say it is. The problem waits for another to solve it, and once none can, the name its written side would carry out is what is told. A step's proposal is handed over all the same, the two calls being asked again with it ([`past_name`]).
        if !context.proposes() && !stands_here(context, &birth, rigid, &at_birth)? {
            return Ok(match self.telling && self.escaping.is_some() {
                true => Solved::Failed,
                false => Solved::Postponed,
            });
        }

        Ok(
            match self.solve_rigid(context, metavar, &at_birth, standing)? {
                Solved::Done => Solved::Done,
                // A verdict the spelling at birth cannot reach (out of scope, ill-typed at the birth context) is not a hard failure of the problem — the spelling in view may still discharge it once the metavariable is pinned elsewhere.
                Solved::Postponed | Solved::Failed => Solved::Postponed,
            },
        )
    }

    /// What this run comes to.
    ///
    /// **A comparison recurses here and nowhere else.** What a step asks of a part of its problem, the arguments of two calls, what two sides reduce to, or a premise held to the goal of a hole, is a run inside this one, so a run is as deep as the terms it compares, and each takes the stack it stands on through [`recurse`].
    fn outcome(&mut self, context: &mut Context) -> Result<Outcome, ReduceError> {
        recurse(|| self.run(context))
    }

    /// [`Self::outcome`] on the stack it is given.
    fn run(&mut self, context: &mut Context) -> Result<Outcome, ReduceError> {
        loop {
            if !self.drain(context)? {
                let rejected = self.rejected.take().map(Beside::Rejected);
                let escaping = self.escaping.take().map(Beside::Escaping);
                return Ok(Outcome::Mismatch(rejected.or(escaping)));
            }

            // Fixpoint: retry postponed constraints only when a fresh solution since the last sweep could have unblocked them.
            if self.progress && !self.blocked.is_empty() {
                self.pending = mem::take(&mut self.blocked).into();
                self.progress = false;
            } else {
                break;
            }
        }

        // A problem that needs itself is held by nothing, whatever else of the run holds or waits.
        if self.owed.closes_on_itself() {
            return Ok(Outcome::Mismatch(None));
        }

        // Nothing was found apart, so what the shortcut left to a curried head's type was no difference: one instance is what the declaration should hold where it can. A run that parks a problem records them too, a weak equation refusing nothing whatever the retry finds.
        for (this_level, that_level) in mem::take(&mut self.apart) {
            context.meet_weakly(this_level, that_level);
        }

        // A constraint still blocked at quiescence is undecided, not unequal: surrender it to the caller rather than conflating the two.
        Ok(match self.blocked.is_empty() {
            true => Outcome::Converts,
            false => Outcome::Blocked(mem::take(&mut self.blocked)),
        })
    }

    /// Drain `pending` once. Returns `Ok(false)` on a hard mismatch; `Ok(true)` when the queue empties (possibly leaving `blocked` constraints).
    fn drain(&mut self, context: &mut Context) -> Result<bool, ReduceError> {
        profile!("convert::drain");
        while let Some(problem) = self.dequeue(context)? {
            let judged = self.judged(context, &problem);
            let (before, blocked) = (self.pending.len(), self.blocked.len());
            let step = self.route.as_mut().map(|route| route.enter(&problem));
            self.owed.take_up(&problem);
            let taken = self.take_up(context, problem);
            for waiting in &self.blocked[blocked..] {
                self.owed.wait(waiting);
            }
            if let (Some(step), Some(route)) = (step, &mut self.route) {
                route.posed_by(
                    step,
                    self.pending.range(before..).chain(&self.blocked[blocked..]),
                );
                if matches!(taken, Ok(false)) && route.refused.is_none() {
                    route.refused = Some(step);
                }
            }
            if let Some(judged) = judged {
                // What this step posed, and what it left waiting, is taken up after it ends: a flow out of its end leads to each ([`Problem::flow`]). What waits with a flow already waited in a run of its own inside this step, and is reached out of the attempt there that waited.
                let left = self
                    .pending
                    .range_mut(before..)
                    .chain(&mut self.blocked[blocked..]);
                for problem in left.filter(|problem| problem.flow.is_none()) {
                    problem.flow = context.flow_out(&judged.held());
                }
                judged.outcome(match &taken {
                    Ok(false) => curios_tracing::Outcome::Mismatch,
                    Err(_) => curios_tracing::Outcome::Failed,
                    Ok(true) if self.blocked.len() > blocked => curios_tracing::Outcome::Blocked,
                    Ok(true) if self.reduced => curios_tracing::Outcome::Reduced,
                    Ok(true) => curios_tracing::Outcome::Holds,
                });
            }
            if !taken? {
                self.owed.refuse();
                return Ok(false);
            }
        }

        Ok(true)
    }

    /// The judgment of `problem` as this run takes it up, where a hearing is open and none is written of it already: whoever handed the run its problem wrote that one, and two identical sides are reflexivity, which is no judgment.
    fn judged(&mut self, context: &Context, problem: &Problem) -> Option<Judgment> {
        if mem::take(&mut self.handed) || problem.this == problem.that {
            return None;
        }
        let hearing = context.hearing()?;

        Some(judgment(&hearing, problem))
    }

    /// Take `problem` up, one step of the rules: it is decided, or poses what is left of it in its place, or waits. Returns `Ok(false)` on a hard mismatch.
    fn take_up(&mut self, context: &mut Context, problem: Problem) -> Result<bool, ReduceError> {
        let Problem {
            by,
            this,
            that,
            binders: posed,
            pairs: posed_pairs,
            relation,
            flow: _,
        } = problem;
        self.rejected = None;
        self.escaping = None;
        self.reduced = false;
        self.binders = posed.clone();
        self.pairs = posed_pairs.clone();
        // Reflexivity needs no evaluation. In particular, do not force an identical folded recursive computation merely because it sits under a strict intrinsic operation.
        if this == that {
            return Ok(true);
        }
        // A comparison another run decided is answered as it was there, on a path that reads the unfoldings around it as deciding it did: a recursion's two arms that pose one rest compare it once.
        let conversion = Keyed::new(Conversion {
            by: by.clone(),
            this: this.clone(),
            that: that.clone(),
            relation,
        });
        match recalled(context, &conversion, &posed, &posed_pairs) {
            Some(true) => return Ok(true),
            // A refusal recalled has no route, so a comparison asked again for one takes the pair up afresh ([`parted`]).
            Some(false) if self.route.is_none() => return Ok(false),
            Some(false) | None => {}
        }

        // **Two sides one as solved are one with neither computed**, whatever relation they are asked at: a type written twice mints its implicit arguments, its operators' witnesses, its levels and its sorts anew at each writing, and once they are solved alike it is one type. Nothing is committed, so it is asked ahead of a subsumption's rules, which reduce both sides.
        let holds_solutions = [&this, &that]
            .into_iter()
            .any(|side| side.has_metavar() || side.has_universe_meta());
        let solved_this = zonk_solved_term_metas(context, &this);
        let solved_that = zonk_solved_term_metas(context, &that);
        if holds_solutions && at_one_instance(context, &solved_this, &solved_that)? {
            return Ok(true);
        }

        // **A metavariable takes a side that holds none as it is written, before anything is computed of either** (`curios-elab`'s README, *A solution is the rigid side as written*): the type of `prove()`, say, whatever its bound takes to run. Where that is refused or has to wait, the pair goes on below, and the side is offered again as it reduces.
        let hole = Self::hole_beside(context, &solved_this, &solved_that)?;
        let mut offered = None;
        if let Some((metavar, standing)) = &hole {
            let (raw, written) = match standing {
                Standing::Under => (&that, &solved_that),
                Standing::Over => (&this, &solved_this),
            };
            // A member read through its slot has no spelling to offer: materialized, the slot is the member's name, and what is solved so names the member in a body that does not ([`Self::solve_at_birth`]).
            if !written.has_metavar()
                && !reads_a_slot(context, raw)
                && !context.owner_fills(metavar.id)
            {
                let standing = (relation == Relation::Below).then_some(*standing);
                offered = Some(self.solve_rigid(context, metavar, written, standing)?);
            }
        }
        if let Some(Solved::Done) = offered {
            return Ok(true);
        }

        // A subsumption is its own rules first; what they do not decide is the equation below, and waits as the subsumption it was asked as. Each of them needs a sort or a function type on both sides, which a metavariable is neither of, so beside one they are not asked. Nor are they of a type whose text says it comes to neither: two writings of a call of a definition generic in a level are apart in that level alone, which is read off them below with neither computed.
        if relation == Relation::Below
            && hole.is_none()
            && !ends_in_no_sort(context, &solved_this)
            && !ends_in_no_sort(context, &solved_that)
            && self.decide_below(context, &this, &that)?
        {
            return Ok(true);
        }

        // Sides differing only in universe levels are decided by identifying the levels, never by erasing them — see `identify_universe_levels` for the rule, its license, and the refuted premise of a projection comparison. Sound at every problem type, universes included: `Type a ~ Type b` gets the same equality constraint the structural arm below would emit, without the descent. A curried head apart in a level its value does not hold is declined, since what it is follows the type this problem goes on to read.
        if solved_this.has_universe_data() || solved_that.has_universe_data() {
            match identify_universe_levels(context, &solved_this, &solved_that, Curried::Declined)?
            {
                Identification::Identified => return Ok(true),
                Identification::Curried(apart) => {
                    for pair in apart {
                        if !self.apart.contains(&pair) {
                            self.apart.push(pair);
                        }
                    }
                }
                Identification::Distinct
                | Identification::GroundUnequal
                | Identification::Withheld => {}
            }
        }

        // Definitional proof irrelevance before either side is reduced, where neither side is flexible — the certifier's order, for the certifier's reason: reducing a proof to discover it equals another proof is work whose answer was already known. Here the work could be unbounded, too: under an arm's case equation a proof can reduce forever, and comparing it with another proof would spend the budget on a goal irrelevance decides outright. A side mentioning a metavariable still goes through the dispatch below, so it is solved against the other side rather than left dangling, and the check after that dispatch covers it.
        if let By::Type(type_) = &by
            && !this.has_metavar()
            && !that.has_metavar()
            && is_prop_under(
                context,
                &posed,
                &mut Opened::default(),
                type_,
                SortReader::ConvertDrain,
            )?
        {
            return Ok(true);
        }

        // The unreduced spellings, kept for the flex–rigid case: the reductions below apply every match-arm refinement in view, and a candidate *solution* must be derived under those its metavariable was born under alone (see `solve_at_birth`).
        let this_raw = this.clone();
        let that_raw = that.clone();

        // Two applications of one global definition are decided by their spines first, as they are written but for what is solved — see `compare_same_global_apply` for why this must precede the reduction below.
        let open = match Self::compare_same_global_apply(
            context,
            &posed,
            &posed_pairs,
            &solved_this,
            &solved_that,
        )? {
            Spun::Agreed => return Ok(true),
            Spun::Solvable => Some(true),
            Spun::Open => Some(false),
            Spun::Apart => None,
        };

        // The two sides unfolded a step at a time, where the pair's term asks it again with spines held. What that solves stands with the pair it was found for: decided, or waiting whole under its raw spelling.
        if context.takes_steps() {
            let problem = Problem {
                by: by.clone(),
                this: this_raw.clone(),
                that: that_raw.clone(),
                binders: posed.clone(),
                pairs: posed_pairs.clone(),
                relation,
                flow: None,
            };
            match self.agree_at_a_step(context, &problem)? {
                Learned::Holds => return Ok(true),
                Learned::Waits => {
                    self.blocked.push(problem);
                    return Ok(true);
                }
                Learned::Nothing => {}
            }
        }

        let this = reduce(context, this)?;
        let that = reduce(context, that)?;
        self.note_reduced(&this, &that);
        // Forced, as the certifier reads a goal's type: weak-head form leaves a member of a declaration group folded, and no rule keyed on the type's shape sees through it. The eta rules below read this form as it stands.
        let by = match by {
            By::Type(type_) => By::Type(reduce_forced(context, type_)?),
            By::Lookup | By::Structure => by,
        };

        if this == that {
            return Ok(true);
        }

        // A problem that must park does so under its *raw* spelling. The reduced forms applied the live frame's counterfactual refinements and any already-solved goal, so parking them loses exactly what a retry needs: the watch set misses the metavariables only the raw spelling mentions (an unsolved goal heading the expected type), and the refinement-suppression analysis can no longer recover the solvable unrefined spelling — a candidate instantiated through an arm refinement is well-typed only under it, which re-validation rightly rejects forever. The retry re-reduces the raw problem under its restored frame, so nothing is lost by deferring the reduction.
        let raw_problem = |by: &By| Problem {
            by: by.clone(),
            this: this_raw.clone(),
            that: that_raw.clone(),
            binders: posed.clone(),
            pairs: posed_pairs.clone(),
            relation,
            flow: None,
        };

        // Two calls of one definition whose spines may yet agree are decided by what they reduce to as a run of its own. What that forces is solved; where it leaves the pair undecided the pair waits whole, under its raw spelling, and what the run left blocked goes with it: a residue alone — `Pick(?b)` against `Nat`, of `Shelf(?b)` against `Shelf(true)` — holds nothing of the two calls, and the term that awaits it would have no spines to hold where it completes.
        //
        // A pair whose spines agree by what that would solve waits the same way where its reduction finds the two apart: they are equal at that solution, so the refusal is reduction's, which reads a fold stuck on `?a % 28` as no `1`, and what the run solved on its way there is withdrawn with it.
        //
        // What they reduce to is what their unfoldings do: a call reduction kept, its unfolding stuck, is that call still, and the spines above have already asked what it shares with the other.
        let (this, that) = match open {
            Some(_) => (
                unfold_kept_call(context, this)?,
                unfold_kept_call(context, that)?,
            ),
            None => (this, that),
        };
        if let Some(solvable) = open
            && (this != this_raw || that != that_raw)
        {
            let committed = context.solutions_committed();
            let outcome = context.kept_where(
                |context| {
                    let reduced = Problem {
                        by: by.clone(),
                        this,
                        that,
                        binders: posed.clone(),
                        pairs: posed_pairs.clone(),
                        relation,
                        flow: None,
                    };
                    let mut run = Convert::new(reduced, false, self.extent, self.site.clone());
                    run.telling = self.telling;
                    // A comparison asked again follows its route into the run the reduced pair is handed to, which the step in hand posed, and is back at that step where the run ends ([`parted`]).
                    let in_hand = self.route.as_ref().and_then(|route| route.now);
                    if let (Some(step), Some(route)) = (in_hand, &mut self.route) {
                        route.posed_by(step, &run.pending);
                    }
                    run.route = self.route.take();
                    let outcome = run.outcome(context);
                    self.route = run.route.take();
                    if let Some(route) = &mut self.route {
                        route.now = in_hand;
                    }

                    outcome
                },
                // A mismatch a later solution may yet undo waits as a blocked pair does, what it solved rolled back.
                |outcome| !(solvable && matches!(outcome, Outcome::Mismatch(_))),
            );
            self.progress |= context.solutions_committed() != committed;
            match outcome? {
                Outcome::Converts => return Ok(true),
                Outcome::Mismatch(beside) if !solvable => {
                    self.refused_beside(beside);
                    return Ok(false);
                }
                Outcome::Blocked(_) | Outcome::Mismatch(_) => {
                    self.blocked.push(raw_problem(&by));
                    return Ok(true);
                }
            }
        }

        // Flexible heads are dispatched before the structural/η fallthrough — a flexible head must never be η-expanded into a spine.
        match (as_metavar(&this).cloned(), as_metavar(&that).cloned()) {
            (Some(this_m), Some(that_m)) => {
                // Same head, different spines (node duplication under different openings): entrywise spine agreement is a *sufficient* congruence condition. Probed only when both spines are meta-free — a probe that could solve metavariables would overcommit, since agreement is not necessary for the problem to hold.
                if this_m.id == that_m.id
                    && this_m
                        .spine
                        .iter()
                        .chain(that_m.spine.iter())
                        .all(|entry| entry.metavars().is_empty())
                {
                    let mut entrywise = true;
                    for (a, b) in this_m.spine.iter().zip(that_m.spine.iter()) {
                        if !matches!(
                            convert_under(context, &posed, &posed_pairs, &By::Lookup, a, b)?,
                            Outcome::Converts
                        ) {
                            entrywise = false;
                            break;
                        }
                    }
                    if entrywise {
                        return Ok(true);
                    }
                }

                // Two distinct holes are one where a completing term seeks whatever the pair solves, the last resort imitation takes too ([`Context::seeks_solution`]): the one a report names less well solved as the other ([`named_by`]), and otherwise the younger as the older, restricted where its context reaches past the other's. The one left is what an unsolved report names. Anywhere earlier the pair stays open, since solving it equates the two holes' types, levels included, before the constraints that would pin each apart; a hole its owner fills stays open always.
                if this_m.id != that_m.id
                    && context.seeks_solution()
                    && !context.owner_fills(this_m.id)
                    && !context.owner_fills(that_m.id)
                {
                    let (this_named, that_named) =
                        (named_by(context, &this_m), named_by(context, &that_m));
                    let solve_this = match this_named.cmp(&that_named) {
                        std::cmp::Ordering::Less => true,
                        std::cmp::Ordering::Greater => false,
                        std::cmp::Ordering::Equal => this_m.id > that_m.id,
                    };
                    let solved = match solve_this {
                        true => {
                            let standing = (relation == Relation::Below).then_some(Standing::Under);
                            self.solve_at_birth(context, &this_m, &that, &that_raw, standing, None)?
                        }
                        false => {
                            let standing = (relation == Relation::Below).then_some(Standing::Over);
                            self.solve_at_birth(context, &that_m, &this, &this_raw, standing, None)?
                        }
                    };
                    match solved {
                        Solved::Done => return Ok(true),
                        Solved::Postponed => {
                            self.blocked.push(raw_problem(&by));
                            return Ok(true);
                        }
                        Solved::Failed => return Ok(false),
                    }
                }

                // Holes their owner fills, and distinct heads (or an undecided probe): flex–flex does no intersection — postpone.
                self.blocked.push(raw_problem(&by));
                return Ok(true);
            }
            (Some(metavar), None) => {
                if context.owner_fills(metavar.id) {
                    self.blocked.push(raw_problem(&by));
                    return Ok(true);
                }
                let standing = (relation == Relation::Below).then_some(Standing::Under);
                match self.solve_at_birth(context, &metavar, &that, &that_raw, standing, offered)? {
                    Solved::Done => return Ok(true),
                    Solved::Postponed => {
                        self.blocked.push(raw_problem(&by));
                        return Ok(true);
                    }
                    Solved::Failed => return Ok(false),
                }
            }
            (None, Some(metavar)) => {
                if context.owner_fills(metavar.id) {
                    self.blocked.push(raw_problem(&by));
                    return Ok(true);
                }
                let standing = (relation == Relation::Below).then_some(Standing::Over);
                match self.solve_at_birth(context, &metavar, &this, &this_raw, standing, offered)? {
                    Solved::Done => return Ok(true),
                    Solved::Postponed => {
                        self.blocked.push(raw_problem(&by));
                        return Ok(true);
                    }
                    Solved::Failed => return Ok(false),
                }
            }
            (None, None) => {}
        }

        // Definitional proof irrelevance: any two inhabitants of a strict proposition are convertible. Placed after the metavar dispatch so a flexible side is still solved against the other (a metavar is not left dangling merely because its type is a proposition); a pair with neither side flexible was decided before either was reduced, above.
        if let By::Type(type_) = &by
            && is_prop_under(
                context,
                &posed,
                &mut Opened::default(),
                type_,
                SortReader::ConvertDrain,
            )?
        {
            return Ok(true);
        }

        // A goal its type decides ahead of every structural rule, as the certifier decides it: the empty Σ, where eta leaves nothing to compare, and two neutrals at a struct not yet judged with one inhabitant by its shape, which has no eta by its type inside its own declaration. Left to the dispatch, two sides of one shape — two stuck matches, two applications — would be compared structurally and refused, and conversion would not be transitive at the type. After the metavariable dispatch, as the check above is, so a flexible side is still solved.
        if let By::Type(type_) = &by
            && decided_by_its_type(context, &posed, type_, &this, &that)?
        {
            return Ok(true);
        }

        // Where nothing has typed this pair, or its type is still stuck once forced, it is compared at the type a lookup gives its sides, as the certifier compares it. A type a metavariable holds stuck may yet say what it is, so the pair keeps it. The goal is posed over the raw spellings, which are what it parks under.
        let untyped = match &by {
            By::Type(at) => {
                !at.is_type_former()
                    && !matches!(&**at, Subterm::Sort(_))
                    && !blocked_on_unsolved_metavar(context, at)
            }
            By::Lookup => true,
            By::Structure => false,
        };
        if untyped && let Some(type_) = own_type(context, &posed, &posed_pairs, &this, &that)? {
            self.enqueue(By::Type(type_), this_raw, that_raw);
            return Ok(true);
        }

        let problem = Problem {
            by: by.clone(),
            this: this.clone(),
            that: that.clone(),
            binders: posed.clone(),
            pairs: posed_pairs.clone(),
            relation,
            flow: None,
        };

        // Eta by the goal's type, ahead of every structural rule, as the certifier fires it: at a function type both sides are applied to fresh binders, and at a record type and a struct the elaborator has judged both are projected, whatever their shapes. A lambda, a tuple literal and a struct literal are left to their own arms below, each the same expansion with the literal opened in place. Left to the dispatch's last arm, two sides of one stuck shape would be compared structurally first — two stuck eliminations arm against arm, each by a lookup — and held apart where each converts with the literal and the certifier, which projects them, accepts.
        let expands = |context: &Context, type_: &Term| match &**type_ {
            Subterm::FuncType(_) | Subterm::TupleType(_) => true,
            Subterm::StructType(StructType { name, .. }) => context.judged(name),
            _ => false,
        };
        if let By::Type(type_) = &by
            && expands(context, type_)
            && !this.is_literal()
            && !that.is_literal()
        {
            let expanded = self.eta_expand_neutral(context, this, that, &by)?;
            assert!(
                expanded,
                "eta by a function, a record or a judged struct type enqueues its goals"
            );
            return Ok(true);
        }

        // A metavariable applied to distinct bound variables has one solution, the other side abstracted over them, and it is taken ahead of every rule that would guess at one. A candidate that cannot be committed yet waits, as a bare metavariable's does: no other rule's answer is this pair's.
        let mut abstracted = None;
        for (flex, rigid, rigid_raw, standing) in [
            (&this, &that, &that_raw, Standing::Under),
            (&that, &this, &this_raw, Standing::Over),
        ] {
            let standing = (relation == Relation::Below).then_some(standing);
            match self.abstract_flex_apply(context, flex, rigid, rigid_raw, standing)? {
                Some(Solved::Done) => {
                    abstracted = Some(Solved::Done);
                    break;
                }
                Some(Solved::Postponed) => abstracted = Some(Solved::Postponed),
                Some(Solved::Failed) | None => {}
            }
        }
        match abstracted {
            Some(Solved::Done) => return Ok(true),
            Some(Solved::Postponed) => {
                self.blocked.push(raw_problem(&problem.by));
                return Ok(true);
            }
            Some(Solved::Failed) | None => {}
        }

        // A call reduction kept, its unfolding stuck, meeting another shape: every rule above that reads it as the atom it is has had the pair, so it is unfolded one step and the pair posed again, as a recursive member's folded call is forced against another shape below.
        let (this_unfolded, that_unfolded) = (
            kept_unfolding(context, &this)?,
            kept_unfolding(context, &that)?,
        );
        if this_unfolded.is_some() || that_unfolded.is_some() {
            self.note_opened([this_unfolded.is_some(), that_unfolded.is_some()]);
            self.enqueue(
                by,
                this_unfolded.unwrap_or(this),
                that_unfolded.unwrap_or(that),
            );
            return Ok(true);
        }

        // Whether one side is a literal this pair opens ([`Convert::opens`]). Where it is not, the pair goes on to the arms that unfold a recursive member or a folded call, and is apart where the other side is neither, as it is in the certifier, which forces both sides before any rule reads a literal. Two heads come to it: one side unfolds to its literal while a metavariable holds the other, which may be solved as a member still folded.
        let opens_literal = match (this.is_literal(), that.is_literal()) {
            (true, false) => self.opens(context, &this, &that, &by)?,
            (false, true) => self.opens(context, &that, &this, &by)?,
            (true, true) | (false, false) => false,
        };

        // The recursion each side is the bare name of a member of, where it is one.
        let members = [member_named(context, &this), member_named(context, &that)];
        let ok = match (Term::unwrap_or_clone(this), Term::unwrap_or_clone(that)) {
            (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => {
                let stuck = blocked_on_unsolved_metavar(context, &problem.this)
                    || blocked_on_unsolved_metavar(context, &problem.that);
                match self.convert_stuck_intrinsic(context, this, that, stuck)? {
                    // Final where a side is stuck as well: two that constructors tell apart are made one by no solution, and what a solution may still decide waits.
                    Settled::Decided(converts) => return Ok(converts),
                    Settled::Waits => {
                        self.blocked.push(raw_problem(&problem.by));
                        return Ok(true);
                    }
                }
            }
            (
                Subterm::Sort(Sort {
                    quality: this_quality,
                    level: this,
                }),
                Subterm::Sort(Sort {
                    quality: that_quality,
                    level: that,
                }),
            ) => {
                context.same_quality_at(this_quality, that_quality, self.extent)
                    && Self::join_levels(context, &this, &that)?
            }
            // Reduced, so each is stuck: one declaration at one instance.
            // Two members named bare. Two instances of one are a level question before they are two groups: the member-wise comparison would commit the levels through the members' types and bodies, where the certifier decides them first.
            (Subterm::Instance(this), Subterm::Instance(that))
                if members[0].is_some() && members[1].is_some() =>
            {
                let [Some(this_member), Some(that_member)] = &members else {
                    unreachable!("guarded")
                };
                let (this_term, that_term) = (
                    Term::from(Subterm::Instance(this)),
                    Term::from(Subterm::Instance(that)),
                );
                let mut undecided = false;
                let decided = match this_member.index() == that_member.index() {
                    false => None,
                    true => match level_question(context, &this_term, &that_term)? {
                        LevelQuestion::Identified => Some(true),
                        LevelQuestion::GroundUnequal | LevelQuestion::Withheld => Some(false),
                        LevelQuestion::Blocked => {
                            self.blocked.push(raw_problem(&by));
                            return Ok(true);
                        }
                        LevelQuestion::Distinct => match Self::two_groups(
                            context,
                            &self.binders,
                            &self.pairs,
                            this_member,
                            that_member,
                        )? {
                            Outcome::Converts => Some(true),
                            Outcome::Blocked(_) => {
                                undecided = true;
                                None
                            }
                            Outcome::Mismatch(_) => None,
                        },
                    },
                };

                // Two members no rule above decides are their two bodies, as the certifier forces both, and that once: met again inside their own unfolding they are apart, or wait where a metavariable kept a rule from deciding them.
                let nested = decided.is_none() && self.pairs.hold(&this_term, &that_term);
                if nested {
                    context.note_met_again(&this_term, &that_term);
                }
                if nested && undecided {
                    self.blocked.push(raw_problem(&by));
                    return Ok(true);
                }
                match decided {
                    Some(decided) => decided,
                    None if nested => false,
                    None => {
                        self.unfolded(context, Some(&this_term), Some(&that_term));
                        self.enqueue(by, this_member.unfolding(), that_member.unfolding());
                        true
                    }
                }
            }
            (Subterm::Instance(this), Subterm::Instance(that)) => {
                this.name == that.name
                    && Self::compare_universes(context, &this.universes, &that.universes)?
            }
            // Same-kind matches compare structurally; cross-kind pairs fall through to `eta_expand_neutral` (e.g. proof irrelevance at unit). One gate: a match stuck on a *flex* scrutinee decomposes against another match only when their goals and case tables are syntactically identical — then the two are instances of one source match and the scrutinee problem is an exact congruence (what solves `?b1 := yh` when `xor3(xh, ?b1, c)` meets `xor3(xh, yh, c)`). With differing arms the pair may be layer-misaligned — reduction carried the rigid-scrutinee side past the layer the flex side is stuck at (`xor3(xh, false, c)` reduces through its `b`-match while `xor3(xh, ?b1, c)` cannot) — and the scrutinee problem would solve the metavariable with the wrong layer's scrutinee. Such a pair falls through, and the blocked-on-metavariable path below parks it until the scrutinee's metavariable resolves.
            (Subterm::Match(this), Subterm::Match(that))
                if mem::discriminant(&this.cases) == mem::discriminant(&that.cases)
                    && ((!flex_scrutinee(&this.head) && !flex_scrutinee(&that.head))
                        || (this.cases == that.cases && this.goal == that.goal)) =>
            {
                self.compare_match(context, this, that)?
            }
            (Subterm::FuncType(this), Subterm::FuncType(that)) => {
                self.compare_func_type(context, this, that, Relation::Equal)?
            }
            (Subterm::Func(this), Subterm::Func(that)) => {
                self.compare_func(context, this, that, by.clone())?
            }
            (Subterm::Func(func), other) if opens_literal => {
                self.eta_expand_func(context, Side::This, func, other.into(), by.clone())?
            }
            (other, Subterm::Func(func)) if opens_literal => {
                self.eta_expand_func(context, Side::That, func, other.into(), by.clone())?
            }
            (Subterm::Apply(flex), Subterm::Apply(rigid))
                if let Some(applied) = applied_past(&flex, &rigid) =>
            {
                self.imitate_flex_apply(
                    context,
                    flex,
                    applied,
                    &that_raw,
                    raw_problem(&problem.by),
                )?
            }
            (Subterm::Apply(rigid), Subterm::Apply(flex))
                if let Some(applied) = applied_past(&flex, &rigid) =>
            {
                self.imitate_flex_apply(
                    context,
                    flex,
                    applied,
                    &this_raw,
                    raw_problem(&problem.by),
                )?
            }
            // Both sides already reached `reduce`'s weak-head normal form before this dispatch (see `drain`), so a surviving `Apply` is stuck — same head or not, there is nothing further unfolding could reveal while what holds it stuck stands; `compare_apply` handles both uniformly (enqueuing the heads themselves when they differ, which recurs to a hard mismatch or resolves through whatever solves the head), at once where neither side waits on a metavariable and in a run of its own where one does ([`Self::compare_stuck_apply`]). Two folded calls are what the arm opens with, and unfolding does reveal more of them: a pair is unfolded against itself once ([`Pairs`]), and a comparison that grows past that spends the budget.
            (Subterm::Apply(this_a), Subterm::Apply(that_a)) => {
                // The pair as it waits where a metavariable holds a side stuck and its congruence does not hold ([`Self::compare_stuck_apply`]).
                let waiting = (blocked_on_unsolved_metavar(context, &problem.this)
                    || blocked_on_unsolved_metavar(context, &problem.that))
                .then(|| raw_problem(&problem.by));
                let this_head = member_named(context, &this_a.head);
                let that_head = member_named(context, &that_a.head);
                // Two calls through paths whose roots are two members of one group, as two witnesses of one recursion call each other's method, each a field of its member applied ([`curios_core::Subterm::inward`]): siblings, opened one step as two functions' calls are. A method's call met against any other application is compared as the application it is, since every operator is a method of a witness that reads its own entry, and a refusal is the common answer where conversion is the elaborator's search.
                let siblings = this_head.is_none()
                    && that_head.is_none()
                    && matches!(
                        (
                            Reducer::called_member(context, &this_a.head),
                            Reducer::called_member(context, &that_a.head),
                        ),
                        (Some(this), Some(that))
                            if this.recursion() == that.recursion() && this.index() != that.index()
                    );
                // Whether a side is a folded member's call, or the two are siblings: what the symmetric delta step below is taken for.
                let opened = this_head.is_some() || that_head.is_some() || siblings;

                // Two instances of one member of a recursion are one head exactly when their levels are identified: the certifier decides the same pair by its levels under the item's hypotheses, and an elaborator that assumed it would hand the certifier a pair it refuses. Identified, the spines decide by congruence; two unequal ground levels are refused as the certifier refuses them; a pair that only an unsolved metavariable keeps from being a level question takes the delta step below, which is what solves the metavariable, *and* puts the two heads to the walk as a problem of their own, so the level question is decided once the metavariable is. They are posed as heads, compared by their structure, where nothing opens them into the two calls again, so the problem parks where it is posed — the delta step alone could decide the pair structurally (a literal count reduces both matches to their zero arms) and accept it with the levels untouched, which is the pair the certifier refuses once the metavariable is zonked away; a pair the skeletons keep apart is two groups and takes the delta step alone.
                let instances = match (&this_head, &that_head) {
                    (Some(this), Some(that))
                        if this.index() == that.index() && this.recursion() != that.recursion() =>
                    {
                        Some(level_question(context, &this_a.head, &that_a.head)?)
                    }
                    _ => None,
                };
                if instances == Some(LevelQuestion::Blocked) {
                    self.enqueue(By::Structure, this_a.head.clone(), that_a.head.clone());
                }

                // The same member of two groups whose skeletons part is one member where the groups are one as binders, and its two calls are then their spines. Sufficient and never necessary: a pair the comparison does not hold goes on to the delta step below.
                let groups = match (&this_head, &that_head) {
                    (Some(this), Some(that))
                        if instances == Some(LevelQuestion::Distinct)
                            && this_a.arguments.len() == that_a.arguments.len() =>
                    {
                        Some(Self::two_groups(
                            context,
                            &self.binders,
                            &self.pairs,
                            this,
                            that,
                        )?)
                    }
                    _ => None,
                };
                if matches!(groups, Some(Outcome::Converts)) {
                    self.compare_spines(context, this_a, that_a)?;
                    return Ok(true);
                }
                // Whether an unsolved metavariable is what keeps a rule above from deciding the two heads: that they are one member, or one as binders.
                let undecided = instances == Some(LevelQuestion::Blocked)
                    || matches!(groups, Some(Outcome::Blocked(_)));

                match (this_head, that_head) {
                    (Some(this), Some(that))
                        if this == that || instances == Some(LevelQuestion::Identified) =>
                    {
                        match self.compare_same_rec_apply(
                            context,
                            this_a,
                            that_a,
                            by.clone(),
                            relation,
                        )? {
                            Settled::Decided(verdict) => verdict,
                            Settled::Waits => {
                                self.blocked.push(raw_problem(&by));
                                true
                            }
                        }
                    }
                    _ if matches!(
                        instances,
                        Some(LevelQuestion::GroundUnequal | LevelQuestion::Withheld)
                    ) =>
                    {
                        false
                    }
                    // Applications of *different* folded members (or a folded member against another stuck head), and two siblings' methods, may still compute the same value, so congruence proves nothing: take one symmetric delta step instead.
                    _ if opened => {
                        let this_unfolded = unfold_rec_apply(context, this_a.clone())?;
                        let that_unfolded = unfold_rec_apply(context, that_a.clone())?;
                        match (this_unfolded, that_unfolded) {
                            (None, None) => {
                                self.compare_stuck_apply(context, this_a, that_a, waiting)?
                            }
                            (this_unfolded, that_unfolded) => {
                                // Both opened is a pair unfolded against itself, and met again inside its own unfolding it is apart where both unfoldings re-stick, since unfolded again it poses what it posed one binder further in; where one takes its match apart, the unfolding is taken again. Where a metavariable keeps its heads undecided it waits for that instead, as the question of its levels does: a pair refused there would be refused by the order its metavariables were solved in.
                                let nested = match (&this_unfolded, &that_unfolded) {
                                    (Some(this), Some(that))
                                        if self.pairs.hold(&this_a.head, &that_a.head) =>
                                    {
                                        both_restuck(context, [(&this_a, this), (&that_a, that)])?
                                    }
                                    _ => false,
                                };
                                if nested {
                                    context.note_met_again(&this_a.head, &that_a.head);
                                }
                                if nested && undecided {
                                    self.blocked.push(raw_problem(&by));
                                    return Ok(true);
                                }
                                if !nested {
                                    self.unfolded(
                                        context,
                                        this_unfolded.as_ref().map(|_| &this_a.head),
                                        that_unfolded.as_ref().map(|_| &that_a.head),
                                    );
                                    let this = this_unfolded
                                        .unwrap_or_else(|| Subterm::Apply(this_a).into());
                                    let that = that_unfolded
                                        .unwrap_or_else(|| Subterm::Apply(that_a).into());
                                    self.enqueue(by.clone(), this, that);
                                }
                                !nested
                            }
                        }
                    }
                    _ => self.compare_stuck_apply(context, this_a, that_a, waiting)?,
                }
            }
            // A folded recursive call against anything that is not one is *forced* before it is compared, exactly as the certifier's conversion forces both sides: a closed scan then runs as one machine run rather than as one unfolding per round. Unfolding it a step at a time would make a `Str` literal's validity check quadratic in retention and superlinear in wall clock — every round re-reducing the next folded spelling, whose argument carries the scan's state unreduced, one `step` deeper per character, and storing it. Forcing that makes no progress — a call restuck on a variable — takes the one-step unfold, so a comparison against an unfolded body still meets it.
            (Subterm::Apply(apply), other)
                if Reducer::called_member(context, &apply.head).is_some() =>
            {
                let head = apply.head.call_root().clone();
                match Self::force_folded_call(context, apply)? {
                    Some(forced) => {
                        self.unfolded(context, Some(&head), None);
                        self.enqueue(by, forced, other.into());
                        true
                    }
                    None => false,
                }
            }
            (other, Subterm::Apply(apply))
                if Reducer::called_member(context, &apply.head).is_some() =>
            {
                let head = apply.head.call_root().clone();
                match Self::force_folded_call(context, apply)? {
                    Some(forced) => {
                        self.unfolded(context, None, Some(&head));
                        self.enqueue(by, other.into(), forced);
                        true
                    }
                    None => false,
                }
            }
            (Subterm::TupleType(this), Subterm::TupleType(that)) => {
                self.compare_tuple_type(context, this, that)?
            }
            (Subterm::Tuple(this), Subterm::Tuple(that)) => {
                self.compare_tuple(this, that, by.clone())?
            }
            (Subterm::Tuple(tuple), other) if opens_literal => {
                self.eta_expand_tuple(Side::This, tuple, other.into(), by.clone())?
            }
            (other, Subterm::Tuple(tuple)) if opens_literal => {
                self.eta_expand_tuple(Side::That, tuple, other.into(), by.clone())?
            }
            (Subterm::Proj(this), Subterm::Proj(that)) => self.compare_proj(this, that)?,
            (Subterm::InductType(this), Subterm::InductType(that)) => {
                self.compare_induct_type(context, this, that)?
            }
            (Subterm::Variant(this), Subterm::Variant(that)) => {
                self.compare_variant(context, this, that)?
            }
            (Subterm::StructType(this), Subterm::StructType(that)) => {
                self.compare_struct_type(context, this, that)?
            }
            (Subterm::Struct(this), Subterm::Struct(that)) => {
                self.compare_struct(context, this, that)?
            }
            (Subterm::Struct(struct_), other) if opens_literal => {
                self.eta_expand_struct(context, Side::This, struct_, other.into(), by.clone())?
            }
            (other, Subterm::Struct(struct_)) if opens_literal => {
                self.eta_expand_struct(context, Side::That, struct_, other.into(), by.clone())?
            }
            // A member named bare against anything that is none steps to its body.
            (Subterm::Instance(head), other) if members[0].is_some() => {
                match members[0].as_ref().map(Member::unfolding) {
                    Some(body) => {
                        self.unfolded(context, Some(&Subterm::Instance(head).into()), None);
                        self.enqueue(by, body, other.into());
                        true
                    }
                    None => false,
                }
            }
            (other, Subterm::Instance(head)) if members[1].is_some() => {
                match members[1].as_ref().map(Member::unfolding) {
                    Some(body) => {
                        self.unfolded(context, None, Some(&Subterm::Instance(head).into()));
                        self.enqueue(by, other.into(), body);
                        true
                    }
                    None => false,
                }
            }
            // Flex-apply imitation: a stuck application against a type former's node. The unsolved-metavariable-head guard (and the `eta_expand_neutral` fallthrough for every other `Apply`) lives inside `imitate_flex_apply`.
            (Subterm::Apply(apply), node) if let Some(rigid) = Applied::of_node(&node) => {
                self.imitate_flex_apply(context, apply, rigid, &that_raw, raw_problem(&problem.by))?
            }
            (node, Subterm::Apply(apply)) if let Some(rigid) = Applied::of_node(&node) => {
                self.imitate_flex_apply(context, apply, rigid, &this_raw, raw_problem(&problem.by))?
            }
            (this_n, that_n) => {
                self.eta_expand_neutral(context, this_n.into(), that_n.into(), &by)?
            }
        };

        if !ok {
            // A structural mismatch where a side is stuck on an unsolved metavariable is undecided, not provably unequal: solving the metavariable may fold an intrinsic (`?m - 1` against `0` folds once `?m := 1` lands) or a match (`Below(?c, …)` reduces to `True` once `?c` is pinned and the arm refinement applies), which no structural rule anticipates. Park the problem instead of failing — rigid-head disagreements with no metavariable in a blocking position, which no solution can repair, still mismatch here.
            if blocked_on_unsolved_metavar(context, &problem.this)
                || blocked_on_unsolved_metavar(context, &problem.that)
            {
                self.blocked.push(raw_problem(&problem.by));
                return Ok(true);
            }
            return Ok(false);
        }

        Ok(true)
    }
}

/// What a spine's argument at `index`, or an occurrence's, is compared by: the type `types` gives it, and a lookup where there is none.
fn argument_by(types: Option<&[Term]>, index: usize) -> By {
    match types.and_then(|types| types.get(index)) {
        Some(type_) => By::Type(type_.clone()),
        None => By::Lookup,
    }
}

/// Whether a goal at `type_`, in weak-head normal form, is decided by the type: the empty Σ, where eta leaves nothing to compare, and a struct not yet judged that has one inhabitant by its shape, between two sides neither of which is its literal. A struct met inside its own declaration, which the formation rules have not read, has no eta by its type — a literal opens one, against a neutral and field by field against another — so two neutrals have none to open, and what eta would decide between them is read off the type. A function, a record type with fields and a judged struct are left to eta, which decides the same.
fn decided_by_its_type(
    context: &mut Context,
    binders: &Binders,
    type_: &Term,
    this: &Term,
    that: &Term,
) -> Result<bool, ReduceError> {
    let literal = |term: &Term| matches!(&**term, Subterm::Struct(_));

    match &**type_ {
        Subterm::TupleType(TupleType { telescope, .. }) => Ok(telescope.is_empty()),
        Subterm::StructType(StructType { name, .. })
            if !context.judged(name) && !literal(this) && !literal(that) =>
        {
            one_inhabitant(context, binders, type_)
        }
        _ => Ok(false),
    }
}

/// The type a pair its position hands no type is compared at: the one a lookup gives both its sides, where it directs a comparison ([`directs`]), and the one a lookup gives one side where the other is a literal of it. `curios-cert`'s rule of the same name carries the argument, and why asking it of no head is what ends it.
///
/// Each looked-up type is read through the solutions already committed, so the verdict does not follow whether an implicit was written or solved. One that still mentions an unsolved metavariable directs nothing yet, and the pair is left to the rules that may solve it. A side is typed by [`looked_up`], under the binders the problem is posed under.
fn own_type(
    context: &mut Context,
    binders: &Binders,
    pairs: &Pairs,
    this: &Term,
    that: &Term,
) -> Result<Option<Term>, ReduceError> {
    let through = |context: &Context, term: Term| match term.has_metavar() {
        true => zonk_solved_term_metas(context, &term),
        false => term,
    };
    let (type_, literal) = match (
        looked_up(context, binders, this)?,
        looked_up(context, binders, that)?,
    ) {
        (Some(this_type), Some(that_type)) => {
            let this_type = through(context, this_type);
            if this_type.has_metavar() || !directs(context, binders, &this_type)? {
                return Ok(None);
            }
            let that_type = through(context, that_type);
            if that_type.has_metavar() {
                return Ok(None);
            }
            let one = matches!(
                convert_under(context, binders, pairs, &By::sort(), &this_type, &that_type)?,
                Outcome::Converts
            );

            return Ok(one.then_some(this_type));
        }
        (Some(type_), None) => (type_, that),
        (None, Some(type_)) => (type_, this),
        (None, None) => return Ok(None),
    };
    if !literal.is_literal() {
        return Ok(None);
    }

    let at = through(context, type_);
    let at = reduce_forced(context, at)?;
    // A type a metavariable holds stuck is one the literal may solve, so the goal is posed at it, where the literal is opened ([`Convert::opens`]).
    let posed = literal.is_literal_of(&at) || blocked_on_unsolved_metavar(context, &at);

    Ok(posed.then_some(at))
}

/// Whether `type_` directs a comparison of two terms at it: it has eta ([`Subterm::has_eta`]), or it is a proposition. A type still stuck once forced is neither, so a pair is never compared at one twice over.
fn directs(context: &mut Context, binders: &Binders, type_: &Term) -> Result<bool, ReduceError> {
    let at = reduce_forced(context, type_.clone())?;

    Ok(at.has_eta()
        || is_prop_under(
            context,
            binders,
            &mut Opened::default(),
            &at,
            SortReader::Directs,
        )?)
}

/// The type a lookup reads for one side of a pair its position handed no type: a neutral's, off its head's binder or declaration ([`synth_neutral`]), and a constructor's value's off its declaration — the family at the value's parameters and at the index targets its constructor states for its payload. `curios-cert`'s function of the same name reads the same two.
pub fn looked_up(
    context: &mut Context,
    binders: &Binders,
    term: &Term,
) -> Result<Option<Term>, ReduceError> {
    let Subterm::Variant(Variant {
        name,
        universes,
        params,
        tag,
        payload,
        ..
    }) = &**term
    else {
        return synth_neutral(context, binders, &Opened::default(), term);
    };
    let Some(Some(constructor)) = declared_facet(context, name, universes, params, |at| {
        at.constructor(tag).transpose()
    })?
    else {
        return Ok(None);
    };
    let signature = constructor.open(params);
    if signature.len() != payload.len() {
        return Ok(None);
    }
    let targets = signature.open(&payload.iter().collect::<Vec<_>>());

    Ok(Some(Term::induct_type_at(
        *name,
        universes.clone(),
        params.clone(),
        targets,
    )))
}

/// What `read` takes of `name`'s declaration at one occurrence's universes, where the occurrence states as many parameters as it declares: one facet instantiated, and no other.
fn declared_facet<T>(
    context: &mut Context,
    name: &Global,
    universes: &Universes,
    params: &[Term],
    read: impl FnOnce(InductInstance<'_>) -> Result<T, UniverseError>,
) -> Result<Option<T>, ReduceError> {
    if context
        .induct_decl(name)
        .is_none_or(|declaration| declaration.param_count() != params.len())
    {
        return Ok(None);
    }

    context
        .induct_facet(name, universes, read)
        .transpose()
        .map_err(ReduceError::Universe)
}

/// What a pair of sides is as a level question, once the term metavariables already solved are materialized: [`Identification`]'s four verdicts, plus a pair that could still become a level question once its remaining metavariables are solved.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LevelQuestion {
    Identified,
    GroundUnequal,
    Withheld,
    Blocked,
    Distinct,
}

/// Classify a pair whose levels no sibling problem will surface — one member of a recursion at two instances, bare or at an applied head. The levels inside the two groups are decided here rather than by the walk: identified when the sides differ in nothing else, refused when two of them are unequal ground levels or are withheld, a group's member reproducing its levels under every unfolding so that no value decides the pair past them, parked when an unsolved metavariable is all that keeps the skeletons apart, and left to the caller only when the sides genuinely differ in structure — two groups, which their comparison as binders or the delta step may still relate. No type directs the pair from here, so a curried head keeps every level ([`Curried::Compared`]).
fn level_question(
    context: &mut Context,
    this: &Term,
    that: &Term,
) -> Result<LevelQuestion, ReduceError> {
    let this = zonk_solved_term_metas(context, this);
    let that = zonk_solved_term_metas(context, that);

    match identify_universe_levels(context, &this, &that, Curried::Compared)? {
        Identification::Identified => return Ok(LevelQuestion::Identified),
        Identification::GroundUnequal => return Ok(LevelQuestion::GroundUnequal),
        Identification::Withheld => return Ok(LevelQuestion::Withheld),
        // No curried pair is set apart under the reading asked for, so the second is never answered.
        Identification::Distinct | Identification::Curried(_) => {}
    }

    if !this.any_metavar(&mut |_| true) && !that.any_metavar(&mut |_| true) {
        return Ok(LevelQuestion::Distinct);
    }

    // After zonking, every metavariable still standing is unsolved, so agreement modulo levels with those as wildcards is exactly "these could become one term modulo levels".
    let wildcard = |term: &Term| matches!(&**term, Subterm::Metavar(_));

    Ok(match this.level_differences(&that, wildcard, &()) {
        Some(_) => LevelQuestion::Blocked,
        None => LevelQuestion::Distinct,
    })
}

/// How well a report names `metavar` left unsolved: a silent hole not at all, the `bind` a `!` is elaborated as by a call no reader wrote, a witness by the witness it wants, which reads as missing where an argument of its key is what nothing pinned, and any other origin by what the reader wrote or can write. Of two holes one is solved as the other, the better named is the one left.
fn named_by(context: &Context, metavar: &Metavar) -> u8 {
    let bind = context.syntax().monad.bind;
    match &metavar.origin {
        MetavarOrigin::Hole => 0,
        MetavarOrigin::Implicit(site)
            if matches!(
                &site.callee,
                CalleeId::Method { concept, field }
                    if *concept == Global::Authored(bind.concept.authored()) && *field == bind.field
            ) =>
        {
            1
        }
        MetavarOrigin::Witness(_) => 2,
        _ => 3,
    }
}

/// Whether two folded calls, each unfolded once, both re-stick ([`restuck`]): a pair that, met again inside its own unfolding, is apart. The second is asked only where the first re-sticks.
fn both_restuck(context: &mut Context, calls: [(&Apply, &Term); 2]) -> Result<bool, ReduceError> {
    for (call, unfolded) in calls {
        let reduct = reduce(context, unfolded.clone())?;
        if !restuck(context, &Subterm::Apply(call.clone()).into(), &reduct)? {
            return Ok(false);
        }
    }

    Ok(true)
}
