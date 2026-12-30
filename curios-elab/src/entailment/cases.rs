//! A claim proved by cases: the match its author would write on the value the claim is stopped at, the claim asked again in each arm, and, for an equation, each of two decisions shown where the other holds, and two values shown to be one member by member.
//!
//! **It only writes what a reader would.** A claim about `corners(s)`, whose body matches on `s`, computes no further until `s` is known, and every arm of the match that says so needs its proof. The author could only comply, so the match is written here, `match s | dot() => prove() | square(_) => prove() end`, and elaborated as one of theirs is ([`asked`]): both checkers recheck it, and a match its author could not write there, on a field that is private to them, is refused as theirs would be.
//!
//! **The value is the claim's own, as the claim spells it** ([`Waits`]). The claim is opened a step at a time to the matches its value waits on, and each is a match to try, the innermost first. So `Map/has(m, k) || b` is taken apart by `Map/has(m, k)`, and by nothing of what a map holds.
//!
//! **A conjunction is proved half by half** ([`by_each_half`]), each half a claim of its own: a record's four checks of three cases each open twelve, where a match around the next for each would open a hundred and twenty. The second half is asked where the first holds, if it needs it.
//!
//! **Two values are one where their members are** ([`by_each_member`]): two of a structure or of a tuple type, each the value its fields build, and two built by one constructor. Each member whose two sides are not one already is a claim of its own. It is asked after the matches: a value that waits on a match is built of nothing yet, and its author writes that match once around the whole, where each field would write it again.
//!
//! **Where the claim gives nothing to match on, a fact may** ([`by_open_decision`]). From `a || b` and `Bool/not(a)`, `b` follows, and its author writes `match a | true => prove() | false => prove() end`. So that is written too, on what a fact gives as one of two and the search cannot read, after everything else.
//!
//! **It is asked last, and of the claim alone.** What the facts prove they prove without it, and none of the smaller bounds the search asks itself on the way is taken apart, each being asked for the claim's sake ([`Context::is_searching`]).
//!
//! **It ends.** A case that is not shown ends the match around it, and with it the asking: the claim fails there, or needs what is never written here. The claim's refusal is that case's own, which names the case ([`Unshown`]). A recursion's call is opened where the claim itself names it, and never where a call of the same recursion came to it ([`Waits`]), so nothing follows a recursion down its argument: `double(n) == 2 * n` is refused at `k + 1`, where its author writes the call that proves it for `k`. All the matches of one claim open no more than [`CASES`], on an allowance of its own ([`CASES_PART`](crate::CASES_PART)).

use {
    super::{
        Decision, Entailed, Half, Layout, MemberName, MemberWanted, Origin, RanOutOf, Refusal,
        Unshown, bound, case_of, conjoined, conjunction, converted, decision_of, eliminate,
        equation_of, field_read, global, halved, held, in_scope, layout, open_decisions, open_step,
        qed, read_decision, stated,
    },
    crate::{
        Context, Error, Expectation, Mode, Pair, elaborate, equation, is_prop,
        matched_over_members, reduce_with, unfolded_with, zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Atom, Build, Carrier, Cases, Cost, Exhaustion, Free, Global, InductType, Intrinsic, Many,
        Match, Mention, Reducer, Scope, Struct, StructType, Subterm, Telescope, Term, Tuple,
    },
    curios_num::Natural,
    curios_surface::{
        Arm, Lowered, LoweredElements, LoweredNumLit, LoweredPattern, LoweredSlot, Matrix, Numeral,
        Row, WrittenAt, embed,
    },
    std::{
        collections::{BTreeSet, HashSet},
        mem,
    },
};

/// How many cases the matches written for one claim may open, all of them together: two-way matches five deep, each arm holding the next. A member asked for is one of them. A claim over more is one whose author states a lemma of it.
pub const CASES: usize = 64;

/// A claim being proved by cases, as far as it is taken apart where it stands.
#[derive(Clone, Debug)]
pub struct Splitting {
    /// How many cases may still be opened.
    left: usize,
    /// Each match around, the outermost first, on a value as the claim spelled it.
    apart: Vec<Match>,
    /// The locals of the scope the claim was made in. Any other is a part that a match written for it opened, or stands for one.
    standing: HashSet<Free>,
    /// The two decisions the claim equates, where each is being shown from the other.
    sides: Option<[Term; 2]>,
    /// The half being proved of each conjunction the claim is, the outermost first, where no case of it stands around.
    halves: Vec<(Half, Term)>,
    /// The first half of each conjunction whose second is being proved, which that one holds under: a test the claim makes, and no guard of the program's.
    under: Vec<Term>,
    /// The member being shown to be one in the two values the claim equates, each member it stands in ahead of it, where no case of the claim stands around.
    members: Vec<Member>,
    /// The first call the claim turns on where it now stands that was not opened, a call of its recursion having come to it.
    beyond: Option<Term>,
    /// Whether a match was not taken for want of cases.
    short: bool,
    /// Each truth value in a case of which the claim is asked, that a fact gave as one of two, the outermost first ([`by_open_decision`]).
    tried: Vec<Term>,
    /// What a try on one of those ran out of, which is told beside the refusal the claim had.
    cut: Option<RanOutOf>,
    /// The refusal of the first case not shown, and that case; or of the half or the member that was under way when the cases ran out, which stands in none.
    first: Option<Box<(Refusal, Unshown)>>,
}

/// A member being shown to be one in two values.
#[derive(Clone, Debug)]
struct Member {
    name: MemberName,
    wanted: MemberWanted<Term>,
    /// The decision a guard writes to show that, once the equation was asked for as it stands ([`note_decided`]): none where nothing decides it, as nothing compares two functions.
    decided: Option<Term>,
}

impl Splitting {
    /// Nothing taken apart, of a claim made where the context stands.
    fn of(context: &Context) -> Self {
        Self {
            left: CASES,
            apart: Vec::new(),
            standing: context.local_binders().map(|(name, _)| *name).collect(),
            sides: None,
            halves: Vec::new(),
            under: Vec::new(),
            members: Vec::new(),
            beyond: None,
            short: false,
            tried: Vec::new(),
            cut: None,
            first: None,
        }
    }

    /// Whether `matched` is taken, a match of so many `cases`, the claim standing in it from here on where it is. Not where a match around is on its value already.
    fn take(&mut self, matched: &Match, cases: usize) -> bool {
        if self.apart.iter().any(|around| around.head == matched.head) {
            return false;
        }
        if !self.open(cases) {
            return false;
        }
        self.apart.push(matched.clone());

        true
    }

    /// Whether the claim is asked in the two cases of `value` from here on. Not where it stands in one of them already.
    fn try_on(&mut self, value: &Term) -> bool {
        if self.tried.contains(value) || !self.open(2) {
            return false;
        }
        self.tried.push(value.clone());

        true
    }

    /// Whether so many `cases` more may be opened, counted where they may.
    fn open(&mut self, cases: usize) -> bool {
        if self.left < cases {
            self.short = true;
            return false;
        }
        self.left -= cases;

        true
    }

    /// Whether no case of the claim stands around what is asked.
    fn is_whole(&self) -> bool {
        self.apart.is_empty() && self.sides.is_none() && self.tried.is_empty()
    }

    /// Stand outside the innermost match again. The cases it opened stay counted.
    fn leave(&mut self) {
        self.apart.pop();
    }
}

/// `refused`, what asking for `claim` came to, or a proof of it by cases.
///
/// Asked in a case of one already, a claim nothing proves ends the match around it ([`Error::CaseNotShown`]), so none of the cases after is asked.
pub fn or_by_cases(
    context: &mut Context,
    claim: &Term,
    refused: Entailed,
) -> Result<Entailed, Error> {
    let mut refusal = match refused {
        Entailed::Refused(refusal) if is_taken_apart(context, claim) => refusal,
        answered => return Ok(answered),
    };
    if context.splitting().is_some() {
        note_decided(context, claim, &refusal)?;

        return match by_cases(context, claim, &refusal) {
            Ok(Some(proof)) => Ok(Entailed::Proved(proof)),
            Ok(None) => {
                leave_first(context, claim, *refusal);

                Err(Error::CaseNotShown)
            }
            Err(error) => {
                // A case that ran out shows nothing of the claim. The half it is of is kept, as that half's own search left it, since the claim's own may have stopped at one proved since.
                if error.is_exhausted() && splitting(context).is_whole() {
                    refusal.name_no_half();
                    leave_first(context, claim, *refusal);
                }

                Err(error)
            }
        };
    }

    // An attempt that waits for a declaration is made again whatever it comes to ([`Context::need`]), so no case is opened in it.
    if !context.needs_nothing() {
        return Ok(Entailed::Refused(refusal));
    }

    let splitting = Splitting::of(context);
    let ((proved, splitting), units) = context.on_cases(|context| {
        context.with_splitting(splitting, |context| by_cases(context, claim, &refusal))
    });
    match proved {
        // A proof is charged for as any is, and a refusal is not, which would otherwise be told as a budget spent.
        Ok(Some(proof)) => {
            context.spend(Cost::units(units)).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(claim.clone(), refusal)
                })
            })?;

            return Ok(Entailed::Proved(proof));
        }
        Err(error) if error.is_exhausted() => {
            match splitting.first {
                Some(first) => {
                    let (first, unshown) = *first;
                    refusal.be_in(first, unshown);
                }
                None => refusal.name_no_half(),
            }
            refusal.leave_cases_ran_out(RanOutOf::Units(context.cases_allowance()));
        }
        Err(error) if !matches!(error.raised(), Error::CaseNotShown) => return Err(error),
        Ok(None) | Err(_) => {
            if let Some(first) = splitting.first {
                let (first, unshown) = *first;
                refusal.be_in(first, unshown);
            }
            if splitting.short {
                refusal.leave_short();
            }
            if let Some(ran_out) = splitting.cut {
                refusal.leave_cases_ran_out(ran_out);
            }
        }
    }

    Ok(Entailed::Refused(refusal))
}

/// Note what decides the member under way ([`Member::decided`]), `claim` being that it is one in the two values, asked for in no case yet, since a case computes what it is asked: the decision the equation says is `true`, as it spells it, or the one its own search asked for, which ended in `refusal`. One that names a half of that decision is of the half alone.
fn note_decided(context: &mut Context, claim: &Term, refusal: &Refusal) -> Result<(), Error> {
    let asking = splitting(context);
    if !asking.is_whole() || !asking.halves.is_empty() || asking.members.is_empty() {
        return Ok(());
    }
    let proposition = reduce_with(context, claim)?;
    let decided = match read_decision(context, &proposition)? {
        Some(Decision::Open { stated, .. }) => Some(stated),
        _ if refusal.halves().next().is_some() => None,
        _ => refusal.goal().map(|goal| goal.held().clone()),
    };
    if let Some(member) = splitting(context).members.last_mut() {
        member.decided = decided;
    }

    Ok(())
}

/// Keep `refusal`, of `claim` in the case the context stands in, or of the half or the member of it whose cases ran out, for the claim that is taken apart, where none was kept before it. What it shows is materialized, the attempt that solved it being undone as the match around it ends.
fn leave_first(context: &mut Context, claim: &Term, mut refusal: Refusal) {
    if splitting(context).first.is_some() {
        return;
    }
    for term in refusal.terms_mut() {
        term.rewrite(|held| zonk_solved_term_metas(context, held));
    }
    let Splitting {
        apart,
        standing,
        sides,
        halves,
        under,
        members,
        beyond,
        ..
    } = splitting(context);
    let (mut apart, standing, sides, halves, under, members, beyond) = (
        apart.clone(),
        standing.clone(),
        sides.clone(),
        halves.clone(),
        under.clone(),
        members.clone(),
        beyond.clone(),
    );
    for (half, conjunct) in halves.iter().rev() {
        let conjunct = zonk_solved_term_metas(context, conjunct);
        refusal = refusal.of_conjunct(*half, &conjunct);
    }
    // What a case of a half or of a member asks for is that case's, and a search that read nothing asks for no decision: a guard decides the half, the member or the bound.
    if !apart.is_empty() || sides.is_some() || refusal.goal().is_none() {
        let decided = match halves.last() {
            Some((_, conjunct)) => Some(conjunct),
            None => members.last().and_then(|member| member.decided.as_ref()),
        };
        let decided = decided.map(|decided| zonk_solved_term_metas(context, decided));
        refusal = refusal.of_goal(decided);
    }
    if let Some(member) = members.last() {
        let wanted = match &member.wanted {
            MemberWanted::Equation(equation) => {
                MemberWanted::Equation(zonk_solved_term_metas(context, equation))
            }
            MemberWanted::NoEquation(named) => MemberWanted::NoEquation(named.clone()),
        };
        let path = members.into_iter().map(|member| member.name).collect();
        refusal = refusal.of_member(path, wanted);
    }
    for matched in &mut apart {
        matched.head = zonk_solved_term_metas(context, &matched.head);
    }
    let sides = sides.map(|sides| sides.map(|side| zonk_solved_term_metas(context, &side)));
    let under = under
        .iter()
        .map(|first| zonk_solved_term_metas(context, first))
        .collect::<Vec<_>>();
    // The case is what the report names, so a test of a match written here, the first half another is proved under, and the side another is shown from, are told as no fact of the program's.
    refusal.leave_out(|from, statement| match from {
        Origin::Guard { written: value, .. } | Origin::Key { subject: value, .. } => {
            under.contains(value.held())
                || apart.iter().any(|matched| matched.head == *value.held())
        }
        Origin::Hypothesis(Some(name)) => {
            name.held()
                .mentions()
                .locals()
                .any(|name| !standing.contains(name))
                && sides.iter().flatten().any(|side| side == statement)
        }
        _ => false,
    });
    let unshown = Unshown {
        frames: context.hold_frames(),
        claim: zonk_solved_term_metas(context, claim),
        apart,
        standing,
        sides,
        of_a_part: !halves.is_empty() || refusal.member().is_some(),
        beyond: beyond.map(|beyond| zonk_solved_term_metas(context, &beyond)),
    };

    splitting(context).first = Some(Box::new((refusal, unshown)));
}

/// Whether `claim` is one to take apart where the context stands: made by a program or in a case and by no search, over a scope that waits on nothing.
///
/// A member of the recursion under way that has no body yet computes to no match, and the claim is asked again once it has one, so it waits as well.
pub fn is_taken_apart(context: &mut Context, claim: &Term) -> bool {
    if context.is_searching()
        || context.entailing()
        || context.asking_again()
        || context.is_on_hypotheses()
        || !in_scope(context, &[context.syntax().entailment.prove])
    {
        return false;
    }
    let frames = context.hold_frames();

    !context.any_unsolved_past_its_group(frames.terms().chain([claim]))
        && !context.waits_on_its_group(frames.terms().chain([claim]))
}

/// What a match written for a claim came to.
enum Asked {
    Proved(Term),
    /// A case of it is not shown.
    Refused,
    /// It is no match its author could write there.
    Unwritten,
}

/// A proof of `claim`, which nothing else proves: by its halves where it is a conjunction, by each side from the other where it equates two decisions, otherwise by the first match it is stopped at that may be written there, by the members of the two values it equates where there is none, and last by the cases of what the facts leave open ([`by_open_decision`]). `None` where a case or a member is not shown, or it is none of these.
fn by_cases(context: &mut Context, claim: &Term, refusal: &Refusal) -> Result<Option<Term>, Error> {
    splitting(context).beyond = None;
    if let Some(proof) =
        undone_unless_proved(context, |context| by_each_half(context, claim, refusal))?
    {
        return Ok(Some(proof));
    }
    if let Some((sides, written)) = each_by_the_other(context, claim)? {
        // Of this equation alone: the next member of two values may be no decision.
        let around = splitting(context).sides.replace(sides);
        let came = asked(context, &written, claim);
        splitting(context).sides = around;

        return Ok(match came? {
            Asked::Proved(proof) => Some(proof),
            Asked::Refused | Asked::Unwritten => None,
        });
    }

    let Waits { found, beyond, .. } = Waits::of(context, claim)?;
    splitting(context).beyond = beyond;
    for matched in found {
        let Some(patterns) = patterns_of(context, &matched.cases) else {
            continue;
        };
        if !splitting(context).take(&matched, patterns.len()) {
            continue;
        }
        let ask = asking(context);
        let written = matching(
            embed(&matched.head),
            patterns.into_iter().map(|pattern| (pattern, ask.clone())),
        );
        let came = asked(context, &written, claim);
        splitting(context).leave();
        match came? {
            Asked::Proved(proof) => return Ok(Some(proof)),
            Asked::Refused => return Ok(None),
            Asked::Unwritten => {}
        }
    }

    if let Some(proof) =
        undone_unless_proved(context, |context| by_each_member(context, claim, refusal))?
    {
        return Ok(Some(proof));
    }

    by_open_decision(context, claim)
}

/// A proof of `claim`, for which no match of its own was written, by the cases of a truth value the facts in scope leave open ([`open_decisions`]): in each the fact that gave it is gone or comes to its other decision, and the claim is asked again. `None` where a case is not shown.
///
/// **A refused try leaves the claim as it stood, whole.** Its author wrote none of these matches, so its refusal is the one it had and names no case of them. What the try ran out of is all that is kept of it, since what was not asked to its end is no answer.
fn by_open_decision(context: &mut Context, claim: &Term) -> Result<Option<Term>, Error> {
    // One kept already is of a case, a half or a member of the claim, where this was asked.
    if splitting(context).first.is_some() {
        return Ok(None);
    }
    let before = splitting(context).clone();
    let units = match undone_unless_proved(context, |context| on_open_decision(context, claim)) {
        Ok(Some(proof)) => return Ok(Some(proof)),
        Ok(None) => None,
        Err(error) if error.is_exhausted() => Some(RanOutOf::Units(context.cases_allowance())),
        Err(error) => return Err(error),
    };
    let after = mem::replace(splitting(context), before);
    let stands = splitting(context);
    let cases = (after.short && !stands.short).then_some(RanOutOf::Cases(CASES));
    stands.cut = after.cut.or(units).or(cases);

    Ok(None)
}

/// What asking `claim` in the two cases of the first open decision comes to that its author could match on there.
fn on_open_decision(context: &mut Context, claim: &Term) -> Result<Option<Term>, Error> {
    for value in open_decisions(context, claim)? {
        if !splitting(context).try_on(&value) {
            continue;
        }
        let ask = asking(context);
        let arms = [true, false].map(|case| (LoweredPattern::Bool(case), ask.clone()));
        let came = asked(context, &matching(embed(&value), arms), claim);
        splitting(context).tried.pop();
        match came? {
            Asked::Proved(proof) => return Ok(Some(proof)),
            Asked::Refused => return Ok(None),
            Asked::Unwritten => {}
        }
    }

    Ok(None)
}

/// What `ask` answers, with what it solved undone where that is no proof.
fn undone_unless_proved(
    context: &mut Context,
    ask: impl FnOnce(&mut Context) -> Result<Option<Term>, Error>,
) -> Result<Option<Term>, Error> {
    context.kept_where(ask, Option::is_some)
}

/// A proof of `claim` where it is a conjunction, joined from a proof of each half as the search joins them ([`conjoined`], and [`halved`] where the second needs the first), each asked here as a claim of its own and so by cases where nothing else proves it: a half not shown is the claim's refusal ([`Error::CaseNotShown`]). `None` where it is none, and where the two proofs are not joined here.
fn by_each_half(
    context: &mut Context,
    claim: &Term,
    refusal: &Refusal,
) -> Result<Option<Term>, Error> {
    let reduced = reduce_with(context, claim)?;
    let reduced = unfolded_with(context, &reduced)?;
    let decision = match held(context, claim)? {
        Some(decision) => Some(decision),
        None => decision_of(context, &reduced)?,
    };
    let Some(decision) = decision else {
        return Ok(None);
    };
    let entailed = match conjunction(context, &decision)? {
        Some(halves) => Some(conjoined(
            context,
            claim,
            &reduced,
            &halves.first,
            &halves.second,
            Some(refusal),
        )?),
        None => halved(context, claim)?,
    };

    Ok(match entailed {
        Some(Entailed::Proved(proof)) => Some(proof),
        Some(Entailed::Refused(_)) | None => None,
    })
}

/// What `ask` answers, asked for `conjunct`, the `half` of a conjunction it is: noted where the conjunction is the claim being taken apart, or a half of it, and no case of it stands around, so that a refusal names the half.
pub fn on_half<R>(
    context: &mut Context,
    half: Half,
    conjunct: &Term,
    ask: impl FnOnce(&mut Context) -> R,
) -> R {
    let is_of_the_claim =
        !context.is_searching() && context.splitting().is_some_and(Splitting::is_whole);
    if !is_of_the_claim {
        return ask(context);
    }
    splitting(context).halves.push((half, conjunct.clone()));
    let answered = ask(context);
    splitting(context).halves.pop();

    answered
}

/// What `ask` answers of the second half of a conjunction, asked under `first`, the first one: noted while a claim is taken apart, so that a case of it refused there does not tell the test as a guard.
pub fn under_first<R>(
    context: &mut Context,
    first: &Term,
    ask: impl FnOnce(&mut Context) -> R,
) -> R {
    if context.splitting().is_none() {
        return ask(context);
    }
    splitting(context).under.push(first.clone());
    let answered = ask(context);
    splitting(context).under.pop();

    answered
}

/// The claim being taken apart.
fn splitting<'a>(context: &'a mut Context<'_>) -> &'a mut Splitting {
    context
        .splitting_mut()
        .expect("a claim is taken apart within its splitting")
}

/// `prove()`.
fn asking(context: &Context) -> Lowered {
    Lowered::apply(
        global(context.syntax().entailment.prove),
        Vec::<Lowered>::new(),
    )
}

/// `match head | pattern => body … end`.
fn matching(head: Lowered, arms: impl IntoIterator<Item = (LoweredPattern, Lowered)>) -> Lowered {
    Lowered::matrix(Matrix {
        head,
        arms: arms
            .into_iter()
            .map(|(pattern, body)| written_arm(pattern, &[], body))
            .collect(),
    })
}

/// `| pattern => body`, `binders` being what the pattern names, in the order it names them.
pub fn written_arm(pattern: LoweredPattern, binders: &[&Free], body: Lowered) -> Arm {
    Arm {
        alternatives: vec![Row::new(
            pattern,
            Vec::new(),
            Scope::close(Many(binders.len()), binders, body),
            WrittenAt::default(),
        )],
    }
}

/// What `written` elaborates to where `claim` is made, by its author's own right to see what it names. One that is refused for anything but a case is no match its author could write there, and leaves nothing behind.
fn asked(context: &mut Context, written: &Lowered, claim: &Term) -> Result<Asked, Error> {
    context.kept_where(
        |context| {
            let answered = context.with_oracle_here(|context| {
                let (proof, _) = elaborate(
                    context,
                    written,
                    Mode::Check(Expectation::own(claim.clone())),
                )?;

                Ok(proof)
            });

            match answered {
                // A case whose claim waits was asked nothing, and its slot is left open.
                Ok(proof) if context.any_unsolved([&proof]) => Ok(Asked::Refused),
                Ok(proof) => Ok(Asked::Proved(proof)),
                Err(error) if error.is_exhausted() => Err(error),
                Err(error) if matches!(error.raised(), Error::CaseNotShown) => Ok(Asked::Refused),
                Err(_) => Ok(Asked::Unwritten),
            }
        },
        |came| matches!(came, Asked::Proved(_)),
    )
}

/// The two decisions `claim` equates, and that they are one, from what shows each where the other holds: `((x, y, there: (Holds(x)) -> Holds(y), back: (Holds(y)) -> Holds(x)) => match x | …)(a, b, (_) => prove(), (_) => prove())`. `None` where it equates no two decisions, or one of them is a truth value.
fn each_by_the_other(
    context: &mut Context,
    claim: &Term,
) -> Result<Option<([Term; 2], Lowered)>, Error> {
    let equality = context.syntax().equality;
    let family = Global::Authored(equality.family.authored());
    let reduced = reduce_with(context, claim)?;
    let Some([carrier, left, right]) = equation_of(family, &reduced) else {
        return Ok(None);
    };
    let carrier = reduce_with(context, carrier)?;
    if !matches!(&*carrier, Subterm::Intrinsic(Intrinsic::BoolType)) {
        return Ok(None);
    }
    for side in [left, right] {
        if reduce_with(context, side)?.as_bool().is_some() {
            return Ok(None);
        }
    }

    let [x, y, there, back] = [(); 4].map(|()| context.fresh(None));
    let ways = [(there, x, y), (back, y, x)].map(|(name, from, to)| {
        let held = case_of(context, Lowered::free_var(&from), true);
        let shown = case_of(context, Lowered::free_var(&to), true);

        (
            name,
            Lowered::func_type([(context.fresh(None), held)], shown),
        )
    });
    let refl = Lowered::apply(global(equality.refl), Vec::<Lowered>::new());
    let [apart_there, apart_back] = [there, back].map(|way| {
        let held = Lowered::apply(Lowered::free_var(&way), [qed(context)]);

        eliminate(context, held)
    });
    let of = |matched: &Free, on: Lowered, off: Lowered| {
        matching(
            Lowered::free_var(matched),
            [(true, on), (false, off)].map(|(value, body)| (LoweredPattern::Bool(value), body)),
        )
    };
    let matched = of(
        &x,
        of(&y, refl.clone(), apart_there),
        of(&y, apart_back, refl),
    );
    let stated = Lowered::apply(
        Lowered::apply(global(equality.family), Vec::<Lowered>::new()),
        [Lowered::free_var(&x), Lowered::free_var(&y)],
    );
    let body = bound(context, stated, matched);
    let decision = || Lowered::intrinsic(Intrinsic::BoolType);
    let binders = [(x, decision()), (y, decision())].into_iter().chain(ways);
    let function = Lowered::func(binders, body);

    let ask = asking(context);
    let shown = [left, right].map(|side| {
        let held = case_of(context, embed(side), true);

        Lowered::func([(context.fresh(None), held)], ask.clone())
    });

    let written = Lowered::apply(
        function,
        [embed(left), embed(right)].into_iter().chain(shown),
    );

    Ok(Some(([left.clone(), right.clone()], written)))
}

/// A proof of `claim` where it equates two values that are one where their members are ([`Alike`]), joined from a proof that each member is one in both as a derived `Eql/Lawful` joins them ([`matched_over_members`]), each asked here as a claim of its own: one not shown is the claim's refusal ([`Error::CaseNotShown`]). A proof is asked nothing of, two of one proposition being one.
///
/// `None` where it equates none, where two members stand at two types, which no equation is between, and where fewer cases are left than members to ask for.
fn by_each_member(
    context: &mut Context,
    claim: &Term,
    refusal: &Refusal,
) -> Result<Option<Term>, Error> {
    let Some(alike) = Alike::of(context, claim)? else {
        return Ok(None);
    };
    let equality = context.syntax().equality;
    let [firsts, seconds] = &alike.read;
    let mut pairs = Vec::with_capacity(firsts.len());
    let mut wanted = Vec::<(usize, Term)>::new();
    for (index, (first, second)) in firsts.iter().zip(seconds).enumerate() {
        // One whose type names a member asked for ahead of it stands at two types in the proof that joins them, whatever they compute to at these values. That is found before any is asked for, or the refusal would name a member whose proof changes nothing.
        let mut two_types_by = None;
        let type_ = alike
            .members
            .nth(index, |before| {
                if wanted.iter().any(|(asked, _)| *asked == before) {
                    two_types_by.get_or_insert(before);
                }

                firsts[before].clone()
            })
            .expect("a shape types each of its members");
        let is_proof = is_prop(context, &type_)?;
        if let (Some(before), false) = (two_types_by, is_proof) {
            // Where a guard decides the whole, its own refusal says so. A case of a claim names no member of it.
            if splitting(context).is_whole() && refusal.goal().is_none() {
                let wanted = MemberWanted::NoEquation(alike.called(before));
                on_member(context, alike.called(index), wanted, |context| {
                    leave_first(context, claim, refusal.clone());
                });
            }

            return Ok(None);
        }
        if !is_proof && converted(context, first, second, claim)? {
            pairs.push(Pair::One(embed(first)));
            continue;
        }
        pairs.push(Pair::Two([embed(first), embed(second)]));
        if is_proof {
            continue;
        }
        let sides = [
            Lowered::ascribed(embed(first), embed(&type_)),
            embed(second),
        ];
        let Some(one) = stated(context, &equation(None, equality, sides))? else {
            return Ok(None);
        };
        wanted.push((index, one));
    }
    if !splitting(context).open(wanted.len()) {
        return Ok(None);
    }

    let ask = asking(context);
    let mut equations = Vec::with_capacity(wanted.len());
    for (index, one) in wanted {
        let equation = MemberWanted::Equation(one.clone());
        let came = on_member(context, alike.called(index), equation, |context| {
            asked(context, &ask, &one)
        });
        let Asked::Proved(proof) = came? else {
            return Ok(None);
        };
        equations.push((index, embed(&proof)));
    }
    let written = matched_over_members(
        context,
        None,
        &alike.members,
        &|members: &[Free]| alike.built(members),
        pairs,
        equations,
    );

    Ok(match asked(context, &written, claim)? {
        Asked::Proved(proof) => Some(proof),
        Asked::Refused | Asked::Unwritten => None,
    })
}

/// What `ask` answers of the member called `name` of two values, `wanted` being what would show it to be one in both: noted where those are the values the claim equates, or a member of them, and no case of it stands around, so that a refusal names the member.
fn on_member<R>(
    context: &mut Context,
    name: MemberName,
    wanted: MemberWanted<Term>,
    ask: impl FnOnce(&mut Context) -> R,
) -> R {
    if !splitting(context).is_whole() {
        return ask(context);
    }
    splitting(context).members.push(Member {
        name,
        wanted,
        decided: None,
    });
    let answered = ask(context);
    splitting(context).members.pop();

    answered
}

/// Two values of one shape, which are one where their members are.
struct Alike {
    shape: Shape,
    /// What types each member, over those ahead of it.
    members: Telescope<()>,
    /// Each member of either value: as the claim spells it where the value is written out, and otherwise read off the value.
    read: [Vec<Term>; 2],
}

/// What builds a value of its members.
enum Shape {
    Struct(StructType),
    /// The tuple type.
    Tuple(Term),
    /// A constructor, at the type of the values.
    Constructor(InductType, Atom),
}

impl Alike {
    /// The two values `claim` equates: `None` where it equates none of one structure, of one tuple type or of one constructor, and where what they are built of is private to another module, so that its author may neither read a member nor build a value.
    fn of(context: &mut Context, claim: &Term) -> Result<Option<Self>, Error> {
        let family = Global::Authored(context.syntax().equality.family.authored());
        let reduced = reduce_with(context, claim)?;
        let Some([carrier, left, right]) = equation_of(family, &reduced) else {
            return Ok(None);
        };
        let carrier = reduce_with(context, carrier)?;
        let values = [reduce_with(context, left)?, reduce_with(context, right)?];
        let (members, structure) = match layout(context, &carrier)? {
            Layout::Fields(members, structure) => (members, structure),
            Layout::Closed => return Ok(None),
            Layout::Whole => return Self::of_one_constructor(context, &carrier, &values),
        };
        let sides = [(left, &values[0]), (right, &values[1])];
        let read = sides.map(|(side, value)| match &**value {
            Subterm::Struct(Struct { fields, .. }) | Subterm::Tuple(Tuple { fields, .. }) => {
                fields.clone()
            }
            _ => (0..members.len())
                .map(|slot| field_read(side.clone(), structure.as_ref(), slot))
                .collect(),
        });
        let shape = match structure {
            Some(structure) => Shape::Struct(structure),
            None => Shape::Tuple(carrier),
        };

        Ok(Some(Self {
            shape,
            members,
            read,
        }))
    }

    /// [`Alike::of`], of two `values` whose type `carrier` is no structure's and no tuple's: by their payloads, where one constructor built both.
    fn of_one_constructor(
        context: &mut Context,
        carrier: &Term,
        values: &[Term; 2],
    ) -> Result<Option<Self>, Error> {
        let Subterm::InductType(family) = &**carrier else {
            return Ok(None);
        };
        let [Subterm::Variant(first), Subterm::Variant(second)] =
            values.each_ref().map(|value| &**value)
        else {
            return Ok(None);
        };
        let is_open = context
            .induct_decl(&family.name)
            .is_some_and(|decl| !context.closed_representation(&family.name, decl.rep_public()));
        if first.tag != second.tag || !is_open {
            return Ok(None);
        }
        let payload = context.induct_facet(&family.name, &family.universes, |at| {
            let payload = at
                .payload(&first.tag, &family.params)
                .expect("a value is built by a constructor of its family")?;

            Ok(payload.prefix())
        });
        let Some(members) = payload.transpose()? else {
            return Ok(None);
        };

        Ok(Some(Self {
            shape: Shape::Constructor(family.clone(), first.tag.clone()),
            members,
            read: [first.payload.clone(), second.payload.clone()],
        }))
    }

    /// The value `members` build.
    fn built(&self, members: &[Free]) -> Lowered {
        let members = members.iter().map(Term::free_var);
        match &self.shape {
            Shape::Struct(StructType {
                name,
                universes,
                params,
            }) => embed(&Term::struct_at(
                *name,
                universes.clone(),
                params.iter().cloned(),
                members,
            )),
            // A tuple's type is its own to state, since its labels are read off no value.
            Shape::Tuple(type_) => Lowered::ascribed(embed(&Term::tuple(members)), embed(type_)),
            Shape::Constructor(
                InductType {
                    name,
                    universes,
                    params,
                    ..
                },
                tag,
            ) => embed(&Term::variant_at(
                *name,
                universes.clone(),
                params.iter().cloned(),
                tag.clone(),
                members,
            )),
        }
    }

    /// What the member at `place` is called: by its label, or, a field that has none, by its place among the plain ones, as a projection names either.
    fn called(&self, place: usize) -> MemberName {
        let is_payload = matches!(self.shape, Shape::Constructor(..));
        let marks = self.members.marks();
        let label = self.members.labels()[place];
        let name = match (label, marks[place]) {
            ("", Plicity::Explicit) if !is_payload => {
                let ahead = marks[..place].iter();
                let plain = ahead.filter(|mark| **mark == Plicity::Explicit).count();

                Some(plain.to_string())
            }
            ("", _) => None,
            (label, _) => Some(label.to_string()),
        };

        MemberName {
            is_payload,
            name,
            place,
        }
    }
}

/// The matches the value of a claim waits on, each as the claim spells it and the innermost first: in the two sides of an equation, at its head and in the operands of an operation it is stuck at.
///
/// **It is opened as it is written for as long as its heads open** ([`open_step`]), since a value is matched on as its author would write it, and computed only past that.
///
/// **A recursion's call is opened where the claim itself names it, and never where a call of the same recursion came to it.** `sum(xs)` is opened once, to the match on `xs` and any its arms make on what that opens; the `sum(rest)` it comes to is what a proof by recursion is about, which its author writes.
struct Waits {
    /// The claim.
    claim: Term,
    /// What was looked into, each beside what led to it.
    read: HashSet<(Term, Led)>,
    found: Vec<Match>,
    /// The first call that was not opened.
    beyond: Option<Term>,
}

/// The names of what was opened on the way to a term, the recursions among them.
type Led = BTreeSet<Mention>;

impl Waits {
    fn of(context: &mut Context, claim: &Term) -> Result<Self, Error> {
        let claim = zonk_solved_term_metas(context, claim);
        let mut waits = Self {
            claim: claim.clone(),
            read: HashSet::new(),
            found: Vec::new(),
            beyond: None,
        };
        waits.look_into(context, &claim, &Led::new())?;

        Ok(waits)
    }

    /// Find those the value of `term` waits on, which opening what `led` names came to.
    fn look_into(&mut self, context: &mut Context, term: &Term, led: &Led) -> Result<(), Error> {
        let mut node = term.clone();
        let mut led = led.clone();
        recurse(|| {
            loop {
                if !self.read.insert((node.clone(), led.clone())) {
                    return Ok(());
                }
                // A name in scope stands for what the program gave it, so its value is the claim's own.
                if let Some(value) = given(context, &node) {
                    node = value;
                    led.clear();
                    continue;
                }
                if let Some(recursion) = recursion_called(context, &node) {
                    if !led.is_disjoint(&recursion) && !self.claim.mentions_term(&node) {
                        self.beyond.get_or_insert_with(|| node.clone());
                        return Ok(());
                    }
                    led.extend(recursion);
                }
                if let Some(opened) = open_step(context, &node)? {
                    node = opened;
                    continue;
                }
                match &*node {
                    Subterm::InductType(family) => {
                        for index in family.indices.iter() {
                            self.look_into(context, index, &led)?;
                        }
                        return Ok(());
                    }
                    Subterm::Match(matched) => {
                        let reduced = reduce_with(context, &node)?;
                        if !is_stopped_at(context, &reduced, &matched.cases)? {
                            // A call its value was computed through was opened for it.
                            led.extend(matched.head.mentions().iter().copied());
                            node = reduced;
                            continue;
                        }
                        self.look_into(context, &matched.head, &led)?;
                        self.found.push(matched.clone());
                        return Ok(());
                    }
                    Subterm::Intrinsic(operation) if !operation.is_type_former() => {
                        for operand in operation.operands() {
                            self.look_into(context, operand, &led)?;
                        }
                        return Ok(());
                    }
                    Subterm::Apply(_)
                    | Subterm::Proj(_)
                    | Subterm::Instance(_)
                    | Subterm::Var(_) => {}
                    _ => return Ok(()),
                }
                let reduced = reduce_with(context, &node)?;
                if reduced != node {
                    led.extend(node.mentions().iter().copied());
                    node = reduced;
                    continue;
                }
                // A call that reduction hands back as it is written is read at the match it steps to, and one that steps to none waits on what it is applied to.
                let opened = unfolded_with(context, &node)?;
                node = match &*node {
                    _ if opened != node => opened,
                    Subterm::Apply(apply) => apply.head.clone(),
                    Subterm::Proj(proj) => proj.head.clone(),
                    _ => return Ok(()),
                };
            }
        })
    }
}

/// What `term` was given where it is a name in scope with a value, but for a member of the recursion under way, which has a body.
fn given(context: &Context, term: &Term) -> Option<Term> {
    let Subterm::Var(var) = &**term else {
        return None;
    };
    let name = var.as_free()?;
    if context.is_recursive_member(name) {
        return None;
    }

    context.definition_body(name).cloned()
}

/// The names of the recursion `term` is a call of, where it is one of any, the one under way among them.
fn recursion_called(context: &Context, term: &Term) -> Option<Led> {
    if let Some(member) = context.called_member(term) {
        let names = member.recursion().names().iter();
        return Some(names.map(|name| Mention::Declaration(*name)).collect());
    }
    let mut head = term;
    while let Subterm::Apply(apply) = &**head {
        head = &apply.head;
    }
    let is_under_way = matches!(&**head, Subterm::Var(var) if var
        .as_free()
        .is_some_and(|name| context.is_recursive_member(name)));

    is_under_way.then(|| {
        let members = context.group_members().iter();
        members.map(|(_, name)| Mention::Local(*name)).collect()
    })
}

/// Whether `reduced`, what a match with `cases` computes to, is still that match, or a call handed back as it is written that steps to it.
fn is_stopped_at(context: &mut Context, reduced: &Term, cases: &Cases) -> Result<bool, Error> {
    let is_it = |term: &Term| matches!(&**term, Subterm::Match(kept) if kept.cases == *cases);
    if is_it(reduced) {
        return Ok(true);
    }

    Ok(is_it(&unfolded_with(context, reduced)?))
}

/// A pattern for each case of a match, its parts left unnamed: a family's constructors one by one, those a catch-all stands for among them, and every key of a match on literals beside the catch-all. `None` for a family with indices, which may rule a constructor out, so that no arm may be written for it, but where the match states its instance, which is of a family with one.
fn patterns_of(context: &Context, cases: &Cases) -> Option<Vec<LoweredPattern>> {
    let unnamed = || LoweredPattern::Wildcard(Default::default());
    let runs = |of: fn(LoweredElements) -> LoweredPattern| {
        vec![
            of(LoweredElements::Closed(Vec::new())),
            of(LoweredElements::Open {
                first: Box::new(unnamed().into()),
                then: Vec::new(),
                rest: LoweredSlot::Wildcard,
            }),
        ]
    };

    Some(match cases {
        Cases::Bool { .. } => vec![LoweredPattern::Bool(true), LoweredPattern::Bool(false)],
        Cases::Switch { keys, .. } => Numeral::of_keys(keys)
            .into_iter()
            .map(|(key, _)| LoweredPattern::Literal(LoweredNumLit::Number(key)))
            .chain([unnamed()])
            .collect(),
        Cases::Induct { family, stated, .. } => {
            let declared = context.induct_decl(family)?;
            // An index may rule a constructor out, and no arm may be written for it. A match that states its instance is of a family with one constructor, and has its arm.
            if !declared.arity().terminal().is_empty() && stated.is_none() {
                return None;
            }

            declared
                .constructors()
                .iter()
                .map(|(tag, constructor)| LoweredPattern::Variant {
                    tag: tag.clone(),
                    at: WrittenAt::default(),
                    args: constructor
                        .plicities()
                        .into_iter()
                        .filter(|plicity| *plicity == Plicity::Explicit)
                        .map(|plicity| (plicity, unnamed().into()))
                        .collect(),
                })
                .collect()
        }
        Cases::FreeMonoid { carrier } => match carrier {
            Carrier::Nat { .. } => vec![
                LoweredPattern::Literal(LoweredNumLit::Number(Numeral::Natural(Natural::from(
                    0u32,
                )))),
                LoweredPattern::Succ {
                    predecessor: LoweredSlot::Wildcard,
                    step: Natural::from(1u32),
                },
            ],
            Carrier::List { .. } => runs(LoweredPattern::List),
            Carrier::Bytes { .. } => runs(LoweredPattern::Bytes),
        },
    })
}
