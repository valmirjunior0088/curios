//! Rendering an [`Error`] under a [`Spelling`]: the per-arm prose every diagnostic carries, and the goal turnstile the elaborator's goal batches print.
//!
//! The rendering is separated from the error roster for size alone — [`Error`] and its inherent impl are already a long file — and the seam is exact: nothing here decides *what* went wrong, only how it reads. [`Displayed`] is the whole mechanism, and [`goal_said`] is the one piece the roster itself reaches for, when it turns a goal batch into per-goal [`Report`]s.

#[cfg(test)]
mod tests;

use {
    super::{
        ArgumentSlot, BinderSite, Callee, CycleNeed, CycleReason, DeadArm, Derivable, EnclosingArm,
        Error, Given, GoalReport, Guessed, Near, Need, Offer, Parted, Passage, PatternShape,
        RecordKeyword, Reported, ShapeDiagnosis, TypedUse, Uncomputed, Underivable, Unfit, Unread,
        UntypedName, Watched, Whose, WrittenLiteral, asked_apart,
    },
    crate::{
        Again, Answer, Case, Conclusion, Held, MemberWanted, OpenedBy, Origin, RanOutOf, Refusal,
        RuledOut, Stands, Stopped, UnshownMember, Valued,
    },
    curios_common::{
        Code, DEFECT_LINE, InfixOp, Kind, MAX_LINE_WIDTH, Plicity, Qualifier, Report, Said, Style,
        series,
    },
    curios_core::{
        ArgumentSite, CallMatrix, CalleeId, Extent, Free, Global, HeadKey, LawAsked, Mention, Size,
        Subterm, Term, WitnessKey, WitnessRole,
    },
    curios_rules::{
        Circuit, CircuitCall, CircuitParam, CircuitPart, DeclaredPart, MemberLabel, Undescended,
    },
    curios_surface::{Anchors, Lowered, Spellable, Spelling, written_operator},
    std::{fmt, rc::Rc},
};

/// Each of `items`, a list of a program's names a fact shows, in backticks and joined by commas.
fn codes<T: fmt::Display>(items: impl IntoIterator<Item = T>) -> String {
    items
        .into_iter()
        .map(|item| Code(item).to_string())
        .collect::<Vec<_>>()
        .join(", ")
}

/// Say onto `f` what `given` is, which stands where another value was due, and how that one is had from it: of a type mismatch, and of a pattern held to a value it does not take apart.
fn given_said(f: &mut Said, given: &Given, spelling: &Rc<Spelling>) {
    match given {
        Given::Proposition => {
            f.stating("a proposition was given where a proof of it was expected");
        }
        Given::Type => {
            f.stating("a type was given where a value of it was expected");
        }
        Given::Action => {
            f.stating("an action was given where its result was expected");
            f.stating("run it with `!`, inside another action");
        }
        Given::Answer(pure) => {
            f.stating("a value was given where an action with that result was expected");
            f.stating(format_args!("make it one with `{}`", spelling.symbol(pure)));
        }
        Given::Uncalled(function) => {
            f.stating("a function was given where what it returns was expected");
            match function {
                Some(function) => f.stating(format_args!(
                    "call it: {}",
                    Code(format_args!("{}()", function.spelled(spelling)))
                )),
                None => f.stating("call it with what it takes"),
            }
        }
        Given::Text => {
            f.stating("a string was given where a character was expected");
            f.stating("write a character between single quotes, `'a'`");
        }
        Given::Holding(constructor) => {
            f.stating(format_args!(
                "its `{constructor}(_)` holds a value of the type expected"
            ));
            f.stating("take it out with a `match`");
        }
        Given::Computed(prove) => f.stating(format_args!(
            "`{}()` proves it, from the facts in scope",
            spelling.symbol(prove)
        )),
        Given::AtItsCase(local) => {
            let local = local.spelled(spelling);
            f.stating(format_args!(
                "this arm gives {} the type of its case",
                Code(&local)
            ));
            f.stating(format_args!(
                "to keep the declared one, above the `match`: {}",
                Code(format_args!("let whole = {local};"))
            ));
        }
        Given::Made(passage) => f.stating(passage_said(passage, spelling)),
        Given::Unasked(_) => {}
    }
}

/// Whose a field of a kept representation is, as each refusal of a read of one says it.
fn private_to(field: &str, structure: impl fmt::Display) -> String {
    format!("only the module of `{structure}` and those below may read `{field}`")
}

/// Who the representation of `kept` is open to.
fn kept_to(kept: impl fmt::Display) -> String {
    format!("only the module of `{kept}` and those below may see inside it")
}

/// The article a sentence writes before `spelled`, a type or a monad as a report spells it. A name of one letter is read as the letter, `an M` and `a U`.
fn article(spelled: &str) -> &'static str {
    let mut letters = spelled.trim_start_matches('/').chars();
    let first = letters.next().map(|first| first.to_ascii_uppercase());
    let alone = !letters.next().is_some_and(char::is_alphabetic);
    let vowels = match alone {
        true => "AEFHILMNORSX",
        false => "AEIOU",
    };

    match first.is_some_and(|first| vowels.contains(first)) {
        true => "an",
        false => "a",
    }
}

/// What the function of `passage` makes of the action or the value a report is about, by the type of its call.
fn passage_said(passage: &Passage, spelling: &Rc<Spelling>) -> String {
    let answer = passage.answer.spelled(spelling).to_string();

    format!(
        "{} makes it {} {}",
        Code(passage.function.spelled(spelling)),
        article(&answer),
        Code(&answer)
    )
}

/// A mismatch's two sides, what was found before what was expected, the found side named `side`.
///
/// Reports erase universe instances, which reads better everywhere except here: when the instances *are* the disagreement, both sides render as one string and the message states nothing. Detected on the rendering rather than on the terms, so it covers every axis that could collapse two sides into one spelling and not merely the ones that are known to. Grouping is tried first because it changes nothing where no nesting is present, whereas two polymorphic instances always differ once their levels are shown, so trying the universes first would answer with two metavariable ids where the nesting was the difference. Two spelled alike stay so where `apart`: they part in two long texts, and the line beneath says where.
fn sides(
    f: &mut Said,
    spelling: &Rc<Spelling>,
    side: &str,
    found: &Reported,
    expected: &Reported,
    apart: bool,
) {
    let plain = (
        found.spelled(spelling).to_string(),
        expected.spelled(spelling).to_string(),
    );
    let detailed = (plain.0 == plain.1 && !apart).then(|| {
        let render = |spelling: Spelling| {
            let spelling = Rc::new(spelling);
            (
                found.spelled(&spelling).to_string(),
                expected.spelled(&spelling).to_string(),
            )
        };
        let shown = render(spelling.as_ref().clone().with_shown_universes());
        // The universes were not the axis that collapsed them: fall back to core's own spelling, which abbreviates nothing. Unreadable beside the shortened form, and better than a message that says two things are unequal in identical words.
        match shown.0 == shown.1 {
            false => shown,
            true => render(spelling.unabbreviated()),
        }
    });
    let (shown_found, shown_expected) = detailed.unwrap_or(plain);
    f.stating(format_args!("{side}: {}", Code(&shown_found)));
    f.stating(format_args!("expected: {}", Code(&shown_expected)));
}

/// The line a mismatch states beneath its sides where its comparison parted beneath what was written: `` `A` and `B` differ ``, and the definitions it unfolded on the way there, `` , with `X` unfolded `` or `` , with `X`, `Y` and `Z` unfolded ``. A pair spelled alike, or spelled as the sides are, states nothing the sides do not, but for two long texts that part past what is printed of each: `apart` holds where ([`Spelling::texts_apart`]), and they are told from there on.
fn parted_line(
    f: &mut Said,
    spelling: &Rc<Spelling>,
    parted: &Parted,
    apart: Option<(usize, [String; 2])>,
    sides: [&Reported; 2],
) {
    let ([this, that], shared) = match apart {
        Some((shared, texts)) => (texts, format!(", after {shared} characters they share")),
        None => {
            let pair = parted
                .pair
                .each_ref()
                .map(|side| side.spelled(spelling).to_string());
            let sides = sides.map(|side| side.spelled(spelling).to_string());
            if pair[0] == pair[1] || (pair == sides && parted.law.is_none()) {
                return;
            }

            (pair, String::new())
        }
    };
    if let Some([prove, carry]) = &parted.law {
        f.stating(format_args!(
            "{} and {} are equal by a law, and compute apart",
            Code(&this),
            Code(&that)
        ));
        f.stating(format_args!(
            "{} proves them equal, and {} takes a value from one to the other",
            Code(&format!("{}()", prove.spelled(spelling))),
            Code(&carry.spelled(spelling).to_string())
        ));
        return;
    }
    let names = parted
        .unfolded
        .iter()
        .map(|name| Code(name.spelled(spelling)).to_string())
        .collect::<Vec<_>>();
    let unfolded = match names.is_empty() {
        true => String::new(),
        false => format!(", with {} unfolded", series(&names, "and")),
    };
    f.stating(format_args!(
        "{} and {} differ{shared}{unfolded}",
        Code(&this),
        Code(&that)
    ));
}

/// Each guard that was not computed, as a report names it.
fn uncomputed_named(uncomputed: &Uncomputed, spelling: &Rc<Spelling>) -> Vec<String> {
    uncomputed
        .guards
        .iter()
        .map(|guard| Code(guard.spelled(spelling)).to_string())
        .collect()
}

/// Say onto `said` which guards around a case no arm matches were not computed, what computing one is allowed, and the ways out: more units, where any would do, and `write`, the arm that covers the case whatever they come to.
fn uncomputed_said(said: &mut Said, uncomputed: &Uncomputed, write: &str, spelling: &Rc<Spelling>) {
    match uncomputed_named(uncomputed, spelling).as_slice() {
        [guard] => {
            said.stating("a guard may rule this case out, but it takes too long to compute");
            said.stating(format_args!("the guard: {guard}"));
        }
        guards => {
            said.stating("guards may rule this case out, but some take too long to compute");
            said.stating(format_args!("the guards: {}", series(guards, "and")));
        }
    }
    uncomputed.refusal.say_spent(said);
    said.stating(write);
}

/// Say onto `said` which value `matched` around was being computed as a budget ran out, where one was, and the way out beside a larger budget: what needs nothing of its test, a match or the operand of an `&&` or an `||`, asked where nothing asks for the value.
fn spent_on_said(said: &mut Said, matched: Option<&Reported>, spelling: &Rc<Spelling>) {
    let Some(matched) = matched else {
        return;
    };
    said.stating(format_args!(
        "{}, tested around it, was still being computed",
        Code(matched.spelled(spelling))
    ));
    said.stating("move what does not need that test above it");
}

/// What a recursion not shown to end owes, said wherever no value was found for one.
const MUST_HAVE_A_VALUE: &str = "a recursion not shown to end must answer a type that has a value";

/// What gives such a recursion a value, said beside it.
const AN_ARM_WOULD_SHOW_IT: &str = "an arm that answers one, resting on no guard, would show it";

/// What a report says where its budget was spent before each of its questions had an answer.
const REPORT_RAN_OUT: &str = "this report ran out of its budget, and may leave something out";

/// What a report on a dead arm adds, a fact each: that the arm is never taken and what says so — its own guard or scrutinee, that of an arm around it that its case contradicts, or its scrutinee's indices. What rules it out by itself also says what to write instead ([`without_the_arm`]). The right side of a `&&` or a `||` is told as that, and its left side as what says so.
fn dead_arm_note(said: &mut Said, told: RuledOut, dead: &DeadArm, spelling: &Rc<Spelling>) {
    match dead {
        DeadArm::Guard {
            arm: Whose::RightSide { op, .. },
            ..
        }
        | DeadArm::Written {
            arm: Whose::RightSide { op, .. },
            ..
        } => said.stating(format_args!(
            "the right side of `{}` is never read",
            op.symbol()
        )),
        _ => said.stating(match told.alternative {
            true => "no value takes this alternative",
            false => "this arm is never taken",
        }),
    }
    match dead {
        DeadArm::Guard {
            arm,
            guard,
            case,
            called,
        } => {
            said.stating(format_args!(
                "{} {} is always {}",
                match arm {
                    Whose::Own => "its guard",
                    Whose::RightSide { own: true, .. } => "its left side",
                    Whose::Around { .. } | Whose::RightSide { own: false, .. } => "in it the guard",
                },
                Code(guard.spelled(spelling)),
                Code(case.spelled(spelling)),
            ));
            without_the_arm(said, told, *arm, called, spelling);
        }
        DeadArm::Written {
            arm,
            scrutinee,
            asked,
            called,
        } => {
            let (scrutinee, asked) = (
                Code(scrutinee.spelled(spelling)),
                Code(asked.spelled(spelling)),
            );
            match arm {
                Whose::Own => {
                    said.stating(format_args!("its scrutinee is {scrutinee}, never {asked}"))
                }
                Whose::RightSide { own: true, .. } => {
                    said.stating(format_args!("its left side is {scrutinee}, never {asked}"))
                }
                Whose::Around { .. } | Whose::RightSide { own: false, .. } => said.stating(
                    format_args!("in it the scrutinee {scrutinee} is never {asked}"),
                ),
            }
            without_the_arm(said, told, *arm, called, spelling);
        }
        DeadArm::Facts => {
            said.stating("no value meets every fact it stands under");
            left_out(said, told);
        }
        DeadArm::Indices { case, scrutinee } => {
            said.stating(format_args!(
                "its case has type {} and its scrutinee has type {}",
                Code(case.spelled(spelling)),
                Code(scrutinee.spelled(spelling)),
            ));
            left_out(said, told);
        }
    }
}

/// That what no value takes may be left out, where that is so whatever alternative of an arm around it is taken.
fn left_out(said: &mut Said, told: RuledOut) {
    match told {
        RuledOut {
            under_one: true, ..
        } => {}
        RuledOut {
            alternative: true, ..
        } => said.stating("the alternative may be left out"),
        RuledOut { .. } => said.stating("the arm may be left out"),
    }
}

/// What may be written in place of an arm that is never taken: the match without it, or, where its own scrutinee holds what a call computes, `called`, a `let` of that and no match, since a match without the arm is refused there. Nothing of an arm that the guards around it rule out only by contradicting one another, which its own match asks for, and nothing of the right side of an operator, which is no arm to leave out.
fn without_the_arm(
    said: &mut Said,
    told: RuledOut,
    arm: Whose,
    called: &[Reported],
    spelling: &Rc<Spelling>,
) {
    match (arm, called) {
        (Whose::Around { excuses: false } | Whose::RightSide { .. }, _) => {}
        _ if told.under_one => {}
        (Whose::Own, []) | (Whose::Around { excuses: true }, _) => left_out(said, told),
        (Whose::Own, called) => {
            let called = called
                .iter()
                .map(|part| Code(part.spelled(spelling)).to_string())
                .collect::<Vec<_>>();
            said.stating(format_args!(
                "name {} with a `let` in place of the match",
                series(&called, "and")
            ));
        }
    }
}

/// What a report on an error adds of the `arms` around it, innermost first and a fact each: why one is never taken ([`dead_arm_note`]), and which alternative the body of one was typed under, with, beside the first of those alone, that a body is typed under each.
pub fn arms_note(said: &mut Said, arms: &[EnclosingArm], spelling: &Rc<Spelling>) {
    let mut explained = false;
    for arm in arms {
        match arm {
            EnclosingArm::Dead(told, dead) => dead_arm_note(said, *told, dead, spelling),
            EnclosingArm::Alternative(written) => {
                said.stating(format_args!("under the alternative `{written}`"));
                if !explained {
                    said.stating(
                        "an arm's body is typed for each alternative apart from the others",
                    );
                    explained = true;
                }
            }
            EnclosingArm::AlternativeAt(_) if explained => {}
            EnclosingArm::AlternativeAt(_) => {
                said.stating("an arm's body is typed for each alternative apart from the others");
                explained = true;
            }
        }
    }
}

/// `count` of what `noun` names, the noun in the number the count takes.
fn counted(count: usize, noun: &str) -> String {
    match count {
        1 => format!("1 {noun}"),
        count => format!("{count} {noun}s"),
    }
}

/// The piece of a declaration a refused path leaves from, `site_type` its type or the index itself, as the line that says so names it.
fn declared_part(part: &DeclaredPart, site_type: &str) -> String {
    match part {
        DeclaredPart::Payload {
            constructor,
            member: MemberLabel::Written(label),
        } => format!("the payload `{label}` of `{constructor}`, a `{site_type}`"),
        DeclaredPart::Payload {
            constructor,
            member: MemberLabel::Place(place),
        } => format!(
            "the {} payload of `{constructor}`, a `{site_type}`",
            ordinal(*place)
        ),
        DeclaredPart::Field(MemberLabel::Written(label)) => {
            format!("its field `{label}`, a `{site_type}`")
        }
        DeclaredPart::Field(MemberLabel::Place(place)) => {
            format!("its {} field, a `{site_type}`", ordinal(*place))
        }
        DeclaredPart::Target { constructor } => {
            format!("the index `{site_type}`, which `{constructor}` targets")
        }
        DeclaredPart::Whole => "its own declaration".to_string(),
    }
}

/// What one goal's report says, under its own rename map (see [`GoalReport::rename_map`]) — the batch-wide one the caller installed is replaced, not extended, since every name this report shows is in the narrower map by construction.
///
/// **What is said is the answer to what a goal asks.** A goal asks what goes where it stands, so the line is the type expected there, or, where the compiler worked out what stands there, what it inferred; a term too wide for a line is said as a fact beneath a line that says only which of the two it is. The facts are the scope, what the search for a bound said, the equations the goal is held to, and the candidates that fit.
pub fn goal_said(report: &GoalReport, spelling: &Rc<Spelling>) -> Said {
    // A report's terms render within the width a line is written within — the pipeline is pure and stays terminal-blind, so the target is a constant — and a broken term's continuation lines indent under the clause that holds it rather than restarting at its margin.

    let spelling = Rc::new(
        spelling
            .as_ref()
            .clone()
            .with_pretty_names(report.rename_map(spelling)),
    );
    let clause = |term: &Lowered| {
        term.spelled(&spelling)
            .within(MAX_LINE_WIDTH)
            .to_string()
            .replace('\n', "\n  ")
    };
    let goal = clause(report.goal.written());
    let solution = report
        .solution
        .as_ref()
        .map(|solution| clause(solution.written()));
    let narrow = |term: &String| !term.contains('\n');

    // Each of the two is said in the line where it fits one, and as a fact where it does not.
    let (mut said, typed, solved) = match &solution {
        Some(solution) if narrow(solution) => {
            (Said::line(format!("`{solution}` inferred")), true, false)
        }
        Some(_) => (Said::line("a term is inferred"), true, true),
        None if narrow(&goal) => (Said::line(format!("`{goal}` expected")), false, false),
        None => (Said::line("a term is expected"), true, false),
    };
    for (name, type_) in &report.scope {
        // A binder no source spells is `_`, unless a term shown beside it mentions it, which the printer names there: its own line then takes that name, so the two read as one binder.
        let unnameable = unnameable_binder(name.held()).filter(|binder| !report.mentions(binder));
        let shown = match unnameable {
            Some(_) => "_".to_string(),
            None => clause(name.written()),
        };
        said.stating(format_args!("{shown} : {}", clause(type_.written())));
    }
    if typed {
        said.stating(format_args!("? : {goal}"));
    }
    match &report.answer {
        Some(Answer::Follows(facts)) => follows(&mut said, facts, &spelling),
        Some(Answer::Refused(refusal)) => refused(&mut said, refusal, &spelling),
        None => {}
    }
    if let (true, Some(solution)) = (solved, &solution) {
        said.stating(format_args!("? = {solution}"));
    }
    for (this, that) in &report.obligations {
        said.stating(format_args!(
            "? such that {} \u{2261} {}",
            clause(this.written()),
            clause(that.written())
        ));
    }
    for candidate in &report.candidates {
        said.stating(format_args!("? \u{2248} {}", clause(candidate)));
    }
    if report.ran_out {
        said.stating(REPORT_RAN_OUT);
    }

    said
}

/// The binder of a goal-scope line where it is unnameable — a hintless local no written expression can reference, whose line spells `_` the way source does where no other term the report shows mentions it.
fn unnameable_binder(name: &Term) -> Option<&Free> {
    match &**name {
        Subterm::Var(var) => var.as_free().filter(|free| !free.nameable()),
        _ => None,
    }
}

/// How a diagnostic names a declaring module. The root qualifier is the entry module — a legitimate value, not a missing one.
fn declaring_module(module: &Qualifier) -> String {
    match module.is_root() {
        true => "the entry module".to_string(),
        false => format!("the module `{}`", module.join()),
    }
}

/// What a diagnostic calls a witness key: a head when it has one parameter, a key when it has several.
fn key_noun(key: &WitnessKey) -> &'static str {
    match key.heads().len() {
        1 => "head",
        _ => "key",
    }
}

/// What the procedure that proves a bound from the facts in scope says beside a bound it refused, one line per clause under the bound's own: the facts it read, those it could not, and what its search concluded. A refusal that read nothing and searched nothing says nothing, so a bound the procedure reads nothing in reports as it would with no procedure.
fn refused(said: &mut Said, refusal: &Refusal, spelling: &Rc<Spelling>) {
    if refusal.is_silent() {
        return;
    }
    // Two values are shown to be one member by member, and what follows is about the member not shown.
    if let Some(member) = refusal.member() {
        member_said(said, member, spelling);
    }
    // A conjunction is proved conjunct by conjunct, and what follows is about the one not proved.
    if let Some(conjunct) = refusal.conjunct() {
        said.stating(format_args!(
            "its conjunct `{}` is not proved",
            conjunct.spelled(spelling)
        ));
    }
    // A claim proved by cases is refused in one, and what follows is about that one.
    if let Some(case) = refusal.case() {
        case_said(said, case, spelling);
    }
    if !refusal.considered().is_empty() {
        // A counterexample no program is known to take says what the search found, and nothing of the facts themselves.
        let heading = match refusal.conclusion() {
            Conclusion::Counterexample(_)
            | Conclusion::Undecided
            | Conclusion::Unvalued
            | Conclusion::Equal(_)
                if refusal.absurd() && !refusal.confirmed() =>
            {
                "the search finds no contradiction among the facts in scope:"
            }
            Conclusion::Counterexample(_) | Conclusion::Undecided | Conclusion::Unsearched
                if refusal.absurd() =>
            {
                "the facts in scope do not refute each other:"
            }
            Conclusion::Counterexample(_) | Conclusion::Undecided | Conclusion::Unvalued
                if !refusal.confirmed() =>
            {
                "the search finds no proof from the facts in scope:"
            }
            Conclusion::Equal(_) => "the search finds no proof from the facts in scope:",
            Conclusion::Exhausted | Conclusion::OutOfCases(_) | Conclusion::Unfinished => {
                "the facts in scope the search ran over:"
            }
            Conclusion::Unwritten | Conclusion::Rejected(_) | Conclusion::Recursive(_) => {
                "it follows from the facts in scope:"
            }
            Conclusion::Unsearched
            | Conclusion::Counterexample(_)
            | Conclusion::Undecided
            | Conclusion::Unvalued
            | Conclusion::Lawless(_) => "it does not follow from the facts in scope:",
        };
        // One fact: the heading, and each fact it heads on a line beneath it.
        facts_said(said, heading, refusal.considered(), spelling);
    }
    for (from, statement) in refusal.unread() {
        said.stating(format_args!(
            "not read: {}",
            fact_said(from, statement, spelling)
        ));
    }
    if let Some(uncomputed) = refusal.uncomputed() {
        said.stating(match uncomputed_named(uncomputed, spelling).as_slice() {
            [guard] => format!("not read: a guard, {guard}, which takes too long to compute"),
            guards => format!(
                "not read, since one or more take too long to compute: the guards {}",
                series(guards, "and")
            ),
        });
        uncomputed.refusal.say_spent(said);
    }
    if !refusal.calls().is_empty() {
        said.stating(match refusal.calls().len() {
            1 => "a call here takes too long to compute, so nothing is read of it",
            _ => "calls here take too long to compute, so nothing is read of them",
        });
        for (call, _) in refusal.calls() {
            said.stating(format_args!("the call: {}", Code(call.spelled(spelling))));
        }
        // Of one not seen to end no budget is told, since none is what it lacked.
        let spent = refusal.calls().iter().find_map(|(_, spent)| spent.as_ref());
        if refusal.uncomputed().is_none()
            && let Some(spent) = spent
        {
            spent.say_spent(said);
        }
    }
    match refusal.conclusion() {
        Conclusion::Counterexample(assignment) if !assignment.is_empty() => {
            let values = assignment
                .iter()
                .map(|(atom, value)| {
                    format!("`{} = {}`", atom.spelled(spelling), value.spelled(spelling))
                })
                .collect::<Vec<_>>();
            let found = match (refusal.absurd(), refusal.confirmed()) {
                (true, true) => "they all hold at",
                (false, true) => "it fails at",
                (true, false) => "the search finds them all holding at",
                (false, false) => "the search finds it failing at",
            };
            match values.as_slice() {
                [value] => said.stating(format_args!("{found} {value}")),
                values => listed(said, &format!("{found}:"), values),
            }
            if !refusal.taken() {
                said.stating("each atom is read as a number of its own");
            }
        }
        Conclusion::OutOfCases(cap) => said.stating(format_args!(
            "the search for a proof ran out of its bound of {cap} cases"
        )),
        Conclusion::Unfinished => {
            said.stating("the search for a proof ran out of its budget");
        }
        Conclusion::Unwritten => {
            said.stating("the lemmas a proof would use are not in scope here");
        }
        Conclusion::Rejected(checked) => {
            unchecked_said(said, checked, refusal, spelling);
        }
        Conclusion::Recursive(call) => {
            said.stating("two tests here read a call of a function still being defined");
            said.stating(format_args!("it is `{}`", call.spelled(spelling)));
            said.stating("the compiler puts two such tests together only for a parameter");
            said.stating("hand the call to a function, and test its parameter there");
        }
        Conclusion::Lawless(wanted) => {
            lawless_said(said, wanted, spelling);
        }
        Conclusion::Equal(equal) => {
            let [this, that] = equal.calls.each_ref().map(|call| call.spelled(spelling));
            let [prove, cong] = equal.law.each_ref().map(|name| name.spelled(spelling));
            said.stating(format_args!(
                "`{this}` and `{that}` are equal by a law of their arguments"
            ));
            said.stating("the search applies no law inside a call");
            said.stating("it reads each call as a number of its own");
            said.stating(format_args!(
                "prove them equal above the call: `{cong}` over `{prove}()`"
            ));
            said.stating("the search then reads that proof as a fact");
        }
        // A product of unknowns is an unknown of its own to the search, so it may find no proof and no values that break the bound: what it says is that it could not decide. The heading over the facts it read says the first of that already. A search that read no atom at all found nothing to say, and says nothing past the headline.
        Conclusion::Undecided => {
            if refusal.considered().is_empty() && refusal.case().is_none() {
                said.stating("the search finds no proof, and no values under which it fails");
            }
            said.stating("it reads a product of unknowns as an unknown of its own");
        }
        Conclusion::Unsearched
        | Conclusion::Exhausted
        | Conclusion::Counterexample(_)
        | Conclusion::Unvalued => {}
    }
    if let Some(rows) = refusal.capped().rows
        && matches!(
            refusal.conclusion(),
            Conclusion::Exhausted | Conclusion::Lawless(_)
        )
    {
        said.stating(format_args!(
            "the search for a proof ran out of its bound of {rows} derived rows"
        ));
    }
    // Beside values a program takes there is nothing a division's facts could change.
    if let Some(left) = &refusal.capped().division
        && !refusal.taken()
        && matches!(
            refusal.conclusion(),
            Conclusion::Exhausted
                | Conclusion::Counterexample(_)
                | Conclusion::Undecided
                | Conclusion::Lawless(_)
        )
    {
        let operation = left.operation.spelled(spelling);
        match left.joined {
            true => {
                said.stating(format_args!(
                    "the search for a proof ran out of its bound of {} divisions",
                    left.bound
                ));
                said.stating(format_args!("it left `{operation}` unread"));
            }
            false => {
                said.stating(format_args!(
                    "not read, past a bound of {} divisions: what `{operation}` states",
                    left.bound
                ));
            }
        }
        said.stating(format_args!(
            "`let split = {};` states its facts",
            left.facts.spelled(spelling)
        ));
    }
    for call in refusal.unsaid() {
        said.stating(format_args!(
            "the search applies no law to `{}` by itself",
            call.spelled(spelling)
        ));
    }
    if !refusal.unsaid().is_empty() {
        said.stating("a proof of what it comes to, held by a `let`, is read as a fact");
    }
    // Beside values that settle the bound there is nothing another asking could change.
    if let Some(Again::RanOut(allowance)) = refusal.again()
        && !refusal.confirmed()
    {
        said.stating("the search was run again with what is tested around the bound");
        said.stating(format_args!("that one ran out of its {allowance} units"));
    }
    if let Some(ran_out) = refusal.cases_ran_out()
        && !refusal.confirmed()
    {
        said.stating("the search was run again with the claim taken by cases");
        said.stating(match ran_out {
            RanOutOf::Units(allowance) => format!("that one ran out of its {allowance} units"),
            RanOutOf::Cases(cap) => format!("that one ran out of its bound of {cap} cases"),
        });
    }
    if let Some(checked) = refusal.unchecked()
        && !matches!(refusal.conclusion(), Conclusion::Rejected(_))
    {
        unchecked_said(said, checked, refusal, spelling);
    }
    if let Some(stopped) = refusal.stopped() {
        stopped_stated(said, stopped, spelling);
    }
}

/// What a report says of an equation at a type whose `==` has no laws, `wanted` being the laws.
fn lawless_said(said: &mut Said, wanted: &Reported, spelling: &Rc<Spelling>) {
    said.stating("`==` proves an equation only by its laws");
    said.stating("no witness of those laws resolves here");
    said.stating(format_args!("wanted: `{}`", wanted.spelled(spelling)));
}

/// What a report says of the member two values are not shown to be one in: that the two are one where their members are, which member it is, each it stands in ahead of it, and the equation not proved, or the member its type names, where no equation is between the two. The laws that would prove the whole are told first, where the type's `==` has none.
fn member_said(said: &mut Said, member: &UnshownMember, spelling: &Rc<Spelling>) {
    if let Some(wanted) = &member.laws {
        lawless_said(said, wanted, spelling);
    }
    for (depth, called) in member.path.iter().enumerate() {
        let noun = match called.is_payload {
            true => "payload",
            false => "field",
        };
        let whose = match depth {
            0 => "the",
            _ => "its",
        };
        if depth == 0 {
            said.stating(format_args!(
                "the two are equal where their {noun}s are, and one is not shown so"
            ));
        }
        said.stating(match &called.name {
            Some(name) => format!("{whose} {noun}: {}", Code(name)),
            None => format!("{whose} {noun}: the {}", ordinal(called.place)),
        });
    }
    match &member.wanted {
        MemberWanted::Equation(equation) => {
            said.stating(format_args!("not proved: `{}`", equation.spelled(spelling)))
        }
        MemberWanted::NoEquation(named) => {
            let named = match &named.name {
                Some(name) => Code(name).to_string(),
                None => format!("the {}", ordinal(named.place)),
            };
            said.stating(format_args!(
                "its type names {named}, which does not compute to one value in both"
            ));
            said.stating("so the two are of two types, and no equation is between them");
        }
    }
}

/// What a report says of the case a claim is not shown in: the case, by each value it was taken apart at, what the claim asks for there, and, where it turns next on a call that a recursion came to, that it is not opened.
fn case_said(said: &mut Said, case: &Case, spelling: &Rc<Spelling>) {
    let Case {
        apart,
        follows,
        asks,
        fails,
        beyond,
    } = case;
    if let Some([shown, given]) = follows {
        said.stating(format_args!(
            "it is not shown that `{}` follows from `{}`",
            shown.spelled(spelling),
            given.spelled(spelling)
        ));
    }
    for (place, (value, stands)) in apart.iter().enumerate() {
        let opening = match (place, follows) {
            (0, None) => "it is not shown where",
            (0, Some(_)) => "where",
            _ => "and",
        };
        let stands = match stands {
            Stands::Is(is) => format!("`{}`", is.spelled(spelling)),
            Stands::NoneOf(keys) => {
                format!(
                    "none of {}",
                    codes(keys.iter().map(|key| key.spelled(spelling)))
                )
            }
        };
        said.stating(format_args!(
            "{opening} `{}` is {stands}",
            value.spelled(spelling)
        ));
    }
    match asks {
        _ if apart.is_empty() => {}
        _ if *fails => {
            said.stating("there it computes to `false`");
        }
        Some(asks) => {
            said.stating(format_args!(
                "there it asks for `{}`",
                asks.spelled(spelling)
            ));
        }
        None => {}
    }
    if let Some(beyond) = beyond {
        said.stating(format_args!(
            "it turns on `{}` next, which the search opens no further",
            beyond.spelled(spelling)
        ));
        said.stating("it may take a recursion, which the search never writes");
    }
}

/// What a report says of a proof the search wrote and its check refused, `checked` being what the check said: one fact, its own facts beneath its tag. Where a call it was asked over is opened by no name the search can give, that is why, and its reader has a way round.
fn unchecked_said(said: &mut Said, checked: &Said, refusal: &Refusal, spelling: &Rc<Spelling>) {
    if let Some([call, at]) = refusal.unopened() {
        said.stating("a call here can be opened at a name and not at an expression");
        said.stating(format_args!("the call: `{}`", call.spelled(spelling)));
        said.stating(format_args!(
            "take `{}` as a parameter of a function of its own",
            at.spelled(spelling)
        ));
        return;
    }
    said.stating("a proof was found and did not check");
    said.stating(checked);
    said.stating(DEFECT_LINE);
}

/// What a report says beside a bound that holds: the facts in scope it follows from, under the heading a refusal that wrote a proof gives them. A bound that holds by reduction alone, with no fact in scope, says nothing beside the fit that proves it.
fn follows(said: &mut Said, facts: &[(Origin, Reported)], spelling: &Rc<Spelling>) {
    if !facts.is_empty() {
        facts_said(said, "it follows from the facts in scope:", facts, spelling);
    }
}

/// One fact: `heading`, and each line `facts` are told on beneath it ([`fact_lines`]).
fn facts_said(
    said: &mut Said,
    heading: &str,
    facts: &[(Origin, Reported)],
    spelling: &Rc<Spelling>,
) {
    listed(said, heading, &fact_lines(facts, spelling));
}

/// One fact: `heading`, and each of `lines` on a line of its own beneath it.
fn listed(said: &mut Said, heading: &str, lines: &[String]) {
    said.stating(heading);
    for line in lines {
        said.text(format_args!("\n  {line}"));
    }
}

/// The lines `facts` are told on: one for each, but for a fact another tells ([`told_by_another`]) and for the keys passed of one value, which are told together where the first of them stands, an outer dispatch's ahead of a nested one's and each in the order of its rows ([`keys_said`]).
fn fact_lines(facts: &[(Origin, Reported)], spelling: &Rc<Spelling>) -> Vec<String> {
    let mut lines = Vec::new();
    let mut told: Vec<&Reported> = Vec::new();
    for (from, statement) in facts {
        if told_by_another(from, statement, facts, spelling) {
            continue;
        }
        let Origin::Key { subject, .. } = from else {
            lines.push(fact_said(from, statement, spelling));
            continue;
        };
        if told.contains(&subject) {
            continue;
        }
        told.push(subject);
        let mut keys = facts
            .iter()
            .filter_map(|(from, _)| match from {
                Origin::Key {
                    subject: of,
                    key,
                    place,
                    ..
                } if of == subject => Some((*place, key)),
                _ => None,
            })
            .collect::<Vec<_>>();
        keys.sort_by_key(|(place, _)| *place);
        keys.dedup();
        lines.extend(keys_said(
            subject,
            keys.into_iter().map(|(_, key)| key),
            spelling,
        ));
    }

    lines
}

/// The keys passed of the value `subject`, each by its literal, or by the case it makes of the named value the tested one is part of: one line, that it is none of them, and a line for each, the arm not taken, where nothing its reader named holds the value.
fn keys_said<'k>(
    subject: &Reported,
    keys: impl IntoIterator<Item = &'k Valued>,
    spelling: &Rc<Spelling>,
) -> Vec<String> {
    let keys = keys.into_iter().map(|key| key.spelled(spelling));
    match subject.held().mentions().locals().all(Free::nameable) {
        true => vec![format!(
            "{} is none of {}",
            Code(subject.spelled(spelling)),
            codes(keys)
        )],
        false => keys
            .map(|key| format!("an arm not taken, {}", Code(key)))
            .collect(),
    }
}

/// Whether another of `facts` tells `statement` and names it better. What a value taken apart states is told both by the local that holds it and by the value's field: by the local, and by the field where the local has no name. The two are told apart as they are held, the one stated over the names the value was taken apart into and the other over the value, and are one as they are read.
fn told_by_another(
    from: &Origin,
    statement: &Reported,
    facts: &[(Origin, Reported)],
    spelling: &Rc<Spelling>,
) -> bool {
    let names_it_better = |other: &Origin| match from {
        Origin::Field(..) => matches!(other, Origin::Hypothesis(Some(_))),
        Origin::Hypothesis(None) => matches!(other, Origin::Field(Some(_), _)),
        _ => false,
    };
    let mut others = facts
        .iter()
        .filter(|(other, _)| names_it_better(other))
        .peekable();
    if others.peek().is_none() {
        return false;
    }
    let read = statement.spelled(spelling).to_string();

    others.any(|(_, stated)| stated.spelled(spelling).to_string() == read)
}

/// A fact as a report names it: where it came from, and what it states. A guard that states itself — the fact is the guard as written, or the comparison it is written as — is named once.
fn fact_said(from: &Origin, statement: &Reported, spelling: &Rc<Spelling>) -> String {
    let origin = match from {
        Origin::Hypothesis(Some(name)) => format!("a hypothesis, `{}`", name.spelled(spelling)),
        Origin::Hypothesis(None) => "a hypothesis".to_string(),
        Origin::Field(Some(name), label) => {
            format!("a proof field, `{}.{label}`", name.spelled(spelling))
        }
        Origin::Field(None, label) => format!("a proof field, `{label}`"),
        Origin::Guard {
            written,
            case: true,
            ..
        } => format!("a guard, `{}`", written.spelled(spelling)),
        Origin::Guard {
            written,
            case: false,
            ..
        } => format!("a guard that failed, `{}`", written.spelled(spelling)),
        Origin::Key { subject, key, .. } => {
            return keys_said(subject, [key], spelling).concat();
        }
        Origin::Law(name) => format!("a law, `{}`", spelling.symbol(name)),
        Origin::Certified
        | Origin::Repeated
        | Origin::Natural
        | Origin::Definition
        | Origin::Product(..)
        | Origin::Negated
        | Origin::Rounding
        | Origin::Disjunct => String::new(),
    };
    match from {
        // A fact that is the guard as written, as a disequality is kept, is the guard, and so is the reduct of a guard written as a comparison: `guests > 0` is the fact `1 <= guests`, and its line names the guard once. A guard written as anything else, `p.0` or `small(k)`, is listed beside the comparison it reduces to, which it does not show.
        Origin::Guard {
            written, reduct, ..
        } if written.held() == statement.held()
            || reduct.held() == statement.held() && written_as_comparison(written, spelling) =>
        {
            origin
        }
        _ => format!("{origin}: `{}`", statement.spelled(spelling)),
    }
}

/// Whether a guard is written as a comparison: whether the operator a reader reads at its head is one ([`written_operator`]).
fn written_as_comparison(guard: &Reported, spelling: &Spelling) -> bool {
    written_operator(guard.written(), spelling).is_some_and(|op| {
        matches!(
            op,
            InfixOp::Eql | InfixOp::Neq | InfixOp::Lt | InfixOp::Gt | InfixOp::Le | InfixOp::Ge
        )
    })
}

fn spelled_mention(name: &Mention, spelling: &Spelling) -> String {
    match name {
        Mention::Declaration(declaration) => spelling.symbol(declaration),
        Mention::Local(local) => spelling.label(local),
    }
}

impl Unread {
    /// What was given and what was wanted of it, and why the member, named `binder` where it has a name, is not read off the one.
    fn say(&self, f: &mut Said, binder: Option<&str>, spelling: &Rc<Spelling>) {
        let member = binder.unwrap_or("?");
        let given = Code(self.given.spelled(spelling)).to_string();
        let applied = self
            .applied
            .iter()
            .map(|argument| argument.spelled(spelling).to_string())
            .collect::<Vec<_>>()
            .join(", ");
        f.stating(format_args!("given: {given}"));
        f.stating(format_args!("wanted: `{member}({applied})`"));
        match &self.unfit {
            Unfit::Short(0) => f.stating(format_args!(
                "{given} is applied to nothing, so it gives no `{member}`"
            )),
            Unfit::Short(count) => f.stating(format_args!(
                "{given} is applied to {}, and `{member}` takes {}",
                counted(*count, "argument"),
                self.applied.len()
            )),
            Unfit::Argument { argument, domain } => f.stating(format_args!(
                "{given} is applied to {}, and `{member}` takes {}",
                Code(argument.spelled(spelling)),
                Code(domain.spelled(spelling))
            )),
        }
        if let Some(concept) = &self.concept {
            f.stating(format_args!(
                "a witness of `{}` is wanted at `{member}`",
                spelling.symbol(concept)
            ));
        }
    }
}

/// The way out of a hidden field nothing filled: the entry a literal of `name` writes it by, the field's `label` where the report has it.
fn written_hidden(name: &str, label: Option<&str>) -> String {
    match label {
        Some(label) => format!("write it explicitly, `{name} {{ @{label} = ... }}`"),
        None => "write it explicitly under its name, after `@`".to_string(),
    }
}

/// What a record's entries are called: a structure's are its fields, and a concept's its methods, as the reference names them.
fn member_noun(keyword: RecordKeyword) -> &'static str {
    match keyword {
        RecordKeyword::Struct => "field",
        RecordKeyword::Concept => "method",
    }
}

/// `written`, a type whose shape a refusal read, as the refusal states it: as written, and `` , which reduces to `X` `` where the head it read, `reduced`, is a former spelled otherwise. A head stuck on what a definition computes is that definition's body, which nobody wrote, and says nothing the type as written does not.
fn reducing(written: &Reported, reduced: &Reported, spelling: &Rc<Spelling>) -> String {
    match reduct_said(written, reduced, spelling) {
        Some(read) => format!(
            "{}, which reduces to {}",
            Code(written.spelled(spelling)),
            Code(&read)
        ),
        None => Code(written.spelled(spelling)).to_string(),
    }
}

/// `reduced`, the head a refusal read of `written`, spelled where it says something `written` does not: where it is a former, spelled otherwise.
fn reduct_said(written: &Reported, reduced: &Reported, spelling: &Rc<Spelling>) -> Option<String> {
    let read = reduced.spelled(spelling).to_string();
    (readable(reduced.held()) && read != written.spelled(spelling).to_string()).then_some(read)
}

/// Whether `type_`, a reduct, is headed by what a reader writes — a former, a sort, an intrinsic type, a tuple or a function type — rather than stuck on a variable or a match: a reduct a report may show in place of the type it reduces from.
fn readable(type_: &Term) -> bool {
    matches!(
        &**type_,
        Subterm::InductType(_)
            | Subterm::StructType(_)
            | Subterm::TupleType(_)
            | Subterm::FuncType(_)
            | Subterm::Sort(_)
            | Subterm::Intrinsic(_)
    )
}

/// A declaration a refusal says is reached, as a reader finds it: a definition by its name, and a witness, which has none, by the concept it witnesses and the key it is declared at.
fn reached(declaration: &Global, spelling: &Rc<Spelling>) -> String {
    match declaration {
        Global::Witness(witness) => match witness.spelled() {
            Some((concept, key)) => format!(
                "the witness of `{}` for {} `{}`",
                spelling.symbol(&concept),
                key_noun(&key),
                key.spelled(spelling)
            ),
            None => "a witness".to_string(),
        },
        Global::Authored(_) => format!("`{}`", spelling.symbol(declaration)),
    }
}

/// What a refusal says of the definition nothing unfolds that its judgment stopped at, a circuit's calls standing in its notes ([`undescended_notes`]).
fn stopped_stated(f: &mut Said, stopped: &Stopped, spelling: &Rc<Spelling>) {
    let definition = reached(&stopped.definition, spelling);
    let named = match &stopped.through {
        Some(through) => format!("{} reaches {definition}, which", reached(through, spelling)),
        None => definition,
    };
    match &stopped.held {
        Held::Loop(undescended) => {
            f.stating(format_args!(
                "{named} is not shown to end, so nothing unfolds it"
            ));
            if let Some(undescended) = undescended {
                undescended_stated(f, undescended);
            }
        }
        Held::Goal => f.stating(format_args!(
            "{named} holds a goal, and nothing unfolds it until that is filled"
        )),
    }
}

/// What a refusal says of a recursion that does not descend, the calls it names standing in its notes ([`undescended_notes`]).
fn undescended_stated(f: &mut Said, undescended: &Undescended) {
    match undescended {
        Undescended::Circuit(circuit) => {
            f.stating(round_said(circuit));
            if loses_a_proof(circuit) {
                f.stating("a proof is smaller only as a case hands it out");
                f.stating("the constructor must write its type as a declared proposition");
            }
            if hands_a_match(circuit) {
                f.stating("a value a `match` chooses has no known size");
                f.stating("write the call in each arm of that `match`");
            }
        }
        Undescended::Outgrown => {
            f.stating("its calls compose to more call paths than the check follows");
        }
        Undescended::Ungraded(_) => {
            f.stating("the check could not read what the calls below hand on");
        }
    }
}

/// Whether going round `circuit` hands back, with no known size, a proof a recursion may descend on.
fn loses_a_proof(circuit: &Circuit) -> bool {
    let params = circuit
        .calls
        .first()
        .map(|call| call.caller.params.as_slice())
        .unwrap_or_default();

    written_columns(circuit.round.columns(), params).any(|column| {
        params.get(column).is_some_and(|param| param.proof)
            && circuit.round.claimed().all(|(_, at, _)| at != column)
    })
}

/// Whether a call of `circuit` hands a parameter its reader writes what a `match` nothing decides answers.
fn hands_a_match(circuit: &Circuit) -> bool {
    circuit.calls.iter().any(|call| {
        written_columns(call.matrix.columns(), &call.callee.params)
            .any(|column| call.chosen.contains(&column))
    })
}

/// What going round `circuit` once hands each parameter of the part it starts at back, against that parameter alone: that one comes back smaller than another says nothing of whether the recursion ends, and the note at each call says it.
fn round_said(circuit: &Circuit) -> String {
    let params = circuit
        .calls
        .first()
        .map(|call| call.caller.params.as_slice())
        .unwrap_or_default();
    let back = written_columns(circuit.round.columns(), params)
        .enumerate()
        .map(|(listed, column)| {
            let graded = match circuit.round.entry(column, column) {
                Size::Same => format!("at most {}", param(params, column)),
                Size::Unknown => "of no known size".to_string(),
                Size::Less => {
                    unreachable!("a circuit hands no parameter back smaller than itself")
                }
            };
            match listed {
                0 => format!("{} comes back {graded}", param(params, column)),
                _ => format!("{} {graded}", param(params, column)),
            }
        })
        .collect::<Vec<_>>();
    match back.is_empty() {
        true => "the calls below go round with no argument to come back smaller".to_string(),
        false => format!(
            "around the calls below no argument comes back smaller: {}",
            series(&back, "and")
        ),
    }
}

/// Each call of a recursion that does not descend a refusal names, at its place, with what it hands on, in the order the circuit goes round: none where the closure outgrew its bound.
pub fn undescended_notes(undescended: &Undescended) -> Vec<(Option<Extent>, String)> {
    match undescended {
        Undescended::Circuit(Circuit { calls, .. }) | Undescended::Ungraded(calls) => calls
            .iter()
            .map(|call| (call.at, call_said(call)))
            .collect(),
        Undescended::Outgrown => Vec::new(),
    }
}

/// What a call of a circuit hands each parameter of its callee, as its matrix grades it, or that the check could not read it where the matrix is graded over other than the parts' parameters: named by its caller and its callee where both are members a name was written for, at their leading lambdas, and as the call its note stands at otherwise, which is what the reader wrote.
fn call_said(call: &CircuitCall) -> String {
    let graded = call.matrix.rows() == call.caller.params.len()
        && call.matrix.columns() == call.callee.params.len();
    let handed = graded.then(|| {
        let handed = written_columns(call.matrix.columns(), &call.callee.params)
            .map(|column| {
                let handed = match call.chosen.contains(&column) {
                    true => "of a size a `match` chooses".to_string(),
                    false => graded_against(&call.matrix, column, &call.caller.params),
                };
                format!("{} {handed}", param(&call.callee.params, column))
            })
            .collect::<Vec<_>>();
        (!handed.is_empty()).then(|| series(&handed, "and"))
    });
    match (named(&call.caller), named(&call.callee), handed) {
        (Some(caller), Some(callee), Some(Some(handed))) => {
            format!("`{caller}` calls `{callee}` here, {handed}")
        }
        (Some(caller), Some(callee), Some(None)) => format!("`{caller}` calls `{callee}` here"),
        (Some(caller), Some(callee), None) => {
            format!("the check could not read what `{caller}` hands `{callee}` here")
        }
        (_, _, Some(Some(handed))) => format!("this call hands {handed}"),
        (_, _, Some(None)) => "this call hands no argument".to_string(),
        (_, _, None) => "the check could not read what this call hands".to_string(),
    }
}

/// The columns of `columns` a call writes, of a part over `params`: a hidden parameter's is filled where its reader writes nothing, and is left out of what a report lists.
fn written_columns(columns: usize, params: &[CircuitParam]) -> impl Iterator<Item = usize> + '_ {
    (0..columns).filter(|column| params.get(*column).is_none_or(|param| !param.hidden))
}

/// What `matrix` hands its callee's parameter `column`, against the parameters `params` it is graded over: smaller than one, at most one, or of no known size, the strongest it claims and the first parameter among those it claims as much of.
fn graded_against(matrix: &CallMatrix, column: usize, params: &[CircuitParam]) -> String {
    let strongest = matrix.claimed().filter(|(_, at, _)| *at == column).fold(
        None,
        |strongest, (row, _, size)| match strongest {
            Some((_, kept)) if kept >= size => strongest,
            _ => Some((row, size)),
        },
    );
    match strongest {
        Some((row, Size::Less)) => format!("smaller than {}", param(params, row)),
        Some((row, Size::Same)) => format!("at most {}", param(params, row)),
        Some((_, Size::Unknown)) | None => "of no known size".to_string(),
    }
}

/// A parameter of a part a circuit names, by its name, or by its place where it was written with none.
fn param(params: &[CircuitParam], index: usize) -> String {
    match params.get(index).and_then(|param| param.name.as_ref()) {
        Some(name) => format!("`{name}`"),
        _ => format!("the {} parameter", ordinal(index)),
    }
}

/// The name a part of a circuit is written under: its member's, where the part is the member at its leading lambdas and a name was written for it.
fn named(part: &CircuitPart) -> Option<&str> {
    match part.path.as_slice() {
        [] => part.member.as_deref(),
        _ => None,
    }
}

/// What a report says of a witness's hidden parameter where it would say how to write one: nothing can, since a witness is never called and its parameters are filled from the goal it answers.
fn witness_never_called(said: &mut Said) {
    said.stating("a witness is never called");
    said.stating("its parameters are filled from the goal it is resolved for");
}

/// What a pattern of `shape` takes apart, as a report on a column whose patterns disagree says it.
fn shape_said(shape: &PatternShape) -> String {
    match shape {
        PatternShape::Tuple(fields) => format!("a tuple of {}", counted(*fields, "field")),
        PatternShape::Structure(head) => format!("a `{head}`"),
        PatternShape::Constructor => "a value by its constructor".to_string(),
        PatternShape::Truth => "a truth value".to_string(),
        PatternShape::Number => "a number".to_string(),
        PatternShape::Text => "a string".to_string(),
        PatternShape::List => "a list".to_string(),
        PatternShape::Bytes => "a byte string".to_string(),
    }
}

/// A one-based position as an English ordinal, for naming which slot of a call a goal belongs to.
pub fn ordinal(index: usize) -> String {
    let position = index + 1;
    let suffix = match (position % 10, position % 100) {
        (_, 11..=13) => "th",
        (1, _) => "st",
        (2, _) => "nd",
        (3, _) => "rd",
        _ => "th",
    };
    format!("{position}{suffix}")
}

/// How a witness goal names the slot it fills: its position among the head's `use` slots.
///
/// A position rather than a name, because a `use` parameter *has* no name — `def`, `let` and `satisfy` sugar each declare one anonymously, so a name would read `_` for every premise of user-written code. Only the generated method wrappers write `use w`, and `w` is an implementation detail appearing in no program.
fn premise_label(index: usize) -> String {
    format!("its {} `use` premise", ordinal(index))
}

/// What a witness slot is to `callee`, as a report says it where its reader stands: `its 2nd 'use' premise`, the superclass a record literal left out by its concept, a derived payload with the premise its witness's telescope lacks.
fn role_said(role: &WitnessRole, callee: &Callee, spelling: &Rc<Spelling>) -> String {
    match role {
        WitnessRole::Premise(position) => premise_label(*position),
        // The goal stands at the argument, which is what a reader wrote: the premise is in the callee's type, which a computed one keeps out of sight.
        WitnessRole::Argument(_) => "this argument".to_string(),
        WitnessRole::Superclass(concept) => {
            format!("its `{}` superclass", spelling.symbol(concept))
        }
        WitnessRole::Implementation(field) => format!("its `{}` implementation", field.as_str()),
        WitnessRole::Payload {
            label,
            ordinal: place,
            premise,
        } => {
            let noun = match callee {
                Callee::Constructor { .. } => "payload",
                _ => "field",
            };
            let described = match label {
                Some(label) => format!("{noun} `{}`", label.as_str()),
                None => format!("the {} {noun}", ordinal(place - 1)),
            };
            match premise {
                Some(premise) => format!(
                    "{described} — add `use {}({})` to the telescope",
                    spelling.symbol(&premise.concept),
                    premise.variable.spelled(spelling)
                ),
                None => described,
            }
        }
        // The body is the derivation's, so the method is named as what it reads and never as a call its reader wrote.
        WitnessRole::Read { concept, field } => format!(
            "its derived body, which reads `{}/{}`",
            spelling.symbol(concept),
            field.as_str()
        ),
    }
}

/// What the goal of `callee`'s slot `role` wants its witness for, as a report says it: `` needed by `f` for its 2nd `use` premise ``.
fn needed_by(callee: &Callee, role: Option<&WitnessRole>, spelling: &Rc<Spelling>) -> String {
    match role {
        Some(role) => format!(
            "needed by {} for {}",
            callee.phrase(spelling),
            role_said(role, callee, spelling)
        ),
        None => format!("needed by {}", callee.phrase(spelling)),
    }
}

impl CycleNeed {
    /// The line a cycle's report gives it: `` `Ord(Color)` needs `Cmp(Color)` for its `Cmp` superclass ``.
    fn said(&self, spelling: &Rc<Spelling>) -> String {
        let by = self
            .by
            .iter()
            .map(|member| member.stated(spelling))
            .collect::<Vec<_>>();
        let (names, needs) = match by.len() {
            1 => ("names", "needs"),
            _ => ("name", "need"),
        };
        let by = series(&by, "and");
        let of = self.of.stated(spelling);
        match &self.why {
            CycleReason::Names => format!("{by} {names} {of}"),
            CycleReason::Reads => format!("{by} {needs} {of}"),
            CycleReason::Goal { callee, role, own } => {
                // The report stands at a declaration's name and not at the goal's argument, so a premise told by the argument that serves it is told by its place.
                let role = role.as_deref().map(|role| match role {
                    WitnessRole::Argument(position) => WitnessRole::Premise(*position),
                    role => role.clone(),
                });
                match &role {
                    Some(role) if *own => {
                        format!(
                            "{by} {needs} {of} for {}",
                            role_said(role, callee, spelling)
                        )
                    }
                    role => format!(
                        "{by} {needs} {of}, {}",
                        needed_by(callee, role.as_ref(), spelling)
                    ),
                }
            }
        }
    }
}

/// The slot a term was checked as, as every report raised against it says it: ``checked as `n`, the 1st argument of `apply` ``, ``checked as the 1st `use` argument of `f` ``, ``checked as `x`, the 1st field of `Point` ``, ``checked as the 2nd operand of `+` ``.
pub fn site_said(site: &ArgumentSite, spelling: &Spelling) -> String {
    let parameter = match site.parameter {
        Some(name) => format!("`{}`, ", name.as_str()),
        None => String::new(),
    };
    let mark = match site.plicity {
        Plicity::Explicit => "",
        Plicity::Implicit => "`@` ",
        Plicity::Witness => "`use` ",
    };
    let noun = match site.callee {
        CalleeId::Structure(_) => "field",
        CalleeId::Operator(_) => "operand",
        _ => "argument",
    };

    format!(
        "checked as {parameter}the {} {mark}{noun} of {}",
        ordinal(site.position),
        callee_said(&site.callee, spelling)
    )
}

/// What a call whose head is no name calls, as a field's function or a match's answer is called: said in words, since there is nothing its reader wrote to quote.
const CALLED_HERE: &str = "the function called here";

/// A callee identity as a sentence names it, for the reports that carry one whole rather than destructured: quoted, or in words where it has no name ([`CALLED_HERE`]).
fn callee_said(callee: &CalleeId, spelling: &Spelling) -> String {
    let name = match callee {
        CalleeId::Function(name) => spelled_mention(name, spelling),
        CalleeId::Constructor { owner, tag } => format!("{}/{tag}", spelling.symbol(owner)),
        CalleeId::Method { concept, field } => format!("{}/{field}", spelling.symbol(concept)),
        CalleeId::Witness(global) | CalleeId::Structure(global) => spelling.symbol(global),
        CalleeId::Operator(op) => op.symbol().to_string(),
        CalleeId::Anonymous => return CALLED_HERE.to_string(),
    };

    format!("`{name}`")
}

impl Callee {
    /// This callee as a report's sentence names it: a function quoted as written, an operator and a witness described, since neither has a name a program writes.
    pub fn phrase(&self, spelling: &Spelling) -> String {
        match self {
            Callee::Function(name) => format!("`{}`", spelled_mention(name, spelling)),
            Callee::Constructor { owner, tag } => {
                format!("`{}/{tag}`", spelling.symbol(owner))
            }
            Callee::Anonymous => CALLED_HERE.to_string(),
            Callee::Structure(name) => format!("`{}`", spelling.symbol(name)),
            Callee::Operator { op, .. } => format!("the `{}` operator", op.symbol()),
            Callee::Witness { concept, key } => format!(
                "the witness of `{}` for {} `{}`",
                spelling.symbol(concept),
                key_noun(key),
                key.spelled(&Rc::new(spelling.clone()))
            ),
        }
    }
}

impl ArgumentSlot {
    /// This slot as a report names an argument left out, by the mark its declaration states: `the implicit argument 'A' of 'id'`, and `the argument 'A' of 'Ghost'` for a structure's plain parameter.
    pub fn said(&self, spelling: &Spelling) -> String {
        let noun = match self.mark {
            Plicity::Explicit => "argument",
            Plicity::Implicit => "implicit argument",
            Plicity::Witness => "`use` argument",
        };

        self.named(noun, spelling)
    }

    /// The call of `func`, this slot's callee, that writes the argument out, under the slot's mark.
    pub fn call(&self, func: &Mention, spelling: &Spelling) -> String {
        let argument = match self.mark {
            Plicity::Explicit => "...",
            Plicity::Implicit => "@...",
            Plicity::Witness => "use ...",
        };

        format!("`{}({argument})`", spelled_mention(func, spelling))
    }

    /// This slot under `noun`, `the bound 'ok' of '/f'`, and `the bound of '/f'` where it has no name. An operator's slot is named by the operator alone: its binder is minted, and names nothing a reader can find.
    pub fn named(&self, noun: &str, spelling: &Spelling) -> String {
        let callee = self.callee.phrase(spelling);
        match (&self.callee, &self.binder) {
            (Callee::Operator { .. }, _) | (_, None) => format!("the {noun} of {callee}"),
            (
                Callee::Function(_)
                | Callee::Constructor { .. }
                | Callee::Witness { .. }
                | Callee::Structure(_)
                | Callee::Anonymous,
                Some(binder),
            ) => format!("the {noun} `{binder}` of {callee}"),
        }
    }
}

/// An error paired with the [`Spelling`] its terms render under — the parameter `Display::fmt` cannot take, and the reason every arm below rebinds its term fields before interpolating them. A field left unrebound would silently render core's own spelling, which is why the rebinding is per-arm and mechanical rather than left to each `write!`.
///
/// The third is where the declarations a position lies in were written, for the three messages that state one in their own text: a goal batch rendered whole, a written goal a postponed conversion watched, and the other of two terms that decide one `Sort` apart. Empty where nobody knows, and the position is then left out.
pub struct Displayed<'a>(pub &'a Error, pub Rc<Spelling>, pub &'a [&'a Anchors]);

impl fmt::Display for Displayed<'_> {
    /// What the error says as text: the line and each fact beneath it, and for a batch each member's own, a blank line between.
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Displayed(error, spelling, anchors) = self;

        match error {
            // Each goal is a report of its own, at its own place.
            Error::Goals(reports) => {
                let rendered = reports
                    .iter()
                    .map(|report| {
                        let spelling = Rc::new(
                            spelling
                                .as_ref()
                                .clone()
                                .for_reader(report.reader())
                                .naming_members(&report.members),
                        );
                        let span = report
                            .extent
                            .and_then(|extent| Anchors::resolved(anchors, &extent));

                        Report::of(span, goal_said(report, &spelling))
                            .rendered(Kind::Goal, &Style::plain())
                    })
                    .collect::<Vec<_>>();

                formatter.write_str(&rendered.join("\n\n"))
            }
            // Every member's own rendering, a blank line between: each carries its own declaration and place.
            Error::Batch(errors) => {
                for (index, error) in errors.iter().enumerate() {
                    if index > 0 {
                        formatter.write_str("\n\n")?;
                    }
                    Displayed(error, Rc::clone(spelling), anchors).fmt(formatter)?;
                }

                Ok(())
            }
            _ => self.said().fmt(formatter),
        }
    }
}

impl Displayed<'_> {
    /// What the error says: a line, and the facts it rests on.
    pub fn said(&self) -> Said {
        let mut said = Said::default();
        self.say(&mut said);

        said
    }

    /// Say the error onto `f`: each arm its tag, the kind of thing refused, then a fact a line — what stands here, what it is held to, the way out.
    fn say(&self, f: &mut Said) {
        let spelling = &self.1;
        let anchors = self.2;
        // A watched metavariable by what it is.
        let named = |watched: &Watched| match watched {
            Watched::Implicit { slot, .. } => slot.said(spelling),
            Watched::Witness { callee, role } => match role {
                Some(role) => format!(
                    "the witness argument of {} for {}",
                    callee.phrase(spelling),
                    role_said(role, callee, spelling)
                ),
                None => format!("the witness argument of {}", callee.phrase(spelling)),
            },
            Watched::Described(description) => description.clone(),
            // Where it was written is the report's note.
            Watched::Goal(_) => "a written goal `?`".to_string(),
        };
        // The way out of metavariables that never solved: writing an argument a call the program wrote left open, as an uninferred one's report says.
        let supplied = |f: &mut Said, watching: &[Watched]| {
            let mut calls = Vec::new();
            for watched in watching {
                if let Watched::Implicit {
                    slot,
                    written: true,
                } = watched
                    && let Callee::Function(func) = &slot.callee
                {
                    let call = slot.call(func, spelling);
                    if !calls.contains(&call) {
                        calls.push(call);
                    }
                }
            }
            match calls.as_slice() {
                [] => {}
                [call] => {
                    f.stating(format_args!("supply it explicitly, {call}"));
                }
                calls => {
                    f.stating(format_args!(
                        "supply one explicitly, {}",
                        calls.join(" or ")
                    ));
                }
            }
        };
        // A term of one type where a carrier's was wanted is a type mismatch, said as one.
        match self.0 {
            Error::ReduceExhausted {
                term,
                matched,
                left_out,
                refusal,
            } => {
                f.text("budget spent");
                f.stating(format_args!("reducing: {}", Code(term.spelled(spelling))));
                if *left_out {
                    f.stating("a match with an arm for every case does not need it");
                }
                spent_on_said(f, matched.as_deref(), spelling);
                refusal.say_spent(f);
            }
            Error::ConvertExhausted {
                this,
                that,
                matched,
                refusal,
            } => {
                f.text("budget spent");
                f.stating(format_args!("comparing: {}", Code(this.spelled(spelling))));
                f.stating(format_args!("with: {}", Code(that.spelled(spelling))));
                spent_on_said(f, matched.as_deref(), spelling);
                refusal.say_spent(f);
            }
            Error::NoValue {
                member,
                answer,
                tying,
                chosen,
                short,
                undescended,
            } => {
                let answer = Code(answer.spelled(spelling)).to_string();
                f.text("no value");
                f.stating(format_args!(
                    "{} is not shown to end",
                    member.spelled(spelling)
                ));
                let tying = tying
                    .as_ref()
                    .map(|value| Code(value.spelled(spelling)).to_string());
                match &tying {
                    Some(value) => {
                        f.stating(format_args!(
                            "{value} is a value of the type it answers, {answer}, but makes two of its `Sort`s one"
                        ));
                    }
                    None => f.stating(format_args!(
                        "no value was found of the type it answers: {answer}"
                    )),
                }
                if let Some(choices) = short.choices {
                    f.stating(format_args!(
                        "the search for one stopped after {choices} choices, short of its end"
                    ));
                }
                if short.on_a_proof {
                    f.stating("the search for one gave up on a proof it needed, short of its end");
                }
                if let Some(undescended) = undescended {
                    undescended_stated(f, undescended);
                }
                f.stating(MUST_HAVE_A_VALUE);
                match &tying {
                    Some(value) => f.stating(format_args!(
                        "an arm that answers {value} would show it, and make them one"
                    )),
                    None => f.stating(AN_ARM_WOULD_SHOW_IT),
                }
                if *chosen {
                    f.stating("so would a parameter of that type");
                }
            }
            Error::TypeMismatch {
                inferred,
                expected,
                parted,
                given,
                among_arms,
            } => {
                f.text("type mismatch");
                let apart = parted.as_ref().and_then(|parted| {
                    spelling.texts_apart(parted.pair.each_ref().map(Reported::held))
                });
                sides(f, spelling, "inferred", inferred, expected, apart.is_some());
                if let Some(parted) = parted {
                    parted_line(f, spelling, parted, apart, [inferred, expected]);
                }
                // The collision every beginner meets once: a type handed over where a value of it belonged — `Eq/cong(f, Eq()(a, b))` with the statement in the proof's seat. The mismatch line already says `Prop` against `Eq()(…)`, but only to a reader who knows a proposition is a type and a proof is its inhabitant, which is the very thing they have not learned yet. One sentence names the level confusion; the `Type` twin is the same mistake with a type where a value belonged.
                if let Some(given) = given {
                    given_said(f, given, spelling);
                }
                if *among_arms {
                    f.stating("this `match` states no type, so another arm's is the one expected");
                }
            }
            Error::RejectedCandidate {
                watched,
                candidate,
                error,
            } => {
                let candidate = candidate.spelled(spelling);
                let born = match &**watched {
                    Watched::Implicit { .. } | Watched::Witness { .. } => {
                        "where the argument was left out"
                    }
                    Watched::Described(_) | Watched::Goal(_) => "where it stands",
                };
                f.text("rejected candidate");
                f.stating(format_args!(
                    "{} cannot be {}",
                    named(watched),
                    Code(&candidate)
                ));
                f.stating(format_args!("it does not check {born}"));
                // The check's own report, under whatever located or scoped it: the candidate is no term of the program, and where it failed is this report's place.
                // One fact: what the check said, its own facts beneath its tag.
                f.stating(Displayed(error.raised(), Rc::clone(spelling), anchors).said());
            }
            Error::BinderOutOfScope {
                watched,
                candidate,
                binder,
                ..
            } => {
                let candidate = candidate.spelled(spelling);
                let binder = binder.spelled(spelling);
                // The metavariable once more, by its binder's name where it has one.
                let outside = match &**watched {
                    Watched::Implicit {
                        slot:
                            ArgumentSlot {
                                binder: Some(name), ..
                            },
                        ..
                    } => format!("`{name}`"),
                    _ => "it".to_string(),
                };
                f.text("binder out of scope");
                f.stating(format_args!(
                    "{} cannot be {}",
                    named(watched),
                    Code(&candidate)
                ));
                match &**watched {
                    Watched::Implicit { .. } | Watched::Witness { .. } => {
                        f.stating(format_args!(
                            "{} is bound inside the argument, where {outside} is not",
                            Code(&binder)
                        ));
                    }
                    Watched::Described(_) | Watched::Goal(_) => f.stating(format_args!(
                        "{} is bound beneath it, out of its scope",
                        Code(&binder)
                    )),
                }
            }
            // "this sequencing", not "this `!`": a hand-written `/std/ops/Monad/bind` call reaches the same report, and nothing on the term records which spelling produced it.
            Error::StrandedSequencing { sequenced, region } => {
                let region = region.spelled(spelling);
                let needed = match sequenced {
                    Some(sequenced) => sequenced.spelled(spelling).to_string(),
                    None => "a monad".to_string(),
                };
                f.text("region mismatch");
                f.stating(format_args!(
                    "this sequencing needs a region whose type is {needed}"
                ));
                f.stating(format_args!("the region here has type {region}"));
                f.stating("`!` sequences within the nearest enclosing value body");
            }
            Error::UnembeddedAction {
                action,
                expected,
                premise,
                passages,
            } => {
                f.text("monad mismatch");
                f.stating(format_args!("action: {}", Code(action.spelled(spelling))));
                f.stating(format_args!(
                    "expected: {}",
                    Code(expected.spelled(spelling))
                ));
                for passage in passages {
                    f.stating(passage_said(passage, spelling));
                }
                if let Some(premise) = premise {
                    f.stating("nothing says which argument of the action's type is its value");
                    f.stating("an embedding of a variable is a premise, taken where that is bound");
                    f.stating(format_args!(
                        "for the last argument, take `use {}`",
                        premise.spelled(spelling)
                    ));
                }
                if passages.is_empty() && premise.is_none() {
                    f.stating("an action of another monad is embedded only where a `!` runs it");
                    f.stating("write `Monad/lift(action)` to embed it here");
                    f.stating("which resolves the declared edge, or reports the one to declare");
                }
            }
            // No line names a level: no program writes one, and what stands for one is the compiler's.
            Error::UniverseInconsistency { path, recursive } => {
                let (sort, noun) = match curios_core::through_propositions_alone(path) {
                    true => ("`Prop`", "proposition"),
                    false => ("`Type`", "type"),
                };
                f.text(format_args!("{noun} held in itself"));
                f.stating(format_args!(
                    "here a {noun} would have to be one of the {noun}s it ranges over"
                ));
                f.stating(format_args!(
                    "a written {sort} holds no {noun} built from itself"
                ));
                for instantiated in curios_core::instantiated_on(path) {
                    f.stating(format_args!(
                        "the declaration of `{}` asks for it, at the {noun}s used here",
                        spelling.symbol(&instantiated)
                    ));
                }
                let apart = asked_apart(path);
                for site in curios_core::held_at(path) {
                    if apart.iter().all(|(_, other)| *other != site) {
                        f.stating(site_said(site, spelling));
                    }
                }
                // Each remedy where its cycle holds what it speaks of: a level a local definition holds, a call of the group's own member.
                if curios_core::through_a_local_definition(path) {
                    f.stating(format_args!(
                        "a local definition has one {sort} for all its uses"
                    ));
                    f.stating("it shares that with what it is used beside");
                    f.stating(format_args!(
                        "declare it at the top level, where each use has a {sort} of its own"
                    ));
                }
                if *recursive {
                    f.stating(format_args!(
                        "a recursion has one {sort} for all its calls to itself"
                    ));
                    f.stating("a call that needs another goes to a function outside the recursion");
                }
            }
            Error::UndeterminedType {
                used,
                subject,
                open,
            } => {
                f.text("undetermined type");
                let read = match used {
                    TypedUse::Field(field) => format!("`.{field}` reads a field of"),
                    TypedUse::Call => "this calls".to_string(),
                    TypedUse::Arms { none: false } => "constructor arms match".to_string(),
                    TypedUse::Arms { none: true } => "a match with no arms is on".to_string(),
                    TypedUse::Structure(head) => format!("a `{head}` pattern takes apart"),
                    TypedUse::Tuple(fields) => {
                        format!(
                            "a tuple pattern of {} takes apart",
                            counted(*fields, "field")
                        )
                    }
                };
                f.stating(format_args!("{read} a value whose type is not known here"));
                match (subject, used) {
                    (Some(UntypedName::Binder(name)), _) => f.stating(format_args!(
                        "write the type where `{}` is bound",
                        spelling.label(name)
                    )),
                    (Some(UntypedName::Pattern(name)), _) => f.stating(format_args!(
                        "a pattern binds `{}`: write the type of the value it matches",
                        spelling.label(name)
                    )),
                    (None, TypedUse::Tuple(1..)) => {
                        f.stating(
                            "write the type where the value is bound: `let x: {A, B} = ...;`",
                        );
                        f.stating("then take `x` apart");
                    }
                    (None, _) => {
                        f.stating("write the type where the value is bound, `let x: T = ...;`");
                    }
                }
                if let Some(Watched::Implicit {
                    slot,
                    written: true,
                }) = open.as_deref()
                    && let Callee::Function(func) = &slot.callee
                {
                    f.stating(format_args!(
                        "or supply {} explicitly, {}",
                        slot.said(spelling),
                        slot.call(func, spelling)
                    ));
                }
            }
            Error::NotAFunction { head_type, reduced } => {
                f.text("not a function");
                let written = Code(head_type.spelled(spelling));
                // A head a former stands at is what the type is, and says why it takes no argument: the format a call ran out of reduces to `Io({})`. A reduct stuck on its argument is the unfolded definition, and the written type is then what the reader can act on; one that took no step is the type as written.
                match reduced.as_deref() {
                    Some(reduced) if readable(reduced.held()) => {
                        match reduct_said(head_type, reduced, spelling) {
                            Some(read) => {
                                f.stating(format_args!("applied: a term of type {written}"));
                                f.stating(format_args!("it reduces to {}", Code(&read)));
                                f.stating("a value of that type takes no argument");
                            }
                            None => f.stating(format_args!(
                                "applied: a term of type {written}, which takes no argument"
                            )),
                        }
                    }
                    None if readable(head_type.held()) => f.stating(format_args!(
                        "applied: a term of type {written}, which takes no argument"
                    )),
                    // Stuck, whether on the way to its reduct or as it was written, as a call of a recursion on what is not known is.
                    Some(_) | None => {
                        f.stating(format_args!("applied: a term of type {written}"));
                        f.stating("which does not reduce to a function type");
                    }
                }
            }
            Error::NotAFunctionType {
                expected,
                reduced,
                function_typed,
            } => {
                f.text("unexpected function");
                f.stating(format_args!(
                    "expected: {}",
                    reducing(expected, reduced, spelling)
                ));
                // `(Nat) => Nat` is another language's function type, and a function here.
                if matches!(&**reduced.held(), Subterm::Sort(_)) {
                    f.stating("`=>` makes a function, and a type stands here");
                    f.stating("a function's type is written with `->`, `(A) -> B`");
                }
                if let Some(hint) = function_typed {
                    let name = match &hint.parameter {
                        Some(name) => format!("`{name}`, "),
                        None => String::new(),
                    };
                    f.stating(format_args!(
                        "{} takes a function as {name}its {} argument",
                        callee_said(&hint.callee, spelling),
                        ordinal(hint.position)
                    ));
                }
            }
            // A label read off a value that holds no fields names the field it sought: the value is no tuple a position was asked of.
            Error::NotATuple {
                head_type,
                reduced,
                label: Some(label),
            } => {
                f.text("no such field");
                let written = Code(head_type.spelled(spelling));
                match reduct_said(head_type, reduced, spelling) {
                    Some(read) => {
                        f.stating(format_args!(
                            "`.{label}` reads a field, and this type has none: {written}"
                        ));
                        f.stating(format_args!("it reduces to {}", Code(&read)));
                    }
                    None => f.stating(format_args!(
                        "`.{label}` reads a field, and a {written} has none"
                    )),
                }
            }
            Error::NotATuple {
                head_type,
                reduced,
                label: None,
            } => {
                f.text("not a tuple");
                f.stating(format_args!(
                    "projected from: a term of type {}",
                    reducing(head_type, reduced, spelling)
                ));
            }
            Error::NotASlotOf { named, head_type } => {
                f.text("not a slot of its value");
                match named {
                    Some(structure) => {
                        f.stating(format_args!(
                            "a slot of `{}` is read off a value of {}",
                            spelling.symbol(structure),
                            Code(head_type.spelled(spelling))
                        ));
                    }
                    None => {
                        f.stating(format_args!(
                            "a tuple's slot is read off a value of {}",
                            Code(head_type.spelled(spelling))
                        ));
                    }
                }
            }
            Error::NotATupleType {
                expected,
                reduced,
                unit_for_a_type,
            } => {
                f.text("unexpected tuple");
                f.stating(format_args!(
                    "expected: {}",
                    reducing(expected, reduced, spelling)
                ));
                if *unit_for_a_type {
                    f.stating("`()` is the unit value, and a type stands here");
                    f.stating("the unit type is written `{}`");
                }
            }
            Error::TupleArityMismatch { expected, got } => {
                f.text("field count mismatch");
                f.stating(format_args!("written: {got}"));
                f.stating(format_args!("expected: {expected}"));
            }
            Error::TupleIndexOutOfBounds { index, arity } => {
                f.text("index out of range");
                f.stating(format_args!("index: {index}"));
                f.stating(format_args!("fields: {arity}"));
            }
            Error::UnknownTupleLabel { label, available } => {
                f.text("unknown field");
                f.stating(format_args!("no field is named `{label}`"));
                match available.is_empty() {
                    true => f.stating("the tuple type has no labeled fields"),
                    false => f.stating(format_args!("available: {}", codes(available))),
                }
            }
            Error::DuplicateTupleLabel { label } => {
                f.text("duplicate field");
                f.stating(format_args!("`{label}` labels two fields of this tuple"));
            }
            Error::DuplicateInduct { name } => {
                f.text("duplicate declaration");
                f.stating(format_args!(
                    "the inductive type `{}` is already declared",
                    spelling.symbol(name)
                ));
            }
            Error::DuplicateStruct { name } => {
                f.text("duplicate declaration");
                f.stating(format_args!(
                    "the struct `{}` is already declared",
                    spelling.symbol(name)
                ));
            }
            Error::DuplicateConcept { name } => {
                f.text("duplicate declaration");
                f.stating(format_args!(
                    "the concept `{}` is already declared",
                    spelling.symbol(name)
                ));
            }
            Error::TupleFieldNameMismatch {
                written,
                expected,
                position,
            } => {
                f.text("field name mismatch");
                f.stating(format_args!("field {position} is written `{written}`"));
                match expected.is_empty() {
                    true => f.stating("the expected type has no label there"),
                    false => f.stating(format_args!("expected: `{expected}`")),
                }
            }
            // A term of one type where a list was wanted is a type mismatch, said as one: the list's element is no part of what it was held to.
            Error::NotListType { head_type, reduced } => {
                f.text("type mismatch");
                f.stating(format_args!(
                    "inferred: {}",
                    reducing(head_type, reduced, spelling)
                ));
                f.stating("expected: a List");
            }
            Error::WrongNumberOfArguments {
                expected,
                got,
                answers_a_function,
                missing,
                callee,
            } => {
                f.text("argument count mismatch");
                f.stating(format_args!("written: {got}"));
                // A count is of a function's arguments, which the function a call names says.
                match callee {
                    Some(callee) if !matches!(callee, Callee::Anonymous) => {
                        f.stating(format_args!(
                            "{} takes {}",
                            callee.phrase(spelling),
                            counted(*expected, "argument")
                        ));
                    }
                    _ => f.stating(format_args!("expected: {expected}")),
                }
                if !missing.is_empty() {
                    f.stating(format_args!("missing: {}", codes(missing)));
                }
                if *answers_a_function {
                    f.stating("a call fills one parameter list");
                    f.stating("what this one answers is itself a function");
                    f.stating("write the rest as a call of their own, `f(a)(b)`");
                }
            }
            Error::SurplusFuncBinders { surplus, slots } => {
                let binders = match surplus {
                    1 => "1 binder that claims no parameter".to_string(),
                    surplus => format!("{surplus} binders that claim no parameter"),
                };
                let claimed = match slots {
                    0 => "the expected type has no parameters".to_string(),
                    1 => "the expected type's only parameter is already claimed".to_string(),
                    slots => {
                        format!("all {slots} of the expected type's parameters are already claimed")
                    }
                };
                f.text("surplus binder");
                f.stating(format_args!("this function writes {binders}"));
                f.stating("a binder binds the next parameter of its run");
                f.stating(claimed);
            }
            Error::BinderPlicityMismatch {
                site,
                position,
                binder,
                expected,
                written,
            } => {
                let member = match site {
                    BinderSite::Parameter => "parameter",
                    BinderSite::Payload { .. } => "payload",
                };
                let requirement = match expected {
                    Plicity::Explicit => format!("an explicit {member}, written with no mark"),
                    Plicity::Implicit => format!("an implicit {member}, written with `@`"),
                    Plicity::Witness => format!("a witness {member}, written with `use`"),
                };
                let written = match written {
                    Plicity::Explicit => "written with no mark",
                    Plicity::Implicit => "written with `@`",
                    Plicity::Witness => "written with `use`",
                };
                let named = match binder {
                    None => String::new(),
                    Some(binder) => format!(", `{binder}`,"),
                };
                f.text("mark mismatch");
                match site {
                    BinderSite::Parameter => f.stating(format_args!(
                        "function parameter {position}{named} is {requirement}"
                    )),
                    BinderSite::Payload { constructor } => f.stating(format_args!(
                        "payload {position}{named} of `{constructor}` is {requirement}"
                    )),
                }
                f.stating(format_args!("it is {written}"));
            }
            Error::UnknownMatchConstructor {
                type_name,
                tag,
                constructors,
            } => {
                let type_name = spelling.symbol(type_name);
                f.text("unknown constructor");
                f.stating(format_args!("`{tag}` is no constructor of `{type_name}`"));
                match constructors.is_empty() {
                    true => f.stating(format_args!("`{type_name}` has no constructors")),
                    false => {
                        f.stating(format_args!(
                            "its constructors: {}",
                            constructors.join(", ")
                        ));
                    }
                }
            }
            Error::MatchCaseMissing { type_name, tag } => {
                f.text("missing arm");
                f.stating(format_args!(
                    "no arm matches the constructor `{tag}` of `{}`",
                    spelling.symbol(type_name)
                ));
            }
            Error::NotAInductType {
                head_type,
                reduced,
                no_arms,
                fields,
            } => {
                f.text("not an inductive type");
                f.stating(match no_arms {
                    true => "a match with no arms matches a value of a type with no constructors",
                    false => "constructor arms match a value of an inductive type",
                });
                f.stating(format_args!(
                    "scrutinee: {}",
                    reducing(head_type, reduced, spelling)
                ));
                if !readable(reduced.held()) {
                    f.stating("which is not known here to be an inductive type");
                }
                if let Some(fields) = fields {
                    f.stating("a structure has no constructors, and is matched by its fields");
                    if !fields.is_empty() {
                        f.stating(format_args!("fields in order: {}", codes(fields)));
                    }
                }
            }
            Error::SortDecided { prop, at_decider } => {
                let sort = match prop {
                    true => "Prop",
                    false => "Type",
                };
                f.text("sort decided");
                match at_decider {
                    true => {
                        f.stating("this decides a `Sort` its declaration leaves to a caller");
                        f.stating(format_args!("it can only be `{sort}`"));
                    }
                    false => {
                        f.stating(format_args!("this `Sort` can only be `{sort}`"));
                        f.stating("its declaration decides it");
                    }
                }
                f.stating("a sort left to a caller is one each use states");
                f.stating(format_args!(
                    "write `{sort}` where the declaration decides it"
                ));
            }
            // The other term is the report's note, where its check was recorded.
            Error::SortDecidedTwice { prop, .. } => {
                let (here, there) = match prop {
                    true => ("Prop", "Type"),
                    false => ("Type", "Prop"),
                };
                f.text("sort decided twice");
                f.stating("the declaration leaves this `Sort` to a caller");
                f.stating(format_args!("this term decides it as `{here}`"));
                f.stating(format_args!("another of its terms decides it as `{there}`"));
                f.stating("one `Sort` is either of the two, and cannot serve both terms");
            }
            Error::TooManySorts { stated } => {
                f.text("too many sorts");
                f.stating(format_args!(
                    "this declaration leaves {stated} sorts to its caller"
                ));
                f.stating(format_args!(
                    "a declaration leaves at most {}",
                    curios_core::UniverseContext::QUALITY_LIMIT
                ));
                f.stating("it is checked once at every way of stating them");
            }
            Error::RecordOverTwoSorts => {
                f.text("ambiguous sort");
                f.stating("this tuple type stands over two sorts each left to a caller");
                f.stating("it is a proposition where both are `Prop`, and a type otherwise");
                f.stating("state one of the two as `Type` or `Prop`");
            }
            Error::RecordOfPropositions => {
                f.text("sort mismatch");
                f.stating("this tuple type stands where a type is expected");
                f.stating("each of its fields came to a proposition, so it is one");
            }
            Error::LargeElimOfProp { name, holds_proofs } => {
                f.text("proof matched into data");
                f.stating(format_args!(
                    "the proposition `{}` is matched, and the match answers data",
                    spelling.symbol(name)
                ));
                f.stating("that is allowed only where no constructor applies");
                f.stating("or where it declares one whose every payload its indices determine");
                if *holds_proofs {
                    f.stating("a match that answers one of the proofs it holds is allowed");
                    f.stating("take out each proof used here by one, in a `let` above");
                }
            }
            Error::InformativePropStruct {
                name,
                keyword,
                mark,
                field,
                field_type,
            } => {
                let name = spelling.symbol(name);
                let field_type = field_type.spelled(spelling);
                // The field as it is written: a superclass edge under `use`, a hidden field under `@`, and a positional one as its type alone.
                let field = match (mark, field.is_empty()) {
                    (Plicity::Witness, _) => format!("use {field_type}"),
                    (Plicity::Implicit, _) => format!("@{field}: {field_type}"),
                    (Plicity::Explicit, true) => field_type.to_string(),
                    (Plicity::Explicit, false) => format!("{field}: {field_type}"),
                };
                f.text("informative field");
                f.stating(format_args!("the {keyword} `{name}` is declared at `Prop`"));
                f.stating(format_args!("its field `{field}` is no proposition"));
                f.stating(format_args!(
                    "every field of a `Prop` {keyword} is a proposition"
                ));
            }
            Error::NotStrictlyPositive {
                name,
                part,
                site_type,
                polarity,
                of_a_value,
            } => {
                let name = spelling.symbol(name);
                let through = declared_part(part, &site_type.spelled(spelling).to_string());
                f.text("not strictly positive");
                f.stating(format_args!("`{name}` occurs in itself {polarity}"));
                f.stating(format_args!("through {through}"));
                match part {
                    DeclaredPart::Target { .. } => {
                        f.stating("the index a constructor targets never names its own family");
                        f.stating("an argument the compiler inferred counts too");
                    }
                    _ => {
                        f.stating(
                            "a recursive occurrence is a plain payload, never left of an arrow",
                        );
                        if *of_a_value {
                            f.stating(format_args!(
                                "a call takes `{name}` here, and may use it anywhere"
                            ));
                            f.stating("put the value and its proof in a structure over a type `V`");
                            f.stating(format_args!("and hold that structure here, at `{name}`"));
                        }
                    }
                }
            }
            Error::HoldsItself {
                name,
                part,
                site_type,
            } => {
                let name = spelling.symbol(name);
                let through = declared_part(part, &site_type.spelled(spelling).to_string());
                f.text("holds itself");
                f.stating(format_args!(
                    "only record fields and function results lead back to `{name}`"
                ));
                f.stating(format_args!("through {through}"));
                f.stating("such a record has no finite value, or comparing two never ends");
                f.stating("hold it through a family, such as `Option`");
                f.stating("or declare it as an `induct`");
            }
            Error::NotAStructType { found } => {
                f.text("not a struct");
                f.stating(format_args!("found: {}", Code(found.spelled(spelling))));
            }
            Error::StructArityMismatch {
                name,
                expected,
                got,
            } => {
                f.text("argument count mismatch");
                f.stating(format_args!(
                    "`{}` takes {}",
                    spelling.symbol(name),
                    counted(*expected, "type argument")
                ));
                f.stating(format_args!("written: {got}"));
            }
            Error::WrongNumberOfFields {
                name,
                keyword,
                expected,
                got,
                missing,
            } => {
                let noun = member_noun(*keyword);
                f.text(format_args!("{noun} count mismatch"));
                f.stating(format_args!(
                    "`{}` has {}",
                    spelling.symbol(name),
                    counted(*expected, noun)
                ));
                f.stating(format_args!("written: {got}"));
                if !missing.is_empty() {
                    f.stating(format_args!("missing: {}", codes(missing)));
                }
            }
            Error::HiddenFieldUnmarked { name, label } => {
                f.text("unmarked field");
                f.stating(format_args!(
                    "`{label}` is a hidden field of `{}`",
                    spelling.symbol(name)
                ));
                f.stating("a hidden field is written under `@`, or left out");
                f.stating(format_args!("write it `@{label} = ...`"));
            }
            Error::PlainFieldMarked { name, label } => {
                f.text("mark mismatch");
                f.stating(format_args!(
                    "`{label}` is a plain field of `{}`",
                    spelling.symbol(name)
                ));
                f.stating("a plain field is written with no mark");
                f.stating(format_args!("write it `{label} = ...`"));
            }
            Error::FieldOutOfOrder {
                name,
                keyword,
                label,
                order,
                repeated,
            } => {
                let noun = member_noun(*keyword);
                let written = match label {
                    Some(label) => format!("`{label}`"),
                    None => format!("the {noun} with no name"),
                };
                // A label written twice is a repeat whatever the order, and is headed as one.
                match repeated {
                    true => f.text(format_args!("repeated {noun}")),
                    false => f.text(format_args!("{noun} out of order")),
                }
                f.stating(match repeated {
                    true => format!("{written} is written twice"),
                    false => format!("{written} is written after a {noun} declared after it"),
                });
                f.stating(format_args!(
                    "the {noun}s of `{}` are written in their order, each once",
                    spelling.symbol(name)
                ));
                if !order.is_empty() {
                    f.stating(format_args!("order: {}", codes(order)));
                }
            }
            Error::UnnamedField {
                name,
                keyword,
                mark,
                available,
            } => {
                let noun = member_noun(*keyword);
                let name = spelling.symbol(name);
                f.text(format_args!("unnamed {noun}"));
                match (mark, available.is_empty()) {
                    (_, true) => f.stating(format_args!("`{name}` has no {noun}s")),
                    (Plicity::Explicit, false) => f.stating(format_args!(
                        "a {noun} of `{name}` is written by its name, `label = ...`"
                    )),
                    (_, false) => {
                        f.stating(format_args!(
                            "a hidden {noun} of `{name}` is written as `@label = ...`"
                        ));
                        f.stating("or it is left out");
                    }
                }
                if !available.is_empty() {
                    f.stating(format_args!("{noun}s in order: {}", codes(available)));
                }
            }
            Error::UnknownDeclaration { name } => {
                f.text("unknown declaration");
                f.stating(format_args!("`{}` is not declared", spelling.symbol(name)));
            }
            Error::UnknownStructField {
                name,
                keyword,
                label,
                bare,
                available,
                unnamed,
            } => {
                let noun = member_noun(*keyword);
                f.text(format_args!("unknown {noun}"));
                f.stating(format_args!(
                    "`{}` has no {noun} `{label}`",
                    spelling.symbol(name)
                ));
                if let Some(word) = bare {
                    f.stating(format_args!(
                        "`{label}` alone is written for `{label} = {word}`"
                    ));
                }
                if !available.is_empty() {
                    f.stating(format_args!("{noun}s in order: {}", codes(available)));
                }
                if *unnamed {
                    f.stating(format_args!(
                        "its one plain {noun} has no name, and is written alone"
                    ));
                }
            }
            Error::ConceptWithoutMethod { concept, method } => {
                f.text("unknown method");
                f.stating(format_args!(
                    "`{}` declares no method `{method}`",
                    spelling.symbol(concept)
                ));
                f.stating("the compiler calls it");
            }
            Error::UseEntryOutsideConcept { name } => {
                f.text("not a concept");
                f.stating(format_args!(
                    "a `use` entry is written in a literal of the struct `{}`",
                    spelling.symbol(name)
                ));
                f.stating("only a concept's literal takes `use` entries");
            }
            Error::SpreadBaseTypeMismatch { name, found } => {
                let name = spelling.symbol(name);
                f.text("type mismatch");
                f.stating(format_args!("inferred: {}", Code(found.spelled(spelling))));
                f.stating(format_args!("expected: {}", Code(&name)));
                f.stating(format_args!(
                    "the `..` base of a `{name}` literal is itself a `{name}`"
                ));
            }
            Error::PrivateField { name, field } => {
                f.text("private field");
                f.stating(private_to(field, spelling.symbol(name)));
            }
            Error::ExposedRepresentation {
                by,
                seen,
                representation,
                kept,
                opened,
            } => {
                let stands = seen.is_some();
                // A witness has no name to be kept private: who asks for it sees its concept and what its head names.
                let hidden = match by {
                    Global::Witness(_) => {
                        "make its concept private, or a type its head names".to_string()
                    }
                    Global::Authored(_) => {
                        let seen = seen.as_deref().unwrap_or(by);
                        format!("make {} private", reached(seen, spelling))
                    }
                };
                let [by, seen] =
                    [by, seen.as_deref().unwrap_or(by)].map(|name| reached(name, spelling));
                let kept = spelling.symbol(kept).to_string();
                // What the declaration states does, and where its author may do it instead.
                let (does, instead) = match opened {
                    OpenedBy::Field(field) => {
                        f.text("private field exposed");
                        f.stating(private_to(field, &kept));
                        ("reads it".to_string(), "read it through")
                    }
                    OpenedBy::Building => {
                        f.text("private representation exposed");
                        f.stating(kept_to(&kept));
                        (format!("builds {} `{kept}`", article(&kept)), "build it in")
                    }
                    OpenedBy::Matching => {
                        f.text("private representation exposed");
                        f.stating(kept_to(&kept));
                        (
                            format!("takes {} `{kept}` apart", article(&kept)),
                            "take it apart in",
                        )
                    }
                };
                f.stating(format_args!("what {by} states {does}"));
                f.stating(match stands {
                    true => format!("{seen} stands for it, and is seen outside those modules"),
                    false => format!("{by} is seen outside those modules"),
                });
                f.stating(match representation {
                    true => format!("keep the representation of {by} private"),
                    false => format!("{instead} a function that is seen where {seen} is"),
                });
                f.stating(format_args!("or {hidden}"));
            }
            Error::PrivateRepresentation { name } => {
                f.text("private representation");
                f.stating(kept_to(spelling.symbol(name)));
            }
            Error::NoDerivation { concept } => {
                f.text("no derivation");
                f.stating(format_args!(
                    "`{}` is not registered as derivable",
                    spelling.symbol(concept)
                ));
                f.stating("`{ .. }` asks the compiler to write the witness");
                f.stating("write the body");
            }
            Error::DeriveOutsideWitness => {
                f.text("misplaced derivation");
                f.stating("a derived body is written only as a witness body");
                f.stating("it is checked against the witness's concept application");
            }
            Error::Underivable {
                concept,
                key,
                reason,
            } => {
                let key = key.spelled(spelling);
                f.text("no derivation");
                f.stating(format_args!(
                    "`{}` cannot be derived for {key}",
                    spelling.symbol(concept)
                ));
                let advice = match reason {
                    Underivable::NotDeclared => {
                        f.stating(format_args!("{key} is no declared `induct` or `struct`"));
                        f.stating("a derivation only writes out the constructors of a declaration");
                        None
                    }
                    Underivable::Concept => {
                        f.stating(format_args!("{key} is a concept's record"));
                        None
                    }
                    Underivable::TypeValued {
                        constructor,
                        payload,
                    } => {
                        f.stating(format_args!(
                            "{payload} of `{constructor}` is a type, which no value spells"
                        ));
                        None
                    }
                    Underivable::Dependent {
                        constructor,
                        payload,
                        read,
                    } => {
                        f.stating(format_args!(
                            "{payload} of `{constructor}` has a type that reads {read}"
                        ));
                        f.stating("two values need not share that");
                        None
                    }
                    Underivable::Unproved { law, part } => {
                        let of = spelling.symbol(&law.of);
                        match (&law.asked, part) {
                            (LawAsked::Parts { of: owner, .. }, part) => {
                                f.stating(format_args!("its `{of}` may hold two values equal"));
                                f.stating(match part {
                                    Some(part) => format!(
                                        "nothing proves that they have one {part} of `{owner}`"
                                    ),
                                    None => format!(
                                        "nothing proves that they are one value of `{owner}`"
                                    ),
                                });
                            }
                            (LawAsked::Apart { one, other }, _) => f.stating(format_args!(
                                "nothing proves that its `{of}` holds `{one}` and `{other}` apart"
                            )),
                            (LawAsked::Itself { of: owner }, _) => f.stating(format_args!(
                                "nothing proves that its `{of}` holds each `{owner}` equal to itself"
                            )),
                        }
                        Some(format!(
                            "derive its `{of}` with `{{ .. }}`, or write the body"
                        ))
                    }
                    Underivable::Departs { concept: departing } => {
                        let departing = spelling.symbol(departing);
                        f.stating(format_args!(
                            "its `{departing}` is not the one a derivation writes"
                        ));
                        f.stating("the derived law is proved only of that one");
                        Some(format!(
                            "derive its `{departing}` with `{{ .. }}`, or write the body"
                        ))
                    }
                };
                match advice {
                    Some(advice) => f.stating(advice),
                    None => f.stating("write the body"),
                }
            }
            Error::CtorArityMismatch {
                atom,
                expected,
                got,
            } => {
                f.text("payload count mismatch");
                f.stating(format_args!(
                    "`{atom}` takes {}",
                    counted(*expected, "payload")
                ));
                f.stating(format_args!("written: {got}"));
            }
            Error::MatrixInconsistentShape { shapes } => {
                f.text("shape mismatch");
                f.stating("the arms' patterns disagree on shape in one column");
                if let Some((first, other)) = shapes {
                    f.stating(format_args!(
                        "one arm takes apart {}, another {}",
                        shape_said(first),
                        shape_said(other)
                    ));
                }
            }
            Error::MatrixDefaultNamesAConstructor {
                binder,
                constructor,
            } => {
                f.text("a default named as a constructor");
                f.stating(format_args!(
                    "`{binder}` is only a name here, and binds every value left"
                ));
                f.stating("a constructor of what the arms above take apart has that name");
                f.stating(format_args!("to match its case, write `{constructor}`"));
                f.stating("to bind the rest, write another name");
            }
            Error::MatrixDuplicateRow { covered } => {
                f.text("unreachable arm");
                match covered {
                    Some(covered) => {
                        f.stating("no value reaches this arm past the arms before it");
                        f.stating(format_args!("`{covered}` is among them"));
                    }
                    None => {
                        f.stating("this arm duplicates or overlaps another");
                        f.stating("every arm is reachable and distinct");
                    }
                }
            }
            Error::BindCannotFail { pattern } => {
                f.text("irrefutable pattern");
                f.stating("a guard's `let` takes a pattern that can fail");
                f.stating(format_args!(
                    "`{pattern}` matches every value of the type it stands at"
                ));
                f.stating("bind it in the arm's body, after `=>`");
                f.stating("or ahead of the match, where a later guard reads it");
            }
            // A case the facts in scope would have closed had they refuted it: what they were is said beneath the value, and nothing where none was read.
            Error::MatrixUncovered {
                value,
                beside,
                more,
                indices,
                refusal,
                uncomputed,
            } => {
                f.text("missing arm");
                f.stating(format_args!("no arm matches `{value}`"));
                if !indices.is_empty() {
                    f.stating("its indices are not provably impossible at the scrutinee's");
                }
                refused(f, refusal, spelling);
                if !beside.is_empty() {
                    f.stating(format_args!("no arm matches {} either", codes(beside)));
                }
                if *more > 0 {
                    f.stating(format_args!("no arm names {} more", counted(*more, "case")));
                }
                if let Some(uncomputed) = uncomputed {
                    uncomputed_said(f, uncomputed, "write an arm for the case", spelling);
                } else if !indices.is_empty() {
                    f.stating(match beside.is_empty() && *more == 0 {
                        true => "write the arm",
                        false => "write the arms",
                    });
                }
            }
            Error::MatrixGuarded {
                value,
                guarded,
                refusal,
                uncomputed,
            } => {
                f.text("missing arm");
                f.stating(format_args!(
                    "no arm matches `{value}` where the guards of `{guarded}` fail"
                ));
                refused(f, refusal, spelling);
                f.stating("a guarded arm takes nothing for itself");
                let write = "write an arm with no guard after it";
                match uncomputed {
                    Some(uncomputed) => uncomputed_said(f, uncomputed, write, spelling),
                    None => f.stating(write),
                }
            }
            Error::MatrixGuardedBeforeCase { general, case } => {
                f.text("misplaced arm");
                f.stating(format_args!(
                    "`{case}` is a case of `{general}`, which is written before it"
                ));
                f.stating("a general arm stands after its exceptions, guarded or not");
                f.stating(format_args!("write `{case}` first"));
            }
            Error::MatrixArmsMeet {
                value,
                first,
                second,
            } => {
                f.text("overlapping arms");
                f.stating(format_args!(
                    "the arms `{first}` and `{second}` both match `{value}`"
                ));
                f.stating("neither is a case of the other, and arm order decides nothing");
                f.stating(format_args!("write an arm for `{value}` before them"));
            }
            Error::MatrixAlternativesMeet {
                value,
                first,
                second,
                contained,
            } => {
                f.text("overlapping alternatives");
                match contained {
                    true => {
                        f.stating(format_args!(
                            "the alternative `{first}` is a case of `{second}` in the same arm"
                        ));
                        f.stating(format_args!(
                            "`{second}` matches every value `{first}` does"
                        ));
                        f.stating(format_args!("write `{second}` alone"));
                    }
                    false => {
                        f.stating(format_args!(
                            "`{first}` and `{second}` both match `{value}`, in one arm"
                        ));
                        f.stating("an arm's alternatives match no value in common");
                        f.stating(format_args!("write one of them to leave `{value}` out"));
                    }
                }
            }
            Error::MatrixStructHead {
                head,
                scrutinee,
                reduced,
            } => {
                f.text("pattern mismatch");
                f.stating(format_args!(
                    "a `{head}` pattern matches a value of that structure"
                ));
                f.stating(format_args!(
                    "scrutinee: {}",
                    reducing(scrutinee, reduced, spelling)
                ));
                if !readable(reduced.held()) {
                    f.stating("which is not known here to be a structure");
                }
            }
            Error::MatrixTupleArity {
                written,
                fields,
                scrutinee,
                reduced,
            } => {
                f.text("pattern mismatch");
                let tuple = matches!(&**reduced.held(), Subterm::TupleType(_));
                match written {
                    0 => f.stating("`()` matches the value of `{}`"),
                    // How many fields the pattern has is nothing against a value that has none.
                    _ if !tuple => f.stating("a tuple pattern matches a tuple"),
                    1 => f.stating("a tuple pattern of 1 field matches a tuple of 1 field"),
                    _ => f.stating(format_args!(
                        "a tuple pattern of {written} fields matches a tuple of as many"
                    )),
                }
                f.stating(format_args!(
                    "scrutinee: {}",
                    reducing(scrutinee, reduced, spelling)
                ));
                match &**reduced.held() {
                    Subterm::TupleType(_) if *written > 0 => {
                        f.stating("write a pattern for every field, `_` for one it does not read");
                    }
                    // A type stuck on a variable or on a call names no shape, and without this line the refusal states the pattern's own rule and nothing against it.
                    _ if !readable(reduced.held()) => {
                        f.stating("which does not reduce to a tuple type");
                    }
                    _ if !tuple && *written > 0 => match fields {
                        Some(fields) => {
                            f.stating("a structure is no tuple, and is matched by its fields");
                            if !fields.is_empty() {
                                f.stating(format_args!("fields in order: {}", codes(fields)));
                            }
                        }
                        None => f.stating("which is no tuple type"),
                    },
                    _ => {}
                }
            }
            Error::MatrixLiteralColumn {
                pattern,
                literal,
                scrutinee,
                reduced,
                instead,
            } => {
                f.text("no literal pattern");
                f.stating(match literal {
                    WrittenLiteral::Numeral => {
                        format!(
                            "`{pattern}` takes a `Nat`, a `Byte` or a `Bool` apart by its value"
                        )
                    }
                    WrittenLiteral::Signed => {
                        format!("`{pattern}` takes an `Int` apart by its value")
                    }
                    WrittenLiteral::Successor => {
                        format!("`{pattern}` takes a `Nat` apart by its predecessor")
                    }
                    WrittenLiteral::Character => {
                        format!(
                            "`{pattern}` takes a `Nat`, a `Byte` or a `Char` apart by its value"
                        )
                    }
                    WrittenLiteral::String => {
                        format!("`{pattern}` takes a `Str` apart by its bytes")
                    }
                });
                f.stating(format_args!(
                    "scrutinee: {}",
                    reducing(scrutinee, reduced, spelling)
                ));
                match instead {
                    Some(instead) => f.stating(format_args!(
                        "a pattern on an `Int` is written with its sign: `{instead}`"
                    )),
                    None => f.stating("match a natural the value gives, or test it in a guard"),
                }
            }
            Error::MatrixByteSuccessor { successor } => {
                f.text("no successor pattern");
                f.stating(format_args!(
                    "`{successor}` peels a successor, and a `Byte` has none to peel"
                ));
                f.stating("write the byte's literals beside `_`");
            }
            // A name a program wrote is reported by the reason the lowering filed for it, in that value's own words, so a misspelled name reads the same whichever stage refuses for it.
            Error::UnboundVariable { why: Some(why), .. } => why.say(f),
            Error::UnboundVariable { term, why: None } => {
                f.text("unknown name");
                f.stating(format_args!("`{}` is not in scope", term.spelled(spelling)));
            }
            Error::CannotInfer => {
                f.text("undetermined type");
                f.stating("the type of this expression cannot be inferred");
            }
            Error::PostponedCheck { expected, watching } => {
                f.text("undetermined type");
                f.stating("the expected type of this expression never gained structure");
                f.stating(format_args!(
                    "expected: {}",
                    Code(expected.spelled(spelling))
                ));
                if !watching.is_empty() {
                    let named = watching.iter().map(named).collect::<Vec<_>>();
                    f.stating(format_args!("never solved: {}", named.join(", ")));
                    supplied(f, watching);
                }
            }
            Error::PostponedConversion {
                this,
                that,
                watching,
                under_refinements,
            } => {
                let this = this.spelled(spelling).to_string();
                let that = that.spelled(spelling).to_string();
                // Two bare holes name nothing a reader can act on; the metavariables that never solved are then the whole message.
                let both_bare = this == "?" && that == "?";
                f.text("undecided conversion");
                if !(both_bare && !watching.is_empty()) {
                    f.stating(format_args!("between: {}", Code(&this)));
                    f.stating(format_args!("and: {}", Code(&that)));
                }
                if !watching.is_empty() {
                    let named = watching.iter().map(named).collect::<Vec<_>>();
                    f.stating(format_args!("never solved: {}", named.join(", ")));
                    supplied(f, watching);
                }
                if *under_refinements {
                    f.stating("what is tested around the goal refines it");
                    f.stating("a solution holding only under that is never committed");
                }
            }
            Error::AmbiguousSpines {
                watched,
                one,
                another,
            } => {
                f.text("ambiguous argument");
                f.stating(format_args!(
                    "two types each give {} a value, and the values differ",
                    named(watched)
                ));
                f.stating(format_args!("one: {}", Code(one.spelled(spelling))));
                f.stating(format_args!("another: {}", Code(another.spelled(spelling))));
                f.stating("write it to say which is meant");
            }
            Error::BangRegionUndetermined => {
                f.text("undetermined monad");
                f.stating("the monad of this region was never determined");
                f.stating("`!` sequences in its region's monad, read from the region's type");
                f.stating("annotate the enclosing result type to fix the monad");
            }
            Error::BangRegionNotAMonad {
                region,
                reduced,
                sequencing,
            } => {
                f.text("not a monad");
                f.stating(format_args!(
                    "region: {}",
                    reducing(region, reduced, spelling)
                ));
                f.stating("`!` sequences in its region's monad, read from the region's type");
                f.stating("a function whose result is not a monad has nowhere to sequence one");
                if let Some(sequencing) = sequencing {
                    f.stating(format_args!(
                        "one whose result is {} sequences this one",
                        Code(sequencing.spelled(spelling))
                    ));
                }
            }
            Error::BangOutsideAFunction => {
                f.text("`!` outside a function");
                f.stating("`!` runs in the body of a function or of a test");
                f.stating("it runs in a program's final term too");
                f.stating("a top-level value and a witness's value hold none");
                f.stating("write the value as a function, `def name() -> T => …;`, and call it");
            }
            Error::OperatorUndefined { symbol, type_ } => {
                f.text("undefined operator");
                f.stating(format_args!(
                    "`{symbol}` is not defined for the type {}",
                    type_.spelled(spelling)
                ));
            }
            // A bound is the procedure's that proves one, and its report reads alike wherever it stands: the headline and what was asked are the fault's, and the place says only whose bound it is and how it is written there.
            Error::UndischargedBound {
                slot,
                bound,
                reduct,
                refuted,
                asked_for,
                refusal,
            } => {
                let ArgumentSlot { callee, binder, .. } = &**slot;
                let bound = bound.spelled(spelling);
                f.text("undischarged bound");
                // `prove()` names no bound its author wrote: what was asked is the claim, which the next line says.
                if !asked_for {
                    f.stating(format_args!(
                        "{} was not discharged",
                        slot.named("bound", spelling)
                    ));
                }
                match reduct {
                    // An inductive proposition as written reduces to itself, and a report that said so would say the bound twice.
                    Some(reduct)
                        if reduct.shown.spelled(spelling).to_string() != bound.to_string() =>
                    {
                        f.stating(format_args!(
                            "nothing discharged `{bound}`, which reduces to `{}`",
                            reduct.shown.spelled(spelling)
                        ));
                    }
                    _ => f.stating(format_args!("nothing discharged `{bound}`")),
                }
                if let Some(whole) = reduct.as_ref().and_then(|reduct| reduct.whole.as_ref()) {
                    // The line says of its own term what a report says of all of its terms together where a printer declined one, so the term is spelled apart from them.
                    let apart = Rc::new(
                        spelling
                            .as_ref()
                            .clone()
                            .for_reader(spelling.reader().clone()),
                    );
                    let whole = whole.spelled(&apart).to_string();
                    // Told for what a call its reader may not open comes to, where it is no longer than the source line a report quotes whole. A longer one is as a rule a declaration opened to its helpers, which buries what follows; where it is a closed value instead, what it differs in goes untold.
                    if whole.chars().count() <= MAX_LINE_WIDTH {
                        f.stating(
                            "what the compiler computes it to, which no program writes here:",
                        );
                        f.stating(format_args!("  `{whole}`"));
                    }
                }
                // A bound false as written that no fact in scope speaks to is said false by the line above: what the search could not decide, and a proof to write in its place, would mislead. Where facts were read, the search's account of them stays, a contradiction among them being a way the bound holds. A witness is still never called.
                let false_alone = *refuted
                    && refusal
                        .as_ref()
                        .is_none_or(|refusal| refusal.considered().is_empty());
                if false_alone {
                    if let Callee::Witness { .. } = callee {
                        witness_never_called(f);
                    }
                    return;
                }
                if let Some(refusal) = refusal {
                    refused(f, refusal, spelling);
                }
                // A bound the search read facts for, or found values breaking, is one a guard can decide, so the way out named first is that guard, written as the decision the bound asks for where it is one. One it read nothing in, or decided nothing of, has the written proof alone, and so has a member of two values that nothing decides.
                let searched = refusal.as_ref().is_some_and(|refusal| {
                    let read = !refusal.considered().is_empty()
                        || matches!(refusal.conclusion(), Conclusion::Counterexample(values) if !values.is_empty())
                        || matches!(
                            refusal.conclusion(),
                            Conclusion::Unvalued | Conclusion::OutOfCases(_)
                        )
                        || refusal.case().is_some()
                        || refusal.cases_ran_out().is_some();

                    let in_part = refusal.member().is_some() || refusal.case().is_some();

                    read && (!in_part || refusal.goal().is_some())
                });
                let decision = refusal
                    .as_ref()
                    .and_then(|refusal| refusal.goal())
                    .map(|goal| goal.spelled(spelling).to_string());
                let guard = |before: &str| match &decision {
                    Some(decision) => format!("guard the {before} with `{decision}`"),
                    None => format!("decide the bound with a guard before the {before}"),
                };
                let guarded = |f: &mut Said, before: &str| {
                    if searched {
                        f.stating(guard(before));
                    }
                };
                let or = if searched { "or " } else { "" };
                match callee {
                    // A literal's slot is a field, written in braces under `@`.
                    Callee::Structure(name) => {
                        guarded(f, "literal");
                        f.stating(format_args!(
                            "{or}{}",
                            written_hidden(&spelling.symbol(name), binder.as_deref())
                        ));
                    }
                    Callee::Function(_) if *asked_for => {
                        guarded(f, "call");
                        f.stating(format_args!("{or}write a proof in place of the call"));
                    }
                    Callee::Function(func) => {
                        guarded(f, "call");
                        f.stating(format_args!(
                            "{or}supply it explicitly, {}",
                            slot.call(func, spelling)
                        ));
                    }
                    // An operator has no argument list to write the bound into, so the report names the two places it can be established: a guard before the operation, or the method call the operator stands for — with its type argument first, since a leading `@` fills that slot and not the bound.
                    Callee::Operator { method, .. } => {
                        f.stating("an operator takes no written arguments");
                        f.stating(guard("operation"));
                        f.stating(format_args!(
                            "or call `{}(@T, a, b, @proof)`",
                            spelling.symbol(method)
                        ));
                    }
                    Callee::Constructor { .. } => {
                        guarded(f, "call");
                        f.stating(format_args!("{or}supply it explicitly"));
                    }
                    // A head the program gave no name to: a computed function. There is nothing to quote, so the advice names the place rather than a callee it cannot spell.
                    Callee::Anonymous => {
                        guarded(f, "call");
                        f.stating(format_args!("{or}supply it explicitly at the call site"));
                    }
                    Callee::Witness { .. } => witness_never_called(f),
                }
            }
            // A value or a type no argument and no expected type determined: unification's, which is a different fault from a bound with a different remedy.
            Error::UninferredImplicit {
                slot,
                type_,
                unread,
            } => {
                let ArgumentSlot { callee, binder, .. } = slot;
                let type_ = type_.spelled(spelling);
                let undetermined = |f: &mut Said, by: &str| match unread {
                    Some(unread) => unread.say(f, binder.as_deref(), spelling),
                    None => f.stating(format_args!("no {by} or expected type determined it")),
                };
                match callee {
                    // A literal has fields where a call has arguments, written in braces under `@`.
                    Callee::Structure(name) => {
                        let name = spelling.symbol(name);
                        f.text("uninferred field");
                        f.stating(format_args!(
                            "{} was not inferred",
                            slot.named("hidden field", spelling)
                        ));
                        undetermined(f, "field");
                        f.stating(format_args!("its type: {}", Code(&type_)));
                        f.stating(written_hidden(&name, binder.as_deref()));
                    }
                    Callee::Function(func) => {
                        f.text("uninferred argument");
                        f.stating(format_args!("{} was not inferred", slot.said(spelling)));
                        undetermined(f, "argument");
                        f.stating(format_args!("its type: {}", Code(&type_)));
                        f.stating(format_args!(
                            "supply it explicitly, {}",
                            slot.call(func, spelling)
                        ));
                    }
                    // An operator takes no written arguments, so the slot is written through the method call it stands for.
                    Callee::Operator { method, .. } => {
                        f.text("uninferred argument");
                        f.stating(format_args!("{} was not inferred", slot.said(spelling)));
                        undetermined(f, "argument");
                        f.stating(format_args!("its type: {}", Code(&type_)));
                        f.stating("an operator takes no written arguments");
                        f.stating(format_args!(
                            "write it in a call of `{}`",
                            spelling.symbol(method)
                        ));
                    }
                    Callee::Constructor { .. } | Callee::Anonymous | Callee::Witness { .. } => {
                        let said = match callee {
                            Callee::Witness { .. } => slot.named("implicit parameter", spelling),
                            _ => slot.said(spelling),
                        };
                        f.text("uninferred argument");
                        f.stating(format_args!("{said} was not inferred"));
                        undetermined(f, "argument");
                        f.stating(format_args!("its type: {}", Code(&type_)));
                        match callee {
                            Callee::Witness { .. } => witness_never_called(f),
                            Callee::Anonymous => f.stating("supply it explicitly at the call site"),
                            _ => f.stating("supply it explicitly"),
                        }
                    }
                }
            }
            Error::ImplicitAtOtherSort {
                slot,
                given,
                proposition,
            } => {
                let slot = slot.said(spelling);
                let (given_as, taken_as, declared) = match proposition {
                    true => ("proposition", "type", "Type"),
                    false => ("type", "proposition", "Prop"),
                };
                f.text("sort mismatch");
                f.stating(format_args!(
                    "a {given_as} was given where {slot} takes a {taken_as}"
                ));
                f.stating(format_args!("given: {}", Code(given.spelled(spelling))));
                f.stating(format_args!(
                    "no {given_as} stands where a `{declared}` is declared"
                ));
            }
            Error::DomainNeverDetermined { binder } => {
                let (parameter, written) = match binder {
                    None => ("a parameter".to_string(), "_"),
                    Some(binder) => (format!("the parameter `{binder}`"), binder.as_str()),
                };
                f.text("undetermined type");
                f.stating(format_args!("the type of {parameter} was never determined"));
                f.stating("its annotation, its body or the type expected there would say it");
                f.stating("none of them does");
                f.stating(format_args!(
                    "annotate the parameter, `({written}: T) => ...`"
                ));
            }
            Error::WitnessMemberNeverStated => {
                f.text("unstated member");
                f.stating("this lambda writes `use _` and nothing states the member");
                f.stating("a `use` member holds a place, typed by the expected function type");
                f.stating("this lambda has none");
                f.stating("write it with its types: `let f(use C(A), ...) -> ... => ...`");
            }
            Error::HiddenMemberOutOfOrder {
                written,
                slot,
                binder,
            } => {
                let mark = |plicity: &Plicity| match plicity {
                    Plicity::Witness => "use",
                    Plicity::Implicit | Plicity::Explicit => "@",
                };
                let placeholder = match slot {
                    Plicity::Witness => "use _",
                    Plicity::Implicit | Plicity::Explicit => "@_",
                };
                let (written, slot) = (mark(written), mark(slot));
                let stands = match binder {
                    None => format!("a `{slot}` member"),
                    Some(binder) => format!("the `{slot}` member `{binder}`"),
                };
                f.text("member out of order");
                f.stating(format_args!(
                    "a `{written}` member is written where {stands} stands"
                ));
                f.stating("hidden members are written in order from the first of their run");
                f.stating("the rest of the run may be left out");
                f.stating(format_args!(
                    "write `{placeholder}` first to have that one filled"
                ));
            }
            Error::NoHiddenParameter { callee, written } => {
                let written = match written {
                    Plicity::Witness => "use",
                    Plicity::Implicit | Plicity::Explicit => "@",
                };
                f.text("surplus member");
                f.stating(format_args!(
                    "{} takes no `{written}` argument",
                    callee.phrase(spelling)
                ));
                f.stating("write it with no mark");
            }
            Error::HiddenMemberWithoutSlot { written } => {
                let written = match written {
                    Plicity::Witness => "use",
                    Plicity::Implicit | Plicity::Explicit => "@",
                };
                f.text("surplus member");
                f.stating(format_args!("this `{written}` member has no slot"));
                f.stating("hidden members are written before the plain member they precede");
                f.stating("every hidden slot there is already written or left out");
            }
            Error::DeclarationCycle { members, needs } => {
                let named = members
                    .iter()
                    .map(|member| member.spelled(spelling))
                    .collect::<Vec<_>>();
                f.text("declaration cycle");
                f.stating(format_args!("{} need one another", series(&named, "and")));
                f.stating("each reads another before it can be checked, so none can be first");
                for need in needs {
                    f.stating(need.said(spelling));
                }
                f.stating("definitions and witnesses may need one another");
                f.stating("types may too, where all are of one kind");
                f.stating("a type and a definition or a witness may not");
            }
            // Erasure's words for the same cycle (`curios-erase`'s `EvaluationCycle`), so the rule reads alike whichever stage meets it first.
            Error::EvaluationCycle { members, filled } => {
                f.text("evaluation cycle");
                let quoted = members
                    .iter()
                    .map(|name| format!("`{}`", spelling.symbol(name)))
                    .collect::<Vec<_>>();
                let listed = series(&quoted, "and");
                match members.len() {
                    1 => {
                        f.stating(format_args!(
                            "{listed} evaluates itself as it is initialized"
                        ));
                        f.stating("a value may mention itself only under a lambda");
                        f.stating("there it is computed the first time it is read");
                    }
                    _ => {
                        f.stating(format_args!(
                            "{listed} evaluate each other as they are initialized"
                        ));
                        f.stating("values may mention one another only under a lambda");
                        f.stating("there each is computed the first time it is read");
                    }
                }
                if let Some(named) = filled {
                    let named = spelling.symbol(named);
                    f.stating("the compiler filled in this mention, which is not in the text");
                    f.stating(format_args!("give `{named}` a parameter"));
                }
            }
            Error::IndexedByItsGroup { name, member } => {
                f.text("indexed by its recursion");
                f.stating(format_args!(
                    "`{}` is indexed by `{}`, which needs it in turn",
                    spelling.symbol(name),
                    spelling.symbol(member)
                ));
                f.stating("a type's parameters and indices name nothing of its own recursion");
            }
            Error::TypeNeedsItsRecursion { member, witness } => {
                f.text("declaration cycle");
                match witness {
                    Some((concept, key)) => {
                        f.stating(format_args!(
                            "this type needs the witness of `{}` for the {} `{}`",
                            spelling.symbol(concept),
                            key_noun(key),
                            key.spelled(spelling)
                        ));
                        f.stating("that witness needs the declaration this type is written for");
                        f.stating("a type may not need a witness that needs its declaration");
                    }
                    None => {
                        f.stating(format_args!(
                            "this type needs `{}`, whose own type is not settled before it",
                            spelling.symbol(member)
                        ));
                        f.stating(
                            "the types of their recursion need one another, so none can be first",
                        );
                        f.stating("declarations may need one another, and their types may not");
                    }
                }
            }
            // A key an open argument holds, a witness standing where the argument would key it: the argument is what is owed, said as an uninferred one is.
            Error::NoWitness {
                goal,
                callee,
                role,
                near: Some(Near::Open(open)),
                ..
            } => {
                let needed = needed_by(callee, role.as_deref(), spelling);
                f.text("uninferred argument");
                f.stating(format_args!(
                    "the {} argument of the witness wanted, {}, was not inferred",
                    ordinal(open.position),
                    Code(goal.spelled(spelling))
                ));
                let heads = open
                    .answered
                    .heads()
                    .iter()
                    .map(|head| match head {
                        HeadKey::Nominal(name) => spelling.symbol(name),
                        head => head.to_string(),
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                f.stating(format_args!(
                    "a witness stands for `{}({heads})`",
                    spelling.symbol(&open.concept)
                ));
                f.stating(needed);
                if let Callee::Function(func) = &**callee {
                    f.stating(format_args!(
                        "supply it explicitly, `{}(@...)`",
                        spelled_mention(func, spelling)
                    ));
                }
            }
            Error::NoWitness {
                goal,
                keyed,
                callee,
                role,
                need,
                near,
                guessed,
                derivable,
            } => {
                let needed = needed_by(callee, role.as_deref(), spelling);
                let written = match need {
                    Some(Need::Embedding(diagnosis)) => diagnosis.goal.as_deref(),
                    _ => None,
                };
                f.text("no witness");
                // The goal an embedding's report wrote is what its reader wrote, and what was looked up is the goal's own key.
                let wanted = match (written, keyed) {
                    (Some(written), _) => Code(written.spelled(spelling)).to_string(),
                    (None, Some(keyed)) => reducing(goal, keyed, spelling),
                    (None, None) => Code(goal.spelled(spelling)).to_string(),
                };
                f.stating(format_args!("wanted: {wanted}"));
                if let Some(guessed) = guessed {
                    let Guessed {
                        parameter,
                        function,
                        bound,
                        concept,
                    } = &**guessed;
                    f.stating(format_args!(
                        "`{parameter}` was taken as {}",
                        Code(function.spelled(spelling))
                    ));
                    f.stating("nothing in this statement says which argument is the value");
                    f.stating("so the last one was taken");
                    if let Some(name) = bound {
                        f.stating(format_args!(
                            "give `{}` a type to say it",
                            spelling.label(name)
                        ));
                        if let Some(concept) = concept {
                            f.stating(format_args!(
                                "or have `{}` ask for a witness over `{parameter}` alone",
                                spelling.symbol(concept)
                            ));
                        }
                    }
                }
                if let Some(Near::Labeled(diagnosis)) = near {
                    // A tuple shape is the only identity a twin can drop, so the sentence names labels and nothing decides between two of them: `diagnose_shape` bares tuple labels alone and answers `None` when that leaves the key unchanged.
                    let ShapeDiagnosis {
                        wanted,
                        bare,
                        declarable,
                    } = &**diagnosis;
                    f.stating("labels are part of the type");
                    f.stating(format_args!(
                        "the witness for {} does not cover {}",
                        Code(bare),
                        Code(wanted)
                    ));
                    f.stating("name a struct for the labeled product");
                    if *declarable {
                        f.stating("or declare the witness for this shape");
                    }
                }
                match need {
                    None => f.stating(needed),
                    Some(Need::Joining(joining)) => {
                        f.stating(needed);
                        f.stating(format_args!(
                            "`{}` joins two texts",
                            joining.concat.spelled(spelling)
                        ));
                        f.stating(format_args!(
                            "`{}` builds a text from a format",
                            joining.render.spelled(spelling)
                        ));
                    }
                    Some(Need::Closing(type_)) => {
                        f.stating("a program ends in an action, such as an `Io({})`");
                        f.stating("a `Program` witness is what runs it");
                        f.stating(format_args!(
                            "this one's type is {}",
                            Code(type_.spelled(spelling))
                        ));
                        // A function is a call not finished: the arguments it still takes are what is missing.
                        if matches!(&**type_.held(), Subterm::FuncType(_)) {
                            f.stating("it is a function still to be called with what it takes");
                        }
                    }
                    Some(Need::Testing(type_)) => {
                        f.stating("a program ends in an action, such as an `Io({})`");
                        f.stating("a `Program` witness is what runs it");
                        f.stating(format_args!(
                            "this one's type is {}",
                            Code(type_.spelled(spelling))
                        ));
                        f.stating("a description of a test is declared: `test name => ...;`");
                        f.stating("`curios test` runs it");
                    }
                    Some(Need::Embedding(diagnosis)) => {
                        let source = diagnosis.source.spelled(spelling).to_string();
                        let target = diagnosis.target.spelled(spelling);
                        let article = article(&source);
                        // An action a `!` runs is sequenced in its region, and one a `Monad/lift` written out embeds is no sequencing.
                        match diagnosis.sequenced {
                            true => f.stating(format_args!(
                                "needed to sequence {article} {} action in this {} region",
                                Code(&source),
                                Code(&target)
                            )),
                            false => f.stating(format_args!(
                                "needed to embed {article} {} action in this {} region",
                                Code(&source),
                                Code(&target)
                            )),
                        }
                        let taken = |f: &mut Said, passages: &[Passage]| {
                            for passage in passages {
                                f.stating(format_args!(
                                    "{}, which this region sequences",
                                    passage_said(passage, spelling)
                                ));
                            }
                        };
                        if let Some(premise) = &diagnosis.premise {
                            f.stating("an embedding of a variable is a premise, taken where that is bound");
                            f.stating(format_args!("take `use {}`", premise.spelled(spelling)));
                        }
                        match diagnosis.offer.as_deref() {
                            None => {}
                            Some(Offer::Nowhere) => {
                                f.stating(format_args!("{} is not a monad", Code(&source)));
                                f.stating("it has no `Monad` witness, so no embedding out of it can exist");
                            }
                            Some(Offer::Elsewhere { family, passages }) => {
                                taken(f, passages);
                                f.stating(format_args!(
                                    "a region whose own type is {} sequences it",
                                    Code(family.spelled(spelling))
                                ));
                            }
                            Some(Offer::Within {
                                action,
                                region,
                                passages,
                            }) => {
                                f.stating(format_args!(
                                    "they are apart in one argument: {} in the action, {} in this region",
                                    Code(action.spelled(spelling)),
                                    Code(region.spelled(spelling))
                                ));
                                f.stating("no embedding turns one into the other, so convert the action first");
                                taken(f, passages);
                            }
                        }
                        if !diagnosis.chain.is_empty() {
                            // One fact: the heading, and each embedding it heads on a line beneath it.
                            f.stating(format_args!(
                                "declared embeddings chain from {} to {}:",
                                Code(&source),
                                Code(&target)
                            ));
                            for (pair, module) in &diagnosis.chain {
                                let module = declaring_module(module);
                                f.text(format_args!("\n  `Lift{pair}`, declared in {module}"));
                            }
                            f.stating("embeddings never chain automatically");
                            f.stating(format_args!(
                                "declare one that goes all the way: `Lift({source}, {target})`"
                            ));
                            f.stating("it is declared beside either of the two monads");
                        }
                    }
                }
                if let Some(Near::Declared(standing)) = near {
                    f.stating(format_args!(
                        "one is declared in {}:",
                        declaring_module(&standing.module)
                    ));
                    f.text(format_args!(
                        "\n  {}",
                        Code(standing.declared.spelled(spelling))
                    ));
                    // A guess told above is why it does not fit, and names the argument.
                    if guessed.is_none() {
                        f.stating(match standing.open {
                            true => {
                                "it waits for a part of what is wanted that nothing here settles"
                            }
                            false => "it does not fit what is wanted here",
                        });
                    }
                    if let Some((position, [wanted, declared])) = &standing.apart
                        && guessed.is_none()
                    {
                        let sides =
                            [("wanted", wanted), ("declared", declared)].map(|(side, term)| {
                                format!("{side}: {}", Code(term.spelled(spelling)))
                            });
                        let heading = format!("they part in the {} argument:", ordinal(*position));
                        listed(f, &heading, &sides);
                    }
                }
                match derivable {
                    None => {}
                    Some(Derivable::Whole) => f.stating(format_args!(
                        "derive one with `satisfy {} {{ .. }}`",
                        goal.spelled(spelling)
                    )),
                    Some(Derivable::Applied) => {
                        f.stating("derive one with a `satisfy` whose body is `{ .. }`")
                    }
                }
            }
            Error::Goal {
                scope,
                goal,
                solution,
            } => {
                // Rendered as a one-element batch so the safety-net spelling and the compile path's [`Error::Goals`] can never drift; this form carries no occurrence extent or candidates of its own.
                // Its reader position is the enclosing `InDeclaration`'s and `InScope`'s, which the spelling handed here already stands at.
                let reader = spelling.reader();
                let report = GoalReport::new(
                    None,
                    reader.owner,
                    Rc::clone(&reader.witnesses),
                    scope.clone(),
                    (**goal).clone(),
                    solution.as_deref().cloned(),
                );
                f.extend(goal_said(&report, spelling));
            }
            // A batch of goals is a report each, which `Display` and `Error::reports` make; said as one, each goal's line and facts follow the last's.
            Error::Goals(reports) => {
                for report in reports {
                    let spelling = Rc::new(
                        spelling
                            .as_ref()
                            .clone()
                            .for_reader(report.reader())
                            .naming_members(&report.members),
                    );
                    f.extend(goal_said(report, &spelling));
                }
            }
            Error::DuplicateWitness {
                concept,
                key,
                first,
                second,
                ..
            } => {
                let noun = key_noun(key);
                // One clause when both sit in the same module, which is the common case while a program is being written: naming that module twice reads as two coordinates and is one. The carets on each declaration are what separate them.
                let where_ = match first == second {
                    true => format!("both are declared in {}", declaring_module(first)),
                    false => format!(
                        "one is declared in {}, another in {}",
                        declaring_module(first),
                        declaring_module(second)
                    ),
                };
                f.text("duplicate witness");
                f.stating(format_args!(
                    "`{}` has two witnesses for the {noun} `{}`",
                    spelling.symbol(concept),
                    key.spelled(spelling)
                ));
                f.stating(where_);
                f.stating(format_args!(
                    "every concept-{noun} pair has at most one witness, program-wide"
                ));
            }
            Error::OrphanWitness {
                concept,
                key,
                witness,
            } => {
                let noun = key_noun(key);
                f.text("orphan witness");
                f.stating(format_args!(
                    "a witness of `{}` for the {noun} `{}` is declared in {}",
                    spelling.symbol(concept),
                    key.spelled(spelling),
                    declaring_module(witness)
                ));
                f.stating("a witness is declared where its concept is");
                f.stating(format_args!("or where a type in its {noun} is"));
            }
            Error::AmbiguousWitness {
                goal,
                first,
                second,
                reached,
            } => {
                f.text("ambiguous witness");
                f.stating(format_args!("wanted: {}", Code(goal.spelled(spelling))));
                match second {
                    Some(second) => {
                        f.stating(
                            "two premises hold it as a superclass, neither nearer than the other",
                        );
                        f.stating(format_args!(
                            "they are `use {}` and `use {}`",
                            first.spelled(spelling),
                            second.spelled(spelling)
                        ));
                    }
                    None => {
                        f.stating(
                            "one premise holds it by two paths, neither nearer than the other",
                        );
                        f.stating(format_args!("it is `use {}`", first.spelled(spelling)));
                    }
                }
                let [one, another] = reached
                    .each_ref()
                    .map(|reached| reached.spelled(spelling).to_string());
                match one == another {
                    true => f.stating(format_args!("both paths reach {}", Code(one))),
                    false => f.stating(format_args!(
                        "the paths reach {} and {}, which are one by conversion",
                        Code(one),
                        Code(another)
                    )),
                }
            }
            Error::CyclicSuperclass { concept } => {
                f.text("superclass cycle");
                f.stating(format_args!(
                    "the concept `{}` is on a cycle of superclasses",
                    spelling.symbol(concept)
                ));
                f.stating("`use` fields form no cycle");
            }
            Error::UnknownSuperclass { concept, target } => {
                let target = target.spelled(spelling);
                f.text("not a concept");
                f.stating(format_args!(
                    "the concept `{}` names `{target}` as a superclass",
                    spelling.symbol(concept)
                ));
                f.stating(format_args!("`{target}` is no concept application"));
            }
            Error::SuperclassOfPremise {
                concept,
                held,
                premise,
            } => {
                f.text("superclass already taken");
                f.stating(format_args!(
                    "the concept `{}` holds {} as a superclass",
                    spelling.symbol(concept),
                    Code(held.spelled(spelling))
                ));
                f.stating(format_args!(
                    "the premise {} it takes answers it already",
                    Code(premise.spelled(spelling))
                ));
                f.stating("a concept holds no copy of a dictionary it takes");
            }
            Error::PremiseWrittenAfter { premise } => {
                f.text("premise written after its use");
                f.stating(format_args!(
                    "this type needs the premise {}, which is written after it",
                    Code(premise.spelled(spelling))
                ));
                f.stating("a parameter or a field reads only the ones before it");
            }
            Error::InvalidWitnessHead { position, head } => {
                f.text("unkeyed witness");
                f.stating(format_args!(
                    "parameter {} of its concept reduces to {}",
                    position + 1,
                    Code(head.spelled(spelling))
                ));
                f.stating("the head has to be an `induct`, a `struct` or an intrinsic type");
                f.stating("a tuple type will do too");
            }
            Error::WitnessKeyNotSpelled {
                concept,
                key,
                spelled,
            } => {
                let noun = key_noun(key);
                let key = key.spelled(spelling);
                f.text("key not spelled");
                f.stating(format_args!(
                    "this witness of `{}` is for the {noun} `{key}`",
                    spelling.symbol(concept)
                ));
                f.stating(format_args!("its signature does not spell that {noun}"));
                f.stating("a witness is known by its key before any declaration is checked");
                f.stating("so each parameter of its concept is written as the type it is");
                f.stating("a declared type will do, applied or not, and so will a name for one");
                f.stating("so will a tuple type, or a function to an applied type");
                if let Some(spelled) = spelled {
                    f.stating(format_args!(
                        "as it is written, it would be keyed at `{}`",
                        spelled.spelled(spelling)
                    ));
                }
                f.stating(format_args!(
                    "write `{key}` where the signature computes it"
                ));
            }
            Error::ParameterlessWitnessConcept { concept } => {
                f.text("unkeyed witness");
                f.stating(format_args!(
                    "the concept `{}` has no parameters to key on",
                    spelling.symbol(concept)
                ));
                f.stating("a global witness keys on its concept's parameter heads");
                f.stating("supply a parameterless concept through a local `use` binder");
            }
            Error::WitnessNotAConcept { found } => {
                f.text("not a concept");
                f.stating("this witness witnesses no concept");
                f.stating(format_args!("found: {}", Code(found.spelled(spelling))));
            }
            Error::WitnessHeadNotAConcept { written } => {
                f.text("not a concept");
                f.stating(format_args!(
                    "{} applies a head that is no concept",
                    Code(written.spelled(spelling))
                ));
                f.stating("a `satisfy` names its concept, as in `satisfy Show(Point) { ... }`");
            }
            Error::UseParameterNotAConcept { found, proposition } => {
                f.text("not a concept");
                f.stating("the type of a `use` parameter is a concept application");
                f.stating(format_args!("found: {}", Code(found.spelled(spelling))));
                if *proposition {
                    f.stating("a proof is discharged through an implicit parameter");
                    f.stating("write `@` in place of `use`");
                }
            }
            Error::ImplicitConceptMemberUnfillable { found } => {
                f.text("unfillable parameter");
                f.stating("no later type mentions this `@` parameter, so nothing fills it");
                f.stating(format_args!("found: {}", Code(found.spelled(spelling))));
                f.stating("an `@` parameter is inferred from the types after it");
                f.stating("resolution fills only `use` parameters");
                f.stating("to have it resolved, write `use` in place of `@`");
                f.stating("to have it passed, write no mark");
            }
            Error::NonRegularWitnessPremise { premise } => {
                f.text("non-regular premise");
                f.stating(format_args!("premise: {}", Code(premise.spelled(spelling))));
                f.stating("a premise has to be smaller than the concept its witness is of");
                f.stating("it uses only the witness's parameters, and none more often");
                f.stating("it has fewer nodes in all");
            }
            Error::UnweighedWitnessPremise { premise } => {
                f.text("unweighed premise");
                f.stating(format_args!("premise: {}", Code(premise.spelled(spelling))));
                f.stating("a call, a `match`, a field read or an operation stands in it");
                f.stating("that computes over the witness's own parameter");
                f.stating("a premise is weighed where the witness is declared");
                f.stating("what that comes to is known only where the witness is used");
            }
            Error::WitnessParameterLeftOpen { parameter, head } => {
                let parameter = Code(parameter.spelled(spelling)).to_string();
                let head = Code(head.spelled(spelling));
                f.text("unanswerable witness");
                f.stating(format_args!("declared at: {head}"));
                f.stating(format_args!("no goal says what {parameter} is"));
                f.stating("a goal gives a parameter where the type has one answer for it");
            }
            Error::ExplicitWitnessParam => {
                f.text("explicit witness parameter");
                f.stating("a witness's parameters are implicit, `@`, or `use` premises");
                f.stating("nothing supplies explicit arguments during resolution");
            }
            Error::MissingArmNotImpossible { tag } => {
                f.text("missing arm");
                f.stating(format_args!("no arm matches `{tag}`"));
                f.stating("its indices are not provably impossible at the scrutinee's");
                f.stating("write the arm");
            }
            Error::ByteLiteralOutOfRange { value } => {
                f.text("literal out of range");
                f.stating(format_args!("`{value}` is no `Byte`"));
                f.stating("a `Byte` is 0 through 255");
            }
            Error::BoolLiteralOutOfRange { value } => {
                f.text("literal out of range");
                f.stating(format_args!("`{value}` is no `Bool`"));
                f.stating("a `Bool` is 0 or 1");
            }
            Error::FltLiteralOutOfRange { value } => {
                f.text("literal out of range");
                f.stating(format_args!(
                    "`{value}` overflows the finite range of `Flt`"
                ));
            }
            Error::Poisoned => {
                f.text("refused dependency");
                f.stating("what a refused declaration declares was needed");
            }
            Error::Unfinished => {
                f.text("unfinished declaration");
                f.stating("a declaration that has not elaborated was read");
            }
            Error::Undecided => {
                f.text("undecided");
                f.stating("a term here waits for what nothing has decided yet");
            }
            Error::CaseNotShown => {
                f.text("case not shown");
                f.stating("a case of a match written for a claim is not shown");
            }
            Error::Pending(_) => {
                panic!("a refusal's report is built where it is reported, before it is said")
            }
            // A wrapper says what it wraps, and what it adds of its own after.
            Error::InDeclaration { error, .. }
            | Error::Located { error, .. }
            | Error::InScope { error, .. } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
            }
            Error::InArms { arms, error } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                arms_note(f, arms, spelling);
            }
            Error::CheckedAs { site, error } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                f.stating(site_said(site, spelling));
            }
            Error::Instead { given, error } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                given_said(f, given, spelling);
            }
            Error::Resting {
                type_,
                value,
                error,
            } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                f.stating(format_args!(
                    "{0} depends on {1}, so `match` on {1} and name its case",
                    Code(type_.spelled(spelling)),
                    Code(value.spelled(spelling))
                ));
            }
            Error::Stopped { stopped, error } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                stopped_stated(f, stopped, spelling);
            }
            Error::ReportRanOut { error } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                f.stating(REPORT_RAN_OUT);
            }
            Error::SoughtValue {
                member,
                answer,
                error,
            } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                f.stating(format_args!(
                    "looking for a value of what {} answers, {}",
                    member.spelled(spelling),
                    Code(answer.spelled(spelling))
                ));
                f.stating(MUST_HAVE_A_VALUE);
                f.stating(AN_ARM_WOULD_SHOW_IT);
            }
            Error::BeingDeclared { member, error } => {
                Displayed(error, Rc::clone(spelling), anchors).say(f);
                f.stating(format_args!(
                    "`{}` is still being declared here",
                    spelling.label(member)
                ));
                f.stating("its cases and fields are read once it is declared");
            }
            // A batch is a report each, as a batch of goals is.
            Error::Batch(errors) => {
                for error in errors {
                    f.extend(Displayed(error, Rc::clone(spelling), anchors).said());
                }
            }
        }
    }
}
