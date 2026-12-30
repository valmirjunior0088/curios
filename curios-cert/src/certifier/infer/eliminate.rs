//! Verifying an elimination: that each arm inhabits the goal at its own case, and that a proposition is not eliminated into a relevant result.
//!
//! An elimination is the only term form whose *type* says nothing about whether it is sound. `infer` reads the type off the goal, and the goal is whatever the term claims — so the whole content of the rule is here.
//!
//! # The arm rule
//!
//! For each constructor, the arm body must inhabit the goal **at that constructor's own index targets**, not at the scrutinee's: a variable scrutinee stands for the constructed value ([`curios_core::goal_at`]), and each variable index the case solves is its target there, bound as the context's specialization below binds it. `Vec/nil` targets index `0` and `Vec/cons` targets `succ(n)`, so the two arms are checked against two different instances of the goal, and that is exactly what makes a dependent elimination worth having. Checking every arm at the scrutinee's indices would be both wrong and useless.
//!
//! # Context specialization
//!
//! The case's equations are the context's, and the goal is read under them as every other type is, the ambient locals' and the body's: the arm is checked in a context specialized by the most-general solution of `actual indices ~ case targets` (plus `scrutinee ~ constructed value` when the scrutinee is a variable). Definitional K — `Eq : Prop` plus proof irrelevance, recorded permanent in `documentation/design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md` — is the license for solving those equations by first-order unification and binding each solved variable to its solution.
//!
//! The solution is the *shared* unifier's, [`curios_rules::solve_indices`]: the index equations solved as one problem over the arm's binders and the outer variables the scrutinee's indices name, the scrutinee's variable refined to the case's where both sides are variables, and the occurs check, read through the solutions and the definitions in scope, refusing a cycle (`b := b + 1` through a family parameter). It asks nothing of the scrutinees held to their cases: `t := node(p.0)` under an arm that holds `p.0` to `node(t)` is true of every run that reaches the arm, and costs whoever reads it the budget. The elaborator calls the same function, handing it the indices as this checker reads them: it records the solution in its counterfactual refinement store, while the certifier binds each solved variable to its solution as a `let` binds a local, so the arm is checked as written and every reader reads it by value ([`bind_solutions`]). Which locals the solution re-types, and at what type, is shared as well ([`curios_rules::retyped`], which [`Certifier::bind`] applies wherever it binds over a local that stood for nothing), and so is the scrutinee's own solution ([`curios_rules::scrutinee_solution`]); the existing `mark`/`retract` bracket scopes the bindings and the re-typed entries exactly to the arm.
//!
//! # The large-elimination guard
//!
//! Proof irrelevance says any two inhabitants of a proposition are interchangeable. If a program could eliminate a proposition into a relevant result, it could extract *which* proof it received, and the two facts together are inconsistent. So the elimination is allowed only when the proposition carries no information to extract: when it has no constructors at all, or exactly one whose every payload component is already determined.
//!
//! "Already determined" is the load-bearing phrase, and [`wholly_pinned`] is where it is decided, over the walk `curios_rules::pinned_by_targets` shares with erasure. A component is determined when the constructor's index targets *pin* it — when matching the target against a value recovers the component. Occurring in a target is not the same thing: `mk(a : Nat) : (blur(a))` mentions `a` in its index, but `blur` is an arbitrary function and knowing `blur(a)` recovers nothing. Reading occurrence as determination is precisely how a proposition with a real payload gets eliminated into a relevant type, and from there `False` follows.

#[cfg(test)]
mod ambient_tests;
#[cfg(test)]
mod coverage_tests;
#[cfg(test)]
#[cfg(test)]
mod large_elimination_tests;
#[cfg(test)]
mod proof_match_tests;
#[cfg(test)]
mod scope_tests;
#[cfg(test)]
mod specialization_tests;
#[cfg(test)]
mod test_support;

use {
    super::{Arm, Entering, check_entered},
    crate::{Certifier, Counted, Error, InductAt, sort_of},
    curios_core::{
        Atom, Bound, Build, Entry, Exhaustion, Free, GroundSort, InductArm, InductType, Probe,
        ReduceError, Reducer, Subterm, Telescope, Term, Variant,
    },
    curios_rules::{
        Invert, another_case, fits_its_type, scrutinee_solution, solve_indices, wholly_pinned,
    },
};

/// The term an elimination takes apart, as it is written, which says whether a proof has a size, and read two ways: by value, as typing reads it, and as a graded call reads it, a local an index inversion solved standing as written (`Certifier::graded`), so what an arm establishes of the scrutinee's size reaches the variable a call names. `kept` is whether a proof it is has a size at the type the elimination takes it at (`Certifier::sized_where_matched`).
#[derive(Clone, Copy)]
pub struct Scrutinee<'t> {
    pub written: &'t Term,
    pub typed: &'t Term,
    pub sized: &'t Term,
    pub kept: bool,
}

/// Check every arm of an elimination of `scrutinee` at `goal`.
pub fn check_induct_arms(
    certifier: &mut Certifier,
    at: &InductAt,
    family: &InductType,
    goal: &Term,
    cases: &[(Atom, InductArm)],
    default: Option<&Term>,
    scrutinee: Scrutinee<'_>,
) -> Result<(), Error> {
    for (tag, arm) in cases {
        check_arm(certifier, at, family, goal, scrutinee, tag, arm)?;
    }

    // A catch-all binds nothing and stands for the scrutinee itself, so it is checked at the scrutinee's own indices *and at the scrutinee* — the one arm with no case value of its own, and therefore the one whose instance can only come from the term being eliminated. That is the instance `infer` reads the elimination's type off, so any other one proves something other than what the elimination hands its caller.
    if let Some(default) = default {
        return check_entered(certifier, scrutinee, goal, Arm::Otherwise, &[], default);
    }

    // Coverage: an absent arm must justify its absence. With no catch-all, every constructor with no arm must be *impossible* at the scrutinee's indices — its targets must clash with the actuals, decided by the call of the shared unifier that specializes the present arms, so an arm may be absent exactly where one written is typed by no rule. A case the unifier merely cannot decide is a refusal, not a pass: undecided is not absent.
    let indices = at.indices();
    for tag in &at.tags(certifier) {
        if cases.iter().any(|(present, _)| present == tag) {
            continue;
        }

        let signature = at
            .signature(certifier, tag)?
            .ok_or_else(|| Error::UndeclaredCase {
                family: family.name,
                tag: tag.clone(),
            })?;

        let outcome = certifier.scoped(|certifier| {
            open_payload(
                certifier,
                signature,
                |certifier, binders, _payload, targets| {
                    solve_indices(certifier, &indices, &family.indices, targets, binders)
                },
            )
        });

        if !matches!(outcome?, Invert::Impossible) {
            return Err(Error::MissingArm {
                family: family.name,
                tag: tag.clone(),
            });
        }
    }

    Ok(())
}

/// One arm: open the constructor's payload under fresh binders at its declared field types, specialize the context by this case's forced equations, then require the body to inhabit the goal at the value it constructs, read under them.
fn check_arm(
    certifier: &mut Certifier,
    at: &InductAt,
    family: &InductType,
    goal: &Term,
    scrutinee: Scrutinee<'_>,
    tag: &Atom,
    arm: &InductArm,
) -> Result<(), Error> {
    let signature = at
        .signature(certifier, tag)?
        .ok_or_else(|| Error::UndeclaredCase {
            family: family.name,
            tag: tag.clone(),
        })?;

    if signature.len() != arm.arity() {
        return Err(Error::Arity {
            counted: Counted::ArmBinders,
            expected: signature.len(),
            actual: arm.arity(),
        });
    }
    // An arm binds each payload under the payload's own mark, as an argument stands under its parameter's.
    for (position, (declared, written)) in signature.marks().iter().zip(arm.plicities()).enumerate()
    {
        if declared != written {
            return Err(Error::Mark {
                counted: Counted::ArmBinders,
                position: position + 1,
                declared: *declared,
                written: *written,
            });
        }
    }

    // A binder is named as the arm writes it, and as its constructor declares it where the arm writes no name: a payload the arm leaves out is one, and what is judged in the arm would otherwise name nothing a reader of the family knows.
    let binders = arm
        .hint_iter()
        .zip(signature.hints())
        .map(|(written, declared)| certifier.fresh(written.or(declared)))
        .collect::<Vec<_>>();
    let payload = binders.iter().map(Term::free_var).collect::<Vec<_>>();
    let body = arm.open(&payload.iter().collect::<Vec<_>>());

    check_entered(
        certifier,
        scrutinee,
        goal,
        Arm::Constructor { family, tag },
        &binders,
        &body,
    )
}

/// The value an arm's scrutinee is: the constructor `tag` of `family` at its payload.
pub fn case_value(family: &InductType, tag: &Atom, payload: &[Term]) -> Term {
    Subterm::Variant(Variant {
        name: family.name,
        universes: family.universes.clone(),
        params: family.params.clone(),
        tag: tag.clone(),
        payload: payload.to_vec(),
    })
    .into()
}

/// A refused arm's verdict, withdrawn where the arm is one no reduction takes: an equation it assumed, read with the arm's bracket closed, computes to another case than it states.
///
/// **The other way an arm taken once is accepted.** An arm is typed under what its case says of the scrutinee, and where that is false the arm is never reached: a scrutinee that reduces to a value of another case, under the equations around the arm, is that value wherever the arm would be taken, so reduction opens another arm and conversion compares none of this one. The two ways are each sound alone, and the order they are tried in decides what a verdict costs: nothing is computed for an arm that types.
///
/// **Why an arm that typed where it was written is refused here.** The elaborator writes a type it derived by putting a value in a variable's place — a `let`'s annotation, a lambda's domain, a match's goal — and types none of them where it writes them. An arm of such a type was typed under an equation over the variable; at the value its scrutinee names no local, so no equation is recorded for it ([`records_case_equation`](curios_rules::records_case_equation)), or it is one an inner arm's solution closed. Where the scrutinee computes to the arm's own case, what rested on the equation holds by reduction, but for what it said of the names the arm binds, and such an arm stays refused; where it computes to another the arm is this one.
///
/// **`assumed` is every equation the arm assumed**, its own and those its solution restated ([`assume_case_value`]), each computed where the arm's own equations no longer answer: under its own equation a scrutinee is its case, and would refute nothing.
///
/// **A spent budget is never withdrawn**, from the arm or from the reduction asked here, and a scrutinee with no value at the type level refutes nothing ([`Probe`]). What the refused arm recorded is taken back by the bracket it was typed in ([`Certifier::tried`]), so an arm withdrawn is one that was not typed.
pub fn unless_never_taken(
    certifier: &mut Certifier,
    refusal: Error,
    assumed: &[(Term, Term)],
) -> Result<(), Error> {
    if refusal.is_exhausted() {
        return Err(refusal);
    }

    match computes_to_another_case(certifier, assumed)? {
        true => Ok(()),
        false => Err(refusal),
    }
}

/// Whether one of the equations `assumed`, each a scrutinee and the case it states, computes to a value of another case: what withdraws a refused arm ([`unless_never_taken`]), and what a reader of the finished term asks again of the arms of an item whose judgment withdrew one ([`enter`](super::enter)).
pub fn computes_to_another_case(
    certifier: &mut Certifier,
    assumed: &[(Term, Term)],
) -> Result<bool, Error> {
    for (scrutinee, case) in assumed {
        let Some(reduced) = certifier.reduce_forced(scrutinee.clone()).probed()? else {
            continue;
        };
        if another_case(certifier, &reduced, case)? {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Whether the arm of a case split at `value` is one reduction never takes: the scrutinee already is a literal or a constructed value of another case than `value` ([`another_case`]). Such an arm is not typed.
///
/// **Nothing reads it.** A value is its case under every substitution, so a case split over one is its one arm wherever it stands: reduction opens no other, and conversion compares none, since the elimination is never stuck. Typing the arm would establish a term no rule reads, and would refuse one that was typed already: an arm is typed under the equation between its scrutinee and its case, an equation between two values is recorded nowhere ([`records_case_equation`](curios_rules::records_case_equation)), and the result an arm is checked at puts a case in its scrutinee's place through the goal ([`goal_at`](curios_core::goal_at)), an elimination of that scrutinee inside the goal among it. A proof that stood under that elimination's other arm, resting on its guard, then stands under a literal.
///
/// **The scrutinee is read as it stands and not computed here.** Computing it would decide more — an elimination over `0 < 0` is its `false` arm — and typing must not evaluate a term that runs to accept what it accepts without: that is asked only of an arm that was refused ([`unless_never_taken`]). The shared [`another_case`] answers of a term as it stands.
pub fn never_taken(
    certifier: &mut Certifier,
    scrutinee: &Term,
    value: &Term,
) -> Result<bool, Error> {
    let scrutinee = certifier.by_value(scrutinee);

    another_case(certifier, &scrutinee, value)
}

/// Teach an arm that its scrutinee **is** this case's value, which is what specializes the context the body is checked in.
///
/// A variable scrutinee becomes a solution the arm is substituted through ([`scrutinee_solution`], which the elaborator's arms read too) — for a nominal arm the zero-index instance of the same index equations, and for an intrinsic carrier the whole of the refinement it gets. Any other scrutinee has no binder to solve, so the equation is recorded against its written spelling for the reducer to consult instead.
///
/// **Recording does not compute the scrutinee.** The equation is kept under spellings as written, and beside them the one a dispatch resolves to, which opens heads and forces no argument (`resolved_spelling`). What the scrutinee reduces to is settled only where a probe presents a term none of those answers, once for each height it is asked at (`Scope::height`). Reducing it here, to obtain a key, would pay for its value in every arm that records it, whether or not the arm asks anything of it, and would pay again in each arm inside: a reduct of a term that names a local is remembered only while the equations in force stand (`Memos`).
///
/// Every scrutinee of an arm taken once gets its equation, because a term of non-`Io` type denotes one value: an `Io` is opaque and cannot be eliminated, so it never reaches a scrutinee position, and no inhabitant of an ordinary arrow performs an effect.
///
/// Stated once because the three arm rules that need it — nominal, boolean-and-dispatch, and a free-monoid case split — were three chances to state it differently, and what a case teaches its arm is precisely what coverage and the size order read back out.
///
/// Appends to `solutions` rather than replacing them, so [`check_arm`] can hand over the index equations it has already solved; `value` is substituted through those first, since a case value built from the constructor's payload may mention a binder they pinned. Must be called inside the arm's [`Certifier::scoped`] bracket — that bracket is what scopes the refinement to the arm.
///
/// **The solution reaches the equations already in force.** Every reader in the arm reads it by value, the solution substituted, so an equation an outer arm recorded over a variable this case solves would be keyed on a term no reader in the arm is handed; [`Certifier::restate_refinements`] assumes every equation in force again at the solution, whatever it names, for the arm and no longer. **The arm's own equation restates none**, where the scrutinee is no variable: an equation settled outside the arm read none of it, and what it moves of one is that equation's spelling, which is settled again where a probe in the arm asks for it (`Scope::height`).
///
/// **Answers every equation the arm assumes**, each as its scrutinee and the case it states: its own, where the scrutinee is no variable, and those its solution changed, recorded or not. They are what [`unless_never_taken`] puts to reduction where the arm is refused.
pub fn assume_case_value(
    certifier: &mut Certifier,
    scrutinee: &Term,
    value: &Term,
    solutions: &mut Vec<(Free, Term)>,
) -> Result<Vec<(Term, Term)>, ReduceError> {
    let value = value.substitute(solutions);
    let mut assumed = Vec::new();

    match scrutinee_solution(&*certifier, scrutinee, &value) {
        Some(solution) => solutions.push(solution),
        None => {
            assumed.push((scrutinee.clone(), value.clone()));
            certifier.refine(scrutinee.clone(), value)?;
        }
    }
    // Every reader in the arm reads it with `solutions` substituted, so every equation in force — the one just assumed among them, where the index equations solved a variable its scrutinee names — is restated under them.
    assumed.extend(certifier.restate_refinements(solutions));

    Ok(assumed)
}

/// Bind each variable the case solves to its solution, as a `let` binds a local, the first of them by the case's index equations, each read off the side of `written` at its place, and the scrutinee's own after them: the arm is checked as written, typing reads a solved variable at the type it is bound at, and every other reader reads the arm by value, the solution substituted. What the scope held of other locals that names the variable is read again where it is bound ([`Certifier::bind`]), and the enclosing `mark`/`retract` bracket retracts all of it with the arm.
///
/// **An index solution at its variable's type, the solutions substituted in it.** The unifier solves a variable only where its equation is homogeneous and the solution fits it, so the solution is checked there and the variable stays at the type it was declared at: a type inferred for the solution may be narrower, as a tuple's literal is inferred at its components' own sorts, and a call that takes the variable would refuse it.
///
/// **Checked once all of it is in force.** A solution's type may name another solved variable, so each is checked after every variable is bound: `x: X`, solved to `0` where the case solves `X` to `Nat`, is checked at `Nat`.
///
/// **An index of the scrutinee's type is not typed again.** It was typed as that type was formed, at its entry of the family's telescope. An arm around may since have put a case there that is at its entry only by an index equation left standing, which holds wherever that arm is reached. What is asked here is whether that entry's type is one the variable's admits (`standing`). Where it is not, as where a case holds a type in a smaller universe than its index is written in, it is checked as any other. No type read off an entry of the item under judgment comes here, whose indices would not be typed yet: an entry that reads one is refused unjudged (`reads_itself`, `curios-cert/src/standing.rs`).
///
/// **Checked as its index was written.** A solution is that side as it reduces, which is one with it and of its type. Typed as it reduces, it would be text nobody wrote: what a call of the recursion being checked comes to is its body at a smaller argument, whose own arm solves the next, one body after another for as long as the budget lasts. Where the side is an index the scrutinee's type writes, typing it meets nothing the arm solved. Where it is the case's target, it holds the parameters of that type as it was forced, which an equation in force may have computed, so typing may come round by it (`Certifier::typing_once`).
///
/// **A type by its level.** A variable declared at a sort, or a function into one, holds any type below it, and the side may be written at a higher one than what it comes to: `p.0`, declared a `Type` of its own level, where an arm around solved it to `List(A)`. So the solution is classified and held to that sort ([`fits_its_type`]), which types none of it.
///
/// **The scrutinee at its case's type, not its own.** A case value is typed at its case's targets, and an index equation the unifier leaves standing — one between forms it does not take apart, as two calls — keeps the scrutinee's own type apart from them: over a case `at(f: (Nat) -> Nat, k: Nat): (f(k))`, `i : V(g(h))` stands for `at(f, k) : V(f(k))`. Bound at the scrutinee's type, the case would be a `let` holding a value of another type; bound at its own, each occurrence is typed as the case substituted in its place was.
///
/// **A constructor's value is typed by its declaration.** It is the constructor over the arm's own binders, each bound at the type the declaration gives it, at parameters that were typed where the scrutinee's type was, so its type is `case`, read off and not inferred. Inferred again, a parameter that names another matched value would be typed with that one's case in its place, where an index equation left standing makes it no term: over `match v | cons(_, _) => match w …`, `w : Option(P(g(xs, v)))`, `g(xs, v)` was typed at the type `v` was declared at. What an arm of no constructor stands for, a literal, a natural's successor or a sequence, is inferred, over the arm's own binders and the element type as the match writes it.
///
/// **A reader checks no solution** ([`Entering::Read`]): each was checked where the arm was.
///
/// **Typed recording no call.** A solution is what inversion concluded, read off the scrutinee's type, and no position of the arm: the arm names it by its solved variable, which a call passes as itself, so a call the solution holds is none the body makes, as the shared walk reads the arm as written ([`Certifier::unrecorded`]). Recorded, a member the solution names would be a call the group never makes, and one it names bare a call of each of its parts claiming nothing. The checks come last, so what they typed is remembered for the body: a term that names a member is never remembered, so the body's own typing of it records its calls.
pub fn bind_solutions(
    certifier: &mut Certifier,
    solutions: &[(Free, Term)],
    (written, standing): (&[Term], &[Option<Term>]),
    entering: Entering,
    case: Option<&Term>,
) -> Result<(), Error> {
    let (by_index, scrutinee) = solutions.split_at(written.len());
    let mut declared = Vec::with_capacity(by_index.len());
    for (name, solution) in by_index {
        let type_ = certifier
            .local_type(name)
            .expect("an index equation solves a local in scope")
            .substitute(solutions);
        certifier.bind_solved(name, &type_, solution);
        declared.push(type_);
    }
    for (name, solution) in scrutinee {
        let type_ = match case {
            Some(case) => case.substitute(solutions),
            None => certifier.unrecorded(|certifier| super::infer(certifier, solution))?,
        };
        certifier.bind_solved(name, &type_, solution);
    }
    // Asked by the arm that restated alone: typing a solution may enter an arm that solves nothing, and the equations restated outside it are still to be bound under.
    if !solutions.is_empty() {
        certifier.settle_anew();
    }

    if entering == Entering::Check {
        for ((((_, solution), side), type_), stands) in
            by_index.iter().zip(written).zip(&declared).zip(standing)
        {
            if let Some(stands) = stands
                && super::subsumes(certifier, &stands.substitute(solutions), type_)?
            {
                continue;
            }
            certifier.unrecorded(|certifier| {
                if fits_its_type(certifier, type_, solution)? == Some(true) {
                    return Ok(());
                }

                super::check(certifier, side, type_)
            })?;
        }
    }

    Ok(())
}

/// Open a constructor signature's payload binders into scope, hand the binder names, the occurrences, and the constructed terminal to `body`.
fn open_payload<T, B: Bound>(
    certifier: &mut Certifier,
    signature: Telescope<B>,
    body: impl FnOnce(&mut Certifier, &[Free], &[Term], &B) -> Result<T, Error>,
) -> Result<T, Error> {
    let mut binders = Vec::new();
    let mut cursor = signature.cursor();

    while let Some(Entry { domain: field, .. }) = cursor.entry() {
        binders.push(certifier.advance_assumed(&mut cursor, &field));
    }

    let constructed = cursor.body().expect("a cursor past every entry");
    let payload = cursor.into_args();

    body(certifier, &binders, &payload, &constructed)
}

/// Refuse eliminating a proposition into a relevant result unless the family declares no constructor, or one whose every payload its index targets pin, read off the instance the match states: `stated` is whether the match is one arm, with no catch-all, at an instance it states.
///
/// The guard fires only when both halves hold: the scrutinee's family is `Prop`-sorted, and the goal lands in `Type`. A proposition eliminated into another proposition is always fine — irrelevance makes the result indistinguishable either way.
pub fn guard_large_elimination(
    certifier: &mut Certifier,
    at: &InductAt,
    family: &InductType,
    goal_sort: GroundSort,
    stated: bool,
) -> Result<(), Error> {
    let scrutinee_type: Term = Subterm::InductType(family.clone()).into();
    if !sort_of(certifier, &scrutinee_type)?.is_prop() {
        return Ok(());
    }

    // The goal's sort is taken from `goal_sort`, which derived it by typing the goal where it stands, the one reading of that question.
    if goal_sort.is_prop() {
        return Ok(());
    }

    match at.tags(certifier).as_slice() {
        // Empty: there is nothing to have received, so nothing to extract.
        [] => Ok(()),
        // One constructor: allowed exactly where the indices determine every payload component, so knowing the value tells a program nothing its type had not said. A component that is a proof is not excused: the arm would be handed the proof this match was given.
        [tag] => {
            let signature = at
                .signature(certifier, tag)?
                .ok_or_else(|| Error::UndeclaredCase {
                    family: family.name,
                    tag: tag.clone(),
                })?;

            let pinned = certifier.scoped(|certifier| {
                open_payload(
                    certifier,
                    signature,
                    |_certifier, binders, _payload, targets| Ok(wholly_pinned(binders, targets)),
                )
            });

            // Pinned, the arm's payload is what the instance's indices say, and the match is its arm only where it states that instance: one that states none is taken by the proof's value, which irrelevance lets another proof stand in for and a declared proof's name does not have.
            match (pinned?, stated) {
                (true, true) => Ok(()),
                (true, false) => Err(Error::UnstatedOverProposition {
                    family: family.name,
                }),
                (false, _) => Err(Error::LargeElimination(family.name)),
            }
        }
        _ => Err(Error::LargeElimination(family.name)),
    }
}
