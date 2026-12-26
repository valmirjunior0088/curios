//! What a mismatch report owes its reader: two sides that do not read as the same thing.
//!
//! A report's spelling suppresses detail so a type reads the way source writes it. Every suppressed axis is a way for two distinct terms to arrive at one string, and a mismatch rendered that way states `X ≠ X` — a message carrying strictly less than the fact that something is wrong. These fix the escape hatch, not the suppression: the ordinary report keeps every abbreviation.

use {
    super::*,
    curios_common::{Qualifier, test_support::*},
    curios_core::{Build, Cost, Free, Global, Intrinsic, Level, ReduceError, Term, WitnessRole},
};

fn family(name: &str, universes: Vec<Level>) -> Term {
    Term::induct_type_at(
        Global::Authored(Qualifier::from([name])),
        universes,
        Vec::<Term>::new(),
        Vec::<Term>::new(),
    )
}

/// The reader's spelling, as `Error::reports` builds it: universes erased, metavariables anonymous.
fn rendered(inferred: Term, expected: Term) -> String {
    let error = Error::type_mismatch(inferred, expected);
    let spelling = Rc::new(
        Spelling::new(&SYNTAX)
            .with_erased_universes()
            .with_anonymous_metavars(),
    );
    Displayed(&error, spelling, &[]).to_string()
}

/// One family at two instances. Erasing the instances erases the whole of the disagreement, so the report has to put them back — the shape a struct's parameter telescope produces when its registry entry goes unelaborated.
#[test]
fn a_disagreement_only_in_universe_instances_shows_them() {
    let shown = rendered(
        family("Carrier", vec![Level::zero()]),
        family("Carrier", vec![]),
    );

    let (inferred, expected) = shown
        .split_once("\n  expected: ")
        .expect("a mismatch renders both sides");
    assert_ne!(
        inferred, expected,
        "a mismatch may not state its two sides in identical words:\n{shown}"
    );
}

/// One run grouped two ways. A concatenation computes on its first operand, so a nested first operand is no part of a flat run to conversion, and the print keeps the nesting the term is read back as rather than splicing both into `[..a, ..b, ..c]` — the shape a proof about a structural fold meets on its first inductive step.
#[test]
fn a_disagreement_only_in_grouping_shows_it() {
    let list = |index: u64, name: &'static str| Term::free_var(&Free::local(index, Some(name)));
    let elem = Term::intrinsic(Intrinsic::NatType);
    let cat = |operands: Vec<Term>| Term::intrinsic(Intrinsic::list_concat(elem.clone(), operands));

    let nested = cat(vec![cat(vec![list(0, "a"), list(1, "b")]), list(2, "c")]);
    let flat = cat(vec![list(0, "a"), list(1, "b"), list(2, "c")]);
    let shown = rendered(nested, flat);

    let (inferred, expected) = shown
        .split_once("\n  expected: ")
        .expect("a mismatch renders both sides");
    assert_ne!(
        inferred, expected,
        "a mismatch may not state its two sides in identical words:\n{shown}"
    );
    assert!(
        inferred.contains("..["),
        "the nesting is the difference, so the report keeps it:\n{shown}"
    );
}

/// The ordinary case keeps every abbreviation: two genuinely different families already read differently, so nothing is un-suppressed and the reader is not handed core's spelling for no reason.
#[test]
fn a_disagreement_the_reader_can_already_see_keeps_its_spelling() {
    let shown = rendered(family("Bool", vec![]), family("Nat", vec![]));

    assert!(
        shown.contains("inferred: `/Bool`") && shown.contains("expected: `/Nat`"),
        "expected the reader's own spelling:\n{shown}"
    );
}

/// What conversion declined to compare is said beneath the two sides, since they are then two it did not decide between; a mismatch that declined nothing says nothing more.
#[test]
fn a_mismatch_says_what_was_not_compared() {
    let shown = |declined: Option<Declined>| {
        let error = Error::type_mismatch(family("Left", vec![]), family("Right", vec![]))
            .declined(declined);
        let spelling = Rc::new(
            Spelling::new(&SYNTAX)
                .with_erased_universes()
                .with_anonymous_metavars(),
        );
        Displayed(&error, spelling, &[]).to_string()
    };

    assert!(!shown(None).contains("not compared"));
    assert!(
        shown(Some(Declined::Unpaired))
            .contains("not compared: the two sides of a commutative operation share no operand")
    );
}

/// A spent budget is reported under what was being compared, with what every stage says of one ([`ReduceError::say_spent`]).
#[test]
fn a_spent_budget_is_reported_under_what_was_compared() {
    let error = Error::ConvertExhausted {
        this: Box::new(family("Left", vec![]).into()),
        that: Box::new(family("Right", vec![]).into()),
        refusal: ReduceError::exhausted(5, Cost::term(0)),
    };
    let spelling = Rc::new(
        Spelling::new(&SYNTAX)
            .with_erased_universes()
            .with_anonymous_metavars(),
    );
    let shown = Displayed(&error, spelling, &[]).to_string();

    assert!(shown.starts_with("budget spent\n  comparing: "), "{shown}");
    assert!(
        shown.ends_with(
            "\n  this takes more than the 5 units of reduction work a declaration may spend\n  one step alone asks 8 units, for term reconstruction\n  `--budget` allows more"
        ),
        "{shown}"
    );
}

/// A rejected candidate is reported as one: the metavariable by what it is, the candidate, and the report of the check that refused it beneath, indented under the sentence that introduces it.
#[test]
fn a_rejected_candidate_is_reported_with_the_check_that_refused_it() {
    let error = Error::rejected_candidate(
        Watched::Described("a type left to inference".to_string()),
        family("Candidate", vec![]),
        Error::type_mismatch(family("Left", vec![]), family("Right", vec![])),
    );
    let spelling = Rc::new(
        Spelling::new(&SYNTAX)
            .with_erased_universes()
            .with_anonymous_metavars(),
    );

    assert_eq!(
        Displayed(&error, spelling, &[]).to_string(),
        "rejected candidate\n  a type left to inference cannot be `/Candidate`\n  it does not check where it stands\n  type mismatch\n    inferred: `/Left`\n    expected: `/Right`"
    );
}

/// A candidate that names a binder out of its metavariable's scope is reported as a refusal of its own: the metavariable by what it is, the candidate it cannot be, and the binder bound where the metavariable does not stand.
#[test]
fn a_binder_out_of_a_metavariables_scope_is_reported_as_one() {
    let error = Error::binder_out_of_scope(
        Watched::Described("a type left to inference".to_string()),
        family("Candidate", vec![]),
        family("Bound", vec![]),
        None,
    );
    let spelling = Rc::new(
        Spelling::new(&SYNTAX)
            .with_erased_universes()
            .with_anonymous_metavars(),
    );

    assert_eq!(
        Displayed(&error, spelling, &[]).to_string(),
        "binder out of scope\n  a type left to inference cannot be `/Candidate`\n  `/Bound` is bound beneath it, out of its scope"
    );
}

/// A watched slot with no name is described rather than quoted: an implicit binder written `_` reads as the callee's implicit argument, and a witness slot, which never has a name, by what it is to the callee.
#[test]
fn a_watched_slot_with_no_name_is_described_rather_than_quoted() {
    let callee = || {
        Callee::Function(Mention::Declaration(Global::Authored(Qualifier::from([
            "f",
        ]))))
    };
    let shown = |watched: Watched| {
        let error = Error::rejected_candidate(
            watched,
            family("Candidate", vec![]),
            Error::type_mismatch(family("Left", vec![]), family("Right", vec![])),
        );
        let spelling = Rc::new(
            Spelling::new(&SYNTAX)
                .with_erased_universes()
                .with_anonymous_metavars(),
        );
        Displayed(&error, spelling, &[]).to_string()
    };

    let implicit = shown(Watched::Implicit {
        callee: callee(),
        binder: None,
        written: true,
    });
    let witness = shown(Watched::Witness {
        callee: callee(),
        role: Some(WitnessRole::Premise(1)),
    });

    assert!(
        implicit.contains("\n  the implicit argument of `/f` cannot be `/Candidate`\n"),
        "{implicit}"
    );
    assert!(
        witness.starts_with(
            "rejected candidate\n  the witness argument of `/f` for its 2nd `use` premise cannot be `/Candidate`"
        ),
        "{witness}"
    );
}

/// A refusal of a position reaching `offender`, which diverges as `divergence` says, as its reader reads it.
fn diverging(divergence: Undescended) -> String {
    let offender = Global::Authored(Qualifier::from(["spin"]));
    let error = Error::PartialInErasedPosition {
        erased: Erased::Proof,
        site: ErasedSite::BodyOf(offender),
        followed: Box::new(Followed {
            offender: Some(offender),
            hops: Vec::new(),
            divergence: Some(divergence),
        }),
    };
    Displayed(&error, Rc::new(Spelling::new(&SYNTAX)), &[]).to_string()
}

/// A recursion whose calls compose past what the check follows, or whose calls it could not grade, says so in place of the circuit it cannot name.
#[test]
fn a_recursion_no_circuit_is_shown_of_says_why() {
    assert!(
        diverging(Undescended::Outgrown)
            .contains("its calls compose to more call paths than the check follows")
    );
    assert!(
        diverging(Undescended::Ungraded(Vec::new()))
            .contains("the check could not read what the calls below hand on")
    );
}
