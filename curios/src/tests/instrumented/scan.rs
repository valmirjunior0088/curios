//! A stuck form's scan under a recorder: how often each checker passes over the equations in force.

use {
    crate::{test_support::*, *},
    curios_common::fill,
    curios_pipeline::{EntryTail, Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::{Entrypoint, RootSource},
};

/// A stuck form's scan passes over the equations in force at most once, in both checkers: over a chain of forty guards, each checker makes no more passes than it has forms to put to them. A pass a settlement makes a square of the guards, and each reads them all, a cube. What a pass reads is no part of this count.
#[test]
fn a_scan_passes_over_the_equations_once() {
    let entrypoint = guard_chain(40)
        .parse::<Entrypoint>()
        .expect("a chain parses");
    let capture = Capture::default();
    let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        examine_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
        )
    })
    .expect("the chain elaborates");
    assert!(refuted.is_empty(), "both checkers accept the chain");

    let timeline = capture.timeline();
    let Scanned {
        elaborator,
        certifier,
    } = scanned(|name| timeline.named(name).count() as u64);
    for (checker, Scans { probes, passes }) in
        [("the elaborator", elaborator), ("the certifier", certifier)]
    {
        assert!(passes > 0, "{checker} made no pass, so nothing is held");
        assert!(
            passes <= probes,
            "{checker} made {passes} passes for {probes} stuck forms"
        );
    }
}

/// How many reduced spellings the elaborator settles over `source`, which both checkers accept.
fn spellings_settled(source: &str) -> usize {
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    let capture = Capture::default();
    let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        examine_with_prelude(
            &Judging::default(),
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
        )
    })
    .expect("the program elaborates");
    assert!(refuted.is_empty(), "both checkers accept the program");

    capture.timeline().named("reduce::settle").count()
}

/// A bound a hypothesis proves costs a condition no more left out than written out: over sixteen conditions on one read joined by `&&`, the elaborator settles fewer than twice the spellings it settles where each read is handed the proof, where undoing what each proof joined settles some four times as many. At `!=`, whose form is a match, and at `<=`, which is of one kind with the bound. The hypothesis is spelled otherwise than the bound `List/get` states, by the function and not the operator, since two of one spelling are compared with nothing reduced.
#[test]
fn a_proof_from_outside_a_condition_keeps_what_it_joined() {
    for operator in ["!=", "<="] {
        let settled = |proof: &str| {
            let conditions = (0..16)
                .map(|k| {
                    fill!(
                        " && List/get(xs, i${proof}) ${operator} ${k}",
                        proof,
                        operator,
                        k
                    )
                })
                .collect::<String>();

            spellings_settled(&fill!(
                r#"use /std/{Io, List, Nat}
use /std/Bool/{Holds}

def _row(xs: List(Nat), i: Nat, g: Holds(Nat/lt(i, List/length(xs))), h: Holds(Nat/lt(i, List/length(xs))${conditions})) -> Nat => 0;

Io/pure(())
"#,
                conditions,
            ))
        };
        let (written, left_out) = (settled(", @g"), settled(""));
        assert!(
            0 < written && left_out < written * 2,
            "at `{operator}` the elaborator settled {left_out} spellings with the proofs left out and {written} with them written"
        );
    }
}

/// A guard's reduced spelling is kept past the lines written after it, though its key names a level still open: over a chain of sixteen guards on `n / d`, each of which resolves the operator and pins its levels, the elaborator settles fewer than three times the spellings it settles over eight, where forgetting every one at each pin settles between three and four times as many.
#[test]
fn a_spelling_outlives_the_levels_pinned_after_it() {
    let settled = |guards: usize| {
        let arms = (0..guards)
            .map(|k| fill!("    match n / d != ${k} | false => 0 | true =>\n", k))
            .collect::<String>();
        let ends = " end".repeat(guards);

        spellings_settled(&fill!(
            r#"use /std/{Bool, Io, Nat}
use /std/Bool/{Holds}

def _chain(n: Nat, d: Nat, @_: Holds(d != 0)) -> Nat =>
${arms}    1${ends};

Io/pure(())
"#,
            arms,
            ends
        ))
    };
    let (fewer, more) = (settled(8), settled(16));
    assert!(
        0 < fewer && more < fewer * 3,
        "the elaborator settled {more} spellings over sixteen guards and {fewer} over eight"
    );
}

/// Beside a guard whose spelling is a `match`, a run asks nothing of the calls it goes past: a check of eighty numbers puts to conversion fewer than forty questions more than one of forty, in either checker.
#[test]
fn a_run_asks_nothing_of_the_calls_it_goes_past() {
    let beside_a_match = |count: usize| {
        fill!(
            r#"use /std/{Bool, Io, Nat}

def _counted(x: Nat) -> Nat =>
    match x != 0 && Nat/all_below(${count}, (k) => k < x + ${count}) && 10 / x < 4
    | true => 10 / x
    | false => 0
    end;

Io/pure(())
"#,
            count
        )
    };
    let asked = |source: String| {
        let entrypoint = source.parse::<Entrypoint>().expect("the check parses");
        let capture = Capture::default();
        let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        })
        .expect("the check elaborates");
        assert!(refuted.is_empty(), "both checkers accept the check");
        let timeline = capture.timeline();

        ["reduce::asked_scrutinee", "certifier::asked_scrutinee"]
            .map(|span| timeline.named(span).count())
    };
    let [fewer, more] = [40, 80].map(|count| asked(beside_a_match(count)));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            more < fewer + 40,
            "{checker} asked {more} questions for eighty numbers and {fewer} for forty"
        );
    }
}

/// A question asks no equation of the guard it asks about, and a form is asked of the equation a height adds once however often it was put: a rule asked of sixteen fields makes fewer than five times the scans it makes of eight, in each checker, where doing both again in every question makes between six and seven.
#[test]
fn a_question_reads_the_guard_it_asks_about_as_it_was_settled() {
    let passes = |fields: usize| {
        let entrypoint = fields_checked_in_turn(fields)
            .parse::<Entrypoint>()
            .expect("a row of fields parses");
        let capture = Capture::default();
        let refuted = trace(capture.clone(), Recorded::Costs(TALLIES), || {
            examine_with_prelude(
                &Judging::default(),
                &entrypoint,
                &RootSource::none(),
                EntryTail::Program,
            )
        })
        .expect("the row elaborates");
        assert!(refuted.is_empty(), "both checkers accept the row");
        let timeline = capture.timeline();
        let Scanned {
            elaborator,
            certifier,
        } = scanned(|name| timeline.named(name).count() as u64);

        [elaborator.passes, certifier.passes]
    };
    let (fewer, more) = (passes(8), passes(16));
    for (checker, (fewer, more)) in ["the elaborator", "the certifier"]
        .into_iter()
        .zip(fewer.into_iter().zip(more))
    {
        assert!(
            0 < fewer && more < fewer * 5,
            "{checker} made {more} passes for sixteen fields and {fewer} for eight"
        );
    }
}
