//! Who asked what, read backwards off a unit's traces.

use {
    super::*,
    curios_common::{Authored, Qualifier},
    curios_core::{Build, MetavarOrigin},
};

fn named(segments: &[&str]) -> Global {
    Global::Authored(
        Authored::read(Qualifier::from(segments.iter().copied())).expect("a declaration's path"),
    )
}

/// File `trace` in `traces` as what the declaration written as `name` asked, as a walk files a declaration it made.
fn file(traces: &mut Traces, name: Global, trace: Trace<Question, Answered>) {
    traces.share(
        name,
        Rc::new(TraceRecord::new(Traced::new(trace, Concluded::default()))),
    );
}

fn asking(questions: &[(Question, Answered)]) -> Trace<Question, Answered> {
    let mut trace = Trace::default();
    for (question, answered) in questions {
        trace.record(*question, *answered);
    }

    trace
}

#[test]
fn a_name_is_read_by_every_declaration_that_asked_it_with_the_parts_each_asked() {
    let (a, b, x) = (named(&["m", "a"]), named(&["m", "b"]), named(&["m", "x"]));
    let mut traces = Traces::default();
    file(
        &mut traces,
        a,
        asking(&[
            (Question::Signature(x), Answered::Part),
            (Question::Body(x), Answered::Part),
        ]),
    );
    file(
        &mut traces,
        b,
        asking(&[(Question::Signature(x), Answered::Part)]),
    );

    let readers = Readers::of(&traces);

    assert_eq!(
        readers.of_name(&x),
        [
            (a, Parts::SIGNATURE.with(Parts::BODY)),
            (b, Parts::SIGNATURE)
        ]
    );
    assert!(readers.of_name(&a).is_empty(), "nothing asked about a");
}

#[test]
fn a_declaration_made_again_replaces_the_edges_its_earlier_trace_added() {
    let (a, x, y) = (named(&["m", "a"]), named(&["m", "x"]), named(&["m", "y"]));
    let earlier = asking(&[(Question::Body(x), Answered::Part)]);
    let mut traces = Traces::default();
    file(&mut traces, a, earlier.clone());
    let mut readers = Readers::of(&traces);

    readers.replace(
        a,
        Some(&earlier),
        Some(&asking(&[(Question::Kind(y), Answered::Part)])),
    );

    assert!(readers.of_name(&x).is_empty(), "a no longer reads x");
    assert_eq!(readers.of_name(&y), [(a, Parts::KIND)]);
}

#[test]
fn a_dropped_declaration_reads_nothing_and_was_answered_nothing_about_lemmas() {
    let (a, x) = (named(&["m", "a"]), named(&["m", "x"]));
    let earlier = asking(&[
        (Question::Lemmas, Answered::Whether(true)),
        (Question::Signature(x), Answered::Part),
    ]);
    let mut traces = Traces::default();
    file(&mut traces, a, earlier.clone());
    let mut readers = Readers::of(&traces);
    assert_eq!(readers.lemmas(&a), Some(true));

    readers.replace(a, Some(&earlier), None);

    assert!(readers.of_name(&x).is_empty());
    assert_eq!(readers.lemmas(&a), None);
}

#[test]
fn parts_meet_where_they_share_one() {
    let read = Parts::SIGNATURE.with(Parts::BODY);

    assert!(read.meets(Parts::BODY));
    assert!(!read.meets(Parts::KIND));
    assert!(read.meets(Parts::ALL));
    assert_eq!(Parts::of(&Question::Lemmas), None);
}

/// A recorded type numbers its locals in the order they first appear in it, whatever their own numbers were, each keeping its hint: two of one hint stay two, and one that only a metavariable's spine names is numbered with the rest.
#[test]
fn a_recorded_type_numbers_its_locals_by_first_appearance() {
    let [early, late, spined] = [(3, "n"), (8, "n"), (40, "m")]
        .map(|(index, hint)| Term::free_var(&Free::local(index, Some(hint))));
    let hole = Term::metavar_birthed(0, MetavarOrigin::Hole, vec![early.clone(), spined]);
    let read = recorded([&Term::apply(late.clone(), [early, hole, late])]).remove(0);

    let [first, second, third] = [(0, "n"), (1, "n"), (2, "m")]
        .map(|(index, hint)| Term::free_var(&Free::local(index, Some(hint))));
    let hole = Term::metavar_birthed(0, MetavarOrigin::Hole, vec![second.clone(), third]);
    assert_eq!(read, Term::apply(first.clone(), [second, hole, first]));
    let hints = read
        .mentions()
        .locals()
        .map(|local| local.hint().map(str::to_string))
        .collect::<Vec<_>>();
    assert_eq!(hints, ["n", "n", "m"].map(|hint| Some(hint.to_string())));
}

/// Types recorded together are numbered as one: a part two of them share is one node in both, read once, and a local keeps its number from one type to the next.
#[test]
fn types_recorded_together_share_what_they_shared() {
    let [early, late] =
        [(3, "n"), (8, "m")].map(|(index, hint)| Term::free_var(&Free::local(index, Some(hint))));
    let shared = Term::apply(late.clone(), [late.clone()]);
    let around = Term::apply(shared.clone(), [early]);

    let read = recorded([&shared, &around]);

    let [first, second] =
        [(0, "m"), (1, "n")].map(|(index, hint)| Term::free_var(&Free::local(index, Some(hint))));
    let part = Term::apply(first.clone(), [first]);
    assert_eq!(read, [part.clone(), Term::apply(part, [second])]);
    let Subterm::Apply(outer) = &*read[1] else {
        panic!("an application is recorded as one");
    };
    assert_eq!(outer.head.identity(), read[0].identity());
}
