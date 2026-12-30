//! The value a recursion not shown to end states for each member, under a recorder: how often its members are asked for one.

use {
    crate::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::{Entrypoint, RootSource},
};

/// How often the span `named` opens where `source` is checked, each recursion of which has a value.
fn opened(named: &str, source: &str) -> usize {
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let capture = Capture::default();
    let checked = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    assert!(checked.is_ok(), "each recursion has a value: {source}");

    capture.timeline().named(named).count()
}

/// How often the members of the recursions of `source` are asked for a value.
fn asked(source: &str) -> usize {
    opened("inhabitant", source)
}

/// A ring of `count` members, each answering the next and the last alone showing a value.
fn ring(count: usize) -> String {
    let members = (0..count - 1)
        .map(|member| {
            fill!(
                "pub def m${member}(n: Nat) -> Positive => m${next}(n + 1);\n",
                member,
                next = member + 1
            )
        })
        .collect::<String>();

    fill!(
        r#"use /std/{Io, Nat}
use /std/Bool/{Holds}

struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
${members}pub def m${last}(n: Nat) -> Positive => match n == 7 | true => Positive { n = 7 } | false => m0(n + 1) end;

Io/pure(())
"#,
        members,
        last = count - 1
    )
}

/// A member given a value has those alone that name it read again, so what a ring asks grows with the calls in it: twice the members ask fewer than three times as often, where reading every member again for each given one would ask nearly four times.
#[test]
fn a_ring_is_asked_for_its_values_a_call_at_a_time() {
    let [fewer, more] = [20, 40].map(|count| asked(&ring(count)));
    assert!(
        20 <= fewer && more < fewer * 3,
        "{more} times for 40 members and {fewer} for 20"
    );
}

/// A loop at a type with a literal, or at the carrier of an effect, is asked for its value once, before an arm of it is read, and one at a structure is asked for what its arms answer as well.
#[test]
fn a_loop_whose_value_is_at_hand_is_asked_for_it_once() {
    let [number, action, structure] = [
        ("Nat", "n"),
        ("Io(Nat)", "Io/pure(n)"),
        ("{Nat, Nat}", "(n, n)"),
    ]
    .map(|(answered, value)| {
        asked(&fill!(
            r#"use /std/{Io, Nat}

pub def run(n: Nat) -> ${answered} => match n == 7 | true => ${value} | false => run(n + 1) end;

Io/pure(())
"#,
            answered,
            value
        ))
    });
    assert_eq!([number, action, structure], [1, 1, 2]);
}

/// An arm of `count` actions in a monad its caller chooses, whose last answer needs what the arm's guard says, so that no value is read off it.
fn sequence(count: usize) -> String {
    let actions = (0..count)
        .map(|at| fill!("let () = tick(${at})!; ", at))
        .collect::<String>();

    fill!(
        r#"use /std/{Io, Nat}
use /std/ops/{Monad}
use /std/Bool/{Holds}

def need(x: Nat, @ok: Holds(6 < x)) -> Nat => x;
pub def run(@F: (Type) -> Type, use Monad(F), tick: (Nat) -> F({}), n: Nat) -> F(Nat) =>
    match 6 < n | true => ${actions}Monad/pure(need(n)) | false => run(tick, n + 1) end;

Io/pure(())
"#,
        actions
    )
}

/// What follows a `!` is elaborated once, however many stand before it: an answer refused by itself is not tried again with each `!` around it.
#[test]
fn an_answer_refused_is_tried_once_whatever_stands_before_it() {
    let [fewer, more] = [5, 20].map(|count| opened("inhabitant::literal", &sequence(count)));
    assert!(0 < fewer, "a value is tried");
    assert_eq!(fewer, more);
}
