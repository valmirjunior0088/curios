//! The proof of a bound of many conditions, or from a fact of many, under a recorder: how many applications the elaborator reads to write it.

use {
    crate::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::{Entrypoint, RootSource},
};

/// How many applications a check elaborates of a program that declares `counted`, which `prove()` proves.
fn elaborated(counted: &str) -> usize {
    let (applications, proved) = asked("", counted);
    assert!(proved, "the bound is proved");

    applications
}

/// How many applications a check elaborates of a program that declares `declared` and `counted`, which `prove()` is asked for, and whether it is proved.
fn asked(declared: &str, counted: &str) -> (usize, bool) {
    recorded("apply::elaborate_apply", declared, counted)
}

/// How many spans called `span` a check records of the program [`asked`] checks, and whether its bound is proved.
fn recorded(span: &str, declared: &str, counted: &str) -> (usize, bool) {
    let entrypoint = fill!(
        r#"use /std/{Bool, Io, List, Nat, prove}
use /std/Bool/{Holds}

def all(n: Nat, b: Bool) -> Bool =>
    match n | 0 => true | k + 1 => b && all(k, b) end;
def each(n: Nat, p: (Nat) -> Bool) -> Bool =>
    match n | 0 => true | k + 1 => p(k) && each(k, p) end;
def both(a: Bool, b: Bool) -> Bool =>
    match a | true => b | false => false end;

${declared}
def _counted${counted} => prove();

Io/pure(())
"#,
        declared,
        counted
    )
    .parse::<Entrypoint>()
    .expect("the bound parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let capture = Capture::default();
    let checked = trace(capture.clone(), Recorded::Costs(TALLIES), || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });

    (capture.timeline().named(span).count(), checked.is_ok())
}

/// The proof of each conjunct is read once, however many it is joined with: twice the conjuncts take fewer than three times the applications, where reading each proof again with every conjunct joined to it takes nearly four.
#[test]
fn a_joined_proof_is_read_once() {
    let [fewer, more] = [60, 120].map(|count| {
        elaborated(&fill!(
            "(b: Bool, held: Holds(b)) -> Holds(all(${count}, b))",
            count
        ))
    });
    assert!(
        0 < fewer && more < fewer * 3,
        "{more} applications elaborated for 120 conjuncts and {fewer} for 60"
    );
}

/// A bound is refused beside a fact of many conditions as the fact is read, and none of them is told as a fact of its own where none is asked under another: twice the conditions take fewer than three times the applications. The fact is a recursion's call, and the same conditions written out.
#[test]
fn a_bound_is_refused_beside_many_conditions_that_stand_by_themselves() {
    let recursion = |count: usize| fill!("each(${count}, p)", count);
    let written = |count: usize| {
        (0..count)
            .map(|at| fill!("p(${at})", at))
            .collect::<Vec<_>>()
            .join(" && ")
    };

    for held in [&recursion as &dyn Fn(usize) -> String, &written] {
        let [fewer, more] = [30, 60].map(|count| {
            let (applications, proved) = asked(
                "",
                &fill!(
                    "(p: (Nat) -> Bool, x: Nat, held: Holds(${held})) -> Holds(x <= 1)",
                    held = held(count)
                ),
            );
            assert!(!proved, "nothing says that it is at most one");

            applications
        });
        assert!(
            0 < fewer && more < fewer * 3,
            "{more} applications elaborated for 60 conditions and {fewer} for 30: {}",
            held(3)
        );
    }
}

/// A condition asked under another is told past those of its own step, however many steps come before it: a bound the last step gives takes fewer than three times the applications where the steps are twice as many, and a proof past every step takes many times as many.
#[test]
fn a_condition_that_rests_on_another_is_told_past_its_own_step() {
    let marks = r#"def marks(n: Nat, xs: List(Nat)) -> Bool =>
    match n
    | 0 => true
    | k + 1 => k < List/length(xs) && List/get(xs, k) == 0 && marks(k, xs)
    end;"#;
    let [few, more, most] = [10, 20, 40].map(|count| {
        let (applications, proved) = asked(
            marks,
            &fill!(
                "(xs: List(Nat), at: Holds(0 < List/length(xs)), held: Holds(marks(${count}, xs))) -> Holds(List/get(xs, 0) <= 0)",
                count
            ),
        );
        assert!(proved, "the last step says that it is nought");

        applications
    });
    assert!(
        0 < few && more < few * 3 && most < more * 3,
        "{few} applications elaborated for 10 steps, {more} for 20 and {most} for 40"
    );
}

/// What a bound costs beside a fact whose conditions need one another, over what reading the fact does, grows as the fact: each condition is stated once and proved where the bound's proof names it, and what is left is not read again at each. Twice the conditions take fewer than three times the applications, where a proof for each past every one before it takes well over that. One condition every later one needs, one pair at the end of a long fact, and pairs alone, each later one of which holds a proof of its own.
#[test]
fn a_condition_that_rests_on_another_is_proved_where_a_proof_names_it() {
    let chain = |count: usize, condition: fn(usize) -> String| {
        (0..count).map(condition).collect::<Vec<_>>().join(" && ")
    };
    let one_index = |count: usize| {
        (
            fill!(
                "xs: List(Nat), i: Nat, p: (Nat) -> Bool, held: Holds(i < List/length(xs) && ${held})",
                held = chain(count, |at| fill!("p(List/get(xs, i) + ${at})", at))
            ),
            fill!("p(List/get(xs, i) + ${last})", last = count - 1),
        )
    };
    let pair_at_the_end = |count: usize| {
        (
            fill!(
                "x: Nat, p: (Nat) -> Bool, held: Holds(${held} && x != 0 && 10 / x > 1)",
                held = chain(count, |at| fill!("p(${at})", at))
            ),
            "10 / x > 1".to_string(),
        )
    };
    let an_index_each = |count: usize| {
        let pairs = count.div_ceil(2);
        let indices = (0..pairs)
            .map(|at| fill!("i${at}: Nat", at))
            .collect::<Vec<_>>()
            .join(", ");
        (
            fill!(
                "xs: List(Nat), ${indices}, held: Holds(${held})",
                indices,
                held = chain(pairs, |at| fill!(
                    "i${at} < List/length(xs) && List/get(xs, i${at}) != ${at}",
                    at
                ))
            ),
            fill!("List/get(xs, i${last}) != ${last}", last = pairs - 1),
        )
    };

    for fact in [
        &one_index as &dyn Fn(usize) -> (String, String),
        &pair_at_the_end,
        &an_index_each,
    ] {
        let [fewer, more] = [15, 30].map(|count| {
            let (binders, bound) = fact(count);
            let beside = |bound: &str| {
                elaborated(&fill!(
                    "(${binders}) -> Holds(${bound})",
                    binders = binders,
                    bound
                ))
            };

            // The bound names the fact's own terms, so what stating it takes is left in.
            beside(&bound) - beside("true")
        });
        assert!(
            0 < fewer && more < fewer * 3,
            "{more} applications elaborated beside 30 conditions and {fewer} beside 15: {}",
            fact(3).0
        );
    }
}

/// A read at an index that is itself read, and that one again, is told as deep as it goes: six reads each at the last take a few times what three do, where walking the proof of each again wherever a later one holds it takes as many times more at every read.
#[test]
fn a_read_at_a_read_is_told_once() {
    let deep = |count: usize| {
        let mut index = "i".to_string();
        let mut conditions = Vec::new();
        for _ in 0..count {
            conditions.push(fill!("${index} < List/length(p)", index));
            index = fill!("List/get(p, ${index})", index);
        }
        let binders = fill!(
            "p: List(Nat), i: Nat, held: Holds(${held})",
            held = conditions.join(" && ")
        );
        let beside = |bound: &str| {
            elaborated(&fill!(
                "(${binders}) -> Holds(${bound})",
                binders = binders,
                bound
            ))
        };

        // The bound names the fact's own reads, so what stating it takes is left in.
        beside(&conditions[count - 1]) - beside("true")
    };

    let [fewer, more] = [3, 6].map(deep);
    assert!(
        0 < fewer && more < fewer * 16,
        "{more} applications elaborated at 6 reads and {fewer} at 3"
    );
}

/// A report asks no search for the proof of a value where a condition its refusal was told states it: a bound refused beside twice as many indices, each below the length by the fact, is asked again over the facts in scope no more often, where a report that searched for the proof of each value it names asks for each.
#[test]
fn a_report_looks_for_a_proof_among_what_its_refusal_was_told() {
    let asked_again = |count: usize| {
        let indices = (0..count)
            .map(|at| fill!("i${at}: Nat", at))
            .collect::<Vec<_>>()
            .join(", ");
        let held = (0..count)
            .map(|at| fill!("i${at} < List/length(xs) && List/get(xs, i${at}) != 0", at))
            .collect::<Vec<_>>()
            .join(" && ");
        let (searches, proved) = recorded(
            "entailment::from_hypotheses",
            "",
            &fill!(
                "(xs: List(Nat), ${indices}, held: Holds(${held}), last: Holds(i${last} < List/length(xs))) -> Holds(List/get(xs, i${last}) <= 2)",
                indices,
                held,
                last = count - 1
            ),
        );
        assert!(!proved, "the facts say only that it is not nought");

        searches
    };

    let [fewer, more] = [3, 6].map(asked_again);
    assert!(0 < fewer, "the bound is asked again over the facts");
    assert_eq!(fewer, more, "searches beside 3 indices and beside 6");
}

/// What is left of a fact of many conditions is read once, however many steps take one of them off: twice the conditions take fewer than three times the applications, where reading what is left at each step takes well over three. The last condition of a chain that all hold, by a law and by the facts the search reads, a bound each of a chain of alternatives gives, and one beside conditions that calls of the program's own join, each handed what is left.
#[test]
fn what_is_left_of_a_fact_is_read_once() {
    let chain = |count: usize, joined: &str, condition: fn(usize) -> String| {
        (0..count).map(condition).collect::<Vec<_>>().join(joined)
    };
    let opaque = |count: usize| {
        fill!(
            "(p: (Nat) -> Bool, held: Holds(${held})) -> Holds(p(${last}))",
            held = chain(count, " && ", |at| fill!("p(${at})", at)),
            last = count - 1
        )
    };
    let bounds = |count: usize| {
        fill!(
            "(x: Nat, y: Nat, held: Holds(${held} && y <= 3)) -> Holds(y <= 4)",
            held = chain(count, " && ", |at| fill!("x <= ${at}", at))
        )
    };
    let one_of = |count: usize| {
        fill!(
            "(x: Nat, held: Holds(${held})) -> Holds(x < ${count})",
            held = chain(count, " || ", |at| fill!("x == ${at}", at)),
            count
        )
    };
    let called = |count: usize| {
        let held = (0..count).fold("true".to_string(), |rest, at| {
            fill!("both(p(${at}), ${rest})", at, rest)
        });
        fill!(
            "(p: (Nat) -> Bool, x: Nat, low: Holds(x <= 2), held: Holds(${held})) -> Holds(x <= 3)",
            held
        )
    };

    for program in [
        &opaque as &dyn Fn(usize) -> String,
        &bounds,
        &one_of,
        &called,
    ] {
        let [fewer, more] = [60, 120].map(|count| elaborated(&program(count)));
        assert!(
            0 < fewer && more < fewer * 3,
            "{more} applications elaborated for 120 conditions and {fewer} for 60: {}",
            program(3)
        );
    }
}

/// A condition refused among many is searched for once, however many are proved before it: twice the conditions take fewer than three times the searches, where searching again all that is left at each of them takes nearly four.
#[test]
fn a_condition_refused_among_many_is_searched_for_once() {
    let [fewer, more] = [10, 20].map(|count| {
        let binders = (0..count)
            .map(|at| fill!("x${at}: Nat, h${at}: Holds(x${at} <= 3)", at))
            .collect::<Vec<_>>()
            .join(", ");
        let conditions = (0..count)
            .map(|at| fill!("x${at} <= 4", at))
            .collect::<Vec<_>>()
            .join(" && ");
        let (searches, proved) = recorded(
            "entailment::entail",
            "",
            &fill!(
                "(${binders}, y: Nat) -> Holds(${conditions} && y <= 4)",
                binders,
                conditions
            ),
        );
        assert!(!proved, "nothing is said of `y`");

        searches
    });
    assert!(
        0 < fewer && more < fewer * 3,
        "{more} searches for 20 conditions and {fewer} for 10"
    );
}

/// Two conditions the second of which needs the first are asked for no contradiction of the facts, since the search for each comparison finds one: a claim nothing reads is.
#[test]
fn two_conditions_are_asked_for_no_contradiction_of_the_facts() {
    let sought = |counted: &str| recorded("entailment::contradiction", "", counted);

    let (searches, proved) = sought("(b: Bool, x: Nat, low: Holds(x <= 2)) -> Holds(b)");
    assert!(
        !proved && 0 < searches,
        "nothing searched the facts for `b`"
    );

    for (most, follows) in [("4", true), ("2", false)] {
        let (searches, proved) = sought(&fill!(
            "(xs: List(Nat), i: Nat, g: Holds(i < List/length(xs)), h: Holds(List/get(xs, i) <= 3)) -> Holds(i < List/length(xs) && List/get(xs, i) <= ${most})",
            most
        ));
        assert_eq!(proved, follows, "at most {most}");
        assert_eq!(
            searches, 0,
            "at most {most}: each condition's own search reads the facts"
        );
    }
}

/// A condition asked under another is given no name for what it is handed, since it is no term outside that one's arm: a claim beside a division is asked over none, and one that needs a name is.
#[test]
fn a_condition_asked_under_another_is_given_no_name() {
    let vectors = r#"induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
def num(n: Nat, m: Nat, e: /std/Eq()(n, m)) -> Nat => n + m;
def val(n: Nat, v: Vect(n), s: Nat) -> Nat =>
    s + (match v | nil() => 0 | cons(k, r) => num(n, k + 1, /std/Eq/refl()) end);"#;
    let (named, proved) = recorded(
        "entailment::with_names",
        vectors,
        "(y: Nat, z: Nat, v: Vect(y + z), s: Nat) -> Holds(s <= val(y + z, v, s) + s)",
    );
    assert!(
        proved && 0 < named,
        "a call opened at a sum is read over a name for it"
    );

    let (named, proved) = recorded(
        "entailment::with_names",
        "",
        "(x: Nat, held: Holds(x != 0 && 10 / x > 1)) -> Holds(x <= 3)",
    );
    assert!(!proved, "`x` may be four or five");
    assert_eq!(named, 0, "askings over a name for `10 / x`");
}

/// A claim refused beside facts that each give one of two truth values is asked once more for each of them and no oftener, the first case not shown ending them all: twice the facts take fewer than three times the readings. One proved without them reads them for no such case.
#[test]
fn a_refused_claim_is_asked_once_more_for_each_fact_that_gives_one_of_two() {
    let read = |count: usize, most: usize, spoken_of: bool| {
        let facts = (0..count)
            .map(|at| {
                let beside = match spoken_of {
                    true => fill!(", w${at}: (Holds(g(x + ${at}))) -> Holds(c)", at),
                    false => String::new(),
                };

                fill!("h${at}: Holds(g(x + ${at}) || c)${beside}", at, beside)
            })
            .collect::<Vec<_>>()
            .join(", ");

        recorded(
            "entailment::open_decisions",
            "",
            &fill!(
                "(x: Nat, c: Bool, g: (Nat) -> Bool, low: Holds(x <= 3), ${facts}) -> Holds(x <= ${most})",
                facts,
                most
            ),
        )
    };

    assert_eq!(read(12, 3, true), (0, true));
    let [fewer, more] = [6, 12].map(|count| {
        let (readings, proved) = read(count, 2, true);
        assert!(!proved, "nothing says that `x` is no 3");

        readings
    });
    assert!(
        0 < fewer && more < fewer * 3,
        "{more} readings for 12 facts and {fewer} for 6"
    );

    // Where nothing else speaks of what each fact chooses between, settling it would leave the claim as it was refused, so none is opened.
    let [few, many] = [6, 12].map(|count| read(count, 2, false));
    assert_eq!(few, many);
    assert!(
        few.0 > 0 && !few.1,
        "the claim is asked by cases, and refused"
    );

    // Nor where each hands on a type its scope is given: a parameter of that type states no truth value, and says nothing of any.
    let generic = |count: usize| {
        let facts = (0..count)
            .map(|at| fill!("h${at}: Holds(asked(T, y, ${at}, x) || c)", at))
            .collect::<Vec<_>>()
            .join(", ");

        recorded(
            "entailment::open_decisions",
            "def asked(T: Type, y: T, at: Nat, n: Nat) -> Bool => match n | 0 => at == 0 | k + 1 => asked(T, y, at, k) end;",
            &fill!(
                "(T: Type, y: T, x: Nat, c: Bool, low: Holds(x <= 3), ${facts}) -> Holds(x <= 2)",
                facts
            ),
        )
    };
    assert_eq!(generic(6), few);
    assert_eq!(generic(12), few);
}

/// A guard that stands in a claim inside the proof an operation holds alone is no term to rewrite: that proof is one value however it is written.
#[test]
fn a_guard_in_an_operations_proof_alone_is_rewritten_nowhere() {
    let (carried, proved) = recorded(
        "entailment::carry",
        "def _under(xs: List(Nat), i: Nat, m: Nat) -> Nat =>\n    match Nat/lt(i, List/length(xs)) | true => let _: Holds(List/get(xs, i) <= m) = prove(); 1 | false => 0 end;",
        "() -> Holds(true)",
    );
    assert!(!proved, "nothing says that the element is at most `m`");
    assert_eq!(carried, 0);

    let (carried, proved) = recorded(
        "entailment::carry",
        "",
        "(g: (Bool) -> Bool, ok: (Nat) -> Bool, n: Nat, h: Holds(ok(n)), q: Holds(g(ok(n)))) -> Holds(g(true))",
    );
    assert!(proved, "what holds is put for the call that says so");
    assert!(carried > 0, "a rewrite is counted");
}

/// A guard written with an operator is told under two spellings, and one rewritten by the other says nothing: a claim it does not prove is searched for as often as under the same guard written by its function.
#[test]
fn a_fact_that_comes_to_hold_of_itself_asks_no_search_again() {
    let [by_operator, by_function] = ["i < n", "Nat/lt(i, n)"].map(|guard| {
        let (searches, proved) = recorded(
            "entailment::entail",
            &fill!(
                "def _under(i: Nat, n: Nat, m: Nat) -> Nat =>\n    match ${guard} | true => let _: Holds(i < m) = prove(); 1 | false => 0 end;",
                guard
            ),
            "() -> Holds(true)",
        );
        assert!(!proved, "nothing says that it is under `m`");

        searches
    });
    assert!(by_function > 0, "the claim is searched for");
    assert_eq!(by_operator, by_function);
}
