//! A unit compiles to the same bytes, or is refused in the same words, whatever helpers finish of it ahead of the walk, the elaborator's or the certifier's.

use {
    super::test_support::*,
    crate::*,
    curios_cert::{Alongside, CERTIFY_DECLARATION, Rechecked, Refusal, certify_definitions},
    curios_common::Digest,
    curios_core::{DEFAULT_BUDGET, Definitions},
    curios_elab::{DEMAND_TAKEN, Walked},
    curios_module::{SYNTAX, UnitSource},
    curios_prelude::with_prelude,
    curios_profile::{Recorded, test_support::*, trace},
    curios_unit::{Predecessors, Unit, certifying_with_helpers},
    std::{cell::Cell, collections::BTreeSet, thread, time::Duration},
};

/// `source` compiled whole as the unit `/lib` with up to `helpers` helpers, or the report it is refused with, positions and all, and beside it how many declarations the walk took from them. The walk stops for `pause` each time it says how far it has come, so helpers join it and get ahead.
fn helped(source: &str, helpers: usize, pause: Duration) -> (Result<Unit, String>, usize) {
    let modules = mounted("lib", source);
    let mut walked = |_: Walked<'_>| thread::sleep(pause);
    let capture = Capture::default();
    let compiled = trace(capture.clone(), Recorded::Costs(&[]), || {
        with_prelude(|prelude| {
            compile_unit(
                &Judging {
                    helpers,
                    ..Judging::default()
                },
                Predecessors::over(prelude),
                &SYNTAX,
                &UnitSource::mounted(&modules),
                None,
                &|_| {},
                Telling {
                    walked: Some(&mut walked),
                    ..Telling::default()
                },
            )
            .map_err(String::from)
        })
    });

    (compiled, capture.timeline().observed(DEMAND_TAKEN).count())
}

/// What `source` comes to with the walk alone.
fn alone(source: &str) -> Result<Unit, String> {
    let (compiled, taken) = helped(source, 0, Duration::ZERO);
    assert_eq!(taken, 0, "no helper finished anything");

    compiled
}

/// What `source` comes to with one helper and with several: at the walk's own pace, where a unit this small is done before any joins, and with the walk slowed until they finish a declaration it then takes, so that what is compared is made of theirs.
fn with_helpers(source: &str) -> Vec<(String, Result<Unit, String>)> {
    let longest = Duration::from_secs(2);
    let mut compiled = Vec::new();
    for helpers in [1, 4, 9] {
        compiled.push((
            format!("{helpers} at the walk's own pace"),
            helped(source, helpers, Duration::ZERO).0,
        ));
        let mut pause = Duration::from_millis(4);
        loop {
            let (trailed, taken) = helped(source, helpers, pause);
            if taken > 0 {
                compiled.push((format!("{helpers} ahead, {taken} taken"), trailed));
                break;
            }
            pause *= 2;
            assert!(
                pause < longest,
                "{helpers} helpers finished nothing the walk took"
            );
        }
    }

    compiled
}

/// That `source` compiles, and is stored alike whatever helpers it had.
fn stored_alike(source: &str) {
    let alone = alone(source).expect("the unit compiles");
    for (how, unit) in with_helpers(source) {
        let unit = unit.unwrap_or_else(|error| panic!("{how}: {error}"));
        assert_stored_alike(&alone, &unit);
        assert_eq!(lints_of(&alone), lints_of(&unit), "{how}");
    }
    assert_eq!(certified_alike(&alone, DEFAULT_BUDGET), Vec::new());
}

/// What the certifier says of `unit`'s module on `budget` with up to `helpers` helpers, `pause` taken before each item it comes to, how many verdicts it took from them, and how many items it and they judged, all told.
fn certified(
    unit: &Unit,
    budget: u64,
    helpers: usize,
    pause: Duration,
) -> (Rechecked<Definitions>, usize, usize) {
    let capture = Capture::default();
    let taken = Cell::new(0);
    let rechecked = trace(capture.clone(), Recorded::Costs(&[]), || {
        with_prelude(|prelude| {
            let globals = globals(Predecessors::over(prelude));
            certifying_with_helpers(
                helpers,
                &globals,
                unit.core(),
                (budget, SYNTAX),
                |alongside| {
                    let trailing = |item: &Digest| {
                        thread::sleep(pause);
                        let records = alongside
                            .records
                            .map_or_else(Vec::new, |records| records(item));
                        taken.set(taken.get() + usize::from(!records.is_empty()));

                        records
                    };

                    certify_definitions(
                        unit.core(),
                        budget,
                        None,
                        &globals,
                        None,
                        Alongside {
                            records: Some(&trailing),
                            ..alongside
                        },
                        SYNTAX,
                    )
                    .0
                },
            )
        })
    });
    let judged = capture.timeline().named(CERTIFY_DECLARATION).count();

    (rechecked, taken.get(), judged)
}

/// What the certifier refuses of `unit`'s module on `budget`, by name and error: the same whatever helpers it had, and where it refuses nothing the same module and the same record of it, each item judged once by whoever judged it.
fn certified_alike(unit: &Unit, budget: u64) -> Vec<Refusal> {
    let longest = Duration::from_secs(2);
    let (alone, taken, _) = certified(unit, budget, 0, Duration::ZERO);
    assert_eq!(taken, 0, "no helper judged anything");
    for helpers in [1, 4, 9] {
        let mut pause = Duration::from_millis(4);
        let (helped, judged) = loop {
            let (helped, taken, judged) = certified(unit, budget, helpers, pause);
            if taken > 0 {
                break (helped, judged);
            }
            pause *= 2;
            assert!(
                pause < longest,
                "{helpers} helpers judged nothing the walk took"
            );
        };
        assert_eq!(helped.refusals(), alone.refusals(), "{helpers} helpers");
        if let (Some(helped), Some(alone)) = (helped.accepted(), alone.accepted()) {
            assert_eq!(helped.certification(), alone.certification());
            assert_eq!(helped.as_definitions(), alone.as_definitions());
            assert_eq!(judged, unit.core().items.len(), "{helpers} helpers");
        }
    }

    alone.into_refusals()
}

/// On a budget too small for some of its items the certifier refuses those, whoever judged the others, and nothing waits for an item a helper refused.
#[test]
fn a_unit_the_certifier_refuses_part_of_is_refused_alike() {
    let unit = alone(UNIT).expect("the unit compiles");

    let refused = certified_alike(&unit, 200)
        .iter()
        .map(|refusal| refusal.name)
        .collect::<BTreeSet<_>>();

    assert!(
        (1..unit.core().items.len()).contains(&refused.len()),
        "{} of {} items refused",
        refused.len(),
        unit.core().items.len()
    );
}

/// That `source` is refused with `expected` among its words, and in the same report whatever helpers it had.
fn refused_alike(source: &str, expected: &str) {
    let alone = alone(source).err().expect("a refusal");
    assert!(alone.contains(expected), "another refusal: {alone}");
    for (how, refused) in with_helpers(source) {
        assert_eq!(refused.err().as_deref(), Some(&*alone), "{how}");
    }
}

/// A unit of a family, a record, a concept with witnesses, a group, a proof and definitions over them, written in an order its declarations do not elaborate in, and one lint.
const UNIT: &str = r#"
    use /std/{Nat, Str, Show, Eq, List}

    pub let measured: Nat = Measured/measure(Shape/box(2, 3)) + Measured/measure(pair);

    pub let shown: Str = Show/show(Shape/dot());

    satisfy Measured(Pair) {
        measure(pair) => pair.first + pair.second,
    }

    satisfy Show(Shape) {
        show(shape) => match shape | dot() => "dot" | box(_, _) => "box" end,
    }

    satisfy Measured(Shape) {
        measure(shape) => area(shape),
    }

    pub concept Measured(A: Type): pub Type {
        measure(A) -> Nat,
    }

    pub let pair: Pair = Pair { first = twice, second = area(Shape/box(2, 3)) };

    pub let area(shape: Shape) -> Nat =>
        match shape | dot() => 0 | box(w, h) => w * h end;

    pub let twice: Nat = double(2);

    pub let same(n: Nat) -> Eq()(double(n), n + n) => Eq/refl();

    pub let double(n: Nat) -> Nat => n + n;

    pub let unread(n: Nat) -> Nat => 1;

    pub let total(xs: List(Nat)) -> Nat =>
        match xs | [] => 0 | [x, ..rest] => x + total(rest) end;

    pub induct Shape: pub Type
    | dot()
    | box(Nat, Nat)
    end

    pub struct Pair: pub Type {
        first: Nat,
        second: Nat,
    }
"#;

#[test]
fn a_unit_is_stored_alike_whatever_helpers_it_had() {
    stored_alike(UNIT);
}

#[test]
fn a_refusal_of_the_elaborator_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat, Str}

        pub let after: Nat = wrong + 1;
        pub let wrong: Nat = "text";
        pub let sound: Nat = 2;
        pub let also: Str = sound;
        "#,
        "Str",
    );
}

/// The certifier judges what a helper elaborated as it judges what the walk did: a recursion not shown to end, at a type with no value, which the elaborator accepts.
#[test]
fn a_refusal_of_the_certifier_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub let after: Nat = f(2);
        pub induct Empty: pub Type end
        pub let spin(k: Nat) -> Empty => spin(k);
        pub let f(n: Nat) -> Nat => n;
        "#,
        "no value of what it answers",
    );
}

#[test]
fn a_refusal_of_erasure_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub let sound: Nat = 2;
        pub struct P: pub Prop {
            n: Nat,
        }
        pub let twice(n: Nat) -> Nat => n + n;
        pub let four: Nat = twice(sound);
        pub let eight: Nat = twice(four);
        "#,
        "Nat",
    );
}

/// What reads a declaration that holds a goal elaborates over its type, and what reads that elaborates too: the walk makes both, since no helper is handed the goal's.
#[test]
fn a_goal_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub let further: Nat = reads + twice(4);
        pub let reads: Nat = open(2) + twice(3);
        pub let open(n: Nat) -> Nat => ?;
        pub let twice(n: Nat) -> Nat => n + n;
        "#,
        "twice",
    );
}

/// A cycle through a witness that no recursion holds: a type with a function.
#[test]
fn a_refused_cycle_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub let sound: Nat = 2;
        pub struct Key: pub Type {}
        pub concept Holding(K: Type): pub Type {
            holding: Type,
        }
        pub let Forest: Type = Holding/holding(@Key);
        pub struct Tree: pub Type { held: Forest }
        satisfy Holding(Key) {
            holding = Tree,
        }
        pub let after: Nat = sound + 1;
        "#,
        "Forest",
    );
}

/// The walk alone finds a recursion, whichever declaration a helper was asked for first, and what reads one waits for it: one its members write, one through a witness, and one of types.
#[test]
fn a_recursion_is_stored_alike() {
    stored_alike(
        r#"
        use /std/{Nat, Bool, Str, Show, List}

        pub let parity: Bool = even(4);
        pub let odd(n: Nat) -> Bool => match n | 0 => false | m + 1 => even(m) end;
        pub let even(n: Nat) -> Bool => match n | 0 => true | m + 1 => odd(m) end;

        pub let text: Str = Show/show(Rose/node(1, []));
        satisfy Show(Rose) {
            show(rose) => match rose | node(_, below) => all(below) end,
        }
        pub let all(roses: List(Rose)) -> Str =>
            match roses | [] => "." | [rose, ..rest] => Str/concat(Show/show(rose), all(rest)) end;
        pub induct Rose: pub Type
        | node(Nat, List(Rose))
        end

        pub let size(tree: Tree) -> Nat => match tree | leaf() => 1 | grown(_) => 2 end;
        pub induct Tree: pub Type
        | leaf()
        | grown(Forest)
        end
        pub induct Forest: pub Type
        | bare()
        | planted(Tree, Forest)
        end

        pub let filler: Nat = size(Tree/leaf()) + 3;
        "#,
    );
}

/// Helpers each elaborate one of the two and see no other: the walk refuses the second, as it does alone.
#[test]
fn a_second_witness_at_a_key_is_refused_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub struct Mine: pub Type {
            n: Nat,
        }
        pub concept Measured(A: Type): pub Type {
            measure(A) -> Nat,
        }
        satisfy Measured(Mine) {
            measure(m) => m.n,
        }
        satisfy Measured(Mine) {
            measure(m) => m.n + 1,
        }
        pub let read: Nat = Measured/measure(Mine { n = 1 });
        "#,
        "Measured",
    );
}
