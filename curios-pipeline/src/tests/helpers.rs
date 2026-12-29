//! A unit compiles to the same bytes, or is refused in the same words, whatever helpers finish of it ahead of the walk, the elaborator's or the certifier's: compiled whole, and over an earlier version of itself.

use {
    super::test_support::*,
    crate::*,
    curios_cert::{CERTIFY_DECLARATION, Refusal},
    curios_common::Digest,
    curios_core::{DEFAULT_BUDGET, Declarations},
    curios_elab::{DEMAND_TAKEN, Walked},
    curios_lower::UnitSource,
    curios_prelude::with_prelude,
    curios_profile::{Recorded, test_support::*, trace},
    curios_surface::SYNTAX,
    curios_unit::{
        Alongside, CertifiedBaseline, Predecessors, Rechecked, Unit, certify_declarations,
        certifying_with_helpers,
    },
    std::{cell::Cell, collections::BTreeSet, thread, time::Duration},
};

/// `source` compiled as the unit `/lib`, whole or over `baseline`, with up to `helpers` helpers, or the report it is refused with, positions and all, and beside it how many declarations the walk took from them. The walk stops for `pause` each time it says how far it has come, so helpers join it and get ahead.
fn helped(
    source: &str,
    baseline: Option<&Unit>,
    helpers: usize,
    pause: Duration,
) -> (Result<Unit, String>, usize) {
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
                baseline.map(|baseline| Over {
                    baseline,
                    moved: &[false; 2],
                    candidates: None,
                }),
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

/// What `source` comes to, whole or over `baseline`, with the walk alone.
fn alone(source: &str, baseline: Option<&Unit>) -> Result<Unit, String> {
    let (compiled, taken) = helped(source, baseline, 0, Duration::ZERO);
    assert_eq!(taken, 0, "no helper finished anything");

    compiled
}

/// What `source` comes to, whole or over `baseline`, with one helper and with several: at the walk's own pace, where a unit this small is done before any joins, and with the walk slowed until they finish a declaration it then takes, so that what is compared is made of theirs.
fn with_helpers(source: &str, baseline: Option<&Unit>) -> Vec<(String, Result<Unit, String>)> {
    let longest = Duration::from_secs(2);
    let mut compiled = Vec::new();
    for helpers in [1, 4, 9] {
        compiled.push((
            format!("{helpers} at the walk's own pace"),
            helped(source, baseline, helpers, Duration::ZERO).0,
        ));
        let mut pause = Duration::from_millis(4);
        loop {
            let (trailed, taken) = helped(source, baseline, helpers, pause);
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

/// What `source` comes to with a walk so slow that one helper has made all it will before the walk has gone far, on a machine that is not starved. Where it has not, the walk took something of it all the same, and what is compared is another schedule, which has to answer alike too.
fn far_behind(source: &str) -> Result<Unit, String> {
    let mut pause = Duration::from_millis(150);
    loop {
        let (compiled, taken) = helped(source, None, 1, pause);
        if taken > 0 {
            return compiled;
        }
        pause *= 2;
        assert!(
            pause < Duration::from_secs(5),
            "a helper finished nothing the walk took"
        );
    }
}

/// That `source` compiles, whole or over `baseline`, and is stored alike whatever helpers it had.
fn stored_alike(source: &str, baseline: Option<&Unit>) {
    let alone = alone(source, baseline).expect("the unit compiles");
    for (how, unit) in with_helpers(source, baseline) {
        let unit = unit.unwrap_or_else(|error| panic!("{how}: {error}"));
        assert_stored_alike(&alone, &unit);
        assert_eq!(lints_of(&alone), lints_of(&unit), "{how}");
    }
    assert_eq!(
        certified_alike(&alone, baseline, DEFAULT_BUDGET),
        Vec::new()
    );
}

/// What the certifier says of `unit`'s module, over `baseline` where it has one, on `budget` with up to `helpers` helpers, `pause` taken before each item it is to judge, how many verdicts it took from them, and how many items it and they judged, all told.
fn certified(
    unit: &Unit,
    baseline: Option<&Unit>,
    budget: u64,
    helpers: usize,
    pause: Duration,
) -> (Rechecked<Declarations>, usize, usize) {
    let capture = Capture::default();
    let taken = Cell::new(0);
    let rechecked = trace(capture.clone(), Recorded::Costs(&[]), || {
        with_prelude(|prelude| {
            let globals = globals(Predecessors::over(prelude));
            certifying_with_helpers(
                helpers,
                &globals,
                (unit.core(), unit.traces().order()),
                budget,
                |alongside| {
                    let trailing = |item: &Digest| {
                        thread::sleep(pause);
                        let records = alongside
                            .records
                            .iter()
                            .flat_map(|held| held(item))
                            .collect::<Vec<_>>();
                        taken.set(taken.get() + usize::from(!records.is_empty()));

                        records
                    };

                    certify_declarations(
                        unit.core(),
                        budget,
                        None,
                        &globals,
                        baseline.map(|baseline| CertifiedBaseline {
                            baseline: baseline.filed(),
                            places: unit.places(),
                        }),
                        Alongside {
                            records: &[&trailing],
                            ..alongside
                        },
                    )
                    .0
                },
            )
        })
    });
    let judged = capture.timeline().named(CERTIFY_DECLARATION).count();

    (rechecked, taken.get(), judged)
}

/// What the certifier refuses of `unit`'s module on `budget`, over `baseline` where it has one, by name and error: the same whatever helpers it had, and where it refuses nothing the same module and the same record of it, each item the walk judges alone judged once by whoever judged it.
fn certified_alike(unit: &Unit, baseline: Option<&Unit>, budget: u64) -> Vec<Refusal> {
    let longest = Duration::from_secs(2);
    let (alone, taken, walked) = certified(unit, baseline, budget, 0, Duration::ZERO);
    assert_eq!(taken, 0, "no helper judged anything");
    for helpers in [1, 4, 9] {
        let mut pause = Duration::from_millis(4);
        let (helped, judged) = loop {
            let (helped, taken, judged) = certified(unit, baseline, budget, helpers, pause);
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
            assert_eq!(helped.as_declarations(), alone.as_declarations());
            assert_eq!(judged, walked, "{helpers} helpers");
        }
    }

    alone.into_refusals()
}

/// On a budget too small for some of its items the certifier refuses those, whoever judged the others, and nothing waits for an item a helper refused.
#[test]
fn a_unit_the_certifier_refuses_part_of_is_refused_alike() {
    let unit = alone(UNIT, None).expect("the unit compiles");

    let refused = certified_alike(&unit, None, 200)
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

/// That `source`, whole or over `baseline`, is refused with `expected` among its words, and in the same report whatever helpers it had.
fn refused_alike(source: &str, baseline: Option<&Unit>, expected: &str) {
    let alone = alone(source, baseline).err().expect("a refusal");
    assert!(alone.contains(expected), "another refusal: {alone}");
    for (how, refused) in with_helpers(source, baseline) {
        assert_eq!(refused.err().as_deref(), Some(&*alone), "{how}");
    }
}

/// A unit of a family, a record, a concept with witnesses, a group, a proof and definitions over them, written in an order its declarations do not elaborate in, and one lint.
const UNIT: &str = r#"
    use /std/{Nat, Str, Show, Eq, List}

    pub def measured: Nat = Measured/measure(Shape/box(2, 3)) + Measured/measure(pair);

    pub def shown: Str = Show/show(Shape/dot());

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

    pub def pair: Pair = Pair { first = twice, second = area(Shape/box(2, 3)) };

    pub def area(shape: Shape) -> Nat =>
        match shape | dot() => 0 | box(w, h) => w * h end;

    pub def twice: Nat = double(2);

    pub def same(n: Nat) -> Eq()(double(n), n + n) => Eq/refl();

    pub def double(n: Nat) -> Nat => n + n;

    pub def unread(n: Nat) -> Nat => 1;

    pub def total(xs: List(Nat)) -> Nat =>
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
    stored_alike(UNIT, None);
}

#[test]
fn a_refusal_of_the_elaborator_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat, Str}

        pub def after: Nat = wrong + 1;
        pub def wrong: Nat = "text";
        pub def sound: Nat = 2;
        pub def also: Str = sound;
        "#,
        None,
        "Str",
    );
}

/// A helper has the room each stage takes for a walk (`curios_common::grown`): it publishes a record of more fields than a thread's own stack holds the telescope of, for what reads it.
#[test]
fn a_helper_finishes_what_reads_a_record_of_many_fields() {
    let fields = (0..12_000)
        .map(|field| format!("f{field}: Nat,\n"))
        .collect::<String>();
    let readers = (0..8)
        .map(|reader| {
            format!("pub def read{reader}(wide: Wide) -> Nat => wide.f{reader} + {reader};\n")
        })
        .collect::<String>();
    let source =
        format!("use /std/{{Nat}}\n\npub struct Wide: pub Type {{\n{fields}}}\n\n{readers}");

    far_behind(&source).expect("the unit compiles");
}

/// The certifier judges what a helper elaborated as it judges what the walk did: a recursion not shown to end, at a type with no value, which the elaborator accepts.
#[test]
fn a_refusal_of_the_certifier_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub def after: Nat = f(2);
        pub induct Empty: pub Type end
        pub def spin(k: Nat) -> Empty => spin(k);
        pub def f(n: Nat) -> Nat => n;
        "#,
        None,
        "no value was found of the type it answers",
    );
}

#[test]
fn a_refusal_of_erasure_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub def sound: Nat = 2;
        pub struct P: pub Prop {
            n: Nat,
        }
        pub def twice(n: Nat) -> Nat => n + n;
        pub def four: Nat = twice(sound);
        pub def eight: Nat = twice(four);
        "#,
        None,
        "Nat",
    );
}

/// What reads a declaration that holds a goal elaborates over its type, and what reads that elaborates too: the walk makes both, since no helper is handed the goal's.
#[test]
fn a_goal_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub def further: Nat = reads + twice(4);
        pub def reads: Nat = open(2) + twice(3);
        pub def open(n: Nat) -> Nat => ?;
        pub def twice(n: Nat) -> Nat => n + n;
        "#,
        None,
        "twice",
    );
}

/// A cycle through a witness that no recursion holds: a type with a function.
#[test]
fn a_refused_cycle_is_reported_alike() {
    refused_alike(
        r#"
        use /std/{Nat}

        pub def sound: Nat = 2;
        pub struct Key: pub Type {}
        pub concept Holding(K: Type): pub Type {
            holding: Type,
        }
        pub def Forest: Type = Holding/holding(@Key);
        pub struct Tree: pub Type { held: Forest }
        satisfy Holding(Key) {
            holding = Tree,
        }
        pub def after: Nat = sound + 1;
        "#,
        None,
        "Forest",
    );
}

/// The walk alone finds a recursion, whichever declaration a helper was asked for first, and what reads one waits for it: one its members write, one through a witness, and one of types.
#[test]
fn a_recursion_is_stored_alike() {
    stored_alike(
        r#"
        use /std/{Nat, Bool, Str, Show, List}

        pub def parity: Bool = even(4);
        pub def odd(n: Nat) -> Bool => match n | 0 => false | m + 1 => even(m) end;
        pub def even(n: Nat) -> Bool => match n | 0 => true | m + 1 => odd(m) end;

        pub def text: Str = Show/show(Rose/node(1, []));
        satisfy Show(Rose) {
            show(rose) => match rose | node(_, below) => all(below) end,
        }
        pub def all(roses: List(Rose)) -> Str =>
            match roses | [] => "." | [rose, ..rest] => Str/concat(Show/show(rose), all(rest)) end;
        pub induct Rose: pub Type
        | node(Nat, List(Rose))
        end

        pub def size(tree: Tree) -> Nat => match tree | leaf() => 1 | grown(_) => 2 end;
        pub induct Tree: pub Type
        | leaf()
        | grown(Forest)
        end
        pub induct Forest: pub Type
        | bare()
        | planted(Tree, Forest)
        end

        pub def filler: Nat = size(Tree/leaf()) + 3;
        "#,
        None,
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
        pub def read: Nat = Measured/measure(Mine { n = 1 });
        "#,
        None,
        "Measured",
    );
}

/// The first of two witnesses at a key is the one that stands, whichever a helper could make first: here the second is ready long before the first, which waits for a chain written last, and `read`, which resolves the key, is ready once the second is made and the walk comes to it before either. Alone, the walk finds the first pending there and refuses the second.
#[test]
fn the_second_witness_at_a_key_is_refused_though_a_helper_could_make_it_first() {
    let ready_late = r#"
        use /std/{Nat}

        pub def f0: Nat = 0;
        pub def f1: Nat = f0 + 1;
        pub def f2: Nat = f1 + 1;
        pub def f3: Nat = f2 + 1;
        pub def read: Nat = Measured/measure(Mine { n = 1 }) + late;
        pub struct Mine: pub Type {
            n: Nat,
        }
        pub concept Measured(A: Type): pub Type {
            measure(A) -> Nat,
        }
        satisfy Measured(Mine) {
            measure(m) => m.n + c3,
        }
        satisfy Measured(Mine) {
            measure(m) => m.n,
        }
        pub def late: Nat = 5;
        pub def c1: Nat = 1;
        pub def c2: Nat = c1 + 1;
        pub def c3: Nat = c2 + 1;
        "#;
    // The first is of one recursion with the reader, which a helper that held the second would finish without it.
    let recursive = r#"
        use /std/{Nat}

        pub def f0: Nat = 0;
        pub def f1: Nat = f0 + 1;
        pub def f2: Nat = f1 + 1;
        pub struct Mine: pub Type {
            n: Nat,
        }
        pub concept Measured(A: Type): pub Type {
            measure(A) -> Nat,
        }
        satisfy Measured(Mine) {
            measure(m) => read(m),
        }
        satisfy Measured(Mine) {
            measure(m) => m.n,
        }
        pub def read(m: Mine) -> Nat =>
            match m.n | 0 => 0 | k + 1 => Measured/measure(Mine { n = k }) end;
        "#;
    for source in [ready_late, recursive] {
        let alone = alone(source, None).err().expect("a refusal");
        assert!(
            alone.contains("has two witnesses"),
            "another refusal: {alone}"
        );

        assert_eq!(far_behind(source).err(), Some(alone));
    }
}

/// `UNIT` with each of `edits` made, the first text of each replaced by its second, over `UNIT` itself.
fn edited(edits: &[(&str, &str)]) -> (String, Unit) {
    let edited = edits.iter().fold(UNIT.to_string(), |text, (from, to)| {
        assert!(text.contains(from), "the unit holds {from:?}");
        text.replacen(from, to, 1)
    });

    (edited, alone(UNIT, None).expect("the unit compiles"))
}

/// What the edits below change of the unit: `double` and `area`, whose bodies most of the unit reads or names.
const RESPELLED: [(&str, &str); 2] = [
    ("-> Nat => n + n;", "-> Nat => let twice = n + n; twice;"),
    ("dot() => 0 |", "dot() => 0 + 0 |"),
];

/// Over an earlier version of the unit helpers are handed what the walk keeps as the baseline stores it and make what the edit reached, whatever either rests on.
#[test]
fn a_unit_is_stored_alike_over_a_baseline_whatever_helpers_it_had() {
    let (edited, baseline) = edited(&RESPELLED);
    stored_alike(&edited, Some(&baseline));
}

/// A declaration the baseline never held, one it held that is gone, and a recursion of the baseline's that the edit takes apart.
#[test]
fn a_unit_of_other_declarations_is_stored_alike_over_a_baseline() {
    let paired = |odd: &str, last: &str| {
        format!(
            "use /std/{{Nat, Bool}}\n\n\
            pub def base: Nat = 3;\n\
            pub def even(n: Nat) -> Bool => match n | 0 => true | m + 1 => odd(m) end;\n\
            pub def odd(n: Nat) -> Bool => {odd};\n\
            pub def first: Bool = even(base);\n\
            pub def second: Bool = odd(base);\n\
            pub def third: Bool = Bool/and(first, second);\n\
            {last}\n"
        )
    };
    let tied = "match n | 0 => false | m + 1 => even(m) end";
    let baseline = alone(&paired(tied, "pub def gone: Nat = base;"), None).expect("it compiles");

    stored_alike(
        &paired("n % 2 == 1", "pub def gained: Bool = Bool/not(third);"),
        Some(&baseline),
    );
}

#[test]
fn a_refusal_is_reported_alike_over_a_baseline() {
    let [double, area] = RESPELLED;
    let (edited, baseline) = edited(&[
        double,
        area,
        (
            "pub def twice: Nat = double(2);",
            "pub def twice: Nat = \"text\";",
        ),
    ]);
    refused_alike(&edited, Some(&baseline), "Str");
}

#[test]
fn a_goal_is_reported_alike_over_a_baseline() {
    let [double, area] = RESPELLED;
    let (edited, baseline) = edited(&[
        double,
        area,
        ("pub def twice: Nat = double(2);", "pub def twice: Nat = ?;"),
    ]);
    refused_alike(&edited, Some(&baseline), "twice");
}
