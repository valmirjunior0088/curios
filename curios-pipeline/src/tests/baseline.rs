//! How the fold takes a baseline through the cache seam: asked for on a miss alone, offered what the fold's assembler offers and taken only by a cache, announced as a recompile, and handed to `put` as any unit is.

use {
    super::test_support::*,
    crate::*,
    curios_common::fill,
    curios_module::{RootSource, SYNTAX, UnitSource},
    curios_prelude::with_prelude,
    curios_unit::{Predecessors, Unit},
    std::{cell::Cell, io},
};

const BASE: &str = "use /std/{Nat}\n\npub let answer: Nat = 42;\n";

/// A cache that hits with `hit`, answers a miss with `baseline` or else with whatever it was offered, and records what it is handed.
struct Stub {
    hit: Option<Unit>,
    baseline: Option<Unit>,
    /// How many units `put` was handed.
    put: Cell<usize>,
}

impl Cache for Stub {
    fn get(&self, _: &UnitSource<'_>) -> Option<Unit> {
        self.hit.clone()
    }

    fn baseline(&self, _: &UnitSource<'_>, offered: Option<&Unit>) -> Option<Earlier> {
        assert!(
            self.hit.is_none(),
            "a baseline is asked for on a miss alone"
        );
        self.baseline
            .clone()
            .or_else(|| offered.cloned())
            .map(|unit| Earlier {
                unit,
                after: After::Scope,
                candidates: None,
            })
    }

    fn put(&self, _: &UnitSource<'_>, _: &Unit) -> io::Result<Took> {
        self.put.set(self.put.get() + 1);
        Ok(Took::Nowhere)
    }
}

/// What the fold reported for the one unit, folded through `cache`.
fn folded(cache: &dyn Cache) -> Vec<String> {
    folded_all(cache, &[("lib", BASE)])
}

/// What the fold reported for `units`, each a prefix and the source mounted at it, folded through `cache` in the order given with nothing offered.
fn folded_all(cache: &dyn Cache, units: &[(&str, &str)]) -> Vec<String> {
    folded_offered(Some(cache), units, None)
}

/// [`folded_all`], through a cache or none, with `offered` offered for the first unit alone.
fn folded_offered(
    cache: Option<&dyn Cache>,
    units: &[(&str, &str)],
    offered: Option<&Unit>,
) -> Vec<String> {
    let modules = units
        .iter()
        .map(|(prefix, source)| mounted(prefix, source))
        .collect::<Vec<_>>();
    let sources = modules
        .iter()
        .enumerate()
        .map(|(index, modules)| (UnitSource::mounted(modules), offered.filter(|_| index == 0)))
        .collect::<Vec<_>>();
    let mut events = Vec::new();

    with_prelude(|prelude| {
        compile_units(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &sources,
            cache,
            &mut |progress| {
                events.push(match progress {
                    // What a unit's walk tells is the walk's own sequence, pinned by its own tests.
                    Progress::Walked { .. } => return,
                    Progress::Planned { .. } => unreachable!("a fold's plan is announced by the fold that calls `compile_units`, which announces none"),
                    Progress::Compiling { unit: prefix, .. } => {
                        format!("compiling {}", prefix.join())
                    }
                    Progress::Recompiling { unit: prefix, .. } => {
                        format!("recompiling {}", prefix.join())
                    }
                    Progress::Reused(prefix) => format!("reused {}", prefix.join()),
                    Progress::Compiled { unit } => format!("compiled {}", unit.join()),
                    Progress::Filing { unit } => format!("filing {}", unit.join()),
                    Progress::Filed { unit, .. } => format!("filed {}", unit.join()),
                    Progress::Entry { .. } => "entry".to_string(),
                });
            },
        )
    })
    .expect("the units compile");

    events
}

#[test]
fn a_hit_is_reused_before_a_baseline_is_asked_for() {
    let stub = Stub {
        hit: Some(unit_of(BASE)),
        baseline: None,
        put: Cell::new(0),
    };

    assert_eq!(folded(&stub), ["reused /lib"]);
    assert_eq!(stub.put.get(), 0, "a hit is not handed back");
}

#[test]
fn a_miss_with_a_baseline_is_announced_as_a_recompile_and_handed_to_put() {
    let stub = Stub {
        hit: None,
        baseline: Some(unit_of(BASE)),
        put: Cell::new(0),
    };

    assert_eq!(
        folded(&stub),
        [
            "recompiling /lib",
            "compiled /lib",
            "filing /lib",
            "filed /lib"
        ]
    );
    assert_eq!(
        stub.put.get(),
        1,
        "what was compiled over a baseline is handed over like any unit"
    );
}

#[test]
fn a_miss_without_a_baseline_compiles_whole() {
    let stub = Stub {
        hit: None,
        baseline: None,
        put: Cell::new(0),
    };

    assert_eq!(
        folded(&stub),
        [
            "compiling /lib",
            "compiled /lib",
            "filing /lib",
            "filed /lib"
        ]
    );
    assert_eq!(stub.put.get(), 1);
}

/// An offered baseline is the cache's to take, and the fold takes nothing without one: a fold with no cache compiles every unit whole whatever it was offered.
#[test]
fn an_offered_baseline_is_taken_by_a_cache_and_by_nothing_else() {
    let offered = unit_of(BASE);
    let taking = Stub {
        hit: None,
        baseline: None,
        put: Cell::new(0),
    };

    assert_eq!(
        folded_offered(Some(&taking), &[("lib", BASE)], Some(&offered)),
        [
            "recompiling /lib",
            "compiled /lib",
            "filing /lib",
            "filed /lib"
        ]
    );
    assert_eq!(
        folded_offered(None, &[("lib", BASE)], Some(&offered)),
        ["compiling /lib", "compiled /lib"],
        "no cache, no taker"
    );
}

/// A program of two declarations and a final term that reads both.
const PROGRAM: &str = "use /std/{Nat}

let double(n: Nat) -> Nat => n + n;

let seven: Nat = 7;

/std/print(/std/Nat/to_str(double(seven)))
";

/// `source` compiled as a program against the prelude, its declarations taken from `cache` and handed to it, to the emitted module as text.
fn program_through(source: &str, cache: &dyn Cache) -> String {
    let entrypoint = entrypoint_of(source);

    with_prelude(|prelude| {
        compile_entrypoint(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::entry(&entrypoint, &RootSource::none()),
            Some(cache),
            EntryTail::Program,
            Told {
                observe: &mut |_: Stage<'_>| {},
                read: None,
                elaborated: None,
                progress: &mut |_| {},
            },
        )
        .map(TestProgram::built)
    })
    .map(|(module, _foreigns)| module.to_string())
    .expect("the program compiles")
}

/// A program's declarations are a unit: asked of the cache, handed to it where they were compiled, and compiled over the one it kept. `double`'s body is edited, so it is elaborated again; `seven`, which the edit does not reach, is the declaration the kept unit holds; and the program is the one a compile through no cache emits.
#[test]
fn a_programs_declarations_are_compiled_over_the_unit_a_cache_kept() {
    let edited = PROGRAM.replace("n + n", "n + n + 0");
    let cache = Keeping::default();

    program_through(PROGRAM, &cache);
    assert_eq!(cache.asked.get(), 1, "the entry's unit was not asked for");
    let first = cache.kept.borrow().clone().expect("the entry's unit");

    let emitted = program_through(&edited, &cache);
    let second = cache.kept.borrow().clone().expect("the entry's unit");

    assert!(!reuses_body(&first, &second, "double"));
    assert!(
        reuses_body(&first, &second, "seven"),
        "a declaration the edit does not reach was elaborated again"
    );
    assert_eq!(
        emitted,
        compile(&edited).expect("the program compiles").to_string()
    );
}

/// Where a cache hands a program's unit back, nothing of the unit is compiled, the term that closes the program is compiled over it, and the program is the one a compile through no cache emits.
#[test]
fn a_program_whose_unit_a_cache_hands_back_is_the_program_compiled_whole() {
    let kept = Keeping::default();
    program_through(PROGRAM, &kept);
    let cache = Stub {
        hit: kept.kept.borrow().clone(),
        baseline: None,
        put: Cell::new(0),
    };

    let emitted = program_through(PROGRAM, &cache);

    assert_eq!(
        cache.put.get(),
        0,
        "a unit a cache handed back was handed to it again"
    );
    assert_eq!(
        emitted,
        compile(PROGRAM).expect("the program compiles").to_string()
    );
}

/// A program's declarations, closed with a term that checks.
const CLOSED: &str = "let id(@A: Type, a: A) -> A => a;

/std/print(id(@/std/Str, \"\"))
";

/// The same declarations, closed with a term that does not: `id(@Nat, 1)` printed where a `Str` is wanted.
const CLOSED_BY_A_REFUSAL: &str = "let id(@A: Type, a: A) -> A => a;

/std/print(id(@/std/Nat, 1))
";

/// `source` compiled as a program against the prelude through `cache`, to whether it was admitted.
fn compiled_through(source: &str, cache: &dyn Cache) -> Result<(), String> {
    let entrypoint = entrypoint_of(source);

    with_prelude(|prelude| {
        compile_entrypoint(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::entry(&entrypoint, &RootSource::none()),
            Some(cache),
            EntryTail::Program,
            Told {
                observe: &mut |_: Stage<'_>| {},
                read: None,
                elaborated: None,
                progress: &mut |_| {},
            },
        )
        .map(TestProgram::built)
    })
    .map(|_| ())
    .map_err(|error| error.to_string())
}

/// A unit a cache hands back answers for the program's declarations and for nothing else: the term that closes the program is judged over it on every compile. The declarations are judged and kept under a term that checks, and the same declarations closed with a term that does not are refused over the kept unit, which is not compiled again.
#[test]
fn a_program_whose_unit_a_cache_hands_back_is_judged_at_the_term_that_closes_it() {
    let kept = Keeping::default();
    compiled_through(CLOSED, &kept).expect("the program checks");
    let cache = Stub {
        hit: kept.kept.borrow().clone(),
        baseline: None,
        put: Cell::new(0),
    };
    assert!(
        cache.hit.is_some(),
        "the declarations were judged and handed over"
    );

    let refused = compiled_through(CLOSED_BY_A_REFUSAL, &cache)
        .expect_err("the term that closes the program is refused");

    assert!(refused.contains("type mismatch"), "{refused}");
    assert_eq!(
        cache.put.get(),
        0,
        "the unit handed back was compiled again"
    );
}

/// A program holding a refused declaration reports the refusal and what its final term says beside it, in one batch, as it did when a program was compiled whole: the term rides in the walk of the declarations.
#[test]
fn a_refused_declaration_is_reported_beside_what_the_final_term_says() {
    let source = "use /std/{Nat}

let wrong: Nat = \"a\";

/std/print(7)
";
    let cache = Keeping::default();
    let entrypoint = entrypoint_of(source);

    let refusal = with_prelude(|prelude| {
        compile_entrypoint(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::entry(&entrypoint, &RootSource::none()),
            Some(&cache),
            EntryTail::Program,
            Told {
                observe: &mut |_: Stage<'_>| {},
                read: None,
                elaborated: None,
                progress: &mut |_| {},
            },
        )
        .map(TestProgram::built)
    })
    .map(|_| ())
    .expect_err("neither the declaration nor the final term checks");

    assert_eq!(refusal.reports().len(), 2, "{refusal}");
    assert!(
        cache.kept.borrow().is_none(),
        "a refused program's unit was kept"
    );
}

/// The entry's refusal names a structure the cache's unit keeps and the entry read nothing of: its report leaves the structure's hidden parameter out, as the compile of the whole text does.
#[test]
fn an_entrys_refusal_naming_a_kept_structure_is_the_whole_compiles() {
    let base = "use /std/{Io, Nat, Show}

struct Box(A: Type, use Show(A)): pub Type { value: A }

let make(n: Nat) -> Box(Nat) => Box { value = n };

let take(_n: Nat) -> Io({}) => Io/pure(());

Io/pure(())
";
    let edited = base.replace("\nIo/pure(())\n", "\ntake(make(1))\n");
    let cache = Keeping::default();
    compiled_through(base, &cache).expect("the base checks");

    let incremental = compiled_through(&edited, &cache).expect_err("a mismatch was compiled");

    let whole = compile(&edited)
        .map(|_| ())
        .expect_err("a mismatch was compiled");
    assert_eq!(incremental, whole);
}

const CLOSED_BY_A_VALUE: &str = "use /std/{Io, Nat}

induct Empty: Type end

let take(_f: (Nat) -> Nat) -> Io({}) => Io/pure(());

Io/pure(())
";

/// [`CLOSED_BY_A_VALUE`] closed with `term` in place of its own.
fn closed_with(term: &str) -> String {
    CLOSED_BY_A_VALUE.replace("\nIo/pure(())\n", &fill!("\n${term}\n", term))
}

/// A refusal of the term a program closes with stands at that term, and not at the one the unit it was compiled over closed with.
#[test]
fn a_refusal_of_an_edited_closing_term_stands_where_the_whole_compiles_does() {
    let edited = closed_with("take((u: Nat) => let spin(k: Nat) -> Empty => spin(k); u)");
    let cache = Keeping::default();
    compiled_through(CLOSED_BY_A_VALUE, &cache).expect("the base checks");

    let cached = compiled_through(&edited, &cache).expect_err("the certifier refuses");
    let whole = compile(&edited)
        .map(|_| ())
        .expect_err("the certifier refuses");

    assert_eq!(cached, whole);
}

/// A unit compiled over another holds the text of the term it closes with and of no earlier one.
#[test]
fn a_unit_compiled_over_another_holds_its_own_closing_terms_text_alone() {
    let cache = Keeping::default();
    compiled_through(CLOSED_BY_A_VALUE, &cache).expect("the base checks");
    compiled_through(&closed_with("take((u: Nat) => u)"), &cache).expect("the edit checks");

    let kept = cache.kept.borrow();
    let texts = kept
        .as_ref()
        .expect("a unit was kept")
        .anchors()
        .texts_of(curios_core::Anchor::of(curios_core::Anchored::Entry));

    assert_eq!(texts.len(), 1);
}

const A_PROOF_TAKEN: &str = "use /std/{Byte, Io, Nat}
use /std/Bool/{True}

let abort(code: Byte) -> Io(Nat) => abort(code);

let quit(code: Byte) -> Io(Nat) => abort(code);

let leave(code: Byte) -> Io(Nat) => quit(code);

let closed(_: Io(Nat)) -> True => True/qed();

let under(_: (Byte, Byte) -> Io(Nat)) -> True => True/qed();

let take(_p: True) -> Io({}) => Io/pure(());

Io/pure(())
";

/// A proof the closing term writes is judged total or not through declarations the cache's unit keeps, as the whole compile judges it: refused by the elaborator, each step of the way told where the proof is read by the names it writes.
#[test]
fn an_edited_closing_terms_proof_is_refused_as_the_whole_compile_refuses_it() {
    for proof in [
        "closed(leave(3))",
        "under((code: Byte, _other: Byte) => leave(code))",
    ] {
        let edited = A_PROOF_TAKEN.replace("\nIo/pure(())\n", &fill!("\ntake(${proof})\n", proof));
        let cache = Keeping::default();
        compiled_through(A_PROOF_TAKEN, &cache).expect("the base checks");

        let cached = compiled_through(&edited, &cache).expect_err("the proof may not terminate");
        let whole = compile(&edited)
            .map(|_| ())
            .expect_err("the proof may not terminate");

        assert_eq!(cached, whole, "{proof}");
    }
}

/// Whether `source` is taken as a program under `budget`, through `cache` where there is one.
fn taken_under(source: &str, cache: Option<&dyn Cache>, budget: u64) -> Result<(), String> {
    let entrypoint = entrypoint_of(source);

    with_prelude(|prelude| {
        check_entrypoint(
            &Judging {
                budget,
                ..Judging::default()
            },
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::entry(&entrypoint, &RootSource::none()),
            cache,
            EntryTail::Program,
            Told {
                observe: &mut |_: Stage<'_>| {},
                read: None,
                elaborated: None,
                progress: &mut |_| {},
            },
        )
    })
    .expect("the program lowers")
    .verdict
    .map(|_| ())
    .map_err(String::from)
}

/// What a closing term names is published ahead of its first attempt, so a term over a cache is attempted once however many kept declarations it names. What it reads through a body is met as it is read, and voids an attempt.
#[test]
fn an_edited_closing_term_is_attempted_once_for_the_kept_declarations_it_names() {
    let base = "use /std/{Io, Nat}

let first(n: Nat) -> Nat => n;
let second(n: Nat) -> Nat => first(n);
let third(n: Nat) -> Nat => second(n);
let at_zero(n: Nat, _p: /std/Eq()(n, 0)) -> Nat => n;
let take(_n: Nat) -> Io({}) => Io/pure(());

Io/pure(())
";
    let voids_of = |tail: &str| {
        let cache = Keeping::default();
        let budget = Judging::default().budget;
        taken_under(base, Some(&cache), budget).expect("the base checks");
        let edited = base.replace("\nIo/pure(())\n", &fill!("\n${tail}\n", tail));
        let (taken, voids) = with_voids(|| taken_under(&edited, Some(&cache), budget));
        assert_eq!(taken, Ok(()), "{tail}");

        voids
    };

    assert_eq!(voids_of("take(first(second(third(0))))"), 0);
    assert_ne!(voids_of("take(at_zero(third(0), /std/Eq/refl()))"), 0);
}

/// A closing term attempted again for each kept declaration it reads through a body spends a budget of its own each time, as a declaration does: costly work written ahead of those reads is taken over a cache under twice what the whole compile takes it under, as the same work written after them is.
#[test]
fn an_edited_closing_term_is_taken_over_a_cache_under_the_budget_the_whole_compile_takes() {
    let mut base = String::from("use /std/{Io, Nat}\n\nlet W1(A: Type) -> Type => A;\n");
    for index in 2..=12 {
        let below = index - 1;
        base.push_str(&fill!(
            "let W${index}(A: Type) -> Type => W${below}(W${below}(A));\n",
            index,
            below
        ));
    }
    let mut nested = String::from("n");
    for index in 1..=24 {
        base.push_str(&fill!("let a${index}(n: Nat) -> Nat => n;\n", index));
        nested = fill!("a${index}(${nested})", index, nested);
    }
    base.push_str(&fill!("let through(n: Nat) -> Nat => ${nested};\n", nested));
    base.push_str(
        "let at_zero(n: Nat, _p: /std/Eq()(n, 0)) -> Nat => n;
let id(@A: Type, a: A) -> A => a;
let plus(a: Nat, _b: Nat) -> Nat => a;
let take(_n: Nat) -> Io({}) => Io/pure(());

Io/pure(())
",
    );
    let heavy = "id(@W12(Nat), 3)";
    let read = "at_zero(through(0), /std/Eq/refl())";

    for tail in [
        fill!("take(plus(${heavy}, ${read}))", heavy, read),
        fill!("take(plus(${read}, ${heavy}))", read, heavy),
    ] {
        let edited = base.replace("\nIo/pure(())\n", &fill!("\n${tail}\n", tail));
        let mut whole = 1_024;
        while taken_under(&edited, None, whole).is_err() {
            whole *= 2;
            assert!(whole < 1 << 32, "taken under no budget");
        }
        let cache = Keeping::default();
        taken_under(&base, Some(&cache), Judging::default().budget).expect("the base checks");

        assert_eq!(
            taken_under(&edited, Some(&cache), 2 * whole),
            Ok(()),
            "{tail}"
        );
    }
}
