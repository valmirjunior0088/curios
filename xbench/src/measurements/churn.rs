//! The collection decompositions of `chain` and `spines` under differently sized heaps, behind `curios-native/README.md`'s decision "The heap is sized ahead of its churn", and what a key's width costs a `spines` run. Each counts the engine's collections through `curios_native::test_support::collected`, which hears the engine's own announcements.
//!
//! What the thirty-two-mebibyte initial heap buys: under death-birth churn an unsized heap stays small beside what the program allocates and the collector recopies the live set continually; sized, those collections are gone, the allocation-free `churn` does not move — the empirical pin on its exit from the churn class — and `trees` gains little, because an all-live tree must outgrow any constant.

use {super::*, curios::test_support::*, curios_native::Compiled, std::iter};

/// The cross-language workloads, read from the corpus so the probes measure the programs the cross-language measurement times.
const CHAIN: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/chain/chain.crs"
));

/// `chain` behind a dead ballast: a BALLAST_CELLS-cell chain is built and totalled before the unchanged churn phase, so the heap has already grown to hold it when the churn runs — the guest-side spelling of a pre-grown heap, valid because the pinned engine's copying heap grows and never shrinks. The ballast seed derives from K so nothing is closed enough for the optimizer to fold, and its total is folded into the printed number so the ballast cannot be dead.
const CHAIN_BALLAST: &str = r#"use /std/{Str, Nat, Option, Io}

induct Chain: Type
| nil()
| cons(Nat, Chain)
end

let cells: Nat = 10000;
let ballast_cells: Nat = BALLAST_CELLS;

let build(n: Nat, x: Nat, acc: Chain) -> Chain =>
    match n
    | 0 => acc
    | m + 1 => build(m, 75 * x % 65537, Chain/cons(x, acc))
    end;

let step(rest: Chain, acc: Chain) -> Chain =>
    match rest
    | nil() => acc
    | cons(v, tail) => step(tail, Chain/cons((75 * v + 13) % 65537, acc))
    end;

let rounds(k: Nat, c: Chain) -> Chain =>
    match k
    | 0 => c
    | m + 1 => rounds(m, step(c, Chain/nil()))
    end;

let total(c: Chain, acc: Nat) -> Nat =>
    match c
    | nil() => acc
    | cons(v, tail) => total(tail, (acc + v) % 1000003)
    end;

let entry() -> /std/Io({}) =>
    let arguments = /std/Proc/args()!;
    let input = /std/List/first(arguments);
    match input
    | some(bytes) =>
        match Str/try_of_bytes(bytes)
        | success(s) =>
            match Nat/try_of_str(Str/trim(s))
            | some(k) =>
                let ballast = total(build(ballast_cells, (k + 2) % 65537, Chain/nil()), 0);
                let chain = rounds(k, build(cells, (k + 1) % 65537, Chain/nil()));
                /std/print(Str/concat(Nat/to_str((ballast + total(chain, 0)) % 1000003), "\n"))
            | none() => /std/print("bad input\n")
            end
        | failure(_) => /std/print("invalid utf-8\n")
        end
    | none() => /std/print("no input\n")
    end;
entry()
"#;

/// Read each of `runs`, a label, its program and the size it runs at, as a decomposition reads one: what the collector did over a run of it, once ([`read_collected`]), and its time, the runs turned round-robin `rounds` times ([`turn_runs`]).
fn decomposed(rounds: usize, runs: &[(&str, &Compiled, u64)]) {
    for &(label, compiled, n) in runs {
        read_collected(label, compiled, n);
    }
    turn_runs(rounds, runs);
}

/// # What this measures
///
/// `cargo xbench measure chain_collection_decomposition` takes it. Three arrangements run the identical churn phase — `ROUNDS` rounds over the harness's 10 000-cell chain — inside heaps the dead ballast pre-grows to different sizes, `stock`, `ballast 500k` (about 32 MiB) and `ballast 4M` (about 256 MiB), each read at K = `ROUNDS` and at K = 0 ([`decomposed`]): `<arrangement> at <K>` the time of a run, the runs turned round-robin, the churn cost the first's median less the second's, which cancels startup and the ballast phase itself; and `/collections`, `/copied` and `/grown` what the collector did, counted from the engine's own records through `curios_native::test_support::collected` in a run of its own, so the raised log level never touches a timed figure.
///
/// # Its records
///
/// `cargo xbench report chain_collection_decomposition` reads them: each figure's readings by group, and what each sitting was taken under.
///
/// # The reading
///
/// A heap left unsized stays small beside what the churn allocates, so it is collected over and over, the live chain copied each time. Under the default, stock *is* the sized arrangement — no growth is ever recorded because the initial size absorbs the whole run — and it collects within one of as often as the 32 MiB ballast arm, which is the ballast-to-initial-size equivalence this probe's method assumes. The 500k arm reads under stock in time because its ballast phase pre-touches the pages stock first meets cold, and over-sizing (the 256 MiB arm) gives the win back to cold pages and TLB misses, so the lever is a sizing *policy*, not a maximal pre-grow. The residual warm-heap floor is the compiler-side birth path. Collection counts are deterministic and transport across machines; the time shares are this machine's.
pub fn chain_collection_decomposition() {
    let stock = compiled_of(CHAIN);

    // The documented cross-language anchor, so a mistranslation fails before any figure is read.
    let output = run_at(&stock, 8);
    assert_eq!(output, b"819185\n", "chain(8) anchor");

    let ballasted =
        |cells: u64| compiled_of(&CHAIN_BALLAST.replace("BALLAST_CELLS", &cells.to_string()));
    let (small, large) = (ballasted(500_000), ballasted(4_000_000));
    decomposed(
        3,
        &[
            ("stock", &stock, 0),
            ("stock", &stock, ROUNDS),
            ("ballast 500k", &small, 0),
            ("ballast 500k", &small, ROUNDS),
            ("ballast 4M", &large, 0),
            ("ballast 4M", &large, ROUNDS),
        ],
    );
}

const SPINES: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/spines/spines.crs"
));

/// `spines` behind the same dead ballast `CHAIN_BALLAST` carries: a BALLAST_CELLS-cell chain is built and drained before the unchanged insert phase, pre-growing the heap the inserts then churn inside. The ballast total is folded into the printed number so nothing is dead, and the seed derives from N so nothing folds.
const SPINES_BALLAST: &str = r#"use /std/{Str, Nat, Bytes, Option, Map, Io}

induct Chain: Type
| nil()
| cons(Nat, Chain)
end

let ballast_cells: Nat = BALLAST_CELLS;

let build(n: Nat, x: Nat, acc: Chain) -> Chain =>
    match n
    | 0 => acc
    | m + 1 => build(m, 75 * x % 65537, Chain/cons(x, acc))
    end;

let drain(c: Chain, acc: Nat) -> Nat =>
    match c
    | nil() => acc
    | cons(v, tail) => drain(tail, (acc + v) % 1000003)
    end;

let walk(n: Nat, i: Nat, x: Nat, m: Map(Bytes, Nat)) -> Map(Bytes, Nat) =>
    match n
    | 0 => m
    | k + 1 =>
        let y = 75 * x % 65537;
        walk(k, i + 1, y, Map/insert(m, Bytes/of_nat(y), i % 1000003))
    end;

let entry() -> /std/Io({}) =>
    let arguments = /std/Proc/args()!;
    let input = /std/List/first(arguments);
    match input
    | some(bytes) =>
        match Str/try_of_bytes(bytes)
        | success(s) =>
            match Nat/try_of_str(Str/trim(s))
            | some(n) =>
                let ballast = drain(build(ballast_cells, (n + 2) % 65537, Chain/nil()), 0);
                let m = walk(n, 0, (n + 1) % 65537, Map/empty());
                /std/print(Str/concat(Nat/to_str((ballast + Map/fold(m, 0, (_, v, acc) => (acc + v) % 1000003)) % 1000003), "\n"))
            | none() => /std/print("bad input\n")
            end
        | failure(_) => /std/print("invalid utf-8\n")
        end
    | none() => /std/print("no input\n")
    end;
entry()
"#;

/// The `spines` half of the heap-sizing evidence, by the method `chain_collection_decomposition` documents, `cargo xbench measure spines_collection_decomposition` taking it: `stock` read at none, 12 500 and 25 000 inserts, and the two ballast arms at none and 25 000, an insert's cost the difference of two sizes' medians over the inserts between them. The one difference is the subject: `spines`' live set grows toward the map's plateau instead of holding still, so an unsized heap's collections copy a growing structure, and the heap grows with it.
///
/// # Its records
///
/// `cargo xbench report spines_collection_decomposition` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn spines_collection_decomposition() {
    let stock = compiled_of(SPINES);

    // The documented cross-language anchor, so a mistranslation fails before any figure is read.
    let output = run_at(&stock, 8);
    assert_eq!(output, b"28\n", "spines(8) anchor");

    let ballasted =
        |cells: u64| compiled_of(&SPINES_BALLAST.replace("BALLAST_CELLS", &cells.to_string()));
    let (small, large) = (ballasted(500_000), ballasted(4_000_000));
    decomposed(
        3,
        &[
            ("stock", &stock, 0),
            ("stock", &stock, 12_500),
            ("stock", &stock, 25_000),
            ("ballast 500k", &small, 0),
            ("ballast 500k", &small, 25_000),
            ("ballast 4M", &large, 0),
            ("ballast 4M", &large, 25_000),
        ],
    );
}

/// `spines` over a map of byte keys, `KEY` its key of `y`: the stock program's walk with the key widened, read the same way.
const SPINES_KEYED: &str = r#"use /std/{Str, Nat, Map, Io, Bytes}

let walk(n: Nat, i: Nat, x: Nat, m: Map(Bytes, Nat)) -> Map(Bytes, Nat) =>
    match n
    | 0 => m
    | k + 1 =>
        let y = 75 * x % 65537;
        walk(k, i + 1, y, Map/insert(m, KEY, i % 1000003))
    end;

let entry() -> /std/Io({}) =>
    let arguments = /std/Proc/args()!;
    let input = /std/List/first(arguments);
    match input
    | some(bytes) =>
        match Str/try_of_bytes(bytes)
        | success(s) =>
            match Nat/try_of_str(Str/trim(s))
            | some(n) =>
                let m = walk(n, 0, (n + 1) % 65537, Map/empty());
                /std/print(
                    Str/concat(
                        Nat/to_str(Map/fold(m, 0, (_, v, acc) => (acc + v) % 1000003)),
                        "\n"))
            | none() => /std/print("bad input\n")
            end
        | failure(_) => /std/print("invalid utf-8\n")
        end
    | none() => /std/print("no input\n")
    end;

entry()
"#;

/// The keys of [`SPINES_KEYED`] with the map removed: the same generator and the same key a step, its length added up where the map would take it.
const KEYS_ALONE: &str = r#"use /std/{Str, Nat, Io, Bytes}

let walk(n: Nat, x: Nat, acc: Nat) -> Nat =>
    match n
    | 0 => acc
    | k + 1 =>
        let y = 75 * x % 65537;
        walk(k, y, (acc + Bytes/length(KEY)) % 1000003)
    end;

let entry() -> /std/Io({}) =>
    let arguments = /std/Proc/args()!;
    let input = /std/List/first(arguments);
    match input
    | some(bytes) =>
        match Str/try_of_bytes(bytes)
        | success(s) =>
            match Nat/try_of_str(Str/trim(s))
            | some(n) => /std/print(Str/concat(Nat/to_str(walk(n, (n + 1) % 65537, 0)), "\n"))
            | none() => /std/print("bad input\n")
            end
        | failure(_) => /std/print("invalid utf-8\n")
        end
    | none() => /std/print("no input\n")
    end;

entry()
"#;

/// The `spines` half read over its keys' width, the floor's other side: a key past an immediate makes every node of the map a heap object, so the live set the collector recopies grows with the map, and a heap that holds a map of immediates at its plateau holds a map of text past its knee.
///
/// # What this measures
///
/// `cargo xbench measure spines_key_width_measurements` takes it. Seven programs: `spines` as it is (`nat`), `spines` over `Bytes` keys of three, five and ten bytes (`bytes3`, `Bytes/of_nat(y * 251)`; `bytes5`, `Bytes/of_nat(y * 70001)`; `text10`, `Str/to_bytes(Nat/to_str(y * 70001))`), and for each of those three widths a control (`bytes3 key`, `bytes5 key`, `text10 key`) that builds the same keys and adds up their lengths with no map, so what an insert costs is told from what its key does; each read at 4 000, 12 000, 25 000 and 75 000 inserts as [`decomposed`] reads a run: the slope between two sizes, at 4 000 and 12 000 inserts and at 25 000 and 75 000, is the difference of their medians over the inserts between them, and the collections each size makes are counted in a run of their own.
///
/// # Its records
///
/// `cargo xbench report spines_key_width_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn spines_key_width_measurements() {
    // Each width's key, and what its control prints at 8.
    let keys = [
        ("bytes3", "Bytes/of_nat(y * 251)", "24\n"),
        ("bytes5", "Bytes/of_nat(y * 70001)", "32\n"),
        ("text10", "Str/to_bytes(Nat/to_str(y * 70001))", "77\n"),
    ];
    let programs = iter::once(("nat".to_string(), SPINES.to_string(), "28\n")).chain(
        keys.into_iter().flat_map(|(label, key, lengths)| {
            [
                (label.to_string(), SPINES_KEYED.replace("KEY", key), "28\n"),
                (
                    format!("{label} key"),
                    KEYS_ALONE.replace("KEY", key),
                    lengths,
                ),
            ]
        }),
    );

    let compiled = programs
        .map(|(label, source, anchor)| {
            let compiled = compiled_of(&source);
            let output = run_at(&compiled, 8);
            assert_eq!(output, anchor.as_bytes(), "{label}(8) anchor");

            (label, compiled)
        })
        .collect::<Vec<_>>();
    let runs = compiled
        .iter()
        .flat_map(|(label, compiled)| {
            [4_000, 12_000, 25_000, 75_000].map(|inserts| (label.as_str(), compiled, inserts))
        })
        .collect::<Vec<_>>();
    decomposed(5, &runs);
}
