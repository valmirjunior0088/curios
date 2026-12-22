//! The string-walk ladder: what an idiomatic walk costs, timed beside the same walk with its bind written out and beside a loop over the bytes.
//!
//! `programs/parse_digits.crs`, `programs/parse_bindless.crs` and `programs/parse_manual.crs` decode the same digit string the same number of times and differ in what each writes for a character:
//!
//! | Rung | UTF-8 scan | Closure per character | Bind per character |
//! | --- | --- | --- | --- |
//! | `parse_digits` | yes | yes | yes |
//! | `parse_bindless` | yes | yes | no |
//! | `parse_manual` | no | no | no |
//!
//! **A rung states what a program writes, never what its module pays.** The compiler copies a known step into the fold that calls it, so a closure written for every character may cost none, and a bind the same. What a rung still costs is the times' to say: `digits − bindless` is what is left of the bind, `bindless − manual` what is left of the closure and the scan, and two rungs whose spans overlap show no difference. The counts beside the times say what the walk allocates. The bottom rung is a *ceiling rather than an equivalent*: it declines work the abstraction performs rather than performing it more cheaply.
//!
//! These are real programs rather than fixtures because the question is what idiomatic code costs, and a fixture written to be measured tends to answer a question nobody asked.
//!
//! A change that moves this ladder owes a reading of the two harness workloads beside it, because "moved the column it aimed at" is only a claim if the other columns were looked at.

use {
    crate::{Measure, phase, read, turn},
    curios::{TALLIES, test_support::*},
    curios_abi::ForeignStore,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_wasm::{Module, Names, to_bytes},
    std::{cell::RefCell, collections::BTreeMap},
};

const PARSE_DIGITS: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/parse_digits.crs"
));

const PARSE_BINDLESS: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/parse_bindless.crs"
));

const WALK_MIRROR_BASELINE: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/walk_mirror_baseline.crs"
));

const WALK_MIRROR_FLAT_ACC: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/walk_mirror_flat_acc.crs"
));

const WALK_MIRROR_HELD_SCAN: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/walk_mirror_held_scan.crs"
));

const WALK_MIRROR_INLINE_STEP: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/walk_mirror_inline_step.crs"
));

const WALK_MIRROR_INDEXED: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/walk_mirror_indexed.crs"
));

const PARSE_MANUAL: &str = include_str!(concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../programs/parse_manual.crs"
));

/// One program of a family, compiled for each path it is timed on.
struct Member {
    label: &'static str,
    /// The module as the compiler emitted it.
    raw: Compiled,
    /// The module once Binaryen has run.
    binaryen: Compiled,
}

impl Member {
    /// The program `label` names, whose module is `module` and whose foreign rows are `foreigns`.
    fn of(label: &'static str, module: &Module, foreigns: ForeignStore) -> Self {
        let raw = Compiled::of(
            curios_cranelift::compile(
                test_engine(),
                &to_bytes(module, Names::Written).expect("the module keeps to its engines' limits"),
            )
            .expect("raw module compiles"),
            foreigns.clone(),
        );
        let binaryen = to_compiled(module, foreigns).expect("binaryen path compiles");

        Self {
            label,
            raw,
            binaryen,
        }
    }
}

/// Time each of `family` over `input` on both paths, as `<member>/raw` and `<member>/binaryen`: every run turned round-robin seven times after an untimed round, so no member is measured on a warmer machine than another, and every run held to what the first one printed. The members are compiled before this is called, since a compile between two timings is a position effect.
fn timed_in_turns(family: &[Member], input: &str) {
    let agreed = RefCell::new(None);
    let mut runs = family
        .iter()
        .flat_map(|member| {
            [("raw", &member.raw), ("binaryen", &member.binaryen)]
                .map(|(path, compiled)| (member.label, path, compiled))
        })
        .map(|(label, path, compiled)| {
            let agreed = &agreed;
            move || {
                let (system, io) = MockHost::builder().args(["program", input]).build();
                phase(TALLIES, || {
                    compiled
                        .run(system, ForeignBindings::empty())
                        .expect("the member executes")
                })
                .read(&format!("{label}/{path}"), None);

                let printed = String::from_utf8_lossy(&io.output()).trim().to_string();
                let mut agreed = agreed.borrow_mut();
                let agreed = agreed.get_or_insert_with(|| printed.clone());
                assert_eq!(*agreed, printed, "{label} disagrees with the family");
            }
        })
        .collect::<Vec<_>>();
    let mut turned = runs
        .iter_mut()
        .map(|run| run as &mut dyn FnMut())
        .collect::<Vec<_>>();
    turn(7, &mut turned);
}

/// The ladder's three programs: what each allocates, counted, and what each takes, timed.
///
/// `cargo xbench measure string_walk_ladder_measurements` takes it: `<rung>/closure sites`, `/env sites`, `/slice calls` and `/wat bytes`, `<rung>/walk/<environment>` the sites of each environment the walk itself allocates, and `<rung>/raw` and `<rung>/binaryen`, a run's time on each path at N = 1 000 000, the size the corpus runs the first two at. It asserts nothing of a figure, since a measurement that fails on one is a measurement with an opinion, and only that the three print one answer. Allocation *sites* are counted, not allocations: a site inside the per-character walk runs once per character and a site in the program's setup runs once, and this instrument cannot tell them apart.
///
/// # Its records
///
/// `cargo xbench report string_walk_ladder_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn string_walk_ladder_measurements() {
    let mut ladder = Vec::new();
    for (label, source) in [
        ("parse_digits", PARSE_DIGITS),
        ("parse_bindless", PARSE_BINDLESS),
        ("parse_manual", PARSE_MANUAL),
    ] {
        let (module, foreigns) = compile_raw_program(source);
        let wat = module.to_string();
        // The three allocation kinds `structural.rs` separates. A closure's *environment* is the one that says which function allocates: `$envr/<N>$<hint>` carries the hint of the function whose closure it is, so the walk's own allocations can be named rather than merely counted.
        let closures = user_allocations(&wat, "struct.new $clsr/").len();
        let envs = user_allocations(&wat, "struct.new $envr/");
        // A rope view is allocated *inside* the shared `slice` helper, so no `struct.new` site in this module moves when a caller stops slicing — the call sites are what move. Counted directly rather than through [`user_allocations`], whose `$io/` separation exists for instructions that name their own definition and would report nothing here.
        let slices = wat
            .lines()
            .map(str::trim)
            .filter(|line| {
                line.starts_with("call $bytes/slice") || line.starts_with("call $list/slice")
            })
            .count();
        for (figure, count) in [
            ("closure sites", closures),
            ("env sites", envs.len()),
            ("slice calls", slices),
            ("wat bytes", wat.len()),
        ] {
            read(
                &format!("{label}/{figure}"),
                Measure::Count,
                None,
                count as u64,
            );
        }

        // Which environments the string walk itself allocates. A site is static and the walk is a loop, so each of these runs once per character rather than once per program — which is exactly why the counts cannot be read without the times.
        let mut walk = BTreeMap::<&str, usize>::new();
        for name in envs
            .iter()
            .filter_map(|line| line.split("struct.new ").nth(1))
            .filter(|name| name.contains("/Str/") || name.contains("/Nat/try_of_str"))
        {
            *walk.entry(name).or_default() += 1;
        }
        for (name, sites) in walk {
            read(
                &format!("{label}/walk/{name}"),
                Measure::Count,
                None,
                sites as u64,
            );
        }

        ladder.push(Member::of(label, &module, foreigns));
    }

    timed_in_turns(&ladder, "1000000");
}

/// The attribution measurement over the mirror family: static counts, raw-and-Binaryen agreement, and the family timed.
///
/// `cargo xbench measure walk_mirror_attribution_measurements` takes it: `<member>/tuple4`, `/tuple2`, `/slice calls` and `/mstep calls`, the module-wide counts the family's claims are stated over, and `<member>/raw` and `<member>/binaryen`, a run's time on each path at N = 300 000, every member's two runs turned round-robin seven times after an untimed round, so no member is measured on a warmer machine than another.
///
/// # What each member isolates
///
/// | Rung | Isolates |
/// | --- | --- |
/// | `baseline` | nothing: the reference the rest are read against |
/// | `flat_acc` | the accumulator tuple |
/// | `held_scan` | the scan argument reconstruction |
/// | `inline_step` | the returned scan state and its call |
/// | `indexed` | nothing, a negative result: `Bytes/get`'s checked `Option` path costs more than the suffix view it replaces, so this rung cannot attribute the suffix view; the window split's own transformation is that obligation's only honest instrument |
///
/// **What this family can and cannot attribute.** A member attributes what it isolates where its span clears the baseline's on both paths, raw and once Binaryen has run, and proves no difference where it reads inside the baseline's. By its records one obligation is measurable here, the returned scan state and its call, which `inline_step` removes; the accumulator tuple and the scan argument reconstruction are not, and the suffix view cannot be attributed by this family, since `indexed` replaces it with a path that costs more.
///
/// # Its records
///
/// `cargo xbench report walk_mirror_attribution_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn walk_mirror_attribution_measurements() {
    // At 2000 the walk is a minority of each run: module instantiation is the rest, and it scales with a member's module rather than with what the member removed, which prices the largest module slowest whatever its walk costs.
    let input = "300000";

    let family = [
        ("baseline", WALK_MIRROR_BASELINE),
        ("flat_acc", WALK_MIRROR_FLAT_ACC),
        ("held_scan", WALK_MIRROR_HELD_SCAN),
        ("inline_step", WALK_MIRROR_INLINE_STEP),
        ("indexed", WALK_MIRROR_INDEXED),
    ]
    .map(|(label, source)| {
        let (module, foreigns) = compile_raw_program(source);
        let (tuple4, tuple2, slices, steps) = mirror_counts(&module.to_string());
        for (figure, count) in [
            ("tuple4", tuple4),
            ("tuple2", tuple2),
            ("slice calls", slices),
            ("mstep calls", steps),
        ] {
            read(
                &format!("{label}/{figure}"),
                Measure::Count,
                None,
                count as u64,
            );
        }

        Member::of(label, &module, foreigns)
    });

    timed_in_turns(&family, input);
}

/// One decoder over an input its second line of standard input sizes, so nothing about the document is closed and no evaluation folds the walk away.
const DECODER_DOUBLING: &str = r#"
use /std/{Str, Nat, Byte, Bytes, Parse, Result, List, Option, Json}

let token_walk: Parse(Bytes, List(Bytes)) =
    Parse/sep_by0(Parse/bytes/take_while((b) => Byte/to_nat(b) != ','), Parse/bytes/expect(','));

let work(mode: Str, n: Nat) -> Nat =>
    match
    | Str/eql(mode, "json") =>
        match Json/decode(Str/flatten(["[", Str/repeat("1, ", n), "1]"]))
        | success(value) => match value | arr(items) => List/length(items) | _ => 0 end
        | failure(_) => 0
        end
    | Str/eql(mode, "tokens") =>
        match Parse/run(token_walk, Str/to_bytes(Str/repeat("abcdefgh,", n)))
        | success(runs) => List/length(runs)
        | failure(_) => 0
        end
    | _ => 0
    end;

let entry() -> /std/Io({}) =>
    let arguments = /std/Proc/args()!;
    let mode = /std/List/first(arguments);
    let size = /std/List/try_get(arguments, 1);
    let answer: Str =
        match mode
        | none() => "0"
        | some(m) =>
            match size
            | none() => "0"
            | some(s) =>
                match Str/try_of_bytes(m)
                | failure(_) => "0"
                | success(decoder) =>
                    match Option/bind(Result/to_option(Str/try_of_bytes(s)), Nat/try_of_str)
                    | none() => "0"
                    | some(n) => Nat/to_str(work(decoder, n))
                    end
                end
            end
        end;
    /std/print(answer);
entry()
"#;

/// What a decoder's time does when its document doubles: `Json/decode` over `[1, 1, …]` and a `take_while` and `expect` token walk over `abcdefgh,…`, each at three sizes that double, timed in process over the Binaryen path. A decoder that costs what it reads doubles; one whose walk reads what is left of its input at every token quadruples.
///
/// `cargo xbench measure decoder_doubling_slope` takes it: `<decoder> at <size>`, a run's time, every decoder at every size turned round-robin five times after an untimed round. It asserts nothing about time, which a busy machine moves: the ratio of a size's median to its smaller neighbour's is the reading, and a size is only read against its neighbours in the same sitting.
pub fn decoder_doubling_slope() {
    const SIZES: [u64; 3] = [20_000, 40_000, 80_000];
    const DECODERS: [&str; 2] = ["json", "tokens"];

    let (module, foreigns) = compile_raw_program(DECODER_DOUBLING);
    let compiled = to_compiled(&module, foreigns).expect("binaryen path compiles");

    let mut runs = DECODERS
        .iter()
        .flat_map(|mode| SIZES.map(|size| (*mode, size)))
        .map(|(mode, size)| {
            let compiled = &compiled;
            move || {
                let (system, io) = MockHost::builder()
                    .args(["program".to_string(), mode.to_string(), size.to_string()])
                    .build();
                phase(TALLIES, || {
                    compiled
                        .run(system, ForeignBindings::empty())
                        .expect("the decoder executes")
                })
                .read(&format!("{mode} at {size}"), Some(size));

                let printed = String::from_utf8_lossy(&io.output()).trim().to_string();
                assert_ne!(printed, "0", "{mode} refused its input at {size}");
            }
        })
        .collect::<Vec<_>>();
    let mut turned = runs
        .iter_mut()
        .map(|run| run as &mut dyn FnMut())
        .collect::<Vec<_>>();
    turn(5, &mut turned);
}
