//! Recorded figures for the structural shapes, each taken by `cargo xbench measure <name>`. None asserts.

use {
    crate::{Measure, read},
    curios::test_support::*,
    curios_wasm::{Names, to_bytes},
};

/// What the closure table index is worth at product level.
///
/// It asserts nothing. The structural claim is `curios`'s `closures_carry_their_code_as_a_table_index`'s to make; this reads the static shape of the dispatch over the corpus — `<program>/table slots`, `/dispatch sites`, `/environment constructions` and `/interned as consts`.
///
/// # Its records
///
/// `cargo xbench report closure_index_dispatch_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
///
/// # The two scale questions
///
/// `call_indirect` against many distinct final subtypes in one table, and instantiating a table at hundreds of entries, have no instance in the corpus: every table a measured program emits is tens of slots (`<program>/table slots`), because dead-code elimination keeps only reachable closure bodies. A program with hundreds of live closures re-opens the question; nothing in the corpus can.
///
/// # Constant closures
///
/// The final column counts environments materialized once in `$start` — closures whose captures are all interned constants, which the hoister interns because the code field is an `i32`. The population is everywhere: a large share of every measured program's environment constructions (`/interned as consts` beside `/environment constructions`), the `/std` description machinery's capture-free thunks most of them.
pub fn closure_index_dispatch_measurements() {
    const MONAD_IO: &str = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../programs/monad_io.crs"
    ));
    const PARSE_DIGITS: &str = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../programs/parse_digits.crs"
    ));
    const RNG_STATE: &str = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../programs/rng_state.crs"
    ));

    for (label, source) in [
        ("lcg", LCG),
        ("trees", TREES),
        ("higher-order", HIGHER_ORDER),
        ("uncurry", UNCURRY),
        ("string-walk", STRING_WALK),
        ("monad_io", MONAD_IO),
        ("parse_digits", PARSE_DIGITS),
        ("rng_state", RNG_STATE),
    ] {
        let wat = wat(source);
        let slots = wat
            .lines()
            .filter_map(|line| line.trim().strip_prefix("(table $clsr/"))
            .filter_map(|rest| rest.split_whitespace().nth(2))
            .filter_map(|min| min.parse::<usize>().ok())
            .sum::<usize>();
        let dispatches = wat.matches("call_indirect $clsr/").count();
        let environments = wat.matches("struct.new $envr/").count();
        // Environments materialized once at instantiation, each a construction moved out of function code.
        let interned = functions(&wat)
            .iter()
            .find(|function| function.name == "$start")
            .map_or(0, |start| start.body.matches("struct.new $envr/").count());
        for (figure, count) in [
            ("table slots", slots),
            ("dispatch sites", dispatches),
            ("environment constructions", environments),
            ("interned as consts", interned),
        ] {
            read(
                &format!("{label}/{figure}"),
                Measure::Count,
                None,
                count as u64,
            );
        }
    }
}

/// What the return protocol removes from the corpus, and what that is worth.
///
/// It asserts nothing. The structural claim is `curios`'s `a_returned_constructor_is_delivered_as_its_fields`'s to make and it fails when it stops holding; this only reads how much of the corpus the protocol reaches, `<fixture>/multi-result types` and `<fixture>/allocation sites`, which is a question with no right answer to assert against.
///
/// # Its records
///
/// `cargo xbench report split_return_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn split_return_measurements() {
    for (label, source) in [
        ("lcg", LCG),
        ("trees", TREES),
        ("higher-order", HIGHER_ORDER),
        ("direct/escaping", DIRECT_ESCAPING),
        ("function-only", FUNCTION_ONLY),
        ("mutual-recursion", MUTUAL_RECURSION),
        ("split-return", SPLIT_RETURN),
    ] {
        let wat = wat(source);
        // A multi-result type is spelled `func/{parameters}/{results}`; the single-result shape keeps the bare `func/{parameters}`. Counted off the type *name* in a declaration rather than off slashes in the line, because a function definition names its type too and carries a source hint that is itself full of slashes.
        let split = wat
            .lines()
            .map(str::trim)
            .filter(|line| line.starts_with("(type $func/"))
            .filter(|line| {
                line.split_whitespace()
                    .nth(1)
                    .is_some_and(|name| name.matches('/').count() == 2)
            })
            .count();
        let allocations = wat.matches("struct.new").count() + wat.matches("array.new").count();
        read(
            &format!("{label}/multi-result types"),
            Measure::Count,
            None,
            split as u64,
        );
        read(
            &format!("{label}/allocation sites"),
            Measure::Count,
            None,
            allocations as u64,
        );
    }
}

/// What copying more costs, in the two units that can see it.
///
/// It asserts nothing. The inliner and both specializers copy bodies that nest definitions, and copying is the one thing that trades size for speed in both directions at once — so a change to what they copy is read against a recorded baseline rather than one reconstructed after it.
///
/// # Which instrument sees what
///
/// **Peak memory cannot see a transient allocation.** Transient garbage never accumulates, so its cost is allocation *work* rather than footprint, and that lands on the clock. Retention is the opposite: what a program keeps is in its resident set for as long as it keeps it.
///
/// So: **time for a change to transient allocation, resident set for a change to retention, emitted size for a change that copies.** Reaching for the wrong one reports a confident null.
///
/// # What this one reads
///
/// The third unit, `<fixture>/emitted bytes`: the raw pre-Binaryen module size for each structural fixture, with its module's and functions' names, which is where code growth shows up first and without a runtime at all.
///
/// # Its records
///
/// `cargo xbench report copy_growth_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn copy_growth_measurements() {
    for (label, source) in [
        ("lcg", LCG),
        ("trees", TREES),
        ("higher-order", HIGHER_ORDER),
        ("direct/escaping", DIRECT_ESCAPING),
        ("function-only", FUNCTION_ONLY),
        ("mutual-recursion", MUTUAL_RECURSION),
        ("split-return", SPLIT_RETURN),
    ] {
        let module = compile_raw(source);
        let bytes = to_bytes(&module, Names::Written)
            .expect("the module keeps to its engines' limits")
            .len();
        read(
            &format!("{label}/emitted bytes"),
            Measure::Count,
            None,
            bytes as u64,
        );
    }
}
