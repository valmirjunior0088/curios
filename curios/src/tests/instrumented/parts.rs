//! The parts totality opens of a program's definitions, under a recorder: what a field holds is bounded, so they grow with what is written and not with the routes through it.

use {
    crate::*,
    curios_common::{fill, test_support::*},
    curios_elab::DEFAULT_BUDGET,
    curios_module::RootSource,
    curios_pipeline::test_support::*,
    curios_profile::{Destination, fold_at, trace},
    curios_surface::Entrypoint,
    std::fmt::Write,
};

/// `depth` definitions over one that answers a record of a field lambda, each answering a record that holds the one before it at two fields: the source grows by two declarations a level, and the routes to the field lambda double.
fn held_chain(depth: usize) -> String {
    let mut declarations = String::new();
    for level in 1..=depth {
        let below = level - 1;
        writeln!(
            declarations,
            "{}",
            fill!(
                "struct R${level}: Type { x: R${below}, y: R${below} }\n\nlet d${level}(e: (Nat) -> Nat) -> R${level} => R${level} { x = d${below}(e), y = d${below}(e) };\n",
                level,
                below,
            )
        )
        .expect("a string takes a line");
    }
    fill!(
        "use /std/{Nat};\n\nstruct R0: Type { go: (Nat) -> Nat }\n\nlet d0(e: (Nat) -> Nat) -> R0 => R0 { go = (k) => e(k) };\n\n${declarations}let _ = d${depth}((n) => n);\n/std/print(\"ok\")\n",
        declarations,
        depth,
    )
}

/// How many parts a check of `source` opens, over every group and definition the elaborator reads: the total of its `totality::parts` samples.
fn parts_opened(source: &str) -> u64 {
    let entrypoint = source.parse::<Entrypoint>().expect("the chain parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(DEFAULT_BUDGET, &entrypoint, &RootSource::none());

    let root = Temporary::new("instrumented", "parts");
    let stream = root.join("stream.pftrace");
    let checked = trace(Destination::File(stream.clone()), TALLIES, || {
        typecheck_with_prelude(DEFAULT_BUDGET, &entrypoint, &RootSource::none())
    })
    .expect("the stream opens");
    assert!(checked.is_ok(), "the chain checks");

    fold_at(&stream)
        .expect("the stream folds")
        .samples
        .iter()
        .filter(|sample| sample.name == "totality::parts")
        .map(|sample| sample.total)
        .sum()
}

// A definition held at a field brings its parts there, its own held parts among them, so along a chain in which each record holds the one before it twice they would double at each level. A field holds no definition past a bound, so doubling the chain at most doubles the parts opened.
//
// Mutation-checked at depths 8 and 10, past which the chain is too large to check with the bound taken out: with it out, the parts opened at 10 are more than twice those at 8, and with it in they are within it.
#[test]
fn the_parts_of_a_chain_of_held_definitions_grow_no_faster_than_the_chain() {
    let opened = [8, 16, 32, 64].map(|depth| parts_opened(&held_chain(depth)));
    assert!(opened[0] > 0, "the check sampled no parts");
    for pair in opened.windows(2) {
        assert!(
            pair[1] <= 2 * pair[0],
            "the chain doubled and its parts did not stay within it: {opened:?}"
        );
    }
}
