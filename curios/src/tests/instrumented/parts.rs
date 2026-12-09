//! The parts totality opens of a program's definitions, under a recorder: what a field holds is bounded, so they grow with what is written and not with the routes through it.

use {
    crate::*,
    curios_analysis::TOTALITY_PARTS,
    curios_common::{fill, test_support::*},
    curios_module::RootSource,
    curios_pipeline::{Judging, test_support::*},
    curios_profile::{Destination, Perfetto, Recorded, SampleSummary, fold_at, trace},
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
        "use /std/{Nat}\n\nstruct R0: Type { go: (Nat) -> Nat }\n\nlet d0(e: (Nat) -> Nat) -> R0 => R0 { go = (k) => e(k) };\n\n${declarations}let _ = d${depth}((n) => n);\n/std/print(\"ok\")\n",
        declarations,
        depth,
    )
}

/// What a check of `source` samples of the parts each opening of a group or a definition holds, its `totality::parts` samples: a definition is opened once, and a group once for each member's turn.
fn parts_opened(source: &str) -> Vec<SampleSummary> {
    let entrypoint = source.parse::<Entrypoint>().expect("the chain parses");
    // The prelude is restored once a thread, and its restore is no part of the check.
    let _ = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none());

    let root = Temporary::new("instrumented", "parts");
    let stream = root.join("stream.pftrace");
    let checked = trace(
        Perfetto::new(Destination::File(stream.clone())).expect("the stream opens"),
        Recorded::Costs(TALLIES),
        || typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none()),
    );
    assert!(checked.is_ok(), "the chain checks");

    fold_at(&stream)
        .expect("the stream folds")
        .samples
        .into_iter()
        .filter(|sample| sample.name == TOTALITY_PARTS)
        .collect()
}

// A definition held at a field brings its parts there, its own held parts among them, so along a chain in which each record holds the one before it twice they would double at each level. A field holds no definition past a bound, so doubling the chain at most doubles the parts opened.
//
// Mutation-checked at depths 8 and 10, past which the chain is too large to check with the bound taken out: with it out, the parts opened at 10 are more than twice those at 8, and with it in they are within it.
#[test]
fn the_parts_of_a_chain_of_held_definitions_grow_no_faster_than_the_chain() {
    let opened = [8, 16, 32, 64].map(|depth| {
        parts_opened(&held_chain(depth))
            .iter()
            .map(|opening| opening.total)
            .sum::<u64>()
    });
    assert!(opened[0] > 0, "the check sampled no parts");
    for pair in opened.windows(2) {
        assert!(
            pair[1] <= 2 * pair[0],
            "the chain doubled and its parts did not stay within it: {opened:?}"
        );
    }
}

/// `depth` members over one that answers a record of a field lambda reading the last, each storing the one before it at two fields: one group, whose source grows by two declarations a level and whose routes to the field lambda double.
fn stored_chain(depth: usize) -> String {
    let mut declarations = String::new();
    let mut members = String::new();
    for level in 1..=depth {
        let below = level - 1;
        writeln!(
            declarations,
            "struct R{level}: Type {{ x: R{below}, y: R{below}, size: Nat }}"
        )
        .expect("a string takes a line");
        writeln!(
            members,
            "and m{level}: R{level} = R{level} {{ x = m{below}, y = m{below}, size = {level} }}"
        )
        .expect("a string takes a line");
    }
    let members = members.trim_end();
    fill!(
        "use /std/{Nat}\n\nstruct R0: Type { go: (Nat) -> Nat }\n${declarations}\nlet m0: R0 = R0 { go = (k) => k + m${depth}.size }\n${members};\n\n/std/print(Nat/to_str(m0.go(0)))\n",
        declarations,
        depth,
        members,
    )
}

// A member stored at a field brings its parts there as a definition held there does, and a field stores none past the same bound, so doubling a chain of members that each store the one before it twice at most doubles the parts of their group. Its largest opening is compared, since a group is opened again at each member's turn, which a total counts whatever its fields store.
//
// Mutation-checked at depths 8 and 10, past which the chain is too large to check with the bound taken out: with it out, the parts opened at 10 are more than twice those at 8, and with it in they are within it.
#[test]
fn the_parts_of_a_chain_of_stored_members_grow_no_faster_than_the_chain() {
    let opened = [8, 16, 32, 64].map(|depth| {
        parts_opened(&stored_chain(depth))
            .iter()
            .map(|opening| opening.max)
            .max()
            .unwrap_or(0)
    });
    assert!(opened[0] > 0, "the check sampled no parts");
    for pair in opened.windows(2) {
        assert!(
            pair[1] <= 2 * pair[0],
            "the chain doubled and its parts did not stay within it: {opened:?}"
        );
    }
}
