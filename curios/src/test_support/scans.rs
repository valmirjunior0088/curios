//! A chain of guards and a row of checked fields, which put a stuck form to every equation above it, and what their check counts of each checker's scans: what a suite holds and the bench measures.

use {
    super::program,
    curios_cert::{WHNF_REFINED_REDUCT, WHNF_SCAN},
    curios_common::fill,
    curios_elab::{REDUCE_REFINED_REDUCT, REDUCE_SCAN},
};

/// `pick(code)`, a chain of `size` guards `code == k`, each arm discharging two bounds over `code` from its own guard.
pub fn guard_chain(size: usize) -> String {
    let arms = (1..=size)
        .map(|k| fill!("    | code == ${k} => take(code)\n", k))
        .collect::<String>();
    program(
        &fill!(
            "use /std/Bool/{Holds}\n\ndef take(n: Nat, @from: Holds(1 <= n), @to: Holds(n <= 1000)) -> Nat => n;\n\ndef pick(code: Nat) -> Nat =>\n    match\n${arms}    | _ => 0\n    end;\n",
            arms,
        ),
        "pick(a)",
    )
}

/// A rule asked of each of `fields` fields of a row in turn, another match opened before each, and every answer used in the innermost arm.
pub fn fields_checked_in_turn(fields: usize) -> String {
    let row = (0..fields)
        .map(|k| fill!("n${k}: Nat", k))
        .collect::<Vec<_>>()
        .join(", ");
    let arms = (0..fields)
        .map(|k| fill!("    match h(${k}) | none() => 0 | some(x${k}) =>\n    match fine(p, r.n${k}) | false => 0 | true =>\n", k))
        .collect::<String>();
    let used = (0..fields)
        .map(|k| fill!("need(p, r.n${k})", k))
        .collect::<Vec<_>>()
        .join(" + ");
    let ends = " end".repeat(2 * fields);
    fill!(
        "use /std/{Bool, Io, Nat, Option}\nuse /std/Bool/{Holds}\n\ndef need(p: (Nat) -> Bool, x: Nat, @_: Holds(p(x))) -> Nat => x;\n\ndef fine(p: (Nat) -> Bool, x: Nat) -> Bool => p(x);\n\nstruct Row: pub Type { ${row} }\n\ndef take(p: (Nat) -> Bool, h: (Nat) -> Option(Nat), r: Row) -> Nat =>\n${arms}    ${used}${ends};\n\nIo/pure(())\n",
        row,
        arms,
        used,
        ends,
    )
}

/// One checker's scans, as its spans count them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Scans {
    /// The stuck forms put to the equations in force.
    pub probes: u64,
    /// The passes those scans made over the equations.
    pub passes: u64,
}

/// Each checker's scans.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Scanned {
    pub elaborator: Scans,
    pub certifier: Scans,
}

/// What a check of a program put to both checkers counts of each one's scans, `calls` answering how often the span it names was entered: each reader of a check hands its own reading.
pub fn scanned(calls: impl Fn(&str) -> u64) -> Scanned {
    Scanned {
        elaborator: Scans {
            probes: calls(REDUCE_REFINED_REDUCT),
            passes: calls(REDUCE_SCAN),
        },
        certifier: Scans {
            probes: calls(WHNF_REFINED_REDUCT),
            passes: calls(WHNF_SCAN),
        },
    }
}
