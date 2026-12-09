//! A chain of guards, which puts a stuck form to every equation above it, and what its check counts of each checker's scans: what a suite holds and the bench measures.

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
            "use /std/Bool/{Holds}\n\nlet take(n: Nat, @from: Holds(1 <= n), @to: Holds(n <= 1000)) -> Nat => n;\n\nlet pick(code: Nat) -> Nat =>\n    match\n${arms}    | _ => 0\n    end;\n",
            arms,
        ),
        "pick(a)",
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
