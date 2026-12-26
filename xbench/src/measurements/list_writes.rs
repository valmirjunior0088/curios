//! What the optimizer writes a list's update as: each `List/set` it leaves, which answers a version of its list, against each `List/overwrite`, which the rebuild in place proved has the list to itself, at `cps-optm`, over one program for each cause compilation/103 (`documentation/roadmap/compilation/103-a-lists-update-writes-in-place-and-an-older-version-remembers-the-difference.md`) names and its control.

use {
    super::cps_optm_module,
    crate::{Measure, read},
    curios_common::fill,
    curios_cps::{Intrinsic, Module, Node},
};

/// The program every row is: a list started at one element and grown by `5` once for each argument the program is handed, a number no compile knows, then written once at each index. `${list}` is the list written, and `${written}` the loop that writes it: `written`, or `stepped`, which takes a step of `Io` in each round.
const PROGRAM: &str = "use /std/{Nat, List, Proc, Fmt, Io, prove}
use /std/Bool/{Holds}

let count() -> Io(Nat) =>
    let arguments = Proc/args()!;
    Io/pure(List/length(arguments));

let grown(start: List(Nat), n: Nat) -> List(Nat) =>
    match n
    | 0 => start
    | k + 1 => grown([..start, 5], k)
    end;

let written(l: List(Nat), i: Nat, @within: Holds(i <= List/length(l))) -> List(Nat) =>
    match i
    | 0 => l
    | k + 1 =>
        let kept = List/set/length(l, k, 1);
        written(List/set(l, k, 1), k, @prove())
    end;

let stepped(l: List(Nat), i: Nat, @within: Holds(i <= List/length(l))) -> Io(List(Nat)) =>
    match i
    | 0 => Io/pure(l)
    | k + 1 =>
        let () = Io/pure(())!;
        let kept = List/set/length(l, k, 1);
        stepped(List/set(l, k, 1), k, @prove())
    end;

let execute() -> Io({}) =>
    let n = count()!;
    let l = ${list};
    let w = ${written};
    Fmt/print(\"%\\n\")(List/length(w));

execute()
";

/// The loop that takes no step of `Io`.
const WRITTEN: &str = "written(l, List/length(l), @prove())";

/// The loop that takes a step of `Io` in each round.
const STEPPED: &str = "stepped(l, List/length(l), @prove())!";

/// Each row: its name, the list it writes and the loop that writes it. The first is the control, a list holding an element computed where it is put, which the optimizer writes in place; each other differs from it by one cause.
const ROWS: [(&str, &str, &str); 5] = [
    ("computed element", "grown([n + 1], n)", WRITTEN),
    ("element a step binds", "grown([n], n)", WRITTEN),
    ("constant element", "grown([7], n)", WRITTEN),
    ("loop in Io", "grown([n + 1], n)", STEPPED),
    (
        "mapped list",
        "List/map(grown([n + 1], n), (x: Nat) => x + 1)",
        WRITTEN,
    ),
];

/// How many of `module`'s nodes write a list by `op`.
fn writes(module: &Module, op: Intrinsic) -> u64 {
    module
        .live_nodes()
        .filter(
            |(_, node)| matches!(node, Node::LetIntrinsic { op: written, .. } if *written == op),
        )
        .count() as u64
}

/// How each of compilation/103's programs has its list written: each by a `List/set` that 103 names the cause of, and the control by a `List/overwrite`.
///
/// # How to take it
///
/// `cargo xbench measure list_write_census` takes it: for each row, `<row>/set`, the updates left a `List/set`, and `<row>/overwrite`, the updates proved in place, counted over the live nodes of the program's module at `cps-optm`.
///
/// # Its records
///
/// `cargo xbench report list_write_census` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn list_write_census() {
    for (row, list, written) in ROWS {
        let module = cps_optm_module(&fill!(PROGRAM, list, written));
        read(
            &format!("{row}/set"),
            Measure::Count,
            None,
            writes(&module, Intrinsic::ListSet),
        );
        read(
            &format!("{row}/overwrite"),
            Measure::Count,
            None,
            writes(&module, Intrinsic::ListOverwrite),
        );
    }
}
