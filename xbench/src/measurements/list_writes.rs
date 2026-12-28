//! What the optimizer writes a list's update as: each `List/set` it leaves, which answers a version of its list, against each `List/overwrite`, which the rebuild in place proved has the list to itself, at `cps-optm`, over one program for each reason that proof falls short and its control; and what a list that has versions costs, against one that is copied. The version is `curios-emit/README.md`'s decision "A list that is written has a version", and what the proof reaches `documentation/design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md`'s.

use {
    super::cps_optm_module,
    crate::{Measure, phase, read, read_time, turn},
    curios::{
        TALLIES,
        test_support::{
            MILLION_WRITES, WRITING_LOOPS, compile_raw_program, compiled_of, loop_parts, run_loop,
            to_compiled, writing_loops,
        },
    },
    curios_common::fill,
    curios_cps::{Intrinsic, Module, Node},
    curios_native::{Compiled, test_support::collected},
    curios_wasm::Instr,
    std::{cell::RefCell, collections::BTreeMap},
};

/// The program every row is: a list started at one element and grown by `5` once for each argument the program is handed, a number no compile knows, then written once at each index. `${list}` is the list written, and `${written}` the loop that writes it: `written`, or `stepped`, which takes a step of `Io` in each round.
const PROGRAM: &str = "use /std/{Nat, List, Proc, Fmt, Io, prove}
use /std/Bool/{Holds}

def count() -> Io(Nat) =>
    let arguments = Proc/args()!;
    Io/pure(List/length(arguments));

def grown(start: List(Nat), n: Nat) -> List(Nat) =>
    match n
    | 0 => start
    | k + 1 => grown([..start, 5], k)
    end;

def written(l: List(Nat), i: Nat, @within: Holds(i <= List/length(l))) -> List(Nat) =>
    match i
    | 0 => l
    | k + 1 =>
        let kept = List/set/length(l, k, 1);
        written(List/set(l, k, 1), k, @prove())
    end;

def stepped(l: List(Nat), i: Nat, @within: Holds(i <= List/length(l))) -> Io(List(Nat)) =>
    match i
    | 0 => Io/pure(l)
    | k + 1 =>
        let () = Io/pure(())!;
        let kept = List/set/length(l, k, 1);
        stepped(List/set(l, k, 1), k, @prove())
    end;

def execute() -> Io({}) =>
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

/// How a list is written where the proof that nothing else holds it falls short, each program short of it for one reason: it holds what a step of `Io` answered, a constant may be the list, a loop of `Io` captures it in a closure, or a `List/map` answered it. Each is written by a `List/set`, and the control by a `List/overwrite`.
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

/// The programs over a list's versions: a list of a hundred elements written as many times as the loop's size, every version of it kept, and how they are then read ([`KEPT`]); and a list of as many elements as the loop's size, read whole until ten million elements are read ([`READ_WHOLE`]).
const VERSIONS: &str = r#"
${parts}

use /std/{Box}

def kept(l: List(Nat), n: Nat, held: List(List(Nat))) -> List(List(Nat)) =>
    match n
    | 0 => held
    | k + 1 =>
        let made = put(l, k % 100, k % 1000);
        kept(made, k, [..held, made])
    end;

-- Every ninety-ninth write is made from the version before the last.
def returned(before: List(Nat), l: List(Nat), n: Nat, held: List(List(Nat))) -> List(List(Nat)) =>
    match n
    | 0 => held
    | k + 1 =>
        match k % 99
        | 0 =>
            let made = put(before, 0, k % 1000);
            returned(before, made, k, [..held, made])
        | _ =>
            let made = put(l, k % 100, k % 1000);
            returned(l, made, k, [..held, made])
        end
    end;

def two(l: List(Nat), h: Nat) -> Nat => mixed(mixed(h, at(l, 0)), at(l, 50));

def oldest_first(held: List(List(Nat)), read: (List(Nat), Nat) -> Nat) -> Nat =>
    List/fold(held, 0, (l, acc) => read(l, acc));

def newest_first(held: List(List(Nat)), n: Nat, read: (List(Nat), Nat) -> Nat, h: Nat) -> Nat =>
    match n | 0 => h | k + 1 => newest_first(held, k, read, read(seen(held, k), h)) end;

def ten(l: List(Nat), n: Nat, k: Nat) -> List(Nat) =>
    match n | 0 => l | j + 1 => ten(put(l, j, j + k % 7), j, k) end;

-- Each round writes ten elements and reads whole the list it made, or the one it was made from. A window of a list seals it: with `ahead` one is kept of the list about to be read, and otherwise of one as long that nothing writes.
def read_whole(older: Bool, ahead: Bool, l: List(Nat), flat: List(Nat), window: Box(List(Nat)), times: Nat, h: Nat) -> Io(Nat) =>
    match times
    | 0 => Io/pure(h)
    | k + 1 =>
        let made = ten(l, 10, k);
        let asked = match older | true => l | false => made end;
        let () = Box/set(window, cut(match ahead | true => asked | false => flat end, 1))!;
        read_whole(older, ahead, made, flat, window, k, total(asked, h))
    end;

def whole(older: Bool, ahead: Bool, asked: Nat, n: Nat) -> Io(Nat) =>
    match n
    | 0 => Io/pure(0)
    | k + 1 =>
        let flat = row(k + 1);
        let window = Box/new(flat)!;
        let h = read_whole(older, ahead, grown([asked], k), flat, window, 10000000 / (k + 1), 0)!;
        let last = Box/get(window)!;
        Io/pure(mixed(h, List/length(last)))
    end;

def looped(which: Nat, asked: Nat, n: Nat) -> Io(Nat) =>
    let l = grown([asked], 99);
    match which
    | 0 => Io/pure(List/length(kept(l, n, [])))
    | 1 => Io/pure(newest_first(kept(l, n, []), n, two, 0))
    | 2 => Io/pure(oldest_first(kept(l, n, []), two))
    | 3 => Io/pure(oldest_first(returned(l, l, n, []), two))
    | 4 => Io/pure(newest_first(kept(l, n, []), n, total, 0))
    | 5 => Io/pure(oldest_first(kept(l, n, []), total))
    | 6 => whole(false, false, asked, n)
    | 7 => whole(true, false, asked, n)
    | _ => whole(true, true, asked, n)
    end;

def entry() -> Io({}) =>
    let asked = size()!;
    let h = looped(asked % 10, asked, asked / 10)!;
    line([h]);

entry()
"#;

/// The loops of [`VERSIONS`] that keep every version they write, each by its digit and by how it then reads them: two elements of each, or each whole.
const KEPT: [(&str, u64); 6] = [
    ("kept, none read", 0),
    ("kept, two elements read, the newest first", 1),
    ("kept, two elements read, the oldest first", 2),
    ("kept, two elements read, going back a version", 3),
    ("kept, each read whole, the newest first", 4),
    ("kept, each read whole, the oldest first", 5),
];

/// The loops of [`VERSIONS`] that read a version whole, each by its digit: the newest, and the one ten writes older as it is and sealed before it is read.
const READ_WHOLE: [(&str, u64); 3] = [
    ("the newest read whole", 6),
    ("an older read whole", 7),
    ("an older read whole, sealed ahead", 8),
];

/// The sizes the loops are read at, each twice the one before.
const SIZES: [u64; 3] = [16_000, 32_000, 64_000];

/// A loop of a program of loops at one size ([`run_loop`]), and what its figures are named by.
struct Taken<'a> {
    name: &'a str,
    compiled: &'a Compiled,
    digit: u64,
    size: u64,
}

impl<'a> Taken<'a> {
    /// Each of `loops`, of the program `compiled`, at each of `sizes`.
    fn each(compiled: &'a Compiled, loops: &[(&'a str, u64)], sizes: &[u64]) -> Vec<Self> {
        loops
            .iter()
            .flat_map(|&(name, digit)| {
                sizes.iter().map(move |&size| Self {
                    name,
                    compiled,
                    digit,
                    size,
                })
            })
            .collect()
    }

    fn figure(&self) -> String {
        format!("{} at {}", self.name, self.size)
    }

    /// Read the most its heap grew past what an engine begins with, `<name> at <size>/grown`, over a run of its own, untimed.
    fn read_grown(&self) {
        let (_, collected) = collected(|| run_loop(self.compiled, self.digit, self.size));
        read(
            &format!("{}/grown", self.figure()),
            Measure::Bytes,
            Some(self.size),
            collected.grown,
        );
    }
}

/// Read the time of each of `taken`, loops of one program however it was compiled, `<name> at <size>`: turned round-robin `rounds` times after an untimed round, and each held to print what the first of its digit and size printed, so two ways of compiling one loop answer alike or the sitting stops.
fn read_times(rounds: usize, taken: &[Taken]) {
    let printed = RefCell::new(BTreeMap::new());
    let mut runs = taken
        .iter()
        .map(|taken| {
            let printed = &printed;
            move || {
                let ran = phase(TALLIES, || {
                    run_loop(taken.compiled, taken.digit, taken.size)
                });
                read_time(&taken.figure(), Some(taken.size), ran.span().total);

                let mut printed = printed.borrow_mut();
                let first = printed
                    .entry((taken.digit, taken.size))
                    .or_insert_with(|| ran.answer.clone());
                assert_eq!(*first, ran.answer, "{}", taken.figure());
            }
        })
        .collect::<Vec<_>>();
    let mut turned = runs
        .iter_mut()
        .map(|run| run as &mut dyn FnMut())
        .collect::<Vec<_>>();

    turn(rounds, &mut turned);
}

/// The length `$list/set` copies a shorter list below, moved to `shortest` in `module`: the one constant that function holds a length against, so the sitting stops where it holds another.
fn copied_below(module: &mut curios_wasm::Module, shortest: i32) {
    let (_, set) = module
        .funcs_mut()
        .find(|(name, _)| name.as_str() == "list/set")
        .expect("a program of loops writes a list");
    let held = set
        .expr
        .instrs
        .windows(2)
        .enumerate()
        .filter(|(_, pair)| matches!(pair, [Instr::I32Const { .. }, Instr::I32LtU]))
        .map(|(at, _)| at)
        .collect::<Vec<_>>();
    let [at] = held[..] else {
        panic!(
            "`$list/set` holds a length against {} constants, where it copies a list below one",
            held.len()
        );
    };

    set.expr.instrs[at] = Instr::I32Const { value: shortest };
}

/// What a list costs that answers its updates with versions, against one that is copied: the length an update copies a shorter list below (`curios-emit`'s `VersionData::SHORTEST`) is where the two cost alike.
///
/// # How to take it
///
/// `cargo xbench measure list_version_measurements` takes it. `copied at <length>` and `versioned at <length>`, at every length from 4 to 256, are the time of a million writes, at each index of the list in turn, of one program compiled twice, that length moved past every list and to nought ([`copied_below`]). The rest are of the compiler as it stands, each a time and, in `/grown`, the bytes its heap grew by: the loops that write a list at every index ([`WRITING_LOOPS`]), at 16 000, 32 000 and 64 000 elements; those that keep every version of a list of a hundred ([`KEPT`]), at as many writes; and a version read whole, the newest, and an older one as it is and with its payload sealed before the loop ([`READ_WHOLE`]), at 32, 100, 1 000 and 10 000 elements, ten million elements read in each.
///
/// `programs/walk` and `programs/spines` are not here: `cross_language_measurements` times both, and `spines_collection_decomposition` reads what the heap of the second does.
///
/// # Its records
///
/// `cargo xbench report list_version_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn list_version_measurements() {
    let writing = writing_loops();
    let [copied, versioned] = [i32::MAX, 0].map(|shortest| {
        let (mut module, foreigns) = compile_raw_program(&writing);
        copied_below(&mut module, shortest);

        to_compiled(&module, foreigns).expect("a program of loops compiles")
    });
    let lengths = (4..=256).collect::<Vec<_>>();
    let [copied, versioned] = [("copied", &copied), ("versioned", &versioned)]
        .map(|(name, compiled)| Taken::each(compiled, &[(name, MILLION_WRITES)], &lengths));
    read_times(1, &copied.into_iter().chain(versioned).collect::<Vec<_>>());

    let writing = compiled_of(&writing);
    let versions = compiled_of(&fill!(VERSIONS, parts = loop_parts()));
    for loops in [
        Taken::each(&writing, &WRITING_LOOPS, &SIZES),
        Taken::each(&versions, &KEPT, &SIZES),
        Taken::each(&versions, &READ_WHOLE, &[32, 100, 1_000, 10_000]),
    ] {
        loops.iter().for_each(Taken::read_grown);
        read_times(3, &loops);
    }
}
