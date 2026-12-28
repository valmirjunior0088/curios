//! Programs that write lists and read them, which the suite of a list's versions holds and the bench weighs: what each is written with, and the loops that write one. One program holds several loops: the last digit of its argument says which a run takes and the rest the loop's size, as [`run_loop`] hands them.

use {super::*, curios_common::fill, curios_native::Compiled};

/// What every program over lists is written with: a list written, read, cut and folded into a number, an index past its end answering it as it is or a number of its own.
pub const LIST_PARTS: &str = r#"
use /std/{Bool, Io, List, Nat, Option, Proc, Str, print}

def put(l: List(Nat), i: Nat, x: Nat) -> List(Nat) =>
    match Bool/holds(i < List/length(l)) | none() => l | some(ok) => List/set(l, i, x, @ok) end;

def at(l: List(Nat), i: Nat) -> Nat =>
    match List/try_get(l, i) | some(x) => x | none() => 777 end;

def mixed(h: Nat, x: Nat) -> Nat => (h * 31 + x + 7) % 1000003;

def total(l: List(Nat), h: Nat) -> Nat => List/fold(l, h, (x, acc) => mixed(acc, x));

def cut(l: List(Nat), k: Nat) -> List(Nat) =>
    match Bool/holds(k <= List/length(l)) | none() => l | some(ok) => List/drop(l, k, @ok) end;

def first(l: List(Nat), k: Nat) -> List(Nat) =>
    match Bool/holds(k <= List/length(l)) | none() => [] | some(ok) => List/take(l, k, @ok) end;

def seen(pool: List(List(Nat)), a: Nat) -> List(Nat) =>
    match List/try_get(pool, a) | some(l) => l | none() => [] end;

def row(n: Nat) -> List(Nat) => List/range(0, n);

def line(numbers: List(Nat)) -> Io({}) =>
    print(Str/concat(Str/join(List/map(numbers, (x) => Nat/to_str(x)), " "), "\n"));
"#;

/// [`LIST_PARTS`], and what a program of loops begins with: its argument read, and a list that holds it grown to one element more than `n`. The rebuild in place takes the argument for a value something else may hold, so no write of such a list is proved in place.
pub fn loop_parts() -> String {
    fill!(LOOP_PARTS, LIST_PARTS)
}

const LOOP_PARTS: &str = r#"
${LIST_PARTS}

def size() -> Io(Nat) =>
    let given = Proc/args()!;
    let text = match List/try_get(given, 0)
        | some(b) => match Str/try_of_bytes(b) | success(s) => s | failure(_) => "" end
        | none() => ""
        end;
    Io/pure(Option/unwrap_or(Nat/try_of_str(text), 0));

def grown(l: List(Nat), n: Nat) -> List(Nat) =>
    match n | 0 => l | k + 1 => grown([..l, 5], k) end;
"#;

/// The loops of [`writing_loops`] over a list of as many elements as their size, each by its digit: every one but the last writes a list no write of which is proved in place.
pub const WRITING_LOOPS: [(&str, u64); 7] = [
    ("one write an index", 0),
    ("one write an index, in Io", 1),
    ("two exchanged", 2),
    ("two exchanged, written before the second read", 3),
    ("one write an index, then read ten times", 4),
    ("shuffled", 5),
    ("one write an index, proved in place", 6),
];

/// The digit of the loop of [`writing_loops`] that writes a list of as many elements as its size at each index in turn, a million writes in all.
pub const MILLION_WRITES: u64 = 7;

/// A program that writes a list at every index of it, by each of [`WRITING_LOOPS`] and [`MILLION_WRITES`], and prints a digest of what it then holds.
pub fn writing_loops() -> String {
    fill!(WRITING, parts = loop_parts())
}

const WRITING: &str = r#"
${parts}

use /std/rand/{shuffle}

def written(l: List(Nat), n: Nat) -> List(Nat) =>
    match n | 0 => l | k + 1 => written(put(l, k, k * 3 % 7), k) end;

def stepped(l: List(Nat), n: Nat) -> Io(List(Nat)) =>
    match n
    | 0 => Io/pure(l)
    | k + 1 =>
        let () = Io/pure(())!;
        stepped(put(l, k, k * 3 % 7), k)
    end;

def turned(l: List(Nat), n: Nat) -> List(Nat) =>
    match n
    | 0 => l
    | k + 1 =>
        let here = at(l, n);
        let below = at(l, k);
        turned(put(put(l, n, below), k, here), k)
    end;

def turned_late(l: List(Nat), n: Nat) -> List(Nat) =>
    match n
    | 0 => l
    | k + 1 =>
        let once = put(l, k, at(l, k / 2));
        turned_late(put(once, k / 2, at(l, k)), k)
    end;

def again(l: List(Nat), times: Nat, h: Nat) -> Nat =>
    match times | 0 => h | k + 1 => again(l, k, total(l, h)) end;

-- A list that holds nothing something else may hold, so that each of its writes is proved to have it alone.
def raised(l: List(Nat), n: Nat) -> List(Nat) =>
    match n | 0 => l | k + 1 => raised([..l, 5], k) end;

def overwritten(l: List(Nat), n: Nat) -> List(Nat) =>
    match n | 0 => l | k + 1 => overwritten(put(l, k, k * 3 % 7), k) end;

def rounds(l: List(Nat), n: Nat, times: Nat) -> List(Nat) =>
    match times | 0 => l | k + 1 => rounds(written(l, n), n, k) end;

def looped(which: Nat, asked: Nat, n: Nat) -> Io(Nat) =>
    let l = grown([asked], n);
    match which
    | 0 => Io/pure(total(written(l, n), 0))
    | 1 =>
        let w = stepped(l, n)!;
        Io/pure(total(w, 0))
    | 2 => Io/pure(total(turned(l, n), 0))
    | 3 => Io/pure(total(turned_late(l, n), 0))
    | 4 => Io/pure(again(written(l, n), 10, 0))
    | 5 =>
        let s = shuffle(l)!;
        Io/pure(total(s, 0))
    | 6 => Io/pure(total(overwritten(raised([n + 1], n), n), 0))
    | _ =>
        match n
        | 0 => Io/pure(0)
        | k + 1 => Io/pure(total(rounds(grown([asked], k), k + 1, 1000000 / (k + 1)), 0))
        end
    end;

def entry() -> Io({}) =>
    let asked = size()!;
    let h = looped(asked % 10, asked, asked / 10)!;
    line([h]);

entry()
"#;

/// What the loop `digit` names of `compiled`, a program of loops, prints at `size`.
pub fn run_loop(compiled: &Compiled, digit: u64, size: u64) -> Vec<u8> {
    run_at(compiled, size * 10 + digit)
}
