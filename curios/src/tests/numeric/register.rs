//! Numbers held in registers, at the edges of what a register holds: a `Nat` in a word just below `2³⁰`, and a length in a word read unsigned past `2³¹`, each carried through a join, a loop, a call's result, a tuple and a closure.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_cps::{Module, Repr, Representation, Storage, representation},
    curios_native::{ForeignBindings, test_support::*},
    curios_num::Natural,
};

fn number(value: u64) -> Natural {
    Natural::from(value)
}

/// An operation over `n` and `m` as Curios spells it, what it answers, and whether a word holds its result.
type Row = (&'static str, fn(&Natural, &Natural) -> Natural, bool);

/// Each operation whose result a word may hold, cut to answer just below `2³⁰`; then four that answer a bit past it, which no word holds.
const ROWS: &[Row] = &[
    (
        "(n % 536870912) + (m % 536870912)",
        |n, m| n % number(1 << 29) + m % number(1 << 29),
        true,
    ),
    (
        "(n % 32768) * (m % 32768)",
        |n, m| (n % number(1 << 15)) * (m % number(1 << 15)),
        true,
    ),
    (
        "(n % 1073741824) / 3",
        |n, _| (n % number(1 << 30)) / number(3),
        true,
    ),
    ("n % 1073741823", |n, _| n % number((1 << 30) - 1), true),
    ("n % 1073741824", |n, _| n % number(1 << 30), true),
    (
        "Nat/and(n, 1073741823)",
        |n, _| n & number((1 << 30) - 1),
        true,
    ),
    (
        "Nat/or(n % 1073741824, m % 1073741824)",
        |n, m| (n % number(1 << 30)) | (m % number(1 << 30)),
        true,
    ),
    (
        "Nat/xor(n % 1073741824, m % 1073741824)",
        |n, m| (n % number(1 << 30)) ^ (m % number(1 << 30)),
        true,
    ),
    (
        "Nat/shr(n % 1073741824, 3)",
        |n, _| &(n % number(1 << 30)) >> &number(3),
        true,
    ),
    (
        "(n % 1073741824) - m",
        |n, m| (n % number(1 << 30)).monus(m),
        true,
    ),
    (
        "(n % 1073741824) / (m + 1)",
        |n, m| (n % number(1 << 30)) / (m + number(1)),
        true,
    ),
    (
        "(n % 1073741824) % (m + 1)",
        |n, m| (n % number(1 << 30)) % (m + number(1)),
        true,
    ),
    (
        "(n % 1073741824) + (m % 1073741824)",
        |n, m| n % number(1 << 30) + m % number(1 << 30),
        false,
    ),
    (
        "(n % 65536) * (m % 32768)",
        |n, m| (n % number(1 << 16)) * (m % number(1 << 15)),
        false,
    ),
    ("n % 1073741825", |n, _| n % number((1 << 30) + 1), false),
    (
        "Nat/or(n % 2147483648, 1)",
        |n, _| (n % number(1 << 31)) | number(1),
        false,
    ),
];

/// The functions one row is run through. `turn` is handed the operation's result first and at every round, `enter` any number first and a result after, `leave` the reverse; each is called twice, so its answer crosses a call.
fn crossings(index: usize, spelling: &str) -> String {
    fill!(
        r#"
        def held${index}(n: Nat, m: Nat) -> Nat => ${spelling};
        def turn${index}(k: Nat, m: Nat, x: Nat) -> Nat =>
            match k | 0 => x | j + 1 => turn${index}(j, m, held${index}(x * 5 + m, x)) end;
        def enter${index}(k: Nat, m: Nat, x: Nat) -> Nat =>
            match k | 0 => x | j + 1 => enter${index}(j, m, held${index}(x, m)) end;
        def leave${index}(k: Nat, m: Nat, x: Nat) -> Nat =>
            match k | 0 => x | j + 1 => leave${index}(j, m, x * 5 + m) end;
        def row${index}(n: Nat, m: Nat) -> Str =>
            let one = held${index}(n, m);
            let other = held${index}(m, n);
            let joined = match n < m | true => one | false => other end;
            let mixed = match n < m | true => one | false => m end;
            let pair: {Nat, Nat} = match n < m | true => (one, m) | false => (n, other) end;
            let closures: List((Nat) -> Nat) = [(x: Nat) => one * 5 + x, (x: Nat) => other - x];
            let called = match List/try_get(closures, n % 2) | some(f) => f(m) | none() => 0 end;
            Str/join([
                Nat/to_str(one),
                Nat/to_str(joined + 1),
                Nat/to_str(mixed + 1),
                Nat/to_str(pair.0 * 3 + pair.1),
                Nat/to_str(turn${index}(n % 4, m, one) + turn${index}(m % 4, n, other)),
                Nat/to_str(enter${index}(n % 4, m, n) + enter${index}(m % 4, n, m)),
                Nat/to_str(leave${index}(n % 4, m, one) + leave${index}(m % 4, n, other)),
                Nat/to_str(called),
            ], " ");
        "#,
        index,
        spelling
    )
}

/// What [`crossings`] prints for one pair.
fn expected(held: fn(&Natural, &Natural) -> Natural, n: &Natural, m: &Natural) -> String {
    let rounds = |x: &Natural| u32::try_from(&(x % number(4))).expect("below four");
    let raised = |x: &Natural, m: &Natural| x * number(5) + m;
    let turn =
        |k: u32, m: &Natural, x: &Natural| (0..k).fold(x.clone(), |x, _| held(&raised(&x, m), &x));
    let enter = |k: u32, m: &Natural, x: &Natural| (0..k).fold(x.clone(), |x, _| held(&x, m));
    let leave = |k: u32, m: &Natural, x: &Natural| (0..k).fold(x.clone(), |x, _| raised(&x, m));
    let (one, other) = (held(n, m), held(m, n));
    let below = n < m;
    let even = (n % number(2)).is_zero();
    [
        one.clone(),
        if below { &one } else { &other } + number(1),
        if below { &one } else { m } + number(1),
        if below {
            &one * number(3) + m
        } else {
            n * number(3) + &other
        },
        turn(rounds(n), m, &one) + turn(rounds(m), n, &other),
        enter(rounds(n), m, n) + enter(rounds(m), n, m),
        leave(rounds(n), m, &one) + leave(rounds(m), n, &other),
        if even {
            raised(&one, m)
        } else {
            other.monus(m)
        },
    ]
    .iter()
    .map(|value| format!("{value:?}"))
    .collect::<Vec<_>>()
    .join(" ")
}

/// For each loop and function named `name` the optimizer left, how many of its parameters are held at `carrier`.
fn held_at(module: &Module, decided: &Representation, name: &str, carrier: Repr) -> Vec<usize> {
    let loops = module
        .continuation_ids()
        .filter_map(|id| module.continuation(id))
        .map(|found| (found.debug_name.as_deref(), &found.params));
    let functions = module
        .function_ids()
        .filter_map(|id| module.function(id))
        .map(|found| (found.debug_name.as_deref(), &found.params));
    loops
        .chain(functions)
        .filter(|(found, _)| *found == Some(name))
        .map(|(_, params)| {
            params
                .iter()
                .filter(|param| decided.values[param] == Storage::Raw(carrier))
                .count()
        })
        .collect()
}

/// A result just below `2³⁰` answers what `curios-num` does wherever it crosses, and one just past it is held in no word. `turn`'s count is a word in every row, so its loop holds two words where the result is one and one where it is not.
#[test]
fn a_number_at_the_edge_of_a_word_crosses_every_edge_as_itself() {
    let functions = ROWS
        .iter()
        .enumerate()
        .map(|(index, (spelling, ..))| crossings(index, spelling))
        .collect::<String>();
    let columns = (0..ROWS.len())
        .map(|index| format!("row{index}(n, m)"))
        .collect::<Vec<_>>()
        .join(", ");
    let program = fill!(
        r#"
        use /std/{Str, Nat, List, Option, Io, print}
        ${functions}
        def nat(s: Str) -> Nat => Option/unwrap_or(Nat/try_of_str(s), 0);
        def row(pair: Str) -> Str =>
            let (ns, ms) = Option/unwrap_or(Str/split_once(pair, " "), (pair, "0"));
            let n = nat(ns);
            let m = nat(ms);
            Str/join([${columns}], "|");
        def entry() -> /std/Io({}) =>
            let standard_input = /std/Io/Reader/new(/std/Proc/stdin)!;
            let input = /std/Result/unwrap_or(/std/Io/Try/run(/std/Io/Reader/line(standard_input))!, /std/Option/none());
            match input
            | some(bytes) =>
                match Str/try_of_bytes(bytes)
                | success(s) => print(Str/join(List/map(Str/split(Str/trim(s), ";"), row), "\n"))
                | failure(_) => print("invalid utf-8")
                end
            | none() => print("no input")
            end;
        entry()
        "#,
        functions,
        columns
    );

    let module = cps_optm_module(&program);
    let decided = representation(&module);
    for (index, (spelling, _, is_word)) in ROWS.iter().enumerate() {
        let words = held_at(&module, &decided, &format!("/turn{index}"), Repr::Nat);
        assert!(!words.is_empty(), "the loop over {spelling} is left");
        assert!(
            words
                .iter()
                .all(|&count| count == if *is_word { 2 } else { 1 }),
            "{spelling}: {words:?} words"
        );
    }

    let edge = |bits: u32| number(1 << bits);
    let values = [
        number(0),
        number(1),
        number(7),
        edge(29) - number(1),
        edge(29),
        edge(30) - number(1),
        edge(30),
        edge(30) + number(1),
        edge(31) - number(1),
        edge(31),
        edge(32) - number(1),
        edge(32),
        edge(32) + number(1),
        number(u64::MAX),
        number(u64::MAX) + number(1),
        number(2).pow(130) + number(12345),
    ];
    let pairs = values
        .iter()
        .flat_map(|n| values.iter().map(move |m| (n, m)))
        .collect::<Vec<_>>();
    let line = pairs
        .iter()
        .map(|(n, m)| format!("{n:?} {m:?}"))
        .collect::<Vec<_>>()
        .join(";");
    let (system, io) = MockHost::builder().stdin_lines([line]).build();
    run_text(&program, system).expect("the crossings run");
    let output = String::from_utf8(io.output()).expect("the crossings print text");
    let lines = output.split('\n').collect::<Vec<_>>();
    assert_eq!(lines.len(), pairs.len(), "one line per pair");
    for ((n, m), line) in pairs.iter().zip(lines) {
        let answers = line.split('|').collect::<Vec<_>>();
        assert_eq!(answers.len(), ROWS.len(), "one answer per row");
        for ((spelling, held, _), got) in ROWS.iter().zip(answers) {
            assert_eq!(got, expected(*held, n, m), "{spelling} at {n:?} and {m:?}");
        }
    }
}

/// A length past `2³¹` is counted, compared, divided and read at as itself. The run is doubled from nothing, so it is a few dozen nodes over its last bytes, and only those last bytes are read: a read answers from the child that holds the position where that child is flat.
#[test]
fn a_length_past_the_sign_bit_crosses_every_edge_as_itself() {
    let source = r#"
        use /std/{Str, Nat, Byte, Bytes, List, Proc}
        def runs(k: Nat, b: Bytes) -> Bytes =>
            match k | 0 => b | j + 1 => runs(j, 0x[..b, ..b, 00, 00, 00, 00]) end;
        def at(b: Bytes, i: Nat) -> Str =>
            match Bytes/try_get(b, i) | some(x) => Nat/to_str(Byte/to_nat(x)) | none() => "none" end;
        def back(b: Bytes, i: Nat, fuel: Nat, seen: Str) -> Str =>
            match fuel | 0 => seen | f + 1 => back(b, i - 1, f, Str/concat(seen, at(b, i))) end;
        def row(b: Bytes, odd: Nat, fuel: Nat) -> Str =>
            let length = Bytes/length(b);
            let last = length - 1;
            let joined = match odd | 0 => length | _ => last end;
            let closures: List((Nat) -> Str) = [(d: Nat) => at(b, last - d), (d: Nat) => at(b, length - d)];
            let called = match List/try_get(closures, odd % 2) | some(f) => f(1) | none() => "no closure" end;
            let side = match last < 2147483648 | true => "below" | false => "past" end;
            Str/join([Nat/to_str(length), back(b, last, fuel, ""), at(b, joined), called, Nat/to_str(last / 3), Nat/to_str(last % 1000), side], " ");
        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let middle = 0x[..runs(n, 0x[]), 01, 02, 03, 04, 05, 06, 07, 08];
            let last = 0x[..runs(n + 1, 0x[]), 01, 02, 03];
            /std/print(Str/join([row(middle, n, 8), row(middle, n - 29, 8), row(last, n, 3), row(last, n - 29, 3)], "\n"));
        entry()
        "#;

    let module = cps_optm_module(source);
    let lengths = held_at(&module, &representation(&module), "/back", Repr::Length);
    assert!(
        lengths.iter().any(|&count| count > 0),
        "the position rides a length: {lengths:?}"
    );

    let compiled = compile(source).expect("the lengths compile");
    let (system, io) = MockHost::builder()
        .args(named(&vec!["argument"; 29]))
        .build();
    assert_eq!(compiled.run(system, ForeignBindings::empty()), Ok(0));
    assert_eq!(
        String::from_utf8(io.output()).expect("the lengths print text"),
        "2147483652 87654321 8 8 715827883 651 past\n\
         2147483652 87654321 none 7 715827883 651 past\n\
         4294967295 321 3 3 1431655764 294 past\n\
         4294967295 321 none 2 1431655764 294 past"
    );
}
