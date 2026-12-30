//! The grid of bounds proved from the facts in scope: omitted bounds the elaborator must fill with a proof both checkers recheck, and controls it must refuse.
//!
//! **A row is a bound and the facts it follows from.** A claim row states a proposition over its binders and asks for it twice: through `prove(@claim)`, whose bound is decided where the call is inserted, and through `prove()` pinned by the item's declared result, whose bound waits for the expectation and is decided when it is retried. A body row states a call whose own bound is omitted — `List/get(xs, i)` — or a contradiction arm, `match prove(@False) end`, and is asked once.
//!
//! **Every row compiles, and every control is refused for its bound and nothing else** — a control refused for a misspelling would pass as refused, so the refusal must name what nothing discharged. A control states what the procedure's fragment leaves out. Why the procedure is what it is is `documentation/design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md`, and its contract is `curios-elab`'s `entailment` documentation.

use {
    crate::test_support::*,
    curios_common::{Authored, DEFECT_LINE, Source, fill},
    curios_core::{Build, DEFAULT_BUDGET, Global, Intrinsic, Item, Term},
    curios_pipeline::{Judging, read_core_text, test_support::*},
    curios_surface::{Entrypoint, SYNTAX, embed},
};

/// The imports every program opens with.
const HEADER: &str = "use /std/{Nat, Int, Bool, Byte, Bytes, Char, List, Option, Str, Eq, Io, prove} use /std/Bool/{True, False, Holds}";

/// Where `report` says that its bound fails, or that the search finds it failing: that line, and the values listed beneath it.
fn values_told(report: &str) -> String {
    let mut lines = report
        .lines()
        .skip_while(|line| !line.contains("it fails at") && !line.contains("it failing at"));
    let said = lines.next().unwrap_or_default();
    let values = lines.take_while(|line| line.starts_with("│    "));

    std::iter::once(said)
        .chain(values)
        .collect::<Vec<_>>()
        .join("\n")
}

/// What a row asks the procedure for.
enum Ask {
    /// A proposition, asked at insertion and at retry.
    Claim(&'static str),
    /// A body checked against a result type, whose omitted bounds are the ask.
    Body {
        result: &'static str,
        body: &'static str,
    },
}

/// One row: the binders its facts are stated under, and what it asks.
struct Row {
    binders: &'static str,
    ask: Ask,
}

const fn claim(binders: &'static str, claim: &'static str) -> Row {
    Row {
        binders,
        ask: Ask::Claim(claim),
    }
}

const fn body(binders: &'static str, result: &'static str, body: &'static str) -> Row {
    Row {
        binders,
        ask: Ask::Body { result, body },
    }
}

const ROWS: &[Row] = &[
    // A decision a fact in scope states outright, which is the proof whatever the decision is: an opaque `Bool`, a call the view reads nothing in, and a proof field one level down.
    claim("b: Bool, p: Holds(b)", "Holds(b)"),
    claim("f: (Nat) -> Bool, n: Nat, p: Holds(f(n))", "Holds(f(n))"),
    claim("v: {flag: Bool, ok: Holds(flag)}", "Holds(v.flag)"),
    // The same for a proposition the search reads nothing in: an equation, which is no decision, and `Str/Valid`, a decision over a scan of bytes.
    claim("a: Nat, b: Nat, p: Eq()(a, b)", "Eq()(a, b)"),
    claim("b: Bytes, v: Str/Valid(b)", "Str/Valid(b)"),
    // A conjunct a fact states is a statement of its own, at any type: of a hypothesis, of a field and of a guard's true arm, at `Str` and at a type with an `Eql` witness as at `Nat`; a conjunct the view reads nothing in; and one of a `Bool` function's call whose body is the conjunction, which its heads open to.
    claim("b: Bool, c: Bool, p: Holds(b && c)", "Holds(c)"),
    claim(
        "a: {Str, Str}, b: {Str, Str}, h: Holds(a.0 == b.0 && a.1 == b.1)",
        "Eq()(a.1, b.1)",
    ),
    claim(
        "a: {Str, Str}, b: {Str, Str}, w: {n: Nat, ok: Holds(a.0 == b.0 && a.1 == b.1)}",
        "Eq()(a.0, b.0)",
    ),
    body(
        "a: {Str, Str}, b: {Str, Str}",
        "{}",
        "match a.0 == b.0 && a.1 == b.1 | true => let _: Eq()(a.1, b.1) = prove(); () | false => () end",
    ),
    claim(
        "@A: Type, use /std/ops/Eql(A), use /std/ops/Eql/Lawful(A), a: {A, A, A}, b: {A, A, A}, h: Holds(a.0 == b.0 && a.1 == b.1 && a.2 == b.2)",
        "Eq()(a.1, b.1)",
    ),
    claim(
        "y: Int, n: Nat, p: Holds(/std/time/Date/is_leap(y) && n < 3)",
        "Holds(/std/time/Date/is_leap(y))",
    ),
    claim(
        "f: /std/Flt, p: Holds(/std/Flt/is_subnormal(f))",
        "Holds(Bool/not(/std/Flt/is_zero(f)))",
    ),
    // The same of a conjunction only a reduct is: of a hypothesis, in the arm that decides the match it is stated by, and of a guard whose match one assumed before it decides, at `Str` and at `Nat`, where the bound is one the conjunct gives.
    body(
        "n: Nat, b: Bool, c: Bool, p: Holds(match n | 0 => b && c | _ => false end)",
        "{}",
        "match n | 0 => let _: Holds(c) = prove(); () | _ => () end",
    ),
    body(
        "n: Nat, a: Str, b: Str, c: Str, d: Str, p: Holds(match n | 0 => a == b && c == d | _ => false end)",
        "{}",
        "match n | 0 => let _: Holds(c == d) = prove(); () | _ => () end",
    ),
    body(
        "n: Nat, a: Str, b: Str, c: Str, d: Str",
        "{}",
        "let said: Bool = match n < 5 | true => a == b && c == d | false => false end; match n < 5 | true => match said | true => let _: Holds(c == d) = prove(); () | false => () end | false => () end",
    ),
    body(
        "n: Nat, m: Nat",
        "{}",
        "let said: Bool = match n < 5 | true => 3 < m && m < 9 | false => false end; match n < 5 | true => match said | true => let _: Holds(2 < m) = prove(); () | false => () end | false => () end",
    ),
    // An equation at a type that decides its equality, proved as the decision is and crossed by the laws of that equality: one reduction decides, one the facts' arithmetic proves at each carrier it reads, one an equation read the other way round gives as its two bounds, and one a fact states decided at a carrier whose equality is derived.
    claim("", "Eq()(List/length([1, 2, 3]), 3)"),
    claim(
        "a: Nat, b: Nat, p: Holds(a <= b), q: Holds(b <= a)",
        "Eq()(a, b)",
    ),
    claim(
        "a: Int, b: Int, p: Holds(a <= b), q: Holds(b <= a)",
        "Eq()(a, b)",
    ),
    claim("a: Nat, b: Nat, p: Eq()(b, a)", "Eq()(a, b)"),
    claim(
        "o: Option(Nat), p: Holds(o == Option/none())",
        "Eq()(o, Option/none())",
    ),
    // By an equation the scope holds, at a type that decides nothing, turned round, and under a function.
    claim("T: Type, a: T, b: T, p: Eq()(b, a)", "Eq()(a, b)"),
    claim(
        "f: (Nat) -> Nat, r: Nat, s: Nat, e: Eq()(r, s), p: Holds(f(r) < 10)",
        "Holds(f(s) < 10)",
    ),
    // The same through a call: a bound the callee demands is the one the caller was handed.
    body(
        "f: (Nat) -> Bool, n: Nat, p: Holds(f(n)), needs: (m: Nat, @_: Holds(f(m))) -> Nat",
        "Nat",
        "needs(n)",
    ),
    // An equation of a term with itself, as written, at types that decide no equality: types, functions, a parameter's values, actions and floats; and one a call asks for.
    claim("T: Type", "Eq()(T, T)"),
    claim("f: (Nat) -> Nat", "Eq()(f, f)"),
    claim("T: Type, a: T", "Eq()(a, a)"),
    claim("a: Io({})", "Eq()(a, a)"),
    claim("x: /std/Flt", "Eq()(x, x)"),
    body(
        "T: Type, needs: (S: Type, @_: Eq()(S, T)) -> Nat",
        "Nat",
        "needs(T)",
    ),
    // One whose sides are one as they reduce: a field of a literal, a function applied, and a function beside its expansion.
    claim("T: Type, a: T, b: T", "Eq()((a, b).0, a)"),
    claim("T: Type, a: T", "Eq()(((x: T) => x)(a), a)"),
    claim("f: (Nat) -> Nat", "Eq()(f, (n: Nat) => f(n))"),
    claim(
        "s: Str",
        "Eq()(((t: Str) => Str/concat(t, t))(s), Str/concat(s, s))",
    ),
    // A conjunction of bounds, proved conjunct by conjunct and joined, at any nesting: a time of day's fields from a count of seconds below a day's.
    claim("x: Nat, p: Holds(x < 10)", "Holds(x < 11 && x < 12)"),
    body(
        "s: Nat, p: Holds(s < 86400)",
        "Holds(s / 3600 <= 23 && s % 3600 / 60 <= 59 && s % 60 <= 60)",
        "let _ = Nat/DivMod/of(s, 3600); let _ = Nat/DivMod/of(s % 3600, 60); let _ = Nat/DivMod/of(s, 60); prove()",
    ),
    // A disjunction of bounds, refuted whole: either side, three sides as `||` nests them, an equation among them, and one inside a conjunction — a code point past the controls, from the block it lies in.
    claim("x: Nat, p: Holds(x < 10)", "Holds(x < 11 || x < 5)"),
    claim("x: Nat, p: Holds(x < 10)", "Holds(x < 5 || x < 11)"),
    claim(
        "x: Nat, p: Holds(1 <= x)",
        "Holds(x == 1 || x == 2 || 3 <= x)",
    ),
    claim(
        "c: Nat, p: Holds(0x2400 <= c && c < 0x2440)",
        "Holds(0x20 <= c && (c < 0x7F || 0x9F < c))",
    ),
    // A side written out as a match: a disjunction, which `||` is, inside one of its own kind, on either side of the operator, and the negation `Bool/not` unfolds to, first and last.
    claim(
        "x: Nat, p: Holds(1 <= x)",
        "Holds(match x == 1 | true => true | false => match x == 2 | true => true | false => 3 <= x end end)",
    ),
    claim(
        "x: Nat, p: Holds(1 <= x)",
        "Holds(x == 1 || (match x == 2 | true => true | false => 3 <= x end))",
    ),
    claim(
        "x: Nat, p: Holds(1 <= x)",
        "Holds((match x == 1 | true => true | false => x == 2 end) || 3 <= x)",
    ),
    claim(
        "x: Nat, p: Holds(x < 10)",
        "Holds((match x < 12 | true => false | false => true end) || x < 11)",
    ),
    claim(
        "x: Nat, p: Holds(x < 10)",
        "Holds(x < 5 || (match 11 <= x | true => false | false => true end))",
    ),
    // One of several that holds, each of which proves the bound: two of them and four, a range among them, a field's, where a conjunction fails, one of them a disequality, which is a split of its case alone, two such facts that the bound turns on together, and one that names a value whose own field is what bounds it.
    claim("b: Nat, p: Holds(b == 3 || 7 < b)", "Holds(0 < b)"),
    claim(
        "b: Nat, p: Holds(b == 3 || b == 5 || b == 7 || b == 9)",
        "Holds(b < 10)",
    ),
    claim(
        "c: Nat, p: Holds(c < 0xD800 || 0xE000 <= c && c <= 0x10FFFF)",
        "Holds(c <= 0x10FFFF)",
    ),
    claim("v: {n: Nat, ok: Holds(n < 3 || n == 8)}", "Holds(v.n <= 8)"),
    claim(
        "x: Nat, p: Holds(Bool/not(3 <= x && x <= 9)), q: Holds(x <= 9)",
        "Holds(x < 3)",
    ),
    claim(
        "x: Nat, y: Nat, p: Holds(x < 3 || x != y), q: Holds(x <= y), r: Holds(3 <= y)",
        "Holds(x < y)",
    ),
    claim(
        "a: Nat, b: Nat, p: Holds(a == 1 || a == 2), q: Holds(b == 3 || b == 4)",
        "Holds(a + b <= 6)",
    ),
    claim(
        "x: Nat, r: {at: {number: Nat, ok: Holds(number < 10)}}, p: Holds(x <= r.at.number || x == 3)",
        "Holds(x < 10)",
    ),
    // One whose value states one of two things by a field of its own, one that names a value a condition chooses, one a side of which is a conjunction that holds by its negation failing, and that same conjunction where a guard's false arm states it.
    claim(
        "x: Nat, r: {at: {number: Nat, ok: Holds(number < 3 || number == 8)}}, p: Holds(x <= r.at.number || x == 3)",
        "Holds(x <= 8)",
    ),
    claim(
        "a: Nat, b: Nat, x: Nat, p: Holds(x <= Nat/min(a, b) || x == 0)",
        "Holds(x <= a)",
    ),
    claim(
        "i: Nat, n: Nat, p: Holds(Bool/not(0 < n && Bool/not(3 <= i && i <= 9))), q: Holds(0 < n)",
        "Holds(i <= 9)",
    ),
    body(
        "a: Nat, b: Nat",
        "{}",
        "match Bool/not(a < 5 && b < 5) | true => () | false => let _: Holds(a + b < 9) = prove(); () end",
    ),
    // A product of two unknowns, one of them one of several: of two, and of three, where the sign of the third side's is that side's to give.
    claim(
        "x: Nat, y: Nat, p: Holds(x == 1 || x == 3), q: Holds(y <= 5)",
        "Holds(x * y <= 15)",
    ),
    claim(
        "x: Int, y: Int, p: Holds(x == +1 || x == +2 || x == +3), q: Holds(y <= +5)",
        "Holds(x * y <= +15)",
    ),
    // A guard's, in its true arm, and a range check's in its false one.
    body(
        "b: Nat",
        "{}",
        "match b == 9600 || b == 115200 | true => let _: Holds(0 < b) = prove(); () | false => () end",
    ),
    body(
        "n: Nat, q: Holds(n <= 10)",
        "Nat",
        "match Nat/in_range(n, 3, 20) | true => 0 | false => let _: Holds(n < 3) = prove(); 0 end",
    ),
    // Two fields tested by one guard and one of them settled by an arm inside it: tested as written and by a call, the arm a number and a comparison, three fields, and a choice that failed.
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "match r.a < 3 && r.b < 3 | true => () | false => match r.a | 0 => let _: Holds(3 <= r.b) = prove(); () | _ + 1 => () end end",
    ),
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "let small(q: {a: Nat, b: Nat, c: Nat}) -> Bool => q.a < 3 && q.b < 3; match small(r) | true => () | false => match r.a | 0 => let _: Holds(3 <= r.b) = prove(); () | _ + 1 => () end end",
    ),
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "let small(q: {a: Nat, b: Nat, c: Nat}) -> Bool => q.a < 3 && q.b < 3; match small(r) | true => () | false => match r.a < 3 | true => let _: Holds(3 <= r.b) = prove(); () | false => () end end",
    ),
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "match r.a < 3 && r.b < 3 && r.c < 3 | true => () | false => match r.a | 0 => match r.b | 0 => let _: Holds(3 <= r.c) = prove(); () | _ + 1 => () end | _ + 1 => () end end",
    ),
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "match r.a < 3 || r.b < 3 | true => () | false => match r.a | 5 => let _: Holds(3 <= r.b) = prove(); () | _ => () end end",
    ),
    // A guard that states two propositions, neither of them a comparison, by a call that is matched around it.
    body(
        "g: (Nat) -> Option(Nat), p: (Nat) -> Bool, q: (Nat) -> Bool, y: Nat",
        "{}",
        "let both(o: Option(Nat)) -> Bool => match o | some(n) => p(n) && q(n) | none() => false end; match g(y) | some(x) => match both(g(y)) | true => let _: Holds(q(x)) = prove(); () | false => () end | none() => () end",
    ),
    // `Bool/not` of an order, read as the order true exactly where it fails: a hypothesis, the goal, a side of a disjunction, a guard in either arm, at `Int`, and negated twice.
    claim("x: Nat, p: Holds(Bool/not(10 <= x))", "Holds(x < 11)"),
    claim("x: Nat, p: Holds(x < 10)", "Holds(Bool/not(11 <= x))"),
    // The goal so negated where a literal stands beside what an operation defines, a truncated difference and a magnitude, each after the same claim written as the order.
    claim(
        "x: Nat, y: Nat, z: Nat, p: Holds(x + 2 < y)",
        "Holds((x - z) + 2 < y)",
    ),
    claim(
        "x: Nat, y: Nat, z: Nat, p: Holds(x + 2 < y)",
        "Holds(Bool/not(y <= (x - z) + 2))",
    ),
    claim(
        "i: Int, y: Nat, p: Holds(+0 <= i), q: Holds(i + +2 < Int/of_nat(y))",
        "Holds(Int/abs(i) + 2 < y)",
    ),
    claim(
        "i: Int, y: Nat, p: Holds(+0 <= i), q: Holds(i + +2 < Int/of_nat(y))",
        "Holds(Bool/not(y <= Int/abs(i) + 2))",
    ),
    claim(
        "x: Nat, p: Holds(x < 10)",
        "Holds(Bool/not(x < 12) || x < 11)",
    ),
    body(
        "x: Nat",
        "{}",
        "match Bool/not(x < 5) | true => let _: Holds(4 < x) = prove(); () | false => let _: Holds(x < 6) = prove(); () end",
    ),
    body(
        "x: Nat",
        "{}",
        "match Bool/not(x <= 5) | true => let _: Holds(5 <= x) = prove(); () | false => let _: Holds(x < 6) = prove(); () end",
    ),
    claim("i: Int, p: Holds(Bool/not(i < +0))", "Holds(+0 < i + +1)"),
    // A disjunction that fails, whose sides each fail: a guard's on either side of what the view does not read, of three sides with an equality among them, spelled as a match, and negated; and a hypothesis's.
    body(
        "y: Nat, h: (Nat) -> Bool",
        "{}",
        "match 9 < y || h(0) | true => () | false => let _: Holds(y <= 9) = prove(); () end",
    ),
    body(
        "y: Nat, h: (Nat) -> Bool",
        "{}",
        "match h(0) || 9 < y | true => () | false => let _: Holds(y <= 9) = prove(); () end",
    ),
    body(
        "x: Nat",
        "{}",
        "match x == 0 || 10 < x || x == 5 | true => () | false => let _: Holds(0 < x && x <= 10) = prove(); () end",
    ),
    body(
        "x: Nat",
        "{}",
        "match (match x < 3 | true => true | false => 7 < x end) | true => () | false => let _: Holds(3 <= x && x <= 7) = prove(); () end",
    ),
    body(
        "x: Nat",
        "{}",
        "match Bool/not(x < 3 || 7 < x) | true => let _: Holds(3 <= x && x <= 7) = prove(); () | false => () end",
    ),
    claim(
        "x: Nat, p: Holds(Bool/not(x < 3 || 7 < x))",
        "Holds(3 <= x && x <= 7)",
    ),
    // A negation spelled by another function, whose arms open to `Bool/not`'s: as a hypothesis, in a conjunction, as the goal and as a guard, in each of its arms.
    claim(
        "a: Nat, b: Nat, h: Holds(Bool/xor(a == b, true)), p: Holds(a <= b)",
        "Holds(a < b)",
    ),
    claim(
        "a: Nat, b: Nat, h: Holds(Bool/xor(a == b, true) && a <= b)",
        "Holds(a < b)",
    ),
    claim(
        "a: Nat, b: Nat, p: Holds(a < b)",
        "Holds(Bool/xor(a == b, true))",
    ),
    body(
        "a: Nat, b: Nat, p: Holds(a <= b)",
        "{}",
        "match Bool/xor(a == b, true) | true => let _: Holds(a < b) = prove(); () | false => () end",
    ),
    body(
        "a: Nat, b: Nat",
        "{}",
        "match Bool/xor(a == b, true) | true => () | false => let _: Holds(a <= b) = prove(); () end",
    ),
    claim(
        "x: Nat, p: Holds(Bool/not(Bool/not(x < 10)))",
        "Holds(x < 11)",
    ),
    // A strict bound composed with a loose one, from hypotheses and from a guard.
    body(
        "xs: List(Nat), i: Nat, m: Nat, p: Holds(i < m), q: Holds(m <= List/length(xs))",
        "Nat",
        "List/get(xs, i)",
    ),
    body(
        "xs: List(Nat), i: Nat, m: Nat, q: Holds(m <= List/length(xs))",
        "Nat",
        "match i < m | true => List/get(xs, i) | false => 0 end",
    ),
    claim(
        "i: Nat, m: Nat, n: Nat, p: Holds(i < m), q: Holds(m <= n)",
        "Holds(i < n)",
    ),
    claim(
        "i: Int, m: Int, n: Int, p: Holds(i < m), q: Holds(m <= n)",
        "Holds(i < n)",
    ),
    // A slack the direct form closes with a literal fact.
    claim("i: Nat, n: Nat, p: Holds(i < n)", "Holds(i <= n)"),
    claim("i: Int, n: Int, p: Holds(i < n)", "Holds(i <= n)"),
    claim(
        "a: Nat, b: Nat, c: Nat, p: Holds(a <= b), q: Holds(b <= c)",
        "Holds(a <= c + 5)",
    ),
    // A fact scaled by a literal: two hex digits make a byte.
    claim(
        "a: Nat, b: Nat, p: Holds(a < 16), q: Holds(b < 16)",
        "Holds(a * 16 + b < 256)",
    ),
    claim(
        "a: Int, b: Int, p: Holds(a < +16), q: Holds(b < +16)",
        "Holds(a * +16 + b < +256)",
    ),
    // A proof field one level down.
    claim("v: {x: Nat, ok: Holds(x < 10)}", "Holds(v.x < 20)"),
    // An equation a hypothesis holds.
    body(
        "xs: List(Nat), n: Nat, e: Eq()(List/length(xs), n), i: Nat, p: Holds(i < n)",
        "Nat",
        "List/get(xs, i)",
    ),
    // A proof field of a value a local's name stands for, of one a hypothesis is read out of, and of one a field names, two and three levels down.
    claim(
        "o: {inner: {a: Nat, b: Nat, ok: Holds(a == b)}}",
        "Eq()(o.inner.a, o.inner.b)",
    ),
    body(
        "s: {name: Str, port: {number: Nat, ok: Holds(number < 10)}}",
        "{}",
        "let p = s.port.number; let _: Holds(p < 10) = prove(); ()",
    ),
    body(
        "find: (m: Nat) -> Nat/Below(m), n: Nat",
        "{}",
        "let k = find(n).number; let _: Holds(k < n) = prove(); ()",
    ),
    claim(
        "x: Nat, r: {at: {number: Nat, ok: Holds(number < 10)}}, p: Holds(x <= r.at.number)",
        "Holds(x < 10)",
    ),
    claim(
        "p: {size: {number: Nat, ok: Holds(number < 100)}, at: Nat, ok: Holds(at < size.number)}",
        "Holds(p.at < 100)",
    ),
    claim(
        "x: {k: {i: {number: Nat, ok: Holds(number < 100)}, m: Nat, ok: Holds(m < i.number)}, o: Nat, ok: Holds(o < k.m)}",
        "Holds(x.o < 100)",
    ),
    // A local definition, unfolded.
    body(
        "i: Nat, n: Nat, p: Holds(i < n)",
        "{}",
        "let k = n + 2; let _: Holds(i + 1 < k) = prove(); ()",
    ),
    // A local definition bound to a call, `Str`'s `occurrence`: the facts over it are written over its name, where the call's reduct would carry the body it unfolds to, whose arms elaborate only where they were written.
    body(
        "s: Str, at: Str/At(s), @here: Holds(at.offset < Bytes/length(s.bytes)), again: (p: Str/At(s)) -> Option({start: Str/At(s), ordered: Holds(p.offset <= start.offset)})",
        "Option({start: Str/At(s), ordered: Holds(at.offset <= start.offset)})",
        "let onward = Str/At/skip(s, at); match again(onward.past) | some(found) => Option/some((start = found.start, ordered = prove())) | none() => Option/none() end",
    ),
    // A local definition bound to the item's own recursive call, which reduction reads as the slot the member is known by while it is checked: the bound waits on that slot alone, and is proved over the definition's name.
    body(
        "k: Nat",
        "{at: Nat, below: Holds(at <= k)}",
        "match k | 0 => (at = 0, below = True/qed()) | j + 1 => let back = row(j); (at = back.at, below = prove()) end",
    ),
    // A guard's false arm, and a variable refined to a successor.
    body(
        "n: Int",
        "{}",
        "match n >= +0 | true => () | false => let _: Holds(+0 <= +0 - n) = prove(); () end",
    ),
    body(
        "k: Nat, n: Nat, p: Holds(k <= n)",
        "{}",
        "match k | 0 => () | j + 1 => let _: Holds(j < n) = prove(); () end",
    ),
    // A zero check, whose failing is the bound: a natural is at least zero, so an `==` guard's false arm, a `!=` guard's true one, a `Bool/not` of one and the default arm of a match with no head each answer `0 < count`, with the check on either side and over a length.
    body(
        "total: Nat, count: Nat",
        "Nat",
        "match count == 0 | true => 0 | false => total / count end",
    ),
    body(
        "total: Nat, count: Nat",
        "Nat",
        "match 0 == count | true => 0 | false => total / count end",
    ),
    body(
        "total: Nat, count: Nat",
        "Nat",
        "match count != 0 | true => total / count | false => 0 end",
    ),
    body(
        "total: Nat, count: Nat",
        "Nat",
        "match Bool/not(count == 0) | true => total / count | false => 0 end",
    ),
    body(
        "total: Nat, count: Nat",
        "Nat",
        "match | count == 0 => 0 | _ => total / count end",
    ),
    body(
        "total: Nat, xs: List(Nat)",
        "Nat",
        "match List/length(xs) == 0 | true => 0 | false => total / List/length(xs) end",
    ),
    // The same stated by a hypothesis, in either spelling: the fact states the bound outright.
    body("total: Nat, n: Nat, p: Holds(n != 0)", "Nat", "total / n"),
    body(
        "total: Nat, n: Nat, p: Holds(Bool/not(n == 0))",
        "Nat",
        "total / n",
    ),
    // A bound that follows from a zero check and is not it: the disequality is read as the strict bound `0 <= n` makes of it — from a hypothesis in either spelling, from a guard's false arm, and from a proof field one level down.
    body(
        "total: Nat, n: Nat, m: Nat, p: Holds(n != 0)",
        "Nat",
        "total / (n + m)",
    ),
    body(
        "total: Nat, n: Nat, m: Nat, p: Holds(Bool/not(n == 0))",
        "Nat",
        "total / (n + m)",
    ),
    body(
        "total: Nat, n: Nat, m: Nat",
        "Nat",
        "match n == 0 | true => 0 | false => total / (n + m) end",
    ),
    body(
        "total: Nat, n: Nat, m: Nat",
        "Nat",
        "match Bool/not(n == 0) | true => total / (n + m) | false => 0 end",
    ),
    body(
        "total: Nat, m: Nat, v: {n: Nat, ok: Holds(n != 0)}",
        "Nat",
        "total / (v.n + m)",
    ),
    // A `!=` guard's false arm is the equation, through `!=` and through `Bool/not` of an `==`'s true arm.
    body(
        "xs: List(Nat), i: Nat, n: Nat, p: Holds(i < n)",
        "Nat",
        "match List/length(xs) != n | true => 0 | false => List/get(xs, i) end",
    ),
    body(
        "xs: List(Nat), i: Nat, n: Nat, p: Holds(i < n)",
        "Nat",
        "match Bool/not(List/length(xs) == n) | true => 0 | false => List/get(xs, i) end",
    ),
    // A disequality neither side bounds, split on the order of its sides: a hypothesis at `Nat` and at `Int`, a guard's false arm under a bound a hypothesis holds, and the same past a ladder of equalities over another variable.
    claim(
        "i: Nat, n: Nat, p: Holds(i <= n), q: Holds(i != n)",
        "Holds(i < n)",
    ),
    claim(
        "i: Int, n: Int, p: Holds(i <= n), q: Holds(i != n)",
        "Holds(i < n)",
    ),
    body(
        "xs: List(Nat), i: Nat, within: Holds(i <= List/length(xs))",
        "Nat",
        "match i == List/length(xs) | true => 0 | false => List/get(xs, i) end",
    ),
    body(
        "xs: List(Nat), i: Nat, c: Nat, within: Holds(i <= List/length(xs))",
        "Nat",
        "match | c == 32 => 0 | c == 10 => 0 | c == 9 => 0 | c == 13 => 0 | i == List/length(xs) => 0 | _ => List/get(xs, i) end",
    ),
    // A natural's bound read at `Int`.
    claim(
        "m: Nat, n: Nat, i: Int, p: Holds(m < n), q: Holds(i <= Int/of_nat(m))",
        "Holds(i < Int/of_nat(n))",
    ),
    // A conjunction and a disjunction written out as the match each is, and a negation as the one `Bool/not` unfolds to, as the goal, as a hypothesis and as a guard, in both of a negation's arms; one a function opens to; a conjunct of one at `Str`; and a disjunction whose first side the scope refutes, read as its arm.
    claim(
        "i: Nat, n: Nat, m: Nat, p: Holds(i < n), q: Holds(n < m)",
        "Holds(match i < n | true => n < m | false => false end)",
    ),
    claim(
        "n: Nat, m: Nat",
        "Holds(match n <= m | true => true | false => m <= n end)",
    ),
    claim(
        "n: Nat, m: Nat, p: Holds(n < m)",
        "Holds(match m <= n | true => false | false => true end)",
    ),
    claim(
        "n: Nat, m: Nat, p: Holds(match m <= n | true => false | false => true end)",
        "Holds(n < m)",
    ),
    claim(
        "a: Str, b: Str, c: Str, d: Str, p: Holds(match a == b | true => c == d | false => false end)",
        "Holds(c == d)",
    ),
    body(
        "n: Nat, m: Nat",
        "{}",
        "let above: Bool = match m <= n | true => false | false => true end; match above | true => let _: Holds(n < m) = prove(); () | false => let _: Holds(m <= n) = prove(); () end",
    ),
    body(
        "n: Nat, m: Nat",
        "{}",
        "match (match m <= n | true => false | false => true end) | true => let _: Holds(n < m) = prove(); () | false => let _: Holds(m <= n) = prove(); () end",
    ),
    body(
        "i: Nat, n: Nat, m: Nat, p: Holds(i < n), q: Holds(n < m)",
        "{}",
        "let both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end; let _: Holds(both(i < n, n < m)) = prove(); ()",
    ),
    body(
        "c: Bool, n: Nat, p: Holds(n < 3)",
        "{}",
        "match c | true => () | false => let _: Holds(match c | true => true | false => n < 4 end) = prove(); () end",
    ),
    // A conjunction in a hypothesis, through a function unfolding to one and through `&&`.
    claim(
        "c: Char, h: Holds(Char/is_ascii_upper(c))",
        "Holds(c.code < 0x5B)",
    ),
    claim("x: Nat, h: Holds(x >= 3 && x <= 9)", "Holds(x <= 9)"),
    // A range check's guard, and a guard on a function unfolding to one: `Char/to_ascii_lower`'s bound.
    body(
        "n: Nat",
        "{}",
        "match Nat/in_range(n, 0, 0x7F) | true => let _: Holds(n < 0x80) = prove(); () | false => () end",
    ),
    body(
        "c: Char",
        "{}",
        "match Char/is_ascii_upper(c) | true => let _: Holds(c.code + 0x20 < 0xD800) = prove(); () | false => () end",
    ),
    // A range check's guard over a call and over a local definition: its bounds are proved over the operands the arm's key spells, which both checkers hold, where their reducts — the intrinsic a call unfolds to, the value a definition stands for — are a spelling one of them misses.
    body(
        "c: Byte",
        "{}",
        "match Nat/in_range(Byte/to_nat(c), 0xF0, 0xF4) | true => let _: Holds(0xF0 <= Byte/to_nat(c)) = prove(); () | false => () end",
    ),
    body(
        "m: Nat",
        "{}",
        "let n = m + 0; match Nat/in_range(n, 0xF0, 0xF4) | true => let _: Holds(0xF0 <= m) = prove(); () | false => () end",
    ),
    // A conjunction's guard in its true arm, as each of its conjuncts: two comparisons, the bounds a point inside a box needs, and a comparison beside a range check, nested.
    body(
        "x: Nat, y: Nat, w: Nat, h: Nat",
        "{}",
        "match x < w && y < h | true => let _: Holds(x < w) = prove(); let _: Holds(y + 1 <= h) = prove(); () | false => () end",
    ),
    body(
        "a: Nat, b: Nat, n: Nat",
        "{}",
        "match a < b && (Nat/in_range(n, 2, 9) && b <= n) | true => let _: Holds(a + 1 <= n) = prove(); let _: Holds(n < 10) = prove(); () | false => () end",
    ),
    // A guard respelled: the goal commutes the guard's sum, which is another term to conversion, so the guard is a fact the search sums.
    body(
        "a: Nat, b: Nat",
        "{}",
        "match a + b < 10 | true => let _: Holds(b + a < 10) = prove(); () | false => () end",
    ),
    // An `==` guard's true arm, as the equation it gives.
    body(
        "x: Nat, y: Nat, p: Holds(y < 5)",
        "{}",
        "match x == y | true => let _: Holds(x < 5) = prove(); () | false => () end",
    ),
    // A goal that needs the negated goal scaled: the refuting form.
    claim("a: Nat, b: Nat, p: Holds(a * 2 <= b * 2)", "Holds(a <= b)"),
    claim("x: Nat, p: Holds(x * 3 <= 10)", "Holds(x <= 3)"),
    claim("x: Int, p: Holds(x * +3 <= +10)", "Holds(x <= +3)"),
    // `prove` pinned by a later argument: its bound waits for the proposition, and is proved from the scope's facts when it is known.
    body(
        "i: Nat, m: Nat, n: Nat, p: Holds(i < m), q: Holds(m <= n)",
        "Nat",
        "let f(r: Holds(i < n)) -> Nat => 0; let x = prove(); f(x)",
    ),
    // Contradiction arms: facts that refute each other, from hypotheses and from a guard.
    body(
        "n: Nat, p: Holds(0x80 <= n), q: Holds(n <= 0x7F)",
        "Nat",
        "match prove(@False) end",
    ),
    body(
        "n: Nat, q: Holds(n <= 10)",
        "Nat",
        "match n > 20 | true => match prove(@False) end | false => 0 end",
    ),
    body(
        "n: Int, q: Holds(n <= +10)",
        "Int",
        "match n > +20 | true => match prove(@False) end | false => +0 end",
    ),
    // A ladder's default under every condition that failed, as the nested matches it lowers to state them: trichotomy leaves it no case.
    body(
        "a: Nat, b: Nat",
        "Nat",
        "match | a < b => 1 | b < a => 2 | a == b => 3 | _ => match prove(@False) end end",
    ),
    // A range check from zero over a local definition, `Str`'s shape: the check folds to its upper bound, which is still proved over the check the arm recorded.
    body(
        "c: Byte, q: Holds(Nat/in_range(Byte/to_nat(c), 0x80, 0xBF))",
        "Nat",
        "let n = Byte/to_nat(c); match Nat/in_range(n, 0, 0x7F) | true => match prove(@False) end | false => 0 end",
    ),
    // A hypothesis the arm's guard reduces to an empty proposition refutes the scope by itself, for a contradiction and for a bound alike.
    body(
        "n: Nat, q: Holds(Nat/in_range(n, 0x80, 0xBF))",
        "Nat",
        "match n <= 0x7F | true => match prove(@False) end | false => 0 end",
    ),
    body(
        "n: Nat, p: Holds(0x80 <= n)",
        "{}",
        "match n <= 0x7F | true => let _: Holds(n < 3) = prove(); () | false => () end",
    ),
    body(
        "n: Int, p: Holds(+0x80 <= n)",
        "Int",
        "match n <= +0x7F | true => match prove(@False) end | false => +0 end",
    ),
    // Facts that refute each other prove a claim the search reads nothing in: a truth value, from a guard and from hypotheses; a negation; a conjunction, whichever half is no number's; and an equation, at a type with an `==`, at `Bool` and at one with none.
    body(
        "a: Nat, b: Nat, c: Bool, h: Holds(a < b)",
        "{}",
        "match b <= a | true => let _: Holds(c) = prove(); () | false => () end",
    ),
    claim(
        "a: Nat, b: Nat, c: Bool, p: Holds(a < b), q: Holds(b <= a)",
        "Holds(c)",
    ),
    claim(
        "a: Nat, b: Nat, c: Bool, p: Holds(a < b), q: Holds(b <= a)",
        "Holds(Bool/not(true && c))",
    ),
    claim(
        "a: Nat, b: Nat, c: Bool, p: Holds(a < b), q: Holds(b <= a)",
        "Holds(a < 3 && c)",
    ),
    claim(
        "a: Nat, b: Nat, x: Option(Nat), p: Holds(a < b), q: Holds(b <= a)",
        "Eq()(x, Option/none())",
    ),
    claim(
        "a: Nat, b: Nat, c: Bool, d: Bool, p: Holds(a < b), q: Holds(b <= a)",
        "Eq()(c, d)",
    ),
    claim(
        "a: Nat, b: Nat, f: (Nat) -> Nat, g: (Nat) -> Nat, p: Holds(a < b), q: Holds(b <= a)",
        "Eq()(f, g)",
    ),
    // Truncated subtraction, read by the case split its definition makes.
    claim(
        "k: Nat, n: Nat, ok: Holds(k <= n)",
        "Holds(k + (n - k) <= n)",
    ),
    claim("a: Nat, n: Nat, p: Holds(a < n)", "Holds(0 < n - a)"),
    claim(
        "c: Nat, lo: Nat, p: Holds(lo <= c)",
        "Holds(lo - 0x80 <= c - 0x80)",
    ),
    // A case the arm's guard already decides is read without a split.
    body(
        "k: Nat, n: Nat",
        "Nat",
        "match k <= n | true => let _: Holds(k + (n - k) <= n) = prove(); 0 | false => 0 end",
    ),
    // What both cases state, `a - b <= a`, is a fact with no split: ten subtractions are no 1,024 cases.
    claim(
        "a1: Nat, b1: Nat, a2: Nat, b2: Nat, a3: Nat, b3: Nat, a4: Nat, b4: Nat, a5: Nat, b5: Nat, a6: Nat, b6: Nat, a7: Nat, b7: Nat, a8: Nat, b8: Nat, a9: Nat, b9: Nat, a10: Nat, b10: Nat",
        "Holds((a1 - b1) + (a2 - b2) + (a3 - b3) + (a4 - b4) + (a5 - b5) + (a6 - b6) + (a7 - b7) + (a8 - b8) + (a9 - b9) + (a10 - b10) <= a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10)",
    ),
    // And the lower half, `a <= b + (a - b)`, which `/std/Nat/linear/le_add_sub` proves: ten of them are no 1,024 cases either.
    claim(
        "a1: Nat, b1: Nat, a2: Nat, b2: Nat, a3: Nat, b3: Nat, a4: Nat, b4: Nat, a5: Nat, b5: Nat, a6: Nat, b6: Nat, a7: Nat, b7: Nat, a8: Nat, b8: Nat, a9: Nat, b9: Nat, a10: Nat, b10: Nat",
        "Holds(a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 <= b1 + (a1 - b1) + b2 + (a2 - b2) + b3 + (a3 - b3) + b4 + (a4 - b4) + b5 + (a5 - b5) + b6 + (a6 - b6) + b7 + (a7 - b7) + b8 + (a8 - b8) + b9 + (a9 - b9) + b10 + (a10 - b10))",
    ),
    // A bare difference as a whole side is read across by the adjunction, so a bound on one is the bound on its minuend and no case: the truncating case's fact as it stands, a shifted pair, and an upper bound from the sum.
    claim("a: Nat, b: Nat, p: Holds(a <= b)", "Holds(a - b <= 0)"),
    claim(
        "lo: Nat, c: Nat, p: Holds(lo <= c)",
        "Holds(lo - 0x80 <= c - 0x80)",
    ),
    claim(
        "a: Nat, b: Nat, c: Nat, p: Holds(a <= b + c)",
        "Holds(a - b <= c)",
    ),
    // Division and remainder by a literal, through Euclid's two facts of them, which the procedure reads: under a fact, beside another number, twice over, one inside the other and over a difference.
    claim(
        "code: Nat, p: Holds(code < 0x800)",
        "Holds(code / 0x40 < 0x20)",
    ),
    claim("x: Nat, y: Nat, p: Holds(y < 3)", "Holds(x % 5 + y < 7)"),
    claim("x: Nat", "Holds(x / 64 + x / 64 <= x)"),
    claim("x: Nat", "Holds(x / 7 % 4 * 7 <= x)"),
    claim(
        "lo: Nat, hi: Nat, p: Holds(lo < hi)",
        "Holds(lo + (hi - lo) / 2 < hi)",
    ),
    // A remainder past its divisor, which a fact alone names, refutes the scope.
    claim("x: Nat, y: Nat, h: Holds(9 <= x % 7)", "Holds(y <= 3)"),
    // By a divisor that is no literal the remainder's bound alone is read: the other fact names a product, and a lemma the body binds hands it over.
    claim("x: Nat, d: Nat, p: Holds(d != 0)", "Holds(x % d < d)"),
    body(
        "x: Nat, d: Nat, p: Holds(d != 0)",
        "Holds(x / d * d <= x)",
        "let _ = Nat/DivMod/of(x, d); prove()",
    ),
    // The same at `Int`, whose remainder is a natural: at either sign of the divisor, by any divisor, and over a fact the remainder stands in.
    claim("x: Int", "Holds(x % +3 < +3)"),
    claim("x: Int", "Holds(+0 <= x % -3 && x % -3 < +3)"),
    claim("i: Int", "Holds(2 * (i / 2) <= i && i < 2 * (i / 2) + 2)"),
    claim(
        "i: Int",
        "Holds(-3 * (i / -3) <= i && i < -3 * (i / -3) + 3)",
    ),
    claim(
        "x: Int, d: Int, p: Holds(d != +0)",
        "Holds(Int/rem(x, d) < Int/abs(d))",
    ),
    claim(
        "x: Int, p: Holds(x % 4 == +1)",
        "Holds(x - 4 * (x / 4) == +1)",
    ),
    // Through a mask and a shift, by the equations that hold them one with a remainder and a quotient.
    body(
        "x: Int, p: Holds(Int/and(x, 15) < +10), q: Eq()(Int/shr(x, 4), x / 16), r: Eq()(Int/and(x, 15), x % 16)",
        "Holds(x < 16 * Int/shr(x, 4) + 10)",
        "let _ = Int/DivMod/of(x, 16); prove()",
    ),
    // A right shift at `Int` by the bounds of its subject, `Int/shr/bounds`: its floor beside its ceiling, at a literal count and at a symbolic one, and what each gives a bounded value and an odd one.
    body(
        "i: Int",
        "Holds(4 * Int/shr(i, 2) <= i && i < 4 * Int/shr(i, 2) + 4)",
        "let _ = Int/shr/bounds(i, 2); prove()",
    ),
    body(
        "i: Int, k: Nat",
        "Holds(Int/of_nat(Nat/pow(2, k)) * Int/shr(i, k) <= i)",
        "let _ = Int/shr/bounds(i, k); prove()",
    ),
    body(
        "i: Int, p: Holds(i < +256)",
        "Holds(Int/shr(i, 4) < +16)",
        "let _ = Int/shr/bounds(i, 4); prove()",
    ),
    body(
        "i: Int",
        "Holds(Int/shr(2 * i + 1, 1) == i)",
        "let _ = Int/shr/bounds(2 * i + 1, 1); prove()",
    ),
    // A natural's right shift is a quotient by a lemma of its subject, `Nat/shr/quotient`, and to the procedure only where that equation and Euclid's facts of the quotient are in scope: both bounds at a literal count and at a symbolic one, a byte's high nibble, and a shift of an odd number and of a left shift, each by what it undoes.
    body(
        "x: Nat, q: Eq()(Nat/shr(x, 2), x / 4)",
        "Holds(4 * Nat/shr(x, 2) <= x)",
        "let _ = Nat/DivMod/of(x, 4); prove()",
    ),
    body(
        "x: Nat, q: Eq()(Nat/shr(x, 2), x / 4)",
        "Holds(x < 4 * Nat/shr(x, 2) + 4)",
        "let _ = Nat/DivMod/of(x, 4); prove()",
    ),
    body(
        "x: Nat, k: Nat, p: Holds(0 < Nat/pow(2, k)), q: Eq()(Nat/shr(x, k), x / Nat/pow(2, k))",
        "Holds(Nat/pow(2, k) * Nat/shr(x, k) <= x)",
        "let _ = Nat/DivMod/of(x, Nat/pow(2, k)); prove()",
    ),
    body(
        "x: Nat, k: Nat, p: Holds(0 < Nat/pow(2, k)), q: Eq()(Nat/shr(x, k), x / Nat/pow(2, k))",
        "Holds(x < Nat/pow(2, k) * Nat/shr(x, k) + Nat/pow(2, k))",
        "let _ = Nat/DivMod/of(x, Nat/pow(2, k)); prove()",
    ),
    body(
        "x: Nat, p: Holds(x < 256), q: Eq()(Nat/shr(x, 4), x / 16)",
        "Holds(Nat/shr(x, 4) < 16)",
        "let _ = Nat/DivMod/of(x, 16); prove()",
    ),
    body(
        "x: Nat, q: Eq()(Nat/shr(2 * x + 1, 1), (2 * x + 1) / 2)",
        "Holds(Nat/shr(2 * x + 1, 1) == x)",
        "let _ = Nat/DivMod/of(2 * x + 1, 2); prove()",
    ),
    body(
        "x: Nat, k: Nat, p: Holds(0 < Nat/pow(2, k)), q: Eq()(Nat/shr(Nat/shl(x, k), k), Nat/shl(x, k) / Nat/pow(2, k))",
        "Holds(Nat/shr(Nat/shl(x, k), k) == x)",
        "let _ = Nat/DivMod/of(Nat/shl(x, k), Nat/pow(2, k)); prove()",
    ),
    // A natural's mask is a remainder by `Nat/and/remainder`, read the same way: a value below what its low bits allow, under the two equations.
    body(
        "x: Nat, p: Holds(Nat/and(x, 15) < 10), q: Eq()(Nat/shr(x, 4), x / 16), r: Eq()(Nat/and(x, 15), x % 16)",
        "Holds(x < 16 * Nat/shr(x, 4) + 10)",
        "let _ = Nat/DivMod/of(x, 16); prove()",
    ),
    // A strict bound over a remainder from its loose one and a disequality: the disequality's split is on the goal's comparison, whose arms decide the goal, so the goal's own split is that one.
    claim(
        "k: Nat, at: Nat, d: Nat, p: Holds(d <= (k + at) % 16), q: Holds((k + at) % 16 != d)",
        "Holds(d < (k + at) % 16)",
    ),
    claim(
        "x: Nat, d: Nat, p: Holds(d <= x % 16), q: Holds(x % 16 != d)",
        "Holds(d < x % 16)",
    ),
    // Two truncated subtractions of one minuend, whose cases' products exhaust a stage's cap: the products are passed over, and the disequality read after them proves the bound.
    claim(
        "b: Nat, d: Nat, p: Holds(d <= b), q: Holds(b != d)",
        "Holds(b - (d + 1) + 1 <= b - d)",
    ),
    // A truncated subtraction of a remainder, under a guard on it: a hexadecimal digit's letter, read off a byte.
    body(
        "n: Nat",
        "Nat",
        "let _ = Nat/DivMod/of(n, 16); match n % 16 < 10 | true => 0 | false => let _: Holds(n % 16 - 10 < 6) = prove(); 0 end",
    ),
    // A remainder divided again, under `==` guards: `Str/Valid`'s shape, each quotient and remainder through its own two facts.
    body(
        "code: Nat",
        "Nat",
        "let _ = Nat/DivMod/of(code, 4096); let _ = Nat/DivMod/of(code % 4096, 64); match code >= 0x800 | false => 0 | true => match code / 4096 == 0 | false => 0 | true => match (code % 4096) / 64 >= 32 | true => 0 | false => match prove(@False) end end end end",
    ),
    // Products of two facts for a variable multiplier: `Nat/DivMod`'s two proofs.
    body(
        "m: Nat, n: Nat, d: Nat, ok: Holds(d != 0), p: Holds(m * d <= n)",
        "Holds(m <= Nat/div(n, d, @ok))",
        "let _ = Nat/DivMod/of(n, d); prove()",
    ),
    body(
        "m: Nat, n: Nat, d: Nat, ok: Holds(d != 0), p: Holds(n < m * d)",
        "Holds(Nat/div(n, d, @ok) < m)",
        "let _ = Nat/DivMod/of(n, d); prove()",
    ),
    claim(
        "a: Int, b: Int, p: Holds(+0 <= a), q: Holds(+0 <= b)",
        "Holds(+0 <= a * b)",
    ),
    // A product of a fact at `Nat` and one at `Int`, the natural's read at its sides widened.
    claim(
        "a: Nat, i: Int, p: Holds(1 <= a), q: Holds(+1 <= i)",
        "Holds(+1 <= Int/of_nat(a) * i)",
    ),
    // The same with the integer's fact first.
    claim(
        "a: Nat, i: Int, q: Holds(+1 <= i), p: Holds(1 <= a)",
        "Holds(+1 <= Int/of_nat(a) * i)",
    ),
    // A shift by a symbolic count is a power, an atom, times its value, and that the power is positive is a fact in scope, `Nat/pow/positive`'s: beside it a positive value shifted is positive, a value is at most itself shifted, and the same over `Int`, whose power is `Nat`'s widened.
    claim(
        "d: Nat, k: Nat, p: Holds(0 < d), q: Holds(0 < Nat/pow(2, k))",
        "Holds(0 < Nat/shl(d, k))",
    ),
    claim(
        "d: Nat, k: Nat, p: Holds(3 <= d), q: Holds(0 < Nat/pow(2, k))",
        "Holds(3 <= Nat/shl(d, k))",
    ),
    claim(
        "d: Nat, k: Nat, q: Holds(0 < Nat/pow(2, k))",
        "Holds(d <= Nat/shl(d, k))",
    ),
    claim(
        "i: Int, k: Nat, p: Holds(+0 < i), q: Holds(0 < Nat/pow(2, k))",
        "Holds(+0 < Int/shl(i, k))",
    ),
    // What both cases of an `abs` state — a magnitude at least its operand and its negation — is a fact with no split, by a lemma: ten are no 1,024 cases.
    claim(
        "a1: Int, a2: Int, a3: Int, a4: Int, a5: Int, a6: Int, a7: Int, a8: Int, a9: Int, a10: Int",
        "Holds(a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 <= Int/of_nat(Int/abs(a1)) + Int/of_nat(Int/abs(a2)) + Int/of_nat(Int/abs(a3)) + Int/of_nat(Int/abs(a4)) + Int/of_nat(Int/abs(a5)) + Int/of_nat(Int/abs(a6)) + Int/of_nat(Int/abs(a7)) + Int/of_nat(Int/abs(a8)) + Int/of_nat(Int/abs(a9)) + Int/of_nat(Int/abs(a10)))",
    ),
    // An `abs` is read through the cases its operand's sign makes, conversion deciding it from its operand as a term and reading no fact: a magnitude widened back is its operand where a fact holds that at least zero and is at least it wherever, an operand between a bound and its negation has its magnitude at most the bound, read at `Int` and at `Nat`, and the triangle inequality opens three splits.
    claim(
        "a: Int, p: Holds(+0 <= a)",
        "Holds(Int/of_nat(Int/abs(a)) <= a)",
    ),
    claim("a: Int", "Holds(a <= Int/of_nat(Int/abs(a)))"),
    claim(
        "a: Int, c: Int, p: Holds(a <= c), q: Holds(+0 - c <= a)",
        "Holds(Int/of_nat(Int/abs(a)) <= c)",
    ),
    claim(
        "a: Int, n: Nat, p: Holds(a <= Int/of_nat(n)), q: Holds(+0 - Int/of_nat(n) <= a)",
        "Holds(Int/abs(a) <= n)",
    ),
    claim(
        "a: Int, b: Int",
        "Holds(Int/abs(a + b) <= Int/abs(a) + Int/abs(b))",
    ),
    claim("a: Int, p: Holds(a < +0)", "Holds(0 < Int/abs(a))"),
    // A natural an arm narrows from an integer, whose widening computes back to the integer: a bound over it at `Nat` is met at `Nat`, where the fact's proof proves it, and not over the widened atom, which is no widened natural.
    body(
        "ds: List(Nat), k: Int",
        "Nat",
        "match k >= +0 | false => 0 | true => let kn = Int/to_nat(k); match Bool/holds(kn < List/length(ds)) | some(inside) => List/length(List/take(ds, kn)) | none() => 0 end end",
    ),
    // An integer narrowed is the integer, whose bounds are its own: a file of a board under a guard, as a field beside its proofs, read back from the natural's side, and of a difference.
    claim(
        "a: Int, p: Holds(+0 <= a), q: Holds(a < +8)",
        "Holds(Int/to_nat(a) < 8)",
    ),
    claim(
        "a: Int, n: Nat, p: Holds(+0 <= a), q: Holds(n < Int/to_nat(a))",
        "Holds(Int/of_nat(n) < a)",
    ),
    claim(
        "s: {file: Int, low: Holds(+0 <= file), high: Holds(file < +8)}",
        "Holds(Int/to_nat(s.file) < 8)",
    ),
    claim(
        "a: Int, b: Int, p: Holds(+0 <= b), q: Holds(b <= a)",
        "Holds(Int/to_nat(a - b) <= Int/to_nat(a))",
    ),
    body(
        "file: Int",
        "Nat",
        "match +0 <= file && file < +8 | true => let at = Int/to_nat(file); let _: Holds(at < 8) = prove(); at | false => 0 end",
    ),
    // A value a decision chooses is read as each of the two it chooses between, off what it computes to: an index clamped by a `min`, one inside another, an integer raised to nought, a clamp a `let` writes out, and one a flag chooses, which no order says anything of.
    body(
        "xs: List(Nat), i: Nat, n: Nat, p: Holds(n <= List/length(xs)), q: Holds(i < Nat/min(n, 10))",
        "Nat",
        "List/get(xs, i)",
    ),
    claim(
        "a: Nat, b: Nat, i: Nat, p: Holds(i < Nat/min(a, b))",
        "Holds(i < a)",
    ),
    claim(
        "a: Nat, b: Nat, c: Nat",
        "Holds(Nat/min(Nat/min(a, b), c) <= a)",
    ),
    claim("n: Int", "Holds(+0 <= Int/max(n, +0))"),
    // What the decision says by coming out so is a fact of its case, whatever it is of: an equality, whose failing holds the two apart, an operand of two decisions, and one of two, which is a split of that case alone.
    claim(
        "x: Nat",
        "Holds(3 != (match x == 3 | true => 4 | false => x end))",
    ),
    claim(
        "x: Nat, y: Nat",
        "Holds((match x <= 3 && y <= 2 | true => x + y | false => 0 end) <= 5)",
    ),
    claim(
        "x: Nat",
        "Holds((match x <= 3 || x == 5 | true => x | false => 0 end) <= 5)",
    ),
    // One that is a product where chosen, of two numbers no fact names together: the facts on each are multiplied once the value ties them. A disequality ties them so too, in an arm no value reaches.
    claim(
        "i: Nat, x: Nat, m: Nat, p: Holds(i <= 3), q: Holds(x <= 2)",
        "Holds(Nat/min(i * x, m) <= 6)",
    ),
    body(
        "i: Nat, x: Nat, m: Nat, p: Eq()(i, 3), q: Eq()(x, 2), r: Eq()(m, 6), s: Holds(i * x != m)",
        "Nat",
        "match prove(@False) end",
    ),
    // A fact a later stage reads is multiplied last, with those of numbers a product ties already: a check that a number is not zero, one of a product's two parts, and the order two that differ stand in.
    claim("n: Nat, w: Nat, p: Holds(n != 0)", "Holds(w <= n * w)"),
    body(
        "total: Nat, w: Nat, h: Nat",
        "Nat",
        "match w != 0 && h != 0 | true => total / (w * h) | false => 0 end",
    ),
    claim(
        "i: Nat, j: Nat, w: Nat, p: Holds(i <= j), q: Holds(i != j)",
        "Holds(i * w + w <= j * w)",
    ),
    body(
        "xs: List(Nat), n: Nat",
        "List(Nat)",
        "let shown = match n <= List/length(xs) | true => n | false => List/length(xs) end; List/take(xs, shown)",
    ),
    body(
        "wide: Bool, n: Nat",
        "Nat",
        "let width = match wide | true => 2 | false => 1 end; n / width",
    ),
    // A bound two guards imply through a product, `(n - i - 1) * k >= 0`, which the refinement seam leaves stuck.
    body(
        "n: Nat, k: Nat, l: List(Nat), i: Nat",
        "List(Nat)",
        "match i < n | false => [] | true => match List/length(l) == n * k | false => [] | true => List/slice(l, i * k, k) end end",
    ),
    // A call over an operator is one atom wherever it is stated. An operator's witness stands in a signature as the metavariable its resolution solved, and under a product, which a fold rebuilds, as the witness itself; the operands are read with the solutions substituted, at `+`, at `/` and `%`, and at `Int`.
    claim(
        "n: Nat, f: (Nat) -> Nat, m: Nat, h: Holds(f(n + 2) <= m), q: Holds(2 * m <= n)",
        "Holds(2 * f(n + 2) <= n)",
    ),
    claim(
        "n: Nat, f: (Nat) -> Nat, m: Nat, h: Holds(f(n / 2) <= m), q: Holds(2 * m <= n)",
        "Holds(2 * f(n / 2) <= n)",
    ),
    claim(
        "n: Nat, f: (Nat) -> Nat, m: Nat, h: Holds(f(n % 2) <= m), q: Holds(2 * m <= n)",
        "Holds(2 * f(n % 2) <= n)",
    ),
    claim(
        "i: Int, f: (Int) -> Int, m: Int, h: Holds(f(i / +2) <= m), q: Holds(2 * m <= i)",
        "Holds(2 * f(i / +2) <= i)",
    ),
    // And where both statements stand in a body, as a hypothesis taken from a call and the bound it serves do in a proof by recursion.
    body(
        "n: Nat, f: (Nat) -> Nat, g: (m: Nat) -> Holds(f(m) <= m)",
        "Nat",
        "let _ = Nat/DivMod/of(n, 2); let inner: Holds(f(n / 2) <= n / 2) = g(n / 2); let doubled: Holds(2 * f(n / 2) <= n) = prove(); 0",
    ),
    // One call under two spellings only conversion holds one: an argument a statement writes as a sum beside the successor an arm refined a variable to, in a proof by recursion whose step is stated at `k + 1`; a sum beside the call that comes to it; and a quotient over each. Two orders of one sum are no spelling of one another, and a call at each is an atom of its own.
    body(
        "f: (Nat) -> Nat, step: (k: Nat) -> Holds(f(k) <= f(k + 1)), n: Nat",
        "Holds(f(0) <= f(n))",
        "match n | 0 => prove() | p + 1 => let prior = row(f, step, p); let stepped = step(p); prove() end",
    ),
    claim(
        "f: (Nat) -> Nat, a: Nat, b: Nat, m: Nat, h: Holds(f(a + b) <= m)",
        "Holds(f(((x: Nat) => x + b)(a)) <= m + 1)",
    ),
    body(
        "f: (Nat) -> Nat, a: Nat, b: Nat, m: Nat, h: Holds(2 * m <= f(a + b))",
        "Holds(m <= f(((x: Nat) => x + b)(a)) / 2)",
        "let _ = Nat/DivMod/of(f(((x: Nat) => x + b)(a)), 2); prove()",
    ),
    // The same of an operation no sum reads, whose operands are respelled one at a time.
    claim(
        "i: Int, j: Int, n: Int, low: Holds(Int/and(i, j) < n)",
        "Holds(Int/and(((x: Int) => x)(i), j) < n + 1)",
    ),
    claim(
        "i: Int, j: Int, k: Int, n: Int, low: Holds(Int/and(i + j, k) <= n)",
        "Holds(Int/and(((x: Int) => x + j)(i), k) <= n + 1)",
    ),
    // Two operations whose guards are one comparison to conversion, a magnitude's `+0 <= Int/of_nat(b) - Int/of_nat(a)` and a subtraction's `a <= b`, opened as one split: a second split inside the first would have a case no value reaches.
    claim(
        "a: Nat, b: Nat",
        "Holds(Int/abs(Int/of_nat(b) - Int/of_nat(a)) <= (b - a) + (a - b))",
    ),
    // And two whose guards are each other's negation, `b <= a` of one subtraction and `a + 1 <= b` of the other, joined with their cases exchanged.
    claim(
        "a: Nat, b: Nat, p: Holds(a <= b + 5), q: Holds(b <= a + 5)",
        "Holds((a - b) + (b - (a + 1)) <= 5)",
    ),
    // A factor below zero cancelled: the product of `k + 1 <= +0` and the negated bound is a product of two sums, which the fold leaves standing and the reader distributes.
    claim(
        "a: Int, b: Int, k: Int, p: Holds(b * k <= a * k), q: Holds(k < +0)",
        "Holds(a <= b)",
    ),
    // A goal over a product of two sums, which the reader distributes and conversion leaves standing: the sum's bound is carried to the goal as written across the equation the two spellings are proved one by.
    claim(
        "k: Nat, m: Nat",
        "Holds((Int/of_nat(k) + +1) * (-1 - Int/of_nat(m)) < +0)",
    ),
    // A disequality is a goal, its negation the equation's two bounds: `Int`'s division asks one, and an order of its divisor against zero answers it, on either side and through a sum.
    body(
        "a: Int, b: Int",
        "Int",
        "match +0 < b | true => a / b | false => +0 end",
    ),
    body(
        "a: Int, b: Int",
        "Int",
        "match b < +0 | true => a / b | false => +0 end",
    ),
    body(
        "a: Int, b: Int",
        "Int",
        "match b >= +1 | true => a % b | false => +0 end",
    ),
    claim(
        "b: Int, c: Int, p: Holds(+0 < b), q: Holds(+0 <= c)",
        "Holds(b + c != +0)",
    ),
    claim("i: Nat, n: Nat, p: Holds(i < n)", "Holds(i != n)"),
    claim("i: Nat, n: Nat, p: Holds(n < i)", "Holds(i != n)"),
    claim("i: Nat, n: Nat, p: Holds(i < n)", "Holds(Bool/not(i == n))"),
    // An equality is a goal, its negation the disequality: the two cases the order of its sides makes, each refuted by a bound, at both carriers.
    claim(
        "a: Nat, b: Nat, p: Holds(a <= b), q: Holds(b <= a)",
        "Holds(a == b)",
    ),
    claim(
        "a: Int, b: Int, p: Holds(a <= b), q: Holds(b <= a)",
        "Holds(a == b)",
    ),
    claim(
        "a: Nat, b: Nat, c: Nat, p: Holds(a + c <= b), q: Holds(b <= a + c)",
        "Holds(b == a + c)",
    ),
    // And where each case is refuted only through a product of its own fact: two splits of one number by a divisor, each remainder below it, have one quotient, since quotients one apart would put the remainders a whole divisor apart.
    claim(
        "q: Int, s: Int, d: Int, r: Int, t: Int, r_low: Holds(+0 <= r), r_high: Holds(r < d), t_low: Holds(+0 <= t), t_high: Holds(t < d), same: Holds(q * d + r == s * d + t)",
        "Holds(q == s)",
    ),
    // An equality or a disequality conversion holds to be an order is asked as that order: a sum of naturals against zero.
    claim("n: Nat, p: Holds(n < 1)", "Holds(n == 0)"),
    claim("n: Nat, m: Nat, p: Holds(0 < n)", "Holds(n + m != 0)"),
    claim("n: Nat, m: Nat, p: Holds(0 < n)", "Holds(0 != m + n)"),
    // Which is what `Nat`'s division asks, `Nat/NonZero` of its divisor: a hypothesis states it in either spelling, and one derived from a bound below a summand is the order it is.
    body("total: Nat, n: Nat, p: Nat/NonZero(n)", "Nat", "total / n"),
    body("total: Nat, n: Nat, p: Holds(0 < n)", "Nat", "total % n"),
    body(
        "total: Nat, n: Nat, m: Nat, p: Holds(0 < n)",
        "Nat",
        "total / (n + m)",
    ),
    claim("n: Nat, p: Holds(0 < n)", "Nat/NonZero(n)"),
    // A bound over an operand reduction opens, written over a local definition: the split on the bound answers the goal its arm is checked at, which names the definition where the split's key is read through it.
    body(
        "a: Nat, b: Nat, g: Nat, p: Holds(0 < g), back: Eq()(g, Nat/gcd(a, b) * g), needs: (m: Nat, @_: Holds(m <= 1)) -> Nat",
        "Nat",
        "let x = a; needs(Nat/gcd(x, b))",
    ),
    // And under a guard that is a disequality, which its own split reads: three ordered values, the middle one ruled out.
    body(
        "i: Nat, p: Holds(i <= 2)",
        "Nat",
        "match i == 1 | true => 0 | false => match i == 0 | true => 0 | false => let _: Holds(i == 2) = prove(); 0 end end",
    ),
    // What only whole numbers refute, by a bound rounded to them: what the coefficients of one comparison share, at each carrier, under a power of two's shift and over a product read as one unknown; what those of a sum of two facts share; a bound rounded on the way to another; and a case no arm reaches.
    claim("a: Nat", "Holds(2 * a != 3)"),
    claim("a: Nat, b: Nat", "Holds(4 * a + 2 != 4 * b)"),
    claim(
        "a: Nat, b: Nat, c: Nat",
        "Holds(6 * a + 9 * b != 3 * c + 1)",
    ),
    claim("z: Int", "Holds(z != -3 - z)"),
    claim("a: Nat", "Holds(Nat/shl(a, 2) != 3)"),
    claim("x: Nat, y: Nat", "Holds(2 * (x * y) != 1)"),
    claim(
        "a: Nat, b: Nat, p: Holds(2 * a < 2 * b + 1)",
        "Holds(a <= b)",
    ),
    body(
        "x: Nat, y: Nat, p: Holds(x + y == 3), q: Holds(x == y)",
        "Nat",
        "match prove(@False) end",
    ),
    body(
        "x: Int, y: Int, p: Holds(x + y <= +3), q: Holds(+3 <= x + y), r: Holds(x == y)",
        "Nat",
        "match prove(@False) end",
    ),
    body(
        "a: Nat, b: Nat, i: Nat, p: Holds(i < 4 * (a - b)), q: Holds(4 * a <= 4 * b + 3)",
        "Nat",
        "match prove(@False) end",
    ),
    // A tautology of `Bool`'s, whose connective steps on its first operand alone, so that no fold decides it and each of its cases does.
    claim("b: Bool", "Holds(b || Bool/not(b))"),
    claim("b: Bool", "Holds(Bool/not(b && Bool/not(b)))"),
    // A value whose arm stands only under the decision that chooses it, an element read under its own bound: the case the facts rule out states nothing, and the other is all there is to show.
    body(
        "xs: List(Nat), i: Nat, p: Holds(List/length(xs) <= i)",
        "Nat",
        "let x = match i < List/length(xs) | true => List/get(xs, i) | false => 0 end; let _: Holds(x < 1) = prove(); 0",
    ),
];

/// What the procedure must refuse.
const CONTROLS: &[Row] = &[
    // Past what a guard over two fields says once an arm settles one: a bound one too tight, the arm where the other half failed, and past what a call matched later says.
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "match r.a < 3 && r.b < 3 | true => () | false => match r.a | 0 => let _: Holds(4 <= r.b) = prove(); () | _ + 1 => () end end",
    ),
    body(
        "r: {a: Nat, b: Nat, c: Nat}",
        "{}",
        "let small(q: {a: Nat, b: Nat, c: Nat}) -> Bool => q.a < 3 && q.b < 3; match small(r) | true => () | false => match r.a < 3 | true => () | false => let _: Holds(3 <= r.b) = prove(); () end end",
    ),
    body(
        "f: (Nat) -> Option(Nat), y: Nat",
        "{}",
        "let small(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end; match small(f(y)) | true => match f(y) | some(x) => let _: Holds(x < 4) = prove(); () | none() => () end | false => () end",
    ),
    // Past what a guard states of what a call matched later holds: the same proposition of another value, and in the arm where the guard failed.
    body(
        "g: (Nat) -> Option(Nat), p: (Nat) -> Bool, q: (Nat) -> Bool, y: Nat",
        "{}",
        "let both(o: Option(Nat)) -> Bool => match o | some(n) => p(n) && q(n) | none() => false end; match both(g(y)) | true => match g(y) | some(x) => let _: Holds(q(y)) = prove(); () | none() => () end | false => () end",
    ),
    body(
        "g: (Nat) -> Option(Nat), p: (Nat) -> Bool, q: (Nat) -> Bool, y: Nat",
        "{}",
        "let both(o: Option(Nat)) -> Bool => match o | some(n) => p(n) && q(n) | none() => false end; match both(g(y)) | true => () | false => match g(y) | some(x) => let _: Holds(q(x)) = prove(); () | none() => () end end",
    ),
    // A decision no tautology settles, with nothing in scope that could.
    claim("b: Bool", "Holds(b)"),
    claim(
        "a: Nat, b: Nat, c: Bool, p: Holds(a < b), q: Holds(b <= a + 1)",
        "Holds(c)",
    ),
    claim(
        "a: Nat, b: Nat, x: Option(Nat), p: Holds(a < b), q: Holds(b <= a + 1)",
        "Eq()(x, Option/none())",
    ),
    // Past what a side that fails says; and what a conjunction that fails says of either half, which is nothing.
    body(
        "y: Nat, h: (Nat) -> Bool",
        "{}",
        "match 9 < y || h(0) | true => () | false => let _: Holds(y <= 8) = prove(); () end",
    ),
    body(
        "y: Nat, h: (Nat) -> Bool",
        "{}",
        "match 9 < y && h(0) | true => () | false => let _: Holds(y <= 9) = prove(); () end",
    ),
    // A decision no fact states outright: one of another operand, a conjunct only the reduct of a match's other arm holds, and one stated two levels down.
    claim(
        "f: (Nat) -> Bool, n: Nat, m: Nat, p: Holds(f(n))",
        "Holds(f(m))",
    ),
    body(
        "n: Nat, b: Bool, c: Bool, p: Holds(match n | 0 => b && c | _ => b end)",
        "{}",
        "match n | 0 => () | _ => let _: Holds(c) = prove(); () end",
    ),
    // A comparison spelled by the function that spells a negation with another operand.
    claim(
        "a: Nat, b: Nat, h: Holds(Bool/xor(a == b, false)), p: Holds(a <= b)",
        "Holds(a < b)",
    ),
    // A match on a comparison that says none of `Bool`'s operators: an implication.
    claim(
        "i: Nat, n: Nat, m: Nat, p: Holds(match i < n | true => n < m | false => true end)",
        "Holds(n < m)",
    ),
    // A conjunction's guard in its false arm, which is a disjunction of the conjuncts' failures.
    body(
        "x: Nat, w: Nat, y: Nat, h: Nat",
        "{}",
        "match x < w && y < h | true => () | false => let _: Holds(w <= x) = prove(); () end",
    ),
    // An equation no fact states; one between two others that an equation relates to a third alone, at a type that decides nothing; and one at `Flt`, whose comparison is no equality and has no laws, so the fact that it holds states no decision the law crosses.
    claim("a: Nat, b: Nat", "Eq()(a, b)"),
    claim("T: Type, a: T, b: T, c: T, p: Eq()(b, c)", "Eq()(a, b)"),
    claim(
        "x: /std/Flt, y: /std/Flt, p: Holds(/std/Flt/eql(x, y))",
        "Eq()(x, y)",
    ),
    // An equation of two things that are not one, at types that decide no equality: as written, and as they reduce.
    claim("", "Eq()(Nat, Int)"),
    claim("S: Type, T: Type", "Eq()(S, T)"),
    claim("f: (Nat) -> Nat, g: (Nat) -> Nat", "Eq()(f, g)"),
    claim("T: Type, a: T, b: T", "Eq()(a, b)"),
    claim("T: Type, a: T, b: T", "Eq()((a, b).1, a)"),
    claim("f: (Nat) -> Nat", "Eq()(f, (n: Nat) => f(n + 1))"),
    claim(
        "s: Str",
        "Eq()(((t: Str) => Str/concat(t, t))(s), Str/concat(s, Str/concat(s, s)))",
    ),
    claim(
        "v: {inner: {flag: Bool, ok: Holds(flag)}}",
        "Holds(v.inner.flag)",
    ),
    claim(
        "o: {inner: {a: Str, b: Str, ok: Holds(a == b)}}",
        "Eq()(o.inner.a, o.inner.b)",
    ),
    // No fact in scope.
    claim("i: Nat, n: Nat", "Holds(i < n)"),
    // A conjunction one of whose conjuncts does not follow, and a disjunction neither of whose sides does.
    claim("x: Nat, p: Holds(x < 10)", "Holds(x < 11 && x < 5)"),
    claim("x: Nat", "Holds(x < 3 || 7 < x)"),
    // The same inside a match that says one, failing at `x = 3`.
    claim(
        "x: Nat, p: Holds(1 <= x)",
        "Holds(match x == 1 | true => true | false => match x == 2 | true => true | false => 4 <= x end end)",
    ),
    // A negated order read as the order it negates rather than the one it is.
    claim("x: Nat, p: Holds(Bool/not(x < 10))", "Holds(x < 11)"),
    // The negated goal over a truncated difference, a literal too far: it fails at `z = 0`, `y = x + 3`.
    claim(
        "x: Nat, y: Nat, z: Nat, p: Holds(x + 2 < y)",
        "Holds(Bool/not(y <= (x - z) + 3))",
    ),
    // A fact too weak for the goal.
    claim("i: Nat, n: Nat, p: Holds(i <= n)", "Holds(i < n)"),
    // Euclid's two facts one past what they give, at either carrier, and the one that names a product, true at every value and a lemma's to say.
    claim(
        "code: Nat, p: Holds(code < 0x800)",
        "Holds(code / 0x40 < 0x1f)",
    ),
    claim("x: Nat", "Holds(x % 5 < 4)"),
    claim("x: Nat", "Holds(x <= x / 7 * 7)"),
    claim("x: Int", "Holds(Int/rem(x, -3) < 2)"),
    claim("x: Int", "Holds(x <= x / +4 * +4)"),
    claim("x: Nat, d: Nat, p: Holds(d != 0)", "Holds(x / d * d <= x)"),
    // A shift's bounds one past what they are: a byte's high nibble is at most fifteen, and a shift's multiple reaches its value less the low bits, `x = 3`.
    body(
        "x: Nat, p: Holds(x < 256), q: Eq()(Nat/shr(x, 4), x / 16)",
        "Holds(Nat/shr(x, 4) < 15)",
        "let _ = Nat/DivMod/of(x, 16); prove()",
    ),
    body(
        "x: Nat, q: Eq()(Nat/shr(x, 2), x / 4)",
        "Holds(x < 4 * Nat/shr(x, 2) + 3)",
        "let _ = Nat/DivMod/of(x, 4); prove()",
    ),
    // A value one below what its low bits allow, at `Nat` and at `Int`: `x = 9`.
    body(
        "x: Nat, p: Holds(Nat/and(x, 15) < 10), q: Eq()(Nat/shr(x, 4), x / 16), r: Eq()(Nat/and(x, 15), x % 16)",
        "Holds(x < 16 * Nat/shr(x, 4) + 9)",
        "let _ = Nat/DivMod/of(x, 16); prove()",
    ),
    body(
        "x: Int, p: Holds(Int/and(x, 15) < +10), q: Eq()(Int/shr(x, 4), x / 16), r: Eq()(Int/and(x, 15), x % 16)",
        "Holds(x < 16 * Int/shr(x, 4) + 9)",
        "let _ = Int/DivMod/of(x, 16); prove()",
    ),
    // A right shift's ceiling one short: `i = 3` is past `4 * 0 + 2`.
    body(
        "i: Int",
        "Holds(i < 4 * Int/shr(i, 2) + 3)",
        "let _ = Int/shr/bounds(i, 2); prove()",
    ),
    // A claim no division makes true: a remainder below less than its divisor, and a quotient that gives the whole back.
    claim("x: Int", "Holds(x % +3 < +2)"),
    claim("i: Int", "Holds(i <= 2 * (i / 2))"),
    // An integer's shift with no lemma of its subject handed over, which the procedure reads as the atom it is.
    claim("i: Int", "Holds(i < 4 * Int/shr(i, 2) + 4)"),
    // A contradiction only over the integers that no bound rounded refutes: a strip of the plane that passes between its whole points, whose shadow on either axis holds whole numbers.
    body(
        "x: Int, y: Int, p: Holds(+27 <= 11 * x + 13 * y), q: Holds(11 * x + 13 * y <= +45), r: Holds(-10 <= 7 * x - 9 * y), s: Holds(7 * x - 9 * y <= +4)",
        "Nat",
        "match prove(@False) end",
    ),
    // A ladder's default whose failed conditions leave it a case, `a == b`.
    body(
        "a: Nat, b: Nat",
        "Nat",
        "match | a < b => 1 | b < a => 2 | _ => match prove(@False) end end",
    ),
    // A product of three facts.
    claim("x: Nat, p: Holds(x * x * x <= 7)", "Holds(x <= 1)"),
    // A product of a fact at `Nat` and one at `Int`, one past what the two give: at `a = 1, i = 1` it is one.
    claim(
        "a: Nat, i: Int, p: Holds(1 <= a), q: Holds(+1 <= i)",
        "Holds(+2 <= Int/of_nat(a) * i)",
    ),
    // A shifted value nothing in scope says is positive: zero shifted is zero.
    claim(
        "d: Nat, k: Nat, q: Holds(0 < Nat/pow(2, k))",
        "Holds(0 < Nat/shl(d, k))",
    ),
    // A power no fact says is positive, which is a lemma of its subject and no reading of the procedure's.
    claim(
        "d: Nat, k: Nat, p: Holds(0 < d)",
        "Holds(0 < Nat/shl(d, k))",
    ),
    // A power of a base nothing says is positive: `pow(0, 1)` is zero.
    claim(
        "d: Nat, x: Nat, k: Nat, p: Holds(0 < d)",
        "Holds(0 < d * Nat/pow(x, k))",
    ),
    // A bound through a `max`, which holds in one of its two cases and not in the other.
    claim(
        "a: Nat, b: Nat, i: Nat, p: Holds(i < Nat/max(a, b))",
        "Holds(i < a)",
    ),
    // A magnitude widened back with nothing said of its operand, which is the operand's negation below zero.
    claim("a: Int", "Holds(Int/of_nat(Int/abs(a)) <= a)"),
    // An integer narrowed, past the bound the integer has, and an integer past the one its natural has.
    claim(
        "a: Int, p: Holds(+0 <= a), q: Holds(a < +8)",
        "Holds(Int/to_nat(a) < 7)",
    ),
    claim(
        "a: Int, n: Nat, p: Holds(+0 <= a), q: Holds(n < Int/to_nat(a))",
        "Holds(Int/of_nat(n) + +1 < a)",
    ),
    // Under a function, by an equation that says nothing of the argument the fact is at.
    claim(
        "f: (Nat) -> Nat, r: Nat, s: Nat, t: Nat, e: Eq()(r, s), p: Holds(f(t) < 10)",
        "Holds(f(s) < 10)",
    ),
    // One of several that holds, where one of them does not prove the bound: a value among them, and a range check's false arm with nothing said of its upper end; and one of two that the view reads nothing in, though the other proves it.
    claim("b: Nat, p: Holds(b == 0 || 7 < b)", "Holds(0 < b)"),
    claim(
        "b: Nat, p: Holds(b == 3 || b == 5 || b == 7 || b == 0)",
        "Holds(0 < b)",
    ),
    claim(
        "h: (Nat) -> Bool, n: Nat, p: Holds(h(0) || 9 < n)",
        "Holds(9 < n)",
    ),
    claim(
        "a: Nat, b: Nat, x: Nat, p: Holds(x <= Nat/max(a, b) || x == 0)",
        "Holds(x <= a)",
    ),
    claim(
        "x: Int, y: Int, p: Holds(x == +1 || x == +2 || x == +4), q: Holds(y <= +5)",
        "Holds(x * y <= +15)",
    ),
    body(
        "n: Nat",
        "Nat",
        "match Nat/in_range(n, 3, 20) | true => 0 | false => let _: Holds(n < 3) = prove(); 0 end",
    ),
    // A guard's fact at a retry the hole was born outside of: the bound is decided under the refinements its slot was born under, and the arm's are not among them.
    body(
        "i: Nat, m: Nat, n: Nat, q: Holds(m <= n)",
        "Nat",
        "let h = prove(); match i < m | true => let _: Holds(i < n) = h; 0 | false => 0 end",
    ),
    // A disequality a loose bound leaves open, and an equality one bound of the two leaves open.
    claim("i: Nat, n: Nat, p: Holds(i <= n)", "Holds(i != n)"),
    claim("a: Nat, b: Nat, p: Holds(a <= b)", "Holds(a == b)"),
    claim("a: Int, b: Int", "Holds(a != b)"),
    // `Int`'s division under a loose bound of its divisor, which zero meets.
    body(
        "a: Int, b: Int",
        "Int",
        "match +0 <= b | true => a / b | false => +0 end",
    ),
    // What the adjunction `a - b <= c` iff `a <= b + c` does not reach past: a strict bound across a side that may be zero, where at `a < b` the difference is zero too (`a = 0, b = 1, c = 0`); the half that would raise a difference back to its minuend, which is a `max` (`a = 0, b = 1`); an equation read from a difference against a side that may be zero (`a = 0, b = 1, c = 0`); and, at `Int`, a difference across a side that may be negative, where the naturals' comparison is not the integers' (`x = 0, y = 1, i = -1`).
    claim(
        "a: Nat, b: Nat, c: Nat, p: Holds(a <= b + c)",
        "Holds(a - b < c)",
    ),
    claim("a: Nat, b: Nat", "Holds(b + (a - b) <= a)"),
    claim(
        "a: Nat, b: Nat, c: Nat, p: Holds(a - b == c)",
        "Holds(a == b + c)",
    ),
    claim(
        "x: Nat, y: Nat, i: Int, h: Holds(Int/of_nat(x) <= Int/of_nat(y) + i)",
        "Holds(Int/of_nat(x - y) <= i)",
    ),
    // One past what a field beneath a name states, and one past what two fields state together: `p.at` is at most 98.
    body(
        "s: {name: Str, port: {number: Nat, ok: Holds(number < 10)}}",
        "{}",
        "let p = s.port.number; let _: Holds(p + 1 < 10) = prove(); ()",
    ),
    claim(
        "p: {size: {number: Nat, ok: Holds(number < 100)}, at: Nat, ok: Holds(at < size.number)}",
        "Holds(p.at < 98)",
    ),
];

/// The programs stating what `ask` asks under `binders`: a claim at insertion and at retry, a body once.
fn programs(binders: &str, ask: &Ask) -> Vec<String> {
    let item = |result: &str, body: &str| {
        format!("{HEADER}\ndef row({binders}) -> {result} => {body};\nIo/pure(())")
    };
    match *ask {
        Ask::Claim(claim) => vec![
            item(claim, &format!("prove(@{claim})")),
            item(claim, "prove()"),
        ],
        Ask::Body { result, body } => vec![item(result, body)],
    }
}

/// Every program of `rows` the compiler puts on the other side than `filled` says, with the compiler's answer.
fn misplaced(rows: &[&Row], filled: bool) -> Vec<String> {
    let all = rows.iter().flat_map(|row| programs(row.binders, &row.ask));
    verdicts(all, filled)
}

/// `programs` as one, each a module of it: every program here opens with its own imports and closes with the same term, which the one closes with once.
fn together(programs: &[String]) -> String {
    let modules = programs
        .iter()
        .enumerate()
        .map(|(at, program)| {
            let items = program
                .strip_suffix("Io/pure(())")
                .expect("every program closes with the term that does nothing");

            fill!("mod at${at} {\n${items}\n}\n", at, items)
        })
        .collect::<String>();

    format!("{modules}/std/Io/pure(())")
}

/// Every one of `programs` the compiler puts on the other side than `filled` says: refused where it should compile, or compiled — or refused for anything but its bound — where it should be refused for its bound.
///
/// Programs that should compile are put to it as one ([`together`]), which it takes only where it takes each. Each is asked alone where it refuses that, so what is reported is of the programs that moved, each with its own refusal; and one that takes each alone and refuses them together is reported as that.
fn verdicts(programs: impl IntoIterator<Item = String>, filled: bool) -> Vec<String> {
    let programs = programs.into_iter().collect::<Vec<_>>();
    let refused = match filled {
        true => match typecheck(&together(&programs)) {
            Ok(()) => return Vec::new(),
            Err(error) => Some(error),
        },
        false => None,
    };

    let moved = programs
        .into_iter()
        .filter_map(|program| match (typecheck(&program), filled) {
            (Ok(()), true) => None,
            (Err(error), false) if error.contains("nothing discharged") => None,
            (Ok(()), false) => Some(format!("filled, but stated as refused:\n{program}")),
            (Err(error), _) => Some(format!("{error}\n{program}")),
        })
        .collect::<Vec<_>>();
    match refused {
        Some(error) if moved.is_empty() => {
            vec![format!(
                "each is taken alone, and together they are refused:\n{error}"
            )]
        }
        _ => moved,
    }
}

#[test]
fn every_row_is_filled_at_insertion_and_at_retry() {
    let rows = ROWS.iter().collect::<Vec<_>>();
    let found = misplaced(&rows, true);
    assert!(found.is_empty(), "{}", found.join("\n\n"));
}

#[test]
fn every_control_is_refused_for_its_bound() {
    let rows = CONTROLS.iter().collect::<Vec<_>>();
    let found = misplaced(&rows, false);
    assert!(found.is_empty(), "{}", found.join("\n\n"));
}

/// The binders of a row, split where a comma is not inside a type's brackets.
fn binders(row: &Row) -> Vec<&'static str> {
    let (mut depth, mut start, mut found) = (0usize, 0usize, Vec::new());
    for (index, character) in row.binders.char_indices() {
        match character {
            '(' | '{' => depth += 1,
            ')' | '}' => depth -= 1,
            ',' if depth == 0 => {
                found.push(row.binders[start..index].trim());
                start = index + 1;
            }
            _ => {}
        }
    }
    found.push(row.binders[start..].trim());
    found
}

/// `text` with each of `names` written as the value beside it.
fn at_values(text: &str, names: &[(&str, String)]) -> String {
    let is_name = |character: char| character.is_alphanumeric() || character == '_';
    let mut written = String::new();
    let mut rest = text;
    while let Some(start) = rest.find(is_name) {
        let (before, from) = rest.split_at(start);
        let (word, after) = from.split_at(from.find(|next| !is_name(next)).unwrap_or(from.len()));
        let value = names.iter().find(|(name, _)| *name == word);
        written.push_str(before);
        written.push_str(value.map_or(word, |(_, value)| value));
        rest = after;
    }
    written.push_str(rest);

    written
}

/// The program that states a claim with its proof inside a type and calls what states it at each of `values`, the numbers it is over, the facts about them still the caller's; `None` where a binder is no number and no fact.
fn at_literals(row: &Row, values: &[fn(usize) -> usize]) -> Option<String> {
    let Ask::Claim(claim) = row.ask else {
        return None;
    };
    let all = binders(row)
        .into_iter()
        .map(|binder| binder.split_once(": "))
        .collect::<Option<Vec<_>>>()?;
    let is_number = |type_: &str| ["Nat", "Int"].contains(&type_);
    let (numbers, facts) = all
        .iter()
        .partition::<Vec<_>, _>(|(_, type_)| is_number(type_));
    if numbers.is_empty() || !facts.iter().all(|(_, type_)| type_.starts_with("Holds(")) {
        return None;
    }
    let called = values
        .iter()
        .enumerate()
        .map(|(call, value)| {
            let numbers = all
                .iter()
                .enumerate()
                .filter_map(|(at, (name, type_))| match *type_ {
                    "Nat" => Some((*name, value(at).to_string())),
                    "Int" => Some((*name, format!("+{}", value(at)))),
                    _ => None,
                })
                .collect::<Vec<_>>();
            let held = facts
                .iter()
                .map(|(name, type_)| format!("{name}: {}", at_values(type_, &numbers)))
                .collect::<Vec<_>>()
                .join(", ");
            let arguments = all
                .iter()
                .map(|(name, _)| at_values(name, &numbers))
                .collect::<Vec<_>>()
                .join(", ");
            format!("def called_{call}({held}) -> Nat => let own = Eq/sym(stated({arguments})); 0;")
        })
        .collect::<Vec<_>>()
        .join("\n");

    Some(fill!(
        r#"${HEADER}
        struct Proved(P: Prop): Type { proof: P }
        def proved(P: Prop, proof: P) -> Proved(P) => Proved { proof = proof };
        def stated(${binders}) -> Eq()(proved(${claim}, prove()), proved(${claim}, prove())) => Eq/refl();
        ${called}
        Io/pure(())"#,
        HEADER,
        binders = row.binders,
        claim,
        called,
    ))
}

#[test]
fn every_proof_stands_where_its_variables_are_literals() {
    // A proof over variables is one over what a call puts for them, in both checkers: each claim's proof stands in a type, and the type is read at naughts, at numbers going up and at numbers going down. A proof that took a case by a match on the comparison itself would be refused at every one, the comparison of two literals being no case equation.
    let values: [fn(usize) -> usize; 3] = [|_| 0, |at| at, |at| 20 - at];
    let programs = ROWS
        .iter()
        .filter_map(|row| at_literals(row, &values))
        .collect::<Vec<_>>();
    assert!(
        programs.len() > 50,
        "{} claims are over numbers and facts alone",
        programs.len()
    );
    let found = verdicts(programs, true);
    assert!(found.is_empty(), "{}", found.join("\n\n"));
}

/// Whether a binder states a fact nothing but the bound refers to: its type is a comparison, an equation or a decision, and what the row asks never names it — `ok` in `Nat/div(n, d, @ok)` is the division's own proof, which dropping would leave unbound.
fn is_fact(binder: &str, row: &Row) -> bool {
    let Some((name, type_)) = binder.split_once(':') else {
        return false;
    };
    let asked = match row.ask {
        Ask::Claim(claim) => [claim, ""],
        Ask::Body { result, body } => [result, body],
    };
    let named = format!("@{}", name.trim());
    let mentioned = asked.iter().any(|text| {
        text.match_indices(&named).any(|(at, _)| {
            !text[at + named.len()..]
                .starts_with(|next: char| next.is_alphanumeric() || next == '_')
        })
    });
    let stated = ["Eq()(", "Holds("]
        .iter()
        .any(|head| type_.trim().starts_with(head));
    stated && !mentioned
}

#[test]
fn every_fact_of_a_filled_row_is_needed() {
    // The mutation check: a filled row with one of its facts dropped is refused for its bound, so no row is filled by a fact it does not state. A guard is no binder, and is left in place.
    let mut found = Vec::new();
    for row in ROWS {
        let all = binders(row);
        for dropped in all.iter().filter(|binder| is_fact(binder, row)) {
            let kept = all
                .iter()
                .filter(|binder| binder != &dropped)
                .copied()
                .collect::<Vec<_>>()
                .join(", ");
            found.extend(
                verdicts(programs(&kept, &row.ask), false)
                    .into_iter()
                    .map(|report| format!("without `{dropped}`:\n{report}")),
            );
        }
    }
    assert!(found.is_empty(), "{}", found.join("\n\n"));
}

/// A bound that rests on a product of two facts is proved beside any number of facts on other numbers, which are multiplied by nothing: were they, six equations would run it out of its rows. The refusal is of a bound one too tight.
#[test]
fn a_bound_of_a_product_stands_beside_facts_on_other_numbers() {
    let beside = |equations: usize, claim: &str| {
        let binders = (0..equations)
            .map(|at| format!(", x{at}: Nat, h{at}: Eq()(x{at}, {at})"))
            .collect::<String>();
        typecheck(&format!(
            "{HEADER}\ndef row(i: Nat, j: Nat, w: Nat, h: Nat, p: Holds(i < h), q: Holds(j < w){binders}) -> Holds({claim}) => prove();\nIo/pure(())"
        ))
    };

    for equations in [0, 6, 20] {
        assert_eq!(beside(equations, "i * w + j < h * w"), Ok(()));
    }
    let refused = beside(20, "i * w + j + 1 < h * w").expect_err("a last cell stands at the bound");
    assert!(
        refused.contains("i * w + j + 1 < h * w") && !refused.contains("ran out"),
        "{refused}"
    );
}

/// `read`, which reads `List/get(xs, i)`, under `within: Holds(i <= List/length(xs))` and the guard it needs, `i != List/length(xs)`, written innermost or outermost of `unrelated` disequality guards over other variables.
fn guarded(unrelated: usize, innermost: bool, read: &str) -> String {
    let binders = (0..unrelated)
        .map(|at| format!(", x{at}: Nat, y{at}: Nat"))
        .collect::<String>();
    let mut guards = (0..unrelated)
        .map(|at| format!("x{at} != y{at}"))
        .collect::<Vec<_>>();
    let needed = "i != List/length(xs)".to_string();
    match innermost {
        true => guards.push(needed),
        false => guards.insert(0, needed),
    }
    let body = guards.iter().rev().fold(read.to_string(), |body, guard| {
        format!("match {guard} | true => {body} | false => 0 end")
    });
    format!(
        "{HEADER}\ndef row(xs: List(Nat), i: Nat, k: Nat, within: Holds(i <= List/length(xs)){binders}) -> Nat => {body};\nIo/pure(())"
    )
}

#[test]
fn a_split_opens_nearest_guard_first_and_one_a_bound_takes_nothing_of_is_dropped() {
    // The split a bound needs is the first opened where its guard is the nearest, so the guards around it are not read.
    let read = "List/get(xs, i)";
    assert_eq!(typecheck(&guarded(12, true, read)), Ok(()));

    // An arm inside that solves a variable holds every guard in its own frame, and the nearest is still the first opened.
    let solving = "match k | 0 => List/get(xs, i) | _ + 1 => 0 end";
    assert_eq!(typecheck(&guarded(12, true, solving)), Ok(()));

    // Where it is the outermost, every guard inside it is opened first, in one of its cases alone: what refutes that one takes nothing of the guard. In both, twelve would be 4 096 cases.
    assert_eq!(typecheck(&guarded(12, false, read)), Ok(()));
}

/// A fact that one of several holds is told once, whole, with a value it admits where the bound fails, and once as not read where one of them, however deep, states nothing the search reads. Where its cases run out of the cap the report says that, and gives no value: the ones found before the cases were read may be some the fact rules out.
#[test]
fn a_refusal_over_one_of_several_gives_no_value_they_rule_out() {
    let refusal = |binders: &str, claim: &str| {
        typecheck(&format!(
            "{HEADER}\ndef row({binders}) -> {claim} => prove(@{claim});\nIo/pure(())"
        ))
        .expect_err("the bound does not follow, or the cap is reached")
    };
    let admitted = refusal("b: Nat, p: Holds(b == 0 || b == 9600)", "Holds(0 < b)");
    assert_eq!(
        admitted.matches("a hypothesis, `p`").count(),
        1,
        "{admitted}"
    );
    assert!(
        admitted.contains("it fails at `b = 0`") && !admitted.contains("not read"),
        "{admitted}"
    );
    let silent = refusal(
        "h: (Nat) -> Bool, b: Nat, p: Holds(7 < b || h(0) || b == 2)",
        "Holds(0 < b)",
    );
    assert_eq!(silent.matches("a hypothesis, `p`").count(), 1, "{silent}");
    assert!(silent.contains("not read: a hypothesis, `p`"), "{silent}");

    let binders = ["a", "b", "c"].map(|name| {
        let sides = (0..16)
            .map(|value| format!("{name} == {value}"))
            .collect::<Vec<_>>()
            .join(" || ");
        format!("{name}: Nat, p{name}: Holds({sides})")
    });
    let stopped = refusal(&binders.join(", "), "Holds(a + b + c <= 45)");
    assert!(
        stopped.contains("ran out of its bound of 4096 derived rows")
            && !stopped.contains("fails at"),
        "{stopped}"
    );
    // So is one of a case a claim was taken apart into.
    let in_a_case = typecheck(&format!(
        "{HEADER}\ndef pick(t: Bool, a: Nat, b: Nat, c: Nat) -> Bool => match t | true => a + b + c <= 45 | false => true end;\ndef row(t: Bool, {}) -> Holds(pick(t, a, b, c)) => prove();\nIo/pure(())",
        binders.join(", ")
    ))
    .expect_err("the case is not shown before the cap is reached");
    assert!(
        in_a_case.contains("ran out of its bound of 4096 derived rows")
            && !in_a_case.contains("fails at"),
        "{in_a_case}"
    );
}

/// The cap bounds what splits a bound does turn on cost. Each pair's two differences are read by their cases, and the sum over the pairs is a case for each way all their orders fall: one is filled, and seven are refused for the cap and for nothing else.
#[test]
fn the_cap_bounds_the_splits_a_bound_turns_on() {
    let summed = |pairs: usize| {
        let sum = |term: fn(usize) -> String| (0..pairs).map(term).collect::<Vec<_>>().join(" + ");
        let binders = (0..pairs)
            .map(|at| format!("a{at}: Nat, b{at}: Nat"))
            .collect::<Vec<_>>()
            .join(", ");
        let least = sum(|at| format!("(b{at} + (a{at} - b{at}))"));
        let most = sum(|at| format!("(a{at} + (b{at} - a{at}))"));

        typecheck(&format!(
            "{HEADER}\ndef row({binders}) -> Holds({least} <= {most}) => prove();\nIo/pure(())"
        ))
    };

    assert_eq!(summed(1), Ok(()));
    let refused = summed(7).expect_err("the cap is reached");
    assert!(
        refused.contains("ran out of its bound of 4096 derived rows"),
        "{refused}"
    );
}

/// A search reads the facts of eight divisions and says where it stopped: eight halvings, one inside the other, leave no more than they began with, and nine, as true, are refused until a line in scope states the facts of one.
#[test]
fn a_search_reads_eight_divisions_and_says_that_it_ran_out() {
    let halved = |times: usize, stated: &str| {
        let halves = " / 2".repeat(times);

        typecheck(&format!(
            "{HEADER}\ndef row(x: Nat) -> Holds(x{halves} <= x) => {stated}prove();\nIo/pure(())"
        ))
    };

    assert_eq!(halved(8, ""), Ok(()));
    let refused = halved(9, "").expect_err("the ninth is left unread");
    let line = "let split = Nat/DivMod/of(x, 2);";
    for said in [
        "ran out of its bound of 8 divisions",
        "it left `x / 2` unread",
        line,
    ] {
        assert!(refused.contains(said), "{refused}");
    }
    assert_eq!(halved(9, line), Ok(()));
}

/// Facts that refute one another prove a claim the search reads nothing in, and where the search for that stops at a bound of its own the refusal says so, as it does of `False`: a truth value, and an equation at a type with no laws of its `==`, which says the laws it wants as well. Eight halvings are read, and nine once a line states the facts of one.
#[test]
fn a_search_for_a_contradiction_says_that_it_ran_out() {
    let claimed = |times: usize, stated: &str, claim: &str| {
        let halves = " / 2".repeat(times);

        typecheck(&format!(
            "{HEADER}\ndef row(@A: Type, use /std/ops/Eql(A), a: A, b: A, c: Bool, x: Nat, h: Holds(x < x{halves})) -> {claim} => {stated}prove();\nIo/pure(())"
        ))
    };
    let line = "let split = Nat/DivMod/of(x, 2);";

    for (claim, wanted) in [("False", false), ("Holds(c)", false), ("Eq()(a, b)", true)] {
        assert_eq!(claimed(8, "", claim), Ok(()), "`{claim}`");
        assert_eq!(claimed(9, line, claim), Ok(()), "`{claim}`");
        let refused = claimed(9, "", claim).expect_err("the ninth is left unread");
        assert!(
            refused.contains("ran out of its bound of 8 divisions"),
            "`{claim}`: {refused}"
        );
        assert_eq!(refused.contains("wanted: "), wanted, "`{claim}`: {refused}");
    }
}

/// `claim` over `x` and `y`, `stated` of them, beside `count` remainders of other numbers, which stand ahead of what is stated or after it.
fn beside_remainders(count: usize, ahead: bool, stated: &str, claim: &str) -> Result<(), String> {
    let others = (1..=count)
        .map(|at| format!("z{at}: Nat, h{at}: Holds(z{at} % 7 == 3)"))
        .collect::<Vec<_>>()
        .join(", ");
    let stated = format!("x: Nat, y: Nat, s: Holds({stated})");
    let binders = match ahead {
        true => format!("{others}, {stated}"),
        false => format!("{stated}, {others}"),
    };

    typecheck(&format!(
        "{HEADER}\ndef row({binders}) -> Holds({claim}) => prove();\nIo/pure(())"
    ))
}

/// Of more divisions than a search reads, those its facts join to the bound are read first, wherever the scope states them. One that no fact joins to it is no reason to keep back the values a bound fails at, which are told with the one left unread beside them.
#[test]
fn the_divisions_joined_to_a_bound_are_read_first_and_no_other_hides_its_values() {
    for ahead in [true, false] {
        let joined = |claim| beside_remainders(8, ahead, "y <= x % 7", claim);
        assert_eq!(joined("y <= 6"), Ok(()));
        let refused = joined("y <= 5").expect_err("a remainder by seven is six at the most");
        assert!(
            refused.contains("`y = 6`") && !refused.contains("ran out"),
            "{refused}"
        );

        let refused = beside_remainders(9, ahead, "x <= y", "y <= 3")
            .expect_err("nothing in scope bounds the number");
        for said in ["`y = 4`", "past a bound of 8 divisions"] {
            assert!(refused.contains(said), "{refused}");
        }
        assert!(!refused.contains("ran out"), "{refused}");
    }
}

/// What the products of the facts prove is found before any division is read, so it is proved beside as many remainders by the number they multiply.
#[test]
fn a_bound_the_products_prove_is_proved_beside_any_number_of_remainders() {
    let row = |count: usize, claim: &str| {
        let numbers = (1..=count)
            .map(|at| format!("a{at}: Nat, "))
            .collect::<String>();
        let stated = (1..=count)
            .map(|at| format!(", h{at}: Holds(a{at} % n + w <= a{at} + 9)"))
            .collect::<String>();
        typecheck(&format!(
            "{HEADER}\ndef row(n: Nat, w: Nat, {numbers}p: Holds(n != 0){stated}) -> Holds({claim}) => prove();\nIo/pure(())"
        ))
    };

    for count in [0, 8] {
        assert_eq!(row(count, "w <= n * w"), Ok(()));
        let refused = row(count, "n * w <= w").expect_err("two ones are more than one");
        assert!(refused.contains("undischarged bound"), "{refused}");
    }
}

/// Whether the values found break a division is asked on an allowance, so one that takes longer than a budget to compute at them ends no search: the bound beside it is proved by the cases read after it, and refused as a bound where they do not give it.
#[test]
fn a_division_long_to_compute_at_the_values_found_ends_no_search() {
    let row = |stated: &str, claim: &str| {
        typecheck(&format!(
            "{HEADER}\ndef slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;\ndef row(n: Nat, y: Nat, {stated}, r: Holds(y <= 3 || y <= 4)) -> Holds({claim}) => prove();\nIo/pure(())"
        ))
    };

    for stated in [
        "a: Holds(100000000 <= n), b: Holds(slow(n) % 5 <= y)",
        "a: Holds(4294967296 <= n), b: Holds(Nat/pow(2, n) % 5 <= y)",
    ] {
        assert_eq!(row(stated, "y <= 4"), Ok(()));
        let refused = row(stated, "y <= 3").expect_err("four is one of the two");
        assert!(refused.contains("undischarged bound"), "{refused}");
    }
}

/// A case a match leaves out is refuted from the guards nearest first too, though the arm that rules it out has solved the variable matched and holds every guard in its own frame: at `[]` the facts are `i <= j`, `j <= i` and the guard, which reduction puts in no order, so its split is what refutes them.
#[test]
fn a_case_left_out_is_refuted_by_the_nearest_guards_split() {
    let left_out = |needed: bool| {
        let binders = (0..14)
            .map(|at| format!(", x{at}: Nat, y{at}: Nat"))
            .collect::<String>();
        let guards = (0..14)
            .map(|at| format!("x{at} != y{at}"))
            .chain(needed.then(|| "i != List/length(xs) + j".to_string()))
            .collect::<Vec<_>>();
        let body = guards
            .iter()
            .rev()
            .fold("match xs | [h, ..t] => h end".to_string(), |body, guard| {
                format!("match {guard} | true => {body} | false => 0 end")
            });

        typecheck(&format!(
            "{HEADER}\ndef row(xs: List(Nat), i: Nat, j: Nat, most: Holds(i <= List/length(xs) + j), least: Holds(j <= i){binders}) -> Nat => {body};\nIo/pure(())"
        ))
    };

    assert_eq!(left_out(true), Ok(()));
    let refused = left_out(false).expect_err("nothing refutes the case");
    assert!(refused.contains("no arm matches `[]`"), "{refused}");
}

/// A disequality of a term with itself refutes whatever it is read beside. Neither case of its split can stand, so the split is opened before every other, and the ten disequalities beside it, whose cases are past the cap, open none of theirs.
#[test]
fn a_disequality_of_a_term_with_itself_is_asked_before_any_other() {
    for carrier in ["Nat", "Int"] {
        let others = (0..10)
            .map(|at| format!("x{at}: {carrier}, y{at}: {carrier}, p{at}: Holds(x{at} != y{at})"))
            .collect::<Vec<_>>()
            .join(", ");
        let itself = format!("a: {carrier}, itself: Holds(a != a)");
        for binders in [format!("{itself}, {others}"), format!("{others}, {itself}")] {
            assert_eq!(
                typecheck(&format!(
                    "{HEADER}\ndef row({binders}) -> Nat => match prove(@False) end;\nIo/pure(())"
                )),
                Ok(())
            );
        }
    }
}

/// A bound whose cases' products run out of a stage's cap, a fact that names one being tied to them, is answered by the stages around them: with a disequality in scope it is proved by the stage that reads it, and with none it is refused at the assignment the linear search found, `d = b`, rather than for the cap.
#[test]
fn a_stage_that_runs_out_is_passed_over() {
    let goal = "Holds(b - (d + 1) + 1 <= b - d)";
    let program = |binders: &str| {
        format!("{HEADER}\ndef row({binders}) -> {goal} => prove(@{goal});\nIo/pure(())")
    };
    assert_eq!(
        typecheck(&program(
            "b: Nat, d: Nat, p: Holds(d <= b), r: Holds(b * d <= 9), q: Holds(b != d)"
        )),
        Ok(())
    );
    let refused = typecheck(&program(
        "b: Nat, d: Nat, p: Holds(d <= b), r: Holds(b * d <= 9)",
    ))
    .expect_err("`d = b` falsifies the bound");
    assert!(
        refused.contains("it fails at") && !refused.contains("ran out"),
        "{refused}"
    );
}

/// Disequalities past a stage's cap are passed over as the products are, so what a later stage proves is proved beside any number of them. A bound that turns on one is refused for the cap and told no value: those found hold two numbers equal that the scope keeps apart. It is asked of the first two numbers and of the last, since whichever pair is read first is answered within the cap. Its report lists every disequality among the facts the search ran over, and says of none that it was not read.
#[test]
fn disequalities_that_run_out_are_passed_over() {
    const NUMBERS: usize = 14;

    let numbers = (0..NUMBERS).map(|at| format!(", x{at}: Nat, b{at}: Holds(x{at} < 1000)"));
    let apart = (0..NUMBERS).flat_map(|at| {
        (at + 1..NUMBERS).map(move |other| format!(", d{at}x{other}: Holds(x{at} != x{other})"))
    });
    let held = numbers.chain(apart).collect::<String>();
    let program = |goal: &str| {
        format!("{HEADER}\ndef row(a: Nat, b: Nat{held}) -> Holds({goal}) => prove();\nIo/pure(())")
    };

    assert_eq!(typecheck(&program("Nat/min(a, b) <= a")), Ok(()));
    let refused = typecheck(&program("0 < x0 + x1 && 0 < x12 + x13"))
        .expect_err("the search does not come to both pairs");
    assert!(
        refused.contains("ran out of its bound of 4096 derived rows")
            && !refused.contains("fails at")
            && !refused.contains("failing at"),
        "{refused}"
    );
    assert!(
        refused.contains("the facts in scope the search ran over:")
            && refused.contains("`d0x1`: `x0 != x1`")
            && refused.contains("`d12x13`: `x12 != x13`")
            && !refused.contains("not read: a hypothesis"),
        "{refused}"
    );
}

/// Where a stage ran out and no program is known to take the values left, the refusal says that the search ran out and names none of them. The bound may be true all the same, as this one is: `d * d < d * b` leaves no `d = b`.
#[test]
fn a_refusal_says_its_search_ran_out_where_no_program_takes_the_values_left() {
    let goal = "Holds(b - (d + 1) + 1 <= b - d)";
    let refused = typecheck(&format!(
        "{HEADER}\ndef row(b: Nat, d: Nat, p: Holds(d <= b), q: Holds(d * d < d * b)) -> {goal} => prove(@{goal});\nIo/pure(())"
    ))
    .expect_err("the products over its cases run out");
    assert!(
        refused.contains("ran out of its bound of 4096 derived rows")
            && !refused.contains("finds no proof")
            && !refused.contains("fails at")
            && !refused.contains("failing at"),
        "{refused}"
    );
}

/// A guard that an arm inside its own leaves over a name the guard has not proves what it says of that name, `x < 5` where `g(y)` is `some(x)`, and a bound past it is told with the guard read so. So it is inside a matched proof of what a field is.
#[test]
fn a_guard_left_over_a_name_it_has_not_proves_what_it_says_of_it() {
    let program = |[opened, closed]: [&str; 2], bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, List, Eq, print, prove}
            use /std/Bool/{Holds}
            def small(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def f(g: (Nat) -> Option(Nat), y: Nat, xs: List(Nat), u: {Nat, Nat}, e: Eq()(u.1, List/length(xs) + 1)) -> Nat =>
                match small(g(y))
                | true =>
                    match g(y)
                    | some(x) => ${opened} let _: Holds(x < ${bound}) = prove(); 0 ${closed}
                    | none() => 1
                    end
                | false => 2
                end;
            print("ok")
            "#,
            opened,
            closed,
            bound
        )
    };

    for arm in [["", ""], ["match e | refl() =>", "end"]] {
        assert_eq!(typecheck(&program(arm, "9")), Ok(()), "{arm:?}");

        let refused = typecheck(&program(arm, "4")).expect_err("the guard states less");
        assert!(
            refused.contains("undischarged bound")
                && refused.contains("a guard, `small(g(y))`: `x <= 4`")
                && !refused.contains("a proof was found and did not check"),
            "{arm:?}: {refused}"
        );
    }
}

/// A guard in scope that never ends keeps no bound from what else proves it, stuck as it is until an arm inside its own decides the call it waits on. A bound that nothing else proves is refused as a bound, and the guard is named with what computing it may spend. The control's guard ends.
#[test]
fn a_guard_too_long_to_compute_is_passed_over_and_named_where_the_bound_is_refused() {
    let program = |rounds: &str, bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, print, prove}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def long(o: Option(Nat)) -> Bool =>
                match o
                | some(_) => match slow(${rounds}) | 0 => true | _ + 1 => false end
                | none() => true
                end;
            def f(g: (Nat) -> Option(Nat), y: Nat, n: Nat, p: Holds(n < 3)) -> Nat =>
                match long(g(y))
                | true => match g(y) | some(_) => let _: Holds(n < ${bound}) = prove(); 0 | none() => 1 end
                | false => 2
                end;
            print("ok")
            "#,
            rounds,
            bound
        )
    };

    for rounds in ["3", "100000000"] {
        typecheck_within(2_000_000, &program(rounds, "4"))
            .unwrap_or_else(|error| panic!("the hypothesis proves the bound: {error}"));
    }

    let ended = typecheck_within(2_000_000, &program("3", "2")).expect_err("no fact proves it");
    assert!(
        ended.contains("undischarged bound") && !ended.contains("too long to compute"),
        "{ended}"
    );
    let refused =
        typecheck_within(2_000_000, &program("100000000", "2")).expect_err("no fact proves it");
    assert!(
        refused.contains("undischarged bound")
            && refused.contains("not read: a guard, `long(g(y))`, which takes too long to compute")
            && refused.contains("the budget is 2000000 units")
            && !refused.contains("it fails at")
            && !refused.contains("budget spent"),
        "{refused}"
    );
}

/// A guard that proves a bound does so however long it takes to compute, within the budget: one past the first reading is read again where nothing else proves the bound. The control's guard states less than the bound.
#[test]
fn a_guard_past_the_first_reading_still_proves_its_bound() {
    let program = |stated: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print, prove}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def small(n: Nat) -> Bool => match slow(20000) | 0 => n < ${stated} | _ + 1 => false end;
            def f(n: Nat) -> Nat =>
                match small(n) | true => let _: Holds(n < 9) = prove(); 0 | false => 1 end;
            print("ok")
            "#,
            stated
        )
    };

    assert_eq!(typecheck(&program("5")), Ok(()));
    let refused = typecheck(&program("12")).expect_err("the guard states less than the bound");
    assert!(
        refused.contains("undischarged bound") && !refused.contains("too long to compute"),
        "{refused}"
    );
}

/// A guard past the first reading, passed over by a bound proved without it, still proves the next one, which needs it: that so much was not enough is all that is remembered of it. The control's guard states less than the second bound.
#[test]
fn a_guard_passed_over_for_one_bound_still_proves_the_next() {
    let program = |stated: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print, prove}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def small(n: Nat) -> Bool => match slow(20000) | 0 => n < ${stated} | _ + 1 => false end;
            def f(n: Nat, m: Nat, p: Holds(m < 3)) -> Nat =>
                match small(n)
                | true =>
                    let _: Holds(m < 4) = prove();
                    let _: Holds(n < 9) = prove();
                    0
                | false => 1
                end;
            print("ok")
            "#,
            stated
        )
    };

    assert_eq!(typecheck(&program("5")), Ok(()));
    let refused = typecheck(&program("12")).expect_err("the guard states less than the bound");
    assert!(
        refused.contains("undischarged bound") && !refused.contains("too long to compute"),
        "{refused}"
    );
}

/// A hypothesis that is a tuple or a structure of proofs states what it is as well as what each of its fields does, so a claim of the same type is it. The control claims it of another number.
#[test]
fn a_hypothesis_read_by_its_fields_states_its_own_type_as_well() {
    let program = |claimed: &str| {
        fill!(
            r#"
            use /std/{Nat, print, prove}
            use /std/Bool/{Holds}
            struct Both(a: Nat): pub Prop { x: Holds(a < 5), y: Holds(a != 0) }
            def need(a: Nat, @ok: Both(a)) -> Nat => a;
            def f(${claimed};
            print("ok")
            "#,
            claimed
        )
    };

    for claimed in [
        "a: Nat, h: Both(a)) -> Both(a) => prove()",
        "a: Nat, h: {Holds(a < 5), Holds(a != 0)}) -> {Holds(a < 5), Holds(a != 0)} => prove()",
        "a: Nat, h: Both(a)) -> Nat => need(a)",
        "a: Nat, h: {Both(a), Nat}) -> Both(a) => prove()",
    ] {
        assert_eq!(typecheck(&program(claimed)), Ok(()), "{claimed}");
    }
    let refused = typecheck(&program(
        "a: Nat, b: Nat, h: Both(a)) -> Both(b) => prove()",
    ))
    .expect_err("the hypothesis is of another number");
    assert!(refused.contains("undischarged bound"), "{refused}");
}

/// The false arm of a guard that is a negation states what it negates, at any type and whatever that is, and each conjunct of it; its true arm states none of it, nor does the false arm of a guard that negates nothing.
#[test]
fn a_negations_false_arm_states_what_it_negates() {
    let program = |guard: &str, arm: &str, bound: &str| {
        let [taken, left] = match arm {
            "false" => ["true", "false"],
            _ => ["false", "true"],
        };
        fill!(
            r#"
            use /std/{Nat, Str, Bool, print, prove}
            use /std/Bool/{Holds}
            def f(s: Str, t: Str, p: Bool, q: Bool) -> Nat =>
                match ${guard}
                | ${taken} => 1
                | ${left} => let _: Holds(${bound}) = prove(); 0
                end;
            print("ok")
            "#,
            guard,
            taken,
            left,
            bound
        )
    };

    for (guard, bound) in [
        ("s != t", "s == t"),
        ("Bool/not(p)", "p"),
        ("Bool/not(p && q)", "p"),
        ("Bool/not(p && q)", "q"),
        ("Bool/not(p && q)", "p && q"),
    ] {
        assert_eq!(
            typecheck(&program(guard, "false", bound)),
            Ok(()),
            "{guard}"
        );
        let refused = typecheck(&program(guard, "true", bound))
            .expect_err("what a negation negates fails where the negation holds");
        assert!(refused.contains("undischarged bound"), "{refused}");
    }
    for (guard, bound) in [("p && q", "p"), ("p", "p"), ("Bool/not(p || q)", "p")] {
        let refused = typecheck(&program(guard, "false", bound))
            .expect_err("the guard's false arm does not state the bound");
        assert!(refused.contains("undischarged bound"), "{refused}");
    }
}

/// A hypothesis that two numbers differ is told over the operands its author wrote, as one that orders them is, and so is the negation of either.
#[test]
fn a_hypothesis_that_two_numbers_differ_is_told_as_it_was_written() {
    for (held, told) in [
        ("padded(n) != size", "padded(n) != size"),
        ("size < padded(n)", "size < padded(n)"),
        ("Bool/not(padded(n) == size)", "padded(n) != size"),
        ("Bool/not(padded(n) < size)", "size <= padded(n)"),
        ("Bool/not(padded(n) <= size)", "size < padded(n)"),
        ("Bool/not(n < size)", "size <= n"),
        ("Bool/not(i < Int/of_nat(size))", "Int/of_nat(size) <= i"),
        ("scaled(f, i, d) != size", "scaled(f, i, d) != size"),
        ("size < scaled(f, i, d)", "size < scaled(f, i, d)"),
    ] {
        let refused = typecheck(&fill!(
            "${HEADER}
def padded(n: Nat) -> Nat => n + 2;
def scaled(f: (Int) -> Nat, i: Int, d: Nat) -> Nat => f(i * Int/of_nat(d));
def row(f: (Int) -> Nat, i: Int, d: Nat, n: Nat, size: Nat, held: Holds(${held})) -> Holds(padded(n) + scaled(f, i, d) < size) => prove();
Io/pure(())",
            HEADER,
            held
        ))
        .expect_err("nothing bounds the sum");
        assert!(
            refused.contains(&format!("a hypothesis, `held`: `{told}`")),
            "{held}: {refused}"
        );
    }
}

/// What a statement that two numbers differ is over is read as it computes, though it is told as written: the call and what it comes to are one number, and `p.a`, which `first(p)` computes to a read of, states its own bound.
#[test]
fn a_disequality_over_a_call_is_read_as_what_the_call_comes_to() {
    let program = |signature: &str| {
        fill!(
            "${HEADER}
struct Small: Type { n: Nat, @ok: Holds(n < 1) }
struct Pair: Type { a: Small, b: Small }
def first(p: Pair) -> Nat => p.a.n;
def scaled(f: (Int) -> Nat, i: Int, d: Nat) -> Nat => f(i * Int/of_nat(d));
def row(${signature}) => prove();
Io/pure(())",
            HEADER,
            signature
        )
    };
    let numbers = "f: (Int) -> Nat, i: Int, d: Nat, w: Nat";
    let most = "most: Holds(f(i * Int/of_nat(d)) <= w)";

    for signature in [
        "p: Pair, x: Nat, held: Holds(first(p) != x)) -> Holds(0 < x".to_owned(),
        "p: Pair, x: Nat, held: Holds(p.a.n != x)) -> Holds(0 < x".to_owned(),
        "p: Pair) -> Holds(first(p) != 1".to_owned(),
        format!(
            "{numbers}, {most}, held: Holds(scaled(f, i, d) != w)) -> Holds(f(i * Int/of_nat(d)) < w"
        ),
        format!("{numbers}, held: Holds(scaled(f, i, d) < w)) -> Holds(f(i * Int/of_nat(d)) < w"),
    ] {
        assert_eq!(typecheck(&program(&signature)), Ok(()), "{signature}");
    }
    for signature in [
        "p: Pair, x: Nat, held: Holds(first(p) != x)) -> Holds(1 < x".to_owned(),
        format!("{numbers}, held: Holds(scaled(f, i, d) != w)) -> Holds(f(i * Int/of_nat(d)) < w"),
    ] {
        let refused = typecheck(&program(&signature)).expect_err("a fact it needs is left out");
        assert!(
            refused.contains("undischarged bound"),
            "{signature}: {refused}"
        );
    }
}

/// A disequality the arm around it refutes proves anything there, whatever number of others stands before it: it is settled as it is read, and no split waits on theirs.
#[test]
fn a_disequality_an_arm_refutes_waits_for_no_other() {
    const NUMBERS: usize = 14;

    let numbers = (0..NUMBERS).map(|at| format!("x{at}: Nat, "));
    let apart = (0..NUMBERS).flat_map(|at| {
        (at + 1..NUMBERS).map(move |other| format!("d{at}x{other}: Holds(x{at} != x{other}), "))
    });
    let held = numbers.chain(apart).collect::<String>();

    assert_eq!(
        typecheck(&format!(
            "{HEADER}\ndef row({held}last: Nat) -> Nat => match x12 == x13 | true => match prove(@False) end | false => last end;\nIo/pure(())"
        )),
        Ok(())
    );
}

/// A guard past the first reading that states a bound outright proves it as one within it does: beside a hypothesis too long to compute, which the bound does not need, and of an equation at `Bool`, whose own decision nothing proves. The controls' guard ends within the first reading.
#[test]
fn a_guard_past_the_first_reading_still_states_its_bound() {
    for (beside, guard, bound) in [
        (
            ", _q: Eq()(m, slow(100000000))",
            "long(n) && n < 9",
            "Holds(n < 9)",
        ),
        ("", "long(n) && odd(n)", "Eq()(odd(n), yes(0))"),
    ] {
        for rounds in ["3", "20000"] {
            let program = fill!(
                r#"
                use /std/{Nat, Bool, Eq, print, prove}
                use /std/Bool/{Holds}
                def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
                def odd(n: Nat) -> Bool => match n | 0 => false | k + 1 => Bool/not(odd(k)) end;
                def yes(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
                def long(n: Nat) -> Bool => match slow(${rounds}) | 0 => n < 5 | _ + 1 => false end;
                def f(n: Nat, m: Nat${beside}) -> Nat =>
                    match ${guard} | true => let _: ${bound} = prove(); m | false => 1 end;
                print("ok")
                "#,
                rounds,
                beside,
                guard,
                bound
            );

            typecheck_within(2_000_000, &program)
                .unwrap_or_else(|error| panic!("{rounds}: the guard states `{bound}`: {error}"));
        }
    }
}

/// A bound that equates a decision with what computes to a truth value is read as that decision, stated by a guard once computed, by a conjunct, or by none and proved by the search; and as it is written, where that is what the guard states. Its neighbour at the other truth value, or past what the guard says, is refused.
#[test]
fn a_bound_over_what_computes_to_a_truth_value_is_read_as_its_decision() {
    let program = |guard: &str, bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq, print, prove}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def odd(n: Nat) -> Bool => match n | 0 => false | k + 1 => Bool/not(odd(k)) end;
            def yes(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
            def both(n: Nat, rounds: Nat) -> Bool => match slow(rounds) | 0 => n < 9 && odd(n) | _ + 1 => false end;
            def equated(n: Nat, rounds: Nat) -> Bool => match slow(rounds) | 0 => odd(n) == yes(0) && n < 9 | _ + 1 => false end;
            def apart(n: Nat, rounds: Nat) -> Bool => match slow(rounds) | 0 => odd(n) == yes(1) && n < 9 | _ + 1 => false end;
            def f(n: Nat) -> Nat => match ${guard} | true => let _: ${bound} = prove(); 0 | false => 1 end;
            print("ok")
            "#,
            guard,
            bound
        )
    };

    for (guard, bound, neighbour) in [
        ("both(n, 3)", "Eq()(odd(n), yes(0))", "Eq()(odd(n), yes(1))"),
        (
            "both(n, 20000)",
            "Eq()(odd(n), yes(0))",
            "Eq()(odd(n), yes(1))",
        ),
        (
            "n < 5 && odd(n)",
            "Holds(odd(n) == yes(0))",
            "Holds(odd(n) == yes(1))",
        ),
        ("n < 9", "Eq()(n < 10, yes(0))", "Eq()(n < 8, yes(0))"),
        ("9 < n", "Eq()(n < 10, yes(1))", "Eq()(n < 11, yes(1))"),
        // What the guard states is the bound whole, and neither of what it is read as.
        (
            "equated(n, 3)",
            "Holds(odd(n) == yes(0))",
            "Holds(odd(n) == yes(1))",
        ),
        (
            "equated(n, 20000)",
            "Holds(odd(n) == yes(0))",
            "Holds(odd(n) == yes(1))",
        ),
        (
            "odd(n) == yes(0) && n < 9",
            "Holds(odd(n) == yes(0))",
            "Holds(odd(n) == yes(1))",
        ),
        (
            "apart(n, 3)",
            "Holds(odd(n) == yes(1))",
            "Holds(odd(n) == yes(0))",
        ),
    ] {
        assert_eq!(
            typecheck(&program(guard, bound)),
            Ok(()),
            "`{bound}` under `{guard}`"
        );
        let refusal = error(&program(guard, neighbour));
        assert!(
            refusal.contains("undischarged bound"),
            "`{neighbour}` under `{guard}`: {refusal}"
        );
    }
}

/// The search for a bound that turns on facts of two sides is on a budget of its own, and the check of what it finds is on its declaration's: a declaration that holds more such bounds than it can pay for is refused as it is elaborated.
#[test]
fn a_declaration_pays_for_the_check_of_every_proof_it_is_given() {
    let asking = |bounds: usize| {
        let asked = (0..bounds)
            .map(|more| fill!("need(a + b + c + d, ${most})", most = 8 + more))
            .collect::<Vec<_>>()
            .join(" + ");
        fill!(
            r#"
            use /std/{Nat, print}
            use /std/Bool/{Holds}
            def need(n: Nat, m: Nat, @_: Holds(n <= m)) -> Nat => n;
            def f(a: Nat, b: Nat, c: Nat, d: Nat,
                p: Holds(a == 1 || a == 2), q: Holds(b == 1 || b == 2),
                r: Holds(c == 1 || c == 2), s: Holds(d == 1 || d == 2)) -> Nat => ${asked};
            print("ok")
            "#,
            asked
        )
    };
    const BUDGET: u64 = 250_000;

    typecheck_within(BUDGET, &asking(1)).expect("one is paid for");
    let refused = typecheck_within(BUDGET, &asking(8)).expect_err("eight are not");
    assert!(
        refused.contains("budget spent") && !refused.contains("certifying"),
        "{refused}"
    );
}

/// The byte row: two hex digits make a byte, a fact scaled by a literal summed with another.
const BYTE: &str = "use /std/{Nat, Io}
use /std/Bool/{Holds}
def byte(a: Nat, b: Nat, p: Holds(a < 16), q: Holds(b < 16)) -> Holds(a * 16 + b < 256) => PROOF;
Io/pure(())";

#[test]
fn a_filled_row_files_the_same_proof_every_time() {
    // One program, one certificate, one proof: the search is deterministic, so the elaborated item is the same on every run. CI runs this on each platform it builds for.
    let omitted = "use /std/{Nat, Io, prove}
use /std/Bool/{Holds}
def byte(a: Nat, b: Nat, p: Holds(a < 16), q: Holds(b < 16)) -> Holds(a * 16 + b < 256) => prove(@Holds(a * 16 + b < 256));
Io/pure(())";
    let first = core_elab(omitted);
    assert_eq!(core_elab(omitted), first);
    let whole = SYNTAX.entailment.linear.whole.symbol();
    assert!(
        first.contains(&whole),
        "the byte row is proved by the theorem a certificate is checked by:\n{first}"
    );
}

#[test]
fn a_row_filled_on_a_retry_files_the_same_proof_every_time() {
    // `prove()` learns its proposition from the parameter it is passed to, so the bound is filled on a retry, which stands on the frames the two guards it follows from were registered in. They are read back in the order they were met, whatever the run, which `curios-elab`'s `a_frames_guards_are_read_back_in_the_order_they_were_recorded` holds at the store; this holds the proof it gives.
    let pinned = "use /std/{Nat, Io, prove}
use /std/Bool/{Holds}
def above(n: Nat, p: Holds(128 <= n)) -> Nat => n;
def within(n: Nat, lo: Nat, hi: Nat) -> Nat =>
    match Nat/in_range(n, lo, hi)
    | false => 0
    | true =>
        match 128 <= lo
        | false => 0
        | true => above(n, prove())
        end
    end;
Io/pure(())";
    let first = core_elab(pinned);
    assert_eq!(core_elab(pinned), first);
    assert!(
        first.contains(&SYNTAX.entailment.linear.whole.symbol()),
        "the bound is the sum of the range guard's first conjunct and the comparison:\n{first}"
    );
}

/// The byte row's proof as the procedure writes it, and the same with the weight its scaled fact is summed by moved off sixteen: a wrong certificate is a term neither checker takes. Each is the elaborated program's Curios/Core, the theorem found in it by its registry slot and the weight moved in its text. The certifier judges the text as it is written, and the elaborator the byte row's body read back from it, put in the place of the one the program wrote, as no program could write a term naming a declaration its module keeps private.
#[test]
fn a_certificate_corrupted_by_one_weight_is_refused_by_both_checkers() {
    let written = BYTE.replace("PROOF", "/std/prove()");
    let dump = core_elab(&written);
    let whole = SYNTAX.entailment.linear.whole.symbol();
    assert!(dump.contains(&whole), "{dump}");
    let checked = |text: &str| (certified(text), elaborated(&written, text));
    assert_eq!(checked(&dump), (Ok(()), Ok(())), "{dump}");
    for weight in [15, 17] {
        let (certifier, elaborator) = checked(&weighed(&dump, weight));
        let certifier = certifier.expect_err("the certifier took a wrong certificate");
        assert!(
            certifier.contains("refused: `/byte`"),
            "{weight}: {certifier}"
        );
        let elaborator = elaborator.expect_err("the elaborator took a wrong certificate");
        assert!(
            elaborator.contains("`true` and `false` differ"),
            "{weight}: {elaborator}"
        );
    }
}

/// `dump` with the byte row's scaled fact, the first its certificate lists, weighed by `weight` and not by sixteen.
fn weighed(dump: &str, weight: u32) -> String {
    let facts = dump
        .find("#List(")
        .expect("the certificate lists its facts");
    let at = facts
        + dump[facts..]
            .find("16,")
            .expect("the scaled fact is weighed by sixteen");
    format!("{}{weight},{}", &dump[..at], &dump[at + "16,".len()..])
}

/// The Curios/Core `text` judged by the certifier as `check` judges a `.crsc`.
fn certified(text: &str) -> Result<(), String> {
    enter_core_text_with_prelude(&Judging::default(), text)
        .map(|_| ())
        .map_err(|error| format!("{error:?}"))
}

/// The program `source` elaborated with the byte row's body the one the Curios/Core `text` writes.
fn elaborated(source: &str, text: &str) -> Result<(), String> {
    let contract = Term::intrinsic(Intrinsic::io_type(Term::tuple_type_unit()));
    let read = read_core_text(&Source::inline(text), &prelude_form_scope(), &contract)
        .expect("the text reads");
    let byte = Global::Authored(Authored::from(["byte"]));
    let body = read
        .declarations
        .items
        .iter()
        .find_map(|item| match item {
            Item::Def(definition) if definition.name == byte => Some(definition.body.clone()),
            _ => None,
        })
        .expect("the text writes the byte row");
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    let mut placed = false;
    let typechecked = typecheck_edited_with_prelude(&Judging::default(), &entrypoint, |program| {
        for item in program.declarations.items.iter_mut() {
            if let Item::Def(definition) = item
                && definition.name == byte
            {
                definition.body = embed(&body);
                placed = true;
            }
        }
    });
    assert!(placed, "the program declares the byte row");

    typechecked
        .map(|_| ())
        .map_err(|refused| format!("{refused:?}"))
}

#[test]
fn a_refused_bound_names_the_facts_it_considered_and_a_counterexample() {
    let refusal = |binders: &str, claim: &str| {
        let program =
            format!("{HEADER}\ndef row({binders}) -> {claim} => prove(@{claim});\nIo/pure(())");
        typecheck(&program).expect_err("the control is refused")
    };

    // A fact too weak for the goal: named, and a counterexample at the one value it leaves.
    let weak = refusal("i: Nat, n: Nat, p: Holds(i <= n)", "Holds(i < n)");
    assert!(
        weak.contains(
            "it does not follow from the facts in scope:\n│    a hypothesis, `p`: `i <= n`"
        ),
        "{weak}"
    );
    assert!(weak.contains("it fails at"), "{weak}");

    // An atom no fact bounds: named at the value the others were found at, without which they falsify nothing.
    let free = refusal("x: Int, y: Int", "Holds(x + y <= +3)");
    assert!(
        free.contains("it fails at:\n│    `x = +4`\n│    `y = +0`\n"),
        "{free}"
    );

    // A conjunction: the conjunct not proved, named at any depth, and what its own search found.
    let conjunct = refusal(
        "x: Nat, p: Holds(x < 10)",
        "Holds(x < 11 && (x < 12 && 5 <= x))",
    );
    assert!(
        conjunct.contains(
            "its conjunct `5 <= x` is not proved\n│  it does not follow from the facts in scope:\n│    a hypothesis, `p`: `x < 10`"
        ) && conjunct.contains("it fails at `x = "),
        "{conjunct}"
    );

    // A disjunction: what the facts say, and a value at which every side fails.
    let sides = refusal("x: Nat, p: Holds(x <= 9)", "Holds(x < 3 || 7 < x)");
    assert!(
        sides.contains(
            "it does not follow from the facts in scope:\n│    a hypothesis, `p`: `x <= 9`"
        ) && sides.contains("it fails at `x = "),
        "{sides}"
    );

    // A contradiction only the integers see, and no bound rounded to them: the counterexample holds a fraction, which no integer is, so the report says what the search found and nothing of the facts.
    let strip = "x: Int, y: Int, p: Holds(+27 <= 11 * x + 13 * y), q: Holds(11 * x + 13 * y <= +45), r: Holds(-10 <= 7 * x - 9 * y), s: Holds(7 * x - 9 * y <= +4)";
    let rational = refusal(strip, "Holds(x <= +0)");
    assert!(
        rational.contains("the search finds no proof from the facts in scope:")
            && rational.contains(
                "the search finds it failing at:\n│    `x = +1`\n│    `y = 16/13`\n│  each atom is read as a number of its own"
            ),
        "{rational}"
    );

    // A contradiction goal the search does not refute, at a fraction: the search's assignment, as the search's.
    let absurd = {
        let program =
            format!("{HEADER}\ndef row({strip}) -> Nat => match prove(@False) end;\nIo/pure(())");
        typecheck(&program).expect_err("the control is refused")
    };
    assert!(
        absurd.contains("the search finds no contradiction among the facts in scope:")
            && absurd.contains(
                "the search finds them all holding at:\n│    `x = 14/11`\n│    `y = +1`\n│  each atom is read as a number of its own"
            ),
        "{absurd}"
    );

    // An integer assignment no program takes: `Nat/pow(2, n)` reduces to 1 at `n = 0`, not to the 0 the search reads it as.
    let power = {
        let program = format!(
            "{HEADER}\ndef row(n: Nat, p: Holds(Nat/pow(2, n) <= n)) -> Nat => match prove(@False) end;\nIo/pure(())"
        );
        typecheck(&program).expect_err("the control is refused")
    };
    assert!(
        power.contains(
            "the search finds them all holding at:\n│    `Nat/pow(2, n) = 0`\n│    `n = 0`\n│  each atom is read as a number of its own"
        ),
        "{power}"
    );

    // A guard written through `Cmp` is recorded as written and as the dispatch resolves, and is one fact.
    let guarded = {
        let program = format!(
            "{HEADER}\ndef row(n: Nat) -> Nat => match n <= 0x7F | true => match prove(@False) end | false => 0 end;\nIo/pure(())"
        );
        typecheck(&program).expect_err("the control is refused")
    };
    assert_eq!(guarded.matches("a guard,").count(), 1, "{guarded}");

    // A decision the procedure reads nothing in says nothing new.
    let silent = refusal("b: Bool", "Holds(b)");
    assert!(!silent.contains("facts in scope"), "{silent}");
}

/// Two calls of one function at arguments a law of the ring makes one are equal at every value, and the search, which reads each as a number of its own, finds values that hold them apart: no program takes such values, so the report names the two calls and none of them, whatever stands between the function and the numbers. Where no law makes the arguments one, two literals of one kind among them, the values stand.
#[test]
fn a_refused_bound_gives_no_values_apart_to_calls_a_law_makes_equal() {
    let report = |at: &str, asked: &str| {
        let program = format!(
            "{HEADER}\ndef row(f: (Nat) -> Nat, g: (Byte) -> Nat, h: (Nat) -> Byte, j: (Int) -> Nat, x: Nat, y: Nat, held: Holds({at} < 10)) -> Holds({asked} < 10) => prove();\nIo/pure(())"
        );
        typecheck(&program).expect_err("the bound is refused")
    };

    for (at, asked) in [
        ("f(x + y)", "f(y + x)"),
        ("f(f(x + y))", "f(f(y + x))"),
        ("g(h(x * (y + 1)))", "g(h(x * y + x))"),
        ("f(Nat/and(x + y, x))", "f(Nat/and(y + x, x))"),
    ] {
        let equal = report(at, asked);
        assert!(
            equal.contains(&format!(
                "the search finds no proof from the facts in scope:\n│    a hypothesis, `held`: `{at} < 10`\n│  `{asked}` and `{at}` are equal by a law of their arguments\n│  the search applies no law inside a call\n│  it reads each call as a number of its own\n│  prove them equal above the call: `Eq/cong` over `prove()`\n│  the search then reads that proof as a fact"
            )) && !equal.contains(" = "),
            "{equal}"
        );
    }

    // The way out the report names is one.
    let bound = format!(
        "{HEADER}\ndef row(f: (Nat) -> Nat, x: Nat, y: Nat, held: Holds(f(x + y) < 10)) -> Holds(f(y + x) < 10) =>\n    let same: Eq()(f(y + x), f(x + y)) = Eq/cong(f, prove());\n    prove();\nIo/pure(())"
    );
    assert!(typecheck(&bound).is_ok());

    for (at, asked) in [
        ("f(x + x)", "f(y + x)"),
        ("f(3)", "f(2)"),
        ("g(3)", "g(2)"),
        ("j(+3)", "j(+2)"),
        ("f(x + 2)", "f(x + 1)"),
        ("f(Nat/and(x, y))", "f(Nat/or(x, y))"),
    ] {
        let apart = report(at, asked);
        assert!(
            apart.contains(" = ") && !apart.contains("by a law"),
            "{apart}"
        );
    }
}

/// An equation an arm matched on is told as its author declared it, though the arm holds it at one term twice, and one declared so is not told.
#[test]
fn a_matched_equation_is_told_as_it_was_declared() {
    let report = |body: &str| {
        let program = fill!(
            "${HEADER}
def told(b: Bool, @_: Holds(b)) -> Nat => 1;
def row(table: List(Nat), u: {List(Nat), Nat}, n: Nat, e: Eq()(u.1, List/length(table) + 1), same: Eq()(n, n)) -> Nat => ${body};
Io/pure(())",
            HEADER,
            body
        );
        typecheck(&program).expect_err("the bound is refused")
    };

    for body in ["told(n <= 8)", "match e | refl() => told(n <= 8) end"] {
        let refused = report(body);
        for line in [
            "a hypothesis, `e`: `u.1 <= List/length(table) + 1`",
            "a hypothesis, `e`: `List/length(table) < u.1`",
        ] {
            assert!(refused.contains(line), "{body}: {refused}");
        }
        for silent in ["`u.1 <= u.1`", "`n <= n`"] {
            assert!(!refused.contains(silent), "{body}: {refused}");
        }
    }
}

/// Where the report's budget ends ahead of the question whether a law makes two calls equal, the values that part them are told as the search's and never as a program's, and the report says that it ran out: two sums apart in their order alone, over a product of twenty sums, whose polynomial costs more to write out than the budget holds. Over a product of two the law is found under the same budget.
#[test]
fn a_refused_bound_whose_law_is_not_reached_says_its_report_ran_out() {
    let report = |factors: usize| {
        let names = (0..factors)
            .map(|at| format!("x{at}: Nat, "))
            .collect::<String>();
        let product = (0..factors)
            .map(|at| format!("(x{at} + y)"))
            .collect::<Vec<_>>()
            .join(" * ");
        let program = format!(
            "{HEADER}\ndef row(f: (Nat) -> Nat, a: Nat, y: Nat, {names}held: Holds(f({product} + a) < 10)) -> Holds(f(a + {product}) < 10) => prove();\nIo/pure(())"
        );
        typecheck_within(1 << 20, &program).expect_err("the bound is refused")
    };

    let found = report(2);
    assert!(
        found.contains("are equal by a law of their arguments") && !found.contains("ran out"),
        "{found}"
    );

    let unreached = report(20);
    assert!(
        unreached.contains("the search finds it failing at")
            && unreached.contains("each atom is read as a number of its own")
            && unreached.contains("this report ran out of its budget")
            && !unreached.contains("it fails at")
            && !unreached.contains("budget spent"),
        "{unreached}"
    );
}

/// A text and a character are shown whole in what a refused bound says: no line reads the proof either holds of itself, and a code or a byte's number a bound fails at is its literal. A code no character has is none a bound fails at, since a character's own proof says which it has: past the last before the surrogates, the first after them. A program's own structure is read by its fields as ever.
#[test]
fn a_refused_bound_reads_no_field_of_a_text_or_a_character() {
    let refusal = |items: &str, binders: &str, claim: &str| {
        let program = format!(
            "{HEADER}\n{items}\ndef row({binders}) -> {claim} => prove(@{claim});\nIo/pure(())"
        );
        typecheck(&program).expect_err("the control is refused")
    };

    let beside = refusal("", "s: Str, k: Char, n: Nat", "Holds(n <= 255)");
    assert!(
        beside.contains("it fails at `n = 256`") && !beside.contains("valid"),
        "{beside}"
    );

    let code = refusal("", "c: Char", "Holds(c.code < 0x5B)");
    assert!(
        code.contains("it fails at `c = '['`") && !code.contains("valid"),
        "{code}"
    );

    // A character no reader could tell, one of private use or one that is none, is its code.
    for (bound, code) in [("0xD800", "E000"), ("0xFFFE", "FFFE")] {
        let untold = refusal("", "c: Char", &format!("Holds(c.code < {bound})"));
        let told = format!("it fails at `c = '\\u{{{code}}}'`");
        assert!(untold.contains(&told), "{untold}");
    }

    let byte = refusal("", "b: Byte", "Holds(Byte/to_nat(b) < 200)");
    assert!(byte.contains("it fails at `b = 0xC8`"), "{byte}");

    let named = "pub struct Named: pub Type { size: Nat, label: Str, @ok: Eq()(label, \"a\") }";
    let own = refusal(named, "v: Named", "Holds(v.size <= 255)");
    assert!(
        own.contains("not read: a proof field, `v.ok`")
            && own.contains("the search finds it failing at `v.size = 256`"),
        "{own}"
    );
}

/// Values a program takes are said to fail the bound only where every fact in scope was read. `h` says that `y` is at most 3 and is read by no search, and it names no local of the bound: it is told as not read all the same, naming one the values are of. Without it, and beside one that names neither, the bound does fail at them.
#[test]
fn a_bound_is_said_to_fail_where_every_fact_was_read() {
    let report = |hypothesis: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, prove}
            use /std/Bool/{Holds}
            induct Small: (Nat) -> Prop | mk(y: Nat, e: Holds(y <= 3)): (y) end
            def f(x: Nat, y: Nat, z: Nat, ${hypothesis}p: Holds(x < y)) -> Holds(x < 5) => prove();
            /std/print("")
            "#,
            hypothesis
        ))
    };

    let unread = report("h: Small(y), ");
    assert!(
        unread.contains("the search finds it failing at")
            && unread.contains("not read: a hypothesis, `h`")
            && !unread.contains("it does not follow from"),
        "{unread}"
    );
    for hypothesis in ["", "h: Small(z), "] {
        let failing = report(hypothesis);
        assert!(
            failing.contains("it does not follow from the facts in scope")
                && failing.contains("it fails at")
                && !failing.contains("not read"),
            "`{hypothesis}`: {failing}"
        );
    }
}

/// Nor is it said to fail at a list of what a function shows to have no value, by itself or through what another answers, in whichever order the two stand. One that answers a type with a value shows no such thing, nor does one that says it of another type.
#[test]
fn a_bound_is_not_said_to_fail_where_a_function_shows_there_is_no_value() {
    let report = |given: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, List, prove}
            use /std/Bool/{Holds}
            induct Empty: pub Type end
            def f(${given}, xs: List(A)) -> Holds(List/length(xs) <= 0) => prove();
            /std/print("")
            "#,
            given
        ))
    };

    let doubted = "the search finds it failing at";
    let told = "it fails at";
    for (given, said) in [
        ("A: Type, e: (A) -> Empty", doubted),
        ("A: Type, B: Type, e: (A) -> B, g: (B) -> Empty", doubted),
        ("A: Type, B: Type, g: (B) -> Empty, e: (A) -> B", doubted),
        ("A: Type, e: (A) -> Nat", told),
        ("A: Type, B: Type, e: (A) -> B, g: (B) -> Nat", told),
        ("A: Type, B: Type, e: (A) -> Nat, g: (B) -> Empty", told),
    ] {
        let refusal = report(given);
        assert!(
            refusal.contains("undischarged bound") && refusal.contains(said),
            "`{given}`: {refusal}"
        );
    }
}

/// A proposition in scope the procedure cannot read is named where it mentions a local the bound does, whatever it states: a family's proposition, an equation at a type that is no carrier, and a decision the view does not open alike. An equation over a type parameter, which says nothing of `x`, and a hypothesis that is no proposition are left out.
#[test]
fn a_refused_bound_names_each_proposition_it_could_not_read_that_mentions_it() {
    let refusal = |declarations: &str, binders: &str| {
        let program = format!(
            "{HEADER}\n{declarations}\ndef row({binders}) -> Holds(x < 5) => prove(@Holds(x < 5));\nIo/pure(())"
        );
        typecheck(&program).expect_err("the control is refused")
    };
    let even = refusal(
        "induct Even: (Nat) -> Prop\n| zero(): (0)\n| twice(n: Nat, e: Even(n)): (n + 2)\nend",
        "x: Nat, h: Even(x)",
    );
    let option = refusal("", "x: Nat, o: Option(Nat), h: Eq()(o, Option/some(x))");
    let decision = refusal("", "f: (Nat) -> Bool, x: Nat, h: Holds(f(x))");
    let parameter = refusal("", "@A: Type, a: A, b: A, h: Eq()(a, b), x: Nat");

    for report in [&even, &option, &decision] {
        assert!(report.contains("not read: a hypothesis, `h`"), "{report}");
    }
    assert!(!parameter.contains("a hypothesis, `h`"), "{parameter}");
    for report in [&even, &option, &decision, &parameter] {
        assert!(!report.contains("a hypothesis, `x`"), "{report}");
    }
}

/// A bound that needs what two arms say of one call of the function being defined, a check of it and a match on it, follows from them: checked and then matched, matched and then checked, the call bound by a `let`, and the call one of another function of the same recursion. So it does beside a matched proof of what a field is, a computed length. A bound one short of what the two say is refused as one nothing discharged, and as no defect to report. Beside a fact no arm could record of its scrutinee, a matched proof that solves nothing, two sums being one, the two are not put together: the bound is refused by that call and a way round it, as no defect to report, and the way round is accepted, a function handed the value checking and matching its parameter.
#[test]
fn a_bound_follows_from_what_two_arms_say_of_the_functions_own_call() {
    let program = |declared: &str, bound: &str, call: &str| {
        let declared = declared.replace("BOUND", bound);

        fill!(
            r#"
            use /std/{Nat, Bool, List, Eq}
            use /std/Bool/{Holds}

            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            ${declared}

            /std/print(Nat/to_str(${call}))
            "#,
            declared,
            call
        )
    };

    for declared in [
        "def size(xs: List(Nat)) -> Nat =>\n    match xs\n    | [] => 0\n    | [_, ..t] => match size(t) < 10 | false => 0 | true => match size(t) | 0 => 0 | w + 1 => told(BOUND) end end\n    end;",
        "def size(xs: List(Nat)) -> Nat =>\n    match xs\n    | [] => 0\n    | [_, ..t] => match size(t) | 0 => 0 | w + 1 => match size(t) < 10 | false => 0 | true => told(BOUND) end end\n    end;",
        "def size(xs: List(Nat)) -> Nat =>\n    match xs\n    | [] => 0\n    | [_, ..t] => let s = size(t); match s < 10 | false => 0 | true => match s | 0 => 0 | w + 1 => told(BOUND) end end\n    end;",
        "def size(xs: List(Nat)) -> Nat =>\n    match xs\n    | [] => 0\n    | [_, ..t] => match other(t) < 10 | false => 0 | true => match other(t) | 0 => 0 | w + 1 => told(BOUND) end end\n    end;\ndef other(xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..t] => size(t) end;",
    ] {
        assert_eq!(
            run(&program(declared, "w <= 8", "size([4, 5])")),
            b"0",
            "{declared}"
        );

        let refused = error(&program(declared, "w <= 7", "size([4, 5])"));
        assert!(
            refused.contains("undischarged bound")
                && !refused.contains("did not check")
                && !refused.contains(DEFECT_LINE),
            "{declared}: {refused}"
        );
    }

    let beside = |bound: &str| {
        program(
            "def size(xs: List(Nat), table: List(Nat), u: {List(Nat), Nat}, e: Eq()(u.1, List/length(table) + 1)) -> Nat =>\n    match e | refl() =>\n    match xs\n    | [] => 0\n    | [_, ..t] => match size(t, table, u, e) < 10 | false => 0 | true => match size(t, table, u, e) | 0 => 0 | w + 1 => told(BOUND) end end\n    end end;",
            bound,
            "size([4, 5], [], ([], 1), Eq/refl())",
        )
    };
    assert_eq!(run(&beside("w <= 8")), b"0");

    let refused = error(&beside("w <= 7"));
    assert!(
        refused.contains("undischarged bound")
            && !refused.contains("did not check")
            && !refused.contains(DEFECT_LINE),
        "{refused}"
    );

    let standing = "xs: List(Nat), a: Nat, b: Nat, c: Nat, e: (n: Nat) -> Eq()(a + b, c + 2)";
    let call = "size([4, 5], 1, 1, 0, (_) => Eq/refl())";
    let refused = error(&program(
        &fill!(
            "def size(${standing}) -> Nat =>\n    match e(0) | refl() =>\n    match xs\n    | [] => 0\n    | [_, ..t] => match size(t, a, b, c, e) < 10 | false => 0 | true => match size(t, a, b, c, e) | 0 => 0 | w + 1 => told(BOUND) end end\n    end end;",
            standing
        ),
        "w <= 8",
        call,
    ));

    for said in [
        "undischarged bound",
        "two tests here read a call of a function still being defined\n│  it is `size(t, a, b, c, e)`",
        "hand the call to a function, and test its parameter there",
    ] {
        assert!(refused.contains(said), "{said}: {refused}");
    }
    assert!(
        !refused.contains("did not check") && !refused.contains(DEFECT_LINE),
        "{refused}"
    );

    let through = program(
        &fill!(
            "def row(s: Nat) -> Nat => match s < 10 | false => 0 | true => match s | 0 => 0 | w + 1 => told(BOUND) end end;\ndef size(${standing}) -> Nat => match e(0) | refl() => match xs | [] => 0 | [_, ..t] => row(size(t, a, b, c, e)) end end;",
            standing
        ),
        "w <= 8",
        call,
    );

    assert_eq!(run(&through), b"0");
}

/// An arm assumes again each hypothesis its case re-types, and the facts are read at each local's innermost binding: a refusal names such a hypothesis once, as the arm states it.
#[test]
fn a_refusal_names_a_hypothesis_its_arm_retypes_once() {
    let program = format!(
        "{HEADER}\ndef first(l: List(Nat), q: Holds(List/length(l) <= 3)) -> Nat =>\n    match l\n    | [] => match prove(@False) end\n    | [x, .._] => x\n    end;\nIo/pure(())"
    );

    let refusal = typecheck(&program).expect_err("the empty case is no contradiction");

    assert_eq!(refusal.matches("a hypothesis, `q`").count(), 1, "{refusal}");
}

/// What a matched equation says is told of the term it names, as its two bounds, and not again of what its arm solves that term to, `4 <= 4`: of a field as of a variable.
#[test]
fn a_refusal_tells_a_matched_equation_once() {
    for (parameters, known, asked) in [
        ("u: {Nat, Nat}, e: Eq()(u.1, 4)", "u.1", "u.0"),
        ("a: Nat, v: Nat, e: Eq()(v, 4)", "v", "a"),
    ] {
        let program = format!(
            "{HEADER}\ndef f({parameters}) -> Nat =>\n    match e | refl() => let _: Holds({asked} < 4) = prove(); 0 end;\nIo/pure(())"
        );

        let refusal = typecheck(&program).expect_err("nothing bounds what is asked");

        assert!(
            refusal.contains(&format!(
                "in scope:\n│    a hypothesis, `e`: `{known} <= 4`\n│    a hypothesis, `e`: `4 <= {known}`\n│  it fails at `{asked} = 4`"
            )),
            "{refusal}"
        );
    }
}

/// A counterexample names an atom as the bound states it, as the facts beside it are named: a call by its name, where the view read the body it unfolds to. Through a parameter's bound the statement is the signature's, and through the proposition `prove()` leaves implicit it is the solution of a metavariable.
#[test]
fn a_counterexample_spells_an_atom_as_the_bound_states_it() {
    let at = "def at(f: (Nat) -> Nat, x: Nat) -> Nat => f(x + 1);";
    for body in [
        "def needs(f: (Nat) -> Nat, x: Nat, @_: Holds(0 < at(f, x))) -> Nat => x;\ndef row(f: (Nat) -> Nat, x: Nat) -> Nat => needs(f, x);",
        "def row(f: (Nat) -> Nat, x: Nat) -> Holds(0 < at(f, x)) => prove();",
    ] {
        let refused = typecheck(&format!("{HEADER}\n{at}\n{body}\nIo/pure(())"))
            .expect_err("the control is refused");
        assert!(
            refused.contains("it fails at `at(f, x) = 0`"),
            "{body:?} reported {refused}"
        );
    }
}

/// A proof is found of the statement `prove()` leaves implicit as of the same statement written, over a call not shown to end as over any value: through a `let` standing for the call, through one standing for a part of the sum another stands for, and of a statement that writes the call itself.
#[test]
fn a_proof_is_found_of_a_statement_over_a_call_not_shown_to_end() {
    let over = |body: &str| {
        typecheck(&format!(
            "{HEADER}\ndef spin(n: Nat) -> Nat => spin(n);\n{body}\nIo/pure(())"
        ))
    };

    for asked in ["prove()", "prove(@Holds(r <= r + 1))"] {
        let accepted = over(&format!(
            "def row(n: Nat) -> Nat => let r = spin(n); let _p: Holds(r <= r + 1) = {asked}; r;"
        ));
        assert!(accepted.is_ok(), "{asked}: {accepted:?}");
    }

    // A part of a sum a `let` stands for: by a `let` of its own, through a second one, inside a difference, in a field of a tuple, and by the field of a tuple the sum reads it from. Then the call itself, in the statement and as a part of a tuple's field that no `let` names.
    for body in [
        "def row(n: Nat) -> Nat => let s = spin(n); let r = s + 1; let _p: Holds(r <= r) = prove(); r;",
        "def row(n: Nat) -> Nat => let s = spin(n); let r = s + 1; let t = r + 1; let _p: Holds(r <= t) = prove(); t;",
        "def row(n: Nat) -> Nat => let s = spin(n); let t = s - 1; let r = t + 1; let _p: Holds(r <= r) = prove(); r;",
        "def row(n: Nat) -> Nat => let s = spin(n); let p = (s + 1, 0); let _p: Holds(p.0 <= p.0) = prove(); s;",
        "def row(n: Nat) -> Nat => let p = (spin(n), 0); let r = p.0 + 1; let _p: Holds(r <= r) = prove(); r;",
        "def row(n: Nat) -> Nat => let _p: Holds(spin(n) <= spin(n) + 1) = prove(); n;",
        "def row(n: Nat) -> Nat => let p = (spin(n) + 1, 0); let _p: Holds(p.0 <= p.0) = prove(); n;",
    ] {
        let accepted = over(body);
        assert!(accepted.is_ok(), "{body}: {accepted:?}");
    }

    // What the bound does not stand on is never read, whatever it would cost: a `let` beside the ones it does, and the value of a field an arm matched on, which is there what the arm says it is.
    for body in [
        "def row(x: Nat) -> Nat => let b = slow(100000000); let p = (b, x / 2 + 1); let _p: Holds(p.1 <= p.1) = prove(); x;",
        "def row(x: Nat) -> Nat => let p = (slow(x + 100000000), 0); match p.0 | 0 => 0 | _k + 1 => let _p: Holds(p.0 <= p.0) = prove(); 0 end;",
    ] {
        let accepted = over(&format!(
            "def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;\n{body}"
        ));
        assert!(accepted.is_ok(), "{body}: {accepted:?}");
    }

    // The control states of the call what no value of it need meet.
    let refused =
        over("def row(n: Nat) -> Nat => let _p: Holds(spin(n) + 1 <= spin(n)) = prove(); n;")
            .expect_err("nothing proves the statement");
    assert!(refused.contains("undischarged bound"), "{refused}");
}

/// A recursive call the procedure read one unfolding past is named wherever a report shows it, as every other term of a report is, and never spelled as the body it opens to: an atom of a counterexample, under a refused bound and under a goal standing at one, a fact and an atom of a case no arm takes, and the proposition a bound reduces to.
#[test]
fn a_refusal_names_a_recursive_call_the_procedure_unfolded() {
    let refused = |items: &str, why: &str| {
        typecheck(&format!(
            "{HEADER}\npub def double(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => double(p) + 2 end;\n{items}\nIo/pure(())"
        ))
        .expect_err(why)
    };

    let bound = refused(
        "pub def one(n: Nat) -> Byte => Byte/of_nat(double(n + 1));",
        "a double past 255 is no byte",
    );
    assert!(
        bound.contains("the search finds it failing at `double(n) = 254`"),
        "{bound}"
    );

    let goal = refused(
        "pub def one(n: Nat) -> Byte => Byte/of_nat(double(n + 1), @?);",
        "a goal stands at the bound",
    );
    assert!(
        goal.contains("the search finds it failing at `double(n) = 254`"),
        "{goal}"
    );

    let case = refused(
        "pub def f(n: Nat, q: Holds(double(n + 1) < 5)) -> Nat => match double(n + 1) < 3 | true => 0 end;",
        "the false case is left out",
    );
    assert!(
        case.contains("a guard that failed, `double(n + 1) < 3`: `1 <= double(n)`"),
        "{case}"
    );
    assert!(
        case.contains("the search finds them all holding at `double(n) = 1`"),
        "{case}"
    );

    let reduct = refused(
        "pub induct Missing: (Nat) -> pub Prop end\npub def Doubled(n: Nat) -> Prop => Missing(double(n + 1));\npub def doubled(n: Nat, @_: Doubled(n)) -> Nat => n;\npub def ask(n: Nat) -> Nat => doubled(n);",
        "nothing proves a family of no constructors",
    );
    assert!(
        reduct.contains("which reduces to `Missing(double(n) + 2)`"),
        "{reduct}"
    );
}

/// A recursive predicate states its conjuncts past the arm its argument takes, whatever joins them: the operator, a program's own function of the same match, or that match written in place. At a variable it takes no arm and states nothing.
#[test]
fn a_recursive_predicate_states_its_conjuncts_past_an_arm_whatever_joins_them() {
    let program = |step: &str, list: &str| {
        fill!(
            r#"${HEADER}
            def both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;
            def every(xs: List(Str), p: (Str) -> Bool) -> Bool =>
                match xs | [] => true | [x, ..rest] => ${step} end;
            def first(x: Str, rest: List(Str), p: (Str) -> Bool, held: Holds(every(${list}, p))) -> Holds(p(x)) =>
                prove();
            Io/pure(())"#,
            HEADER,
            step,
            list,
        )
    };

    for step in [
        "p(x) && every(rest, p)",
        "both(p(x), every(rest, p))",
        "match p(x) | true => every(rest, p) | false => false end",
    ] {
        typecheck(&program(step, "[x, ..rest]"))
            .unwrap_or_else(|report| panic!("{step}: {report}"));
        let report = typecheck(&program(step, "rest")).expect_err("a variable takes no arm");
        assert!(
            report.contains("nothing discharged `Holds(p(x))`"),
            "{step}: {report}"
        );
    }
}

/// What a recursion comes to past an arm is read of a bound and of a guard as of a hypothesis, of an `||` that fails as of an `&&` that holds, at each of a few elements written out, and where a test around it is what decides the arm. Where nothing is known of `n`, `upto(n, p)` takes no arm and is not opened: opened there it would be opened at `n - 1`, and again, for as long as the budget lasts.
#[test]
fn a_recursion_is_read_past_an_arm_wherever_it_stands_and_opened_past_none() {
    let program = |asked: &str| {
        fill!(
            r#"${HEADER}
            def every(xs: List(Str), p: (Str) -> Bool) -> Bool =>
                match xs
                | [] => true
                | [x, ..rest] => match p(x) | true => every(rest, p) | false => false end
                end;
            def low(xs: List(Nat)) -> Bool =>
                match xs
                | [] => false
                | [x, ..rest] => match x < 3 | true => true | false => low(rest) end
                end;
            def upto(n: Nat, p: (Nat) -> Bool) -> Bool =>
                match n == 0
                | true => true
                | false => match p(n - 1) | true => upto(n - 1, p) | false => false end
                end;
            ${asked}
            Io/pure(())"#,
            HEADER,
            asked,
        )
    };

    for asked in [
        "def bound(x: Str, rest: List(Str), p: (Str) -> Bool, one: Holds(p(x)), more: Holds(every(rest, p))) -> Holds(every([x, ..rest], p)) => prove();",
        "def guard(x: Str, rest: List(Str), p: (Str) -> Bool, next: (Holds(p(x))) -> Nat) -> Nat => match every([x, ..rest], p) | true => next(prove()) | false => 0 end;",
        "def third(x: Str, y: Str, z: Str, rest: List(Str), p: (Str) -> Bool, held: Holds(every([x, y, z, ..rest], p))) -> Holds(p(z)) => prove();",
        "def fails(x: Nat, rest: List(Nat), held: Holds(Bool/not(low([x, ..rest])))) -> Holds(3 <= x) => prove();",
        "def tested(n: Nat, p: (Nat) -> Bool, held: Holds(upto(n, p)), next: (Holds(p(n - 1))) -> Nat) -> Nat => match n == 0 | true => 0 | false => next(prove()) end;",
    ] {
        typecheck(&program(asked)).unwrap_or_else(|report| panic!("{asked}: {report}"));
    }

    let report = typecheck(&program(
        "def open(n: Nat, p: (Nat) -> Bool, held: Holds(upto(n, p))) -> Holds(p(n)) => prove();",
    ))
    .expect_err("nothing is known of the number");
    assert!(
        report.contains("nothing discharged `Holds(p(n))`"),
        "{report}"
    );
}

/// The function a step of [`step`]'s calls where it is no `match` in place.
const BOTH: &str =
    "def both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;";

/// A step of a recursive check, `then` where `test` holds: a `match` written in place, which `&&` is too, or a call of a function of the program's own, [`BOTH`], which is what reduction then hands back in place of the recursion's call.
fn step(in_place: bool, test: &str, then: &str) -> String {
    match in_place {
        true => format!("match {test} | true => {then} | false => false end"),
        false => format!("both({test}, {then})"),
    }
}

/// A recursion is read to the end of what is written, however long that is and whichever way its step joins: over a list whose rest a `let` or a definition holds, over a run of bytes, by two functions that call each other, by one handed to itself, and where a list of what was seen grows beside the one taken apart. Nothing is read of a variable the fact does not name.
#[test]
fn a_recursion_is_read_to_the_end_of_what_is_written() {
    let [short, long] = [33, 100].map(|count| {
        let before = "\"a\", ".repeat(count - 1);

        format!(
            "def last(x: Str, p: (Str) -> Bool, held: Holds(every([{before}x], p))) -> Holds(p(x)) => prove();"
        )
    });
    for in_place in [true, false] {
        let program = |asked: &str| {
            fill!(
                r#"${HEADER}
                ${BOTH}
                def every(xs: List(Str), p: (Str) -> Bool) -> Bool =>
                    match xs | [] => true | [x, ..rest] => ${every} end;
                def evens(xs: List(Str), p: (Str) -> Bool, q: (Str) -> Bool) -> Bool =>
                    match xs | [] => true | [x, ..rest] => ${evens} end;
                def odds(xs: List(Str), p: (Str) -> Bool, q: (Str) -> Bool) -> Bool =>
                    match xs | [] => true | [x, ..rest] => ${odds} end;
                def grown(xs: List(Str), seen: List(Str), p: (Str, List(Str)) -> Bool) -> Bool =>
                    match xs | [] => true | [x, ..rest] => ${grown} end;
                def run(bytes: Bytes, p: (Byte) -> Bool) -> Bool =>
                    match bytes | 0x[] => true | 0x[b, ..rest] => ${run} end;
                def table: List(Str) = ["b", "c"];
                ${asked}
                Io/pure(())"#,
                HEADER,
                BOTH,
                every = step(in_place, "p(x)", "every(rest, p)"),
                evens = step(in_place, "p(x)", "odds(rest, p, q)"),
                odds = step(in_place, "q(x)", "evens(rest, p, q)"),
                grown = step(in_place, "p(x, seen)", "grown(rest, [..seen, x], p)"),
                run = step(in_place, "p(b)", "run(rest, p)"),
                asked,
            )
        };

        for asked in [
            short.as_str(),
            long.as_str(),
            "def tail(x: Str, rest: List(Str), p: (Str) -> Bool, next: (Holds(p(x))) -> Nat) -> Nat => let t = [\"b\", x, ..rest]; match every([\"a\", ..t], p) | true => next(prove()) | false => 0 end;",
            "def named(p: (Str) -> Bool, next: (Holds(p(\"c\"))) -> Nat) -> Nat => match every([\"a\", ..table], p) | true => next(prove()) | false => 0 end;",
            "def third(x: Str, y: Str, z: Str, p: (Str) -> Bool, q: (Str) -> Bool, held: Holds(evens([x, y, z], p, q))) -> Holds(p(z)) => prove();",
            "def second(x: Str, y: Str, z: Str, p: (Str) -> Bool, q: (Str) -> Bool, held: Holds(evens([x, y, z], p, q))) -> Holds(q(y)) => prove();",
            "def inner(x: Str, y: Str, z: Str, q: (Str, Str) -> Bool, held: Holds(every([x, y], (a) => every([y, z], (b) => q(a, b))))) -> Holds(q(y, z)) => prove();",
            "def seen(x: Str, y: Str, z: Str, p: (Str, List(Str)) -> Bool, held: Holds(grown([x, y, z], [], p))) -> Holds(p(z, [x, y])) => prove();",
            "def byte(p: (Byte) -> Bool, held: Holds(run(0x[0x61, 0x62, 0x63], p))) -> Holds(p(0x63)) => prove();",
        ] {
            typecheck(&program(asked))
                .unwrap_or_else(|report| panic!("in place, {in_place}: {asked}: {report}"));
        }
        let report = typecheck(&program(
            "def other(x: Str, y: Str, p: (Str) -> Bool, held: Holds(every([x], p))) -> Holds(p(y)) => prove();",
        ))
        .expect_err("the fact names no `y`");
        assert!(
            report.contains("nothing discharged `Holds(p(y))`"),
            "in place, {in_place}: {report}"
        );
    }
}

/// A recursion over a number written out is read at each step to zero, as one over a list is at each element, whichever way it steps, the library's own among them, and one over a number beside a variable to the variable. Nothing is read at the variable.
#[test]
fn a_recursion_over_a_number_written_out_is_read_at_each_step() {
    for step in [
        "p(k) && all(k, p)",
        "both(p(k), all(k, p))",
        "match p(k) | true => all(k, p) | false => false end",
    ] {
        let program = |asked: &str| {
            fill!(
                r#"${HEADER}
                ${BOTH}
                def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match n | 0 => true | k + 1 => ${step} end;
                ${asked}
                Io/pure(())"#,
                HEADER,
                BOTH,
                step,
                asked,
            )
        };

        for asked in [
            "def within(p: (Nat) -> Bool, held: Holds(all(3, p))) -> Holds(p(1)) => prove();",
            "def last(p: (Nat) -> Bool, held: Holds(all(3, p))) -> Holds(p(0)) => prove();",
            "def far(p: (Nat) -> Bool, held: Holds(all(100, p))) -> Holds(p(0)) => prove();",
            "def above(n: Nat, p: (Nat) -> Bool, held: Holds(all(n + 2, p))) -> Holds(p(n)) => prove();",
            "def library(p: (Nat) -> Bool, held: Holds(Nat/all_below(3, p))) -> Holds(p(1)) => prove();",
        ] {
            typecheck(&program(asked)).unwrap_or_else(|report| panic!("{step}: {asked}: {report}"));
        }
        let report = typecheck(&program(
            "def open(n: Nat, p: (Nat) -> Bool, held: Holds(all(n, p))) -> Holds(p(n)) => prove();",
        ))
        .expect_err("nothing is known of the number");
        assert!(
            report.contains("nothing discharged `Holds(p(n))`"),
            "{step}: {report}"
        );
    }
}

/// A recursion over a number written out that is too long for the first reading is read again on more, as a guard is, where nothing proves the bound without it: held by a local, and as a guard. Under a budget of what the first reading may spend, each is refused.
#[test]
fn a_recursion_too_long_for_the_first_reading_is_read_on_more() {
    for asked in [
        "def held(p: (Nat) -> Bool, held: Holds(Nat/all_below(3000, p))) -> Holds(p(1)) => prove();",
        "def guarded(p: (Nat) -> Bool) -> Nat =>
            match Nat/all_below(3000, p) | true => let one: Holds(p(1)) = prove(); 1 | false => 0 end;",
    ] {
        let program = fill!(
            r#"${HEADER}
            ${asked}
            Io/pure(())"#,
            HEADER,
            asked,
        );

        typecheck(&program).unwrap_or_else(|report| panic!("{asked}: {report}"));
        let first = typecheck_within(100_000, &program)
            .expect_err("a budget no larger than the first reading's allowance");
        assert!(
            first.contains("nothing discharged `Holds(p(1))`"),
            "{asked}: {first}"
        );
    }
}

/// One too long for any reading is named by the refusal, which says that the search ran out and with what: that it states nothing of the bound was not found out. Controls: a call that is read, whose refusal names none and says of no search that it ran out, and a bound proved without the call, beside it.
#[test]
fn a_recursion_too_long_to_read_is_named_by_the_refusal() {
    let within = |number: &str, asked: &str| {
        typecheck_within(
            2_000_000,
            &fill!(
                r#"${HEADER}
                def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match n | 0 => true | k + 1 => p(k) && all(k, p) end;
                def far(p: (Nat) -> Bool, x: Nat, held: Holds(all(${number}, p)), low: Holds(x <= 2)) -> Holds(${asked}) =>
                    prove();
                Io/pure(())"#,
                HEADER,
                number,
                asked,
            ),
        )
    };

    for asked in ["p(1)", "x <= 1"] {
        let report = within("100000", asked).expect_err("the call is too long to read");
        assert!(
            report.contains(
                "│  a call here takes too long to compute, so nothing is read of it\n│  the call: `all(100000, p)`\n│  this takes more reduction work than a declaration may spend\n│  the budget is 2000000 units\n│  `--budget` allows more\n│  the search for a proof ran out of its budget"
            ),
            "{asked}: {report}"
        );

        let report = within("1", asked).expect_err("the call that is read does not state it");
        assert!(
            !report.contains("the call:") && !report.contains("ran out"),
            "{asked}: {report}"
        );
    }
    within("100000", "x <= 3").expect("proved without the call");
}

/// What a recursion states under a guard it states under one more: `n - 1` is written no smaller than `n`, and a second guard decides the arm at `n - 1` as the first does at `n`, so both conditions are read, and nothing at `n - 1 - 1`, where no guard decides. It is so whether or not the recursion hands on a flag that decides an arm at every step, and whether each condition holds or one that any holds fails. So it is of two lists gone through one inside the other, the inner one whole again at each element of the outer. One that hands on a flag and stands under no guard says nothing for certain and has no end, and the refusal names it and no budget.
#[test]
fn a_guard_more_takes_nothing_from_what_a_recursion_states() {
    let joins = |call: &str| {
        [
            format!("p(n - 1) && {call}"),
            format!("both(p(n - 1), {call})"),
            format!("match p(n - 1) | true => {call} | false => false end"),
        ]
    };
    let step = |joined: &String| format!("match n == 0 | true => true | false => {joined} end");
    let plain = joins("upto(n - 1, p)").map(|joined| {
        let step = step(&joined);

        (
            format!("(n: Nat, p: (Nat) -> Bool) -> Bool => {step}"),
            "upto(n, p)",
        )
    });
    let flagged = joins("upto(z, n - 1, p)").map(|joined| {
        let step = step(&joined);

        (
            format!("(z: Bool, n: Nat, p: (Nat) -> Bool) -> Bool => match z | true => p(n) | false => {step} end"),
            "upto(false, n, p)",
        )
    });
    for (upto, held) in plain.into_iter().chain(flagged) {
        let program = |asked: &str| {
            fill!(
                r#"${HEADER}
                ${BOTH}
                def upto${upto};
                ${asked}
                Io/pure(())"#,
                HEADER,
                BOTH,
                upto,
                asked,
            )
        };
        let under = |guards: &[&str], stated: &str| {
            let body = guards
                .iter()
                .rev()
                .fold("next(prove())".to_string(), |body, guard| {
                    format!("match {guard} | true => 0 | false => {body} end")
                });

            program(&format!(
                "def f(n: Nat, p: (Nat) -> Bool, held: Holds({held}), next: (Holds({stated})) -> Nat) -> Nat => {body};"
            ))
        };

        for (guards, stated) in [
            (&["n == 0"][..], "p(n - 1)"),
            (&["n == 0", "n - 1 == 0"][..], "p(n - 1)"),
            (&["n == 0", "n - 1 < 4"][..], "p(n - 1)"),
            (&["n == 0", "n - 1 == 0", "n - 1 - 1 == 0"][..], "p(n - 1)"),
            (&["n == 0", "n - 1 == 0"][..], "p(n - 1 - 1)"),
        ] {
            typecheck(&under(guards, stated))
                .unwrap_or_else(|report| panic!("{upto}: {stated} under {guards:?}: {report}"));
        }
        let report = typecheck(&under(&["n == 0"], "p(n - 1 - 1)"))
            .expect_err("nothing is known at `n - 1`");
        assert!(
            report.contains("nothing discharged") && !report.contains("the call:"),
            "{upto}: {report}"
        );
    }

    typecheck(&fill!(
        r#"${HEADER}
        def pairs(xs: List(Str), ys: List(Str), all: List(Str), q: (Str, Str) -> Bool) -> Bool =>
            match xs
            | [] => true
            | [x, ..rest] =>
                match ys
                | [] => pairs(rest, all, all, q)
                | [y, ..more] => q(x, y) && pairs(xs, more, all, q)
                end
            end;
        def last(a: Str, b: Str, c: Str, d: Str, q: (Str, Str) -> Bool, held: Holds(pairs([a, b], [c, d], [c, d], q))) -> Holds(q(b, d)) =>
            prove();
        Io/pure(())"#,
        HEADER,
    ))
    .unwrap_or_else(|report| panic!("one list inside the other: {report}"));

    let report = typecheck(&fill!(
        r#"${HEADER}
        def upto(strict: Bool, n: Nat, p: (Nat) -> Bool) -> Bool =>
            match strict
            | true => p(n)
            | false => match n == 0 | true => true | false => p(n - 1) && upto(strict, n - 1, p) end
            end;
        def far(n: Nat, p: (Nat) -> Bool, held: Holds(upto(false, n, p))) -> Holds(p(n)) => prove();
        Io/pure(())"#,
        HEADER,
    ))
    .expect_err("nothing is known of the number");
    assert!(
        report.contains(
            "│  a call here takes too long to compute, so nothing is read of it\n│  the call: `upto(false, n, p)`\n"
        ) && !report.contains("--budget"),
        "{report}"
    );
}

/// That none does is said for certain at every step, as that each one does is: each side of an `||` that fails. So a recursion that looks for one and hands on a flag says it of as many as there are guards, and by cases, where it holds, which one it found.
#[test]
fn a_recursion_that_fails_says_so_of_each_step_a_guard_decides() {
    for joined in [
        "n - 1 < m || any(z, n - 1, m)",
        "match n - 1 < m | true => true | false => any(z, n - 1, m) end",
    ] {
        let program = |guards: &[&str], found: &str| {
            let body = guards.iter().rev().fold(found.to_string(), |body, guard| {
                format!("match {guard} | true => 0 | false => {body} end")
            });

            fill!(
                r#"${HEADER}
                def any(z: Bool, n: Nat, m: Nat) -> Bool =>
                    match z
                    | true => n < m
                    | false => match n == 0 | true => false | false => ${joined} end
                    end;
                def f(n: Nat, m: Nat, next: (Holds(m <= n - 1 - 1)) -> Nat) -> Nat => ${body};
                Io/pure(())"#,
                HEADER,
                joined,
                body,
            )
        };
        let none = "match any(false, n, m) | true => 0 | false => next(prove()) end";
        let one = "match any(false, n, m) | true => next(prove()) | false => 0 end";
        let two = ["n == 0", "n - 1 == 0"];

        typecheck(&program(&two, none)).unwrap_or_else(|report| panic!("{joined}: {report}"));
        for (guards, found) in [(&two[..1], none), (&two[..], one)] {
            let report = error(&program(guards, found));
            assert!(report.contains("undischarged bound"), "{joined}: {report}");
        }
    }
}

/// A value beside the number that types it, packed in one constructor and read off by a match. A second match on such a pack that is written as it stands says of neither name what it is, since what the one is the other's type rests on; written at what the pack computes to, both are the parts.
const PACKED: &str =
    "induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
induct Held: Type | nought() | held(j: Nat, w: Vect(j)) end
def pack(n: Nat, v: Vect(n)) -> Held => Held/held(n, v);";

/// A bound refused beside what is too long to read is no verdict on how the text is written, so the text is attempted again with its second matches computed, as any refused text is: beside a guard, and beside a recursion's call. Written so, `h(j, w)` is what a hypothesis states, and nothing else in scope is asked. Controls: a claim false either way is refused beside each, by a report that names what was not read.
#[test]
fn a_text_refused_beside_what_is_too_long_to_read_is_attempted_again() {
    let within = |[around, after]: [&str; 2], that: &str| {
        typecheck_within(
            2_000_000,
            &fill!(
                r#"${HEADER}
                def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
                def long(o: Option(Nat)) -> Bool =>
                    match o
                    | some(_) => match slow(100000000) | 0 => true | _ + 1 => false end
                    | none() => true
                    end;
                def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match n | 0 => true | k + 1 => p(k) && all(k, p) end;
                ${PACKED}
                ${around}
                    match pack(n, v)
                    | nought() => 0
                    | held(j, w) => let _: Holds(${that}) = prove(); 1
                    end ${after};
                Io/pure(())"#,
                HEADER,
                PACKED,
                around,
                that,
                after,
            ),
        )
    };

    for (scope, named) in [
        (
            [
                "def f(h: (j: Nat, Vect(j)) -> Bool, n: Nat, v: Vect(n), same: Holds(h(n, v))) -> Nat =>",
                "",
            ],
            None,
        ),
        (
            [
                "def f(g: (Nat) -> Option(Nat), y: Nat, h: (j: Nat, Vect(j)) -> Bool, n: Nat, v: Vect(n), same: Holds(h(n, v))) -> Nat => match long(g(y)) | true => match g(y) | some(_) =>",
                "| none() => 1 end | false => 2 end",
            ],
            Some("not read: a guard, `long(g(y))`, which takes too long to compute"),
        ),
        (
            [
                "def f(p: (Nat) -> Bool, h: (j: Nat, Vect(j)) -> Bool, n: Nat, v: Vect(n), same: Holds(h(n, v)), _held: Holds(all(100000, p))) -> Nat =>",
                "",
            ],
            Some("the call: `all(100000, p)`"),
        ),
    ] {
        within(scope, "h(j, w)").unwrap_or_else(|report| panic!("{scope:?}: {report}"));

        let report = within(scope, "Bool/not(h(j, w))").expect_err("a hypothesis says otherwise");
        assert!(
            report.contains("undischarged bound")
                && named.is_none_or(|named| report.contains(named)),
            "{scope:?}: {report}"
        );
    }
}

/// A refusal that names a guard or a call too long to read says as well that a further attempt at the text ran out, where that attempt spent the budget on something else: what is named is not why. Beside neither the line is the same, and where the match the attempt computes is short the text is accepted.
#[test]
fn a_further_attempt_that_runs_out_is_told_beside_what_is_too_long_to_read() {
    let within = |second: &str, [held, around, after]: [&str; 3]| {
        typecheck_within(
            100_000,
            &fill!(
                r#"${HEADER}
                induct Two: Type | two(left: Nat, right: Nat) | nought() end
                def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
                def long(o: Option(Nat)) -> Bool =>
                    match o
                    | some(_) => match slow(100000000) | 0 => true | _ + 1 => false end
                    | none() => true
                    end;
                def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match n | 0 => true | k + 1 => p(k) && all(k, p) end;
                def wrap(n: Nat) -> Two => Two/two(n, ${second});
                ${PACKED}
                def f(g: (Nat) -> Option(Nat), y: Nat, p: (Nat) -> Bool, h: (j: Nat, Vect(j)) -> Bool, n: Nat, v: Vect(n), same: Holds(h(n, v))${held}) -> Nat =>
                    ${around}
                    match wrap(n)
                    | nought() => 0
                    | two(_, k) =>
                        match pack(n, v)
                        | nought() => 0
                        | held(j, w) =>
                            let _: Holds(slow(k) <= slow(k) + 1) = prove();
                            let _: Holds(h(j, w)) = prove();
                            1
                        end
                    end
                    ${after};
                Io/pure(())"#,
                HEADER,
                second,
                PACKED,
                held,
                around,
                after,
            ),
        )
    };
    let bare = ["", "", ""];
    let line = "this report ran out of its budget, and may leave something out";

    for (scope, named) in [
        (
            [
                "",
                "match long(g(y)) | true => match g(y) | some(_) =>",
                "| none() => 1 end | false => 2 end",
            ],
            Some("a guard, `long(g(y))`"),
        ),
        (
            [", _held: Holds(all(100000, p))", "", ""],
            Some("the call: `all(100000, p)`"),
        ),
        (bare, None),
    ] {
        let report = within("3000000", scope).expect_err("the match is read as it is written");
        assert!(
            report.contains("nothing discharged `Holds(h(j, w))`")
                && report.contains(line)
                && named.is_none_or(|named| report.contains(named)),
            "{scope:?}: {report}"
        );
    }
    within("3", bare).unwrap_or_else(|report| panic!("{report}"));
}

/// A call too long to read is named once by the refusal of a conjunct, however many conjunctions the conjunct is nested in: what asking for it again leaves is told to none of the searches around it, each of which would be made again for it.
#[test]
fn a_recursion_too_long_to_read_is_named_once_by_a_conjuncts_refusal() {
    let report = typecheck_within(
        2_000_000,
        &fill!(
            r#"${HEADER}
            def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                match n | 0 => true | k + 1 => p(k) && all(k, p) end;
            def far(p: (Nat) -> Bool, x: Nat, held: Holds(all(100000, p)), low: Holds(x <= 2)) -> Holds(x <= 5 && x <= 4 && x <= 3 && x <= 1) =>
                prove();
            Io/pure(())"#,
            HEADER,
        ),
    )
    .expect_err("nothing says that it is at most one");

    assert_eq!(
        report.matches("the call: `all(100000, p)`").count(),
        1,
        "{report}"
    );
}

/// A recursion that takes an arm at every step and gets no smaller as it is written is read past none, whichever way its step joins: one that hands on a flag as it was given it, whether what it stops at is an `||` or an `&&`. Nor is one over a number written out whose steps are more than a guard may pay for the first time it is read. What the facts beside it prove is proved as it is without it. Each of the first is one that is opened: at `true` it states `p(n)`, and where a guard takes it to a step, what that step says.
#[test]
fn a_recursion_that_takes_an_arm_at_every_step_is_read_past_none() {
    for in_place in [true, false] {
        for name in ["upto", "down", "either"] {
            let program = fill!(
                r#"${HEADER}
                ${BOTH}
                def upto(strict: Bool, n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match strict
                    | true => p(n)
                    | false => match n == 0 | true => true | false => ${upto} end
                    end;
                def down(strict: Bool, n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match strict
                    | true => p(n)
                    | false => match 0 < n | true => ${down} | false => false end
                    end;
                def either(strict: Bool, n: Nat, p: (Nat) -> Bool) -> Bool =>
                    match strict | true => p(n) | false => n == 0 || (${either}) end;
                def opened(n: Nat, p: (Nat) -> Bool, held: Holds(${name}(true, n, p))) -> Holds(p(n)) =>
                    prove();
                def far(n: Nat, p: (Nat) -> Bool, x: Nat, held: Holds(${name}(false, n, p)), o: Holds(x == 1 || x == 2)) -> Holds(x <= 2) =>
                    prove();
                Io/pure(())"#,
                HEADER,
                BOTH,
                upto = step(in_place, "p(n - 1)", "upto(strict, n - 1, p)"),
                down = step(in_place, "p(n)", "down(strict, n - 1, p)"),
                either = step(in_place, "p(n - 1)", "either(strict, n - 1, p)"),
                name,
            );

            typecheck_within(2_000_000, &program)
                .unwrap_or_else(|report| panic!("in place, {in_place}: {name}: {report}"));
        }
    }

    for in_place in [true, false] {
        let program = fill!(
            r#"${HEADER}
            ${BOTH}
            def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                match n | 0 => true | k + 1 => ${all} end;
            def far(p: (Nat) -> Bool, x: Nat, held: Holds(all(100000, p)), o: Holds(x == 1 || x == 2)) -> Holds(x <= 2) =>
                prove();
            Io/pure(())"#,
            HEADER,
            BOTH,
            all = step(in_place, "p(k)", "all(k, p)"),
        );

        typecheck_within(2_000_000, &program)
            .unwrap_or_else(|report| panic!("in place, {in_place}: {report}"));

        // A call reached through a field is the recursion's as much as one that is not.
        let through_a_field = fill!(
            r#"${HEADER}
            ${BOTH}
            def all(n: Nat, p: (Nat) -> Bool) -> {Bool, Nat} =>
                match n | 0 => (true, 0) | k + 1 => (${all}, 0) end;
            def far(p: (Nat) -> Bool, x: Nat, held: Holds(all(100000, p).0), o: Holds(x == 1 || x == 2)) -> Holds(x <= 2) =>
                prove();
            Io/pure(())"#,
            HEADER,
            BOTH,
            all = step(in_place, "p(k)", "all(k, p).0"),
        );

        typecheck_within(2_000_000, &through_a_field)
            .unwrap_or_else(|report| panic!("through a field, in place, {in_place}: {report}"));
    }

    let stepped = |declared: &str, call: &str| {
        fill!(
            r#"${HEADER}
            ${declared}
            def one(n: Nat, p: (Nat) -> Bool, held: Holds(${call}), next: (Holds(p(n - 1))) -> Nat) -> Nat =>
                match n == 0 | true => 0 | false => next(prove()) end;
            Io/pure(())"#,
            HEADER,
            declared,
            call,
        )
    };
    for (declared, call) in [
        (
            "def upto(strict: Bool, n: Nat, p: (Nat) -> Bool) -> Bool => match strict | true => p(n) | false => n == 0 || p(n - 1) && upto(strict, n - 1, p) end;",
            "upto(false, n, p)",
        ),
        (
            "def upto(n: Nat, p: (Nat) -> Bool) -> Bool => n == 0 || p(n - 1) && upto(n - 1, p);",
            "upto(n, p)",
        ),
    ] {
        typecheck(&stepped(declared, call)).unwrap_or_else(|report| panic!("{call}: {report}"));
    }
}

/// The search for a bound of many conjuncts, each half of which is a bound of its own, asks for stack as it goes. It ends proved or on the budget. They are written out, since a recursion's call is read on an allowance and may be left as the call it is.
#[test]
fn a_bound_of_many_conjuncts_overruns_no_stack() {
    let ended = typecheck_within(
        2_000_000,
        &fill!(
            r#"${HEADER}
            def far(b: Bool, held: Holds(b)) -> Holds(${all}) => prove();
            Io/pure(())"#,
            HEADER,
            all = vec!["b"; 8000].join(" && "),
        ),
    );
    if let Err(refusal) = ended {
        assert!(refusal.contains("budget spent"), "{refusal}");
    }
}

/// A fact of many conjuncts written out is read to its last, each within the one before: the walk asks for stack as it goes.
#[test]
fn a_fact_of_many_conjuncts_overruns_no_stack() {
    let program = |asked: &str| {
        fill!(
            r#"${HEADER}
            def far(b: Bool, x: Nat, held: Holds(${all} && x <= 2)) -> Holds(${asked}) => prove();
            Io/pure(())"#,
            HEADER,
            all = vec!["b"; 500].join(" && "),
            asked,
        )
    };

    typecheck(&program("x <= 3")).unwrap_or_else(|report| panic!("{report}"));
    let refused = error(&program("x <= 1"));
    assert!(refused.contains("undischarged bound"), "{refused}");
}

/// A function with no answer at a value states its domain, and a call outside it is refused where it is written: zero has no logarithm, so `Nat/log2(0)` names the bound nothing discharged, where `Nat/bit_length`, total with nothing chosen, is taken at zero.
#[test]
fn a_logarithm_of_zero_is_refused_where_it_is_written() {
    let refused = typecheck(&format!(
        "{HEADER}\ndef row: Nat = Nat/log2(0);\nIo/pure(())"
    ))
    .expect_err("zero has no logarithm");
    assert!(
        refused.contains("of `Nat/log2` was not discharged"),
        "{refused}"
    );

    typecheck(&format!(
        "{HEADER}\ndef row: Nat = Nat/bit_length(0);\nIo/pure(())"
    ))
    .expect("a length in bits is total");
}

/// A port is a number its sixteen bits hold, and one past them is refused where it is written: `Port/of(80800)` names the bound nothing discharged, where such a number once reached the host and failed as a name that resolves to nothing. A number met as the program runs is no port: its refusal names `Port/try_of`, which decides it, and a guard says it as well.
#[test]
fn a_port_past_sixteen_bits_is_refused_where_it_is_written() {
    let dialled = |body: &str| {
        typecheck(&fill!(
            r#"
            use /std/{Nat, Io}
            use /std/tcp/{Socket, Port}
            use /std/time/{Duration}
            def dial(s: Io/Scope, n: Nat) -> Io/Try(Io/Error, Socket) =>
                ${body};
            Io/pure(())
            "#,
            body
        ))
    };
    let at = |port: &str| {
        dialled(&fill!(
            r#"Socket/connect(s, "example.com", ${port}, Duration/zero)"#,
            port
        ))
    };

    for port in ["Port/of(80800)", "Port/of(65536)", "Port/of(n)"] {
        let refused = at(port).expect_err("nothing says that it is a port");
        assert!(
            refused.contains("of `Port/of` was not discharged"),
            "{refused}"
        );
    }
    let computed = at("n").expect_err("a number is no port");
    assert!(computed.contains("`Port/try_of` makes it a"), "{computed}");

    at("Port/of(65535)").expect("the last port is one");
    for decided in [
        r#"match Port/try_of(n)
                | some(port) => Socket/connect(s, "example.com", port, Duration/zero)
                | none() => Io/Try/raise(Io/Error/of(Io/Error/not_found()))
                end"#,
        r#"match n < Nat/pow(2, 16)
                | true => Socket/connect(s, "example.com", Port/of(n), Duration/zero)
                | false => Io/Try/raise(Io/Error/of(Io/Error/not_found()))
                end"#,
    ] {
        dialled(decided).expect("what the run decides is a port");
    }
}

/// A port and a count beside it are two types, so the two exchanged are refused, naming the port, whether each is written as what it was meant for or both as numbers: a numeral is no port, since a call that exchanged two would pass by it.
#[test]
fn a_port_and_a_count_exchanged_are_refused() {
    let serving = |arguments: &str| {
        typecheck(&fill!(
            r#"
            use /std/{Io}
            use /std/tcp/{Listener, Socket, Port}
            def served(handler: (Socket) -> Io({})) -> Io(Io/Error) =>
                Listener/serve("0.0.0.0", ${arguments}, handler);
            Io/pure(())
            "#,
            arguments
        ))
    };

    serving("Port/of(8080), 8").expect("the port, then the count");
    for exchanged in ["8, Port/of(8080)", "8, 8080"] {
        let refused = serving(exchanged).expect_err("a count is no port");
        assert!(
            refused.contains("expected: `Port`"),
            "{exchanged}: {refused}"
        );
    }
}

/// A port's number keeps its bound under a name, read off a URL whose representation the program cannot open; and a refused bound's report names the field of a field, and no value past what that field states.
#[test]
fn a_number_named_ahead_of_its_bound_keeps_it() {
    typecheck(
        r#"
        use /std/{Nat, Io}
        use /std/Bool/{Holds}
        use /std/http/{Url}
        def ask(n: Nat, @_: Holds(n < Nat/pow(2, 16))) -> Nat => n;
        def read(u: Url) -> Nat =>
            let p = Url/port(u).number;
            ask(p);
        Io/pure(())
        "#,
    )
    .expect("the number is a port's under its name");

    let refused = typecheck(
        r#"
        use /std/{Nat, Io}
        use /std/Bool/{Holds}
        def ask(n: Nat, @_: Holds(n < 100)) -> Nat => n;
        struct Page: Type { size: Nat/Below(200), at: Nat, @ok: Holds(at < size.number) }
        def f(p: Page) -> Nat => ask(p.at);
        Io/pure(())
        "#,
    )
    .expect_err("a page may be past a hundred");
    assert!(refused.contains("p.size.below"), "{refused}");
}

/// A number at a bound is none below it, and is refused where one below is wanted: `Nat/Below/of(3)` at a number below three names the bound nothing discharged, and the number before it is taken.
#[test]
fn a_number_at_its_bound_is_refused_where_one_below_is_wanted() {
    let below_three = |number: &str| {
        typecheck(&format!(
            "{HEADER}\ndef row: Nat/Below(3) = Nat/Below/of({number});\nIo/pure(())"
        ))
    };

    let refused = below_three("3").expect_err("three is not below three");
    assert!(
        refused.contains("of `Nat/Below/of` was not discharged"),
        "{refused}"
    );
    below_three("2").expect("two is below three");
}

/// A list hands over what it was asked for or the call is refused where it is written: `List/take` of more than a list holds and `List/zip` of two lengths each name the bound nothing discharged, where one answered the whole list and the other dropped what the longer one held past the shorter; each is taken within its bound.
#[test]
fn a_take_past_the_end_and_a_zip_of_two_lengths_are_refused_where_they_are_written() {
    let taken = typecheck(&format!(
        "{HEADER}\ndef row: List(Nat) = List/take([1, 2, 3], 10);\nIo/pure(())"
    ))
    .expect_err("a list of three holds no ten");
    assert!(
        taken.contains("of `List/take` was not discharged"),
        "{taken}"
    );

    let zipped = typecheck(&format!(
        "{HEADER}\ndef row: List({{Nat, Str}}) = List/zip([1, 2, 3], [\"a\", \"b\"]);\nIo/pure(())"
    ))
    .expect_err("three and two pair at no one length");
    assert!(
        zipped.contains("of `List/zip` was not discharged"),
        "{zipped}"
    );

    typecheck(&format!(
        "{HEADER}\ndef row: List(Nat) = List/take([1, 2, 3], 3);\ndef pairs: List({{Nat, Str}}) = List/zip([1, 2], [\"a\", \"b\"]);\nIo/pure(())"
    ))
    .expect("each is within its bound");
}

/// A fact a local definition's annotation states is named with its operators as written: the annotation's witnesses are metavariables elaboration solved after the statement was read, and the report reads it with their solutions in place, as it reads a counterexample's atoms.
#[test]
fn a_fact_a_local_definition_states_is_named_with_its_operators() {
    let refused = typecheck(&format!(
        "{HEADER}\ndef row(a: Int, b: Int, c: Int, h: Eq()(a, b * c + c)) -> Holds(a < b) => let stated: Eq()(b * c + c, a) = Eq/sym(h); prove();\nIo/pure(())"
    ))
    .expect_err("the control is refused");
    assert!(
        refused.contains("a hypothesis, `stated`: `b * c + c <= a`"),
        "{refused}"
    );
}

/// An atom inside an operation is named as the operand it was written as, through an operator written by its concept and through a local definition standing for one: `at(f, x)`, where the view read the call its body unfolds to.
#[test]
fn a_counterexample_spells_an_operand_of_an_operation_as_written() {
    let at = "def at(f: (Nat) -> Nat, x: Nat) -> Nat => f(x + 1);";
    for bound in [
        "def row(f: (Nat) -> Nat, x: Nat, y: Nat, w: Nat) -> Holds(at(f, x) - at(f, y) < w) => prove();",
        "def row(f: (Nat) -> Nat, x: Nat, y: Nat, w: Nat) -> {} => let k = at(f, x) - at(f, y); let _: Holds(k < w) = prove(); ();",
        "def row(f: (Nat) -> Nat, x: Nat, w: Nat) -> Holds(at(f, x) / 2 < w) => let _ = Nat/DivMod/of(at(f, x), 2); prove();",
    ] {
        let refused = typecheck(&format!("{HEADER}\n{at}\n{bound}\nIo/pure(())"))
            .expect_err("the control is refused");
        let failing = values_told(&refused);
        assert!(
            failing.contains("at(f, x) = ") && !refused.contains("f(x + 1)"),
            "{bound:?} reported {refused}"
        );
    }
}

/// A counterexample names a call as the bound states it whatever a fact spells inside the call's unfolding: every spelling is applied in one pass, an outer reduct before one inside it, so `Int/of_nat(d)` written in a fact and met again inside `scaled`'s body leaves the call its name. Through an annotation the bound is a metavariable's solution, read for the report alone; through a written proposition it is stated; and a disequality naming the call again spells it once.
#[test]
fn a_counterexample_names_a_call_whatever_a_fact_spells_inside_it() {
    for (binders, body) in [
        (
            "q: Int, r: Nat, joined: Eq()(n, q * Int/of_nat(d) + Int/of_nat(r)), bounded: Holds(r < d)",
            "let _: Holds(q * Int/of_nat(d) + Int/of_nat(r) == q * Int/of_nat(d) + Int/of_nat(scaled(f, n, d))) = prove(); 0",
        ),
        (
            "w: Nat, z: Int, h: Holds(Int/of_nat(d) < z)",
            "let _: Holds(scaled(f, n, d) < w) = prove(); 0",
        ),
        (
            "w: Nat, h: Holds(scaled(f, n, d) != w)",
            "let _ = prove(@Holds(scaled(f, n, d) < w)); 0",
        ),
    ] {
        let refused = typecheck(&format!(
            "{HEADER}\ndef scaled(f: (Int) -> Nat, n: Int, d: Nat) -> Nat => f(n * Int/of_nat(d));\ndef row(f: (Int) -> Nat, n: Int, d: Nat, {binders}) -> Nat => {body};\nIo/pure(())"
        ))
        .expect_err("the control is refused");
        let failing = values_told(&refused);
        assert!(
            failing.contains("scaled(f, n, d) = ") && !failing.contains("f(n * "),
            "{body:?} reported {refused}"
        );
    }
}

/// A bound a callee's signature states is written as a program writes it: the length its index is bounded by is the call `List/length(xs)`, the type it was taken at left out, as elaboration infers it again from the list where the call is pasted; and a division's bound is its concept's method over the divisor, the concept's parameter left out as the divisor determines it.
#[test]
fn a_bound_from_a_signature_leaves_out_the_type_its_operands_restore() {
    for (body, written) in [
        (
            "def last(xs: List(Nat)) -> Nat => List/get(xs, List/length(xs) - 1);",
            "List/length(xs) - 1 < List/length(xs)",
        ),
        (
            "def share(total: Nat, people: Nat) -> Nat => total / people;",
            "Div/Ok(people)",
        ),
    ] {
        let program = format!("{HEADER}\n{body}\nIo/pure(())");
        let refused = typecheck(&program).expect_err("the bound is refused");

        assert!(
            refused.contains(written) && !refused.contains("@Nat"),
            "{body}: {refused}"
        );
    }
}

/// A hidden argument a paste would restore is left out where the member after it is a list literal naming a value: the literal is read by its elements and its spreads, as a paste of it is, so `[x]` and `[x, ..xs]` restore the type they are lists of. One a paste leaves to the type expected of it, `[]` or `[1]`, restores nothing, and the argument is shown.
#[test]
fn a_hidden_argument_a_list_literal_restores_is_left_out() {
    for (hypothesis, shown) in [
        ("List/length([x]) <= 3", "List/length([x]) <= 3"),
        ("List/length([x, ..xs]) <= 3", "List/length([x, ..xs]) <= 3"),
        ("List/length(xs) <= 3", "List/length(xs) <= 3"),
        ("List/length(@Nat, []) <= 3", "List/length(@Nat, []) <= 3"),
        ("List/length([1]) <= 3", "List/length(@Nat, [1]) <= 3"),
    ] {
        let program = format!(
            "{HEADER}\ndef f(x: Nat, xs: List(Nat), h: Holds({hypothesis})) -> Nat => ?;\nIo/pure(())"
        );
        let goal = typecheck(&program).expect_err("a written goal never compiles");

        assert!(
            goal.contains(&format!("h : Holds({shown})")),
            "{hypothesis}: {goal}"
        );
    }
}

const FRAMES: &str = "use /std/{Bool, List, Nat, Io}";

/// A proof field of a term a bound names is a fact where the term stands: a row read out of a frame states its count in place as one a `let` names does, so the read of its cell holds either way. A refused bound lists the field of the row it names, and of no row it does not name.
#[test]
fn a_proof_field_of_a_term_a_bound_names_is_a_fact_where_the_term_stands() {
    let cell = |held: &str, body: &str| {
        format!(
            "{FRAMES}\ndef cell(@w: Nat, @h: Nat, frame: List/Sized(List/Sized(Nat, w), h), other: List/Sized(List/Sized(Nat, w), h), x: Nat, y: Nat, @ok_y: Bool/Holds(y < h){held}) -> Nat =>\n    {body};\nIo/pure(())"
        )
    };
    let within = ", @ok_x: Bool/Holds(x < w)";

    for body in [
        "List/get(List/get(frame.list, y).list, x)",
        "let row = List/get(frame.list, y);\n    List/get(row.list, x)",
    ] {
        let verdict = typecheck(&cell(within, body));
        assert!(verdict.is_ok(), "{body}: {verdict:?}");
    }

    let refused = typecheck(&cell(
        "",
        "List/length(List/get(other.list, y).list) + List/get(List/get(frame.list, y).list, x)",
    ))
    .expect_err("nothing bounds `x`");
    assert!(
        refused.contains("List/get(frame.list, y).counted")
            && !refused.contains("List/get(other.list, y).counted"),
        "{refused}"
    );
}

/// A guard read out of a tuple is a fact where it reduces to a comparison, as a guard a `let` names is: `i < List/length(xs)` in the first place of `p` bounds a read under `p.0`. One short of the bound is listed beside the comparison it reduces to.
#[test]
fn a_guard_read_out_of_a_tuple_is_a_fact() {
    for (held, opens, closes, read, listed) in [
        (
            "{Bool, Nat}",
            "(",
            ", 0)",
            ".0",
            "`p.0`: `i <= List/length(xs)`",
        ),
        ("Bool", "", "", "", "`i <= List/length(xs)`"),
    ] {
        let row = |comparison: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, List}

                def row(xs: List(Nat), i: Nat) -> Nat =>
                    let p: ${held} = ${opens}i ${comparison} List/length(xs)${closes};
                    match p${read} | true => List/get(xs, i) | false => 0 end;

                /std/print(Nat/to_str(row([4, 5, 6], 1) * 10 + row([4, 5, 6], 3)))
                "#,
                held,
                opens,
                comparison,
                closes,
                read
            )
        };

        assert_eq!(run(&row("<")), b"50", "p{read}");

        let short = typecheck(&row("<=")).expect_err("the guard is one short of the bound");
        assert!(
            short.contains(&format!("    a guard, {listed}\n")),
            "{short}"
        );
    }
}

#[test]
fn a_refused_bound_names_each_guard_once_and_a_guard_as_the_way_out() {
    let refusal = |declared: &str, binders: &str, body: &str| {
        let program =
            format!("{HEADER}\n{declared}\ndef row({binders}) -> Nat => {body};\nIo/pure(())");
        typecheck(&program).expect_err("the control is refused")
    };
    let index = |guard: &str, taken: &str, other: &str| {
        refusal(
            "",
            "xs: List(Nat), i: Nat",
            &format!("match {guard} | {taken} => List/get(xs, i) | {other} => 0 end"),
        )
    };
    let by_guard =
        "guard the call with `i < List/length(xs)`\n│  or supply it explicitly, `List/get(@...)`";

    // A guard one short of the bound: read as written, so named once, and a value it leaves — the atom spelled as the bound spells it, an implicit unification restores left out — with the guard that decides the bound as the way out.
    let short = index("i <= List/length(xs)", "true", "false");
    assert!(
        short.contains(
            "    a guard, `i <= List/length(xs)`\n│  it fails at:\n│    `i = 0`\n│    `List/length(xs) = 0`\n"
        ) && short.contains(by_guard),
        "{short}"
    );

    // A false arm is the other comparison, so both are named.
    let dual = index("List/length(xs) < i", "false", "true");
    assert!(
        dual.contains("    a guard that failed, `List/length(xs) < i`: `i <= List/length(xs)`\n"),
        "{dual}"
    );

    // A disequality the bound does not follow from is named as one, and the value the bound fails at is one it allows.
    let apart = index("i == List/length(xs)", "false", "true");
    assert!(
        apart.contains(
            "    a guard that failed, `i == List/length(xs)`: `i != List/length(xs)`\n│  it fails at:\n│    `i = 1`\n│    `List/length(xs) = 0`\n"
        ),
        "{apart}"
    );
    let unequal = index("i != List/length(xs)", "true", "false");
    assert!(
        unequal.contains("    a guard, `i != List/length(xs)`\n│  it fails at:\n│    `i = 1`"),
        "{unequal}"
    );

    // A hidden field's bound is decided before the literal.
    let field = refusal(
        "struct Positive: Type { n: Nat, @positive: Holds(0 < n) }",
        "n: Nat",
        "Positive { n = n }.n",
    );
    assert!(
        field.contains("it fails at `n = 0`\n│  guard the literal with `0 < n`\n│  or write it explicitly, `Positive { @positive = ... }`"),
        "{field}"
    );

    // A bound the search reads nothing in has no guard that would decide it.
    let opaque = refusal(
        "def needs(f: (Nat) -> Bool, n: Nat, @_: Holds(f(n))) -> Nat => n;",
        "f: (Nat) -> Bool, n: Nat",
        "needs(f, n)",
    );
    assert!(
        opaque.contains("\n│  supply it explicitly, `needs(@...)`") && !opaque.contains("a guard"),
        "{opaque}"
    );
}

// A bound nothing discharged is the procedure's that proves one, and is headed by it wherever it stands: at a call, at a literal's hidden field and at an operator the report opens alike, and the place says only whose bound it is.
#[test]
fn an_undischarged_bound_is_headed_alike_at_a_call_a_literal_and_an_operator() {
    let refusal = |declared: &str, binders: &str, body: &str| {
        let program =
            format!("{HEADER}\n{declared}\ndef row({binders}) -> Nat => {body};\nIo/pure(())");
        typecheck(&program).expect_err("the control is refused")
    };
    let call = refusal("", "xs: List(Nat), i: Nat", "List/get(xs, i)");
    let literal = refusal(
        "struct Positive: Type { n: Nat, @positive: Holds(0 < n) }",
        "n: Nat",
        "Positive { n = n }.n",
    );
    let operator = refusal("", "a: Nat, b: Nat", "a / b");

    for (report, whose) in [
        (call, "the bound `ok` of `List/get`"),
        (literal, "the bound `positive` of `Positive`"),
        (operator, "the bound of the `/` operator"),
    ] {
        assert!(
            report.contains(&format!(
                "undischarged bound\n│  {whose} was not discharged\n│  nothing discharged"
            )),
            "{report}"
        );
    }
}

#[test]
fn a_written_goal_over_a_bound_shows_what_the_procedure_found() {
    let goal = |binders: &str| {
        let program = format!(
            "{HEADER}\ndef row({binders}) -> Nat => List/get(@Nat, xs, i, @?);\nIo/pure(())"
        );
        typecheck(&program).expect_err("a written goal never compiles")
    };

    // Where the facts prove the bound, the goal names them and is offered the call that proves it again where it is pasted, never the proof the procedure wrote.
    let proved =
        goal("xs: List(Nat), i: Nat, m: Nat, p: Holds(i < m), q: Holds(m <= List/length(xs))");
    assert!(
        proved.contains("it follows from the facts in scope:")
            && proved.contains("a hypothesis, `p`: `i < m`")
            && proved.contains("? \u{2248} prove()")
            && !proved.contains("add("),
        "{proved}"
    );

    // Where they do not, the goal says what a refused bound says: the facts, and where the bound fails.
    let refused = goal("xs: List(Nat), i: Nat, m: Nat, q: Holds(m <= List/length(xs))");
    assert!(
        refused.contains("it does not follow from the facts in scope")
            && refused.contains("it fails at"),
        "{refused}"
    );
}

/// A vector's count is a bound its literal discharges at the length its type states, and refuses at another, by the field that states it.
#[test]
fn a_vector_literal_of_another_length_is_refused_by_its_count() {
    let report = error(
        "use /std/{List, Nat}\ndef v: List/Sized(Nat, 2) = List/Sized { list = [1, 2, 3] };\n/std/print(\"ok\")",
    );
    // False as written, it says so and stops: no search could decide it, and no proof of it is there to write.
    assert!(
        report.contains("the bound `counted` of `List/Sized` was not discharged")
            && report.contains("which reduces to `/std/Bool/False`")
            && !report.contains("the search finds no proof")
            && !report.contains("write it explicitly"),
        "{report}"
    );
}

/// A value taken apart states its proof field by the local that holds it and by the field, which is one fact and is told once, by the local. One that is not taken apart states it by the field.
#[test]
fn a_fact_of_a_value_taken_apart_is_told_once() {
    let refusal = |taken: &str| {
        error(&format!(
            "use /std/{{Nat, prove}}\nuse /std/Bool/{{Holds}}\ndef f(n: Nat, got: {{value: Nat, Holds(value <= n)}}) -> Holds(got.value < n) => {taken}prove();\n/std/print(\"ok\")"
        ))
    };
    let apart = refusal("let (value, low) = got; ");
    assert!(
        apart.contains("a hypothesis, `low`") && !apart.contains("a proof field"),
        "{apart}"
    );
    // Told by the field again, where the local it was taken into has no name to tell it by.
    let nameless = refusal("let (value, _) = got; ");
    assert!(nameless.contains("a proof field, `got.1`"), "{nameless}");
    let whole = refusal("");
    assert!(whole.contains("a proof field, `got.1`"), "{whole}");
}

/// A bound over a product of unknowns is one the search reads the product of as an unknown of its own, so the report says why it found neither a proof nor values that break the bound. At nought it is a product its factors make, each at nought, and the report names them.
#[test]
fn a_bound_over_a_product_of_unknowns_says_the_search_read_it_as_one() {
    let refusal = |bound: &str| {
        error(&format!(
            "use /std/{{Nat, prove}}\nuse /std/Bool/{{Holds}}\ndef f(a: Nat, b: Nat) -> Holds({bound}) => prove();\n/std/print(\"ok\")"
        ))
    };
    let report = refusal("a * b <= 5");
    assert!(
        report.contains("the search finds no proof, and no values under which it fails")
            && report.contains("it reads a product of unknowns as an unknown of its own"),
        "{report}"
    );
    // Beside a fact, whose heading says that the search finds no proof, it says so all the same.
    let beside = error(
        "use /std/{Nat, prove}\nuse /std/Bool/{Holds}\ndef f(a: Nat, b: Nat, low: Holds(a * b <= 9)) -> Holds(a * b <= 5) => prove();\n/std/print(\"ok\")",
    );
    assert!(
        beside.contains("the search finds no proof from the facts in scope:")
            && beside.contains("it reads a product of unknowns as an unknown of its own"),
        "{beside}"
    );
    let nought = refusal("a * b != 0");
    assert!(
        nought.contains("it fails at:\n│    `a = 0`\n│    `b = 0`\n"),
        "{nought}"
    );
}

/// A bound that reduces to a proposition nothing proves is reported with that proposition's arguments evaluated: the weak-head reduct leaves them as the computations that make them, here a map over a list, where a reader wants the list it comes to.
#[test]
fn an_undischarged_bound_is_reported_with_its_reducts_arguments_evaluated() {
    let report = error(
        r#"
        use /std/{Nat, List, print}
        use /std/Bool/{True}

        induct Missing: (List(Nat)) -> pub Prop
        end

        def Present(xs: List(Nat), x: Nat) -> Prop =>
            match List/any(xs, (y) => y == x) | true => True | false => Missing(List/map(xs, (y) => y + 1)) end;

        def need(xs: List(Nat), x: Nat, @_: Present(xs, x)) -> Nat => x;

        print(Nat/to_str(need([1, 2], 5)))
        "#,
    );

    assert!(
        report.contains("which reduces to `Missing([2, 3])`"),
        "{report}"
    );
}

/// An element a list holds as a value is read through as well: reduction leaves a structure's field as it is written, wherever the structure stands.
#[test]
fn an_undischarged_bounds_reduct_evaluates_the_parts_of_a_lists_elements() {
    let report = error(
        r#"
        use /std/{Nat, List}

        struct Note: Type { size: Nat }

        induct Accepted: Prop | accepted() end

        induct Refused(notes: List(Note)): Prop end

        def Fine(n: Nat) -> Prop => match n | 0 => Accepted | p + 1 => Refused([Note { size = p + p }]) end;

        def take(n: Nat, @_: Fine(n)) -> Nat => n;

        /std/print(Nat/to_str(take(3)))
        "#,
    );

    assert!(
        report.contains("which reduces to `Refused([Note { size = 4 }])`"),
        "{report}"
    );
}

/// A bound is said to fail at values only where a program takes them: a variable's, and an operation's that its operands' values give it. A value the search gave an operation with an operand it named no value for, or one no operand's value gives, is the search's own, and so are the values beside it.
#[test]
fn a_bound_is_said_to_fail_only_at_values_a_program_takes() {
    let refusal = |binders: &str, claim: &str| {
        let claim = fill!("Holds(${claim})", claim);
        error(&fill!(
            "${HEADER}\ndef row(${binders}) -> ${claim} => prove(@${claim});\nIo/pure(())",
            HEADER,
            binders,
            claim
        ))
    };

    for (binders, claim) in [
        ("x: Nat, y: Nat", "x * y / 2 <= x"),
        ("a: Nat, c: Nat", "a == a / (c + 1)"),
        ("a: Nat, c: Nat", "a % (c + 1) < c"),
        (
            "f: (Nat) -> Nat, x: Nat, y: Nat, p: Holds(x == y)",
            "f(x) <= f(y)",
        ),
        (
            "g: (Nat) -> Nat, x: Nat, y: Nat, z: Nat, a: Holds(y <= x + z), b: Holds(x + z <= y)",
            "g(x + z) <= g(y)",
        ),
        (
            "f: (Nat) -> Nat, g: (Nat) -> Nat, x: Nat, y: Nat, p: Holds(f(x) == y)",
            "g(f(x)) <= g(y)",
        ),
    ] {
        let refused = refusal(binders, claim);
        assert!(
            !refused.contains("it fails at"),
            "{claim} reported {refused}"
        );
    }

    for (binders, claim, values) in [
        ("x: Nat, y: Nat", "x <= y", ":\n│    `x = "),
        (
            "xs: List(Nat)",
            "List/length(xs) < 1",
            " `List/length(xs) = 1`",
        ),
        ("f: (Nat) -> Nat, x: Nat", "f(x) < 1", " `f(x) = 1`"),
        ("f: (Nat) -> Nat, x: Nat, y: Nat", "f(x) <= f(y)", ""),
        // An integer narrowed follows from the integer, which is told alone.
        (
            "a: Int, p: Holds(+0 <= a), q: Holds(a < +8)",
            "Int/to_nat(a) < 7",
            " `a = +7`\n",
        ),
        // A value a decision chooses has the value of the arm its case takes, so a program takes it.
        ("x: Nat, y: Nat", "Nat/min(x, y) < x", ""),
        (
            "x: Nat",
            "4 != (match x == 3 | true => 4 | false => x end)",
            "",
        ),
    ] {
        let refused = refusal(binders, claim);
        assert!(
            refused.contains(&format!("│  it fails at{values}")),
            "{claim} reported {refused}"
        );
    }
}

/// A bound is said to fail at values only where nothing in scope that the search read nothing of may rule them out: a value whose type names what they are of, an arm on a call, or a catch-all past constructors of one. A value whose type names nothing of them, and an arm on a variable, say nothing against them. An arm is computed at the values, so one that is taken there says nothing against them either.
#[test]
fn a_bound_is_said_to_fail_only_where_nothing_unread_may_rule_it_out() {
    let report = |declaration: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, List, Option, prove}
            use /std/Bool/{Holds}
            induct Small(n: Nat): Type | small(@ok: Holds(n < 5)) end
            induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            induct Kind: Type | low() | mid() | high() end
            mod few { use /std/{Nat} use /std/Bool/{Holds} pub struct Few(n: Nat): Type { mark: Nat, @ok: Holds(n < 5) } }
            def pick(n: Nat) -> Option(Nat) => match n <= 3 | true => Option/some(n) | false => Option/none() end;
            def first(xs: List(Nat)) -> Option(Nat) => match xs | [] => Option/none() | [x, .._] => Option/some(x) end;
            def kind(n: Nat) -> Kind => match n <= 3 | true => Kind/mid() | false => Kind/low() end;
            ${declaration}
            /std/print("")
            "#,
            declaration
        ))
    };

    for declaration in [
        "def f(n: Nat, s: Small(n)) -> Holds(n < 5) => prove();",
        "def f(x: Nat) -> Nat => match pick(x) | some(y) => let p: Holds(y <= 3) = prove(); y | none() => 0 end;",
        "def f(xs: List(Nat)) -> Nat => match first(xs) | some(v) => let p: Holds(1 <= List/length(xs)) = prove(); v | none() => 0 end;",
        "def f(x: Nat) -> Nat => match pick(x) | none() => 0 | _ => let p: Holds(x <= 3) = prove(); x end;",
        "def f(x: Nat) -> Nat => match kind(x) | low() => 0 | _ => let p: Holds(x <= 3) = prove(); x end;",
        "def f(n: Nat, v: Vect(n)) -> Holds(n < 2) => prove();",
        "def f(x: Nat) -> Nat => let r = pick(x); match r | some(y) => let p: Holds(y <= 3) = prove(); y | none() => 0 end;",
        "def f(g: (Nat) -> Option(Nat), x: Nat, z: Nat, h: Holds(z <= x)) -> Nat => match g(x) | some(_) => match g(z) | none() => let p: Holds(z < x) = prove(); 0 | some(_) => 0 end | none() => 0 end;",
        "def Good(o: Option(Nat)) -> Type => match o | some(y) => Small(y) | none() => Nat end; def f(g: (Nat) -> Option(Nat), x: Nat, s: Good(g(x))) -> Nat => match g(x) | some(y) => let p: Holds(y < 5) = prove(); 0 | none() => 0 end;",
        "induct R(n: Nat): Type | no() | a(s: Small(n)) | b(s: Small(n)) end def f(g: (m: Nat) -> R(m), x: Nat) -> Nat => match g(x) | no() => 0 | _ => let p: Holds(x < 5) = prove(); 0 end;",
        "induct R(n: Nat): Type | no() | a(s: Small(n)) | b(s: Small(n)) end def f(x: Nat, r: R(x)) -> Nat => match r | no() => 0 | _ => let p: Holds(x < 5) = prove(); 0 end;",
        "def f(F: (Nat) -> Type, n: Nat, y: F(n), t: (m: Nat, F(m)) -> Small(m)) -> Holds(n < 5) => prove();",
        "def f(g: (Nat) -> Kind, x: Nat) -> Nat => match g(x) | low() => 0 | _ => match g(x) | low() => let p: Holds(x < 3) = prove(); 0 | _ => 1 end end;",
        "def f(n: Nat, s: few/Few(n)) -> Holds(n < 5) => prove();",
        "def f(n: Nat, h: (Small(n)) -> Small(9)) -> Holds(5 <= n) => prove();",
    ] {
        let refused = report(declaration);
        assert!(
            refused.contains("the search finds it failing at") && !refused.contains("it fails at"),
            "{declaration}: {refused}"
        );
    }

    for declaration in [
        "def f(g: (Nat) -> Option(Nat), x: Nat) -> Nat => match g(x) | some(y) => let p: Holds(y <= 3) = prove(); y | none() => 0 end;",
        "def f(n: Nat, s: Small(3)) -> Holds(n < 5) => prove();",
        "def f(g: (Nat) -> Kind, x: Nat) -> Nat => match g(x) | low() => 0 | _ => match g(x) | mid() => let p: Holds(x < 3) = prove(); 0 | _ => 1 end end;",
        "def f(n: Nat, s: few/Few(3)) -> Holds(n < 5) => prove();",
        "def f(x: Nat) -> Nat => match kind(x) | low() => 0 | _ => let p: Holds(x <= 2) = prove(); x end;",
        "def f(n: Nat, xs: List/Sized(Nat, n)) -> Holds(n < 2) => prove();",
        "def f(o: Option(Nat)) -> Nat => match o | some(y) => let p: Holds(y <= 3) = prove(); y | none() => 0 end;",
        "def f(n: Nat, at: (Nat/Below(n)) -> Nat) -> Holds(n < 5) => prove();",
        "def Row(n: Nat) -> Type => List(Nat); def f(n: Nat, r: Row(n)) -> Holds(n < 5) => prove();",
        "def f(F: (Nat) -> Type, n: Nat, y: F(n)) -> Holds(n < 5) => prove();",
    ] {
        let refused = report(declaration);
        assert!(refused.contains("it fails at"), "{declaration}: {refused}");
    }
}

/// Two facts that each join alternatives over one comparison are read as one split of it, and what is left of each is cited in the case it fails in: in one case for two that both join it, and in either for one that joins it and one that denies it.
#[test]
fn alternatives_of_two_facts_over_one_comparison_are_read_in_one_split() {
    for (held, bound, less) in [
        (
            "p: Holds(x == 1 || y == 1 || y == 2)",
            ("q: Holds(x == 1 || 5 <= y)", "x <= 1"),
            "q: Holds(x == 1 || 2 <= y)",
        ),
        (
            "p: Holds(Bool/not(x == 1 && y == 1))",
            ("q: Holds(x == 1 || y == 5)", "y != 1"),
            "q: Holds(x == 1 || y == 1)",
        ),
    ] {
        let (beside, claim) = bound;
        let program = |beside: &str| {
            typecheck(&format!(
                "{HEADER}\ndef row(x: Nat, y: Nat, {held}, {beside}) -> Holds({claim}) => prove();\nIo/pure(())"
            ))
        };
        assert_eq!(program(beside), Ok(()), "`{claim}` beside `{held}`");
        let refused = program(less).expect_err("a value is left to what the claim names");
        assert!(refused.contains("undischarged bound"), "{refused}");
    }
}

/// A refused bound is told the values of the numbers it names and of those a fact joins to them, one fact leading to the next, a line each where there are several: a fact of one of two joins what both name, and a number written inside another is joined to it. One that nothing joins to it is left out, but where a program would take the values told and is not known to take that one. Where the facts alone are asked of, every value is told.
#[test]
fn a_refused_bound_is_told_the_values_of_what_it_names() {
    let refusal = |binders: &str, claim: &str| {
        typecheck(&format!(
            "{HEADER}\ndef row({binders}) -> Holds({claim}) => prove(@Holds({claim}));\nIo/pure(())"
        ))
        .expect_err("the bound does not follow")
    };

    let others = (0..10)
        .map(|n| format!(", n{n}: Nat, h{n}: Holds({} <= n{n})", n + 1))
        .collect::<String>();
    let alone = refusal(&format!("x: Nat{others}"), "x <= 1");
    assert!(alone.contains("│  it fails at `x = 2`\n"), "{alone}");

    for (binders, claim, told) in [
        (
            "x: Nat, y: Nat, z: Nat, w: Nat, p: Holds(x <= y), q: Holds(y <= z), r: Holds(3 <= w)",
            "x <= 1",
            &["│  it fails at:\n│    `x = ", "│    `y = ", "│    `z = "][..],
        ),
        (
            "x: Nat, y: Nat, w: Nat, p: Holds(x == 1 || y == 2), r: Holds(3 <= w)",
            "x <= 2",
            &["│  it fails at:\n│    `x = 3`\n│    `y = 2`\n"],
        ),
        (
            "n: Nat, w: Nat, p: Holds(0 < n), r: Holds(3 <= w)",
            "Nat/pow(2, n) <= 5",
            &["the search finds it failing at:\n│    `Nat/pow(2, n) = 6`\n│    `n = 1`\n"],
        ),
    ] {
        let refused = refusal(binders, claim);
        for told in told {
            assert!(refused.contains(told), "{claim}: {told}: {refused}");
        }
        assert!(!refused.contains("`w = "), "{claim}: {refused}");
    }

    let doubted = refusal("x: Nat, n: Nat, p: Holds(Nat/pow(2, n) <= n)", "x <= 1");
    assert!(
        doubted.contains("the search finds it failing at:\n│    `x = 2`\n")
            && doubted.contains("│    `Nat/pow(2, n) = 0`\n"),
        "{doubted}"
    );

    let absurd = typecheck(&format!(
        "{HEADER}\ndef row(n: Nat, m: Nat, p: Holds(1 <= n), q: Holds(2 <= m)) -> Nat => match prove(@False) end;\nIo/pure(())"
    ))
    .expect_err("the facts do not refute each other");
    assert!(
        absurd.contains("they all hold at:\n│    `n = 1`\n│    `m = 2`\n"),
        "{absurd}"
    );
}

/// A wrong index, or a hole for one, in a `let` the guards after it read is reported as itself: each list read here asks its bound under guards that hold the slot it left open, and a settlement of one solves the slot on the way.
#[test]
fn a_wrong_index_the_guards_after_it_read_is_reported() {
    let row = |index: &str| {
        fill!(
            r#"
            ${HEADER}
            def row(p: List(Nat), i: Nat) -> Nat =>
                let b = match i + 1 < List/length(p) | true => ${index} | false => 0 end;
                let c = match i + 2 < List/length(p) | true => List/get(p, i + 2) | false => b end;
                match b < c
                | true => 1
                | false =>
                    match b < i
                    | true => match i + 3 < List/length(p) | true => List/get(p, i + 3) | false => 2 end
                    | false => 3
                    end
                end;
            Io/pure(())
            "#,
            HEADER,
            index
        )
    };

    let wrong = error(&row("List/get(p, i + 2)"));
    assert!(wrong.contains("undischarged bound"), "{wrong}");
    let hole = error(&row("?"));
    assert!(hole.contains("`Nat` expected"), "{hole}");
    typecheck(&row("List/get(p, i + 1)")).expect("the right index is accepted");
}

/// A fact is found under a match on a polymorphic call whatever a line above has joined: the match answers a call at an instance of its own, a local's and the bound's own among them, which no line above could have joined to the match's. A fact about another number proves nothing at either.
#[test]
fn a_fact_is_found_at_any_instance_of_the_call_a_match_is_on() {
    let program = |above: &str, asked: &str, fact: &str| {
        fill!(
            r#"
            ${HEADER}
            def size(@A: Type, xs: List(A)) -> Nat => List/fold(xs, 0, (_, n) => n + 1);
            induct Good: (Nat) -> Prop
            | good(n: Nat): (n)
            end
            def need(n: Nat, @_: Good(n)) -> Nat => 1;
            def go(xs: List(Nat)) -> Nat =>
                match size(xs)
                | 0 => 0
                | k + 1 =>
                    let a = size(xs);
                    ${above}
                    let fact: Good(${fact}) = Good/good(${fact});
                    need(${asked})
                end;
            Io/pure(())
            "#,
            HEADER,
            above,
            fact,
            asked
        )
    };

    let joined = "let _: Eq()(a, k + 1) = Eq/refl();";
    for (above, asked) in [
        ("", "a"),
        (joined, "a"),
        ("", "size(xs)"),
        (joined, "size(xs)"),
    ] {
        typecheck(&program(above, asked, "k + 1"))
            .unwrap_or_else(|refusal| panic!("`{asked}` after `{above}`: {refusal}"));
        let refusal = error(&program(above, asked, "k + 2"));
        assert!(
            refusal.contains("undischarged bound"),
            "`{asked}` after `{above}`: {refusal}"
        );
    }
}

/// A guard over an operation that holds a proof of its bound, `List/get`, is still the guard once a match says more of a field beside it, whichever of the two stands around the other: the bound after them is proved from it, and one past it is refused. The operation's proof is no part of what the guard says.
#[test]
fn a_guard_over_an_item_read_in_bounds_is_met_past_a_match_on_a_field() {
    let program = |body: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List}
            use /std/Bool/{Holds}
            struct Cell: pub Type { at: Nat, tag: Nat }
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(xs: List(Nat), r: Cell, i: Nat, @ok: Holds(i < List/length(xs))) -> Nat => ${body};
            /std/print(Nat/to_str(f([4, 5], Cell { at = 0, tag = 2 }, 1)))
            "#,
            body = body.replace("ASKED", asked)
        )
    };

    for body in [
        "match List/get(xs, i) + r.tag < 9 | true => match r.tag | 0 => 0 | w + 1 => told(ASKED) end | false => 0 end",
        "match r.tag | 0 => 0 | w + 1 => match List/get(xs, i) + r.tag < 9 | true => told(ASKED) | false => 0 end end",
    ] {
        assert_eq!(run(&program(body, "w <= 7")), b"1", "{body}");
        let refusal = error(&program(body, "w <= 6"));
        assert!(refusal.contains("undischarged bound"), "{body}: {refusal}");
    }
}

/// A bound is proved from a private field where its author may read it, inside the module and beneath it, and nowhere else, whether the call's own bound or the goal unfolds to it. A sealed concept's method is anyone's to call, so what it answers states its bound everywhere.
#[test]
fn a_bound_is_proved_from_no_field_its_author_may_not_read() {
    const NEEDED: &str = "def row(b: /Box/Box) -> Nat => /Box/need(b);";
    const CALLED: &str = "def row(b: /Box/Box, n: Nat) -> Holds(/Box/at(b, n) < 10) => prove();";
    const METHOD: &str = "def row(A: Type, use /Pick/Pick(A), a: A) -> Holds(/Pick/Pick/pick(a).number < 10) => prove();";
    let source = |representation: &str, [inside, beneath, outside]: [&str; 3]| {
        r#"
        use /std/{Nat, Io, prove}
        use /std/Bool/{Holds}
        mod Pick {
            use /std/{Nat}
            pub concept Pick(A: Type): Type { pick(A) -> Nat/Below(10) }
        }
        mod Box {
            use /std/{Nat, prove}
            use /std/Bool/{Holds}
            pub struct Box: REPRESENTATION { limit: (Nat) -> Nat/Below(10), port: Nat/Below(10) }
            pub def port(b: Box) -> Nat => b.port.number;
            pub def need(b: Box, @_: Holds(port(b) < 10)) -> Nat => 0;
            pub def at(b: Box, n: Nat) -> Nat => b.limit(n).number;
            INSIDE
            mod Beneath {
                use /std/{Nat, prove}
                use /std/Bool/{Holds}
                BENEATH
            }
        }
        OUTSIDE
        Io/pure(())
        "#
        .replace("REPRESENTATION", representation)
        .replace("INSIDE", inside)
        .replace("BENEATH", beneath)
        .replace("OUTSIDE", outside)
    };

    for row in [NEEDED, CALLED] {
        for (representation, rows) in [
            ("Type", [row, "", ""]),
            ("Type", ["", row, ""]),
            ("pub Type", ["", "", row]),
        ] {
            assert_eq!(typecheck(&source(representation, rows)), Ok(()), "{row}");
        }
        let refused = typecheck(&source("Type", ["", "", row])).expect_err("the field is private");
        assert!(
            refused.contains("the search finds it failing at"),
            "{refused}"
        );
    }
    assert_eq!(typecheck(&source("Type", ["", "", METHOD])), Ok(()));
}

/// A private field is out of reach wherever a value reads it. `g` is handed a proof that rests on `small`, and a proof written by cases reads the field in a function: what `g` answers states its bound where the field may be read, and nowhere else, however its proof is written.
#[test]
fn a_bound_is_proved_from_no_private_field_a_proof_by_cases_reads() {
    let source = |representation: &str, handed: &str| {
        fill!(
            r#"
            use /std/{Nat, Io}
            use /std/Bool/{Holds}
            mod Box {
                use /std/{Nat}
                use /std/Bool/{Holds}
                pub struct Box(n: Nat): ${representation} { small: Holds(n < 10) }
                pub def need(n: Nat, b: Box(n), g: (m: Nat, @_: Holds(m < 10)) -> Nat/Below(20), @_: Holds(g(${handed}).number < 20)) -> Nat => 0;
                pub def within(n: Nat, b: Box(n), g: (m: Nat, @_: Holds(m < 10)) -> Nat/Below(20)) -> Nat => need(n, b, g);
            }
            def row(n: Nat, b: /Box/Box(n), g: (m: Nat, @_: Holds(m < 10)) -> Nat/Below(20)) -> Nat => /Box/need(n, b, g);
            Io/pure(())
            "#,
            representation,
            handed
        )
    };

    for handed in ["n", "n - 1 + 1", "n - 3 + (3 - n)"] {
        let refused = typecheck(&source("Type", handed)).expect_err("the field is private");
        assert!(
            refused.contains("undischarged bound"),
            "{handed}: {refused}"
        );
        assert_eq!(typecheck(&source("pub Type", handed)), Ok(()), "{handed}");
    }
}

/// What a list's element or a fold's answer carries is a fact where a call unfolds to it: `at(xs, i)` is the number of `List/get(xs, i)`, below ten as it is where the read is written in place, and `most(xs, from)` that of a fold. One below what the type says is refused.
#[test]
fn a_proof_an_element_or_a_fold_carries_is_a_fact_where_a_call_unfolds_to_it() {
    let program = |bound: &str| {
        fill!(
            r#"
            use /std/{Nat, List, prove}
            use /std/Bool/{Holds}
            def at(xs: List(Nat/Below(10)), i: Nat, @ok: Holds(i < List/length(xs))) -> Nat => List/get(xs, i).number;
            def last(xs: List(Nat/Below(10)), from: Nat/Below(10)) -> Nat/Below(10) => List/fold(xs, from, (x, _) => x);
            def most(xs: List(Nat/Below(10)), from: Nat/Below(10)) -> Nat => last(xs, from).number;
            def f(xs: List(Nat/Below(10)), from: Nat/Below(10), i: Nat, @ok: Holds(i < List/length(xs))) -> Nat =>
                let _: Holds(${bound}) = prove(); 1;
            /std/print("")
            "#,
            bound
        )
    };

    for (proved, refused) in [
        ("at(xs, i) < 10", "at(xs, i) < 9"),
        ("most(xs, from) < 10", "most(xs, from) < 9"),
        (
            "at(xs, i) + most(xs, from) < 19",
            "at(xs, i) + most(xs, from) < 18",
        ),
    ] {
        assert_eq!(typecheck(&program(proved)), Ok(()), "{proved}");
        let refusal = error(&program(refused));
        assert!(
            refusal.contains("undischarged bound"),
            "{refused}: {refusal}"
        );
    }
}

/// What a value states is read off the value as it unfolds: `most(bs, from)` folds with a function that reads the private `port`, so outside the module its bound is refused, though `last`'s own type says enough. The proof handed over reads nothing private, and is accepted; with the field open, none is needed.
#[test]
fn a_bound_is_proved_from_no_fold_that_reads_a_private_field() {
    let source = |representation: &str, handed: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Io}
            use /std/Bool/{Holds}
            mod Box {
                use /std/{Nat, List}
                use /std/Bool/{Holds}
                pub struct Box: ${representation} { port: Nat/Below(10) }
                pub def last(bs: List(Box), from: Nat/Below(10)) -> Nat/Below(10) => List/fold(bs, from, (b, _) => b.port);
                pub def most(bs: List(Box), from: Nat/Below(10)) -> Nat => last(bs, from).number;
                pub def need(bs: List(Box), from: Nat/Below(10), @_: Holds(most(bs, from) < 10)) -> Nat => 0;
            }
            def row(bs: List(/Box/Box), from: Nat/Below(10)) -> Nat => /Box/need(bs, from${handed});
            Io/pure(())
            "#,
            representation,
            handed
        )
    };

    let refused = typecheck(&source("Type", "")).expect_err("the field is private");
    assert!(refused.contains("undischarged bound"), "{refused}");
    for (representation, handed) in [("Type", ", @/Box/last(bs, from).below"), ("pub Type", "")] {
        assert_eq!(
            typecheck(&source(representation, handed)),
            Ok(()),
            "{representation}{handed}"
        );
    }
}

/// Two functions of one recursion each read what the module they are written in may, though both are elaborated as one: a bound of `second` is proved from no field of `Box`'s, whose module holds `first`.
#[test]
fn a_member_of_a_recursion_reads_what_its_own_module_may() {
    let source = |representation: &str, last: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool, Io}
        use /std/Bool/{Holds}
        mod Box {
            use /std/{Nat}
            pub struct Box: ${representation} { port: Nat/Below(10) }
            pub def at(b: Box) -> Nat => b.port.number;
            pub def first(b: Box, k: Nat) -> Nat => match k | 0 => 0 | p + 1 => /second(b, p) end;
        }
        def told(b: Bool, @_: Holds(b)) -> Nat => 1;
        def second(b: /Box/Box, k: Nat) -> Nat =>
            match k | 0 => 0 | p + 1 => told(/Box/at(b) < 10) + ${last} end;
        Io/pure(())
        "#,
            representation,
            last
        )
    };

    for last in ["/Box/first(b, p)", "0"] {
        let refused = typecheck(&source("Type", last)).expect_err("the field is private");
        assert!(refused.contains("undischarged bound"), "{last}: {refused}");
        assert_eq!(typecheck(&source("pub Type", last)), Ok(()), "{last}");
    }
}

/// A member of a recursion states no fact in it, what it claims being what is under way: `prove()` proves `lemma` by no `lemma`, and a refused `Eq/refl()`, which is told once the recursion is over, offers no `prove()`. A premise is a fact in a recursion as it is anywhere.
#[test]
fn a_member_of_a_recursion_states_no_fact_in_it() {
    let source = |proof: &str| {
        fill!(
            r#"
        use /std/{Eq, Bool, Io}
        def kept(@P: Prop, _p: P, b: Bool) -> Bool => b;
        def f(x: Bool, y: Bool) -> Bool =>
            match x
            | true => Bool/not(y)
            | false => match y | true => true | false => kept(lemma, true) end
            end;
        def lemma: Eq()(f(f(false, false), true), true) = ${proof};
        Io/pure(())
        "#,
            proof
        )
    };

    for (proof, headed) in [
        ("/std/prove()", "undischarged bound"),
        ("Eq/refl()", "type mismatch"),
    ] {
        let refused = typecheck(&source(proof)).expect_err("the two sides differ");
        assert!(refused.contains(headed), "{proof}: {refused}");
        assert!(
            !refused.contains("evaluates itself") && !refused.contains("proves it"),
            "{proof}: {refused}"
        );
    }

    let premised = r#"
        use /std/{Eq, Nat, Io}
        def counted(h: (Nat) -> Nat, same: Eq()(h(1), 2), n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 =>
                let _again: Eq()(h(1), 2) = /std/prove();
                counted(h, same, k)
            end;
        Io/pure(())
        "#;
    assert_eq!(typecheck(premised), Ok(()));
}

/// So does a bound asked again with the facts of its arms as hypotheses, which is asked of the member it stands in: of two functions of one recursion, each written in a module of its own, neither is given a bound of the other's private field, whichever of them is written first. Where the fields are open each is.
#[test]
fn a_bound_asked_again_in_a_member_reads_what_its_own_module_may() {
    let source = |representation: &str, [in_first, in_second]: [&str; 2]| {
        fill!(
            r#"
            use /std/{Nat, Bool, Io}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            mod A {
                use /std/{Nat}
                pub struct A: ${representation} { port: Nat/Below(10) }
                pub def at(a: A) -> Nat => a.port.number;
                pub def first(a: A, b: /B/B, k: Nat) -> Nat =>
                    match k
                    | 0 => 0
                    | p + 1 =>
                        match k * k < 50 | true => ${in_first} + /B/second(a, b, p) | false => 0 end
                    end;
            }
            mod B {
                use /std/{Nat}
                pub struct B: ${representation} { port: Nat/Below(10) }
                pub def at(b: B) -> Nat => b.port.number;
                pub def second(a: /A/A, b: B, k: Nat) -> Nat =>
                    match k
                    | 0 => 0
                    | p + 1 =>
                        match k * k < 50 | true => ${in_second} + /A/first(a, b, p) | false => 0 end
                    end;
            }
            Io/pure(())
            "#,
            representation,
            in_first,
            in_second
        )
    };

    for bounds in [["/told(/B/at(b) < 10)", "0"], ["0", "/told(/A/at(a) < 10)"]] {
        let refused = typecheck(&source("Type", bounds)).expect_err("the field is private");
        assert!(
            refused.contains("undischarged bound"),
            "{bounds:?}: {refused}"
        );
        assert_eq!(typecheck(&source("pub Type", bounds)), Ok(()), "{bounds:?}");
    }
}

/// A bound asked again reads nothing off a proof that stands in a call, as one asked first reads nothing off it: the proof was found where the call is written, here out of a field its reader may not read, and neither what it proves nor a field of the call that holds it is theirs. Where the representation is open each bound is proved, and so is one over the same call that the guards prove.
#[test]
fn a_proof_a_call_holds_gives_a_bound_asked_again_no_field_its_reader_may_not_read() {
    let source = |representation: &str, call: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Io}
            use /std/Bool/{Holds}
            mod Box {
                use /std/{Nat}
                use /std/Bool/{Holds}
                pub struct Box(n: Nat): ${representation} { port: Nat/Below(10), small: Holds(n < 10) }
                pub def number(n: Nat, b: Box(n)) -> Nat => b.port.number;
                pub def ten(n: Nat, @_: Holds(n < 10)) -> Nat => n;
                pub def field(n: Nat, b: Box(n), @_: Holds(ten(number(n, b)) < 10)) -> Nat => 0;
                pub def held(n: Nat, b: Box(n), g: (m: Nat, @_: Holds(m < 10)) -> Nat/Below(20), @_: Holds(g(n).number < 20)) -> Nat => 0;
                pub def spare(n: Nat, b: Box(n), w: Nat, @_: Holds(w <= 8 + ten(number(n, b)))) -> Nat => 0;
            }
            def row(n: Nat, b: /Box/Box(n), g: (m: Nat, @_: Holds(m < 10)) -> Nat/Below(20), xs: List(Nat)) -> Nat =>
                match List/length(xs) < 10
                | true => match List/length(xs) | 0 => 0 | w + 1 => ${call} end
                | false => 0
                end;
            Io/pure(())
            "#,
            representation,
            call
        )
    };

    for call in ["/Box/field(n, b)", "/Box/held(n, b, g)"] {
        let refused = typecheck(&source("Type", call)).expect_err("the field is private");
        assert!(refused.contains("undischarged bound"), "{call}: {refused}");
        assert_eq!(typecheck(&source("pub Type", call)), Ok(()), "{call}");
    }
    for representation in ["Type", "pub Type"] {
        let spare = source(representation, "/Box/spare(n, b, w)");
        assert_eq!(typecheck(&spare), Ok(()), "{representation}");
    }
}

/// A proof written into a call is no fact of the scope the call stands in, and a guard that has nothing to do with a bound makes it none: the bound is refused with the guard around it as without. Named first, the proof is a fact in both.
#[test]
fn a_proof_a_call_holds_is_no_fact_whatever_stands_around_it() {
    let program = |[opened, closed]: [&str; 2], bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Io}
            use /std/Bool/{Holds}
            def ten(n: Nat, @_: Holds(n < 10)) -> Nat => n;
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(g: (Nat) -> Nat, h: (x: Nat) -> Holds(g(x) < 10), t: Nat, k: Nat) -> Nat =>
                ${opened} ${bound} ${closed};
            Io/pure(())
            "#,
            opened,
            bound,
            closed
        )
    };

    for around in [["", ""], ["match k * k < 50 | true =>", "| false => 0 end"]] {
        let refused = typecheck(&program(around, "told(ten(g(t), @h(t)) < 10)"))
            .expect_err("nothing in scope states it");
        assert!(
            refused.contains("undischarged bound"),
            "{around:?}: {refused}"
        );
        assert_eq!(
            typecheck(&program(around, "let p = h(t); told(ten(g(t), @p) < 10)")),
            Ok(()),
            "{around:?}"
        );
    }
}

/// A case left to no arm is asked again once, when no guard is left to compute, and not at each reading of a guard that takes several: one such a guard closes leaves what asking again may spend to the bounds after it. Its false neighbour is refused.
#[test]
fn a_case_a_guard_closes_leaves_a_later_bound_its_asking() {
    let program = |rounds: &str, bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Eq, print}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def long(n: Nat, j: Nat) -> Bool => match slow(${rounds}) | 0 => 0 < n | _ + 1 => 0 < j end;
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(g: (Nat) -> Nat, t: Nat, n: Nat, xs: List(Nat), u: {Nat, Nat}, e: Eq()(u.1, List/length(xs) + 1)) -> Nat =>
                (match long(n, t) | true => match n | k + 1 => k end | false => 0 end)
                + (match e
                    | refl() =>
                        match g(t) < 10
                        | false => 0
                        | true => match g(t) | 0 => 0 | w + 1 => told(w <= ${bound}) end
                        end
                    end);
            print("ok")
            "#,
            rounds,
            bound
        )
    };

    for rounds in ["3", "10000"] {
        typecheck_within(2_000_000, &program(rounds, "8")).unwrap_or_else(|error| {
            panic!("{rounds}: the case leaves the bound its asking: {error}")
        });
    }
    let refused = typecheck_within(2_000_000, &program("10000", "7"))
        .expect_err("the facts do not prove so much");
    assert!(
        refused.contains("undischarged bound") && !refused.contains("that one ran out of its"),
        "{refused}"
    );
}

/// The facts of two arms prove together the bound neither proves alone, and prove no stronger one: a length matched twice, a guard over what a function gives and the flag it reads, a guard a later match says part of, a sum and a field's call each matched twice, and an equation learned on either side of a call.
#[test]
fn a_bound_follows_from_the_facts_of_two_arms_together() {
    let program = |items: &str, body: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Bytes, Eq, prove}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            ${items}
            ${body};
            /std/print("")
            "#,
            items = items,
            body = body.replace("ASKED", asked)
        )
    };

    for (items, body, holds, fails) in [
        (
            "",
            "def f(xs: List(Nat)) -> Nat => match List/length(xs) | 0 => 0 | _ + 1 => match List/length(xs) | 0 => 0 | m + 1 => ASKED end end",
            "List/get(xs, m)",
            "List/get(xs, m + 1)",
        ),
        (
            "struct Header: pub Type { long: Bool, extra: Nat }
            def size(h: Header) -> Nat => match h.long | true => h.extra | false => 4 end;",
            "def f(h: Header, b: Bytes) -> Nat => match h.extra <= Bytes/length(b) | false => 0 | true => match size(h) | 12 => match h.long | true => ASKED | false => 0 end | _ => 0 end end",
            "told(11 < Bytes/length(b))",
            "told(12 < Bytes/length(b))",
        ),
        (
            "def next(n: Nat) -> Nat => n + 1;",
            "def f(n: Nat, m: Nat) -> Nat => match next(n) + m < 10 | false => 0 | true => match next(n) | 3 => ASKED | _ => 0 end end",
            "told(m < 7)",
            "told(m < 6)",
        ),
        (
            "",
            "def f(x: Nat, y: Nat) -> Nat => match x + y | 0 => 0 | u + 1 => match x + y | 0 => 0 | w + 1 => ASKED end end",
            "told(x + y == w + 1)",
            "told(x + y == w)",
        ),
        (
            "struct Has: pub Type { run: (Nat) -> Nat }",
            "def f(h: Has, x: Nat) -> Nat => match h.run(x) | 0 => 0 | u + 1 => match h.run(x) | 0 => 0 | w + 1 => ASKED end end",
            "told(h.run(x) == w + 1)",
            "told(h.run(x) == w)",
        ),
        // An equation is asked for its decision first, which these facts do not prove.
        (
            "def at(k: (Nat) -> Bool, n: Nat) -> {Bool, Nat} => (k(n), 0);",
            "def f(k: (Nat) -> Bool, p: {Bool, Nat}, q: {Bool, Nat}, a: Eq()(p.0, k(0)), b: Eq()(q.0, k(1)), c: Eq()(p, at(k, 5)), d: Eq()(q, at(k, 0))) -> Nat => match a | refl() => match b | refl() => match c | refl() => match d | refl() => ASKED end end end end",
            "let _: Eq()(k(0), k(1)) = prove(); 1",
            "let _: Eq()(k(0), k(2)) = prove(); 1",
        ),
        // The same, its first two equations written the other way round.
        (
            "def at(k: (Nat) -> Bool, n: Nat) -> {Bool, Nat} => (k(n), 0);",
            "def f(k: (Nat) -> Bool, p: {Bool, Nat}, q: {Bool, Nat}, a: Eq()(k(0), p.0), b: Eq()(k(1), q.0), c: Eq()(p, at(k, 5)), d: Eq()(q, at(k, 0))) -> Nat => match a | refl() => match b | refl() => match c | refl() => match d | refl() => ASKED end end end end",
            "let _: Eq()(k(0), k(1)) = prove(); 1",
            "let _: Eq()(k(0), k(2)) = prove(); 1",
        ),
        // At a type whose `==` a premise gives, which is a witness where the bound stands and none where its facts are hypotheses: the decision is asked again itself.
        (
            "use /std/{Option} use /std/ops/{Eql} def pick(@T: Type, use Eql(T), o: Option(T), b: T) -> Bool => match o | some(x) => x == b | none() => false end;",
            "def f(@T: Type, use Eql(T), use Eql/Lawful(T), g: (Nat) -> Option(T), n: Nat, b: T, c: T, xs: List(Nat), u: {Nat, Nat}, e: Eq()(u.1, List/length(xs) + 1)) -> Nat => match e | refl() => match pick(g(n), b) | false => 0 | true => match g(n) | none() => 0 | some(a) => ASKED end end end",
            "let _: Eq()(a, b) = prove(); 1",
            "let _: Eq()(a, c) = prove(); 1",
        ),
        // The bound is asked again as it is written, though it is `a` once its arms are computed.
        (
            "use /std/{Option} def yes(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end; def held(o: Option(Bool)) -> Bool => match o | some(x) => x == yes(0) | none() => false end;",
            "def f(g: (Nat) -> Option(Bool), n: Nat, xs: List(Nat), u: {Nat, Nat}, e: Eq()(u.1, List/length(xs) + 1)) -> Nat => match e | refl() => match held(g(n)) | false => 0 | true => match g(n) | none() => 0 | some(a) => ASKED end end end",
            "told(a == yes(0))",
            "told(a == yes(1))",
        ),
    ] {
        typecheck(&program(items, body, holds))
            .unwrap_or_else(|refusal| panic!("`{holds}` in `{body}`: {refusal}"));
        let refusal = error(&program(items, body, fails));
        assert!(
            refusal.contains("undischarged bound"),
            "`{fails}` in `{body}`: {refusal}"
        );
    }
}

/// What the facts of an arm no value reaches prove together proves what is asked there: the contradiction itself, by its name, and any bound.
#[test]
fn a_contradiction_among_the_facts_of_an_arm_proves_what_is_asked_there() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, prove}
            use /std/Bool/{False}
            def three(n: Nat) -> Nat => 3;
            def f(n: Nat) -> Nat => match three(n) | 0 => ${body} | _ + 1 => 1 end;
            /std/print(Nat/to_str(f(2)))
            "#,
            body
        )
    };

    assert_eq!(run(&program("match prove(@False) end")), b"1");
    assert_eq!(run(&program("10 / n")), b"1");
}

/// What an arm on a number says of a sum or a difference is a fact of its parts: how many bytes are left says that there is one to read. One further on is refused.
#[test]
fn an_arm_on_a_sum_or_a_difference_says_what_its_parts_are() {
    for (body, holds, fails) in [
        (
            "match Bytes/length(b) - x | 0 => 0 | _ + 1 => Byte/to_nat(Bytes/get(b, AT)) end",
            "x",
            "x + 1",
        ),
        (
            "match x - y | 0 => told(AT <= y) | _ => 0 end",
            "x",
            "x + 1",
        ),
        ("match x + y | 3 => told(x <= AT) | _ => 0 end", "3", "2"),
    ] {
        let program = |at: &str| {
            let body = body.replace("AT", at);

            fill!(
                r#"
                use /std/{Nat, Bool, Bytes, Byte}
                use /std/Bool/{Holds}
                def told(b: Bool, @_: Holds(b)) -> Nat => 1;
                def f(b: Bytes, x: Nat, y: Nat) -> Nat => ${body};
                /std/print("")
                "#,
                body
            )
        };

        assert_eq!(typecheck(&program(holds)), Ok(()), "{body} at {holds}");
        let refusal = error(&program(fails));
        assert!(
            refusal.contains("undischarged bound"),
            "{body} at {fails}: {refusal}"
        );
    }
}

/// A match leaves a case to no arm where the facts of the arms around it rule it out together, as it does where one alone does: a length one short of two is not nought. Under a guard that says less the case is missed.
#[test]
fn a_case_the_facts_rule_out_together_is_left_to_no_arm() {
    let program = |ruled_out: &str| {
        fill!(
            r#"
            use /std/{Nat, List}
            def f(xs: List(Nat)) -> Nat => match List/length(xs) + 1 | ${ruled_out} | _ => match List/length(xs) | m + 1 => List/get(xs, m) end end;
            /std/print(Nat/to_str(f([4, 5])))
            "#,
            ruled_out
        )
    };

    assert_eq!(run(&program("0 => 0 | 1 => 0")), b"5");
    let refusal = error(&program("0 => 0 | 2 => 0"));
    assert!(refusal.contains("missing arm"), "{refusal}");
}

/// A constructor the scrutinee is known not to be is left to no arm, in a match and in a `let`: where it is written, where a function always answers another, and where a match around says so. Under nothing that rules it out the case is missed.
#[test]
fn a_constructor_ruled_out_is_left_to_no_arm() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Option}
            def always(_n: Nat) -> Option(Nat) => Option/some(1);
            def next(o: Option(Nat)) -> Option(Nat) => match o | some(n) => Option/some(n + 1) | none() => Option/none() end;
            def f(g: (Nat) -> Option(Nat), y: Nat, z: Nat) -> Nat => ${body};
            /std/print(Nat/to_str(f((n) => Option/some(n), 4, 7)))
            "#,
            body
        )
    };

    for (body, prints) in [
        ("match Option/some(y) | some(x) => x end", "4"),
        ("let some(x) = always(y); x", "1"),
        (
            "match g(y) | none() => 0 | some(_) => match next(g(y)) | some(x) => x end end",
            "5",
        ),
    ] {
        assert_eq!(
            String::from_utf8_lossy(&run(&program(body))),
            prints,
            "{body}"
        );
    }
    for body in [
        "match g(y) | some(x) => x end",
        "match g(y) | none() => 0 | some(_) => match next(g(z)) | some(x) => x end end",
    ] {
        let refusal = error(&program(body));
        assert!(refusal.contains("missing arm"), "`{body}`: {refusal}");
    }
}

/// A bound asked again with the facts of its arms as hypotheses is asked on an allowance, a tenth of the budget, since what a guard answered then computes for as long as it likes. One run out is said, and a budget that affords it says nothing of it.
#[test]
fn asking_a_bound_again_says_where_its_allowance_ran_out() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/Bool/{Holds}
        def told(b: Bool, @_: Holds(b)) -> Nat => 1;
        def down(n: Nat, k: Nat) -> Nat => match n | 0 => k | m + 1 => down(m, k + 1) end;
        def f(z: Nat) -> Nat => match down(1000, z) | 1003 => told(z < 3) | _ => 0 end;
        /std/print("")
    "#;

    let refused =
        |budget: u64| typecheck_within(budget, source).expect_err("the bound does not hold");
    let short = refused(1_000_000);
    assert!(
        short.contains("undischarged bound") && short.contains("ran out of its 100000 units"),
        "{short}"
    );
    let afforded = refused(DEFAULT_BUDGET);
    assert!(
        afforded.contains("undischarged bound") && !afforded.contains("that one ran out of its"),
        "{afforded}"
    );
}

/// A guard too long to compute is done without where a bound asked again follows from the arms' other facts, and leaves the bounds after it their asking; one the allowance does afford is still read where the bound rests on it. The false neighbour of each is refused.
#[test]
fn a_bound_asked_again_does_without_a_guard_too_long_to_compute() {
    let program = |rounds: &str, guard: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Eq, print}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def long(n: Nat, most: Nat) -> Bool => match slow(${rounds}) | 0 => n < most | _ + 1 => false end;
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(g: (Nat) -> Nat, t: Nat, j: Nat, xs: List(Nat), u: {Nat, Nat}, e: Eq()(u.1, List/length(xs) + 1)) -> Nat =>
                match ${guard}
                | false => 0
                | true => match e
                    | refl() => match g(t) < 12
                        | false => 0
                        | true => match g(t) | 0 => 0 | w + 1 => ${asked} end
                        end
                    end
                end;
            print("ok")
            "#,
            rounds,
            guard,
            asked
        )
    };
    let undischarged = |budget: u64, program: &str| {
        let refused = typecheck_within(budget, program).expect_err("the facts prove less");
        assert!(refused.contains("undischarged bound"), "{refused}");
    };

    for rounds in ["3", "100000000"] {
        for asked in ["told(w <= 10)", "told(w <= 10) + told(w <= 11)"] {
            typecheck_within(4_000_000, &program(rounds, "long(j, 5)", asked))
                .unwrap_or_else(|error| panic!("{rounds}: `{asked}`: {error}"));
        }
        undischarged(4_000_000, &program(rounds, "long(j, 5)", "told(w <= 9)"));
    }
    // The guard alone says that `g(t)` is below ten, and is past what it is read on at first.
    let rested = |asked: &str| program("20000", "long(g(t), 10)", asked);
    assert_eq!(typecheck(&rested("told(w <= 8)")), Ok(()));
    undischarged(DEFAULT_BUDGET, &rested("told(w <= 7)"));
}

/// The bounds of one declaration share one allowance for being asked again, so what a declaration may spend does not grow with how many it has: under a budget each of twelve bounds is proved in by itself, the declaration of all is refused, and its reader is told the allowance ran out.
#[test]
fn the_bounds_of_a_declaration_share_what_asking_them_again_may_spend() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def down(n: Nat, k: Nat) -> Nat => match n | 0 => k | m + 1 => down(m, k + 1) end;
            def f(g: (Nat) -> Option(Nat)) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };
    // What makes each dear is said of the bound's own variable, so no choice of facts leaves it out.
    let bound = |at: &str| {
        format!(
            "(match g({at}) | none() => 0 | some(x) => match down(50, x) | 53 => told(x < 4) | _ => 0 end end)"
        )
    };
    let bounds = (0..12).map(|at| bound(&at.to_string())).collect::<Vec<_>>();
    let all = bounds.join(" + ");

    // One stands for the twelve, which differ in a number alone.
    assert_eq!(typecheck_within(2_000_000, &program(&bounds[0])), Ok(()));
    let refusal = typecheck_within(2_000_000, &program(&all)).expect_err("the allowance is one");
    assert!(
        refusal.contains("undischarged bound") && refusal.contains("ran out of its 200000 units"),
        "{refusal}"
    );
    assert_eq!(typecheck(&program(&all)), Ok(()));
}

/// What one arm matched, standing in another's fact or in the bound, as it is written or in what a call there computes to, is read by the case it came to: a guard over the value of an `Option`, matched on either side of it, a call of it another match says the value of, and a claim over a call whose value is known. What does not follow is refused.
#[test]
fn a_fact_that_stands_in_another_is_read_by_its_case() {
    let program = |body: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def half(o: Option(Nat)) -> Nat => match o | some(n) => n / 2 | none() => 0 end;
            def kind(n: Nat) -> Nat => match n | 0 => 7 | _ + 1 => 3 end;
            ${body};
            /std/print("")
            "#,
            body = body.replace("ASKED", asked)
        )
    };

    for (body, holds, fails) in [
        (
            "def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat => match g(y) | none() => 0 | some(x) => match fits(g(y)) | false => 0 | true => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat => match fits(g(y)) | false => 0 | true => match g(y) | none() => 0 | some(x) => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        // A field in the call's place, as a program that checks part of a record writes it.
        (
            "struct Person: pub Type { age: Option(Nat), id: Nat } def f(p: Person) -> Nat => match p.age | none() => 0 | some(x) => match fits(p.age) | true => ASKED | false => 0 end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "struct Person: pub Type { age: Option(Nat), id: Nat } def f(p: Person) -> Nat => match fits(p.age) | false => 0 | true => match p.age | none() => 0 | some(x) => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        // A check of the whole record: the field stands in what the check computes to and not in the call.
        (
            "struct Person: pub Type { age: Option(Nat), id: Nat } def valid(p: Person) -> Bool => match p.age | some(n) => n < 5 | none() => false end; def f(p: Person) -> Nat => match valid(p) | false => 0 | true => match p.age | none() => 0 | some(x) => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "struct Person: pub Type { age: Option(Nat), id: Nat } def valid(p: Person) -> Bool => match p.age | some(n) => n < 5 | none() => false end; def f(p: Person) -> Nat => match p.age | none() => 0 | some(x) => match valid(p) | false => 0 | true => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat => match g(y) | none() => 0 | some(x) => match x / 2 < 3 | false => 0 | true => match half(g(y)) | 0 => 0 | z + 1 => ASKED end end end",
            "told(z + 1 < 3)",
            "told(z + 1 < 2)",
        ),
        (
            "def f(h: (Nat) -> Bool, a: Nat) -> Nat => match kind(a) | 3 => match h(3) | true => ASKED | false => 0 end | _ => 0 end",
            "told(h(kind(a)))",
            "told(h(a))",
        ),
        // A guard written out, as a match and as a comparison: its proof is carried where no arm's equation computes through it.
        (
            "def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat => match (match g(y) | some(n) => n < 5 | none() => false end) | false => 0 | true => match g(y) | none() => 0 | some(x) => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat => match half(g(y)) < 3 | false => 0 | true => match g(y) | none() => 0 | some(x) => ASKED end end",
            "told(x / 2 < 4)",
            "told(x / 2 < 2)",
        ),
        // A test that failed is an equation too.
        (
            "def f(h: (Nat) -> Bool, a: Nat) -> Nat => match kind(a) | 3 => match h(3) | true => 0 | false => ASKED end | _ => 0 end",
            "told(Bool/not(h(kind(a))))",
            "told(Bool/not(h(a)))",
        ),
    ] {
        typecheck(&program(body, holds))
            .unwrap_or_else(|refusal| panic!("`{holds}` in `{body}`: {refusal}"));
        let refusal = error(&program(body, fails));
        assert!(
            refusal.contains("undischarged bound"),
            "`{fails}` in `{body}`: {refusal}"
        );
    }
}

/// A claim that rests on three facts is proved whichever order the three are matched in: where what `e(1)` answers makes the third's call one of `e(0)`, whose answer chooses what the third says; where one is a call over what another matched, as it is written there or at the case that one came to; and where what one guard comes to is what decides the next.
#[test]
fn a_claim_under_three_facts_is_proved_in_each_order_they_are_matched_in() {
    for (parameters, arms, holds, fails) in [
        (
            "e: (Nat) -> Bool, s: (Nat) -> Bool",
            [
                "match e(0) | false => 0 | true => INSIDE end",
                "match e(1) | false => 0 | true => INSIDE end",
                "match pick(e(small(e(1))), s(0), s(1)) | false => 0 | true => INSIDE end",
            ],
            "told(s(0))",
            "told(s(1))",
        ),
        (
            "o: (Nat) -> Option(Nat), a: Nat",
            [
                "match kind(a) | 3 => INSIDE | _ => 0 end",
                "match o(kind(a)) | none() => 0 | some(x) => INSIDE end",
                "match fits(o(kind(a))) | false => 0 | true => INSIDE end",
            ],
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "o: (Nat) -> Option(Nat), a: Nat",
            [
                "match kind(a) | 3 => INSIDE | _ => 0 end",
                "match o(kind(a)) | none() => 0 | some(x) => INSIDE end",
                "match fits(o(3)) | false => 0 | true => INSIDE end",
            ],
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "e: (Nat) -> Bool, s: (Nat) -> Bool, t: (Nat) -> Bool",
            [
                "match e(1) | false => 0 | true => INSIDE end",
                "match pick(e(1), s(0), s(1)) | false => 0 | true => INSIDE end",
                "match pick(s(0), t(0), t(1)) | false => 0 | true => INSIDE end",
            ],
            "told(t(0))",
            "told(t(1))",
        ),
    ] {
        for order in [
            [0, 1, 2],
            [0, 2, 1],
            [1, 0, 2],
            [1, 2, 0],
            [2, 0, 1],
            [2, 1, 0],
        ] {
            let program = |asked: &str| {
                let body = order.iter().rev().fold(asked.to_string(), |body, &at| {
                    arms[at].replace("INSIDE", &body)
                });
                fill!(
                    r#"
                    use /std/{Nat, Bool, Option}
                    use /std/Bool/{Holds}
                    def told(b: Bool, @_: Holds(b)) -> Nat => 1;
                    def pick(b: Bool, x: Bool, y: Bool) -> Bool => match b | true => x | false => y end;
                    def small(b: Bool) -> Nat => match b | true => 0 | false => 1 end;
                    def kind(n: Nat) -> Nat => match n | 0 => 7 | _ + 1 => 3 end;
                    def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
                    def f(${parameters}) -> Nat => ${body};
                    /std/print("")
                    "#,
                    parameters,
                    body
                )
            };

            typecheck(&program(holds))
                .unwrap_or_else(|refusal| panic!("`{holds}`, {order:?}: {refusal}"));
            let refusal = error(&program(fails));
            assert!(
                refusal.contains("undischarged bound"),
                "`{fails}`, {order:?}: {refusal}"
            );
        }
    }
}

/// A bound that follows from what a match says of a function not shown to end is proved, as it is of a function a parameter stands for: a proof may name what never returns. One short of it is refused as the bound it is.
#[test]
fn a_bound_over_a_function_not_shown_to_end_is_proved_through_it() {
    let program = |items: &str, parameters: &str, most: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            ${items}
            def f(${parameters}) -> Nat => match spin(y) | none() => 0 | some(x) => match fits(spin(y)) | false => 0 | true => told(x < ${most}) end end;
            /std/print("")
            "#,
            items,
            parameters,
            most
        )
    };

    for (items, parameters) in [
        ("", "spin: (Nat) -> Option(Nat), y: Nat"),
        ("def spin(n: Nat) -> Option(Nat) => spin(n + 1);", "y: Nat"),
    ] {
        assert_eq!(
            typecheck(&program(items, parameters, "5")),
            Ok(()),
            "`{items}`"
        );
        let refusal = error(&program(items, parameters, "4"));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains("terminate"),
            "`{items}`: {refusal}"
        );
    }
}

/// A bound is asked first with the facts that bear on it, so the checks of a record's other fields take nothing from its allowance: six bounds, each of one field, are proved under a budget that asking each with every field's checks runs out of, as it does where each bound names them all. One that does not follow is refused, asked with every fact in the end.
#[test]
fn a_bound_is_asked_first_with_the_facts_that_bear_on_it() {
    let program = |within: &str, last: &str| {
        let bounds = (0..5)
            .map(|field| format!("told(x{field} < {within}) + "))
            .collect::<String>()
            + last;
        let body = (0..6).rev().fold(bounds, |body, field| {
            format!(
                "match g({field}) | none() => 0 | some(x{field}) => match fits(g({field})) | false => 0 | true => {body} end end"
            )
        });
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def f(g: (Nat) -> Option(Nat)) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };

    assert_eq!(
        typecheck_within(100_000, &program("5", "told(x5 < 5)")),
        Ok(())
    );
    let every = "5 + (x0 + x1 + x2 + x3 + x4 + x5)";
    let last = format!("told(x5 < {every})");
    assert_eq!(typecheck(&program(every, &last)), Ok(()));
    typecheck_within(100_000, &program(every, &last))
        .expect_err("each bound names every field, so every check bears on it");
    let refusal = error(&program("5", "told(x5 < 4)"));
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}

/// A bound the facts of its own variables do not prove is asked with every fact: what decides its guard is known by a match that names no variable of the bound's, and by another that decides that one.
#[test]
fn a_bound_is_asked_with_every_fact_where_those_that_bear_on_it_are_short() {
    let program = |asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def pick(b: Bool, x: Bool, y: Bool) -> Bool => match b | true => x | false => y end;
            def f(g: (Nat) -> Option(Nat), e: (Nat) -> Bool, s: (Nat) -> Bool, y: Nat) -> Nat =>
                match pick(e(1), s(0), s(1)) | false => 0 | true => match g(y) | none() => 0 | some(x) => match pick(s(0), x < 5, x < 9) | false => 0 | true => match e(1) | false => 0 | true => ${asked} end end end end;
            /std/print("")
            "#,
            asked
        )
    };

    assert_eq!(typecheck(&program("told(x < 5)")), Ok(()));
    let refusal = error(&program("told(x < 4)"));
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}

/// A bound is proved in an arm the facts show no value reaches, by a contradiction that has nothing to do with it and that a check spelled as a function hides from the search: as it is where the comparisons are written out. Where the same facts agree it is refused.
#[test]
fn a_bound_in_an_arm_no_value_reaches_is_proved_however_its_guards_are_spelled() {
    let program = |guard: &str, compared: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat =>
                match g(0) | none() => 0 | some(z) => match ${guard} | false => 0 | true => match ${compared} | false => 0 | true => told(y < 4) end end end;
            /std/print("")
            "#,
            guard,
            compared
        )
    };

    for guard in ["fits(g(0))", "z < 5"] {
        assert_eq!(typecheck(&program(guard, "7 < z")), Ok(()), "{guard}");
        let refusal = error(&program(guard, "3 < z"));
        assert!(
            refusal.contains("undischarged bound"),
            "`{guard}`: {refusal}"
        );
    }
}

/// A bound is proved in an arm whose guard comes to another constructor by what a match around it says, and refused where the two are one. Where the guard's value stands written, or its guard is one asked already, the match is known to be at its other arm and nothing in this one says its case, so the bound is refused and its reader told that the arm is never taken.
#[test]
fn a_bound_is_proved_where_a_guard_comes_to_another_constructor() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def next(o: Option(Nat)) -> Option(Nat) => match o | some(n) => Option/some(n + 1) | none() => Option/none() end;
            def f(g: (Nat) -> Option(Nat), p: (Nat) -> Bool, y: Nat) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };
    let under = |guard: &str, arms: &str| {
        program(&format!(
            "match g(y) | none() => 0 | some(x) => match {guard} {arms} end end"
        ))
    };

    assert_eq!(
        typecheck(&under(
            "next(g(y))",
            "| none() => told(x < 4) | some(_) => 0"
        )),
        Ok(())
    );
    let taken = error(&under(
        "next(g(y))",
        "| none() => 0 | some(_) => told(x < 4)",
    ));
    assert!(
        taken.contains("undischarged bound") && !taken.contains("this arm is never taken"),
        "{taken}"
    );

    for never in [
        under(
            "match g(y) | some(n) => Option/some(n + 1) | none() => Option/none() end",
            "| none() => told(x < 4) | some(_) => 0",
        ),
        program("match Option/some(y) | none() => told(y < 4) | some(_) => 0 end"),
        program(
            "match p(y) | false => 0 | true => match p(y) | true => 0 | false => told(y < 4) end end",
        ),
    ] {
        let refusal = error(&never);
        assert!(
            refusal.contains("undischarged bound") && refusal.contains("this arm is never taken"),
            "{refusal}"
        );
    }
}

/// Two matches that each name a part of one value name one part: `wrap(n)` and `again(n)` compute to `some(n)`, so under `some(w)` of the one and `some(u)` of the other `w` is `u`, and each is `n`. It is so of a part inside a part, of a text as of a number, and whichever match stands around the other. Refused: what neither says, and two calls of two values.
#[test]
fn what_two_matches_say_of_one_value_proves_a_bound_over_both() {
    let program = |outer: &str, inner: &str, bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Option, Eq, prove}
            use /std/Bool/{Holds}
            def wrap(@A: Type, a: A) -> Option(A) => Option/some(a);
            def again(@A: Type, a: A) -> Option(A) => Option/some(a);
            def f(n: Nat, m: Nat, s: Str) -> Nat =>
                match ${outer}
                | none() => 0
                | some(w) => match ${inner} | none() => 0 | some(u) => let _: ${bound} = prove(); 1 end
                end;
            /std/print("")
            "#,
            outer,
            inner,
            bound
        )
    };

    for (outer, inner) in [("wrap(n)", "again(n)"), ("again(n)", "wrap(n)")] {
        for bound in [
            "Eq()(w, u)",
            "Eq()(u, w)",
            "Eq()(w, n)",
            "Holds(w < u + 1)",
            "Holds(w <= n)",
        ] {
            assert_eq!(
                typecheck(&program(outer, inner, bound)),
                Ok(()),
                "`{outer}`, `{inner}`, `{bound}`"
            );
        }
    }
    for (outer, inner) in [
        ("wrap(s)", "again(s)"),
        ("wrap(wrap(n))", "again(again(n))"),
    ] {
        assert_eq!(
            typecheck(&program(outer, inner, "Eq()(w, u)")),
            Ok(()),
            "`{outer}`, `{inner}`"
        );
    }
    for (outer, inner, bound) in [
        ("wrap(n)", "again(n)", "Eq()(w, u + 1)"),
        ("wrap(n)", "again(n)", "Holds(w < u)"),
        ("wrap(n)", "again(m)", "Eq()(w, u)"),
    ] {
        let refusal = error(&program(outer, inner, bound));
        assert!(
            refusal.contains("undischarged bound"),
            "`{outer}`, `{inner}`, `{bound}`: {refusal}"
        );
    }
}

/// A bound proved today by what the facts say of one another keeps its proof beside a match that names a part: `p` is written over `w`, which the match on `wrap(t)` says is `t`, so a bound that put `t` for `w` would be left with no hypothesis to state it. In each order the arms are matched in; the neighbour over the other text is refused.
#[test]
fn a_name_a_match_gives_a_part_is_kept_where_a_hypothesis_is_written_over_it() {
    let arms = [
        "match e(0) | false => 0 | true => INSIDE end",
        "match e(1) | false => 0 | true => INSIDE end",
        "match pick(e(small(e(1))), s(0), s(1)) | false => 0 | true => INSIDE end",
    ];
    for order in [
        [0, 1, 2],
        [0, 2, 1],
        [1, 0, 2],
        [1, 2, 0],
        [2, 0, 1],
        [2, 1, 0],
    ] {
        let program = |asked: &str| {
            let body = order.iter().rev().fold(asked.to_string(), |body, &at| {
                arms[at].replace("INSIDE", &body)
            });
            fill!(
                r#"
                use /std/{Nat, Bool, Option, Str}
                use /std/Bool/{Holds}
                def told(b: Bool, @_: Holds(b)) -> Nat => 1;
                def wrap(s: Str) -> Option(Str) => Option/some(s);
                def pick(b: Bool, x: Bool, y: Bool) -> Bool => match b | true => x | false => y end;
                def either(b: Bool, x: Str, y: Str) -> Str => match b | true => x | false => y end;
                def small(b: Bool) -> Nat => match b | true => 0 | false => 1 end;
                def f(e: (Nat) -> Bool, s: (Nat) -> Bool, ok: (Str) -> Bool, h: (t: Str) -> Holds(ok(t)), t: Str, v: Str) -> Nat =>
                    match wrap(t)
                    | none() => 0
                    | some(w) => let _p: Holds(ok(w)) = h(w); ${body}
                    end;
                /std/print("")
                "#,
                body
            )
        };

        typecheck(&program("told(ok(either(s(0), w, v)))"))
            .unwrap_or_else(|refusal| panic!("{order:?}: {refusal}"));
        let refusal = error(&program("told(ok(either(s(0), v, w)))"));
        assert!(
            refusal.contains("undischarged bound"),
            "{order:?}: {refusal}"
        );
    }
}

/// The declarations the tests of an equation held as a proof are over: `Two`, a type that is no number, so that no test here is the search's over numbers.
fn over_two(declared: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Flt, Option, Eq, Map, Str, prove}
        use /std/Bool/{Holds, False}
        induct Two: pub Type | one() | two() end
        def other(t: Two) -> Two => match t | one() => Two/two() | two() => Two/one() end;
        def pick(n: Nat) -> Two => match n | 0 => Two/one() | _ + 1 => Two/two() end;
        ${declared}
        /std/print("")
        "#,
        declared
    )
}

/// Assert that each of `holds` is accepted and each of `fails` refused as a bound nothing discharged, or as an arm left out.
fn assert_told_apart(holds: &[&str], fails: &[&str]) {
    for declared in holds {
        assert_eq!(typecheck(&over_two(declared)), Ok(()), "`{declared}`");
    }
    for declared in fails {
        let refusal = error(&over_two(declared));
        assert!(
            (refusal.contains("undischarged bound") || refusal.contains("no arm matches"))
                && !refusal.contains(DEFECT_LINE),
            "`{declared}`: {refusal}"
        );
    }
}

/// An equation held as a proof is read as an arm's is, at a type that is no number: it carries a proposition from one side to the other, rules out an arm left out, and refutes where its two sides are two constructors.
#[test]
fn an_equation_held_as_a_proof_is_read_as_an_arms_is() {
    assert_told_apart(
        &[
            "def f(g: (Nat) -> Two, n: Nat, F: (Two) -> Prop, z: F(Two/one()), e: Eq()(g(n), Two/one())) -> F(g(n)) => prove();",
            "def f(e: Eq()(Two/one(), Two/two())) -> False => match prove(@False) end;",
            "def f(e: Eq()(pick(0), Two/two())) -> False => match prove(@False) end;",
            "def f(m: Map(Str, Nat), k: Str, v: Nat, e: Eq()(Map/try_get(m, k), Option/some(v))) -> Nat => match Map/try_get(m, k) | some(w) => w end;",
            "def f(m: Map(Str, Nat), k: Str, v: Nat, e: Eq()(Map/try_get(m, k), Option/some(v))) -> Nat => match Map/try_get(m, k) | none() => 0 | some(w) => let _: Eq()(w, v) = prove(); w end;",
            "def f(x: Two, y: Two, e: Eq()(Option/some(x), Option/some(y))) -> Eq()(x, y) => prove();",
            "def f(g: (Nat) -> Two, n: Nat, m: Nat, F: (Two) -> Prop, z: F(Two/one()), e: Eq()(g(n), g(m))) -> Nat => match g(m) | one() => let _: F(g(n)) = prove(); 1 | two() => 0 end;",
        ],
        &[
            "def f(g: (Nat) -> Two, n: Nat, F: (Two) -> Prop, z: F(Two/one()), e: Eq()(g(n), Two/two())) -> F(g(n)) => prove();",
            "def f(e: Eq()(Two/one(), Two/one())) -> False => match prove(@False) end;",
            "def f(m: Map(Str, Nat), k: Str, e: Eq()(Map/try_get(m, k), Option/none())) -> Nat => match Map/try_get(m, k) | some(w) => w end;",
            "def f(m: Map(Str, Nat), k: Str, v: Nat, e: Eq()(Map/try_get(m, k), Option/some(v))) -> Nat => match Map/try_get(m, k) | none() => 0 | some(w) => let _: Eq()(w, v + 1) = prove(); w end;",
            "def f(g: (Nat) -> Two, n: Nat, m: Nat, F: (Two) -> Prop, z: F(Two/one()), e: Eq()(g(n), g(m))) -> Nat => match g(m) | two() => let _: F(g(n)) = prove(); 1 | one() => 0 end;",
        ],
    );
}

/// A proof that a truth value is not so gives it `false` wherever it stands, as a proof that it is so gives it `true`.
#[test]
fn a_hypothesis_that_denies_a_truth_value_gives_it_false() {
    let program = |facts: &str, claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print, prove}
            use /std/Bool/{Holds}
            def step(b: Bool) -> Nat => match b | true => 0 | false => 1 end;
            def f(p: (Nat) -> Bool, g: (Bool) -> Bool, x: Nat, y: Nat, ${facts}) -> Holds(${claim}) => prove();
            print("ok")
            "#,
            facts,
            claim
        )
    };

    for (facts, claim) in [
        ("h: Holds(Bool/not(p(x))), q: Holds(g(p(x)))", "g(false)"),
        ("h: Holds(Bool/not(x < 3)), q: Holds(g(x < 3))", "g(false)"),
        ("h: Holds(p(x)), q: Holds(g(p(x)))", "g(true)"),
    ] {
        assert_eq!(
            typecheck(&program(facts, claim)),
            Ok(()),
            "`{claim}` from `{facts}`"
        );
    }
    for (facts, claim) in [
        ("h: Holds(Bool/not(p(x))), q: Holds(g(p(x)))", "g(true)"),
        ("h: Holds(Bool/not(p(y))), q: Holds(g(p(x)))", "g(false)"),
        ("h: Holds(p(x)), q: Holds(step(p(x)) <= y)", "1 <= y"),
    ] {
        let refused = error(&program(facts, claim));
        assert!(
            refused.contains("undischarged bound") && !refused.contains(DEFECT_LINE),
            "`{claim}` from `{facts}`: {refused}"
        );
    }
}

/// Each condition of a fact is told before any equation held as a proof is read, of which there may be any number that say nothing of the bound; and a bound that needs such an equation is proved beside a fact that has no condition, and beside one it needs a condition of.
#[test]
fn a_condition_is_told_before_the_equations_held_as_proofs() {
    let chained = (0..200)
        .map(|at| format!("e{at}: Eq()(g({at}), g({})), ", at + 1))
        .collect::<String>();
    let program = |equations: &str, fact: &str, claim: &str| {
        format!(
            "def f(g: (Nat) -> Nat, x: Nat, {equations}h: Holds({fact})) -> Holds({claim}) => prove();"
        )
    };
    let one = "e: Eq()(g(0), g(1)), ";
    assert_told_apart(
        &[
            &program(&chained, "x != 0 && 10 / x > 1", "x != 0"),
            &program(one, "g(0) < 9", "g(1) < 9"),
            &program(one, "x != 0 && 10 / x > g(0)", "10 / x > g(1)"),
            "def f(g: (Nat) -> Nat, x: Nat, e: Eq()(g(0), g(1))) -> Nat => match x != 0 && 10 / x > g(0) | true => let _: Holds(10 / x > g(1)) = prove(); 1 | false => 0 end;",
        ],
        &[
            &program(one, "g(0) < 9", "g(1) < 8"),
            &program(one, "x != 0 && 10 / x > 1", "x != 1"),
        ],
    );
}

/// A call whose body holds a proof only an arm types is no term once it is opened at an expression, and is read over a name for it: in the bound, in a hypothesis, at a constructor the call computes to, through a recursion, and with the equation that says what the name is. A local's type may write the expression at levels of its own. The innermost call is asked first, so that one name opens each that holds it. Where no name helps, the report says what its reader may write.
#[test]
fn a_call_opened_at_an_expression_is_read_over_a_name_for_it() {
    let program = |declared: &str| {
        fill!(
            r#"
            induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            def num(n: Nat, m: Nat, e: Eq()(n, m)) -> Nat => n + m;
            def val(n: Nat, v: Vect(n), s: Nat) -> Nat =>
                s + (match v | nil() => 0 | cons(k, r) => num(n, k + 1, Eq/refl()) end);
            def both(n: Nat, v: Vect(n), s: Nat, t: Nat) -> Bool =>
                (match v | nil() => true | cons(k, r) => num(n, k + 1, Eq/refl()) != 0 end) && s == t;
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def pair(o: Option(Nat), k: (Bool) -> Bool, s: Nat, t: Nat) -> Bool =>
                k(match o
                | none() => true
                | some(w) =>
                    ((x: Option(Nat), e: Eq()(o, x)) =>
                        match x
                        | none() => true
                        | some(u) =>
                            let r: Eq()(w, u) = match e | refl() => Eq/refl() end;
                            match r | refl() => w == u end
                        end)(o, Eq/refl())
                end) && s == t;
            def nought(n: Nat) -> Vect(n) => match n | 0 => Vect/nil() | m + 1 => Vect/cons(m, nought(m)) end;
            def up(b: Bool, n: Nat, v: Vect(n), s: Nat) -> Nat =>
                match b
                | false => s
                | true => s + (match v | nil() => 0 | cons(k, r) => match n | m + 1 => up(b, m, nought(m), s) end end)
                end;
            def dbl(n: Nat) -> Nat => n + n;
            def twice(b: Bool) -> Bool => b && b;
            def Joined(y: Nat, z: Nat) -> Type => Vect(y + z);
            ${declared}
            "#,
            declared
        )
    };
    let holds = [
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat, t: Nat, p: Holds(twice(both(y + z, v, s, t)))) -> Holds(s == t) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat) -> Holds(s <= val(y + z, v, s) + s) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat, t: Nat, p: Holds(both(y + z, v, s, t))) -> Holds(s == t) => prove();",
        "def f(k: (Bool) -> Bool, s: Nat, t: Nat, p: Holds(pair(wrap(3), k, s, t))) -> Holds(s == t) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat) -> Holds(up(true, y + z, v, s) <= up(true, y + z, v, s) + 1) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat, p: Holds(both(y + z, v, s, y + z))) -> Holds(y <= s) => prove();",
        "def f(xs: /std/List(Nat), v: Vect(/std/List/length(xs)), s: Nat) -> Holds(s <= val(/std/List/length(xs), v, s) + s) => prove();",
    ]
    .map(program);
    let fails = [
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat, t: Nat, p: Holds(twice(both(y + z, v, s, t)))) -> Holds(s == t + 1) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat) -> Holds(s + 1 <= val(y + z, v, s)) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat, t: Nat, p: Holds(both(y + z, v, s, t))) -> Holds(s == t + 1) => prove();",
        "def f(k: (Bool) -> Bool, s: Nat, t: Nat, p: Holds(pair(wrap(3), k, s, t))) -> Holds(s == 3) => prove();",
        "def f(y: Nat, z: Nat, v: Vect(y + z), s: Nat, p: Holds(both(y + z, v, s, y + z))) -> Holds(y + 1 <= s) => prove();",
    ]
    .map(program);

    assert_told_apart(
        &holds.each_ref().map(String::as_str),
        &fails.each_ref().map(String::as_str),
    );

    // A type that holds the sum under a name of its own takes no name for it, and the report says what to write: of the innermost call, and of the expression that names a local.
    for (claim, call) in [
        ("s <= val(y + z, v, s)", "val(y + z, v, s)"),
        ("s <= dbl(val(y + z, v, s))", "val(y + z, v, s)"),
        ("s <= up(true, y + z, v, s)", "up(true, y + z, v, s)"),
    ] {
        let refusal = error(&over_two(&program(&format!(
            "def f(y: Nat, z: Nat, v: Joined(y, z), s: Nat) -> Holds({claim}) => prove();"
        ))));
        assert!(
            refusal.contains(&format!(
                "│  a call here can be opened at a name and not at an expression\n│  the call: `{call}`\n│  take `y + z` as a parameter of a function of its own\n"
            )) && !refusal.contains(DEFECT_LINE),
            "`{claim}`: {refusal}"
        );
    }
}

/// Which way round a program writes an equation decides nothing: of a call and a value, of two calls, whichever of the two the claim and the fact are about, and held both ways at once.
#[test]
fn an_equation_is_read_alike_whichever_way_round_it_is_written() {
    for equations in [
        "h: Eq()(g(x), g(y))",
        "h: Eq()(g(y), g(x))",
        "h: Eq()(g(x), g(y)), i: Eq()(g(y), g(x))",
        "h: Eq()(g(x), g(y)), i: Eq()(g(x), g(y))",
    ] {
        for [fact, claim] in [["x", "y"], ["y", "x"]] {
            let program = |claim: &str| {
                format!(
                    "def f(g: (Two) -> Two, x: Two, y: Two, F: (Two) -> Prop, {equations}, w: F(g({fact}))) -> F({claim}) => prove();"
                )
            };
            assert_told_apart(
                &[&program(&format!("g({claim})"))],
                &[&program(&format!("g(g({claim}))"))],
            );
        }
    }
    assert_told_apart(
        &[
            "def f(g: (Nat) -> Two, n: Nat, F: (Two) -> Prop, z: F(Two/one()), e: Eq()(Two/one(), g(n))) -> F(g(n)) => prove();",
            "def f(g: (Nat) -> Option(Two), n: Nat, v: Two, e: Eq()(Option/some(v), g(n))) -> Nat => match g(n) | some(_) => 1 end;",
            "def f(g: (Two) -> Two, x: Two, y: Two, u: Two, F: (Two) -> Prop, h: Eq()(g(x), g(y)), i: Eq()(g(u), g(y)), w: F(g(x))) -> F(g(u)) => prove();",
            "def f(g: (Two) -> Two, p: (Two) -> Bool, x: Two, y: Two, h: Eq()(g(x), g(y)), w: Holds(p(g(x)))) -> Holds(p(g(y))) => prove();",
        ],
        &[
            "def f(g: (Two) -> Two, p: (Two) -> Bool, x: Two, y: Two, h: Eq()(g(x), g(y)), w: Holds(p(g(x)))) -> Holds(p(g(other(y)))) => prove();",
        ],
    );
}

/// Two sides that are one call of two values a program writes, two numbers, two sums, two operations on the same numbers, two constructors, two truth values or two types, are read one way however the equation is written, so one that states each way undoes nothing.
#[test]
fn an_equation_between_calls_of_two_values_is_read_one_way() {
    for (of, one, two) in [
        ("Nat", "1", "2"),
        ("Nat", "9", "10"),
        ("Nat", "n + 1", "n + 2"),
        ("Nat", "n + m", "n * m"),
        ("Type", "Nat", "Two"),
        ("Two", "Two/one()", "Two/two()"),
        ("Bool", "true", "false"),
        ("Flt", "+1.0", "+2.0"),
        ("(Nat, Nat) -> Nat", "(a, _) => a", "(_, b) => b"),
    ] {
        let there = format!("h: Eq()(g({one}), g({two})), ");
        let back = format!("i: Eq()(g({two}), g({one})), ");
        for equations in [there.clone(), back.clone(), format!("{there}{back}")] {
            let program = |fact: &str, claim: &str| {
                format!(
                    "def f(n: Nat, m: Nat, g: ({of}) -> Two, F: (Two) -> Prop, {equations}w: F(g({fact}))) -> F({claim}) => prove();"
                )
            };
            assert_told_apart(
                &[
                    &program(one, &format!("g({two})")),
                    &program(two, &format!("g({one})")),
                ],
                &[&program(one, &format!("other(g({two}))"))],
            );
        }
    }
}

/// Two sides are ordered in the size of their graphs: thirty pairs, each of the one before it twice, over a sum and over the product of the same two numbers, over two floats, and over two truth values. Written out, each would be a tree of a thousand million leaves.
#[test]
fn two_sides_that_share_their_parts_are_ordered_in_the_size_of_their_graphs() {
    for (of, one, two) in [
        ("Nat", "z + z", "z * z"),
        ("Flt", "+1.0", "+2.0"),
        ("Bool", "true", "false"),
    ] {
        let paired = |name: &str, leaf: &str| {
            let pairs = (0..30)
                .map(|at| format!("let {name}{} = P/two({name}{at}, {name}{at}); ", at + 1))
                .collect::<String>();

            format!("let {name}0 = P/at({leaf}); {pairs}")
        };
        let refusal = error(&fill!(
            r#"
            use /std/{Nat, Bool, Flt, Eq, Io, prove}
            use /std/Bool/{Holds}
            induct P: Type | at(${of}) | two(P, P) end
            def f(z: Nat, g: (P) -> Nat, h: (p: P, q: P) -> Eq()(g(p), g(q))) -> Nat =>
                ${these}
                ${those}
                let e: Eq()(g(a30), g(b30)) = h(a30, b30);
                let _: Holds(z <= 3) = prove();
                z;
            Io/pure(())
            "#,
            of,
            these = paired("a", one),
            those = paired("b", two)
        ));
        assert!(
            refusal.contains("undischarged bound"),
            "over `{of}`: {refusal}"
        );
    }
}

/// An equation that leads back to what it replaces ends, read the way that makes it smaller, and two that lead round to each other are one.
#[test]
fn an_equation_that_leads_back_to_itself_is_read_to_an_end() {
    assert_told_apart(
        &[
            "def f(s: (Two) -> Two, n: Two, F: (Two) -> Prop, z: F(n), e: Eq()(n, s(n))) -> F(s(s(n))) => prove();",
        ],
        &[
            "def f(s: (Two) -> Two, n: Two, m: Two, F: (Two) -> Prop, z: F(m), e: Eq()(n, s(n))) -> F(s(s(n))) => prove();",
            "def f(a: Two, b: Two, F: (Two) -> Prop, e: Eq()(a, b), h: Eq()(b, a)) -> F(a) => prove();",
        ],
    );
}

/// A bound proved from what two arms say of the parts of one value keeps its proof beside many equations that say nothing of it and lead into one another: they are read last, so none of them spends what it needs.
#[test]
fn equations_nothing_needs_take_nothing_from_a_bound() {
    let held = (0..80)
        .map(|at| format!("e{at}: Eq()(q({at}), q({at} + 1)), "))
        .collect::<String>();
    let program = |bound: &str| {
        format!(
            "def wrap(n: Nat) -> Option(Nat) => Option/some(n);\ndef again(n: Nat) -> Option(Nat) => Option/some(n);\ndef f(q: (Nat) -> Two, {held}n: Nat) -> Nat => match wrap(n) | none() => 0 | some(w) => match again(n) | none() => 0 | some(u) => let _: {bound} = prove(); 1 end end;"
        )
    };

    assert_told_apart(&[&program("Eq()(w, u)")], &[]);
}

/// A claim is carried along more equations than one statement may be rewritten by, whichever end of them is written first.
#[test]
fn a_chain_of_equations_is_followed_however_long_it_is() {
    let program = |places: Vec<usize>, claim: usize| {
        let held = places
            .iter()
            .map(|at| format!("e{at}: Eq()(q({at}), q({})), ", at + 1))
            .collect::<String>();
        format!(
            "def f(q: (Nat) -> Two, F: (Two) -> Prop, {held}z: F(q(0))) -> F(q({claim})) => prove();"
        )
    };

    assert_told_apart(
        &[
            &program((0..40).collect(), 40),
            &program((0..40).rev().collect(), 40),
        ],
        &[&program((0..40).collect(), 1000)],
    );
}

/// A value of an indexed family that is long to compute takes nothing from a bound beside it: what values say of their indices is worked out once everything else has refused the bound, each on an allowance of its own.
#[test]
fn a_value_long_to_compute_takes_nothing_from_a_bound() {
    let program = |steps: &str, claim: &str| {
        format!(
            "induct Tag: (Nat) -> pub Type | tag(i: Nat): (i) end\ndef make(n: Nat) -> Tag(0) => match n | 0 => Tag/tag(0) | k + 1 => make(k) end;\ndef f(g: (Nat) -> Two, F: (Two) -> Prop, n: Nat, e: Eq()(g(n), Two/one()), z: F(Two/one())) -> Nat => let t = make({steps}); let _: F({claim}) = prove(); 1;"
        )
    };

    for steps in ["3", "100000000"] {
        assert_told_apart(&[&program(steps, "g(n)")], &[&program(steps, "g(n + 1)")]);
    }
    assert!(!error(&over_two(&program("100000000", "g(n + 1)"))).contains("ran out"));
}

/// A step of a proof that has no statement where it stands is a step not taken, and no mistake of the compiler's: `read(g(n), h)` says nothing of another value in the place of `g(n)`, where `h` is of a type that names `g(n)`, and `u`, whose type the part beside it decides, is read beside that one, and says of `z` what it is and nothing of the number after it. Each bound is refused as one that nothing discharged.
#[test]
fn a_step_that_states_nothing_is_told_as_no_mistake_of_the_compilers() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, Eq, prove}
            use /std/Bool/{Holds}
            induct Two: pub Type | one() | two() end
            def at(t: Two) -> Type => match t | one() => Nat | two() => Bool end;
            def held(k: Nat) -> Type => match k | 0 => Option(Nat) | _ + 1 => Nat end;
            induct Bag: pub Type | bag(k: Nat, v: held(k)) end
            def make(v: Option(Nat)) -> Bag => Bag/bag(0, v);
            def f(g: (Nat) -> Two, o: (Nat) -> Option(Nat), n: Nat, h: at(g(n)), read: (t: Two, _: at(t)) -> Nat) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };
    let beside = |claim: &str| {
        fill!(
            "match make(o(n)) | bag(k, u) => match k | 0 => match u | some(z) => let _: Eq()(o(n), Option/some(${claim})) = prove(); 1 | none() => 0 end | _ + 1 => 0 end end",
            claim
        )
    };

    for body in [
        "match g(n) | one() => let _: Holds(read(g(n), h) < 5) = prove(); 1 | two() => 0 end",
        "match read(g(n), h) < 9 | true => match g(n) | one() => let _: Holds(n < 5) = prove(); 1 | two() => 0 end | false => 2 end",
        &beside("z + 1"),
    ] {
        let refusal = error(&program(body));
        assert!(
            refusal.contains("undischarged bound")
                && !refusal.contains("did not check")
                && !refusal.contains(DEFECT_LINE),
            "`{body}`: {refusal}"
        );
    }

    assert_eq!(typecheck(&program(&beside("z"))), Ok(()));
}

/// A field whose type names another is read beside that one, by a function of the value, so a fact between two such structures, or two such pairs, says that the two are one where the ones they are typed by are. A refusal beside one is told as no mistake of the compiler's, and a field whose type stands by itself is read past it.
#[test]
fn a_field_whose_type_another_decides_is_told_as_no_mistake_of_the_compilers() {
    let program = |fact: &str, claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            use /std/Bool/{Holds}
            induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            struct D: Type { n: Nat, m: Nat, v: Vect(n) }
            def f(g: (Nat) -> Vect(3), q: (Nat) -> Nat, a: Nat, b: Nat, h: ${fact}) -> ${claim} => prove();
            /std/print("")
            "#,
            fact,
            claim
        )
    };
    for fact in [
        "Eq()(D { n = 3, m = q(a), v = g(a) }, D { n = 3, m = q(b), v = g(b) })",
        "Eq(@{n: Nat, m: Nat, Vect(n)})((3, q(a), g(a)), (3, q(b), g(b)))",
    ] {
        for claim in ["Holds(q(a) <= q(b))", "Eq()(g(a), g(b))"] {
            assert_eq!(typecheck(&program(fact, claim)), Ok(()), "{fact} {claim}");
        }
        for claim in ["Holds(a <= b)", "Eq()(g(a), g(b + 1))"] {
            let refusal = error(&program(fact, claim));
            assert!(
                refusal.contains("undischarged bound")
                    && !refusal.contains("did not check")
                    && !refusal.contains(DEFECT_LINE),
                "{fact} {claim}\n{refusal}"
            );
        }
    }
}

/// What an arm says of a part is read where the part's name was itself taken apart since, by a successor, at a literal, and as one part of two, and through two matches on one value whose name was. The neighbour is refused.
#[test]
fn a_part_is_read_where_its_name_was_taken_apart_since() {
    let program = |body: &str, bound: &str| {
        let body = body.replace("ASKED", &format!("let _: {bound} = prove(); 1"));
        fill!(
            r#"
            use /std/{Nat, Option, Eq, prove}
            use /std/Bool/{Holds}
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def again(n: Nat) -> Option(Nat) => Option/some(n);
            induct Two: Type | none() | two(a: Nat, b: Nat) end
            def make(a: Nat, b: Nat) -> Two => Two/two(a, b);
            def f(g: (Nat) -> Nat, n: Nat, m: Nat) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };

    for (body, holds, fails) in [
        (
            "match wrap(g(n)) | none() => 0 | some(w) => match w | 0 => 0 | k + 1 => ASKED end end",
            ["Eq()(g(n), k + 1)", "Holds(k < g(n))"],
            ["Eq()(g(n), k + 2)", "Holds(g(n) <= k)"],
        ),
        (
            "match wrap(g(n)) | none() => 0 | some(w) => match w | 3 => ASKED | _ => 0 end end",
            ["Eq()(g(n), 3)", "Holds(g(n) < 4)"],
            ["Eq()(g(n), 4)", "Holds(g(n) < 3)"],
        ),
        (
            "match make(g(n), m) | none() => 0 | two(a, b) => match a | 0 => 0 | k + 1 => ASKED end end",
            ["Eq()(g(n), k + 1)", "Holds(b + k < m + g(n))"],
            ["Eq()(g(n), k + 2)", "Holds(b + g(n) <= m + k)"],
        ),
        (
            "match wrap(g(n)) | none() => 0 | some(w) => match again(g(n)) | none() => 0 | some(u) => match w | 0 => 0 | k + 1 => ASKED end end end",
            ["Eq()(u, k + 1)", "Eq()(g(n), k + 1)"],
            ["Eq()(u, k + 2)", "Eq()(g(n), u + 1)"],
        ),
    ] {
        for bound in holds {
            assert_eq!(
                typecheck(&program(body, bound)),
                Ok(()),
                "`{body}`, `{bound}`"
            );
        }
        for bound in fails {
            let refusal = error(&program(body, bound));
            assert!(
                refusal.contains("undischarged bound"),
                "`{body}`, `{bound}`: {refusal}"
            );
        }
    }
}

/// What an arm says of a list is read by the elements it begins with and by what follows them, as a constructor's value is by its payloads, and of a run of bytes alike: at its first place and past it, where the name was itself taken apart since, and of a list written over a name. The neighbour is refused.
#[test]
fn a_lists_elements_and_what_follows_them_are_read_as_parts() {
    let program = |body: &str, bound: &str| {
        let body = body.replace("ASKED", &format!("let _: {bound} = prove(); 1"));
        fill!(
            r#"
            use /std/{Nat, Bool, Byte, Bytes, List, Eq, prove}
            use /std/Bool/{Holds}
            def one(b: Bool, n: Nat) -> List(Nat) => match b | true => [n] | false => [n] end;
            def two(b: Bool, n: Nat, m: Nat) -> List(Nat) => match b | true => [n, m] | false => [m] end;
            def ahead(b: Bool, n: Nat, xs: List(Nat)) -> List(Nat) => match b | true => [n, ..xs] | false => xs end;
            def three(b: Bool, n: Nat, xs: List(Nat)) -> List(Nat) => match b | true => [0, 1, n, ..xs] | false => xs end;
            def cut(b: Bool, x: Byte) -> Bytes => match b | true => 0x[x] | false => 0x[] end;
            def past(b: Bool, x: Byte) -> Bytes => match b | true => 0x[0x00, 0x01, x] | false => 0x[] end;
            def f(b: Bool, g: (Nat) -> Nat, n: Nat, m: Nat, xs: List(Nat), x: Byte, z: Byte) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };

    for (body, holds, fails) in [
        (
            "match one(b, n) | [w, .._] => match b | true => ASKED | false => 0 end | [] => 0 end",
            ["Eq()(w, n)", "Holds(w <= n)"],
            ["Eq()(w, m)", "Holds(w < n)"],
        ),
        (
            "match two(b, n, m) | [w, u, .._] => match b | true => ASKED | false => 0 end | _ => 0 end",
            ["Eq()(u, m)", "Holds(w + u <= n + m)"],
            ["Eq()(u, n)", "Holds(w + u < n + m)"],
        ),
        (
            "match ahead(b, n, xs) | [w, ..rest] => match b | true => ASKED | false => 0 end | [] => 0 end",
            [
                "Eq()(rest, xs)",
                "Holds(List/length(rest) <= List/length(xs))",
            ],
            [
                "Eq()(rest, [n])",
                "Holds(List/length(rest) < List/length(xs))",
            ],
        ),
        (
            "match one(b, g(n)) | [w, .._] => match b | true => match w | 0 => 0 | k + 1 => ASKED end | false => 0 end | [] => 0 end",
            ["Eq()(g(n), k + 1)", "Holds(k < g(n))"],
            ["Eq()(g(n), k + 2)", "Holds(g(n) <= k)"],
        ),
        (
            "match cut(b, x) | 0x[y, .._] => match b | true => ASKED | false => 0 end | 0x[] => 0 end",
            ["Eq()(y, x)", "Holds(Byte/to_nat(y) <= Byte/to_nat(x))"],
            ["Eq()(y, z)", "Holds(Byte/to_nat(y) < Byte/to_nat(x))"],
        ),
        (
            "match three(b, n, xs) | [_, _, w, .._] => match b | true => ASKED | false => 0 end | _ => 0 end",
            ["Eq()(w, n)", "Holds(w <= n)"],
            ["Eq()(w, 1)", "Holds(w < n)"],
        ),
        (
            "match three(b, n, xs) | [_, _, _, ..rest] => match b | true => ASKED | false => 0 end | _ => 0 end",
            [
                "Eq()(rest, xs)",
                "Holds(List/length(rest) <= List/length(xs))",
            ],
            [
                "Eq()(rest, [n])",
                "Holds(List/length(rest) < List/length(xs))",
            ],
        ),
        (
            "match three(b, g(n), xs) | [_, _, w, .._] => match b | true => match w | 0 => 0 | k + 1 => ASKED end | false => 0 end | _ => 0 end",
            ["Eq()(g(n), k + 1)", "Holds(k < g(n))"],
            ["Eq()(g(n), k + 2)", "Holds(g(n) <= k)"],
        ),
        (
            "match past(b, x) | 0x[_, _, y, .._] => match b | true => ASKED | false => 0 end | _ => 0 end",
            ["Eq()(y, x)", "Holds(Byte/to_nat(y) <= Byte/to_nat(x))"],
            ["Eq()(y, z)", "Holds(Byte/to_nat(y) < Byte/to_nat(x))"],
        ),
    ] {
        for bound in holds {
            assert_eq!(
                typecheck(&program(body, bound)),
                Ok(()),
                "`{body}`, `{bound}`"
            );
        }
        for bound in fails {
            let refusal = error(&program(body, bound));
            assert!(
                refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
                "`{body}`, `{bound}`: {refusal}"
            );
        }
    }
}

/// A fact of one field of a value says nothing of its others, however many it has: forty equations between the fields of two values are read, and refute nothing, on a hundredth of the default budget. With a comparison that contradicts one of them they prove `False`.
#[test]
fn facts_of_the_fields_of_two_wide_values_are_read_each_of_its_own() {
    let fields = |of: &dyn Fn(usize) -> String| (0..40).map(of).collect::<Vec<_>>().join(", ");
    let program = |more: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            use /std/Bool/{False, Holds}
            struct Wide: pub Type { ${fields} }
            def _f(a: Wide, b: Wide, ${facts}${more}) -> False => prove();
            /std/print("")
            "#,
            fields = fields(&|at| format!("f{at}: Nat")),
            facts = fields(&|at| format!("h{at}: Eq()(a.f{at}, b.f{at})")),
            more
        )
    };

    assert_eq!(
        typecheck_within(300_000, &program(", less: Holds(a.f1 < b.f1)")),
        Ok(())
    );
    let refusal = typecheck_within(300_000, &program(", less: Holds(a.f1 <= b.f1)"))
        .expect_err("the facts refute nothing");
    assert!(
        refusal.contains("the facts in scope do not refute each other")
            && !refusal.contains("ran out"),
        "{refusal}"
    );
}

/// A run is read to the end of what its pattern names, past as many elements as a statement is rewritten times, and so is a value of constructors as deep. The neighbour is refused, and so is a claim beside two calls that each hold the other, whose parts lead back to themselves.
#[test]
fn a_long_value_is_read_to_its_last_part() {
    let list = |claim: &str| {
        let (names, items) = (0..40)
            .map(|at| (format!("a{at}"), format!("g({at})")))
            .unzip::<_, _, Vec<_>, Vec<_>>();
        fill!(
            r#"
            use /std/{Nat, Bool, List, Eq, prove}
            def made(b: Bool, g: (Nat) -> Nat) -> List(Nat) => match b | true => [${items}] | false => [] end;
            def f(b: Bool, g: (Nat) -> Nat) -> Nat =>
                match made(b, g)
                | [${names}, .._] => match b | true => let _: ${claim} = prove(); 1 | false => 0 end
                | _ => 0
                end;
            /std/print("")
            "#,
            names = names.join(", "),
            items = items.join(", "),
            claim
        )
    };
    let nested = |claim: &str| {
        let around =
            |inner: &str| (0..40).fold(inner.to_string(), |held, _| format!("over({held})"));
        fill!(
            r#"
            use /std/{Nat, Bool, Eq, prove}
            induct Deep: Type | tip(n: Nat) | over(d: Deep) end
            use /Deep/{over, tip}
            def made(b: Bool, n: Nat) -> Deep => match b | true => ${value} | false => tip(0) end;
            def f(b: Bool, n: Nat) -> Nat =>
                match made(b, n)
                | ${pattern} => match b | true => let _: ${claim} = prove(); 1 | false => 0 end
                | _ => 0
                end;
            /std/print("")
            "#,
            value = around("tip(n)"),
            pattern = around("tip(w)"),
            claim
        )
    };
    for (program, claim) in [
        (list("Eq()(a39, g(39))"), "the last of the list"),
        (nested("Eq()(w, n)"), "the innermost of the constructors"),
    ] {
        assert_eq!(typecheck(&program), Ok(()), "{claim}");
    }

    let round = "
        use /std/{Nat, List, Eq, prove}
        def f(h: (Nat) -> List(Nat), k: (Nat) -> List(Nat), a: Eq()(h(0), [0, ..h(1)]), b: Eq()(h(1), [0, ..h(0)]), c: Eq()(k(0), [0, ..k(1)]), d: Eq()(k(1), [0, ..k(0)]), e: Eq()(h(0), k(0))) -> Eq()(h(0), []) => prove();
        /std/print(\"\")
    ";
    for (program, claim) in [
        (list("Eq()(a39, g(38))"), "the last of the list"),
        (
            nested("Eq()(w, n + 1)"),
            "the innermost of the constructors",
        ),
        (round.to_string(), "two calls that each hold the other"),
    ] {
        let refusal = error(&program);
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
            "{claim}: {refusal}"
        );
    }
}

/// A part is read beside one that is a type and one that is a proof, which state nothing a bound is proved from: with a variable left to solve, and where its name was itself taken apart since. The neighbour is refused.
#[test]
fn a_part_is_read_beside_a_type_and_beside_a_proof() {
    let program = |body: &str, bound: &str| {
        let body = body.replace("ASKED", &format!("let _: {bound} = prove(); 1"));
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            use /std/Bool/{Holds}
            induct Any: Type | none() | any(A: Type, x: A, k: Nat) end
            induct Small: Type | none() | small(n: Nat, below: Holds(n < 9)) end
            def hold(@A: Type, x: A, k: Nat) -> Any => Any/any(A, x, k);
            def make(n: Nat, below: Holds(n < 9)) -> Small => Small/small(n, below);
            def f(g: (Nat) -> Nat, n: Nat, below: Holds(n < 9), low: Holds(g(n) < 9)) -> Nat => ${body};
            /std/print("")
            "#,
            body
        )
    };

    for (body, holds, fails) in [
        (
            "match hold(n, n) | none() => 0 | any(_, _, k) => ASKED end",
            "Eq()(k, n)",
            "Eq()(k, n + 1)",
        ),
        (
            "match hold(n, g(n)) | none() => 0 | any(_, _, k) => match k | 0 => 0 | i + 1 => ASKED end end",
            "Eq()(g(n), i + 1)",
            "Eq()(g(n), i + 2)",
        ),
        (
            "match make(n, below) | none() => 0 | small(k, _) => ASKED end",
            "Eq()(k, n)",
            "Eq()(k, n + 1)",
        ),
        (
            "match make(g(n), low) | none() => 0 | small(k, _) => match k | 0 => 0 | i + 1 => ASKED end end",
            "Eq()(g(n), i + 1)",
            "Eq()(g(n), i + 2)",
        ),
    ] {
        assert_eq!(
            typecheck(&program(body, holds)),
            Ok(()),
            "`{body}`, `{holds}`"
        );
        let refusal = error(&program(body, fails));
        assert!(
            refusal.contains("undischarged bound"),
            "`{body}`, `{fails}`: {refusal}"
        );
    }
}

/// Parts whose type another part states are read together: no equation states one alone, and the match on the whole solves them all. An arm's equation and one held as a proof are read alike.
#[test]
fn parts_at_a_type_another_part_states_are_read_together() {
    let program = |declared: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            induct Any: Type | none() | any(A: Type, x: A, read: (A) -> Nat) end
            def hold(n: Nat, to: (Nat) -> Nat) -> Any => Any/any(Nat, n, to);
            ${declared}
            /std/print("")
            "#,
            declared
        )
    };

    for declared in [
        "def f(n: Nat, to: (Nat) -> Nat) -> Nat => match hold(n, to) | none() => 0 | any(A, x, read) => let _: Eq()(read(x), to(ASKED)) = prove(); 1 end;",
        "def f(n: Nat, to: (Nat) -> Nat, A: Type, x: A, read: (A) -> Nat, e: Eq()(Any/any(Nat, n, to), Any/any(A, x, read))) -> Eq()(read(x), to(ASKED)) => prove();",
    ] {
        let asked = |argument: &str| program(&declared.replace("ASKED", argument));
        assert_eq!(typecheck(&asked("n")), Ok(()), "`{declared}`");
        let refusal = error(&asked("n + 1"));
        assert!(
            refusal.contains("undischarged bound"),
            "`{declared}`: {refusal}"
        );
    }
}

/// What a match says of a part is read beside a guard too long to compute, which says nothing of the bound: the parts of the facts that are read are asked before that guard is read to its end, which would take all that asking again may spend. The neighbour is refused.
#[test]
fn a_part_is_read_beside_a_guard_too_long_to_compute() {
    let program = |bound: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, Eq, prove}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def long(n: Nat) -> Bool => match slow(100000000) | 0 => n < 5 | _ + 1 => false end;
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def again(n: Nat) -> Option(Nat) => Option/some(n);
            def f(n: Nat, m: Nat) -> Nat =>
                match long(m)
                | false => 0
                | true => match wrap(n)
                    | none() => 0
                    | some(w) => match again(n) | none() => 0 | some(u) => let _: ${bound} = prove(); 1 end
                    end
                end;
            /std/print("")
            "#,
            bound
        )
    };

    assert_eq!(typecheck_within(4_000_000, &program("Eq()(w, u)")), Ok(()));
    let refusal = typecheck_within(4_000_000, &program("Eq()(w, u + 1)"))
        .expect_err("the two are one, and not one apart");
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}

/// Each part of a value is read once, whatever the other parts say of what it holds: a match that names twelve cells of one value proves a bound over the last on what asking again may spend, where reading a cell's rest again for each cell put into it would double at every cell. One past what the cell is is refused as a bound, and not for its allowance.
#[test]
fn the_parts_of_a_deep_value_are_each_read_once() {
    let program = |cells: usize, over: usize| {
        let value = (0..cells)
            .rev()
            .fold("Cells/nil()".to_string(), |rest, at| {
                format!("Cells/cons(n + {at}, {rest})")
            });
        let pattern = (0..cells).rev().fold("nil()".to_string(), |rest, at| {
            format!("cons(a{at}, {rest})")
        });
        let last = cells - 1;
        let bound = format!("Eq()(a{last}, n + {})", last + over);
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            induct Cells: Type | nil() | cons(Nat, Cells) end
            def cells(n: Nat) -> Cells => ${value};
            def f(n: Nat) -> Nat =>
                match cells(n) | ${pattern} => let _: ${bound} = prove(); 1 | _ => 0 end;
            /std/print("")
            "#,
            value,
            pattern,
            bound
        )
    };

    for cells in [2, 6, 12] {
        typecheck(&program(cells, 0)).unwrap_or_else(|refusal| panic!("{cells}: {refusal}"));
    }
    let refusal = error(&program(12, 1));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains("that one ran out of its"),
        "{refusal}"
    );
}

/// The case a guard comes to is read off what it is and never off how it is spelled: through a local, a name for its type or for a value, a field, a record built in place, a function of the whole record or a tuple. The arm a value does take, under each, is refused.
#[test]
fn a_guard_that_comes_to_another_constructor_is_known_through_any_name_for_it() {
    for (binders, matched, guard) in [
        (
            "g: (Nat) -> Option(Nat), y: Nat",
            "match g(y)",
            "let o = next(g(y)); match o",
        ),
        (
            "g: (Nat) -> Maybe, y: Nat",
            "match g(y)",
            "match next(g(y))",
        ),
        (
            "g: (Nat) -> Option(Nat), y: Nat",
            "match g(y)",
            "match named(g(y))",
        ),
        ("p: Pair, y: Nat", "match p.one", "match next(p.one)"),
        ("p: Pair, y: Nat", "match p.one", "match whole(p)"),
        (
            "p: {Option(Nat), Nat}, y: Nat",
            "match p.0",
            "match next(p.0)",
        ),
        (
            "g: (Nat) -> Option(Nat), y: Nat",
            "let p = Pair { one = g(y), two = y }; match p.one",
            "match next(g(y))",
        ),
    ] {
        let program = |arms: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, Option}
                use /std/Bool/{Holds}
                struct Pair: pub Type { one: Option(Nat), two: Nat }
                def Maybe: Type = Option(Nat);
                def empty: Option(Nat) = Option/none();
                def told(b: Bool, @_: Holds(b)) -> Nat => 1;
                def next(o: Option(Nat)) -> Option(Nat) => match o | some(n) => Option/some(n + 1) | none() => Option/none() end;
                def named(o: Option(Nat)) -> Option(Nat) => match o | some(_) => o | none() => empty end;
                def whole(p: Pair) -> Option(Nat) => next(p.one);
                def f(${binders}) -> Nat => ${matched} | none() => 0 | some(_) => ${guard} ${arms} end end;
                /std/print("")
                "#,
                binders,
                matched,
                guard,
                arms
            )
        };

        assert_eq!(
            typecheck(&program("| none() => told(y < 4) | some(_) => 0")),
            Ok(()),
            "{guard}"
        );
        let refusal = error(&program("| none() => 0 | some(_) => told(y < 4)"));
        assert!(
            refusal.contains("undischarged bound"),
            "`{guard}`: {refusal}"
        );
    }
}

/// A contradiction is its arm's alone: the same bound beside the arm, before it or after it, and in the arm next to it is refused, though the one inside it is proved.
#[test]
fn a_contradiction_among_the_facts_of_an_arm_proves_nothing_outside_it() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def next(o: Option(Nat)) -> Option(Nat) => match o | some(n) => Option/some(n + 1) | none() => Option/none() end;
            def f(g: (Nat) -> Option(Nat), y: Nat) -> Nat => match g(y) | none() => 0 | some(_) => ${body} end;
            /std/print("")
            "#,
            body
        )
    };
    let dead = "match next(g(y)) | none() => told(y < 4) | some(_) => 0 end";

    assert_eq!(
        typecheck(&program(&format!("let a = {dead}; a + 1"))),
        Ok(())
    );
    for body in [
        format!("let a = {dead}; a + told(y < 4)"),
        format!("told(y < 4) + {dead}"),
        dead.replace("some(_) => 0", "some(_) => told(y < 4)"),
    ] {
        let refusal = error(&program(&body));
        assert!(
            refusal.contains("undischarged bound"),
            "`{body}`: {refusal}"
        );
    }
}

/// Two facts contradict one another only where they are of one term: a call at another argument, at a local that stands for another, or of another function under the same name proves nothing.
#[test]
fn facts_that_only_look_alike_do_not_contradict_one_another() {
    let program = |inner: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def next(o: Option(Nat)) -> Option(Nat) => match o | some(n) => Option/some(n + 1) | none() => Option/none() end;
            def f(g: (Nat) -> Option(Nat), h: (Nat) -> Option(Nat), y: Nat, z: Nat) -> Nat => match g(y) | none() => 0 | some(x) => ${inner} | none() => told(x < 4) | some(_) => 0 end end;
            /std/print("")
            "#,
            inner
        )
    };

    assert_eq!(typecheck(&program("match next(g(y))")), Ok(()));
    for inner in [
        "match next(g(z))",
        "let y = z; match next(g(y))",
        "let g = h; match next(g(y))",
    ] {
        let refusal = error(&program(inner));
        assert!(
            refusal.contains("undischarged bound"),
            "`{inner}`: {refusal}"
        );
    }
}

/// What was tried on the way to a bound's proof is held to nothing: matches around it on a function not shown to end, which the proof names nowhere, leave the bound proved, whether the facts are read as they stand or rewritten by one another.
#[test]
fn what_a_bound_was_asked_with_is_no_part_of_its_declaration() {
    let program = |inside: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def kind(n: Nat) -> Nat => match n | 0 => 7 | _ + 1 => 3 end;
            def spin(n: Nat) -> Option(Nat) => spin(n + 1);
            def f(g: (Nat) -> Option(Nat), h: (Nat) -> Bool, a: Nat, y: Nat) -> Nat => match spin(y) | none() => 0 | some(_) => match fits(spin(y)) | false => 0 | true => ${inside} end end;
            /std/print("")
            "#,
            inside
        )
    };

    for (arms, holds, fails) in [
        (
            "match g(y) | none() => 0 | some(x) => match fits(g(y)) | false => 0 | true => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "match kind(a) | 3 => match h(3) | true => ASKED | false => 0 end | _ => 0 end",
            "told(h(kind(a)))",
            "told(h(a))",
        ),
    ] {
        typecheck(&program(&arms.replace("ASKED", holds)))
            .unwrap_or_else(|refusal| panic!("`{holds}` in `{arms}`: {refusal}"));
        let refusal = error(&program(&arms.replace("ASKED", fails)));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains("terminate"),
            "`{fails}` in `{arms}`: {refusal}"
        );
    }
}

/// Whether a bound is proved says nothing of what its arm asked before it: under a guard over what a match inside it says more of, the bound is proved alone, before another bound and after it, and one past it is refused in each.
#[test]
fn a_bound_does_not_follow_what_its_arm_asked_before_it() {
    let program = |asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def half(o: Option(Nat)) -> Nat => match o | some(n) => n / 2 | none() => 0 end;
            def f(n: Nat, o: (Nat) -> Option(Nat)) -> Nat => match half(o(n)) < 4 | false => 0 | true => match o(n) | none() => 0 | some(x) => ${asked} end end;
            /std/print("")
            "#,
            asked
        )
    };

    for asked in [
        "told(half(o(n)) <= MOST)",
        "told(half(o(n)) <= MOST) + told(x <= x + n)",
        "told(x <= x + n) + told(half(o(n)) <= MOST)",
    ] {
        typecheck(&program(&asked.replace("MOST", "3")))
            .unwrap_or_else(|refusal| panic!("`{asked}`: {refusal}"));
        let refusal = error(&program(&asked.replace("MOST", "2")));
        assert!(
            refusal.contains("undischarged bound"),
            "`{asked}`: {refusal}"
        );
    }
}

/// A bound is proved from a guard whose operand a match inside it, or around it, says more of, whatever the operand is: a variable, a field, a length, a call, or a part of a sum. One short of the bound is refused as a bound, and neither is a refusal of the certifier's.
#[test]
fn a_guard_is_read_through_a_match_that_says_more_of_it() {
    for (declared, called, prints, held, short) in [
        (
            "def f(n: Nat) -> Nat =>\n    match n < 3 | true => match n | 0 => 1 | _ + 1 => told(n < 4) end | false => 0 end;",
            "f(2)",
            "1",
            "n < 4",
            "n < 2",
        ),
        (
            "def f(r: Cell) -> Nat =>\n    match r.at < 3 | true => match r.at | 0 => 1 | _ + 1 => told(r.at < 4) end | false => 0 end;",
            "f(Cell { at = 2, tag = 0 })",
            "1",
            "r.at < 4",
            "r.at < 2",
        ),
        (
            "def lower(n: Nat) -> Nat => n;\ndef need(n: Nat, @ok: Holds(n < 10)) -> Nat => n;\ndef f(n: Nat) -> Nat =>\n    match | lower(n) < 10 => match lower(n) | 0 => 0 | _ + 1 => need(n) end | _ => 0 end;",
            "f(5)",
            "5",
            "need(n) end",
            "need(n + 1) end",
        ),
        (
            "def f(r: Low) -> Nat =>\n    match r.at | 0 => 0 | _ + 1 => match r.at < 4 | true => 1 | false => match prove(@False) end end end;",
            "f(Low { at = 2 })",
            "1",
            "r.at < 4",
            "r.at < 2",
        ),
        (
            "def f(xs: List(Nat)) -> Nat =>\n    match List/length(xs) < 10 | true => match List/length(xs) | 0 => 0 | w + 1 => told(w <= 8) end | false => 0 end;",
            "f([4, 5])",
            "1",
            "w <= 8",
            "w <= 7",
        ),
        // A check of the whole list: its length stands in what the check computes to and not in the call.
        (
            "def small(xs: List(Nat)) -> Bool => List/length(xs) < 10;\ndef f(xs: List(Nat)) -> Nat =>\n    match small(xs) | true => match List/length(xs) | 0 => 0 | w + 1 => told(w <= 8) end | false => 0 end;",
            "f([4, 5])",
            "1",
            "w <= 8",
            "w <= 7",
        ),
        (
            "def size(@A: Type, xs: List(A)) -> Nat => match xs | [] => 0 | [_, ..t] => size(t) + 1 end;\ndef f(xs: List(Nat)) -> Nat =>\n    match size(xs) < 10 | true => match size(xs) | 0 => 0 | w + 1 => told(w <= 8) end | false => 0 end;",
            "f([4, 5])",
            "1",
            "w <= 8",
            "w <= 7",
        ),
        (
            "def f(g: (Nat) -> Nat, x: Nat) -> Nat =>\n    match g(x) < 10 | true => match g(x) | 0 => 0 | w + 1 => told(w <= 8) end | false => 0 end;",
            "f((n) => n, 4)",
            "1",
            "w <= 8",
            "w <= 7",
        ),
        (
            "def f(g: (Nat) -> Nat, x: Nat, y: Nat) -> Nat =>\n    match g(x) + g(y) < 10\n    | true => match g(x) | 0 => 0 | a + 1 => match g(y) | 0 => 0 | b + 1 => told(a + b <= 7) end end\n    | false => 0\n    end;",
            "f((n) => n, 4, 5)",
            "1",
            "a + b <= 7",
            "a + b <= 6",
        ),
        (
            "struct Kept: pub Type { bytes: Bytes }\ndef f(h: Kept, n: Nat) -> Nat =>\n    match h.bytes | 0x[] => 0 | 0x[_, .._] => match n < Bytes/length(h.bytes) | true => told(n + 1 <= Bytes/length(h.bytes)) | false => 0 end end;",
            "f(Kept { bytes = 0x[0x01, 0x02] }, 1)",
            "1",
            "told(n + 1 <=",
            "told(n + 2 <=",
        ),
        (
            "def f(xs: List(Nat), r: Cell, @ok: Holds(r.at < List/length(xs))) -> Nat =>\n    match List/get(xs, r.at) < 9 | true => match r.at | 0 => 0 | k + 1 => told(k < List/length(xs)) end | false => 0 end;",
            "f([4, 5, 6], Cell { at = 2, tag = 0 })",
            "1",
            "told(k < List/length(xs))",
            "told(k + 2 < List/length(xs))",
        ),
        // Beside a hypothesis that spells the guard's `x` another way: where the guard is a bound as it stands, and where it is one only past the match, alone and in a conjunction.
        (
            "def lower(n: Nat) -> Nat => n;\ndef next(n: Nat) -> Nat => n + 1;\ndef f(g: (Nat) -> Nat, x: Nat, m: Nat, @low: Holds(lower(x) < 50)) -> Nat =>\n    match next(g(x)) + m < 10 | true => match next(g(x)) | 0 => 0 | _ + 1 => told(m < 9) end | false => 0 end;",
            "f((n) => n, 4, 2)",
            "1",
            "told(m < 9)",
            "told(m < 8)",
        ),
        (
            "def lower(n: Nat) -> Nat => n;\ndef f(g: (Nat) -> Nat, h: (Nat) -> Nat, x: Nat, @low: Holds(lower(x) < 50)) -> Nat =>\n    match g(x) + h(x) < 10 | true => match g(x) | 0 => 0 | w + 1 => told(w + h(x) <= 8) end | false => 0 end;",
            "f((n) => n, (n) => n, 4)",
            "1",
            "w + h(x) <= 8",
            "w + h(x) <= 7",
        ),
        (
            "def lower(n: Nat) -> Nat => n;\ndef f(g: (Nat) -> Nat, h: (Nat) -> Nat, x: Nat, m: Nat, @low: Holds(lower(x) < 50)) -> Nat =>\n    match g(x) + h(x) < 10 && m < 3 | true => match g(x) | 0 => 0 | w + 1 => told(w + h(x) <= 8) end | false => 0 end;",
            "f((n) => n, (n) => n, 4, 2)",
            "1",
            "w + h(x) <= 8",
            "w + h(x) <= 7",
        ),
        // Where what is matched is a function not shown to end.
        (
            "def spin(n: Nat) -> Nat => match n < 5 | true => 0 | false => spin(n + 1) end;\ndef f(p: {Nat, Nat}, y: Nat, k: Nat, q: ({}) -> /std/Eq()(p.0, spin(k))) -> Nat =>\n    match p.0 + y < 10 | true => match q(()) | refl() => told(y < 11) end | false => 0 end;",
            "0",
            "0",
            "told(y < 11)",
            "told(y < 9)",
        ),
        (
            "def f(n: Nat, y: Nat) -> Nat =>\n    match Nat/sqrt(n) + y / 2 < 10 | true => match Nat/sqrt(n) | 0 => 0 | k + 1 => told(k < 9) end | false => 0 end;",
            "f(16, 4)",
            "1",
            "told(k < 9)",
            "told(k < 8)",
        ),
        // Under a guard that bounds what the matched term is over, alone and where the arm asks something else after it.
        (
            "def f(n: Nat) -> Nat =>\n    match n < 50 | true => match n / 2 < 10 | true => match n / 2 | 0 => 0 | k + 1 => told(k < 9) end | false => 100 end | false => 200 end;",
            "f(15) + f(40)",
            "101",
            "told(k < 9)",
            "told(k < 8)",
        ),
        (
            "def f(n: Nat) -> Nat =>\n    match n < 50 | true => match n / 2 < 10 | true => match n / 2 | 0 => 0 | k + 1 => told(k < 9) + told(n <= 49) - 1 end | false => 100 end | false => 200 end;",
            "f(15) + f(40)",
            "101",
            "told(k < 9)",
            "told(k < 8)",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Bool, List, Bytes, prove}
            use /std/Bool/{False, Holds}

            struct Cell: pub Type { at: Nat, tag: Nat }
            struct Low: pub Type { at: Nat, @low: Holds(at < 3) }
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            ${declared}

            /std/print(Nat/to_str(${called}))
            "#,
            declared,
            called
        );
        assert_eq!(source.matches(held).count(), 1, "{held}");

        assert_eq!(String::from_utf8_lossy(&run(&source)), prints, "{declared}");
        let refused = error(&source.replace(held, short));
        assert!(
            refused.contains("undischarged bound")
                && !refused.contains("did not check")
                && !refused.contains("certifier refusal"),
            "{refused}"
        );
    }
}

/// A bound a hypothesis proves by itself is proved by it past a match that says more of a guard, though the search would take the guard, which is the stronger of the two. One neither proves is refused as a bound.
#[test]
fn a_bound_a_hypothesis_proves_alone_rests_on_no_guard() {
    let program = |most: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(h: (Nat) -> Nat, n: Nat, @_: Holds(h(n) <= 20)) -> Nat =>
                match h(n) < 10 | false => 0 | true => match h(n) | 0 => 0 | w + 1 => told(h(n) <= ${most}) end end;
            /std/print("")
            "#,
            most
        )
    };

    for most in ["25", "20", "9"] {
        assert_eq!(typecheck(&program(most)), Ok(()), "{most}");
    }
    let refusal = error(&program("8"));
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}

/// A bound is proved from its arms' facts wherever it stands: in a function that calls itself, in one of two that call each other, and beside a local whose type a later line says, the bound the search proves as it stands and the one it refuses alike. One short of it is refused as a bound.
#[test]
fn a_bound_is_proved_from_its_arms_whatever_its_scope_waits_on() {
    let scopes = [
        (
            "def f(h: (Nat) -> Nat, g: (Nat) -> Option(Nat), n: Nat, xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..t] => ARMS end;",
            "f(h, g, n, t)",
            "2",
        ),
        (
            "def f(h: (Nat) -> Nat, g: (Nat) -> Option(Nat), n: Nat, xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..t] => ARMS end;\ndef other(h: (Nat) -> Nat, g: (Nat) -> Option(Nat), n: Nat, xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..t] => f(h, g, n, t) end;",
            "other(h, g, n, t)",
            "1",
        ),
        (
            "def f(h: (Nat) -> Nat, g: (Nat) -> Option(Nat), n: Nat, xs: List(Nat)) -> Nat => let waits = Option/none(); ARMS;",
            "match waits | none() => 0 | some(k) => k + 1 end",
            "1",
        ),
    ];
    let asked = [
        (
            "match h(n) < 10 | false => 0 | true => match h(n) | 0 => 0 | w + 1 => told(MOST) + MORE end end",
            "w <= 8",
            "w <= 7",
        ),
        (
            "match n / 2 | 0 => 0 | w + 1 => match n / 2 < 10 | false => 0 | true => told(MOST) + MORE end end",
            "w <= 8",
            "w <= 7",
        ),
        (
            "match fits(g(n)) | false => 0 | true => match g(n) | none() => 0 | some(x) => told(MOST) + MORE end end",
            "x < 5",
            "x < 4",
        ),
        (
            "match g(n) | none() => 0 | some(x) => match fits(g(n)) | false => 0 | true => told(MOST) + MORE end end",
            "x < 5",
            "x < 4",
        ),
    ];

    for (scope, more, prints) in scopes {
        for (arms, holds, fails) in asked {
            let program = |most: &str| {
                let declared = scope
                    .replace("ARMS", arms)
                    .replace("MORE", more)
                    .replace("MOST", most);

                fill!(
                    r#"
                    use /std/{Nat, Bool, List, Option}
                    use /std/Bool/{Holds}
                    def told(b: Bool, @_: Holds(b)) -> Nat => 1;
                    def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
                    ${declared}
                    /std/print(Nat/to_str(f((n) => n, (n) => Option/some(n), 4, [1, 2])))
                    "#,
                    declared
                )
            };

            assert_eq!(
                String::from_utf8_lossy(&run(&program(holds))),
                prints,
                "{arms} in {scope}"
            );
            let refusal = error(&program(fails));
            assert!(
                refusal.contains("undischarged bound") && !refusal.contains("certifier refusal"),
                "{arms} in {scope}: {refusal}"
            );
        }
    }
}

/// An arm is left out of a function that calls itself where the facts of the arms around it rule its case out, as it is of any other.
#[test]
fn an_arm_its_facts_rule_out_is_left_out_of_a_recursion() {
    let program = |arms: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Option}
            def wrap(n: Nat) -> Option(Nat) => Option/some(n);
            def half(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def f(g: (Nat) -> Option(Nat), n: Nat, xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..t] => ${arms} end;
            /std/print(Nat/to_str(f((n) => Option/some(n), 4, [1, 2])))
            "#,
            arms
        )
    };

    for (arms, prints) in [
        ("match wrap(half(n)) | some(y) => y + f(g, n, t) end", "6"),
        (
            "match fits(g(n)) | false => 0 | true => match g(n) | some(x) => x + f(g, n, t) end end",
            "8",
        ),
    ] {
        assert_eq!(
            String::from_utf8_lossy(&run(&program(arms))),
            prints,
            "{arms}"
        );
    }
    let refusal = error(&program("match g(n) | some(x) => x + f(g, n, t) end"));
    assert!(refusal.contains("missing arm"), "{refusal}");
}

/// A bound that reduction decides through a guard over what other matches say more of is proved alone, before another bound and after it, as one the search proves is.
#[test]
fn a_bound_reduction_decides_does_not_follow_what_its_arm_asked_before_it() {
    let program = |asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(n: Nat, h: (Nat) -> Nat) -> Nat => match h(n) + 1 | 0 => 0 | w + 1 => match h(n) + 1 <= 6 | false => 0 | true => match n | 0 => 0 | k + 1 => match h(n) + 1 < k + 1 | false => 0 | true => ${asked} end end end end;
            /std/print("")
            "#,
            asked
        )
    };

    for asked in [
        "told(w < MOST)",
        "told(w < MOST) + told(k <= k + n)",
        "told(k <= k + n) + told(w < MOST)",
    ] {
        typecheck(&program(&asked.replace("MOST", "6")))
            .unwrap_or_else(|refusal| panic!("`{asked}`: {refusal}"));
        let refusal = error(&program(&asked.replace("MOST", "5")));
        assert!(
            refusal.contains("undischarged bound"),
            "`{asked}`: {refusal}"
        );
    }
}

/// A bound refused while a line further down has yet to say what a local is of is asked again once that is known, and proved as it is where nothing waits: from a guard over what a match inside it says more of, and from a check of the value a match gave.
#[test]
fn a_bound_refused_while_a_local_waits_is_proved_once_the_local_is_known() {
    let program = |arms: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def fits(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
            def f(g: (Nat) -> Option(Nat), h: (Nat) -> Nat, y: Nat) -> Nat => let waits = Option/none(); ${arms};
            /std/print("")
            "#,
            arms
        )
    };
    let used = "match waits | none() => 0 | some(n) => n + 1 end";

    for (arms, holds, fails) in [
        (
            "match g(y) | none() => 0 | some(x) => match fits(g(y)) | false => 0 | true => ASKED end end",
            "told(x < 5)",
            "told(x < 4)",
        ),
        (
            "match h(0) < 10 | false => 0 | true => match h(0) | 0 => 0 | w + 1 => ASKED end end",
            "told(w <= 8)",
            "told(w <= 7)",
        ),
    ] {
        typecheck(&program(
            &arms.replace("ASKED", &format!("{holds} + {used}")),
        ))
        .unwrap_or_else(|refusal| panic!("`{holds}` in `{arms}`: {refusal}"));
        let refusal = error(&program(
            &arms.replace("ASKED", &format!("{fails} + {used}")),
        ));
        assert!(
            refusal.contains("undischarged bound"),
            "`{fails}` in `{arms}`: {refusal}"
        );
    }
}

/// A guard one condition of which holds a proof that rests on another, `10 / x > 1` where `x != 0`, gives its arm each of them: the earlier, by which the arm divides again, and the later, handed to a function that asks for it. So it does as a match whichever way about, as one of two things that fails, as a chain of guards, three deep on either side, behind a definition, and over a list. So does a match whose condition fails, `y > 3` where `x == 0` does not hold, each half of which stands by itself. A bound one step past what the later says is refused as a bound, and never as a proof the compiler got wrong.
#[test]
fn a_guard_gives_its_arm_a_condition_that_rests_on_another() {
    let program = |guard: &str, taken: &str, asked: &str| {
        let other = match taken {
            "true" => "false",
            _ => "true",
        };

        fill!(
            r#"
            use /std/{Nat, Bool, List}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def divides(x: Nat) -> Bool => match x != 0 | true => 10 / x > 1 | false => false end;
            def f(x: Nat, y: Nat, xs: List(Nat), i: Nat) -> Nat =>
                match ${guard} | ${taken} => ${asked} | ${other} => 0 end;
            /std/print("")
            "#,
            guard,
            taken,
            asked,
            other
        )
    };

    let divided = ["20 / x", "told(10 / x > 1)"];
    let both = ["20 / x + 20 / y", "told(10 / x + 10 / y > 1)"];
    for (guard, taken, holds, fails) in [
        (
            "match x != 0 | true => 10 / x > 1 | false => false end",
            "true",
            divided,
            "told(10 / x > 2)",
        ),
        (
            "match x == 0 | true => false | false => 10 / x > 1 end",
            "true",
            divided,
            "told(10 / x > 2)",
        ),
        (
            "match x == 0 | true => true | false => 10 / x <= 1 end",
            "false",
            divided,
            "told(10 / x > 2)",
        ),
        (
            "match | x != 0, 10 / x > 1 => true | _ => false end",
            "true",
            divided,
            "told(10 / x > 2)",
        ),
        (
            "match x == 0 | true => false | false => y > 3 end",
            "true",
            ["told(y > 3)", "told(x != 0)"],
            "told(y > 4)",
        ),
        (
            "match | x != 0, y != 0, 10 / x + 10 / y > 1 => true | _ => false end",
            "true",
            both,
            "told(10 / x + 10 / y > 2)",
        ),
        ("divides(x)", "true", divided, "told(10 / x > 2)"),
        (
            "match (match x != 0 | true => y != 0 | false => false end) | true => 10 / x + 10 / y > 1 | false => false end",
            "true",
            both,
            "told(10 / x + 10 / y > 2)",
        ),
        (
            "match x != 0 | true => match y != 0 | true => 10 / x + 10 / y > 1 | false => false end | false => false end",
            "true",
            both,
            "told(10 / x + 10 / y > 2)",
        ),
        (
            "match i < List/length(xs) | true => List/get(xs, i) == 3 | false => false end",
            "true",
            ["List/get(xs, i)", "told(List/get(xs, i) == 3)"],
            "told(List/get(xs, i) == 4)",
        ),
    ] {
        for asked in holds {
            typecheck(&program(guard, taken, asked))
                .unwrap_or_else(|refusal| panic!("`{asked}` under `{guard}`: {refusal}"));
        }
        let refusal = error(&program(guard, taken, fails));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains("a bug of the compiler's"),
            "`{fails}` under `{guard}`: {refusal}"
        );
    }
}

/// A bound refused under a guard whose second condition needs its first is told with values the guard holds at, as under the two written as two guards: the search that reads the guard whole reads nothing of it, and what it finds is not told in the place of what the one over its conditions does. One of its conditions that nothing reads leaves the guard told as not read.
#[test]
fn a_bound_refused_under_a_condition_that_rests_on_another_fails_where_both_hold() {
    let program = |under: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List}
            def at(xs: List(Nat), i: Nat, odd: (Nat) -> Bool) -> Nat => ${under};
            /std/print("")
            "#,
            under
        )
    };

    for (under, unread) in [
        (
            "match i < List/length(xs) && List/get(xs, i) == 3 | true => List/get(xs, i + 1) | false => 0 end",
            false,
        ),
        (
            "match i < List/length(xs) | true => match List/get(xs, i) == 3 | true => List/get(xs, i + 1) | false => 0 end | false => 0 end",
            false,
        ),
        (
            "match i < List/length(xs) && odd(List/get(xs, i)) | true => List/get(xs, i + 1) | false => 0 end",
            true,
        ),
    ] {
        let refused = typecheck(&program(under)).expect_err("nothing says that there is a next");
        assert!(
            refused.contains("nothing discharged `Bool/Holds(i + 1 < List/length(xs))`")
                && refused.contains("`i = 0`")
                && refused.contains("`List/length(xs) = 1`"),
            "{under}: {refused}"
        );
        assert_eq!(
            refused.contains("not read: a guard, `i < List/length(xs) && odd("),
            unread,
            "{under}: {refused}"
        );
        assert_eq!(refused.contains("not read"), unread, "{under}: {refused}");
    }
}

/// No value is told where the search over a guard's conditions could not say that a program takes it: of a list an arm says holds one value at least, read there as a list of its own, and beside a call too long for it. The same guard written as two is told with the length the arm leaves, and the same call made short with the value it leaves.
#[test]
fn a_bound_refused_under_a_condition_names_no_value_the_scope_rules_out() {
    let named = |refused: &str| refused.contains("fails at") || refused.contains("failing at");
    let opened = |under: &str| {
        typecheck(&fill!(
            r#"
            use /std/{Nat, Bool, List}
            def at(rows: (Nat) -> List(Nat), i: Nat, j: Nat) -> Nat =>
                match rows(i)
                | [] => 0
                | [_, ..rest] => ${under}
                end;
            /std/print("")
            "#,
            under
        ))
        .expect_err("nothing says that there is one more")
    };
    let joined = opened(
        "match j < List/length(rest) && List/get(rest, j) == 3 | true => List/get(rows(i), j + 2) | false => 0 end",
    );
    assert!(
        joined.contains("undischarged bound") && !named(&joined),
        "{joined}"
    );
    let apart = opened(
        "match j < List/length(rest) | true => match List/get(rest, j) == 3 | true => List/get(rows(i), j + 2) | false => 0 end | false => 0 end",
    );
    assert!(
        named(&apart)
            && apart.contains("`List/length(rest) = 1`")
            && !apart.contains("`List/length(rows(i)) ="),
        "{apart}"
    );

    let called = |rounds: &str| {
        let program = fill!(
            r#"
            use /std/{Nat, Bool, List}
            def all(n: Nat, b: Bool) -> Bool => match n | 0 => true | k + 1 => b && all(k, b) end;
            def at(xs: List(Nat), i: Nat, p: Bool) -> Nat =>
                match i < List/length(xs) && List/get(xs, i) == 3 && all(${rounds}, p)
                | true => List/get(xs, i + 1)
                | false => 0
                end;
            /std/print("")
            "#,
            rounds
        );
        typecheck_within(2_000_000, &program).expect_err("nothing says that there is a next")
    };
    let long = called("100000");
    assert!(
        long.contains("undischarged bound")
            && !named(&long)
            && (long.contains("too long to compute") || long.contains("ran out of its")),
        "{long}"
    );
    let short = called("1");
    assert!(
        named(&short) && short.contains("`List/length(xs) = 1`"),
        "{short}"
    );
}

/// No value is told beside a guard whose conditions no search was told: over a call of the recursion being checked, which no function of the facts names, a second condition that needs the first leaves the guard unread, and a value found without it, `x = 0`, is one it rules out. The bound follows over a function in the place of that call, whose guard is told a condition at a time. A guard over the call that nothing reads, but joins no condition to one it needs, leaves the values named.
#[test]
fn a_bound_refused_beside_a_guard_told_to_no_search_names_no_value() {
    let named = |refused: &str| refused.contains("fails at") || refused.contains("failing at");
    let program = |declared: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, prove}
            use /std/Bool/{Holds}
            ${declared}
            /std/print("")
            "#,
            declared
        )
    };

    let recursive = typecheck(&program(
        "def f(n: Nat, x: Nat) -> Nat => match n | 0 => 1 | m + 1 => match x != 0 && f(m, x) < 5 && 10 / x < 4 | true => let _: Holds(f(m, x) + 10 / x <= 7) = prove(); 1 | false => 0 end end;",
    ))
    .expect_err("the facts are over a call of the function itself");
    assert!(
        recursive.contains("undischarged bound")
            && recursive.contains("not read: a guard")
            && !named(&recursive),
        "{recursive}"
    );

    typecheck(&program(
        "def f(g: (Nat) -> Nat, x: Nat) -> Nat => match x != 0 && g(x) < 5 && 10 / x < 4 | true => let _: Holds(g(x) + 10 / x <= 7) = prove(); 1 | false => 0 end;",
    ))
    .unwrap_or_else(|refused| panic!("{refused}"));

    let joins_nothing = typecheck(&program(
        "def f(n: Nat, odd: (Nat) -> Bool) -> Nat => match n | 0 => 1 | m + 1 => match f(m, odd) < 5 && odd(m) | true => let _: Holds(f(m, odd) <= 3) = prove(); 1 | false => 0 end end;",
    ))
    .expect_err("the call may be four");
    assert!(
        joins_nothing.contains("not read") && named(&joins_nothing),
        "{joins_nothing}"
    );
}

/// A hypothesis a function takes gives its body each condition as a guard gives its arm, with no arm around: what `x != 0 && 10 / x > 1` asks of a caller is what the body divides by.
#[test]
fn a_hypothesis_gives_a_condition_that_rests_on_another_with_no_arm_around() {
    let program = |asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def f(x: Nat, h: Holds(match x != 0 | true => 10 / x > 1 | false => false end)) -> Nat => ${asked};
            /std/print("")
            "#,
            asked
        )
    };

    for asked in ["20 / x", "told(10 / x > 1)"] {
        typecheck(&program(asked)).unwrap_or_else(|refusal| panic!("`{asked}`: {refusal}"));
    }
    let refusal = error(&program("told(10 / x > 2)"));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains("a bug of the compiler's"),
        "{refusal}"
    );
}

/// A proof field gives each of its conditions as a hypothesis does, one that needs the condition before it as well: of a parameter, of a value an arm binds and of one a `let` names, and for a bound the search reads nothing of. A bound that no condition says is refused, and the field is then not said to be unread.
#[test]
fn a_proof_field_gives_a_condition_that_rests_on_another() {
    let program = |declared: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Option}
            use /std/Bool/{Holds}
            struct Slot: pub Type { xs: List(Nat), i: Nat, @ok: Holds(i < List/length(xs) && List/get(xs, i) != 0) }
            struct Kept(p: (Nat) -> Bool): pub Type { xs: List(Nat), i: Nat, @ok: Holds(i < List/length(xs) && p(List/get(xs, i))) }
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            ${declared}
            /std/print("")
            "#,
            declared
        )
    };

    for declared in [
        "def f(s: Slot) -> Nat => 10 / List/get(s.xs, s.i);",
        "def f(o: Option(Slot)) -> Nat => match o | none() => 0 | some(s) => 10 / List/get(s.xs, s.i) end;",
        "def f(made: (Nat) -> Slot) -> Nat => let s = made(0); 10 / List/get(s.xs, s.i);",
        "def f(p: (Nat) -> Bool, s: Kept(p)) -> Nat => told(p(List/get(s.xs, s.i)));",
    ] {
        typecheck(&program(declared)).unwrap_or_else(|refusal| panic!("`{declared}`: {refusal}"));
    }
    let refusal = error(&program(
        "def f(s: Slot) -> Nat => told(List/get(s.xs, s.i) != 1);",
    ));
    assert!(
        refusal.contains("undischarged bound")
            && !refusal.contains("not read")
            && !refusal.contains("a bug of the compiler's"),
        "{refusal}"
    );
}

/// A condition that computes to what it came out as, by itself or once those before it hold, is passed by, and each condition after it is told as if it were not there: a constant of the program's, one negated, and a disjunction a side of which holds already, written as `&&` and as matches, in a hypothesis and in a guard, for a bound and for a match inside one. One that computes to the other value leaves a fact no value holds at, from which every bound follows.
#[test]
fn a_condition_that_those_before_it_decide_is_passed_by() {
    let program = |fact: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, prove}
            use /std/Bool/{Holds}
            def strict: Bool = true;
            def loose: Bool = false;
            def f(x: Nat, y: Nat, b: Bool, h: Holds(${fact})) -> Holds(${asked}) => prove();
            /std/print("")
            "#,
            fact,
            asked
        )
    };
    for fact in [
        "x != 0 && strict && y + 10 / x <= 3",
        "x != 0 && Bool/not(loose) && y + 10 / x <= 3",
        "strict && x != 0 && strict && y + 10 / x <= 3",
        "x != 0 && b && (b || x == 1) && y + 10 / x <= 3",
        "match x != 0 | true => match strict | true => y + 10 / x <= 3 | false => false end | false => false end",
        "match x != 0 | true => match b | true => match b || x == 1 | true => y + 10 / x <= 3 | false => false end | false => false end | false => false end",
    ] {
        typecheck(&program(fact, "y <= 3")).unwrap_or_else(|refusal| panic!("`{fact}`: {refusal}"));
        let refusal = error(&program(fact, "y <= 2"));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains("a bug of the compiler's"),
            "`{fact}`: {refusal}"
        );
    }
    typecheck(&program("x != 0 && loose && y + 10 / x <= 3", "y <= 0"))
        .unwrap_or_else(|refusal| panic!("a fact no value holds at: {refusal}"));

    let guarded = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            def strict: Bool = true;
            def f(x: Nat) -> Nat => match x != 0 && strict && 10 / x > 1 | true => ${body} | false => 0 end;
            /std/print("")
            "#,
            body
        )
    };
    typecheck(&guarded("20 / (10 / x)"))
        .unwrap_or_else(|refusal| panic!("a constant within a guard: {refusal}"));
    let refusal = error(&guarded("20 / (10 / x - 2)"));
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}

/// A read at an index another read answers holds a proof about the first, which rests on a condition of its own: each is told past the conditions it rests on, the inner one first, so a condition over such a read states something by itself, as `&&` and as matches, in a hypothesis and as a half of a guard.
#[test]
fn a_condition_over_a_read_at_an_index_read_is_told() {
    let program = |fact: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, prove}
            use /std/Bool/{Holds}
            def f(xs: List(Nat), ys: List(Nat), i: Nat, y: Nat, h: Holds(${fact})) -> Holds(${asked}) => prove();
            /std/print("")
            "#,
            fact,
            asked
        )
    };
    for fact in [
        "i < List/length(ys) && List/get(ys, i) < List/length(xs) && y + List/get(xs, List/get(ys, i)) <= 3",
        "match i < List/length(ys) | true => match List/get(ys, i) < List/length(xs) | true => y + List/get(xs, List/get(ys, i)) <= 3 | false => false end | false => false end",
    ] {
        typecheck(&program(fact, "y <= 3")).unwrap_or_else(|refusal| panic!("`{fact}`: {refusal}"));
        let refusal = error(&program(fact, "y <= 2"));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains("a bug of the compiler's"),
            "`{fact}`: {refusal}"
        );
    }
}

/// What stands after `&&` or `||` is proved from the scope ahead of the condition before it, so that it states something by itself where the scope says what it needs: a bound that joins the two is proved a half at a time, and a fact that does is read as its halves, each a fact the search multiplies by another. A half that does not hold is refused, and so is a bound where the scope says too little.
#[test]
fn a_condition_rests_on_its_scope_ahead_of_the_condition_before_it() {
    let program = |binders: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, prove}
            use /std/Bool/{Holds}
            def row(${binders}) -> Holds(${asked}) => prove();
            /std/print("")
            "#,
            binders,
            asked
        )
    };
    let inside = "xs: List(Nat), i: Nat, g: Holds(i < List/length(xs))";
    let short = "xs: List(Nat), i: Nat, j: Nat, p: Holds(10 <= List/length(xs)), q: Holds(i < 5), r: Holds(j < 5)";
    let divided = "d: Nat, g: Holds(d != 0)";
    let read = fill!(
        "${inside}, h: Holds(i < List/length(xs) && List/get(xs, i) <= 3)",
        inside
    );
    let quotient = fill!("${divided}, h: Holds(d == 0 || 10 / d <= 3)", divided);
    // Of two facts a product is asked, which it is not where a bound is asked again, its facts told a condition at a time.
    let weighed = fill!("${read}, j: Nat, k: Holds(j <= 5)", read);
    let unweighed = "xs: List(Nat), i: Nat, h: Holds(i < List/length(xs) && List/get(xs, i) <= 3), j: Nat, k: Holds(j <= 5)";

    for (binders, asked) in [
        (
            inside,
            "i < List/length(xs) && List/get(xs, i) <= List/get(xs, i)",
        ),
        (divided, "d == 0 || 10 / d <= 10 / d"),
        (
            short,
            "i < 5 && j < 5 && List/get(xs, i + j) <= List/get(xs, i + j)",
        ),
        (read.as_str(), "List/get(xs, i) <= 4"),
        (quotient.as_str(), "10 / d <= 3"),
        (weighed.as_str(), "List/get(xs, i) * j <= 15"),
    ] {
        typecheck(&program(binders, asked))
            .unwrap_or_else(|refusal| panic!("`{asked}` from `{binders}`: {refusal}"));
    }

    for (binders, asked, told) in [
        (
            inside,
            "i < List/length(xs) && List/get(xs, i) < List/get(xs, i)",
            "its conjunct `List/get(xs, i) < List/get(xs, i)` is not proved",
        ),
        (
            short,
            "i < 5 && j < 5 && List/get(xs, i + j) < List/get(xs, i + j)",
            "its conjunct `List/get(xs, i + j) < List/get(xs, i + j)` is not proved",
        ),
        (
            "xs: List(Nat), i: Nat, g: Holds(i <= List/length(xs))",
            "i < List/length(xs) && List/get(xs, i) <= List/get(xs, i)",
            "undischarged bound",
        ),
        (read.as_str(), "List/get(xs, i) <= 2", "undischarged bound"),
        (quotient.as_str(), "10 / d <= 2", "undischarged bound"),
        (unweighed, "List/get(xs, i) * j <= 15", "undischarged bound"),
    ] {
        let refused = error(&program(binders, asked));
        assert!(
            refused.contains(told) && !refused.contains("a bug of the compiler's"),
            "`{asked}` from `{binders}`: {refused}"
        );
    }
}

/// A check a program names, whose second condition needs its first, is proved by its halves: the first from the scope, and the second where the first holds, however many conditions lean so. A half that does not follow refuses the whole in its own name.
#[test]
fn a_named_check_whose_second_condition_needs_its_first_is_proved_by_its_halves() {
    let program = |check: &str, binders: &str| {
        fill!(
            r#"${HEADER}
            def ok(xs: List(Nat), i: Nat) -> Bool => ${check};
            def row(xs: List(Nat), i: Nat, ${binders}) -> Holds(ok(xs, i)) => prove();
            Io/pure(())"#,
            HEADER,
            check,
            binders,
        )
    };
    let nought = "i < List/length(xs) && List/get(xs, i) == 0";
    let written = "match i < List/length(xs) | true => List/get(xs, i) == 0 | false => false end";
    let followed = "i < List/length(xs) && List/get(xs, i) < List/length(xs) && List/get(xs, List/get(xs, i)) <= 3";
    let within = "g: Holds(i < List/length(xs))";
    let both = "g: Holds(i < List/length(xs)), h: Holds(List/get(xs, i) == 0)";
    let further = "g: Holds(i + 1 < List/length(xs)), h: Holds(List/get(xs, i) == 0)";
    let each = "g: Holds(i < List/length(xs)), h: Holds(List/get(xs, i) < List/length(xs)), k: Holds(List/get(xs, List/get(xs, i)) <= 3)";
    let loose = "g: Holds(i < List/length(xs)), h: Holds(List/get(xs, i) < List/length(xs)), k: Holds(List/get(xs, List/get(xs, i)) <= 4)";

    for (check, binders) in [
        (nought, both),
        (written, both),
        (nought, further),
        (
            "i < List/length(xs) && List/get(xs, i) <= List/get(xs, i)",
            within,
        ),
        (followed, each),
    ] {
        typecheck(&program(check, binders))
            .unwrap_or_else(|refusal| panic!("`{check}` from `{binders}`: {refusal}"));
    }

    for (check, binders, conjunct) in [
        (nought, within, "List/get(xs, i) == 0"),
        (
            nought,
            "g: Holds(i <= List/length(xs))",
            "i < List/length(xs)",
        ),
        (followed, loose, "List/get(xs, List/get(xs, i)) <= 3"),
    ] {
        let refused = error(&program(check, binders));
        assert!(
            refused.contains(&format!("its conjunct `{conjunct}` is not proved"))
                && !refused.contains("a bug of the compiler's"),
            "`{check}` from `{binders}`: {refused}"
        );
    }
}

/// What proves a bound outside a condition's right side proves it where it lands, or the bound is asked there: a match of the right side's own that makes two numbers one says of the one what was proved of the other, and one on a value that is part of another's type types that value again. A false one is refused in its own name, and is no disagreement of the two checkers.
#[test]
fn a_proof_found_outside_a_condition_is_held_to_the_bound_where_it_lands() {
    let twice = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            use /std/Bool/{Holds}
            def same(a: Nat, b: Nat, @_: Eq()(a, b)) -> Bool => true;
            def small(x: Nat, @_: Holds(x <= 5)) -> Bool => true;
            def f(g: (Nat) -> Nat, n: Nat, m: Nat, e: Eq()(n, m), c: Bool) -> Bool =>
                match g(n)
                | 0 => false
                | u + 1 => match g(m)
                    | 0 => false
                    | v + 1 => match u <= 4
                        | false => false
                        | true => match v <= 4 | false => false | true => ${body} end
                        end
                    end
                end;
            /std/print("")
            "#,
            body
        )
    };
    let typed = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List}
            use /std/Bool/{Holds}
            induct Vect: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            def low(x: Nat, @_: Holds(x <= 4)) -> Bool => true;
            def f(xs: List(Nat), g: (ys: List(Nat), Vect(List/length(ys))) -> Nat, v: Vect(List/length(xs)), z: Nat, h: Holds(z <= g(xs, v)), k: Holds(g(xs, v) <= 3), c: Bool) -> Bool =>
                ${body};
            /std/print("")
            "#,
            body
        )
    };

    for program in [
        twice("c && same(g(n), u + 1)"),
        twice("c && (match e | refl() => small(g(n)) end)"),
        twice("c && (match e | refl() => same(g(n), u + 1) end)"),
        typed("c && low(z)"),
        typed("c && (match v | nil() => low(z) | cons(_, _) => true end)"),
    ] {
        typecheck(&program).unwrap_or_else(|refusal| panic!("{program}: {refusal}"));
    }
    let program = twice("c && (match e | refl() => same(g(n), u + 2) end)");
    let refused = error(&program);
    assert!(
        refused.contains("undischarged bound") && !refused.contains("certifier refusal"),
        "{program}: {refused}"
    );
}

/// A condition that rests on another is told past the arm its fact's argument takes, of a recursion over a list as of a function of an option. At a variable neither takes an arm, and nothing is told.
#[test]
fn a_condition_that_rests_on_another_is_told_past_an_arm() {
    let program = |held: &str| {
        fill!(
            r#"${HEADER}
            def marks(is: List(Nat), xs: List(Nat)) -> Bool =>
                match is
                | [] => true
                | [i, ..rest] =>
                    match i < List/length(xs)
                    | true => match List/get(xs, i) == 0 | true => marks(rest, xs) | false => false end
                    | false => false
                    end
                end;
            def mark(o: Option(Nat), xs: List(Nat)) -> Bool =>
                match o
                | none() => false
                | some(i) => match i < List/length(xs) | true => List/get(xs, i) == 0 | false => false end
                end;
            def first(i: Nat, rest: List(Nat), o: Option(Nat), xs: List(Nat), held: Holds(${held})) -> Holds(i < List/length(xs)) =>
                prove();
            Io/pure(())"#,
            HEADER,
            held,
        )
    };

    for held in ["marks([i, ..rest], xs)", "mark(Option/some(i), xs)"] {
        typecheck(&program(held)).unwrap_or_else(|report| panic!("{held}: {report}"));
    }
    for held in ["marks(rest, xs)", "mark(o, xs)"] {
        let report = typecheck(&program(held)).expect_err("a variable takes no arm");
        assert!(
            report.contains("nothing discharged `Holds(i < List/length(xs))`"),
            "{held}: {report}"
        );
    }
}

/// A fact several conditions of which nothing reads is told once, by what it states whole, and one a single condition of which is left by that condition.
#[test]
fn a_fact_of_many_conditions_nothing_reads_is_told_once() {
    for (held, told) in [
        ("all(30, p)", "Holds(all(30, p))"),
        ("p(x) && x <= 4", "Holds(p(x))"),
    ] {
        let report = typecheck(&fill!(
            r#"${HEADER}
            def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                match n | 0 => true | k + 1 => p(k) && all(k, p) end;
            def far(p: (Nat) -> Bool, x: Nat, held: Holds(${held})) -> Holds(x <= 1) => prove();
            Io/pure(())"#,
            HEADER,
            held,
        ))
        .expect_err("nothing says that it is at most one");

        assert_eq!(report.matches("not read:").count(), 1, "{held}: {report}");
        assert!(
            report.contains(&fill!("not read: a hypothesis, `held`: `${told}`", told)),
            "{held}: {report}"
        );
    }
}

/// A condition is told of a later step as of the first, from what is left of the fact there, and so is one asked under it: each proves what it states, and a number the check does not come to is held to nothing.
#[test]
fn a_condition_that_rests_on_another_is_told_at_a_later_step() {
    let program = |asked: &str| {
        fill!(
            r#"${HEADER}
            def marks(is: List(Nat), xs: List(Nat)) -> Bool =>
                match is
                | [] => true
                | [i, ..rest] => i < List/length(xs) && List/get(xs, i) == 0 && marks(rest, xs)
                end;
            def third(i: Nat, j: Nat, k: Nat, l: Nat, rest: List(Nat), xs: List(Nat), held: Holds(marks([i, j, k, ..rest], xs))${asked} =>
                prove();
            Io/pure(())"#,
            HEADER,
            asked,
        )
    };

    for asked in [
        ") -> Holds(i < List/length(xs))",
        ") -> Holds(k < List/length(xs))",
        ", at: Holds(k < List/length(xs))) -> Holds(List/get(xs, k) <= 1)",
    ] {
        typecheck(&program(asked)).unwrap_or_else(|report| panic!("{asked}: {report}"));
    }
    let report = typecheck(&program(") -> Holds(l < List/length(xs))"))
        .expect_err("the check comes to no such number");
    assert!(
        report.contains("nothing discharged `Holds(l < List/length(xs))`"),
        "{report}"
    );
}

/// What is left of a check is given to the step after it: a walk over the list it was made of reads each element and hands on the check of the rest, by the last condition where the rest is a variable, and by a rest of the fact where it is written out. The check of another list is held to nothing, nor is one of elements it does not hold in their order.
#[test]
fn what_is_left_of_a_check_is_handed_on() {
    let program = |asked: &str| {
        fill!(
            r#"${HEADER}
            def marks(is: List(Nat), xs: List(Nat)) -> Bool =>
                match is
                | [] => true
                | [i, ..rest] => i < List/length(xs) && List/get(xs, i) == 0 && marks(rest, xs)
                end;
            ${asked}
            Io/pure(())"#,
            HEADER,
            asked,
        )
    };
    let walk = |list: &str| {
        fill!(
            r#"def sum(is: List(Nat), xs: List(Nat), ys: List(Nat), held: Holds(marks(is, xs))) -> Nat =>
                match is
                | [] => 0
                | [i, ..rest] => List/get(xs, i) + sum(rest, ${list}, ys, prove())
                end;"#,
            list
        )
    };
    let left = |of: &str| {
        fill!(
            "def left(i: Nat, j: Nat, rest: List(Nat), xs: List(Nat), held: Holds(marks([i, j, ..rest], xs))) -> Holds(marks(${of}, xs)) => prove();",
            of
        )
    };

    for asked in [
        walk("xs"),
        left("[j, ..rest]"),
        left("rest"),
        left("[j, i, ..rest]"),
    ] {
        typecheck(&program(&asked)).unwrap_or_else(|report| panic!("{asked}: {report}"));
    }
    for (asked, bound) in [
        (walk("ys"), "Holds(marks(rest, ys))"),
        (
            left("[j, i + 1, ..rest]"),
            "Holds(marks([j, i + 1, ..rest], xs))",
        ),
    ] {
        let report = typecheck(&program(&asked)).expect_err("the fact states no such check");
        assert!(
            report.contains(&fill!("nothing discharged `${bound}`", bound)),
            "{asked}: {report}"
        );
    }
}

/// A recursion that takes an arm at every step is told no condition of, and takes nothing from what the facts after it are told: one over a number of more steps than a guard may pay for, and one that hands on what chose its arm as it was given it, whichever way its step joins, one whose second condition rests on its first among them. What its first step would say is refused.
#[test]
fn a_recursion_that_takes_an_arm_at_every_step_is_told_no_condition_of() {
    // Its second condition rests on its first, so it is one a condition would be told of.
    const FAR: &str = "def far(mode: Option(Nat), n: Nat) -> Bool => match mode | none() => true | some(_) => 0 < n && 10 / n > 1 && far(mode, n - 1) end;";

    for (in_place, endless) in [
        (true, "all(100000, p)"),
        (false, "all(100000, p)"),
        (true, "down(Option/some(0), n, p)"),
        (false, "down(Option/some(0), n, p)"),
        (true, "far(Option/some(0), n)"),
        (false, "far(Option/some(0), n)"),
    ] {
        let program = fill!(
            r#"${HEADER}
            ${BOTH}
            def all(n: Nat, p: (Nat) -> Bool) -> Bool =>
                match n | 0 => true | k + 1 => ${all} end;
            def down(mode: Option(Nat), n: Nat, p: (Nat) -> Bool) -> Bool =>
                match mode
                | none() => p(n)
                | some(_) => match 0 < n | true => ${down} | false => false end
                end;
            ${FAR}
            def marks(is: List(Nat), xs: List(Nat)) -> Bool =>
                match is
                | [] => true
                | [i, ..rest] =>
                    match i < List/length(xs)
                    | true => match List/get(xs, i) == 0 | true => marks(rest, xs) | false => false end
                    | false => false
                    end
                end;
            def first(n: Nat, p: (Nat) -> Bool, endless: Holds(${endless}), i: Nat, rest: List(Nat), xs: List(Nat), held: Holds(marks([i, ..rest], xs))) -> Holds(i < List/length(xs)) =>
                prove();
            Io/pure(())"#,
            HEADER,
            BOTH,
            FAR,
            all = step(in_place, "p(k)", "all(k, p)"),
            down = step(in_place, "p(n)", "down(mode, n - 1, p)"),
            endless,
        );

        typecheck_within(2_000_000, &program)
            .unwrap_or_else(|report| panic!("in place, {in_place}: {endless}: {report}"));
    }

    let refused = error(&fill!(
        r#"${HEADER}
        ${FAR}
        def first(n: Nat, endless: Holds(far(Option/some(0), n))) -> Holds(0 < n) => prove();
        Io/pure(())"#,
        HEADER,
        FAR,
    ));
    assert!(
        refused.contains("nothing discharged `Holds(0 < n)`"),
        "{refused}"
    );
}

/// A proof given in the arm of a condition once its call says what it is of holds in that arm alone: the `n != 0` that `first(v)` asks for, given where `v` says its `n`, and the `ok(i)` of a `prove()`. A signature that states such a condition is proved what it asks beside it from the whole condition, and is refused where nothing says it.
#[test]
fn a_proof_given_in_the_arm_of_a_condition_proves_nothing_outside_it() {
    let program = |signature: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, prove}
            use /std/Bool/{Holds}
            def first(@n: Nat, @ok: Holds(n != 0), v: List/Sized(Nat, n)) -> Nat => List/Sized/get(v, 0);
            def f(${signature};
            /std/print("")
            "#,
            signature
        )
    };
    let sized = "n: Nat, m: Nat, v: List/Sized(Nat, n), w: List/Sized(Nat, m)";
    let filled = "held: Holds(match n != 0 | true => first(v) != 0 | false => false end)";
    let handed = "ok: (Nat) -> Bool, g: (i: Nat, h: Holds(ok(i))) -> Nat, i: Nat, j: Nat";
    let proved =
        "held: Holds(ok(i) && match ok(i) | true => g(i, prove()) != 0 | false => false end)";

    for signature in [
        format!("{sized}, {filled}, k: Holds(first(v) != 1)) -> Nat => 0"),
        format!("{sized}, {filled}) -> Holds(first(v) != 0) => prove()"),
        format!("{handed}, {proved}, k: Holds(g(i, prove()) != 1)) -> Nat => 0"),
        // As `&&` says it, whose right side is asked under its left.
        format!(
            "{sized}, held: Holds(n != 0 && first(v) != 0), k: Holds(first(v) != 1)) -> Nat => 0"
        ),
        format!(
            "{handed}, held: Holds(ok(i) && g(i, prove()) != 0), k: Holds(g(i, prove()) != 1)) -> Nat => 0"
        ),
        // What asks for no part of the condition again, and what says beforehand what the part needs.
        format!("{sized}, {filled}) -> Nat => 0"),
        format!("{sized}, {filled}, k: Holds(n != 0)) -> Nat => 0"),
        format!("{sized}, a: Holds(n != 0), {filled}, k: Holds(first(v) != 1)) -> Nat => 0"),
    ] {
        typecheck(&program(&signature))
            .unwrap_or_else(|refusal| panic!("`f({signature}`: {refusal}"));
    }
    for signature in [
        format!("{sized}, {filled}, k: Holds(first(w) != 1)) -> Nat => 0"),
        format!("{sized}, {filled}) -> Holds(first(v) != 1) => prove()"),
        format!("{handed}, {proved}, k: Holds(g(j, prove()) != 1)) -> Nat => 0"),
    ] {
        let refusal = error(&program(&signature));
        assert!(
            refusal.contains("undischarged bound") && !refusal.contains("a bug of the compiler's"),
            "`f({signature}`: {refusal}"
        );
    }
}

/// Two facts that each hold what the other puts something for rewrite one another until no rewrite is left, and each rewrite may double what a fact is written with and leave its graph as large as it was: the asking ends, whatever it answers.
#[test]
fn two_facts_that_rewrite_each_other_are_asked_to_an_end() {
    let program = |built: &str| {
        fill!(
            r#"
            ${header}
            struct S(A: Type): Type { q: Nat, t: A }
            induct T: Type | leaf() | one(T) | two(T, T) | node(S(T)) end
            def f(b: S(T), h0: Eq()(b, S { q = 1, t = ${built} }), h1: Eq()(b.t, T/leaf())) -> Nat =>
                match h0 | refl() => match h1 end end;
            Io/pure(())
            "#,
            header = HEADER,
            built
        )
    };

    assert_eq!(typecheck(&program("T/one(b.t)")), Ok(()));
    let _ended = typecheck(&program("T/two(b.t, b.t)"));
}

/// A value that names what it replaces is put for it as often as a claim needs, and one that names it twice, which doubles the statement every time, until the places it is put at are as many as a statement has rewrites: `q`, equated with a tuple whose first field matches on `q.0`, is answered at once, and so is a wrong claim. `a`, which is `node(g(a))`, is known to its second layer, and an `n` that is `f(n) + 1` is above zero, by itself and by way of another. A chain that leads back to nothing is followed whole, whatever order it is written in.
#[test]
fn a_value_that_leads_back_to_what_it_replaces_is_put_for_it_to_an_end() {
    let program = |parameters: &str, claim: &str| {
        fill!(
            r#"
            ${header}
            induct Tree: pub Type | leaf() | node(t: Tree) end
            induct Two: pub Type | none() | both(l: Two, r: Two) end
            def g(t: Tree) -> Tree => match t | leaf() => Tree/leaf() | node(_) => Tree/node(Tree/leaf()) end;
            def layers(t: Tree) -> Nat => match t | leaf() => 0 | node(u) => match u | leaf() => 1 | node(_) => 2 end end;
            def g2(t: Two) -> Two => match t | none() => Two/none() | both(_, _) => Two/both(Two/none(), Two/none()) end;
            def layers2(t: Two) -> Nat => match t | none() => 0 | both(u, _) => match u | none() => 1 | both(_, _) => 2 end end;
            def f(${parameters}) -> ${claim} => prove();
            Io/pure(())
            "#,
            header = HEADER,
            parameters,
            claim
        )
    };
    let tuple = "q: {Nat, Nat}, y: Nat, c: Eq()((match q.0 | 0 => 5 | _ + 1 => 6 end, y), q)";
    let number = "n: Nat, f: (Nat) -> Nat, h: Eq()(n, f(n) + 1)";
    let two = "a: Nat, b: Nat, f: (Nat) -> Nat, h: Eq()(a, f(b) + 1), k: Eq()(b, f(a) + 1)";
    let layer = "a: Tree, P: (Nat) -> Prop, e: Eq()(a, Tree/node(g(a))), p: P(2), z: P(1)";
    let doubled = "a: Two, P: (Nat) -> Prop, e: Eq()(a, Two/both(g2(a), g2(a))), p: P(2), z: P(1)";
    // Each of five names is two of the next, and the last equation written first brings every name back at twice as many places.
    let whole = |from: usize| {
        (from..5).fold("x5".to_owned(), |inner, _| {
            format!("Two/both({inner}, {inner})")
        })
    };
    let chain = fill!(
        "P: (Two, Two, Two, Two, Two) -> Prop, x0: Two, x1: Two, x2: Two, x3: Two, x4: Two, x5: Two, ${equations}, p: P(${wholes})",
        equations = (0..5)
            .rev()
            .map(|at| format!(
                "e{at}: Eq()(x{at}, Two/both(x{next}, x{next}))",
                next = at + 1
            ))
            .collect::<Vec<_>>()
            .join(", "),
        wholes = (0..5).map(whole).collect::<Vec<_>>().join(", ")
    );

    for (parameters, claim, refused) in [
        (tuple, "Eq()(q.1, y)", "Eq()(q.1, y + 1)"),
        (number, "Holds(0 < n)", "Holds(1 < n)"),
        (two, "Holds(1 < a + b)", "Holds(2 < a + b)"),
        (layer, "P(layers(a))", "P(layers(a) + 1)"),
        (doubled, "P(layers2(a))", "P(layers2(a) + 1)"),
        (&chain, "P(x0, x1, x2, x3, x4)", "P(x0, x1, x2, x3, x3)"),
    ] {
        assert_eq!(
            typecheck(&program(parameters, claim)),
            Ok(()),
            "`{parameters}`"
        );

        let refusal = error(&program(parameters, refused));
        assert!(
            refusal.contains("undischarged bound"),
            "`{parameters}`: {refusal}"
        );
    }
}

/// A list and a `Bytes` met inside themselves are refuted by their lengths, whichever side is the longer, by one fact or by way of two, whatever is claimed. One whose rest is another word is not, and says nothing of the claim.
#[test]
fn a_word_met_inside_itself_is_refuted_by_its_length() {
    let program = |parameters: &str, claim: &str| {
        fill!(
            r#"
            ${header}
            def f(l: List(Nat), m: List(Nat), b: Bytes, c: Bytes, x: Byte, n: Nat, ${parameters}) -> ${claim} => prove();
            Io/pure(())
            "#,
            header = HEADER,
            parameters,
            claim
        )
    };

    for (inside, beside) in [
        ("h: Eq()(l, [1, ..l])", "h: Eq()(l, [1, ..m])"),
        ("h: Eq()([1, 2, ..l], l)", "h: Eq()([1, 2, ..m], l)"),
        (
            "h: Eq()(l, [1, ..m]), k: Eq()(m, l)",
            "h: Eq()(l, [1, ..m]), k: Eq()(m, m)",
        ),
        ("h: Eq()(b, 0x[x, ..b])", "h: Eq()(b, 0x[x, ..c])"),
    ] {
        for claim in ["False", "Holds(n < 5)"] {
            assert_eq!(typecheck(&program(inside, claim)), Ok(()), "`{inside}`");

            let refusal = error(&program(beside, claim));
            assert!(
                refusal.contains("undischarged bound"),
                "`{beside}`: {refusal}"
            );
        }
    }
}

/// Two lengths that say nothing by themselves are told to no report: `l` equated with a list that holds it past an unknown one is asked for its arm in the words of any other equation.
#[test]
fn a_length_that_refutes_nothing_is_told_to_no_report() {
    let refusal = error(&fill!(
        r#"
        ${header}
        def f(l: List(Nat), r: List(Nat), e: Eq()(l, [..r, 1, ..l])) -> False => match e end;
        Io/pure(())
        "#,
        header = HEADER
    ));
    assert!(
        refusal.contains("not provably impossible") && !refusal.contains("List/length"),
        "{refusal}"
    );
}

/// A condition told is rewritten by the facts beside it as a fact is: `good(o(n), List/get(xs, i))` states nothing of the element until the arm around says that `o(n)` is `some(m)`.
#[test]
fn a_condition_told_is_rewritten_by_the_facts_beside_it() {
    let program = |asked: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Option}
            use /std/Bool/{Holds}
            def told(b: Bool, @_: Holds(b)) -> Nat => 1;
            def good(o: Option(Nat), n: Nat) -> Bool => match o | some(m) => n == m | none() => false end;
            def f(o: (Nat) -> Option(Nat), n: Nat, xs: List(Nat), i: Nat) -> Nat =>
                match (match i < List/length(xs) | true => good(o(n), List/get(xs, i)) | false => false end)
                | true => match o(n) | some(m) => ${asked} | none() => 0 end
                | false => 0
                end;
            /std/print("")
            "#,
            asked
        )
    };

    typecheck(&program("told(List/get(xs, i) == m)")).unwrap_or_else(|refusal| panic!("{refusal}"));
    let refusal = error(&program("told(List/get(xs, i) == m + 1)"));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains("a bug of the compiler's"),
        "{refusal}"
    );
}

/// A fact that joins no condition as it is written is told those it comes to once the facts beside it are read: `fits(w)` says nothing of `x` until `w` is known for `some(x)`, by the arms around or by an equation in scope.
#[test]
fn a_fact_rewritten_is_told_the_conditions_it_comes_to() {
    let program = |parameters: &str, body: &str, claim: &str| {
        let body = body.replace("ASKED", &format!("let _: Holds({claim}) = prove(); 1"));
        fill!(
            r#"
            use /std/{Nat, Bool, Option, Eq, prove}
            use /std/Bool/{Holds}
            def wrap(b: Bool, o: Option(Nat)) -> Option(Option(Nat)) => match b | true => Option/some(o) | false => Option/none() end;
            def fits(o: Option(Nat)) -> Bool => match o | none() => false | some(x) => match x != 0 | true => 10 / x > 1 | false => false end end;
            def f(x: Nat, ${parameters}) -> Nat => ${body};
            /std/print("")
            "#,
            parameters,
            body
        )
    };

    for (parameters, body) in [
        (
            "b: Bool",
            "match wrap(b, Option/some(x)) | none() => 0 | some(w) => match b | false => 0 | true => match fits(w) | true => ASKED | false => 0 end end end",
        ),
        (
            "w: Option(Nat), h: Holds(fits(w)), e: Eq()(w, Option/some(x))",
            "ASKED",
        ),
    ] {
        assert_eq!(
            typecheck(&program(parameters, body, "x != 0")),
            Ok(()),
            "{body}"
        );
        let refused = error(&program(parameters, body, "x != 1"));
        assert!(refused.contains("undischarged bound"), "{body}: {refused}");
    }
}

/// So is a fact whose type names the value beside it: once `i` is `x.n + k`, `x.ok` speaks of `x` itself, and is carried along `t` and `u` being one all the same.
#[test]
fn a_field_whose_type_names_its_record_is_carried_along_an_equation() {
    let within = |claim: &str, above: &str, below: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, prove}
            use /std/Bool/{Holds}
            def f(T: Type, s: (T) -> Nat, t: T, u: T, i: Nat, k: Nat, x: {n: Nat, ok: Holds(s(t) + n < i)}, r: Eq()(t, u), h: Eq()(i, x.n + k)) -> Nat =>
                ${above}match h | refl() => let _: Holds(${claim}) = prove(); 0 end${below};
            /std/print("")
            "#,
            above,
            claim,
            below
        )
    };
    let program = |claim: &str| within(claim, "", "");

    for claim in ["s(t) < x.n + k", "s(u) < x.n + k"] {
        assert_eq!(typecheck(&program(claim)), Ok(()), "{claim}");
    }
    let guarded = within(
        "s(u) < x.n + k",
        "match s(t) < 9 | false => 0 | true => ",
        " end",
    );
    assert_eq!(typecheck(&guarded), Ok(()));
    let refused = error(&program("s(u) < x.n"));
    assert!(refused.contains("undischarged bound"), "{refused}");
}

/// A function whose arm proves something of an index it solved, `n` being `k + 1` under `cons(k, r)`, holds a proof of nothing once it is opened at `y + z`, which no arm solves. Where the value's type writes the sum it is read over a name for it, as at a variable. Where a definition holds the sum, no name stands for it, and what the function is opened to is read as no fact: a conjunct, a case or a failing side of it, so a bound the other facts prove is proved by them, and one that needs it is refused as unread and not as a proof the compiler got wrong. It is read whole there too where the arm stands in a function of its own, whose call is what is read.
#[test]
fn a_fact_opened_at_an_expression_its_proofs_do_not_stand_at_is_not_read() {
    let program = |at: &str, asked: &str| {
        let (binders, index) = match at {
            "a variable" => ("n: Nat, v: Vect(n)", "n"),
            "a sum" => ("y: Nat, z: Nat, v: Vect(y + z)", "y + z"),
            _ => ("y: Nat, z: Nat, v: Joined(y, z)", "y + z"),
        };
        let asked = asked.replace("BINDERS", binders).replace("INDEX", index);

        fill!(
            r#"
            use /std/{Nat, Bool, Eq, prove}
            use /std/Bool/{Holds}
            induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            def Joined(y: Nat, z: Nat) -> Type => Vect(y + z);
            def same(n: Nat, m: Nat, e: Eq()(n, m)) -> Bool => n == m;
            def and(n: Nat, v: Vect(n), s: Nat) -> Bool => ${solved} && s == 1;
            def or(n: Nat, v: Vect(n), s: Nat) -> Bool => (${solved} && 9 < s) || s < 6;
            def nor(n: Nat, v: Vect(n), s: Nat) -> Bool => ${solved} || 5 <= s;
            def whole(n: Nat, v: Vect(n)) -> Bool => ${solved};
            def named(n: Nat, v: Vect(n), s: Nat) -> Bool => whole(n, v) && s == 1;
            ${asked}
            /std/print("")
            "#,
            solved = "(match v | nil() => true | cons(k, r) => same(n, k + 1, Eq/refl()) end)",
            asked
        )
    };
    let conjunct = "def t(BINDERS, s: Nat, p: Holds(and(INDEX, v, s))) -> Holds(s < 6) => prove();";
    let case = "def t(BINDERS, s: Nat, p: Holds(or(INDEX, v, s)), q: Holds(s < 9)) -> Holds(s < 7) => prove();";
    let failing = "def t(BINDERS, s: Nat) -> Nat => match nor(INDEX, v, s) | false => let _: Holds(s < 6) = prove(); 1 | true => 0 end;";
    let beside = "def t(BINDERS, s: Nat, p: Holds(and(INDEX, v, s)), q: Holds(s < 5)) -> Holds(s < 6) => prove();";

    let named = "def t(BINDERS, s: Nat, p: Holds(named(INDEX, v, s))) -> Holds(s < 6) => prove();";

    for at in ["a variable", "a sum"] {
        for asked in [conjunct, case, failing, beside, named] {
            typecheck(&program(at, asked))
                .unwrap_or_else(|refusal| panic!("`{asked}` at {at}: {refusal}"));
        }
    }
    let hidden = "a sum a definition holds";
    for asked in [beside, named] {
        typecheck(&program(hidden, asked))
            .unwrap_or_else(|refusal| panic!("`{asked}` at {hidden}: {refusal}"));
    }
    for asked in [conjunct, case, failing] {
        let refusal = error(&program(hidden, asked));
        assert!(
            refusal.contains("undischarged bound")
                && !refusal.contains("a bug of the compiler's")
                && !refusal.contains("it fails at"),
            "`{asked}` at {hidden}: {refusal}"
        );
    }
}

/// Of two conditions the second of which needs the first, one nothing reads is proved where the facts contradict one another, as a claim that stands alone is.
#[test]
fn a_condition_nothing_reads_is_proved_where_the_facts_contradict_one_another() {
    let program = |known: &str| {
        fill!(
            r#"${HEADER}
        def f(p: (Nat) -> Bool, xs: List(Nat), i: Nat, n: Nat, low: Holds(n < 3)${known}) -> Holds(i < List/length(xs) && p(List/get(xs, i))) => prove();
        Io/pure(())"#,
            HEADER,
            known
        )
    };

    typecheck(&program(", high: Holds(5 < n)")).expect("no `n` is below three and above five");
    typecheck(&program("")).expect_err("nothing says that `i` is within the list");
}

/// A bound refused in an arm whose index equation stands is told with values the facts leave, as one is where the index is a variable: they are of the search that read the facts, and never of one that was told none of them.
#[test]
fn a_bound_refused_where_an_index_equation_stands_is_told_values_the_facts_leave() {
    let refused = |binder: &str, index: &str, known: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, List, Eq}
            use /std/Bool/{Holds}
            induct Row: (Nat) -> Type | nil(): (0) | cons(n: Nat, cell: Nat, rest: Row(n)): (n + 1) end
            def total(n: Nat, row: Row(n)) -> Nat =>
                match row | nil() => 0 | cons(m, cell, rest) => cell + total(m, rest) end;
            def small(n: Nat, @_: Holds(n < 10)) -> Nat => n;
            def fits(${binder}, row: Row(${index}), sum: Nat, same: Eq()(total(${index}, row), sum), known: Holds(${known})) -> Nat =>
                match row | nil() => 0 | cons(_, _, _) => small(sum + 1) end;
            /std/print("")
            "#,
            binder,
            index,
            known
        ))
    };

    for (binder, index) in [
        ("many: Nat", "many"),
        ("names: List(Nat)", "List/length(names)"),
    ] {
        let low = refused(binder, index, &fill!("total(${index}, row) < 10", index));
        assert!(low.contains("`sum = 9`"), "{index}: {low}");
        let high = refused(binder, index, &fill!("20 <= total(${index}, row)", index));
        assert!(
            high.contains("undischarged bound") && !high.contains("`sum = 9`"),
            "{index}: {high}"
        );
    }
}
