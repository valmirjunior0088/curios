//! Bounds proved by a law `/std` publishes of what one call over another comes to, each beside a neighbour that does not hold, and what a refusal says of a call no law is of.

use {
    crate::test_support::*,
    curios_common::{DEFECT_LINE, fill},
};

/// What every program here declares ahead of its own: a list built by a recursion, of whose length this program alone states a law.
const DECLARED: &str = r#"
use /std/{Nat, Byte, Bytes, List, Str, Eq, prove}
use /std/Bool/{Holds}

def build(n: Nat) -> List(Nat) => match n | 0 => [] | k + 1 => [k, ..build(k)] end;
def built(n: Nat) -> Eq()(List/length(build(n)), n) =>
    match n | 0 => Eq/refl() | k + 1 => Eq/cong((m: Nat) => m + 1, built(k)) end;

struct Queue: pub Type { waiting: List(Nat), served: Nat, @bounded: Holds(served <= List/length(waiting)) }
"#;

fn program(declared: &str) -> String {
    fill!(
        r#"
        ${before}
        ${declared}
        /std/print("")
        "#,
        before = DECLARED,
        declared
    )
}

fn proved(declared: &str) {
    typecheck(&program(declared)).unwrap_or_else(|refusal| panic!("`{declared}`: {refusal}"));
}

fn refused(declared: &str) -> String {
    let refusal = error(&program(declared));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains(DEFECT_LINE),
        "`{declared}`: {refusal}"
    );

    refusal
}

/// `claim` over `binders`, asked for by a bare `prove()`.
fn claim(binders: &str, claim: &str) -> String {
    fill!(
        "def f(${binders}) -> Holds(${claim}) => prove();",
        binders,
        claim
    )
}

/// Every law `/std` publishes of the length of what one of its functions or an operation of the language builds is found by the two calls it is of, and says no more than it states.
#[test]
fn a_length_a_law_states_is_proved_with_no_mention_of_it() {
    for (binders, built, comes_to) in [
        (
            "@T: Type, a: List(T), b: List(T)",
            "List/length([..a, ..b])",
            "List/length(a) + List/length(b)",
        ),
        (
            "@A: Type, @B: Type, l: List(A), f: (A) -> B",
            "List/length(List/map(l, f))",
            "List/length(l)",
        ),
        (
            "@T: Type, l: List(T), i: Nat, x: T, ok: Holds(i < List/length(l))",
            "List/length(List/set(l, i, x))",
            "List/length(l)",
        ),
        (
            "@T: Type, l: List(T), s: Nat, n: Nat, within: Holds(s + n <= List/length(l))",
            "List/length(List/slice(l, s, n))",
            "n",
        ),
        (
            "@T: Type, n: Nat, x: T",
            "List/length(List/replicate(n, x))",
            "n",
        ),
        (
            "a: Bytes, b: Bytes",
            "Bytes/length(0x[..a, ..b])",
            "Bytes/length(a) + Bytes/length(b)",
        ),
        (
            "b: Bytes, s: Nat, n: Nat, within: Holds(s + n <= Bytes/length(b))",
            "Bytes/length(Bytes/slice(b, s, n))",
            "n",
        ),
        (
            "b: Bytes, k: Nat, ok: Holds(k <= Bytes/length(b))",
            "Bytes/length(Bytes/drop(b, k))",
            "Bytes/length(b) - k",
        ),
        (
            "a: Bytes, b: Bytes, f: (Byte, Byte) -> Byte, same: Holds(Bytes/length(a) == Bytes/length(b))",
            "Bytes/length(Bytes/combine(a, b, f))",
            "Bytes/length(a)",
        ),
        ("b: Bytes", "Bytes/length(Bytes/not(b))", "Bytes/length(b)"),
        (
            "n: Nat, x: Byte",
            "Bytes/length(Bytes/replicate(n, x))",
            "n",
        ),
        (
            "a: Str, b: Str",
            "Str/length(Str/concat(a, b))",
            "Str/length(a) + Str/length(b)",
        ),
    ] {
        proved(&claim(binders, &format!("{built} == {comes_to}")));
        let refusal = refused(&claim(binders, &format!("{built} == {comes_to} + 1")));

        assert!(!refusal.contains("applies no law to"), "{refusal}");
    }
}

/// A law is a fact as any other is, read with those in scope, and what one leaves is looked up in turn: of three lists joined, of a list built from two others, through a `let`, and for a bound a call leaves out.
#[test]
fn a_law_is_read_with_the_facts_in_scope() {
    for (binders, holds, fails) in [
        (
            "xs: List(Nat), x: Nat, i: Nat, h: Holds(i <= List/length(xs))",
            "i < List/length([..xs, x])",
            "i + 1 < List/length([..xs, x])",
        ),
        (
            "a: List(Nat), b: List(Nat)",
            "List/length(a) <= List/length([..a, ..b])",
            "List/length(a) < List/length([..a, ..b])",
        ),
        (
            "xs: List(Nat), f: (Nat) -> Str, i: Nat, h: Holds(i < List/length(xs))",
            "i < List/length(List/map(xs, f))",
            "i + 1 < List/length(List/map(xs, f))",
        ),
        (
            "xs: List(Nat), n: Nat, h: Holds(n <= List/length(xs))",
            "List/length(List/take(xs, n)) <= List/length(xs)",
            "List/length(List/take(xs, n)) < List/length(xs)",
        ),
        (
            "xs: List(Nat), n: Nat, h: Holds(n <= List/length(xs))",
            "List/length(List/drop(xs, n)) + n == List/length(xs)",
            "List/length(List/drop(xs, n)) == List/length(xs)",
        ),
        (
            "a: List(Nat), b: List(Nat), c: List(Nat)",
            "List/length([..a, ..b, ..c]) == List/length(c) + List/length(a) + List/length(b)",
            "List/length([..a, ..b, ..c]) == List/length(a) + List/length(b)",
        ),
        (
            "xs: List(Nat), n: Nat, f: (Nat) -> Nat",
            "List/length([..List/map(xs, f), ..List/replicate(n, 0)]) == List/length(xs) + n",
            "List/length([..List/map(xs, f), ..List/replicate(n, 0)]) == List/length(xs)",
        ),
    ] {
        proved(&claim(binders, holds));
        refused(&claim(binders, fails));
    }

    let read = |at: &str| {
        fill!(
            "def f(xs: List(Nat), x: Nat) -> Nat => let ys = [..xs, x]; List/get(ys, ${at});",
            at
        )
    };
    proved(&read("List/length(xs)"));
    refused(&read("List/length(xs) + 1"));

    let pushed = |served: &str| {
        fill!(
            "def f(q: Queue, who: Nat) -> Queue => Queue { waiting = [..q.waiting, who], served = ${served} };",
            served
        )
    };
    proved(&pushed("q.served + 1"));
    refused(&pushed("q.served + 2"));
}

/// A law of an operation that holds a proof is found wherever a call of it stands: where a program writes one, and where a function answers one, which the search opens to the operation itself. What is asked of an index past what the law states is refused either way.
#[test]
fn a_law_of_a_bounded_operation_is_found_where_a_function_answers_it() {
    for (run, answer, length, get, slice) in [
        ("List(Nat)", "Nat", "List/length", "List/get", "List/slice"),
        ("Bytes", "Byte", "Bytes/length", "Bytes/get", "Bytes/slice"),
    ] {
        for window in [slice, "part"] {
            let read = |at: &str| {
                fill!(
                    r#"
                    def part(l: ${run}, s: Nat, n: Nat, @w: Holds(s + n <= ${length}(l))) -> ${run} => ${slice}(l, s, n);
                    def f(l: ${run}, s: Nat, n: Nat, j: Nat, @w: Holds(s + n <= ${length}(l)), @at: Holds(j < n)) -> ${answer} =>
                        ${get}(${window}(l, s, n), ${at});
                    "#,
                    run,
                    answer,
                    length,
                    get,
                    slice,
                    window,
                    at
                )
            };

            proved(&read("j"));
            refused(&read("j + 1"));
        }
    }
}

/// A refusal names the law it read, once, as the equation it states, and an unknown that is a call over a call it applied none to, whether or not a law of the two is published. A law of the program's own is none it applies until a line names it.
#[test]
fn a_refusal_says_which_law_it_read_and_which_call_it_applied_none_to() {
    let read = refused(&claim(
        "xs: List(Nat), x: Nat, i: Nat, h: Holds(i <= List/length(xs))",
        "i + 1 < List/length([..xs, x])",
    ));
    assert_eq!(
        read.matches("a law, `List/concat/length`: `").count(),
        1,
        "{read}"
    );

    let missing = refused(&claim("n: Nat", "List/length(build(n)) == n"));
    assert!(
        missing.contains("the search applies no law to `List/length(build(")
            && missing.contains("a proof of what it comes to, held by a `let`, is read as a fact"),
        "{missing}"
    );
    // `/std` publishes two laws of a read of a list joined of two, each under a premise of its own.
    let premised = refused(&claim(
        "xs: List(Nat), x: Nat, i: Nat, h: Holds(i < List/length([..xs, x]))",
        "List/get([..xs, x], i) < 5",
    ));
    assert!(
        premised.contains("the search applies no law to `List/get([..xs, x], i"),
        "{premised}"
    );
    proved("def f(n: Nat) -> Holds(List/length(build(n)) == n) => let _ = built(n); prove();");

    // The length of a list nothing built is an unknown no law is of.
    let plain = refused(&claim("xs: List(Nat)", "List/length(xs) < 3"));
    assert!(!plain.contains("applies no law to"), "{plain}");
}
