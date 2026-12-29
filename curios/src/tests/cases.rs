//! Claims proved by the cases of the match they are stopped at, each beside a neighbour that does not hold, and what is never written for one.

use {
    crate::test_support::*,
    curios_common::{DEFECT_LINE, fill},
};

/// What every program here declares ahead of its own.
const DECLARED: &str = r#"
use /std/{Nat, Bool, Bytes, Eq, List, Option, prove}
use /std/Bool/{Holds}

induct Shape: pub Type | dot() | square(side: Nat) | segment(from: Nat, to: Nat) end

def corners(s: Shape) -> Nat => match s | dot() => 0 | square(_) => 4 | segment(_, _) => 2 end;
def flat(s: Shape) -> Bool => match s | square(_) => false | _ => true end;
def size(o: Option(Nat)) -> Nat => match o | none() => 1 | some(n) => n + 1 end;
def toll(x: Nat) -> Nat => match x < 3 | true => 1 | false => 2 end;
def code(n: Nat) -> Nat => match n | 0 => 1 | 7 => 2 | _ => 3 end;
def count(n: Nat) -> Nat => match n | 0 => 1 | k + 1 => k + 2 end;
def ends(xs: List(Nat)) -> Nat => match xs | [] => 1 | [x, .._] => x + 1 end;
def first(b: Bytes) -> Nat => match b | 0x[] => 1 | 0x[_, .._] => 2 end;
def sides(s: Shape) -> Nat => match s | dot() | segment(_, _) => 1 | square(_) => 2 end;
def shared(o: Option(Nat)) -> Nat => match o | some(0) | none() => 1 | some(n) => n end;
def nested(s: Shape) -> Nat => match s | square(n) => match n | 0 => 1 | 7 => 2 | _ => 3 end | _ => 1 end;
def steps(xs: List(Nat)) -> Nat => match xs | [] => 1 | [_, ..rest] => steps(rest) + 1 end;
def fits(ss: List(Shape), i: Nat) -> Bool => i < List/length(ss) && corners(List/get(ss, i)) <= 4;
def tight(ss: List(Shape), i: Nat) -> Bool => i < List/length(ss) && corners(List/get(ss, i)) <= 3;
def told(b: Bool, @_: Holds(b)) -> Nat => 1;
def double(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => double(k) + 2 end;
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

/// A claim that computes no further until a value is known is proved in each of that value's cases, whatever the value is: of a family, with a catch-all's constructors each by itself, a truth value, a number by its keys and by its successor, a list, a run of bytes, one whose arm two cases share, one a case takes further apart, and one a recursion takes apart. The claim beside each, one short of it, fails in a case, and is refused.
#[test]
fn a_claim_is_proved_in_each_case_of_the_value_it_waits_on() {
    for (binder, holds, fails) in [
        ("s: Shape", "corners(s) <= 4", "corners(s) <= 3"),
        (
            "s: Shape",
            "flat(s) || corners(s) == 4",
            "flat(s) || corners(s) == 3",
        ),
        ("o: Option(Nat)", "0 < size(o)", "1 < size(o)"),
        ("x: Nat", "toll(x) <= 2", "toll(x) <= 1"),
        ("n: Nat", "code(n) <= 3", "code(n) <= 2"),
        ("n: Nat", "count(n) == n + 1", "count(n) == n + 2"),
        ("xs: List(Nat)", "0 < ends(xs)", "1 < ends(xs)"),
        ("b: Bytes", "first(b) <= 2", "first(b) <= 1"),
        ("s: Shape", "sides(s) <= 2", "sides(s) <= 1"),
        ("o: Option(Nat)", "0 < shared(o)", "1 < shared(o)"),
        ("s: Shape", "nested(s) <= 3", "nested(s) <= 2"),
        ("xs: List(Nat)", "0 < steps(xs)", "1 < steps(xs)"),
    ] {
        let claim = |claimed: &str| {
            fill!(
                "def f(${binder}) -> Holds(${claimed}) => prove();",
                binder,
                claimed
            )
        };

        proved(&claim(holds));
        refused(&claim(fails));
    }
}

/// A bound a call leaves out is taken apart as a claim written with `prove()` is, and so is one in a function that calls itself.
#[test]
fn a_bound_left_out_is_proved_by_cases() {
    proved("def f(s: Shape) -> Nat => told(corners(s) <= 4);");
    refused("def f(s: Shape) -> Nat => told(corners(s) <= 3);");
    proved(
        "def f(n: Nat, s: Shape) -> Nat => match n | 0 => 0 | k + 1 => told(corners(s) <= 4) + f(k, s) end;",
    );
    refused(
        "def f(n: Nat, s: Shape) -> Nat => match n | 0 => 0 | k + 1 => told(corners(s) <= 3) + f(k, s) end;",
    );
}

/// What a claim says of several values is proved in the cases of each, one match in the arms of another, and a conjunction half by half. What the facts say is known in every case.
#[test]
fn a_claim_over_several_values_is_proved_in_the_cases_of_each() {
    for (holds, fails) in [
        (
            "(s: Shape, t: Shape) -> Holds(corners(s) + corners(t) <= 8)",
            "(s: Shape, t: Shape) -> Holds(corners(s) + corners(t) <= 7)",
        ),
        (
            "(s: Shape, o: Option(Nat)) -> Holds(corners(s) <= 4 && 0 < size(o))",
            "(s: Shape, o: Option(Nat)) -> Holds(corners(s) <= 4 && 1 < size(o))",
        ),
        (
            "(s: Shape, x: Nat, h: Holds(x <= 3)) -> Holds(corners(s) + x <= 7)",
            "(s: Shape, x: Nat, h: Holds(x <= 4)) -> Holds(corners(s) + x <= 7)",
        ),
        (
            "(s: Shape, h: Holds(flat(s))) -> Holds(corners(s) <= 2)",
            "(s: Shape, h: Holds(flat(s))) -> Holds(corners(s) <= 1)",
        ),
    ] {
        proved(&fill!("def f${holds} => prove();", holds));
        refused(&fill!("def f${fails} => prove();", fails));
    }
}

/// A conjunction opens the cases of each half and not those of one in the cases of the other, so four conditions of three cases each are proved within the bound. A half that needs the one before it is taken apart where that holds.
#[test]
fn a_conjunction_is_proved_half_by_half() {
    let four = |last: usize| {
        fill!(
            "def f(a: Shape, b: Shape, c: Shape, d: Shape) -> Holds(corners(a) <= 4 && corners(b) <= 4 && corners(c) <= 4 && corners(d) <= ${last}) => prove();",
            last
        )
    };
    let of = |check: &str| {
        fill!(
            "def f(ss: List(Shape), i: Nat, given: Holds(i < List/length(ss))) -> Holds(${check}(ss, i)) => prove();",
            check
        )
    };

    proved(&four(4));
    refused(&four(3));
    proved(&of("fits"));
    refused(&of("tight"));
}

/// Whether the facts contradict each other is asked in each case, so a claim nothing is read in is proved in one they rule out. In one they do not, it is refused.
#[test]
fn a_case_the_facts_rule_out_is_proved_whatever_is_claimed_there() {
    let claim = |given: &str| {
        fill!(
            "def chosen(s: Shape, c: Bool) -> Bool => match s | dot() => true | _ => c end; def f(s: Shape, c: Bool, given: Holds(${given})) -> Holds(chosen(s, c)) => prove();",
            given
        )
    };

    proved(&claim("corners(s) == 0"));
    refused(&claim("corners(s) <= 2"));
}

/// Two decisions are one where each is shown from the other.
#[test]
fn two_decisions_are_one_where_each_shows_the_other() {
    proved("def f(a: Bool, b: Bool) -> Eq()(a && b, b && a) => prove();");
    proved("def f(x: Nat, y: Nat) -> Eq()(x < y || y <= x, y <= x || x < y) => prove();");
    refused("def f(a: Bool, b: Bool) -> Eq()(a && b, a || b) => prove();");
}

/// A recursion's call is opened where the claim names it, never where a call of it came to it, and no recursion is written: a claim that holds of `k + 1` because it holds of `k` is refused, and is proved by the function its author writes.
#[test]
fn a_claim_that_needs_a_recursion_is_its_authors_to_write() {
    refused("def f(n: Nat) -> Holds(double(n) == 2 * n) => prove();");
    proved(
        "def f(n: Nat) -> Holds(double(n) == 2 * n) => match n | 0 => prove() | k + 1 => let _: Holds(double(k) == 2 * k) = f(k); prove() end;",
    );
}

/// A refused claim is told by the first case it is not shown in: by values where a program takes them, and otherwise by what each value taken apart is there, or the keys it is none of, and what the claim asks for there, its parts by the names the program gives them, `_` where it gives none and nothing else tells of the part, and `false` where it is refuted. Of a conjunction the half not shown is the one a guard is advised for. A call it turns on next that a recursion came to is named, and that no recursion is written. Of a conjunction it is the half not shown that is told, and of a part a case takes apart what the whole is there, as it is of one the program's own pattern left blank.
#[test]
fn a_refused_claim_names_the_case_it_is_not_shown_in() {
    for (declared, said) in [
        (
            "def f(xs: List(Nat)) -> Holds(ends(xs) <= 5) => prove();",
            &["it fails at `xs = [5, .._]`"][..],
        ),
        (
            "def area(s: Shape) -> Nat => match s | dot() => 0 | square(n) => n * n | segment(_, _) => 1 end; def f(s: Shape) -> Holds(area(s) <= 100) => prove();",
            &[
                "it is not shown where `s` is `Shape/square(n)`",
                "there it asks for `n * n <= 100`",
            ],
        ),
        (
            "def f(s: Shape, t: Shape) -> Holds(sides(s) + corners(t) <= 5) => prove();",
            &[
                "it is not shown where `s` is `Shape/square(_)`\n│  and `t` is `Shape/square(_)`\n│  there it computes to `false`\n",
            ],
        ),
        (
            "def f(s: Shape) -> Holds(corners(s) <= 3) => prove();",
            &["it is not shown where `s` is `Shape/square(_)`\n│  there it computes to `false`\n"],
        ),
        (
            "def f(s: Shape) -> Holds(corners(s) * 25 <= 75) => prove();",
            &["it is not shown where `s` is `Shape/square(_)`\n│  there it computes to `false`\n"],
        ),
        (
            "def f(s: Shape) -> Holds(corners(s) != 4) => prove();",
            &["it is not shown where `s` is `Shape/square(_)`\n│  there it computes to `false`\n"],
        ),
        (
            "def f(s: Shape) -> Holds(corners(s) == 0) => prove();",
            &["it is not shown where `s` is `Shape/square(_)`\n│  there it computes to `false`\n"],
        ),
        (
            "def area(s: Shape) -> Nat => match s | dot() => 0 | square(n) => n * n | segment(_, _) => 1 end; def f(s: Shape) -> Holds(corners(s) + area(s) <= 100) => prove();",
            &["it is not shown where `s` is `Shape/square(x)`\n", "x * x"],
        ),
        (
            "def f(t: Shape) -> Holds(corners(t) <= 4 && corners(t) <= 3) => prove();",
            &[
                "its conjunct `corners(t) <= 3` is not proved\n│  it is not shown where `t` is `Shape/square(_)`\n│  there it computes to `false`\n",
                "guard the call with `corners(t) <= 3`",
            ],
        ),
        (
            "def f(ss: List(Shape), i: Nat, given: Holds(i < List/length(ss))) -> Holds(tight(ss, i)) => prove();",
            &["guard the call with `corners("],
        ),
        (
            "def f(x: Nat) -> Holds(toll(x) <= 1) => prove();",
            &["it fails at `x = 3`"],
        ),
        (
            "def pick(b: Bool) -> Nat => match b | true => 1 | false => 2 end; def f(p: (Nat) -> Bool) -> Holds(pick(p(1)) <= 1) => prove();",
            &[
                "it is not shown where `p(1)` is `false`",
                "there it computes to `false`",
            ],
        ),
        (
            "def f(n: Nat) -> Holds(code(n) <= 2) => prove();",
            &["it fails at `n = "],
        ),
        (
            "def wide(n: Nat) -> Nat => match n | 0 => 0 | 7 => 0 | _ => n * n end; def f(n: Nat) -> Holds(wide(n) <= 100) => prove();",
            &[
                "it is not shown where `n` is none of `0`, `7`",
                "there it asks for `n * n <= 100`",
            ],
        ),
        (
            "def f(n: Nat) -> Holds(double(n) == 2 * n) => prove();",
            &[
                "it is not shown where `n` is `k + 1`",
                "it turns on `double(k)` next, which the search opens no further",
                "it may take a recursion, which the search never writes",
            ],
        ),
        (
            "def f(a: Bool, b: Bool) -> Eq()(a && b, a || b) => prove();",
            &["it is not shown that `a && b` follows from `a || b`"],
        ),
        (
            "def f(s: Shape) -> Holds(nested(s) <= 2) => prove();",
            &[
                "it is not shown where `s` is `Shape/square(n)`",
                "and `n` is none of `0`, `7`",
                "there it computes to `false`",
            ],
        ),
        (
            "def f(s: Shape) -> Nat => match s | square(_) => told(nested(s) <= 2) | _ => 0 end;",
            &[
                "it is not shown where `s` is `Shape/square(x)`\n│  and `x` is none of `0`, `7`\n│  there it computes to `false`\n",
            ],
        ),
        (
            "def f(s: Shape) -> Nat => match s | square(_) => told(nested(s) <= 1) | _ => 0 end;",
            &["it is not shown where `s` is `Shape/square(7)`\n│  there it computes to `false`\n"],
        ),
        (
            "def held(o: Option(Shape)) -> Nat => match o | none() => 1 | some(s) => nested(s) end; def f(o: Option(Shape)) -> Nat => match o | some(square(_)) => told(held(o) <= 1) | _ => 0 end;",
            &[
                "it is not shown where `o` is `Option/some(Shape/square(7))`\n│  there it computes to `false`\n",
            ],
        ),
        (
            "def f(s: Shape, x: Nat) -> Holds(corners(s) <= 4 && x <= 3) => prove();",
            &["its conjunct `x <= 3` is not proved", "it fails at `x = 4`"],
        ),
        (
            "def f(s: Shape, t: Shape) -> Holds(corners(s) <= 4 && corners(t) <= 3) => prove();",
            &[
                "its conjunct `corners(t) <= 3` is not proved\n│  it is not shown where `t` is `Shape/square(_)`\n│  there it computes to `false`\n",
                "guard the call with `corners(t) <= 3`",
            ],
        ),
    ] {
        let refusal = refused(declared);
        for said in said {
            assert!(refusal.contains(said), "`{said}`: {refusal}");
        }
        // What is told is what its author could write, and `?` is what they write for a goal.
        assert!(!refusal.contains('?'), "{refusal}");
        // The matches are the compiler's, so no test of one is told as a guard of the program's.
        assert!(
            !refusal.contains("a guard, ") && !refusal.contains("a guard that failed"),
            "{refusal}"
        );
    }
}

/// A claim that would open more cases than one may is told so, and by no case and no value: nothing was found out. One of as many values that fails in a case met first is told by the case.
#[test]
fn a_claim_of_too_many_cases_is_told_so() {
    let claim = |most: usize| {
        let binders = (0..10)
            .map(|at| fill!("s${at}: Shape", at))
            .collect::<Vec<_>>()
            .join(", ");
        let sum = (0..10)
            .map(|at| fill!("corners(s${at})", at))
            .collect::<Vec<_>>()
            .join(" + ");

        fill!(
            "def f(${binders}) -> Holds(${sum} <= ${most}) => prove();",
            binders,
            sum,
            most
        )
    };

    let refusal = refused(&claim(40));
    assert!(
        refusal.contains("the search for a proof ran out of its bound of 64 cases")
            && !refusal.contains("it is not shown where")
            && !refusal.contains("fails at"),
        "{refusal}"
    );
}

/// Cases that run out of what they may spend are told of the half they were on, and never of one they proved before it, which the search made ahead of them had stopped at.
#[test]
fn cases_that_run_out_are_told_of_the_half_they_were_on() {
    let claim = |conjuncts: &str| {
        program(&fill!(
            "def f(t: Shape, a: Shape, b: Shape, c: Shape) -> Holds(${conjuncts}) => prove();",
            conjuncts
        ))
    };
    let first = "corners(t) <= 4";
    let second = "corners(a) + corners(b) + corners(c) <= 12";
    let both = claim(&[first, second].join(" && "));

    typecheck(&both).unwrap_or_else(|refusal| panic!("{refusal}"));
    typecheck_within(100_000, &claim(first)).unwrap_or_else(|refusal| panic!("{refusal}"));
    let refusal = typecheck_within(100_000, &both).expect_err("the cases run out");
    for said in [
        "undischarged bound",
        "its conjunct `corners(a) + corners(b) + corners(c) <= 12` is not proved\n",
        "the search was run again with the claim taken by cases\n│  that one ran out of its 10000 units\n",
        "guard the call with `corners(a) + corners(b) + corners(c) <= 12`\n",
    ] {
        assert!(refusal.contains(said), "`{said}`: {refusal}");
    }
    assert!(
        !refusal.contains("`corners(t) <= 4`") && !refusal.contains('?'),
        "{refusal}"
    );
}

/// A match on what is private to its author is not written for them: the claim is refused outside the module that holds the field and proved within it.
#[test]
fn a_claim_is_taken_apart_by_no_field_its_author_may_not_read() {
    let source = |[inside, outside]: [&str; 2]| {
        r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{Holds}
        mod Box {
            use /std/{Nat, Bool, prove}
            use /std/Bool/{Holds}
            pub struct Box: Type { full: Bool }
            pub def shown(b: Box) -> Bool => match b.full | true => true | false => true end;
            INSIDE
        }
        OUTSIDE
        /std/print("")
        "#
        .replace("INSIDE", inside)
        .replace("OUTSIDE", outside)
    };
    let claim = "def f(b: /Box/Box) -> Holds(/Box/shown(b)) => prove();";

    typecheck(&source([claim, ""])).unwrap_or_else(|refusal| panic!("{refusal}"));
    let refusal = error(&source(["", claim]));
    assert!(refusal.contains("undischarged bound"), "{refusal}");
}
