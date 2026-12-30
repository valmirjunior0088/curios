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

/// Shapes to equate two values of, each for what one of its members is: a number, a number beside a proof of it, a function, a run as long as the member ahead of it says, a value of the type the member ahead of it decides, a truth value beside a structure, a field with no name, and payloads with names and with none.
const SHAPES: &str = r#"
struct Span: pub Type { start: Nat, length: Nat }
struct Low: pub Type { n: Nat, @low: Holds(n <= 5) }
struct Rule: pub Type { run: (Nat) -> Nat, most: Nat }
struct Row: pub Type { width: Nat, cells: List/Sized(Nat, width) }
def Kept(kind: Nat) -> Type => match kind | 0 => Bool | _ + 1 => Nat end;
struct Cell: pub Type { kind: Nat, value: Kept(kind) }
struct Mark: pub Type { on: Bool, span: Span }
struct Most: pub Type { Nat }
induct Pick: pub Type | none() | both(l: Nat, r: Nat) | bare(Nat, Nat) end
"#;

/// Two values of a structure or of a tuple type are one where their fields are, and two built by one constructor where its payloads are, each member shown as a claim of its own, by cases where it takes them, and a proof among them not asked for. A neighbour one member of which differs is refused by the name that reads the member, each it stands in ahead of it.
#[test]
fn two_values_are_one_where_their_members_are() {
    for (holds, fails, said) in [
        (
            "(s: Span, k: Nat) -> Eq()(Span { start = s.start + k - k, length = s.length }, s)",
            "(s: Span, k: Nat) -> Eq()(Span { start = s.start + k, length = s.length }, s)",
            &[
                "the field: `start`",
                "guard the call with `s.start + k == s.start`",
            ][..],
        ),
        (
            "(a: Span, b: Span, h: Holds(a.start == b.start), k: Holds(a.length == b.length)) -> Eq()(a, b)",
            "(a: Span, b: Span, h: Holds(a.start == b.start), k: Holds(a.length <= b.length)) -> Eq()(a, b)",
            &["the field: `length`"],
        ),
        (
            "(a: Low, b: Low, h: Holds(a.n == b.n)) -> Eq()(a, b)",
            "(a: Low, b: Low, h: Holds(a.n <= b.n)) -> Eq()(a, b)",
            &["the field: `n`"],
        ),
        (
            "(r: Rule, k: Nat) -> Eq()(Rule { run = r.run, most = Nat/max(r.most, k) }, Rule { run = r.run, most = Nat/max(k, r.most) })",
            "(r: Rule, k: Nat) -> Eq()(Rule { run = r.run, most = Nat/max(r.most, k) }, r)",
            &["the field: `most`"],
        ),
        (
            "(w: Nat, x: List/Sized(Nat, w), y: List/Sized(Nat, w), h: Eq()(x, y)) -> Eq()(Row { width = w, cells = x }, Row { width = w, cells = y })",
            "(w: Nat, x: List/Sized(Nat, w), y: List/Sized(Nat, w)) -> Eq()(Row { width = w, cells = x }, Row { width = w, cells = y })",
            &["the field: `cells`"],
        ),
        (
            "(k: Nat, x: Nat, y: Nat, h: Holds(x == y)) -> Eq()(Cell { kind = k + 1, value = x }, Cell { kind = k + 1, value = y })",
            "(k: Nat, x: Nat, y: Nat) -> Eq()(Cell { kind = k + 1, value = x }, Cell { kind = k + 1, value = y })",
            &["the field: `value`"],
        ),
        (
            "(a: Mark, b: Mark, h: Holds(a.on == b.on), k: Eq()(a.span, b.span)) -> Eq()(a, b)",
            "(a: Mark, b: Mark, h: Holds(a.on == b.on), k: Holds(a.span.start == b.span.start)) -> Eq()(a, b)",
            &["the field: `span`", "its field: `length`"],
        ),
        (
            "(s: Shape, t: Span) -> Eq()(Mark { on = flat(s) || corners(s) == 4, span = t }, Mark { on = true, span = t })",
            "(s: Shape, t: Span) -> Eq()(Mark { on = flat(s) || corners(s) == 3, span = t }, Mark { on = true, span = t })",
            &[
                "the field: `on`",
                "it is not shown where `s` is `Shape/square(_)`",
                "guard the call with `flat(s) || corners(s) == 3`\n",
            ],
        ),
        (
            "(s: Shape, t: Nat) -> Eq()(Span { start = Nat/min(corners(s), 4), length = t }, Span { start = corners(s), length = t })",
            "(s: Shape, t: Nat) -> Eq()(Span { start = Nat/min(corners(s), 3), length = t }, Span { start = corners(s), length = t })",
            &[
                "the field: `start`",
                "it is not shown where `s` is `Shape/square(_)`",
                "guard the call with `Nat/min(corners(s), 3) == corners(s)`\n",
            ],
        ),
        (
            "(a: Most, b: Most, c: Most) -> Eq()(Most { Nat/max(Nat/max(a.0, b.0), c.0) }, Most { Nat/max(a.0, Nat/max(b.0, c.0)) })",
            "(a: Most, b: Most, c: Most) -> Eq()(Most { Nat/max(Nat/max(a.0, b.0), c.0) }, Most { Nat/max(a.0, b.0) })",
            &["the field: `0`"],
        ),
        (
            "(f: (Nat) -> Nat, a: Nat, b: Nat) -> Eq()((f, Nat/max(a, b)), (f, Nat/max(b, a)))",
            "(f: (Nat) -> Nat, a: Nat, b: Nat) -> Eq()((f, Nat/max(a, b)), (f, a))",
            &["the field: `1`"],
        ),
        (
            "(a: Nat, b: Nat, c: Nat) -> Eq()(Pick/both(Nat/max(a, b), c), Pick/both(Nat/max(b, a), c))",
            "(a: Nat, b: Nat, c: Nat) -> Eq()(Pick/both(Nat/max(a, b), c), Pick/both(a, c))",
            &["the payload: `l`"],
        ),
        (
            "(a: Nat, b: Nat, c: Nat) -> Eq()(Pick/bare(c, Nat/max(a, b)), Pick/bare(c, Nat/max(b, a)))",
            "(a: Nat, b: Nat, c: Nat) -> Eq()(Pick/bare(c, Nat/max(a, b)), Pick/bare(c, a))",
            &["the payload: the 2nd"],
        ),
    ] {
        let claim = |claimed: &str| fill!("${SHAPES} def f${claimed} => prove();", SHAPES, claimed);

        proved(&claim(holds));
        let refusal = refused(&claim(fails));
        for said in ["the two are equal where their ", "not proved: `Eq("]
            .iter()
            .chain(said)
        {
            assert!(refusal.contains(said), "`{said}`: {refusal}");
        }
    }
}

/// Nothing compares two functions, so of a member that is one no guard is advised, in a case or in none, and what is left is to write the proof.
#[test]
fn a_member_nothing_compares_is_advised_no_guard() {
    let claim = |run: &str| {
        fill!(
            "${SHAPES} def either(s: Shape, f: (Nat) -> Nat, g: (Nat) -> Nat) -> (Nat) -> Nat => match s | square(_) => f | _ => g end; def f(s: Shape, q: Rule, r: Rule) -> Eq()(Rule { run = ${run}, most = r.most }, r) => prove();",
            SHAPES,
            run
        )
    };

    proved(&claim("either(s, r.run, r.run)"));
    for (run, said) in [
        ("q.run", "not proved: `Eq("),
        (
            "either(s, q.run, r.run)",
            "it is not shown where `s` is `Shape/square(_)`\n",
        ),
    ] {
        let refusal = refused(&claim(run));
        for said in [
            "the field: `run`\n",
            said,
            "│  write a proof in place of the call",
        ] {
            assert!(refusal.contains(said), "`{said}`: {refusal}");
        }
        assert!(!refusal.contains("guard"), "{refusal}");
    }
}

/// Nor is one advised of a claim that is itself an equation of two functions, in a case of it.
#[test]
fn a_claim_nothing_compares_is_advised_no_guard() {
    let claim = |other: &str| {
        fill!(
            "${SHAPES} def either(s: Shape, f: (Nat) -> Nat, g: (Nat) -> Nat) -> (Nat) -> Nat => match s | square(_) => f | _ => g end; def f(s: Shape, f: (Nat) -> Nat, g: (Nat) -> Nat) -> Eq()(either(s, ${other}, g), g) => prove();",
            SHAPES,
            other
        )
    };

    proved(&claim("g"));
    let refusal = refused(&claim("f"));
    for said in [
        "it is not shown where `s` is `Shape/square(_)`\n",
        "│  write a proof in place of the call",
    ] {
        assert!(refusal.contains(said), "`{said}`: {refusal}");
    }
    assert!(!refusal.contains("guard"), "{refusal}");
}

/// Where neither the two values nor the member not shown are of a type whose `==` has laws, the laws wanted are the member's, which those of the whole rest on, and are told once.
#[test]
fn the_laws_wanted_are_those_of_the_member_not_shown() {
    let claim = |laws: &str| {
        fill!(
            r#"
            use /std/ops/{Eql}
            induct Inner: pub Type | inner(Nat) end
            satisfy Eql(Inner) { .. }
            ${laws}
            struct Outer: pub Type { held: Inner, count: Nat }
            satisfy Eql(Outer) { .. }
            def f(a: Inner, b: Inner, n: Nat) -> Eq()(Outer { held = a, count = n }, Outer { held = b, count = n }) => prove();
            "#,
            laws
        )
    };

    let refusal = refused(&claim(""));
    assert_eq!(
        refusal
            .matches("`==` proves an equation only by its laws")
            .count(),
        1,
        "{refusal}"
    );
    assert!(refusal.contains("Lawful(Inner)`"), "{refusal}");
    assert!(!refusal.contains("Lawful(Outer)`"), "{refusal}");
}

/// A truth value among the members is shown from the other side and the member after it is not, so a refusal of that one says nothing of the two decisions ahead of it.
#[test]
fn a_member_refused_after_a_truth_value_is_told_alone() {
    let claim = |second: &str| {
        fill!(
            "${SHAPES} def f(a: Bool, b: Bool, s: Span, t: Span) -> Eq()(Mark { on = a && b, span = s }, Mark { on = b && a, span = ${second} }) => prove();",
            SHAPES,
            second
        )
    };

    proved(&claim("s"));
    let refusal = refused(&claim("t"));
    assert!(
        refusal.contains("the field: `span`") && !refusal.contains("it is not shown that"),
        "{refusal}"
    );
}

/// Two members at two types have no equation between them. So the claim is refused naming the member, and the one its type names, though that one is itself shown to be one in both. `Eq/cong` over what differs proves the claim.
#[test]
fn a_member_with_no_equation_between_the_two_is_told_by_what_its_type_names() {
    let cells = "Cell { kind = Nat/max(a, b) + 1, value = x }, Cell { kind = Nat/max(b, a) + 1, value = x }";
    for (claimed, member, named) in [
        (
            "(a: Row, b: Row, h: Holds(a.width == b.width)) -> Eq()(a, b)".to_string(),
            "cells",
            "width",
        ),
        (
            fill!("(a: Nat, b: Nat, x: Nat) -> Eq()(${cells})", cells),
            "value",
            "kind",
        ),
    ] {
        let refusal = refused(&fill!(
            "${SHAPES} def f${claimed} => prove();",
            SHAPES,
            claimed
        ));
        for said in [
            fill!("the field: `${member}`", member),
            fill!(
                "its type names `${named}`, which does not compute to one value in both",
                named
            ),
            "write a proof in place of the call".to_string(),
        ] {
            assert!(refusal.contains(&said), "`{claimed}`, `{said}`: {refusal}");
        }
        assert!(
            !refusal.contains("guard the call"),
            "`{claimed}`: {refusal}"
        );
    }
    proved(&fill!(
        "${SHAPES} def f(a: Nat, b: Nat, x: Nat) -> Eq()(${cells}) => Eq/cong((k: Nat) => Cell { kind = k + 1, value = x }, prove(@Eq()(Nat/max(a, b), Nat/max(b, a))));",
        SHAPES,
        cells
    ));
}

/// Where the type's own `==` has its laws, one guard decides the whole, whatever its members' types name, so that is what is told.
#[test]
fn a_member_with_no_equation_is_not_told_where_a_guard_decides_the_whole() {
    let tagged = "
        induct One(n: Nat): pub Type | one() end
        struct Tagged: pub Type { n: Nat, mark: One(n) }
        def same(n: Nat, m: Nat, x: One(n), y: One(m), e: Eq()(n, m)) -> Eq()(Tagged { n = n, mark = x }, Tagged { n = m, mark = y }) =>
            match e | refl() => match x | one() => match y | one() => Eq/refl() end end end;
        satisfy /std/ops/Eql(Tagged) { eql(a, b) => a.n == b.n }
        satisfy /std/ops/Eql/Lawful(Tagged) { eq(a, b, h) => same(a.n, b.n, a.mark, b.mark, prove()), refl(a) => prove() }
    ";
    let refusal = refused(&fill!(
        "${tagged} def f(a: Tagged, b: Tagged) -> Eq()(a, b) => prove();",
        tagged
    ));
    assert!(
        refusal.contains("guard the call with `a == b`") && !refusal.contains("no equation"),
        "{refusal}"
    );
    proved(&fill!(
        "${tagged} def f(a: Tagged, b: Tagged) -> Nat => match a == b | true => let _: Eq()(a, b) = prove(); 1 | false => 0 end;",
        tagged
    ));
}

/// Two constructors build no one value, so such a claim is refused with no member named.
#[test]
fn two_values_of_two_constructors_are_refused_whole() {
    for claimed in [
        "(a: Nat) -> Eq()(Pick/none(), Pick/both(a, a))",
        "(a: Pick, b: Pick) -> Eq()(a, b)",
    ] {
        let refusal = refused(&fill!(
            "${SHAPES} def f${claimed} => prove();",
            SHAPES,
            claimed
        ));
        assert!(
            !refusal.contains("the two are equal where their"),
            "`{claimed}`: {refusal}"
        );
    }
}

/// A value a match answers is matched on once, around the whole: asked of each of its twenty-two fields, this claim would open sixty-six cases.
#[test]
fn a_value_that_waits_on_a_match_is_matched_on_once() {
    let fields = |of: &str| {
        (0..22)
            .map(|at| fill!("f${at}${of}", at, of))
            .collect::<Vec<_>>()
            .join(", ")
    };
    let claim = |equated: &str| {
        fill!(
            "struct Wide: pub Type { ${typed} } def wide(b: Bool, n: Nat) -> Wide => match b | true => Wide { ${built} } | false => Wide { ${built} } end; def f(b: Bool, n: Nat) -> Eq()(wide(b, n), Wide { ${equated} }) => prove();",
            typed = fields(": Nat"),
            built = fields(" = n"),
            equated
        )
    };

    proved(&claim(&fields(" = n")));
    let refusal = refused(&claim(&fields(" = n + 1")));
    assert!(!refusal.contains("ran out of its bound"), "{refusal}");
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

/// Two values of a structure are not shown to be one by fields their author may not read: the claim is refused outside the module that holds them, with no field named, and proved within it.
#[test]
fn two_values_are_told_apart_by_no_field_their_author_may_not_read() {
    let source = |[inside, outside]: [&str; 2]| {
        r#"
        use /std/{Nat, Eq, prove}
        use /std/Bool/{Holds}
        mod Box {
            use /std/{Nat, Eq, prove}
            use /std/Bool/{Holds}
            pub struct Box: Type { held: Nat }
            pub def level(b: Box) -> Nat => b.held;
            INSIDE
        }
        OUTSIDE
        /std/print("")
        "#
        .replace("INSIDE", inside)
        .replace("OUTSIDE", outside)
    };
    let claim = "def f(a: /Box/Box, b: /Box/Box, h: Holds(/Box/level(a) == /Box/level(b))) -> Eq()(a, b) => prove();";

    typecheck(&source([claim, ""])).unwrap_or_else(|refusal| panic!("{refusal}"));
    let refusal = error(&source(["", claim]));
    assert!(
        refusal.contains("undischarged bound") && !refusal.contains("the field: "),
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

/// A claim that waits on no match is proved by the cases of a truth value a fact gives as one of two, one fact after another, whichever of the two the others deny and however the claim is spelled. Facts that have nothing to do with it take no case from it. Where a fact it needs is left out it is refused, and told by no case its author did not write.
#[test]
fn a_claim_is_proved_by_the_cases_of_what_a_fact_gives_as_one_of_two() {
    let claim = |facts: &str, answer: &str, body: &str| {
        fill!(
            "def f(a: Bool, b: Bool, c: Bool, x: Nat, g: (Nat) -> Bool, ${facts}) -> ${answer} => ${body};",
            facts,
            answer,
            body
        )
    };
    let unrelated = (0..12)
        .map(|at| fill!("u${at}: Holds(g(${at}) || c)", at))
        .collect::<Vec<_>>()
        .join(", ");

    for (facts, answer) in [
        ("p: Holds(a || b), q: Holds(Bool/not(a))", "Holds(b)"),
        ("p: Holds(a || b), q: Holds(Bool/not(b))", "Holds(a)"),
        (
            "p: Holds(a || b), q: Holds(Bool/not(a) || c), r: Holds(Bool/not(b) || c)",
            "Holds(c)",
        ),
        (
            "p: Holds(a || x <= 5), q: Holds(Bool/not(a) || x <= 5)",
            "Holds(x <= 5)",
        ),
        ("p: Holds(x < 3 || b), q: Holds(3 <= x)", "Holds(b)"),
        (
            "p: Holds(a || b), q: Holds(Bool/not(a)), r: Holds(Bool/not(b))",
            "Bool/False",
        ),
        (
            &fill!(
                "${unrelated}, p: Holds(a || b), q: Holds(Bool/not(a))",
                unrelated
            ),
            "Holds(b)",
        ),
    ] {
        proved(&claim(facts, answer, "prove()"));
    }
    proved(&claim(
        "p: Holds(g(x) || c), q: Holds(Bool/not(c))",
        "Holds(g(x))",
        "let d = g(x); let r: Holds(d) = prove(); r",
    ));

    // The claim speaks of what a fact chooses between once what an arm solved, or what an equation holds, is put in the one or the other.
    let solved = |claimed: &str| {
        fill!(
            "def f(g: (Nat) -> Bool, c: Bool, y: Nat, p: Holds(g(y) || c), q: Holds(Bool/not(c))) -> Nat => match y | 0 => 0 | k + 1 => let _: Holds(g(${claimed})) = prove(); 0 end;",
            claimed
        )
    };
    proved(&solved("k + 1"));
    refused(&solved("k"));
    let held = |claimed: &str| {
        fill!(
            "def f(g: (Nat) -> Bool, c: Bool, y: Nat, z: Nat, e: Eq()(y, z + 3), p: Holds(g(z + 3) || c), q: Holds(Bool/not(c))) -> Holds(g(${claimed})) => prove();",
            claimed
        )
    };
    proved(&held("y"));
    refused(&held("z"));

    // A side that is false as it stands is spoken of by nothing else, and by no need of it.
    let alone = |side: &str| {
        fill!(
            "def f(x: Nat, y: Nat, c: Bool, p: Holds(${side} || c)) -> Holds(c) => prove();",
            side
        )
    };
    for side in ["(5 < x && x < 3)", "x + y < x", "5 <= x % 5"] {
        proved(&alone(side));
    }
    refused(&alone("(5 < x && x < 9)"));
    proved(
        "struct In: Type { n: Nat, ok: Holds(n < 3) } struct Out: Type { inner: In } def f(b: Out, c: Bool, p: Holds(5 < b.inner.n || c)) -> Holds(c) => prove();",
    );

    // Neither decision stands in the other fact as it is written: one is what a call there computes to.
    proved(
        "def picked(x: Nat, g: (Nat) -> Bool) -> Nat => match g(x) | true => 1 | false => 2 end; def f(c: Bool, x: Nat, g: (Nat) -> Bool, p: Holds(g(x) || c), q: Holds(picked(x, g) == 2)) -> Holds(c) => prove();",
    );

    for (facts, answer) in [
        ("p: Holds(a || b), q: Holds(Bool/not(c))", "Holds(b)"),
        ("p: Holds(a || b), q: Holds(Bool/not(a) || c)", "Holds(c)"),
        ("p: Holds(a || x <= 5)", "Holds(x <= 5)"),
    ] {
        let refusal = refused(&claim(facts, answer, "prove()"));
        assert!(
            !refusal.contains("it is not shown where") && !refusal.contains("taken by cases"),
            "{refusal}"
        );
    }
}

/// The cases tried of what the facts give as one of two are a claim's own 64. Beside each fact here stands one that speaks of it and proves nothing, or it would take no case. Where they run out its refusal is the one it had, and says beside it what they ran out of.
#[test]
fn a_claim_whose_facts_give_too_many_cases_is_told_so_beside_its_refusal() {
    let claim = |others: usize| {
        let others = (0..others)
            .map(|at| {
                fill!(
                    "u${at}: Holds(g(x + ${at}) || c), w${at}: (Holds(g(x + ${at}))) -> Holds(c)",
                    at
                )
            })
            .collect::<Vec<_>>()
            .join(", ");

        fill!(
            "def f(a: Bool, c: Bool, x: Nat, g: (Nat) -> Bool, ${others}, p: Holds(a || x <= 5), q: Holds(Bool/not(a) || x <= 5)) -> Holds(x <= 5) => prove();",
            others
        )
    };

    proved(&claim(4));
    let refusal = refused(&claim(5));
    assert!(
        refusal.contains("the search was run again with the claim taken by cases\n│  that one ran out of its bound of 64 cases\n")
            && !refusal.contains("the search for a proof ran out of its bound")
            && !refusal.contains("it is not shown where"),
        "{refusal}"
    );
}

/// What a list in order says of the list past its first element is proved in each case of what is left, by the recursion's call on the whole. The converse, which is false, is refused.
#[test]
fn a_claim_on_what_is_left_follows_from_the_fact_on_the_whole() {
    let claim = |held: &str, claimed: &str| {
        fill!(
            "def sorted(xs: List(Nat)) -> Bool => match xs | [] | [_] => true | [a, b, ..rest] => a <= b && sorted([b, ..rest]) end; def f(x: Nat, rest: List(Nat), held: Holds(sorted(${held}))) -> Holds(sorted(${claimed})) => prove();",
            held,
            claimed
        )
    };

    proved(&claim("[x, ..rest]", "rest"));
    refused(&claim("rest", "[x, ..rest]"));
}

/// A match inside a claim on what is one half of a guard is decided by that half.
#[test]
fn a_half_of_a_guard_decides_a_match_inside_a_claim() {
    let claim = |least: &str| {
        fill!(
            "def pick(b: Bool) -> Nat => match b | true => 1 | false => 0 end; def f(ok: (Nat) -> Bool, x: Nat) -> Nat => match x != 0 && ok(x) | true => let _: Holds(${least} <= pick(ok(x))) = prove(); 1 | false => 0 end;",
            least
        )
    };

    proved(&claim("1"));
    refused(&claim("2"));
}

/// A match on an equation says what its value is once the equation's two sides are one, so a claim that waits on one is proved in its one arm. The fact it is on is not put into the type the match is at, which its proof would no longer be of. A claim that fails in the arm is refused.
#[test]
fn a_claim_that_waits_on_an_equation_is_proved_in_its_one_arm() {
    let claim = |right: &str| {
        fill!(
            "def f(a: Nat, b: Nat, p: Eq()(a, b), v: Nat) -> Eq()(match p | refl() => v end, ${right}) => prove();",
            right
        )
    };

    proved(&claim("v"));
    refused(&claim("v + 1"));
}
