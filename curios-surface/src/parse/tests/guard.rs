//! Guards after an arm's patterns, and a match with no head.

use {
    crate::*,
    crate::{SYNTAX, parse::test_support::*},
    curios_common::{Plicity, Sign},
};

// An arm writes its guards after its alternatives, each after a comma: a condition, or `let pattern = value`.
#[test]
fn an_arm_writes_guards_after_its_patterns() {
    let term = "match o | some(n), n > 1, let some(m) = f(n) => m | _ => 0 end"
        .parse::<Term>()
        .unwrap();
    let Subterm::Match(matched) = term.as_subterm() else {
        panic!("expected a match, got {}", term.printed(&SYNTAX));
    };
    let [Guard::Holds(condition), Guard::Binds { pattern, value }] =
        matched.arms[0].guards.as_slice()
    else {
        panic!(
            "expected a condition and a bind, got {}",
            term.printed(&SYNTAX)
        );
    };

    assert_eq!(condition.printed(&SYNTAX).to_string(), "n > 1");
    assert_eq!(
        pattern.pattern,
        MatchPattern::Variant {
            tag: "some".into(),
            args: vec![(Plicity::Explicit, Nested::Slot(Slot::Binder("m".into())))],
        }
    );
    assert_eq!(value.printed(&SYNTAX).to_string(), "f(n)");
    assert!(matched.arms[1].guards.is_empty());
}

// A bar right after `match` is what tells a match with no head from a headed one: its arms are guards alone, and a default closes them.
#[test]
fn a_match_with_no_head_is_its_guards_and_its_default() {
    let term = "match | p => 1 | let some(x) = o, x > 0 => x | _ => 3 end"
        .parse::<Term>()
        .unwrap();
    let Subterm::HeadlessMatch(headless) = term.as_subterm() else {
        panic!(
            "expected a match with no head, got {}",
            term.printed(&SYNTAX)
        );
    };

    assert_eq!(headless.arms.len(), 2);
    assert_eq!(headless.arms[0].guards, vec![Guard::Holds(name("p"))]);
    assert_eq!(headless.arms[1].guards.len(), 2);
    assert_eq!(headless.default, num_lit(3, Sign::Unmarked));
}

// A bind guard's pattern may hold what no term does, `_`, and its value is an operand, so a tuple of names standing before the arm's `=>` is a tuple and no lambda's parameters.
#[test]
fn a_bind_guard_reads_a_pattern_no_term_spells_and_a_tuple_value() {
    for source in [
        "match | let some(_) = o => 0 | _ => 1 end",
        "match | let (some(x), some(y)) = (o, p) => x + y | _ => 1 end",
        "match | let (some(x), _) = ((o), p) => x | _ => 1 end",
        "match | _ready => 1 | _ => 2 end",
    ] {
        assert!(source.parse::<Term>().is_ok(), "{source:?}");
    }
}

// A condition may begin with a qualified name, which a pattern would refuse as a constructor's: a bind opens with `let`, so a guard without one is read by the term grammar alone.
#[test]
fn a_condition_may_begin_with_a_qualified_name() {
    for source in [
        "match\n| /std/Nat/lt(a, b) => 1\n| _ => 0\nend",
        "match | Option/is_some(o) => 1 | _ => 0 end",
        "match o | some(n), Nat/lt(n, 2) => 1 | _ => 0 end",
    ] {
        assert!(source.parse::<Term>().is_ok(), "{source:?}");
    }
}

// A match with no head may be its default alone.
#[test]
fn a_match_with_no_head_may_be_its_default_alone() {
    assert_eq!(
        "match\n| _ => 0\nend".parse::<Term>().unwrap(),
        Subterm::HeadlessMatch(HeadlessMatch {
            arms: Vec::new(),
            default: num_lit(0, Sign::Unmarked),
        })
        .into()
    );
}

// A match with no head ends with its default, and one that closes without it is refused by that rule, at the `end` standing in its place.
#[test]
fn a_match_with_no_head_and_no_default_is_refused_by_name() {
    for source in ["match | n > 2 => 1 end", "match | let some(x) = o => x end"] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("a `match` with no head ends with a default arm")
                && report.contains("write `| _ => …` before `end`"),
            "{source:?} reported {report}"
        );
        assert!(report.contains(" ^^^\n"), "{source:?} reported {report}");
    }
}

// A malformed guard reports the guard, not a default the reader never wrote: a term followed by another is a missing `=>`, and a bind's pattern the grammar refuses by name is the diagnosis, as a match arm's is.
#[test]
fn a_malformed_guard_reports_the_guard() {
    for (source, expected) in [
        (
            "match\n| let some(v) = key v\n| _ => 0\nend",
            "obtained: `v`\n│  expected: `=>`",
        ),
        (
            "match\n| true 1\n| _ => 0\nend",
            "obtained: `1`\n│  expected: `=>`",
        ),
        (
            "match\n| let Option/some(v) = key => v\n| _ => 0\nend",
            "a pattern names a constructor without its path",
        ),
        (
            "match o\n| some(v), let Option/some(w) = v => w\n| _ => 0\nend",
            "a pattern names a constructor without its path",
        ),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(report.contains(expected), "{source:?} reported {report}");
    }
}

// A guard takes no alternatives: the grammar writes no bar inside one, so a bar after a bind's pattern is refused where it stands, and told what to write.
#[test]
fn a_guard_written_with_alternatives_is_refused_at_its_bar() {
    for (source, at) in [
        (
            "match\n| let some(0) | some(1) = o => 1\n| _ => 0\nend",
            "[error] 2:15",
        ),
        (
            "match\n| ready, let some(0) | some(1) = o => 1\n| _ => 0\nend",
            "[error] 2:22",
        ),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("a guard's `let` takes one pattern")
                && report.contains("write an arm for each pattern"),
            "{source:?} reported {report}"
        );
        assert!(report.contains(at), "{source:?} reported {report}");
    }
}

// A bind opens with `let`, so a `=` after a guard's term is refused where it stands and told both things it can be: a bind written without its `let`, and a comparison written with one `=`, which read as a bind would pass for every value.
#[test]
fn a_guards_equals_without_let_is_refused_where_it_stands() {
    for (source, at) in [
        ("match | some(x) = o => x | _ => 0 end", "[error] 1:17"),
        (
            "match o | some(n), some(m) = f(n) => m | _ => 0 end",
            "[error] 1:28",
        ),
        ("match n | m, n + 1 = m => 1 | _ => 0 end", "[error] 1:20"),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("a guard's `=` binds only after `let`")
                && report.contains("a comparison is written `==`"),
            "{source:?} reported {report}"
        );
        assert!(report.contains(at), "{source:?} reported {report}");
    }
}

// A condition with a slip of its own is told that slip by the term grammar, and never the advice of a pattern grammar it was not written in: a pattern is read only after `let`.
#[test]
fn a_condition_with_a_slip_is_told_its_own_slip() {
    for source in [
        "match n | m, Nat/in_range(m, 1 9) => 1 | _ => 0 end",
        "match n | m, m + n == Nat/gcd(m 2) => 1 | _ => 0 end",
        "match y | y, 0.5 < pick(y 1.0) => 1 | _ => 0 end",
        "match ys | ys, [pick(1 2)] == ys => 1 | _ => 0 end",
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("two terms stand side by side with nothing that joins them"),
            "{source:?} reported {report}"
        );
        for advice in [
            "a pattern names a constructor without its path",
            "a successor pattern's step is a numeral",
            "a floating-point literal is no pattern",
        ] {
            assert!(!report.contains(advice), "{source:?} reported {report}");
        }
    }
}

// A hole in a condition is refused where it stands, in the term grammar's words: a condition is read as a term through to its end, so nothing of it is told at the arm's arrow.
#[test]
fn a_hole_in_a_condition_is_refused_where_it_stands() {
    let report = "match ys | ys, has(ys, _) => 1 | _ => 0 end"
        .parse::<Term>()
        .unwrap_err()
        .format();
    assert!(
        report.contains("obtained: `_`") && report.contains("[error] 1:24"),
        "{report}"
    );
}

// Guards and a match with no head print back as they are written.
#[test]
fn guards_round_trip() {
    for source in [
        "match o | some(n), n > 1 => n | _ => 0 end",
        "match | p => 1 | let some(x) = o, x > 0 => x | _ => 3 end",
        "match | let (some(x), some(y)) = (o, p) => x + y | _ => 1 end",
        "match | _ => 0 end",
        "match | a <= b => x | _ => y end",
        "match | let cons(h, t) = xs => h | ready => 1 | _ => 0 end",
    ] {
        let term = source.parse::<Term>().unwrap();
        assert_eq!(term.printed(&SYNTAX).to_string(), source);
    }
}
