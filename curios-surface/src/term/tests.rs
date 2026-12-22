//! Freeing a tree, and comparing two.

use super::*;

/// Freeing a tree descends once per level, so this is what [`Child`]'s drop brackets: a tree as deep as a text can nest is freed on a test thread's stack. Deep enough that a regression is a stack overflow rather than a slow test, and held alone, so every level is freed here rather than shared away.
#[test]
fn a_deep_tree_is_freed_without_overflowing() {
    let mut term: Term = Subterm::Hole(()).into();
    for _ in 0..100_000 {
        term = Subterm::Apply(Apply {
            head: term,
            arguments: Vec::new(),
        })
        .into();
    }

    drop(term);
}

/// So is a pattern, a binder's and an arm's, which nests as deep as the text as well.
#[test]
fn a_deep_pattern_is_freed_without_overflowing() {
    let mut pattern: Pattern = Pattern::Wildcard(Blank::default());
    for _ in 0..100_000 {
        pattern = Pattern::Tuple(TuplePattern {
            fields: vec![PatternField {
                label: None,
                value: pattern.into(),
            }],
            span: None,
        });
    }
    drop(pattern);

    let mut pattern: MatchPattern = MatchPattern::Bool(true);
    for _ in 0..100_000 {
        pattern = MatchPattern::Tuple(vec![MatchPatternField {
            label: None,
            value: pattern.into(),
        }]);
    }
    drop(pattern);
}

/// A pattern is parsed holding a node a level, whatever way it nests: each of these is read and freed twenty thousand levels deep, where copying what is under a level at each level would take the machine's memory.
#[test]
fn a_pattern_nested_twenty_thousand_deep_is_parsed_and_freed() {
    const DEPTH: usize = 20_000;
    let nested = |open: &str, close: &str| {
        [open.repeat(DEPTH), "x".to_string(), close.repeat(DEPTH)].concat()
    };
    for (open, close) in [("(", ", _)"), ("S { ", " }"), ("c(", ")")] {
        let text = format!("let {} = 0; 0", nested(open, close));
        assert!(text.parse::<Term>().is_ok(), "a `let` over `{open}`");
    }
    for (open, close) in [("(", ", _)"), ("S { ", " }"), ("c(", ")"), ("[", "]")] {
        let text = format!("match 0 | {} => 0 end", nested(open, close));
        assert!(text.parse::<Term>().is_ok(), "an arm over `{open}`");
    }
}

/// Two trees are compared a level at a time as one is freed, and nothing shorter than the text bounds them: a term and each pattern nested a hundred thousand deep is one with its like built apart, and none with one that differs at the bottom, on a test thread's stack.
#[test]
fn two_deep_trees_are_compared_without_overflowing() {
    const DEPTH: usize = 100_000;
    let term = |bottom: Subterm<Program>| {
        (0..DEPTH).fold(Term::from(bottom), |head, _| {
            Subterm::Apply(Apply {
                head,
                arguments: Vec::new(),
            })
            .into()
        })
    };
    let binder = |bottom: Pattern| {
        (0..DEPTH).fold(bottom, |value, _| {
            Pattern::Tuple(TuplePattern {
                fields: vec![PatternField {
                    label: None,
                    value: value.into(),
                }],
                span: None,
            })
        })
    };
    let arm = |bottom: MatchPattern| {
        (0..DEPTH).fold(bottom, |value, _| {
            MatchPattern::Tuple(vec![MatchPatternField {
                label: None,
                value: value.into(),
            }])
        })
    };
    let unit = || {
        Pattern::Tuple(TuplePattern {
            fields: Vec::new(),
            span: None,
        })
    };
    let wildcard = || Pattern::Wildcard(Blank::default());

    assert!(term(Subterm::Type) == term(Subterm::Type));
    assert!(term(Subterm::Type) != term(Subterm::Prop));
    assert!(binder(unit()) == binder(unit()));
    assert!(binder(unit()) != binder(wildcard()));
    assert!(arm(MatchPattern::Bool(true)) == arm(MatchPattern::Bool(true)));
    assert!(arm(MatchPattern::Bool(true)) != arm(MatchPattern::Bool(false)));
}
