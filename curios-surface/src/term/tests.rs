//! Freeing a tree.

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
