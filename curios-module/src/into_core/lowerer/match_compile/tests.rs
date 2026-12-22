//! The lowering's walks over a pattern, each called directly: beneath a stage's own segment a walk with no bracket may have room enough.

use {
    super::*,
    crate::into_core::{Context, Reach, Scoped, Shared, test_support::syntax},
};

#[test]
fn a_pattern_nested_twenty_thousand_deep_is_lowered() {
    let (table, public, shared) = (Scoped::default(), Scoped::default(), Shared::new());
    let context = Context::new(&table, &public, Reach::over(&[], &[]), &shared, syntax());
    context.begin_declaration();
    let lowerer = Lowerer::new(&context, None);
    let mut written: MatchPattern = MatchPattern::Binder("x".into());
    for _ in 0..20_000 {
        written = MatchPattern::Tuple(vec![MatchPatternField {
            label: None,
            value: written.into(),
        }]);
    }

    assert!(!takes_apart(&written));
    let mut binders = Vec::new();
    let lowered = MatchCompiler::new(&lowerer)
        .pattern(&written, &mut binders)
        .unwrap();
    assert_eq!((binders.len(), lowered.binders()), (1, 1));
}
