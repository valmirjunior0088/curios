//! The compiler's walks over a pattern, each called directly: beneath a stage's own segment a walk with no bracket may have room enough.

use {super::*, crate::elaborate::test_support::context};

/// `leaf` in twenty thousand tuples of one field.
fn deep(leaf: LoweredPattern) -> LoweredPattern {
    (0..20_000).fold(leaf, |below, _| {
        LoweredPattern::Tuple(vec![(None, Subpattern::from(below))])
    })
}

#[test]
fn a_pattern_nested_twenty_thousand_deep_is_weighed_and_read() {
    let mut context = context();
    let (blank, case) = (
        deep(LoweredPattern::WILDCARD),
        deep(LoweredPattern::Bool(true)),
    );

    assert_eq!((refutations(&blank), refutations(&case)), (0, 1));
    assert!(instance(&context, &case, &blank));
    assert!(!instance(&context, &blank, &case));
    assert!(Unfailing::of(&case).is_none());

    let matrix = Matrix {
        head: Lowered::free_var(&Free::local(0, None)),
        arms: vec![Arm {
            alternatives: vec![Row::new(
                blank,
                Vec::new(),
                Scope::constant(Many(0), Lowered::tuple(Vec::<Lowered>::new())),
                WrittenAt::default(),
            )],
        }],
    };
    let term = Lowered::matrix(matrix.clone());
    let births = context.mark_births();
    let compiler = Compiler::over(&mut context, &matrix, &term, Mode::Infer, births);
    let pattern =
        Unfailing::of(compiler.row(0).pattern()).expect("a `_` in tuples takes nothing apart");
    compiler.unfailing(&mut context, 0, &pattern).unwrap();
}
