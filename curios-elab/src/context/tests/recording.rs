//! What a declaration's record keeps of the types its text settled at.

use {
    crate::{context::test_support::*, *},
    curios_core::{Anchor, Anchored, Build, Extent, Free, Term},
    curios_surface::{Minted, Mints},
    std::rc::Rc,
};

/// A declaration's record keeps the same types wherever its locals began to be numbered, which is above what its lowering minted: the type a written binder was opened at, and the type a written place settled at.
///
/// Mutation-checked: with `recorded` (`curios-elab/src/traces.rs`) answering its argument, both halves of the two records differ.
#[test]
fn a_record_keeps_the_types_it_would_from_another_first_number() {
    let recorded = |started| {
        let mut context = context();
        let [declared, _] = unit_of_two(&mut context);
        let mut minted = Minted::default();
        let mints = Mints {
            binders: started,
            ..Mints::default()
        };
        minted.declare(&Rc::new(mints), [declared]);
        context.seed(&Rc::new(minted));
        context.attempt(&[declared]);
        context.enter_item(Some(declared));

        let [first, second] = ["first", "second"].map(|hint| context.fresh(Some(hint)));
        assert_eq!(first, Free::local(started, None));
        let type_ = Term::apply(Term::free_var(&second), [Term::free_var(&first)]);
        context.open_site(Some(0), &type_, Binding::Slot);
        context.keep_settled([SettledPlace {
            at: Extent {
                anchor: Anchor::of(Anchored::Entry),
                start: 0,
                end: 1,
                stamp: 0,
            },
            type_,
            local: None,
        }]);

        (context.binders_in(&[declared]), context.take_settled())
    };
    let (binders, settled) = recorded(2);

    assert_eq!((binders.len(), settled.len()), (1, 1));
    assert_eq!((binders, settled), recorded(9));
}
