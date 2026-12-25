//! A type former's weak-head step, which reduces nothing of its operand.

use {
    crate::reduce::intrinsic::test_support::*,
    crate::{test_support::*, *},
    std::rc::Rc,
};

/// A strategy that refuses every reduction it is asked for, so a step that asks one fails.
struct Refusing;

impl Reducer for Refusing {
    fn member(&self, _name: &Global, _universes: &Universes) -> Option<Member> {
        None
    }

    fn unfold_kept(&mut self, _term: Term) -> Result<Term, ReduceError> {
        Err(ReduceError::Universe(UniverseError::OffsetOverflow))
    }

    fn reduce(&mut self, _term: Term) -> Result<Term, ReduceError> {
        Err(ReduceError::Universe(UniverseError::OffsetOverflow))
    }

    fn reduce_forced(&mut self, _term: Term) -> Result<Term, ReduceError> {
        Err(ReduceError::Universe(UniverseError::OffsetOverflow))
    }

    fn spend(&mut self, _cost: Cost) -> Result<(), ReduceError> {
        Err(ReduceError::Universe(UniverseError::OffsetOverflow))
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        fresh(hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        None
    }

    fn equations_in_force(&self) -> bool {
        false
    }
}

#[test]
fn a_type_former_is_its_own_weak_head_form_with_its_operand_as_written() {
    // The strategy refuses whatever it is asked, so the step's answer is one that asked nothing of the operand.
    let written = sym(0, "names");
    for former in [
        Intrinsic::ListType(written.clone()),
        Intrinsic::BoxType(written.clone()),
        Intrinsic::IoType(written.clone()),
    ] {
        assert_eq!(
            reduce_intrinsic(&mut Refusing, &former),
            Ok(Subterm::Intrinsic(former.clone()))
        );
    }
}
