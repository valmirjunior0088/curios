//! Fixtures the classification's suite reads its terms through: the two reducers a reading is stated under, and the terms it is stated over.
//!
//! Read by the suite beside it and by nothing outside this module.

use {
    curios_core::{
        Build, Cost, Free, Global, Hearing, Intrinsic, Member, Nat, ReduceError, Reducer, Subterm,
        Term, Universes, reduce_intrinsic,
    },
    std::rc::Rc,
};

/// A binder no fixture spells: the suite names its symbols by small indices, so one minted far above them aliases none, and a process-wide counter keeps two openings in one test apart.
fn fresh(hint: Option<&str>) -> Free {
    static MINTED: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1_000_000);

    Free::local(
        MINTED.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
        hint,
    )
}

/// A reducer that reduces nothing, so an atom is the operand as it was written.
pub struct Inert;

impl Reducer for Inert {
    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    /// Unbudgeted: these fixtures are about what a reading decides, and a limit would only decide it a second time.
    fn spend(&mut self, _cost: Cost) -> Result<(), ReduceError> {
        Ok(())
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

/// A reducer that folds intrinsics all the way down, for a reading that must take a rebuilt operation's fold rather than inspect its shape. `reduce_intrinsic` reduces its own operands through this seam, so one pass suffices for the terms the suite builds.
pub struct Folding;

impl Reducer for Folding {
    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        match &*term {
            Subterm::Intrinsic(intrinsic) => Ok(reduce_intrinsic(self, intrinsic)?.into()),
            _ => Ok(term),
        }
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        self.reduce(term)
    }

    fn spend(&mut self, _cost: Cost) -> Result<(), ReduceError> {
        Ok(())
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

pub fn lit(n: u32) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(n as usize)))
}

pub fn sym(index: u32, hint: &'static str) -> Term {
    Term::free_var(&Free::local(u64::from(index), Some(hint)))
}

pub fn add(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::nat_add(left, right))
}
