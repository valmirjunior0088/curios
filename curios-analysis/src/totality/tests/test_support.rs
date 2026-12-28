//! What the suites of `totality` share: the matrices and shapes they compose.

use {
    crate::{HeldHeads, Reducts, totality::*},
    curios_core::{
        Applications, CallMatrix, Free, Global, InductDecl, Member, Polarity, RecursionAt, Size,
        StructDecl, Term, Universes, Variance,
    },
    std::cell::Cell,
};

/// An [`Driver`] that reduces nothing, for the two probes below that build a [`Walk`] by hand.
///
/// Not a checker and not a mock of one. Those probes assert *traversal* structure — that a peeled prefix keeps its binder tail, and that a deep body walks to its bottom on the default test stack — over fixtures already in normal form, so "reduce to weak-head normal form" is the identity on every term they contain. Anything that needed real reduction would be asking a typing question, and those live under `tests/driven/`, driven by the actual certifier.
///
/// They cannot be integration tests: [`Walk`] is an internal whose fields they set directly, and making it constructible from outside would mean publishing every one of them.
#[derive(Default)]
pub struct Unreducing {
    pub minted: Cell<u32>,
    /// The summary a probe files for each definition it names, as a checker's record states one ([`Driver::applications`]).
    pub filed: Vec<(Global, Applications)>,
}

impl Driver for Unreducing {
    type Error = std::convert::Infallible;

    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn force(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(term.clone())
    }

    fn force_graded(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(term.clone())
    }

    fn reduce_graded(&mut self, term: &Term, _: &mut Reducts) -> Result<Term, Self::Error> {
        Ok(term.clone())
    }

    fn reduce_written(&mut self, type_: &Term, _: &mut Reducts) -> Result<Term, Self::Error> {
        Ok(type_.clone())
    }

    fn assumption(&self, _: &Free) -> Option<&Term> {
        None
    }

    fn is_local(&self, _: &Free) -> bool {
        false
    }

    fn fresh(&mut self, hint: Option<&str>) -> Free {
        let index = self.minted.get();
        self.minted.set(index + 1);
        Free::local(1_000 + u64::from(index), hint)
    }

    fn unfold(&self, _: &Free) -> Option<&Term> {
        None
    }

    fn body(&self, _: &Global) -> Option<&Term> {
        None
    }

    fn induct_decl(&self, _: &Global) -> Option<&InductDecl> {
        None
    }

    fn struct_decl(&self, _: &Global) -> Option<&StructDecl> {
        None
    }

    fn variance(&self, _: &Global, _: usize) -> Variance {
        Variance::Invariant
    }

    fn polarity(&self, _: &Global, _: usize) -> Polarity {
        Polarity::Mixed
    }

    fn judged(&self, _: &Global) -> Result<bool, Self::Error> {
        Ok(false)
    }

    fn applications(&self, name: &Global) -> Option<Applications> {
        self.filed
            .iter()
            .find(|(filed, _)| filed == name)
            .map(|(_, applications)| applications.clone())
    }

    fn refined(&self) -> Vec<(Term, Term)> {
        Vec::new()
    }

    fn universe_floor(&self) -> usize {
        0
    }

    fn of_the_scope(&self, term: &Term) -> bool {
        term.has_local_free()
    }

    fn held_kept(&self, _: &RecursionAt) -> Option<HeldHeads> {
        None
    }

    fn keep_held(&mut self, _: RecursionAt, _: HeldHeads) {}
}

/// One graded call, from member `caller` to member `callee`.
pub fn call(caller: usize, callee: usize, matrix: CallMatrix) -> Call {
    Call {
        caller,
        callee,
        matrix,
    }
}

/// Build a matrix from a row-major grid of size grades.
pub fn matrix(rows: &[&[Size]]) -> CallMatrix {
    let columns = rows.first().map_or(0, |row| row.len());
    let mut matrix = CallMatrix::unknown(rows.len(), columns);
    for (row, grades) in rows.iter().enumerate() {
        for (column, grade) in grades.iter().enumerate() {
            matrix.set(row, column, *grade);
        }
    }

    matrix
}

pub const LESS: Size = Size::Less;

pub const SAME: Size = Size::Same;

pub const NONE: Size = Size::Unknown;
