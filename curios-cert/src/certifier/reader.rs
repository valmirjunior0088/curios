//! A reader of certified terms: the certifier's own judgments, for a walk that reads a term this certifier accepted — erasure — and decides nothing of it.
//!
//! **Every entry is a judgment the certifier already makes.** Reduction to a head, as a judgment that takes a value apart reads it ([`Reader::head`]), a term's type ([`infer`]), which half a value of a type is in ([`erased_half`]), an arm entered as its check entered it ([`Reader::arm`]), the binders, the frame bracket, the lookups, the budget and what was read. No entry adds a rule, so a reader reads a type by the reduction that accepted the term, in the environment the walk that certified it built.
//!
//! **One entry asks what no judgment does, and decides nothing by it**: whether the facts of the arms a reader stands in contradict ([`Reader::contradicts`]). The certifier types a term where it stands and a reader asks the sort of that type there, which in an arm no run enters may be none.
//!
//! **A reader records nothing of the walk that certified.** Inside [`Certifier::read`] no call is recorded, so what a group's descent is read off stays the certification's own. What its lookups and reductions read is noted as any judgment's is, for the reader to take ([`Reader::take_reads`]).

#[cfg(test)]
mod tests;

#[cfg(any(test, feature = "test-support"))]
mod test_support;

use {
    super::{Arm, Certifier, enter},
    crate::{Error, erased_half, infer},
    curios_analysis::{ArmHeads, Erased, arm_heads},
    curios_core::{
        Cost, Free, Global, InductDecl, Reads, ReduceError, Reducer, StructDecl, Term,
        UniverseContext,
    },
};

/// The certifier, read through: what a reader of its certified terms may ask of it.
pub struct Reader<'k, 's> {
    certifier: &'k mut Certifier<'s>,
}

impl<'s> Certifier<'s> {
    /// Run `read` over a reader of this certifier's terms, recording no call while it reads.
    ///
    /// **What it typed is remembered while it reads, and for no walk after it**, the typings going where the outermost read ends (`Memos::discard_typings`), as a refused walk's do; inside it the reader keeps the memo that types a shared term once.
    pub fn read<T>(&mut self, read: impl FnOnce(&mut Reader<'_, 's>) -> T) -> T {
        let outer = self.calls.hold_for_reading(true);
        let outcome = read(&mut Reader { certifier: self });
        self.calls.hold_for_reading(outer);
        if !outer {
            self.memos.discard_typings();
        }

        outcome
    }
}

impl<'s> Reader<'_, 's> {
    /// A binder no term in hand names.
    pub fn fresh(&self, hint: Option<&str>) -> Free {
        self.certifier.fresh(hint)
    }

    /// Charge `cost` to the certifier's budget.
    pub fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        self.certifier.spend(cost)
    }

    /// The whole budget again, as a declaration's judgment starts on ([`Certifier::restore_budget`]).
    pub fn restore_budget(&mut self) {
        self.certifier.restore_budget();
    }

    /// Assume the constraints `universes` states, as the certifier assumes a declaration's before it judges the declaration at each assignment of its sorts ([`Certifier::assume_universes`]).
    pub fn assume_universes(&mut self, universes: &UniverseContext) {
        self.certifier.assume_universes(universes);
    }

    /// Run `read` in a frame of its own: every binder it opens and every case it puts in force is retracted when it returns, as the certifier's every judgment brackets its own (`Certifier::scoped`).
    pub fn scoped<T>(&mut self, read: impl FnOnce(&mut Reader<'_, 's>) -> T) -> T {
        self.certifier
            .scoped(|certifier| read(&mut Reader { certifier }))
    }

    /// Open a binder that stands for nothing at `type_` ([`Certifier::assume`]).
    pub fn assume(&mut self, name: &Free, type_: &Term) {
        self.certifier.assume(name, type_);
    }

    /// Open a binder that stands for `value`, which has `type_`, as a `let` binds it (`Certifier::bind`).
    pub fn bind(&mut self, name: &Free, type_: &Term, value: &Term) {
        self.certifier.bind(name, type_, value);
    }

    /// `term` reduced to its head as a judgment that takes it apart reads it ([`Reducer::reduce_forced`]): a recursive call unfolded where it is productive, as typing reads a scrutinee's type or a function's, and a call reduction keeps as written read as the stuck `match` its unfolding is ([`Reducer::unfold_kept`]), since a reader takes a value apart and never a spelling.
    pub fn head(&mut self, term: &Term) -> Result<Term, ReduceError> {
        let head = self.certifier.reduce_forced(term.clone())?;
        self.certifier.unfold_kept(head)
    }

    /// The type of `term` ([`infer`]), a type former's being its sort.
    pub fn infer(&mut self, term: &Term) -> Result<Term, Error> {
        infer(self.certifier, term)
    }

    /// Which half a value of `type_` is in — a proof, a type, or neither, `None` — by what erasure deletes, off the type's sort (`erased_half`).
    pub fn erased(&mut self, type_: &Term) -> Result<Option<Erased>, Error> {
        erased_half(self.certifier, type_)
    }

    /// Whether the facts of the arms this reader stands in contradict, so that no run comes here (`Certifier::contradicts`): what a reader asks where a type the certifier accepted is refused a sort. Asked on a whole budget of its own, as the walk that certified never asked it.
    pub fn contradicts(&mut self) -> Result<bool, Error> {
        self.certifier.on_a_whole_budget(Certifier::contradicts)
    }

    /// The formers the weak-head form of `type_` can be, with nothing run, as the analyses both checkers share read them ([`arm_heads`]).
    pub fn arm_heads(&self, type_: &Term) -> Option<ArmHeads> {
        arm_heads(&*self.certifier, type_)
    }

    /// Run `read` in `arm` of an elimination of `scrutinee` at `goal`, its payload under `binders`, as the arm was checked (`enter`), handing it the goal the arm's body was checked at. `None` where no value takes the arm: one the certifier typed nothing of, or, where `withdrew` says that judging the item withdrew a refused arm ([`Certification::withdrew`](curios_core::Certification::withdrew)), one it may have withdrawn, asked on a whole budget of its own. A question that outruns that budget is refused as exhausted, and the arm is not read.
    ///
    /// The one way into an arm: the certifier enters it here too, so a reader stands under all the check stood under and under nothing else.
    pub fn arm<T>(
        &mut self,
        scrutinee: &Term,
        goal: &Term,
        arm: Arm<'_>,
        binders: &[Free],
        withdrew: bool,
        read: impl FnOnce(&mut Reader<'_, 's>, &Term) -> T,
    ) -> Result<Option<T>, Error> {
        let (scrutinee, goal) = (
            self.certifier.by_value(scrutinee),
            self.certifier.by_value(goal),
        );

        enter(
            self.certifier,
            &scrutinee,
            &goal,
            arm,
            binders,
            withdrew,
            |certifier, goal| Ok(read(&mut Reader { certifier }, goal)),
        )
    }

    /// The `induct` declaration `name`, noted as read.
    pub fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        self.certifier.induct_decl(name)
    }

    /// The `struct` declaration `name`, noted as read.
    pub fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        self.certifier.struct_decl(name)
    }

    /// What the reader's lookups and reductions have read since the last take.
    pub fn take_reads(&mut self) -> Reads {
        self.certifier.take_reads()
    }
}
