mod intrinsic;
pub use intrinsic::*;

use {
    super::{
        Apply, Build, Category, Cost, Entry, Field, Free, Func, FuncType, Global, Hearing,
        Intrinsic, Keys, Member, Nat, Subterm, Term, UniverseError, Universes,
    },
    curios_common::Said,
    std::rc::Rc,
};

/// The failure mode of type-level evaluation: the declaration's step budget ran out (`Exhausted`), or a universe instance did not fit its scheme. A partial intrinsic folded outside its domain is no failure: its bound is false there, so only a hypothesis stating the impossible reaches it, and the fold leaves it stuck. It is deliberately free of any elaboration vocabulary — a reducer reports what the *term* did, and the driver that owns the user-facing diagnostic decides how to phrase it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReduceError {
    /// The declaration's work budget ran out. Deterministic: the same program spends the same units on every machine, so this is a fact about the program rather than about the host that compiled it.
    ///
    /// The three fields are from bounded metadata alone, so no error path attempts the allocation that was refused. One number still decides acceptance; these say what it was, and what was asked of it when it ran out.
    Exhausted {
        /// What the refused charge was for.
        category: Category,
        /// What the declaration may spend in all.
        budget: u64,
        /// What the refused charge came to. [`u64::MAX`] is a size that overflowed while being computed, which is refused without being compared.
        attempted: u64,
    },
    Universe(UniverseError),
}

impl ReduceError {
    /// The refusal a budget of `budget` units in all gives when it cannot afford `cost`.
    pub fn exhausted(budget: u64, cost: Cost) -> Self {
        Self::Exhausted {
            category: cost.category(),
            budget,
            attempted: cost.get(),
        }
    }

    /// Say onto `said` what the reader of a spent budget is told, the same whichever stage spent it: what a declaration may spend, what one charge alone asked where that is past the whole of it, and the flag that allows more, where any budget would do. Nothing, for a failure that is not the budget's.
    ///
    /// A smaller charge is not named: it is the last thing asked, and says nothing of what the rest went to ([`Category`]).
    pub fn say_spent(&self, said: &mut Said) {
        let Self::Exhausted {
            category,
            budget,
            attempted,
        } = self
        else {
            return;
        };

        said.stating("this takes more reduction work than a declaration may spend");
        said.stating(format_args!("the budget is {budget} units"));
        if *attempted == u64::MAX {
            said.stating(format_args!(
                "one step alone asks more units than any budget holds: {category}"
            ));
            return;
        }
        if attempted > budget {
            said.stating(format_args!(
                "one step alone asks {attempted} units, for {category}"
            ));
        }
        said.stating("`--budget` allows more");
    }
}

/// A failure that may be a spent budget rather than a verdict on the term the budget was spent on — the one distinction a [`Probe`] reads, stated by each checker's own error: [`ReduceError`] here, the elaborator's diagnostic and the certifier's error where each is defined.
pub trait Exhaustion {
    /// The budget's refusal this failure is or carries, or `None` for a verdict on the term — so a failure of one checker's vocabulary can hand the refusal on in reduction's ([`Probe::probed_refusal`]).
    fn refusal(&self) -> Option<&ReduceError>;

    /// Whether this failure is a spent budget.
    fn is_exhausted(&self) -> bool {
        self.refusal().is_some()
    }
}

/// A failure that cannot happen carries no refusal — the error of a driver that never spends.
impl Exhaustion for std::convert::Infallible {
    fn refusal(&self) -> Option<&ReduceError> {
        match *self {}
    }
}

impl Exhaustion for ReduceError {
    /// Read rather than matched at every call site: the payload exists to be *read* by a diagnostic, and every other consumer only wants to know which of the two kinds of failure this is.
    fn refusal(&self) -> Option<&ReduceError> {
        matches!(self, Self::Exhausted { .. }).then_some(self)
    }
}

/// A reduction a probe asked for, read by the one rule every probe keeps.
///
/// **A probe asks for what its judgment can do without**: a spelling that only widens what the judgment sees — a refinement key's canonical form, the reduced spelling an inversion also abstracts, a candidate proof. A *demand* needs the value instead, and whatever reduction answers is its answer, which is why the folds propagate every failure.
///
/// **The rule.** The budget's exhaustion propagates: it is no verdict on the term but the declaration's own, it never refunds, and the judgment the probe serves has to see it. Every other failure is the term having no value at the type level and the probe answers `None`, falling back to the spelling it was handed. A site that absorbed exhaustion instead would answer a question it could not afford — not convertible, not a proposition, no witness — and elaboration would go ahead on that answer with nothing left to spend.
pub trait Probe<T, E> {
    /// The value, `None` where the term has none at the type level, and the budget's exhaustion alone as a failure.
    fn probed(self) -> Result<Option<T>, E>;

    /// [`Probe::probed`] for a judgment that reports in reduction's terms while its probe reports in another's — a conversion asking an elaboration: the refusal the failure carries, handed on as the [`ReduceError`] it is.
    fn probed_refusal(self) -> Result<Option<T>, ReduceError>;
}

impl<T, E: Exhaustion> Probe<T, E> for Result<T, E> {
    fn probed(self) -> Result<Option<T>, E> {
        match self {
            Ok(value) => Ok(Some(value)),
            Err(error) if error.is_exhausted() => Err(error),
            Err(_) => Ok(None),
        }
    }

    fn probed_refusal(self) -> Result<Option<T>, ReduceError> {
        match self {
            Ok(value) => Ok(Some(value)),
            Err(error) => match error.refusal() {
                Some(refusal) => Err(refusal.clone()),
                None => Ok(None),
            },
        }
    }
}

/// The evaluator an intrinsic fold calls back into for its operands.
///
/// Intrinsic folding is arithmetic on the representation and belongs here; deciding *how far* a term reduces — which definitions unfold, what a budget costs, which refinements are in scope, whether a recursive call is forced — is a strategy, and a strategy is a judgment. This trait is the seam between them: [`reduce_intrinsic`] states only that it needs its operands' values, and each consumer supplies the strategy it is entitled to. The elaborator's `Context` implements it with metavariable resolution and each arm's case equation; the certifier implements it with the case equations alone, and folds the same intrinsics.
///
/// The two reduction methods differ in what they do with a recursive call at the head: [`Reducer::reduce`] stops at one, treating the folded spelling as the normal form, while [`Reducer::reduce_forced`] unfolds it because an eliminator demands a value.
///
/// The third is what makes the budget bound memory rather than only steps. [`Reducer::spend`] charges a [`Cost`] against the same counter a transition spends from, and every fold that can allocate reducer-owned storage calls it *before* allocating — a charge taken afterwards is a report rather than a limit. See [`cost`](crate::Cost) for the unit and the formulas.
pub trait Reducer {
    /// Reduce to weak-head normal form.
    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError>;

    /// Reduce to weak-head normal form and then force a recursive call at its head, for a position that demands a value rather than a normal form.
    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError>;

    /// `term`, a weak-head form, past a call this strategy keeps as its own weak-head form where the call's unfolding is a stuck `match`: that `match`, for a reader that reads a value rather than a spelling, as a `Bool` formula's leaf is read. A strategy that keeps no call hands `term` back.
    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError>;

    /// The member of a declared recursion that `name` is at `universes`, where it is one whose calls a demand may open: `None` for a definition of any other kind, for a proof, and for a name whose instance is short of its scheme.
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member>;

    /// The member `term` is a folded call of ([`Subterm::called`]): the one weak-head value plain reduction leaves that a forced demand opens, so the one a forced reader must not be served.
    fn called_member(&self, term: &Subterm) -> Option<Member> {
        let called = term.called()?;

        self.member(&called.name, &called.universes)
    }

    /// Charge `cost` before constructing what it prices, failing when the budget cannot afford it.
    ///
    /// A saturated cost is refused outright rather than compared, so a size that overflowed can never be handed to an allocator; [`Cost`]'s module documentation carries the argument. Charging nothing is still a call — a site that computes [`Cost::NOTHING`] because it shares rather than builds is saying so, and saying so is what the audit checks.
    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError>;

    /// A fresh binder identity, for a step that must look under a binder to decide: the eta probe of a function, which the closed machine and the weak-head loop take alike ([`eta_contracted`]). The identity space is the strategy's, since a binder minted here must alias none the lowerer, the elaborator or the archived prelude minted; it is assumed at no type, because what is asked of a term over it is a weak-head reduct: a question reduction puts to conversion on the way finds no type for it, which can only leave the lambda as it is written.
    fn fresh_binder(&mut self, hint: Option<&str>) -> Free;

    /// The hearing the judgment in progress is written through ([`Hearing`]): the checker's own while it judges an item declaring the declaration asked, and `None` anywhere else, and for a strategy no checker judges by. A rule both checkers share writes its judgments through the one its driver answers, so they are written alike whichever checker runs it.
    ///
    /// **Handed back whole**, since a rule that asks its checker by a closure, as a comparison of two operations does, holds the hearing while the closure holds the checker.
    fn hearing(&self) -> Option<Rc<Hearing>>;

    /// Whether an arm's equation is in force where this strategy reduces, so that a fold that puts a comparison to reduction for what an arm says of it asks only where one could answer. A strategy no checker judges an arm by answers `false`.
    fn equations_in_force(&self) -> bool;
}

/// The component `field` reads off `value`, a term in weak-head normal form: a tuple literal's by a tuple's slot, a literal of the structure a structure's slot names by that slot, and a constructor value's payload by a tuple's slot through the flat runtime view `(tag, payload...)`, where slot `i + 1` is payload component `i` and a structure has no tag to skip.
///
/// `value` is handed back where the two do not meet, and the projection stays stuck: a neutral, a written form, a slot past the literal, or a slot of one thing over a literal of another, which elaboration never builds. Both checkers and the closed machine answer a projection through here.
pub fn project_literal(field: &Field, value: Term) -> Result<Term, Term> {
    let component = match (&*value, field) {
        (Subterm::Tuple(tuple), Field::Tuple(index)) => tuple.fields.get(*index),
        (Subterm::Variant(variant), Field::Tuple(index)) => index
            .checked_sub(1)
            .and_then(|component| variant.payload.get(component)),
        (Subterm::Struct(literal), Field::Struct(structure, index))
            if literal.name == *structure =>
        {
            literal.fields.get(*index)
        }
        _ => None,
    };

    match component.cloned() {
        Some(component) => Ok(component),
        None => Err(value),
    }
}

/// The arm a dispatch over `keys` and `default` takes at `scrutinee`, a term in weak-head normal form: a key's arm where the scrutinee is that literal, the catch-all where it is a literal no key names or, for a natural, a successor floor past every key, and `None` where it may yet be a key, so the dispatch stays stuck. An integer or a byte that is no literal is stuck, since no floor bounds it.
///
/// A floor past every key decides the dispatch whatever stands under it: `k + 2` is no `0` and no `1` for any `k`. Both checkers and the closed machine take a dispatch's arm through here.
pub fn switch_arm<'c>(keys: &'c Keys, default: &'c Term, scrutinee: &Term) -> Option<&'c Term> {
    match keys {
        Keys::Nat(keyed) => {
            let arms = keyed.arms();
            let (floor, inner) = Nat::decompose(scrutinee);

            match Nat::is_zero(&inner) {
                true => Some(
                    arms.iter()
                        .find(|(key, _)| *key == floor)
                        .map_or(default, |(_, arm)| arm),
                ),
                false => arms.iter().all(|(key, _)| *key < floor).then_some(default),
            }
        }
        Keys::Int(keyed) => match &**scrutinee {
            Subterm::Intrinsic(Intrinsic::Int(value)) => Some(
                keyed
                    .arms()
                    .iter()
                    .find(|(key, _)| key == value)
                    .map_or(default, |(_, arm)| arm),
            ),
            _ => None,
        },
        Keys::Byte(keyed) => match &**scrutinee {
            Subterm::Intrinsic(Intrinsic::Byte(value)) => Some(
                keyed
                    .arms()
                    .iter()
                    .find(|(key, _)| key == value)
                    .map_or(default, |(_, arm)| arm),
            ),
            _ => None,
        },
    }
}

/// What `func` is contracted to by the rule of η for functions, `(x) => f(x)` to `f` (`eta_head`), where reduction takes it: the two spellings then have one normal form, and whoever reads a weak-head form need not know the rule. Both checkers and the closed machine contract a function through here.
///
/// **A function that may be over types is left as it is written.** The domain of `(A) => g(A)` may be a sort strictly below `g`'s, and the lambda is then `g` cut down to it. Contracted, the term would leave its type for a wider one, and an equation between two so cut down would say of `g` everywhere what it says at the smaller types alone ([Conversion is one relation in both checkers](../../documentation/design/soundness/conversion-is-one-relation-in-both-checkers.md)). Every other domain is `f`'s own by conversion.
///
/// **Whatever it forwards to**, a local, a declaration or a call: what a term stands for may be told later, by an arm or by a solution, and a reduct may have been kept by then; so may what its domain is (`may_answer_a_sort`). A hole nothing has filled is no term yet, and the goal it stands in waits for what fills it by its name, so a function that forwards to one is contracted; one that forwards to a hole's filling is not.
pub fn eta_contracted(
    host: &mut (impl Reducer + ?Sized),
    func: &Func,
) -> Result<Option<Term>, ReduceError> {
    let arity = func.telescope.len() as u64;
    // Three arity-sized vectors — the probe binders, their occurrences, and the refs handed to `open` — plus the opening itself. Charged even though the probe usually fails, because the probe is what allocates.
    host.spend(
        Cost::collection(arity)
            .saturating_mul(3)
            .saturating_add(Cost::term(1).saturating_mul(arity)),
    )?;
    let binders = (0..arity)
        .map(|_| host.fresh_binder(None))
        .collect::<Vec<_>>();
    let Some(head) = eta_head(func, &binders) else {
        return Ok(None);
    };
    let kept = may_be_over_types(host, func, &binders)? && !is_an_open_hole(host, &head)?;

    Ok((!kept).then_some(head))
}

/// Whether a parameter of `func`, opened at `binders`, may be a type or a function into one: the domains subsumption lets sit strictly below another ([`may_answer_a_sort`]).
fn may_be_over_types(
    host: &mut (impl Reducer + ?Sized),
    func: &Func,
    binders: &[Free],
) -> Result<bool, ReduceError> {
    let mut cursor = func.telescope.cursor();
    for binder in binders {
        let Entry { domain, .. } = cursor
            .entry()
            .expect("a binder was minted for each parameter");
        if may_answer_a_sort(host, domain)? {
            return Ok(true);
        }
        cursor.advance(Term::free_var(binder));
    }

    Ok(false)
}

/// Whether `type_` may be a sort or a function type whose answer is one: it is, or it is stuck and nothing says what it comes to.
///
/// **A stuck type is one that may be**, since an arm further in may say what it is, a hole's solution as well, and a function contracted before it did would stand for its reduct after. A variable is none: no type lies strictly below one, and an arm that solves it puts what it is in its place.
fn may_answer_a_sort(host: &mut (impl Reducer + ?Sized), type_: Term) -> Result<bool, ReduceError> {
    let mut type_ = type_;
    loop {
        host.spend(Cost::STEP)?;
        let forced = host.reduce_forced(type_)?;
        let telescope = match &*forced {
            Subterm::Sort(_) => return Ok(true),
            Subterm::FuncType(FuncType { telescope }) => telescope,
            former => return Ok(!former.is_type_former() && !matches!(former, Subterm::Var(_))),
        };
        let mut cursor = telescope.cursor();
        while cursor.entry().is_some() {
            let binder = host.fresh_binder(None);
            cursor.advance(Term::free_var(&binder));
        }
        type_ = cursor.body().expect("a cursor past every entry");
    }
}

/// Whether `head` is a hole nothing has filled, or one applied.
fn is_an_open_hole(host: &mut (impl Reducer + ?Sized), head: &Term) -> Result<bool, ReduceError> {
    Ok(stands_on_a_hole(head) && stands_on_a_hole(&host.reduce(head.clone())?))
}

/// Whether `term` is a hole as it is written, or one applied.
fn stands_on_a_hole(term: &Term) -> bool {
    let head = match &**term {
        Subterm::Apply(Apply { head, .. }) => head,
        _ => term,
    };

    matches!(&**head, Subterm::Metavar(_))
}

/// What `func` contracts to under η: `f`, where its body opened at `binders` is `f` applied to them in order, each argument under its binder's mark, and `f` mentions none of them. A forwarding across a mark is none: `(@x) => f(x)` is a function at `(@x: A) -> B` and `f` one at `(x: A) -> B`, two types plicity holds apart. `binders` are fresh identities, one per binder, which the caller mints and charges for.
///
fn eta_head(func: &Func, binders: &[Free]) -> Option<Term> {
    let occurrences = binders.iter().map(Term::free_var).collect::<Vec<_>>();
    let refs = occurrences.iter().collect::<Vec<_>>();

    match Term::unwrap_or_clone(func.telescope.open(&refs)) {
        Subterm::Apply(Apply { head, arguments })
            if arguments.len() == binders.len()
                && arguments
                    .iter()
                    .zip(binders)
                    .zip(func.telescope.members())
                    .all(|((argument, binder), (mark, _))| {
                        argument.plicity == mark
                            && matches!(argument.term.as_ref(), Subterm::Var(var) if var.as_free() == Some(binder))
                    })
                && binders.iter().all(|binder| !head.mentions_free(binder)) =>
        {
            Some(head)
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests;
