//! Weak-head normalization: the certifier's reduction strategy.
//!
//! This is the certifier's answer to "what does this term compute to, as far as its head". The strategy — beta, delta, iota, projection, universe instantiation, intrinsic folding, and the unfolding of a recursion — is the loop both checkers run ([`weak_head`]); this module is the door the certifier enters it by, and what the certifier answers it ([`WeakHeadHost`]). No metavariable is resolved here: that would be one more way for the answer to come from somewhere other than the term. The two stores a reduction does consult stay on the term's side of that line: the evaluation memo replays the certifier's own pure function of the definition store rather than remembering anyone's claim — [`memos`](super::memos) owns that argument — and a case-equation refinement is the arm's own definitional hypothesis, assumed by the elimination check that justified it and scoped to its arm.
//!
//! What is the certifier's own is what the two checkers read differently: which answers are remembered and for how long, when the closed machine takes a term, and what the equations in force say of a form. `curios-elab`'s reducer is not visible from here, so none of its answers reaches a verdict.

#[cfg(test)]
mod budget_tests;
#[cfg(test)]
mod closed_machine_tests;
#[cfg(test)]
mod equation_scope_tests;
#[cfg(test)]
mod guard_tests;
#[cfg(test)]
mod kept_call_tests;
#[cfg(test)]
mod memo_tests;
#[cfg(test)]
mod question_tests;
#[cfg(test)]
mod rules_tests;
#[cfg(test)]
mod test_support;

use {
    super::{Again, ByValue, Certifier, Probes, stated_payload, unread_payload},
    curios_common::recurse,
    curios_core::{
        Atom, ClosedHost, ClosedMemo, Cost, Demand, Free, Global, Hearing, Member, ReduceError,
        Reducer, Subterm, Term, Universes, accelerable, reduce_closed, weak_head_value,
    },
    curios_rules::{
        Answered, EquationInView, ReductionDriver, RefinedWritten, WeakHeadHost, answers,
        canonical_operands, could_answer, first_not_an_arms_own, force, leaves_the_filter,
        sticks_further_on, told_by_their_keys, unfold_kept_call, weak_head, widens_the_filter,
    },
    curios_tracing::{profile, sample},
    std::rc::Rc,
};

/// The certifier's side of the closed-machine seam: the same delta `step_instance` performs, handed to the shared machine so a closed term evaluates at machine depth under this strategy's own charges.
impl ClosedHost for ByValue<'_, '_> {
    /// None: a reading's terms name no `let`-bound local, a door having unfolded each before the reading began ([`ByValue`]).
    fn closed_body(&self, _: &Free) -> Option<&Term> {
        None
    }

    fn stated_payload(
        &mut self,
        stated: &Term,
        tag: &Atom,
    ) -> Result<Option<Vec<Term>>, ReduceError> {
        stated_payload(self, stated, tag)
    }

    fn closed_body_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.value_at(name, universes)
    }

    fn payload_proofs(&self, family: &Global, tag: &Atom) -> Option<Vec<bool>> {
        Certifier::payload_proofs(self, family, tag)
    }

    fn closed_memo(&mut self) -> &mut ClosedMemo {
        self.closed_memo_mut()
    }
}

/// A run of the closed machine over `term`, on the memo the certifier keeps for its runs.
fn closed_run(certifier: &mut ByValue, term: Term, demand: Demand) -> Result<Term, ReduceError> {
    let outer = certifier.begin_closed_run();
    let value = reduce_closed(certifier, term, demand);
    certifier.end_closed_run(outer);

    value
}

/// The certifier's strategy as the steps both reductions take alike enter it again ([`ReductionDriver`]).
impl ReductionDriver for ByValue<'_, '_> {
    fn whnf(&mut self, term: Term) -> Result<Term, ReduceError> {
        ByValue::whnf(self, term)
    }

    fn force_rec(&mut self, term: Term) -> Result<Term, ReduceError> {
        force_within(self, term)
    }
}

/// What the weak-head loop both checkers run asks of the certifier.
impl WeakHeadHost for ByValue<'_, '_> {
    fn of_the_scope(&self, term: &Term) -> bool {
        Certifier::of_the_scope(self, term)
    }

    fn enter_level(&mut self) -> Result<(), ReduceError> {
        ByValue::enter_level(self)
    }

    fn leave_level(&mut self) {
        ByValue::leave_level(self);
    }

    fn refined_written(&mut self, term: &Term) -> RefinedWritten {
        match refined_written(self, term) {
            Some(value) => RefinedWritten::Answer(value),
            None => RefinedWritten::Silent,
        }
    }

    fn refined_reduct(&mut self, value: &Term) -> Result<Option<Term>, ReduceError> {
        refined_reduct(self, value)
    }

    fn stated_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
        Ok(stated_payload(self, instance, tag)?.map(Some))
    }

    fn unread_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
        unread_payload(self, instance, tag)
    }

    fn stands_for(&self, name: &Term) -> Option<Term> {
        // A member of a group that descends unfolds in the group's bodies to its declaration's name (`check_group`). Every other local is a neutral: a reading names no `let`-bound one, its door having unfolded each ([`ByValue`]).
        let Subterm::Var(var) = &**name else {
            return None;
        };

        self.calls.member_value(var.as_free()?)
    }

    fn declared_value(&self, name: &Global, universes: &Universes) -> Option<Term> {
        self.value_at(name, universes).cloned()
    }
}

/// Which terms the closed machine takes for a certifier, the recursive strategy below walking the rest.
///
/// A trait and no switch, so that a certifier a compile makes holds no way to leave the machine out: [`Accelerable`] is the one value this crate's production code has, and the value that takes no term is the differential fixture's, in this module's test support, which is what makes the machine's reducts checkable against the strategy's at all.
pub trait Acceleration {
    /// Whether the closed machine takes `term`.
    fn takes(&self, term: &Term) -> bool;
}

/// Every term in the machine's domain ([`accelerable`]), the representation-side gate. The machine reads no equation, so what one in force may answer is asked about beside it, at each door: a term that is the scope's is the recursive strategy's (`Certifier::of_the_scope`).
pub struct Accelerable;

impl Acceleration for Accelerable {
    fn takes(&self, term: &Term) -> bool {
        accelerable(term)
    }
}

/// The certifier's reduction strategy: everything unfolds, and what a term unfolds to is remembered — for as long as the equations in force stand if it is the scope's (`Certifier::of_the_scope`), and for the declaration if it is not — see the `memos` and `spend` modules for what that does and does not concede, and for why a hit is free.
///
/// **A reading's terms are by value already**, so the strategy reads what it is handed: a shared fold or analysis the reading called hands back terms built from the reading's own ([`ByValue`]).
impl Reducer for ByValue<'_, '_> {
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.member_at(name, universes)
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        unfold_kept_call(self, term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        profile!("reduce");
        self.whnf(term)
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        // A weak-head value is its own forced form, asked of no table ([`weak_head_value`]).
        if weak_head_value(&term) {
            return Ok(term);
        }
        if let Some(remembered) = self.whnf_hit(&term, true) {
            return Ok(remembered);
        }
        // Past the memo, so the span times reductions the table did not answer: a hit costs a lookup, and a span per hit would cost the profile more rows than any other site and bill each its own row-writing.
        profile!("reduce_forced");

        let reduced = self.whnf(term.clone())?;
        let reduct = force_within(self, reduced)?;
        self.whnf_store(term, true, reduct.clone());

        Ok(reduct)
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        ByValue::spend(self, cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        Certifier::fresh(self, hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        Certifier::hearing(self)
    }

    fn equations_in_force(&self) -> bool {
        Certifier::has_refinements(self)
    }
}

impl ByValue<'_, '_> {
    /// Reduce `term` until its head constructor is stable.
    ///
    /// Guarded by [`recurse`] because the certifier has to accept every term the elaborator produced, on the same thread stack, so a depth it aborts at that the elaborator does not is a term that typechecks and then fails to certify. An intrinsic's operands re-enter through [`reduce_intrinsic`](curios_core::reduce_intrinsic), which is shared, so a deep `add` chain puts one native frame per link on this side exactly as it does on the other.
    ///
    /// **Reduction reads by value.** Typing walks a `let`'s tail over its binder, so the term it hands over may name one; the door it enters by gives the name way to what it stands for, once, and everything beneath — the tables' keys, the case equations' probes, the closed machine's gate — meets the spelling a substituted `let` leaves, which is the spelling each was argued over ([`ByValue`]). A remembered reduct therefore never rests on a `let`'s binding, which an arm may replace and no key of these tables carries.
    fn whnf(&mut self, term: Term) -> Result<Term, ReduceError> {
        // The level itself, charged when it is deeper than any this judgment has reached — see `Spend::enter_level`. What it buys is that depth is bounded by the budget rather than by how much stack the host handed the process, which would otherwise be the one resource this walk consumes without being counted.
        self.enter_level()?;
        let reduct = recurse(|| whnf_within(self, term));
        self.leave_level();

        reduct
    }

    /// The reduced spelling of `key`, a case equation's: its weak-head form with its operands canonical, the form [`refined_reduct`] brings a probed value to before the two are compared.
    ///
    /// **A key is a term, so its calls stay folded.** A type's shape is read forced ([`Reducer::reduce_forced`]), since weak-head form keeps a recursive member's call folded even where it computes a former. [`ByValue::whnf`] is this module's own, so a key is reduced here and a type is asked of that.
    pub(crate) fn key_reduct(&mut self, key: Term) -> Result<Term, ReduceError> {
        let reduct = self.whnf(key)?;

        canonical_operands(self, &reduct)
    }
}

fn whnf_within(certifier: &mut ByValue, term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own reduct, asked of no table ([`weak_head_value`]): read by value already, it names no binder a `let` could give way for.
    if weak_head_value(&term) {
        return Ok(term);
    }

    // **The memo is consulted here, at every level, and not only where something outside reduction asks for one.**
    //
    // Probing only at the two `Reducer` methods would leave every internal call below — a scrutinee, an application's head, each turn of `force`'s loop, `unfold_spelling` — re-deriving what the table already holds. Reaching every level is safe because which table a term belongs to is one question, asked on the lookup as well as the store (`Certifier::of_the_scope`): a term of the declaration's is answered by the tables that live for the declaration, one of the scope's by the tables that live only as long as the equations in force.
    //
    // **The memo is asked before the case equations below, and that order rests on the recording rule.** A term the declaration-lived tables answer names no local, and no loop while an equation in force speaks of one, and no equation is recorded under a spelling that names neither (`curios_rules::records_case_equation`), so no entry there can stand in for an answer an equation in force would give; the entry of a term of the scope's is cleared wherever the equations in force change. `a_remembered_closed_term_answers_inside_an_arm_as_an_uncached_certifier_does` holds the first half, and fails once an equation about a term that names neither is recorded with this order kept; `a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under` holds the second.
    if let Some(remembered) = certifier.whnf_hit(&term, false) {
        return Ok(remembered);
    }

    // A closed term takes the machine, unless an equation in force may answer it: same rules, same counter, machine depth instead of one native frame per element. Stored under the same memo entry a strategy-derived reduct would be.
    if certifier.machine.takes(&term) && !certifier.of_the_scope(&term) {
        let entry = term.clone();
        let value = closed_run(certifier, term, Demand::Whnf)?;
        certifier.whnf_store(entry, false, value.clone());

        return Ok(value);
    }

    let entry = term.clone();
    let value = weak_head(certifier, term)?;
    // Remembered under the term this level was *entered* with, not the one the loop finished on — the same key the probe above will present.
    certifier.whnf_store(entry, false, value.clone());

    Ok(value)
}

/// `term`, a weak-head reduct, forced at an eliminator's demand: the table, then the closed machine, then the chain of unfoldings both checkers follow ([`force`]).
fn force_within(certifier: &mut ByValue, term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own forced form, asked of no table ([`weak_head_value`]).
    if weak_head_value(&term) {
        return Ok(term);
    }

    // A closed term no equation in force may answer takes the machine at the eliminator's demand; the recursive strategy ([`force`]) is for everything the gate declines.
    if certifier.machine.takes(&term) && !certifier.of_the_scope(&term) {
        // A forced value answers first, and a reduct that is no folded spelling is its own forced form and answers too, as the elaborator's `force_rec` reads its own table: a remembered answer is free in both checkers, so a demand of what was just reduced runs no machine.
        if let Some(remembered) = certifier.whnf_hit(&term, true).or_else(|| {
            certifier
                .whnf_hit(&term, false)
                .filter(|reduct| Reducer::called_member(certifier, reduct).is_none())
        }) {
            return Ok(remembered);
        }
        let entry = term.clone();
        let value = closed_run(certifier, term, Demand::Forced)?;
        if Reducer::called_member(certifier, &value).is_none() {
            certifier.whnf_store(entry, true, value.clone());
        }

        return Ok(value);
    }

    force(certifier, term)
}

/// What an equation in force says of `term` by a spelling it was recorded under, `term` as it stands: the lookup both probe points make, recorded for a settlement under way.
fn refined_written(certifier: &mut ByValue, term: &Term) -> Option<Term> {
    certifier.record_written(term);

    certifier.refinement_of(term)
}

/// The span a refinement probe at a stuck reduct opens.
pub const WHNF_REFINED_REDUCT: &str = "whnf::refined_reduct";

/// The refinement probe at a stuck reduct the written spellings missed ([`refined_written`]): the reduced spellings, settled until one answers or none is left to settle.
///
/// **Why the escalation is here and not at the other probe point.** An equation is recorded under a term as it is written, and reduction reaches the scrutinee's *reduct* — `Le(s + l, len b)` instantiated at a call arrives as `Le(0 + n, len b)` and folds to a spelling the written key does not carry. The point before decomposition sees terms on the way in, where the written spelling is what matches; this point sees the forms reduction produced, which is exactly where a spelling that exists only as a reduct can appear.
///
/// **The gate on what is the scope's is the guard, not an optimization.** `Scope::refine` records only written spellings that name a local or a loop, but a *reduced* spelling is whatever reduction returned and may well name neither. Refusing to probe on a term that is not the scope's is what keeps every refined term the scope's, which is the half of the evaluation memos' first invariant this component owns: the entry of a term of the declaration's outlives the arm, so one whose reduct came from a case equation is precisely the entry that could outlive the arm that justified it — where the entry of a term of the scope's is cleared with the arm's equations and may. It is also what makes the deferral pay — an arm body of literals reduces to forms that name neither and settles nothing at all.
///
/// **A settled spelling answers what this checker's conversion holds equal to it, and of its type.** Each is put to `curios_rules::answers` with the probe where its turn comes, the one that is the probe's own answering there: the rule the elaborator's reducer asks at the same point, so a guard respelled as conversion reads through — a definition unfolded in an operand, a sum stepped — is answered by both or by neither, and no spelling but the probe's own is compared with a reduct here. A recursion's call beside a spelling that is none is asked about where it is stuck, and not here (`curios_rules::sticks_further_on`).
///
/// **None is asked in a view without the loops' equations** (`Scope::withhold_loops`): the spellings a scan reads were settled with those in view.
///
/// **The reduced spellings meet in operand-canonical form.** A settled reduct is the key's weak-head form with each operand weak-head reduced, and the value probed against it is brought to the same form here, so that two sides differ by no fold the escalation exists to see through. An operator of `Bool` is no such form: `x && h(7)` under a `match x && g(7)` is stuck at the match on `x` its definition is, as the key is, and conversion holds the two one arm by arm. It is computed only on a miss under a live equation and only for a tagged intrinsic — a `head_key` — which is the gate the elaborator's `reduct_spelling` canonicalizes behind, and what keeps the two checkers reaching the same occurrences.
fn refined_reduct(certifier: &mut ByValue, value: &Term) -> Result<Option<Term>, ReduceError> {
    if !certifier.has_refinements()
        || certifier.scope.withholds_loops()
        || !certifier.of_the_scope(value)
    {
        return Ok(None);
    }

    profile!(WHNF_REFINED_REDUCT);
    let canonical = canonical_operands(certifier, value)?;
    // The binders the form names that are proofs, which the filter in front of every equation passes over.
    let proofs = certifier.proofs_named(&canonical)?;
    let admitted = admitted(certifier, &canonical, &proofs)?;
    let scan = put_to_reducts(certifier, &canonical, &admitted);
    // The equations the scan read: the admitted ones up to where it ended, each settled as its turn came. One past them it never read, though an earlier scan settled it, and one height up, with what it read standing, it reaches the answer it reached before it.
    let read = certifier.asked_among(&admitted[..scan.read]);
    certifier.record_stuck(&canonical, &read);

    scan.answer
}

/// What a scan over the equations in force came to.
struct Scan {
    /// The value the first equation whose spelling is the form's gives it, `None` where none is, or the refusal the scan ended at.
    answer: Result<Option<Term>, ReduceError>,
    /// How many of the admitted equations it read, the one it ended at among them.
    read: usize,
}

/// The span a scan over the equations in force opens, once a probe.
pub const WHNF_SCAN: &str = "whnf::scan";

/// The scan [`refined_reduct`] puts the stuck form `canonical` to, `admitted` being the equations the filter admitted for it: each in turn, innermost first, its spelling settled where its turn comes, until one answers or none is left. The form is a key's term where the two are spelled alike, or where the certifier's conversion holds the two one and their types as well; a pair it would refuse by the two forms alone is passed over unasked, the rule being silent of it.
///
/// **In one order, whatever was asked before.** A spelling an earlier probe settled is asked where its equation stands among the admitted ones and no sooner, so which are settled decides nothing: a form put to the same equations in the same view has the same answer, the innermost equation's that gives one.
///
/// **Each equation is read once.** A settlement settles no other equation's spelling at the height in view but the innermost one's own, which has had its turn wherever the filter admits it.
///
/// **Its span is opened once a probe**, so its calls beside [`WHNF_REFINED_REDUCT`]'s tell a scan that passes over the equations again.
fn put_to_reducts(certifier: &mut ByValue, canonical: &Term, admitted: &[usize]) -> Scan {
    profile!(WHNF_SCAN);
    for (at, &index) in admitted.iter().enumerate() {
        match asked_in_turn(certifier, index, canonical) {
            Ok(None) => {}
            answer => {
                return Scan {
                    answer,
                    read: at + 1,
                };
            }
        }
    }

    // What a lookup that asked conversion would have been put to: the equations this stuck form could be the term of, each settled and none answering.
    if let asked @ 1.. = admitted.len() {
        sample!("whnf::missed_lookup", asked);
    }
    Scan {
        answer: Ok(None),
        read: admitted.len(),
    }
}

/// What the equation at `index` answers the stuck form `canonical` with, its spelling settled first where no probe has asked for it at the height in view: its value where the spelling is the form's, and `None` where it is another's or settling it refused.
fn asked_in_turn(
    certifier: &mut ByValue,
    index: usize,
    canonical: &Term,
) -> Result<Option<Term>, ReduceError> {
    if certifier.settled_refinement(index).is_none() {
        let key = certifier.scope.equation(index).0.clone();
        certifier.settle_refinement(index, key)?;
    }
    let Some(Some(settled)) = certifier.settled_refinement(index) else {
        return Ok(None);
    };

    Ok(answered(certifier, index, canonical, &settled.reduct)?.then_some(settled.value))
}

/// The positions of the equations in force `candidate` could be the term of (`curios_rules::could_answer`), each asked once a probe: what the probe puts it to, and settles. `proofs` is the binders `candidate` names that are proofs.
///
/// **Read with every equation withheld and asking nothing** ([`ByValue::withholding`], [`ByValue::plainly`]). A part the filter reduces is then a reduction no probe interrupts: with the equations in force, reducing a stuck part would probe them in turn, its own filter reducing the part's parts, and probes would nest as deep as the form goes. A part only an equation takes apart is read as it stands, toward refusal, and what the bracket read goes with it.
fn admitted(
    certifier: &mut ByValue,
    candidate: &Term,
    proofs: &[Free],
) -> Result<Vec<usize>, ReduceError> {
    let held = equations_in_view(certifier);
    let in_view = held.iter().map(as_filtered).collect::<Vec<_>>();
    let withheld = equation_withheld_alone(certifier);
    let withheld = withheld.iter().map(as_filtered).collect::<Vec<_>>();
    let admitted = certifier.withholding(0, |certifier| {
        certifier.plainly(|certifier| {
            could_answer(certifier, &in_view, &in_view, &withheld, candidate, proofs)
        })
    })?;

    Ok(admitted.into_iter().map(|at| held[at].0).collect())
}

/// The equation withheld alone in the view in force (`Scope::withheld_alone`), as [`equations_in_view`] gives one.
fn equation_withheld_alone(certifier: &ByValue) -> Option<(usize, Term, Term)> {
    let index = certifier.scope.withheld_alone()?;
    let (key, _, value) = certifier.scope.equation(index);

    Some((index, key.clone(), value.clone()))
}

/// The equations in force a stuck form may be put to (`Scope::keys_in_force`), each its position, its key and the value it stands for.
fn equations_in_view(certifier: &ByValue) -> Vec<(usize, Term, Term)> {
    certifier
        .keys_in_force()
        .into_iter()
        .map(|(index, key)| (index, key, certifier.scope.equation(index).2.clone()))
        .collect()
}

/// An equation of [`equations_in_view`] as the filter reads it.
fn as_filtered((index, key, value): &(usize, Term, Term)) -> EquationInView<'_> {
    EquationInView {
        equation: [0, *index],
        key,
        value,
    }
}

/// The spelling of the equation at `index` at `height`, past its own, where it is its spelling one height down: kept, with nothing reduced. `None` where it is not, and where no probe has asked for the spelling one height down, which leaves it to be settled as before.
///
/// **One height up, a settlement again is the same reduction where the equation the height adds answers none of the forms it asks and every equation it reads stands as it did.** The spelling at `height` is the equation's own spelling reduced on with every equation before `height` but itself in view, each read one height down, and the one a height down is the same reduction without the equation at `height - 1`, each read a height further down. So where that equation answers none of the forms the spelling one height down put to the equations ([`Probes`]), at either point reduction asks, and every equation its scan read at its stuck forms is spelled at `height - 1` as at `height - 2`, every probe is answered as it was and the reduction takes each step it took.
///
/// **Kept only from what a probe has asked.** The spelling one height down, and each spelling its scan read one height down from that, are ones a probe has asked for there; where one has not, the spelling is settled as it would be with nothing kept. So a kept spelling stands where a settlement would have been paid, one for one, and keeping reduces nothing a settlement would not: a probe asked only far up a frame settles once from the equation's own spelling, as before. **The first height past its own is settled**: a spelling again records what it asks, and the equation's own spelling was settled from its key, whose reduction asked other things.
pub fn kept_spelling(
    certifier: &mut ByValue,
    index: usize,
    height: usize,
) -> Result<Option<Again>, ReduceError> {
    if height <= index + 2 {
        return Ok(None);
    }
    // The height one down, which is also the position of the equation the step up to `height` adds.
    let below = height - 1;
    // Its forms that name a loop were recorded at no height that showed no equation of one.
    if certifier.scope.first_of_a_loop(below, index) {
        return Ok(None);
    }
    let Some(spelled) = certifier.scope.again(index, below, certifier.plain()) else {
        return Ok(None);
    };
    let (reduct, probes) = (spelled.reduct.clone(), spelled.probes.clone());

    if certifier.settling(index, height, |certifier| {
        answers_a_probe(certifier, below, &probes)
    })? {
        return Ok(None);
    }
    for stuck in probes.stuck() {
        for &other in &stuck.read {
            if !stands_one_height_down(certifier, other, below) {
                return Ok(None);
            }
        }
    }

    Ok(Some(Again {
        reduct,
        probes,
        unchanged: true,
    }))
}

/// Whether the equation at `added` answers one of `probes` in the view in force, as the reduction that recorded them would have met it there: by its written or its resolved spelling, a form asked about as it stands; or where the filter admits a stuck form for it, by what [`answered`] says of its own reduced spelling, settling that spelling where no probe has.
fn answers_a_probe(
    certifier: &mut ByValue,
    added: usize,
    probes: &Probes,
) -> Result<bool, ReduceError> {
    let (key, resolved, value) = {
        let (key, resolved, value) = certifier.scope.equation(added);
        (key.clone(), resolved.cloned(), value.clone())
    };
    let met = |term: &Term| *term == key || resolved.as_ref() == Some(term);
    if probes.written().iter().any(met) {
        return Ok(true);
    }
    let asked = [EquationInView {
        equation: [0, added],
        key: &key,
        value: &value,
    }];
    // The equations in view, read only where the one added does not tell by itself: each spelling above an arm is asked this at every arm.
    let mut held = None::<Vec<(usize, Term, Term)>>;
    if !leaves_the_filter(&*certifier, &value) {
        let held = &*held.insert(equations_in_view(certifier));
        let others = held
            .iter()
            .filter(|(index, ..)| *index != added)
            .map(|(_, key, _)| key);
        if widens_the_filter(
            &value,
            others.chain(probes.stuck().iter().map(|stuck| &stuck.form)),
        ) {
            return Ok(true);
        }
        let withheld = equation_withheld_alone(certifier);
        let withheld = withheld.iter().map(as_filtered).collect::<Vec<_>>();
        let in_view = held.iter().map(as_filtered).collect::<Vec<_>>();
        // The step up turns off the forms the filter admits by what the equations bring in: every equation before the one it adds could be an arm's own, and that one could not.
        if !probes.stuck().is_empty()
            && first_not_an_arms_own(&*certifier, in_view.iter().chain(&withheld))
                == Some([0, added])
        {
            return Ok(true);
        }
    }

    for stuck in probes.stuck() {
        let canonical = &stuck.form;
        let proofs = certifier.proofs_named(canonical)?;
        let admitted = match told_by_their_keys(&*certifier, &asked, canonical, &proofs) {
            Some(admitted) => admitted,
            None => {
                let held = &*held.get_or_insert_with(|| equations_in_view(certifier));
                let in_view = held.iter().map(as_filtered).collect::<Vec<_>>();
                let withheld = equation_withheld_alone(certifier);
                let withheld = withheld.iter().map(as_filtered).collect::<Vec<_>>();
                certifier.withholding(0, |certifier| {
                    certifier.plainly(|certifier| {
                        could_answer(certifier, &asked, &in_view, &withheld, canonical, &proofs)
                    })
                })?
            }
        };
        if admitted.is_empty() {
            continue;
        }
        if certifier
            .scope
            .own_reduct(added, certifier.plain())
            .is_none()
        {
            certifier.settle_refinement(added, key.clone())?;
        }
        if let Some(Some(reduct)) = certifier.scope.own_reduct(added, certifier.plain())
            && answered(certifier, added, canonical, &reduct)?
        {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Whether the equation at `other` is spelled at `height` as it is one height down: at its own spelling both, or settled again or kept at `height` to the spelling beneath it. One no probe has asked for there is not known to stand.
fn stands_one_height_down(certifier: &ByValue, other: usize, height: usize) -> bool {
    height <= other + 1
        || certifier
            .scope
            .again(other, height, certifier.plain())
            .is_some_and(|again| again.unchanged)
}

/// Whether the stuck form `term` is the scrutinee of the equation at `index`, whose reduced spelling is `key`: the shared rule's answer, and where the rule asks conversion, the certifier's own, of the two and of their types — unless reduction is plain, which asks nothing, or the form is a call asked about where it is stuck (`curios_rules::sticks_further_on`).
///
/// **Reduction asks conversion here and at a one-arm match of a proposition ([`unread_payload`]), and nowhere else.** The elaborator's reducer takes the same steps in the same order, each checker asking its own conversion.
fn answered(
    certifier: &mut ByValue,
    index: usize,
    term: &Term,
    key: &Term,
) -> Result<bool, ReduceError> {
    match answers(term, key) {
        Answered::Key => Ok(true),
        Answered::Silent => Ok(false),
        Answered::Asked if certifier.plain() || sticks_further_on(certifier, term, key) => {
            Ok(false)
        }
        Answered::Asked => certifier.asked_scrutinee(index, term, key),
    }
}
