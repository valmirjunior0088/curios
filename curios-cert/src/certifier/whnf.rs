//! Weak-head normalization: the certifier's reduction strategy.
//!
//! This is the certifier's answer to "what does this term compute to, as far as its head". The strategy — beta, delta, iota, projection, universe instantiation, intrinsic folding, and `rec` unfolding — is the loop both checkers run ([`weak_head`]); this module is the door the certifier enters it by, and what the certifier answers it ([`WeakHeadHost`]). No metavariable is resolved here: that would be one more way for the answer to come from somewhere other than the term. The two stores a reduction does consult stay on the term's side of that line: the evaluation memo replays the certifier's own pure function of the definition store rather than remembering anyone's claim — [`memos`](super::memos) owns that argument — and a case-equation refinement is the arm's own definitional hypothesis, assumed by the elimination check that justified it and scoped to its arm.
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
    super::{
        Again, ByValue, Certifier, Probes, asked_classes, asked_within, stated_payload,
        unread_payload,
    },
    curios_analysis::{
        Answered, ReductionDriver, RefinedWritten, Thresholds, WeakHeadHost, answers,
        answers_classed, atoms_within, canonical_operands, could_answer, force, probe_thresholds,
        read_operands, refold, unfold_kept_call, weak_head,
    },
    curios_common::recurse,
    curios_core::{
        Atom, Build, ClosedHost, ClosedMemo, Cost, Demand, Free, Global, Hearing, Intrinsic,
        ReduceError, Reducer, Subterm, Term, Universes, accelerable, dual_comparison,
        reduce_closed, weak_head_value,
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

    fn payload_proofs(&self, family: &Global, tag: &Atom) -> Vec<bool> {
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
    fn refined_written(&mut self, term: &Term) -> RefinedWritten {
        match refined_written(self, term) {
            Some(value) => RefinedWritten::Answer(value),
            None => RefinedWritten::Silent,
        }
    }

    fn refined_reduct(&mut self, value: &Term) -> Result<Option<Term>, ReduceError> {
        refined_reduct(self, value)
    }

    fn refolded(&mut self, value: &Term) -> Result<Option<Term>, ReduceError> {
        refolded(self, value)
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
        // A member known to terminate unfolds in its group's bodies to its selection out of the known members (`check_group`), read by value as the scope stands here, since an arm inside a body may since have bound a local the selection names. Every other local is a neutral: a reading names no `let`-bound one, its door having unfolded each ([`ByValue`]).
        let Subterm::Var(var) = &**name else {
            return None;
        };

        self.calls
            .member_value(var.as_free()?)
            .map(|member| self.scope.by_value(&member))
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

/// Every term in the machine's domain ([`accelerable`]), the representation-side gate and the whole of it. An equation in force is no reason to stand aside, since none answers a term that names no local: `Scope::refine` records only a local-bearing scrutinee and [`refined_reduct`] probes only a local-bearing form.
pub struct Accelerable;

impl Acceleration for Accelerable {
    fn takes(&self, term: &Term) -> bool {
        accelerable(term)
    }
}

/// The certifier's reduction strategy: everything unfolds, and what a term unfolds to is remembered — for the declaration if it is local-free, for as long as the equations in force stand if it is not — see the `memos` and `spend` modules for what that does and does not concede, and for why a hit is free.
///
/// **A reading's terms are by value already**, so the strategy reads what it is handed: a shared fold or analysis the reading called hands back terms built from the reading's own ([`ByValue`]).
impl Reducer for ByValue<'_, '_> {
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
    pub(crate) fn whnf(&mut self, term: Term) -> Result<Term, ReduceError> {
        // The level itself, charged when it is deeper than any this judgment has reached — see `Spend::enter_level`. What it buys is that depth is bounded by the budget rather than by how much stack the host handed the process, which would otherwise be the one resource this walk consumes without being counted.
        self.enter_level()?;
        let reduct = recurse(|| whnf_within(self, term));
        self.leave_level();

        reduct
    }
}

fn whnf_within(certifier: &mut ByValue, term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own reduct, asked of no table ([`weak_head_value`]): read by value already, it names no binder a `let` could give way for.
    if weak_head_value(&term) {
        return Ok(term);
    }

    // **The memo is consulted here, at every level, and not only where something outside reduction asks for one.**
    //
    // Probing only at the two `Reducer` methods would leave every internal call below — a scrutinee, an application's head, each turn of `force`'s loop, `expose_rec_tail`, `unfold_spelling` — re-deriving what the table already holds. Reaching every level is safe because the table a term belongs to is decided inside [`Memos`](super::Memos), on the lookup as well as the store: a local-free term by the tables that live for the declaration, a local-bearing one by the tables that live only as long as the equations in force.
    //
    // **The memo is asked before the case equations below, and that order rests on the recording rule.** A term the declaration-lived tables answer is local-free, and no equation is recorded under a local-free spelling (`curios_analysis::records_case_equation`), so no entry there can stand in for an answer an equation in force would give; a local-bearing entry is cleared wherever the equations in force change. `a_remembered_closed_term_answers_inside_an_arm_as_an_uncached_certifier_does` holds the first half, and fails once a local-free equation is recorded with this order kept; `a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under` holds the second.
    if let Some(remembered) = certifier.whnf_hit(&term, false) {
        return Ok(remembered);
    }

    // A closed term takes the machine: same rules, same counter, machine depth instead of one native frame per element. Stored under the same memo entry a strategy-derived reduct would be.
    if certifier.machine.takes(&term) {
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

    // A closed term takes the machine at the eliminator's demand; the recursive strategy ([`force`]) is for everything the gate declines.
    if certifier.machine.takes(&term) {
        // A forced value answers first, and a reduct that is no folded spelling is its own forced form and answers too, as the elaborator's `force_rec` reads its own table: a remembered answer is free in both checkers, so a demand of what was just reduced runs no machine.
        if let Some(remembered) = certifier.whnf_hit(&term, true).or_else(|| {
            certifier
                .whnf_hit(&term, false)
                .filter(|reduct| !reduct.is_folded())
        }) {
            return Ok(remembered);
        }
        let entry = term.clone();
        let value = closed_run(certifier, term, Demand::Forced)?;
        if !value.is_folded() {
            certifier.whnf_store(entry, true, value.clone());
        }

        return Ok(value);
    }

    force(certifier, term)
}

/// A stuck comparison under a guard recorded on its dual: the false arm of `n <= m` records `n <= m` alone, and `m < n` is that fact read the other way, so the dual answers with the literal negated. A strict order is spelled `a + 1 <= b` whichever way it was written, so the dual is the one other spelling of an order fact. Lookup only — nothing is recorded under it, so a guard still refines exactly what it was written as.
fn refined_spelling(certifier: &Certifier, term: &Term) -> Option<Term> {
    let Subterm::Intrinsic(intrinsic) = &**term else {
        return None;
    };
    let literal = certifier
        .refinement_of(&Term::intrinsic(dual_comparison(intrinsic)?))?
        .as_bool()?;
    Some(Term::intrinsic(Intrinsic::Bool(!literal)))
}

/// What an equation in force says of `term` by a spelling it was recorded under, `term` as it stands or another spelling of it ([`refined_spelling`]): the lookup both probe points make, recorded for a settlement under way.
fn refined_written(certifier: &mut ByValue, term: &Term) -> Option<Term> {
    certifier.record_written(term);

    certifier
        .refinement_of(term)
        .or_else(|| refined_spelling(certifier, term))
}

/// The span a refinement probe at a stuck reduct opens.
pub const WHNF_REFINED_REDUCT: &str = "whnf::refined_reduct";

/// The refinement probe at a stuck reduct the written spellings missed ([`refined_written`]): the reduced spellings, settled until one answers or none is left to settle.
///
/// **Why the escalation is here and not at the other probe point.** An equation is recorded under the scrutinee as written, and reduction reaches the scrutinee's *reduct* — `Le(s + l, len b)` instantiated at a call arrives as `Le(0 + n, len b)` and folds to a spelling the written key does not carry. The point before decomposition sees terms on the way in, where the written spelling is what matches; this point sees the forms reduction produced, which is exactly where a spelling that exists only as a reduct can appear.
///
/// **The local-bearing gate is the guard, not an optimization.** `Scope::refine` records only local-bearing written spellings, but a *reduced* spelling is whatever reduction returned and may well be local-free. Refusing to probe on a local-free term is what keeps every refined term local-bearing, which is the half of the evaluation memos' first invariant this component owns: a local-free term's entry outlives the arm, so a local-free term whose reduct came from a case equation is precisely the entry that could outlive the arm that justified it — where a local-bearing term's entry is cleared with the arm's equations and may. It is also what makes the deferral pay — an arm body of literals reduces to local-free forms and settles nothing at all.
///
/// **A settled spelling answers what the readers hold equal to it.** Where no settled spelling is the probe's, each is put to `curios_analysis::answers` with it: the rule the elaborator's reducer asks at the same point, so a guard respelled inside the theory — a sum commuted, a dual with its sides moved — is answered by both or by neither. A reduct's dual, and its sides respelled — a floor they share taken off — are the rule's to answer as well, so no spelling but the probe's own is compared with a reduct here; [`refined_spelling`] asks the dual of the written key, before anything is reduced, with no atom taken off.
///
/// **The reduced spellings meet in operand-canonical form.** A settled reduct is the key's weak-head form with each operand weak-head reduced, and the value probed against it is brought to the same form here, so that `x && true` under a `match x && g(7)` meets the key whose `g(7)` the settlement folded, and `x && h(7)` meets it too. A weak-head form alone would not do: a `&&` behind a stuck left leaves its right as written, and the two spellings would then differ by exactly the fold the escalation exists to see through. It is computed only on a miss under a live equation and only for a tagged intrinsic — a `head_key` — which is the gate the elaborator's `reduct_spelling` canonicalizes behind, and what keeps the two checkers reaching the same occurrences.
fn refined_reduct(certifier: &mut ByValue, value: &Term) -> Result<Option<Term>, ReduceError> {
    if !value.has_local_free() || !certifier.has_refinements() {
        return Ok(None);
    }

    profile!(WHNF_REFINED_REDUCT);
    let canonical = canonical_operands(certifier, value)?;
    // The binders the form names that are proofs, which the filter in front of every equation passes over.
    let proofs = certifier.proofs_named(&canonical)?;
    let admitted = admitted(certifier, &canonical, &proofs)?;
    // What a settled spelling's threshold must be for the shared rule to be asked of it.
    let thresholds = probe_thresholds(certifier, &canonical)?;
    let answer = put_to_reducts(certifier, &canonical, &thresholds, &admitted);
    // The equations the scan read: the admitted ones settled where it ended. One it left unsettled it never read, and one height up, with what it read standing, it reaches the answer it reached before it.
    let read = certifier.asked_among(&admitted);
    certifier.record_stuck(&canonical, &thresholds, &read);

    answer
}

/// The scan [`refined_reduct`] puts the stuck form `canonical` to, `thresholds` being the thresholds it meets a settled spelling at and `admitted` the equations the filter admitted for it: the settled spellings first, innermost first, then each unsettled admitted equation as it is settled, innermost first, until one answers or none is left.
///
/// **Each equation is read once, and its spelling where its turn comes.** A settlement settles no other equation's spelling at the height in view but the innermost one's own, which has had its turn wherever the filter admits it.
fn put_to_reducts(
    certifier: &mut ByValue,
    canonical: &Term,
    thresholds: &Thresholds,
    admitted: &[usize],
) -> Result<Option<Term>, ReduceError> {
    let unsettled = match settled_pass(certifier, canonical, thresholds, admitted)? {
        Pass::Answer(answer) => return Ok(Some(answer)),
        Pass::Unsettled(unsettled) => unsettled,
    };
    for index in unsettled {
        if certifier.settled_refinement(index).is_none() {
            let key = certifier.scope.equation(index).0.clone();
            certifier.settle_refinement(index, key)?;
        }
        let Some(Some(settled)) = certifier.settled_refinement(index) else {
            continue;
        };
        if settled.reduct == *canonical {
            return Ok(Some(settled.value));
        }
        if thresholds.meet(settled.threshold.as_ref())
            && let Some(answer) =
                answered(certifier, index, canonical, &settled.reduct, &settled.value)?
        {
            return Ok(Some(answer));
        }
    }

    // What a lookup that asked conversion would have been put to: the equations this stuck form could be the term of, each settled and none answering.
    if let asked @ 1.. = admitted.len() {
        sample!("whnf::missed_lookup", asked);
    }
    Ok(None)
}

/// What a scan's pass over the equations in force found for a stuck form.
enum Pass {
    /// A settled spelling answers: the value it gives the form.
    Answer(Term),
    /// None does, and these are the admitted equations with no spelling at the height in view, innermost first.
    Unsettled(Vec<usize>),
}

/// The span a scan's pass over the equations in force opens, once a probe.
pub const WHNF_SCAN: &str = "whnf::scan";

/// A scan's one pass over the equations in force, before a settlement is paid for: each settled spelling compared with `canonical`, then each settled one among `admitted` put to the rule both reducers share. A term the carriers' readers hold equal to a key, or to a key negated, is the key's term, and so is one the certifier's own conversion says is; one whose threshold the form does not meet is passed over unread, the rule being silent of it.
///
/// **Its span is opened once a probe**, so its calls beside [`WHNF_REFINED_REDUCT`]'s tell a scan that passes over the equations again.
fn settled_pass(
    certifier: &mut ByValue,
    canonical: &Term,
    thresholds: &Thresholds,
    admitted: &[usize],
) -> Result<Pass, ReduceError> {
    profile!(WHNF_SCAN);
    if let Some(refined) = certifier.refinement_of_reduct(canonical) {
        return Ok(Pass::Answer(refined));
    }
    let mut unsettled = Vec::new();
    for &index in admitted {
        match certifier.settled_refinement(index) {
            Some(Some(settled)) => {
                if thresholds.meet(settled.threshold.as_ref())
                    && let Some(answer) =
                        answered(certifier, index, canonical, &settled.reduct, &settled.value)?
                {
                    return Ok(Pass::Answer(answer));
                }
            }
            Some(None) => {}
            None => unsettled.push(index),
        }
    }

    Ok(Pass::Unsettled(unsettled))
}

/// The positions of the equations in force `candidate` could be the term of (`curios_analysis::could_answer`), each asked once a probe: what the probe puts it to, and settles. `proofs` is the binders `candidate` names that are proofs.
///
/// **Read with every equation withheld and asking nothing** ([`ByValue::withholding`], [`ByValue::plainly`]). A part the filter reduces is then a reduction no probe interrupts: with the equations in force, reducing a stuck part would probe them in turn, its own filter reducing the part's parts, and probes would nest as deep as the form goes. A part only an equation takes apart is read as it stands, toward refusal, and what the bracket read goes with it.
fn admitted(
    certifier: &mut ByValue,
    candidate: &Term,
    proofs: &[Free],
) -> Result<Vec<usize>, ReduceError> {
    let keys = certifier.keys_in_force();
    let admitted = certifier.withholding(0, |certifier| {
        certifier.plainly(|certifier| {
            could_answer(
                certifier,
                keys.iter().map(|(_, key)| key),
                candidate,
                proofs,
            )
        })
    })?;

    Ok(admitted.into_iter().map(|at| keys[at].0).collect())
}

/// The spelling of the equation at `index` at `height`, past its own, where it is its spelling one height down: kept, with nothing reduced. `None` where it is not, and where no probe has asked for the spelling one height down, which leaves it to be settled as before.
///
/// **One height up, a settlement again is the same reduction where the equation the height adds answers none of the forms it asks and every equation it reads stands as it did.** The spelling at `height` is the equation's own spelling reduced on with every equation before `height` but itself in view, each read one height down, and the one a height down is the same reduction without the equation at `height - 1`, each read a height further down. So where that equation answers none of the forms the spelling one height down put to the equations ([`Probes`]), at either point reduction asks, and every equation its scan read at its stuck forms is spelled at `height - 1` as at `height - 2`, every probe is answered as it was and the reduction takes each step it took.
///
/// **Kept only from what a probe has asked.** The spelling one height down, and each spelling its scan read one height down from that, are ones a probe has asked for there; where one has not, the spelling is settled as it would be with nothing kept. So a kept spelling stands where a settlement would have been paid, one for one, and keeping reduces nothing a settlement would not: a probe asked only far up a frame settles once from the equation's own spelling, as before. **The first height past its own is settled**: a spelling again records what it asks, and the equation's own spelling was settled from its key, whose reduction asked other things. **And nothing is kept while an arm's restatement sets an equation aside**, since the equations in force at a height are then not the ones a spelling there was settled with.
pub fn kept_spelling(
    certifier: &mut ByValue,
    index: usize,
    height: usize,
) -> Result<Option<Again>, ReduceError> {
    if height <= index + 2 || certifier.scope.sets_aside() {
        return Ok(None);
    }
    // The height one down, which is also the position of the equation the step up to `height` adds.
    let below = height - 1;
    let Some(spelled) = certifier.scope.again(index, below, certifier.plain()) else {
        return Ok(None);
    };
    let (reduct, threshold, probes) = (
        spelled.reduct.clone(),
        spelled.threshold.clone(),
        spelled.probes.clone(),
    );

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
        threshold,
        probes,
        unchanged: true,
    }))
}

/// Whether the equation at `added` answers one of `probes` in the view in force, as the reduction that recorded them would have met it there: by its written or its resolved spelling, a form asked about as it stands or a dual of one; or where the filter admits a stuck form for it, by its own reduced spelling being the form or by what [`answered`] says of the two, settling that spelling where no probe has.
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
    for written in probes.written() {
        let dual = match &**written {
            Subterm::Intrinsic(intrinsic) => {
                dual_comparison(intrinsic).is_some_and(|dual| met(&Term::intrinsic(dual)))
            }
            _ => false,
        };
        if met(written) || dual {
            return Ok(true);
        }
    }

    for stuck in probes.stuck() {
        let canonical = &stuck.form;
        let proofs = certifier.proofs_named(canonical)?;
        let admitted = certifier.withholding(0, |certifier| {
            certifier.plainly(|certifier| could_answer(certifier, [&key], canonical, &proofs))
        })?;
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
        let met = stuck
            .thresholds
            .meet(certifier.scope.own_threshold(added, certifier.plain()));
        if let Some(Some(reduct)) = certifier.scope.own_reduct(added, certifier.plain())
            && (reduct == *canonical
                || met && answered(certifier, added, canonical, &reduct, &value)?.is_some())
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

/// What the equation at `index` says of the stuck form `term`, its reduced spelling `key` and its case `value`: the shared rule's answer, and where the rule hands a question back, the certifier's conversion's — unless reduction is plain, which asks nothing.
///
/// The elaborator's reducer takes the same steps in the same order, each checker asking its own conversion.
fn answered(
    certifier: &mut ByValue,
    index: usize,
    term: &Term,
    key: &Term,
    value: &Term,
) -> Result<Option<Term>, ReduceError> {
    Ok(match answers(certifier, term, key, value)? {
        Answered::Value(value) => Some(value),
        Answered::Silent => None,
        _ if certifier.plain() => None,
        Answered::Atoms(atoms) => {
            let mut classes = asked_classes(certifier, &atoms)?;
            answers_classed(certifier, term, key, value, &mut classes)?
        }
        Answered::Whole => certifier
            .asked_scrutinee(index, term, key)?
            .then(|| value.clone()),
    })
}

/// A stuck operation folded once more over its operands as classed, its opaque atoms by the certifier's own conversion and the operations among them by their own readers, where that decides more than the fold did (`curios_analysis::refold`): `None` where the algebra declares it no operation, or where the fold over the classed operands still stands at the operation. Conversion is asked only where some two of its atoms may be one.
///
/// **Reduction asks conversion here, at a missed equation and at a one-arm match of a proposition ([`unread_payload`]), and nowhere else.** A fold pairs atoms by identity, so two atoms that convert without being identical — a call under two proofs of its bound, two calls whose arguments commute a sum — left `f(a + b) == f(b + a)` stuck where conversion holds its sides one term, and conversion was no congruence under the fold. Each checker asks its own conversion, the elaborator's reducer at the same point.
///
/// **Only of a term that names a local, and never by plain reduction.** A local-free term's reduct is remembered for the declaration and must be one function of the definition store whichever reduction takes it, so nothing is asked of it; and plain reduction asks nothing at all ([`ByValue::plainly`]), which is what answers a question and what a shared analysis reads by.
///
/// **What a stuck fold's walk found is kept for the fold above it.** A reduction folds a spine from its leaves, so each operand of a stuck operation was a stuck operation a moment before: its classification is looked up ([`Certifier::classification`]) and extended, and the operation's own is filed where its fold stands, so a long spine is classified once and not once for each level.
fn refolded(certifier: &mut ByValue, value: &Term) -> Result<Option<Term>, ReduceError> {
    if certifier.plain() || !value.has_local_free() {
        return Ok(None);
    }
    let Subterm::Intrinsic(operation) = &**value else {
        return Ok(None);
    };
    // What each operand's own stuck fold found, so the walk extends it rather than walking the operand again.
    let kept = read_operands(operation)
        .iter()
        .map(|operand| certifier.classification(operand))
        .collect::<Vec<_>>();
    let mut within = atoms_within(certifier, operation, &kept)?;
    match within.classable() {
        true => {
            // What a stuck fold puts to conversion: the atoms it pairs, where some two may be one.
            sample!("whnf::classable_fold", within.atoms());
            asked_within(certifier, &mut within)?;
        }
        // Nothing is put to conversion, and the readers still class the operation's nodes.
        false => within.open(),
    }
    let (folded, classification) = refold(certifier, operation, within, &kept)?;
    if folded.is_none()
        && let Some(classification) = classification
    {
        certifier.keep_classification(value.clone(), classification);
    }
    Ok(folded)
}
