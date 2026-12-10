#[cfg(test)]
mod cache_tests;
#[cfg(test)]
mod certifier_agreement_tests;
#[cfg(test)]
mod closed_fold_tests;
#[cfg(test)]
mod intrinsic_tests;
#[cfg(test)]
mod partial_arithmetic_tests;
#[cfg(test)]
mod question_tests;
#[cfg(test)]
mod refinement_tests;
#[cfg(test)]
mod rule_tests;
#[cfg(test)]
mod settlement_tests;
#[cfg(test)]
pub mod test_support;

use {
    super::{
        Context, EntryName, Height, KeyHead, Probes, ScrutineeEntry, Settled, SpelledAgain, Stuck,
        hold_at_one_instance, levels_clash_to_conversion, zonk_solved_term_metas,
    },
    crate::{
        Binders, Error, apply_param_types, asked_of_atoms, classing, is_prop,
        locals_outside_spines, looked_up, reduce_with, same_uncommitted, sort_of, unfolded_with,
    },
    curios_analysis::{
        Answered, ClassAsked, ClassFound, Classes, Driver, HeldHeads, IntrinsicDriver, Judge,
        ReadsProofs, ScrutineeRead, Thresholds, Within, answers, answers_classed, atoms_within,
        case_target_indices, could_answer, equation_threshold, pinned_instance, probe_thresholds,
        read_operands, read_scrutinee, read_scrutinee_classed, refold, tested_arm,
    },
    curios_common::{SyntaxRegistry, recurse},
    curios_core::{
        Advance, Applications, Apply, Argument, Atom, Bound, Build, Carrier, Cases, ClosedHost,
        ClosedMemo, Cost, Demand, Entry, Free, FreeMonoid, Func, FuncType, Global, Hearing,
        InductDecl, InductType, Instance, Intrinsic, Layer, Let, Match, Metavar, Obtains, Operand,
        Polarity, Probe, Proj, Quality, Rec, RecGroup, ReduceError, Reducer, Sort, Struct,
        StructDecl, StructType, Subterm, Telescope, Term, Tuple, TupleType,
        UniverseConstraintOrigin, UniverseParam, Universes, Var, Variance, Variant, Visit,
        accelerable, eta_head, instantiate_universes, probe_spellings, project_literal,
        reduce_closed, reduce_intrinsic, switch_arm, universe_params, weak_head_value,
    },
    curios_surface::{IntrinsicForm, Spellable, Spelling, intrinsic_form, intrinsic_global},
    curios_tracing::{profile, sample},
    std::{
        cmp::Reverse,
        collections::{BTreeSet, HashMap},
        ops::ControlFlow,
        rc::Rc,
        slice,
    },
};

/// The elaborator's side of the closed-machine seam: the same delta `reduce_var` and `reduce_instance` perform, handed to the shared machine so a closed term evaluates at machine depth under this strategy's own charges.
impl ClosedHost for Context<'_> {
    fn closed_body(&self, name: &Free) -> Option<&Term> {
        self.var_reduct(name)
    }

    fn stated_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Vec<Term>>, ReduceError> {
        Ok(match stated(self, instance, tag)? {
            Said::Stated(stated) => Some(stated.payload),
            Said::Silent | Said::Open => None,
        })
    }

    fn closed_body_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.value_at(name, universes)
    }

    fn payload_proofs(&self, family: &Global, tag: &Atom) -> Vec<bool> {
        self.payload_proofs(family, tag)
    }

    fn closed_memo(&mut self) -> &mut ClosedMemo {
        self.closed_memo_mut()
    }
}

/// `term` as its solutions spell it, where that is a term the closed machine takes and `term` as written is not: closed, and every metavariable it holds solved.
///
/// **A solved metavariable is not an open one.** A hidden member unification has solved — the `@A` of `/std/Parse/run`, of `/std/Eq` — is spelled as its metavariable until its declaration is zonked, and the certifier is handed the term with the solution in its place. Asked of the term as written, the gate declines every closed claim that leaves a member to inference: the recursive strategy reduces it from the top, the machine run on each closed piece it meets under a memo of its own, and answers by name where the machine answers by value, a constructor over everything it left unentered, which the solver then commits a metavariable to and re-validation types whole.
///
/// **Substituted only where a run or a remembered reduct follows.** A term over a free variable, or over a metavariable left open, is the recursive strategy's as written, and [`solved_through`] tells before anything is substituted, so the walk that writes the solutions in is paid by a term the machine then takes.
fn solved_spelling(context: &Context, term: &Term) -> Option<Term> {
    let closed_but_for_solutions =
        term.has_metavar() && !term.has_local_free() && solved_through(context, term);
    if !closed_but_for_solutions {
        return None;
    }

    Some(zonk_solved_term_metas(context, term)).filter(accelerable)
}

/// Whether every metavariable `term` holds is solved, and every one its solution holds, through to terms that hold none: what substitution turns into a term with no metavariable. Each solution is read once, and the reading stops at the first metavariable left open.
///
/// **A recursive slot is left open here.** Substitution spells a filled slot by its member's name ([`Context::rec_slot_name`]), and the name is defined as the slot, so the spelling [`solved_spelling`] would hand over unfolds to the term it was taken from and the gate would be asked again for as long as the budget lasts. Reduction is what opens a slot into its body, in the recursive strategy.
fn solved_through(context: &Context, term: &Term) -> bool {
    let mut read = BTreeSet::new();
    let mut pending = vec![term.clone()];

    while let Some(next) = pending.pop() {
        let open = next.any_metavar(&mut |id| {
            if !read.insert(id) {
                return false;
            }

            match context.metavar_solution(id) {
                Some(solution) if !context.is_rec_slot(id) => {
                    if solution.has_metavar() {
                        pending.push(solution.clone());
                    }
                    false
                }
                _ => true,
            }
        });
        if open {
            return false;
        }
    }

    true
}

/// The elaborator's reduction strategy, supplied to `curios-core`'s intrinsic folds. It is the full-strength one: definitions unfold, metavariables resolve, scrutinee refinements fire, and every step is charged against the declaration's budget.
///
/// **A reduct is handed over with its solved metavariables substituted.** A fold pairs by identity — a summand with a summand, a remainder with its quotient's dividend — and reduction opens nothing inside a stuck call, where an operator still reaches its concept through a witness metavariable of its own, solved and not yet spliced: two occurrences of `f(a + b)` are two terms until both are substituted. The certifier is handed substituted terms, so read as they stand the elaborator alone would refuse what a fold decides.
impl Reducer for Context<'_> {
    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        unfold_kept_call(self, term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        let reduct = reduce(self, term)?;
        Ok(zonk_solved_term_metas(self, &reduct))
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        let reduct = reduce_forced(self, term)?;
        Ok(zonk_solved_term_metas(self, &reduct))
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        Context::spend(self, cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        self.fresh(hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        self.hearing_in_force()
    }
}

/// The elaborator's side of the shared-analysis seam.
///
/// Both methods are `typing`'s wrappers: they exist so a failure reaches the user as a placed diagnostic naming the offending term rather than as a bare `ReduceError`, which is precisely the split [`Driver::Error`] formalizes.
impl Driver for Context<'_> {
    type Error = Error;

    /// Plain reduction, as the seam asks: a shared analysis borrows no opinion of the elaborator's conversion through the term it reads. A call reduction kept is unfolded to the stuck `match` its unfolding is, the form every analysis reads a type in.
    fn force(&mut self, term: &Term) -> Result<Term, Self::Error> {
        self.plainly(|context| {
            let reduced = reduce_with(context, term)?;
            unfolded_with(context, &reduced)
        })
    }

    /// [`Driver::force`]: the elaborator grades only by walks minting every binder they grade (`group_totality`), an item's, a member's turn and conversion's unfolding gate, so no equation in force names one.
    fn force_graded(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Driver::force(self, term)
    }

    fn assumption(&self, name: &Free) -> Option<&Term> {
        Context::assumption(self, name)
    }

    /// A local binder in scope, whether assumed or kept as a `let` definition.
    fn is_local(&self, name: &Free) -> bool {
        Context::assumption(self, name).is_some() || self.definition_body(name).is_some()
    }

    fn fresh(&mut self, hint: Option<&str>) -> Free {
        Context::fresh(self, hint)
    }

    fn unfold(&self, name: &Free) -> Option<&Term> {
        self.definition_body(name)
    }

    fn body(&self, name: &Global) -> Option<&Term> {
        self.declaration_body(name)
    }

    fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        Context::induct_decl(self, name)
    }

    fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        Context::struct_decl(self, name)
    }

    /// The vector the family's entry carries, which is this checker's own: each declaration decides its entries' vectors as it is published.
    fn polarity(&self, name: &Global, index: usize) -> Polarity {
        Context::induct_decl(self, name)
            .map(|declaration| declaration.polarity(index))
            .or_else(|| {
                Context::struct_decl(self, name).map(|declaration| declaration.polarity(index))
            })
            .unwrap_or(Polarity::Mixed)
    }

    /// The context's own record of what it judged, which `Context::judged` states.
    fn judged(&self, name: &Global) -> Result<bool, Self::Error> {
        Ok(Context::judged(self, name))
    }

    fn applications(&self, name: &Global) -> Option<Applications> {
        self.definition_applications(name)
    }

    fn obtains(&self, name: &Global) -> Option<Obtains> {
        self.definition_obtains(name)
    }

    /// What the arms in force refine (`Context::in_force_refinements`), their solved metavariables materialized. A solved one stands over a spine of the locals in scope where it was born and would read as naming them, so a case value holding one, as a proof's does whose type argument was inferred, would reach every local there, and the occurs check would refuse a solution the certifier takes. Nothing else is respelled: a refined variable and a local definition stay the names a reader follows to what they stand for.
    fn refined(&self) -> Vec<(Term, Term)> {
        self.in_force_refinements()
            .into_iter()
            .map(|(refined, value)| {
                (
                    zonk_solved_term_metas(self, &refined),
                    zonk_solved_term_metas(self, &value),
                )
            })
            .collect()
    }

    fn universe_floor(&self) -> usize {
        self.in_force_refinements()
            .iter()
            .flat_map(|(refined, value)| {
                universe_params(refined)
                    .into_iter()
                    .chain(universe_params(value))
            })
            .map(|UniverseParam(index)| index + 1)
            .max()
            .unwrap_or(0)
    }

    fn held_kept(&self, group: &RecGroup) -> Option<Option<HeldHeads>> {
        Context::held_kept(self, group)
    }

    fn keep_held(&mut self, group: RecGroup, held: Option<HeldHeads>) {
        Context::keep_held(self, group, held);
    }

    /// The vector the entry of `name` carries.
    fn variance(&self, name: &Global, index: usize) -> Variance {
        self.induct_decl(name)
            .map(|declaration| declaration.variance(index))
            .or_else(|| {
                self.struct_decl(name)
                    .map(|declaration| declaration.variance(index))
            })
            .unwrap_or(Variance::Invariant)
    }
}

impl Judge for Context<'_> {
    /// Classified as the certifier's lookup classifies it, the two sorts held to one quality: a quality left to a caller or to inference fits only itself, which is what the certifier finds at each assignment it judges the declaration at. The levels are this checker's to infer: the relation the answer needs is recorded where the store stays consistent with it (`UniverseSolver::settle_leq`), so the declaration's scheme states it and the certifier, which decides under that scheme, answers alike.
    fn sort_below(&mut self, type_: &Term, universe: &Term) -> Result<bool, Self::Error> {
        let Subterm::Sort(Sort {
            quality,
            level: upper,
        }) = &*reduce_with(self, universe)?
        else {
            return Ok(false);
        };
        let above = self.universes().quality(*quality);
        let upper = upper.clone();
        let below = sort_of(self, type_).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(type_.clone(), refusal)
            })
        })?;

        Ok(below.quality == above
            && self.universes_mut().settle_leq(
                below.level,
                upper,
                UniverseConstraintOrigin::Converted,
            ))
    }

    /// Typing's reduction, outside `Context::plainly`: a missed equation and two atoms that may be one are asked of this checker's conversion.
    fn force_asking(&mut self, term: &Term) -> Result<Term, Self::Error> {
        reduce_with(self, term)
    }

    /// Conversion's lookup (`looked_up`), under no binder: the unifier hands closed terms.
    fn looked_up(&mut self, term: &Term) -> Result<Option<Term>, Self::Error> {
        looked_up(self, &Binders::default(), term).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(term.clone(), refusal)
            })
        })
    }
}

/// Which parts of a stuck form the elaborator's conversion reads nowhere, for the filter in front of an arm's equation: each part at the type that conversion compares it at — an application's arguments at its head's function type (`apply_param_types`), a constructor's parameters and a type former's parameters and indices at its family's arity, a structure type's parameters at its declaration's, a constructor's payload and a struct literal's fields at the declaration's telescope, each opened at the parts before it, and an operation's operands at its signature — where `is_prop`, asked plainly, holds it a proposition. The certifier's `proof_parts`, by the elaborator's own lookups; a refusal that is no exhaustion of the budget is that no part is known to be a proof.
impl ReadsProofs for Context<'_> {
    fn proof_parts(&mut self, term: &Term) -> Result<Vec<usize>, ReduceError> {
        let typed = match &**term {
            Subterm::Apply(apply) => {
                let types =
                    apply_param_types(self, &Binders::default(), &apply.head, &apply.arguments)?;
                apply
                    .params()
                    .map(Term::identity)
                    .zip(types.unwrap_or_default())
                    .collect()
            }
            Subterm::Variant(variant) => {
                let mut typed =
                    self.family_parts(&variant.name, &variant.universes, &variant.params, &[])?;
                let telescope = self
                    .induct_facet(&variant.name, &variant.universes, |at| {
                        at.payload(&variant.tag, &variant.params).transpose()
                    })
                    .transpose()
                    .map_err(ReduceError::Universe)?
                    .flatten();
                typed.extend(typed_parts(telescope, &variant.payload));
                typed
            }
            Subterm::InductType(family) => self.family_parts(
                &family.name,
                &family.universes,
                &family.params,
                &family.indices,
            )?,
            Subterm::StructType(structure) => {
                let telescope = match self.struct_decl(&structure.name).cloned() {
                    Some(declaration) => Some(
                        declaration
                            .universe_context
                            .read_at(&declaration.arity, &structure.universes)
                            .map_err(ReduceError::Universe)?,
                    ),
                    None => None,
                };
                typed_parts(telescope, &structure.params)
            }
            Subterm::Struct(record) => {
                let telescope = match self.struct_decl(&record.name).cloned() {
                    Some(declaration) => Some(
                        declaration
                            .universe_context
                            .read_at(&declaration.arity, &record.universes)
                            .map_err(ReduceError::Universe)?
                            .open(&record.params.iter().collect::<Vec<_>>()),
                    ),
                    None => None,
                };
                typed_parts(telescope, &record.fields)
            }
            Subterm::Intrinsic(operation) => {
                let signature = operation.signature(&self.syntax());
                operation
                    .operands()
                    .into_iter()
                    .zip(signature.operands)
                    .filter_map(|(operand, typed)| match typed {
                        Operand::At(type_) => Some((operand.identity(), type_)),
                        _ => None,
                    })
                    .collect()
            }
            _ => Vec::new(),
        };
        let mut proofs = Vec::new();
        for (part, type_) in typed {
            let proof = self
                .plainly(|context| is_prop(context, &type_))
                .probed_refusal()?
                .unwrap_or(false);
            if proof {
                proofs.push(part);
            }
        }

        Ok(proofs)
    }
}

impl Context<'_> {
    /// The type the family `name`'s arity gives each of `params`, then each of `indices` at the telescope it terminates in, opened at the parameters, beside the part's identity: the types `compare_induct_type` compares an instance's arguments at. Empty where the arity holds no such telescope.
    fn family_parts(
        &mut self,
        name: &Global,
        universes: &Universes,
        params: &[Term],
        indices: &[Term],
    ) -> Result<Vec<(usize, Term)>, ReduceError> {
        let arity = self
            .induct_facet(name, universes, |at| at.arity())
            .transpose()
            .map_err(ReduceError::Universe)?;
        let Some(arity) = arity.filter(|arity| arity.len() == params.len()) else {
            return Ok(Vec::new());
        };
        let mut types = Vec::with_capacity(params.len() + indices.len());
        let rest = arity.walk(params, |_, _, type_| -> Result<(), ReduceError> {
            types.push(type_.clone());
            Ok(())
        })?;
        if rest.len() == indices.len() {
            rest.walk(indices, |_, _, type_| -> Result<(), ReduceError> {
                types.push(type_.clone());
                Ok(())
            })?;
        }

        Ok(params
            .iter()
            .chain(indices)
            .map(Term::identity)
            .zip(types)
            .collect())
    }
}

/// The type `telescope` gives each of `parts`, each entry opened at the parts before it, beside the part's identity.
fn typed_parts<B: Bound>(telescope: Option<Telescope<B>>, parts: &[Term]) -> Vec<(usize, Term)> {
    let Some(telescope) = telescope else {
        return Vec::new();
    };
    let mut cursor = telescope.cursor();
    let mut typed = Vec::new();
    for part in parts {
        let Some(Entry { domain: type_, .. }) = cursor.entry() else {
            break;
        };
        cursor.advance(part.clone());
        typed.push((part.identity(), type_));
    }

    typed
}

enum Reduce {
    Continue(Term),
    Break(Term),
}

/// Open a `rec` group's tail over structural folded member terms. This is a pure binder operation: it neither mints names nor mutates the context.
pub fn unfold_rec(context: &mut Context, rec: Rec) -> Result<Term, ReduceError> {
    let members = rec.group().members();
    context.spend(Cost::unfolding(members.len() as u64))?;

    let refs = members.iter().collect::<Vec<_>>();

    Ok(rec.tail().open(&refs))
}

/// Expose only `Rec` binding syntax, without unfolding a selected member's fixed point. This strips down to the projection `rec f = ...; f` denotes, preserving the folded recursive call as the canonical neutral.
fn expose_rec_tail(context: &mut Context, mut term: Term) -> Result<Term, ReduceError> {
    loop {
        // A projection is the fixed point of this unfolding: opening its tail over the group yields the same term, so stripping stops here.
        if term.as_rec_proj().is_some() {
            return Ok(term);
        }

        match Term::unwrap_or_clone(term) {
            Subterm::Rec(rec) => {
                let tail = unfold_rec(context, rec)?;
                term = reduce(context, tail)?;
            }
            other => return Ok(other.into()),
        }
    }
}

/// Delta-unfold one folded recursive application. Ordinary reduction does not call this: eliminators and conversion use it only when the folded call's result shape is demanded or must be compared with a differently-shaped term.
pub fn unfold_rec_apply(context: &mut Context, apply: Apply) -> Result<Option<Term>, ReduceError> {
    let Apply { head, arguments } = apply;
    let head = reduce(context, head)?;
    let head = expose_rec_tail(context, head)?;

    // A projection is the shape a *recursive* member keeps: opening the group's tail over its own members reproduces it, which is where `expose_rec_tail` stops. A member that does not occur in its own body has no fixed point to keep, so the same opening reduces past the projection to the member's value, and the applicable term is then the exposed head itself. Both are the one beta step this function exists to take, and taking only the first would leave the other spelling folded with its answer in hand — an `induct`'s type constructor lowers into a `rec` whatever its arity, so a caller reaching the unfolded spelling would see a nominal type and one reaching the folded spelling a stuck application, and a checker reading the two would disagree about the same declaration.
    let body = match head.as_rec_proj() {
        Some((group, index)) => {
            let body = reduce(context, group.member_body(index))?;

            force_rec(context, body)?
        }
        None => head,
    };
    let telescope = match Term::unwrap_or_clone(body) {
        // Applied to as many arguments as it binds, as [`reduce_apply`] takes its β step: a member applied in part is no call to unfold.
        Subterm::Func(Func { telescope, .. }) if telescope.len() == arguments.len() => telescope,
        // The head is itself a folded call: a member whose result is a function, applied past its own parameters. Unfolding that call one step and applying what it becomes to what is left is this application's one step, which is what lets a demand reach through `f(a)(b)` to `f(a)` — read one level deep, the outer application would be a neutral nothing unfolds.
        Subterm::Apply(inner) => {
            return Ok(unfold_rec_apply(context, inner)?.map(|unfolded| {
                Subterm::Apply(Apply {
                    head: unfolded,
                    arguments,
                })
                .into()
            }));
        }
        // The head is a folded call projected by a field: a member whose result is a record, its field applied, as a recursive witness's method is called. Unfolding the projected call one step and applying what the field becomes is this application's one step.
        Subterm::Proj(inner) => {
            return Ok(unfold_rec_proj(context, inner)?.map(|unfolded| {
                Subterm::Apply(Apply {
                    head: unfolded,
                    arguments,
                })
                .into()
            }));
        }
        _ => return Ok(None),
    };
    context.spend(Cost::beta(arguments.len() as u64))?;
    let param_refs = arguments
        .iter()
        .map(|argument| &argument.term)
        .collect::<Vec<_>>();

    Ok(Some(telescope.open(&param_refs)))
}

/// Delta-unfold one folded call projected by a field: the call unfolded one step, and the field of the record it becomes. `None` where the projection is of no folded call, or the step exposes no record that holds the field.
fn unfold_rec_proj(context: &mut Context, proj: Proj) -> Result<Option<Term>, ReduceError> {
    let Proj { head, field } = proj;
    let head = reduce(context, head)?;
    let head = expose_rec_tail(context, head)?;

    let unfolded = match head.as_rec_proj() {
        Some((group, index)) => reduce(context, group.member_body(index))?,
        None => {
            let step = match Term::unwrap_or_clone(head) {
                Subterm::Apply(inner) => unfold_rec_apply(context, inner)?,
                Subterm::Proj(inner) => unfold_rec_proj(context, inner)?,
                _ => None,
            };
            match step {
                Some(step) => reduce(context, step)?,
                None => return Ok(None),
            }
        }
    };

    Ok(project_literal(&field, force_rec(context, unfolded)?).ok())
}

/// Force a `rec` group in WHNF position. The main loop treats a `Rec` node as a normal form, so an eliminator that demands its value unfolds it here and re-reduces, repeating if the opened tail is itself a `rec`. A non-productive group spins until the step budget runs out — exactly as a top-level `rec` does.
///
/// The force either reaches a value some eliminator can absorb or keeps a call it unfolded. What it keeps is decided by whether an unfolding got anywhere, and there are three ways for it to have done so: a **head constructor** is progress by productivity, a reduct **free of the group** is progress by termination, and **another call** is progress by computation, its match taken apart. So of the calls it unfolds, the force keeps the last whose group the neutral form it ends on still names, and that form where it names none: what is discarded is the unfolding of the call kept, which is its body stuck at the call's arguments, and which a reader would read again on every path that reaches it where it reads the call once, by its group ([`Unfolded`]).
///
/// Testing the head alone would conflate *neutral because stuck* with *neutral because that is the answer*: `go(0, acc)` reduces correctly to `acc`, and throwing that bare `Var` away would make the base case of any lemma about an accumulator unprovable in decided form. Testing occurrence alone would conflate *restuck* with *productive* and discard `cons(x, go(k, …))`. Each half is load-bearing over the fixed prelude, where thousands of decisions reach each arm.
///
/// **Every group is asked alike**, the forced term's own and each one the chain reaches. Asking only whether the forced term's own comes back hands back the call the chain began with, whatever arms it took on the way: `rank(next(r), next(s))` is `rank(r, s)`, and handed back it would convert with nothing it computes to. The call kept is the first a force of it would unfold, so the rule is idempotent — `force(force(t)) = force(t)` — and what it decides is completeness, not whether the reducer stops; the budget spent per iteration already does that. The certifier's `force` keeps the same, and so does the closed machine, by a guard a call.
///
/// A block is kept where its tail is itself the stuck form. Where its tail reaches a call that sticks, that call is kept as any other is.
///
/// A call of a definition the main loop kept ([`kept_call`]) is its own forced form, neutral as the stuck `match` it unfolds to is: a folded call, as `documentation/design/soundness/conversion-recurrence.md` states one.
fn force_rec(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own forced form, asked of no table ([`weak_head_value`]).
    if weak_head_value(&term) {
        return Ok(term);
    }

    // A closed term takes the machine at the eliminator's demand; the recursive loop below is the strategy for everything the gate declines.
    //
    // The forced value is remembered apart from the reducts ([`Context::remember_forced`]) unless it is a folded recursive spelling. Plain reduction leaves a recursive call folded where forcing unfolds it, so a plain probe served a forced value would answer by whether a forced demand had run first. Without this store the elaborator would re-run the machine for every position that demands the same closed value — checking, conversion and re-validation each paying a `Str` literal's full scan while the certifier replays its memo.
    if accelerable(&term) {
        // A forced value answers first. A reduct that is no folded spelling is its own forced form and answers too; one that is has nothing to serve, and the machine runs.
        if let Some(cached) = context.cached_forced(&term).or_else(|| {
            context
                .cached_reduced(&term)
                .filter(|cached| !cached.is_folded())
        }) {
            return Ok(cached);
        }
        let entry = term.clone();
        let result = reduce_closed(context, term, Demand::Forced)?;
        if !result.is_folded() {
            context.remember_forced(entry, &result);
        }

        return Ok(result);
    }

    // The same demand of the term as its solutions spell it ([`solved_spelling`]), which the gate above takes.
    if let Some(solved) = solved_spelling(context, &term) {
        return force_rec(context, solved);
    }

    let mut calls = Unfolded::forced(demanded_group(context, &term)?, &term);
    let mut term = term;
    loop {
        context.spend(Cost::STEP)?;

        // Unfolding a projection means stepping to the member's body; unfolding any other `rec` means opening its tail.
        if let Some((group, index)) = term.as_rec_proj() {
            let body = group.member_body(index);
            term = reduce(context, body)?;
            continue;
        }

        // The term itself, for a call to be recorded or kept as: one built again from its parts is equal, and what is remembered of a term — its hash, what it mentions — is found again for it.
        let call = term.clone();
        match Term::unwrap_or_clone(term) {
            Subterm::Rec(rec) => {
                let tail = unfold_rec(context, rec)?;
                term = reduce(context, tail)?;
            }
            // A call of a definition reduction kept is neutral as the stuck `match` it unfolds to is: plain reduction has unfolded it already, so unfolding it again here would only reach the call once more, at the cost of an unfolding at every demand.
            Subterm::Apply(apply) if is_call(&Subterm::Apply(apply.clone()).into()) => {
                return Ok(calls.kept(Subterm::Apply(apply).into()));
            }
            // An application no unfolding opens is neutral as a `match` on a variable is, and kept by the same test.
            Subterm::Apply(apply) => match unfold_rec_apply(context, apply)? {
                Some(unfolded) => {
                    calls.record(context, call)?;
                    term = reduce(context, unfolded)?;
                }
                None => return Ok(calls.kept(call)),
            },
            // A projection of a folded call is that call's path, unfolded and kept by the same test; any other projection no unfolding opens is neutral.
            Subterm::Proj(proj) => match unfold_rec_proj(context, proj)? {
                Some(unfolded) => {
                    calls.record(context, call)?;
                    term = reduce(context, unfolded)?;
                }
                None => return Ok(calls.kept(call)),
            },
            other => {
                let neutral = matches!(
                    other,
                    Subterm::Match(_)
                        | Subterm::Var(_)
                        | Subterm::Instance(_)
                        | Subterm::Metavar(_)
                        | Subterm::Proj(_)
                );
                let reduct: Term = other.into();

                // A head was exposed, so the unfolding produced something an eliminator can absorb.
                if !neutral {
                    return Ok(reduct);
                }

                return Ok(calls.kept(reduct));
            }
        }
    }
}

/// The calls [`force_rec`] has unfolded: the latest of each group, beside its place among them all.
///
/// **A step costs one lookup, and the end at most one walk, whatever the chain has passed through.** A recursive function local to another's body closes over what that body binds, so a chain may reach a new group at every step. Searched in turn, the groups would cost a step what the chain is long; asked after in turn, they would cost the end a walk of the form it reached for each. A group the chain had not reached is charged as the two handles its entry holds.
struct Unfolded {
    calls: HashMap<RecGroup, (usize, Term)>,
    /// How many calls have been recorded: the place the next one takes.
    recorded: usize,
}

impl Unfolded {
    /// The term forced, where it is a call on `group` or its block.
    fn forced(group: Option<RecGroup>, term: &Term) -> Self {
        Self {
            calls: group
                .into_iter()
                .map(|group| (group, (0, term.clone())))
                .collect(),
            recorded: 1,
        }
    }

    /// Record that `call` was unfolded, the latest of its group.
    fn record(&mut self, context: &Context, call: Term) -> Result<(), ReduceError> {
        let Some((group, _)) = call.called_member() else {
            return Ok(());
        };
        let group = group.clone();
        if !self.calls.contains_key(&group) {
            context.spend(Cost::buffer(2))?;
        }
        self.calls.insert(group, (self.recorded, call));
        self.recorded += 1;

        Ok(())
    }

    /// What is kept where the force ends on the neutral `reduct`: the last call recorded whose group `reduct` names, and `reduct` where it names none. A folded call no unfolding opens is kept as it stands, being the last there is. Where no call was recorded there is none to come back to, so `reduct` is kept unwalked: most forces end so, on a form no recursion led to.
    fn kept(self, reduct: Term) -> Term {
        if self.calls.is_empty() || reduct.is_folded() {
            return reduct;
        }

        let mut earlier: Option<&(usize, Term)> = None;
        let latest = reduct.try_rec_members(|group| match self.calls.get(group) {
            Some(call) if call.0 + 1 == self.recorded => ControlFlow::Break(call),
            Some(call) if earlier.is_none_or(|(place, _)| *place < call.0) => {
                earlier = Some(call);
                ControlFlow::Continue(())
            }
            _ => ControlFlow::Continue(()),
        });

        match latest.break_value().or(earlier) {
            Some((_, call)) => call.clone(),
            None => reduct,
        }
    }
}

/// Whether one unfolding of the folded call `folded`, reduced to `reduct`, re-sticks: a neutral form, no folded call, that still mentions the group `folded` is a call on — what [`force_rec`] asks of where its chain ends, asked of one step. A head constructor, a reduct free of the group, or another folded call is an unfolding that took its match apart.
pub fn restuck(context: &mut Context, folded: &Term, reduct: &Term) -> Result<bool, ReduceError> {
    Ok(demanded_group(context, folded)?.is_some_and(|group| stuck_naming(reduct, &group)))
}

/// Whether `reduct` is neutral, no folded call, and still names a member of `group`: an unfolding of a call on `group` that re-sticks ([`restuck`]).
fn stuck_naming(reduct: &Term, group: &RecGroup) -> bool {
    // An application or a projection no unfolding opens is neutral as a `match` on a variable is, as `force_rec` reads one.
    let neutral = !reduct.is_folded()
        && matches!(
            &**reduct,
            Subterm::Match(_)
                | Subterm::Var(_)
                | Subterm::Instance(_)
                | Subterm::Metavar(_)
                | Subterm::Proj(_)
                | Subterm::Apply(_)
        );

    neutral && reduct.mentions_rec_member(group)
}

/// The group whose call `folded` is, for [`force_rec`]'s first entry ([`Unfolded::forced`]) and for [`restuck`].
///
/// A member selection and a bare `rec` value carry it directly; an application or a field's projection carries it at the root of its call's path, which is where `unfold_rec_apply` and `unfold_rec_proj` already looked — and looking again is a reduction-cache hit rather than a second traversal. `None` for a term that is not a recursive call at all, where nothing can restick and the reduct is kept.
fn demanded_group(context: &mut Context, folded: &Term) -> Result<Option<RecGroup>, ReduceError> {
    // A path whose root is reduced already names its group: a projection's head reduced further would be forced to the record the call answers, and name none.
    if let Some((group, _)) = folded.called_member() {
        return Ok(Some(group.clone()));
    }

    match &**folded {
        Subterm::Rec(rec) => Ok(Some(rec.group().clone())),
        Subterm::Apply(Apply { head, .. }) => {
            let head = reduce(context, head.clone())?;
            let head = expose_rec_tail(context, head)?;

            Ok(head.called_member().map(|(group, _)| group.clone()))
        }
        Subterm::Proj(Proj { head, .. }) => {
            let head = reduce(context, head.clone())?;
            let head = expose_rec_tail(context, head)?;

            Ok(head.called_member().map(|(group, _)| group.clone()))
        }
        _ => Ok(None),
    }
}

/// Reduce to WHNF and then force a `rec` head: used wherever an eliminator (`match`/application/projection) demands a value, so an inner `rec` reduces just like a top-level one instead of staying stuck.
pub fn reduce_forced(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    let reduced = reduce(context, term)?;
    force_rec(context, reduced)
}

/// The *cheap* refinement key: `term` with its metavariable solutions materialized, and every argument, level and sort left exactly as written.
///
/// Nothing is reduced to record a guard or to ask its key: reducing each argument would make *recording* a refinement cost whatever its operands cost to evaluate, so a guard over an expensive operand would pay for the very computation it was written to avoid, when the arm is entered and before any probe happens; `10 <= Bytes/length(built)` would force `built` to register a fact about it. An occurrence spelled otherwise than the guard was is met where the certifier meets it, at the stuck form reduction leaves it as, against the entry's reduced spelling ([`refined_reduct`]).
///
/// Zonking stays eager because it is cheap by construction: the walk returns at a cached `has_metavar` bit.
///
/// **The levels are kept, and a key is found past them.** Every polymorphic occurrence mints fresh universe metavariables (`UniverseSolver::instantiate`) and this walk materializes *term* metas only, so two occurrences of one scrutinee are two spellings apart in their levels, and a table that found a key only as it is spelled would split them: the prelude would stop elaborating at `/std/List.crs`'s `match i < len(a)`, whose `true` arm supplies `/sys/List/get`'s implicit `ok` by exactly this refinement. So a frame finds its entries by a key's hash up to its levels and sorts (`Equations`), and asks of each candidate what its reader needs: a hit holds the two spellings at one instance (`Context::scrutinee_reduct`), a registration asks whether they are one now ([`at_one_instance`](crate::at_one_instance)), and a key a frame set aside whether they could be (`Context::is_key_set_aside`). None holds two spellings one for being one up to their levels: `Type u` embeds a level in a term, so two instances of one applied definition can reduce to different values, which is why `curios-cert`'s key keeps its universes (`Scope::refine`, with `recheck::universes_tests::a_case_equation_does_not_refine_an_occurrence_at_another_universe_instance` as the fixture).
///
/// The asymmetry with the certifier is *when*, not what. The rule is not in dispute — identify only terms already definitionally equal — and the certifier states it exactly because it judges a module whose levels are settled. This key is computed while they are still being solved: an arm records it on entry and it is then probed for as long as the arm stands, with metavariables solved in between. So "concrete levels kept apart, open ones held together" cannot be a property of a key at all; it is a property of a *comparison*, and the only step that happens after solving is the read. `Context::scrutinee_reduct` makes it there, by committing a hit's two spellings to one instance and declining the hit where they cannot be: the two then close together or the declaration is refused where its levels close, and a term the elaborator refined is one the certifier's key answers.
///
/// **Spelled as the arm spells it.** A variable an arm in force refined is read as its value ([`Context::spelled_as_refined`]), at a registration and at a probe alike: the certifier reads its arm with a case's solution substituted, an equation the arm restates is keyed at that instance ([`Context::restate_equations`]), and a term here may still name the variable.
pub fn key_spelling(context: &Context, term: &Term) -> Term {
    context.spelled_as_refined(&zonk_solved_term_metas(context, term))
}

/// `intrinsic` with each operand in weak-head normal form, each a [`Probe`]: an operand that cannot reduce at the type level — a runtime-only intrinsic's result, an out-of-range access — is kept as written rather than forced.
///
/// The operands and never the node, and the two passes agree on what an operand is because both are `Intrinsic::traverse`, the one definition of an intrinsic's operands — the correspondence `convert`'s `decompose` already rests on.
fn canonical_operands(context: &mut Context, intrinsic: &Intrinsic) -> Result<Term, ReduceError> {
    let mut masking = Visit::masking(|_, _: &Var| None, Term::type_ground());
    intrinsic.traverse(&mut masking);

    let mut operands = Vec::new();
    for operand in masking.take_masked_children() {
        operands.push(
            reduce(context, operand.clone())
                .probed()?
                .unwrap_or(operand),
        );
    }

    let mut index = 0;
    let rebuilt = intrinsic.traverse(&mut Visit::rewriting(
        |_, _: &Var| None,
        Box::new(move |_, operand: &Term| {
            let value = operands.get(index).cloned();
            index += 1;

            Some(value.unwrap_or_else(|| operand.clone()))
        }),
    ));

    Ok(Subterm::Intrinsic(rebuilt).into())
}

fn reduce_apply(context: &mut Context, apply: Apply) -> Result<Reduce, ReduceError> {
    let Apply { head, arguments } = apply;

    let param_refs = arguments
        .iter()
        .map(|argument| &argument.term)
        .collect::<Vec<_>>();

    let head = reduce(context, head)?;
    let head = expose_rec_tail(context, head)?;

    // A function a folded call's field holds, applied, is the rest of the projection's demand ([`reduce_proj`]): the path is forced whole, and stays folded where the field's call comes back restuck.
    if matches!(&*head, Subterm::Proj(_)) && head.is_folded() {
        let folded = Term::from(Subterm::Apply(Apply { head, arguments }));

        return Ok(Reduce::Break(force_rec(context, folded)?));
    }

    match Term::unwrap_or_clone(head) {
        // A β step is charged what opening the body builds ([`Cost::beta`]), as the certifier's `step_apply` charges it, and taken where the function is applied to as many arguments as it binds, as there: a family applied in part, `Parse(T)` in a witness's position, is no redex and stands as written.
        Subterm::Func(Func { telescope, .. }) if telescope.len() == param_refs.len() => {
            context.spend(Cost::beta(param_refs.len() as u64))?;

            Ok(Reduce::Continue(telescope.open(&param_refs)))
        }
        head => Ok(Reduce::Break(Term::from(Subterm::Apply(Apply {
            head: head.into(),
            arguments,
        })))),
    }
}

fn reduce_proj(context: &mut Context, proj: Proj) -> Result<Reduce, ReduceError> {
    let Proj { head, field } = proj;

    // A projection demands the call it projects, and the demand is judged over the call's path ([`Subterm::called_member`]), not at the record the member answers: forced whole ([`force_rec`]), `lookup(leaf(k, v), h).0` is `k` and `lookup(t, h).0` stays folded. A function the field holds is no progress until it is applied, as a call answering a function is none, so the projection stays folded and its application takes the path on ([`reduce_apply`]) — taken for progress, `w(a).0(l)` would come back a `match` on `l` that names `w` again.
    let head = reduce(context, head)?;
    if head.is_folded() {
        let folded = Term::from(Subterm::Proj(Proj { head, field }));
        let forced = force_rec(context, folded.clone())?;

        return Ok(Reduce::Break(match &*forced {
            Subterm::Func(_) => folded,
            _ => forced,
        }));
    }

    // Which literal a slot reads is `project_literal`'s to say, as it is for the closed machine. Its flat view of a constructor value, slot `i + 1` being payload component `i`, is one nothing in this module builds (see [`reduce_match`]'s rejected alternative): it stays because a `Proj` over a constructor value can still arrive from elsewhere, and answering it is strictly better than leaving it stuck.
    match project_literal(&field, force_rec(context, head)?) {
        Ok(component) => Ok(Reduce::Continue(component)),
        Err(head) => Ok(Reduce::Break(Term::from(Subterm::Proj(Proj {
            head,
            field,
        })))),
    }
}

fn reduce_func_eta(context: &mut Context, func: Func) -> Result<Reduce, ReduceError> {
    let n = func.telescope.len();

    // Three arity-sized vectors and one opening, charged whether or not the probe succeeds — the probe is what allocates.
    context.spend(
        Cost::collection(n as u64)
            .saturating_mul(3)
            .saturating_add(Cost::term(1).saturating_mul(n as u64)),
    )?;

    let freshs = (0..n).map(|_| context.fresh(None)).collect::<Vec<_>>();

    match eta_head(&func, &freshs) {
        Some(head) => Ok(Reduce::Continue(head)),
        None => Ok(Reduce::Break(Term::from(Subterm::Func(func)))),
    }
}

/// What the instance a match states says of a match with one arm: the instance, the one the arm's constructor builds at the payload its indices state, and that payload.
struct Stated {
    type_: Term,
    built: Term,
    payload: Vec<Term>,
}

/// What the instance a match states says of a match with one arm.
enum Said {
    /// Nothing: it is no instance of a proposition whose indices pin every component, and the match is any other match.
    Silent,
    /// The instance is a proposition's and still holds a metavariable no solution has landed for: what it states moves with the solver, so the match stands until it has, its proof unreduced.
    Open,
    /// What the type states.
    Stated(Stated),
}

/// What `instance`, the instance a match states that it eliminates ([`Cases::stated`]), says of `tag`'s payload: the payload its indices state, where it is an instance of a proposition whose indices pin every component. Nothing is read but the match: no binder is looked up, so what a match says moves with a substitution into it and with nothing else, as the certifier's reading does.
fn stated(context: &mut Context, instance: &Term, tag: &Atom) -> Result<Said, ReduceError> {
    // Read through the solutions that have landed: a type under elaboration holds a solved metavariable where its solution will stand, an implicit argument's among them, and only one still open is the solver's to move.
    let type_ = reduce_forced(context, zonk_solved_term_metas(context, instance))?;
    let type_ = zonk_solved_term_metas(context, &type_);
    let Subterm::InductType(family) = &*type_ else {
        return Ok(Said::Silent);
    };
    // The two facets the rule reads — the family's sort, and the one constructor it is asked about — and no other case.
    let Some(Ok((result_sort, constructor))) =
        context.induct_facet(&family.name, &family.universes, |at| {
            Ok((at.result_sort()?, at.constructor(tag).transpose()?))
        })
    else {
        return Ok(Said::Silent);
    };
    if !matches!(
        &*result_sort,
        Subterm::Sort(Sort {
            quality: Quality::Prop,
            level: _
        })
    ) {
        return Ok(Said::Silent);
    }
    // Left to the ordinary rule, such a match would have its proof reduced to a constructor, which no judgment reads.
    if type_.has_metavar() {
        return Ok(Said::Open);
    }
    let Some(constructor) = constructor else {
        return Ok(Said::Silent);
    };
    let signature = constructor.open(&family.params);

    let binders = (0..signature.len())
        .map(|_| context.fresh(None))
        .collect::<Vec<_>>();
    let opened = binders.iter().map(Term::free_var).collect::<Vec<_>>();
    let targets = case_target_indices(signature, &opened);
    let Some((payload, indices)) = pinned_instance(&binders, &targets, &family.indices) else {
        return Ok(Said::Silent);
    };
    let built = Term::induct_type_at(
        family.name,
        family.universes.clone(),
        family.params.clone(),
        indices,
    );

    Ok(Said::Stated(Stated {
        type_,
        built,
        payload,
    }))
}

/// What a match with one arm and no catch-all ([`Cases::sole_arm`]) binds, its scrutinee not reduced: `None` where the rule does not speak and the scrutinee is reduced as for any other match, the payload where the match fires, and no payload where it stands.
///
/// The certifier's reducer takes the same steps, each checker asking its own conversion. The instance the match states says the payload ([`stated`]), and the instance the constructor builds at it is put beside the stated one: where the two are one the proof can be no other value, and the match is its arm at that payload. Plain reduction asks nothing and holds the two to one spelling.
///
/// **Two instances apart in levels alone are held to one.** Each occurrence of a polymorphic constructor written in a signature takes a level of its own until its declaration closes, so the two indices of `Eq()(Option/some(x), Option/some(x))` stand at two instances while the question is asked, and a comparison that commits nothing declines them. They are committed equal, as a case equation read at another instance commits its two ([`hold_at_one_instance`]): the match fires on the two being one, and the certifier, which compares with every level, is handed them so.
fn unread_payload(
    context: &mut Context,
    instance: &Term,
    tag: &Atom,
) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
    let Stated {
        type_,
        built,
        payload,
    } = match stated(context, instance, tag)? {
        Said::Silent => return Ok(None),
        Said::Open => return Ok(Some(None)),
        Said::Stated(stated) => stated,
    };

    let fires = match context.plain() {
        true => built == type_,
        false => {
            context.note_question();
            let same = context.plainly(|context| {
                Ok::<_, ReduceError>(
                    same_uncommitted(context, &type_, &built)
                        .probed()?
                        .unwrap_or(false),
                )
            })?;

            same || hold_at_one_instance(context, &type_, &built)?
        }
    };

    Ok(Some(fires.then_some(payload)))
}

/// The scrutinee `forced` as the elimination `cases` reads it, where the carriers' algebra decides more of it than the fold did (`curios_analysis::read_scrutinee`): a `Bool` connective as the literal its decision diagram is, a structural `Nat` as the successor its stuck products distribute to, and `forced` itself where nothing decides it. The certifier's `scrutinee_read`, at the certifier's point. Both reductions take the algebra's answer, the diagram and the distribution asking no judgment.
///
/// **Where the diagram hands back atoms that may be one, the elaborator's conversion classes them** and the connective is read again over the classes, once for both literals: the third point a judgment's reduction asks its checker, under a stuck fold's two conditions ([`refolded`]) — only of a scrutinee that names a local, and never by plain reduction.
fn scrutinee_read(context: &mut Context, cases: &Cases, forced: Term) -> Result<Term, ReduceError> {
    Ok(match read_scrutinee(context, cases, &forced)? {
        ScrutineeRead::Value(value) => value,
        ScrutineeRead::Atoms(atoms) if !context.plain() && forced.has_local_free() => {
            let mut classes = asked_classes(context, &atoms)?;
            read_scrutinee_classed(context, &forced, &mut classes)?.unwrap_or(forced)
        }
        ScrutineeRead::Silent | ScrutineeRead::Atoms(_) => forced,
    })
}

/// The arm a dispatch [`reduce_match`] left stuck takes by the equations in force about its keys' tests (`curios_analysis::tested_arm`), each test decided by reducing it to a literal: asked only where an equation is in force and the scrutinee names a local, the one place a test of a value that is no literal can be decided. The certifier's reducer asks it at the same point.
fn tested(context: &mut Context, stuck: &Term) -> Result<Option<Term>, ReduceError> {
    let Subterm::Match(Match {
        head,
        cases: Cases::Switch { keys, default },
        ..
    }) = &**stuck
    else {
        return Ok(None);
    };
    if !context.has_scrutinee_refinements() || !head.has_local_free() {
        return Ok(None);
    }

    tested_arm(keys, default, head, |test| {
        Ok(reduce(context, test)?.as_bool())
    })
}

/// Dispatch a `match` over its scrutinee's already-reduced-and-forced value, where `forced` is what `reduce_forced` produced for it.
///
/// **Rejected — binding an arm to projections of the original scrutinee.** Taking the unreduced scrutinee alongside `forced` and opening the arm at `head.(i + 1)`, the flat view in [`reduce_proj`], would keep a reduced payload from carrying evaluated definition internals — local-`let` annotation holes elaboration never births — into types flowing on to `zonk`. It would buy that at the cost of emitting a term Core cannot type: `Proj` has no rule for an inductive value, so the residual is well-formed only to the untyped reducer. One escaping into a metavariable solution candidate is refused by the re-validation in `convert`'s `solve` as `NotATuple`, which is a *hard* verdict — the goal fails outright instead of parking, and an ordinary program comparing a matched payload against its value would be rejected. Binding the payload directly is also what the certifier does, so the two checkers agree here.
fn reduce_match(forced: Term, goal: Term, cases: Cases) -> Reduce {
    match cases {
        Cases::Bool {
            false_case,
            true_case,
        } => match Term::unwrap_or_clone(forced) {
            Subterm::Intrinsic(Intrinsic::Bool(false)) => Reduce::Continue(false_case),
            Subterm::Intrinsic(Intrinsic::Bool(true)) => Reduce::Continue(true_case),
            forced => Reduce::Break(Term::from(Subterm::Match(Match {
                head: forced.into(),
                goal,
                cases: Cases::Bool {
                    false_case,
                    true_case,
                },
            }))),
        },

        Cases::Switch { keys, default } => match switch_arm(&keys, &default, &forced) {
            Some(arm) => Reduce::Continue(arm.clone()),
            None => Reduce::Break(Term::from(Subterm::Match(Match {
                head: forced,
                goal,
                cases: Cases::Switch { keys, default },
            }))),
        },

        // Dispatch on the reduced scrutinee — a `Variant` directly, or one reached through a match-arm refinement (`refine_head` registers `head := ctor_val`, which `reduce` follows). The selected arm is opened at the constructor's own payload components; `Scope::open` is what holds an arm and the constructor it dispatches on to the same arity.
        Cases::Induct {
            family,
            cases,
            default,
            stated,
        } => {
            if let Subterm::Variant(ctor) = &*forced {
                if let Some((_, scope)) = cases.iter().find(|(tag, _)| tag == &ctor.tag) {
                    let payload = ctor.payload.iter().collect::<Vec<_>>();

                    return Reduce::Continue(scope.open(&payload));
                }

                // A concrete constructor with no enumerated arm takes the catch-all default, which binds nothing (no scope to open).
                if let Some(default) = &default {
                    return Reduce::Continue(default.clone());
                }
            }

            Reduce::Break(Term::from(Subterm::Match(Match {
                head: forced,
                goal,
                cases: Cases::Induct {
                    family,
                    cases,
                    default,
                    stated,
                },
            })))
        }

        // A case split of a native free-monoid intrinsic (`Nat`/`Bytes`/`List`). The carrier-specific one-step decode lives in `FreeMonoid::uncons` (the eliminator-side analogue of `spine::peel_intrinsic`). An identity `Layer` takes the empty arm; a cons `Layer` peels a generator (its head absent for the unary `Nat`) and takes the cons arm at it; a stuck scrutinee rebuilds.
        Cases::FreeMonoid { carrier } => {
            let scrutinee = Term::unwrap_or_clone(forced);

            let layer = match &carrier {
                Carrier::Nat { .. } => FreeMonoid::Unary,
                Carrier::Bytes { .. } => FreeMonoid::Bytes,
                Carrier::List { .. } => FreeMonoid::List,
            }
            .uncons(scrutinee);

            match layer {
                Layer::Empty => Reduce::Continue(match carrier {
                    Carrier::Nat { empty_case, .. }
                    | Carrier::Bytes { empty_case, .. }
                    | Carrier::List { empty_case, .. } => empty_case,
                }),
                // The cons arm binds the generator's payload (a head, absent for the unary `Nat`), then the tail.
                Layer::Cons { head, tail } => Reduce::Continue(match &carrier {
                    Carrier::Nat { cons_case, .. } => cons_case.open(&[&tail]),
                    Carrier::Bytes { cons_case, .. } | Carrier::List { cons_case, .. } => cons_case
                        .open(&[
                            head.as_ref().expect("Bytes/List cons layer carries a head"),
                            &tail,
                        ]),
                }),
                Layer::Stuck(scrutinee) => Reduce::Break(Term::from(Subterm::Match(Match {
                    head: scrutinee.into(),
                    goal,
                    cases: Cases::FreeMonoid { carrier },
                }))),
            }
        }
    }
}

/// Zeta: substitute a `let`'s bindings into its tail, as the certifier's `step_let` does.
///
/// Binding each value as a fresh context definition and opening the tail over those names would copy no value into its uses, but the minted names would stand in reducts where the certifier's copy of the same reduction has the values: two unfoldings of one definition would name its `let`s differently, so every comparison by spelling — a sum's cancellation, a position's peel through a concatenation, a guard's refinement key — would miss terms conversion identifies, and the metavariable solver would have to reify minted names back out of its candidates. Substituting is the certifier's rule, so a reduct is spelled as the certifier spells it. Bindings are non-recursive and bind left to right, so binding `i` sees exactly the values before it.
fn reduce_let(context: &mut Context, let_: Let) -> Result<Reduce, ReduceError> {
    // One values vector, and a fresh ref vector at every binding — triangular in the run's length, and charged as the certifier charges it.
    let bindings = let_.bindings().len() as u64;
    context.spend(
        Cost::collection(bindings)
            .saturating_add(Cost::buffer(
                bindings.saturating_mul(bindings.saturating_add(1)) / 2,
            ))
            .saturating_add(Cost::term(1).saturating_mul(bindings)),
    )?;

    let mut values: Vec<Term> = Vec::with_capacity(let_.bindings().len());
    for binding in let_.bindings() {
        let refs = values.iter().collect::<Vec<_>>();
        values.push(binding.value().instantiate(&refs));
    }

    let refs = values.iter().collect::<Vec<_>>();
    Ok(Reduce::Continue(let_.tail().open(&refs)))
}

fn reduce_var(context: &Context, var: Var) -> Reduce {
    match var.as_free().and_then(|free| context.var_reduct(free)) {
        Some(next) => Reduce::Continue(next.clone()),
        None => Reduce::Break(Term::var(var)),
    }
}

fn reduce_metavar(context: &Context, metavar: Metavar) -> Reduce {
    // A recursive slot is read once its member is known to terminate (`Turns`), and stands for nothing until then, filled or not: a member's name is defined as its slot, so this is where every reading of a member in its group's signatures and bodies is gated.
    if context.is_withheld_rec_slot(metavar.id) {
        return Reduce::Break(Term::from(Subterm::Metavar(metavar)));
    }
    // Resolution rewrites the (birth-named) solution through the occurrence's spine, so a solution mentioning a sibling binder lands on whatever that binder corresponds to here.
    match context.resolve_metavar(&metavar) {
        Some(solution) => Reduce::Continue(solution),
        None => Reduce::Break(Term::from(Subterm::Metavar(metavar))),
    }
}

fn reduce_instance(context: &mut Context, instance: Instance) -> Result<Reduce, ReduceError> {
    let Instance { name, universes } = instance;

    let reduct = match context.value_at(&name, &universes).cloned() {
        Some(reduct) => reduct,
        None => return Ok(Reduce::Break(Term::instance(name, universes))),
    };

    // A stored value holding a projection needs no special case: a group binds no universe, so the levels its members spell are this declaration's and one walk substitutes them with every other level the instance states.
    let reduct = instantiate_universes(&reduct, &universes).map_err(ReduceError::Universe)?;

    Ok(Reduce::Continue(reduct))
}

/// A stuck comparison under a guard recorded on another spelling of it, asked at the shallow key under each of [`probe_spellings`] in turn. The false arm of `n < m` refines `n < m` and nothing else, and `m <= n` is that fact read the other way, so the dual answers with the literal negated. A bound reaches the probe as `i + 1 <= len(l)` while the guard that decided it was written `i < len(l)`, one fact on `Nat` and on `Int`, so the successor spelling answers with the literal carried across — these are the same proposition, where a dual's are opposite ones. And the two compose: the false arm of `x <= 4` is the fact `5 <= x`, which the dual of the successor spelling answers. Lookup only — the store keeps every key as written, which is what the comparison record protects and what keeps this the certifier's rule too.
fn refined_spelling(context: &mut Context, term: &Term) -> Option<Term> {
    let Subterm::Intrinsic(intrinsic) = &**term else {
        return None;
    };
    probe_spellings(intrinsic).find_map(|(spelling, negated)| {
        shallow_answer(context, &Term::intrinsic(spelling), negated)
    })
}

/// What the shallow key of `spelling` holds, as the answer for the probe it spells: the guard's literal, negated where `spelling` is a dual of the probe.
fn shallow_answer(context: &mut Context, spelling: &Term, negated: bool) -> Option<Term> {
    if !context.scrutinee_head_refined(KeyHead::of(spelling)?) {
        return None;
    }
    let key = key_spelling(context, spelling);
    let literal = context.scrutinee_reduct(&key)?.as_bool()?;
    Some(Term::intrinsic(Intrinsic::Bool(literal != negated)))
}

/// What an equation in force says of a term by a spelling it was recorded under ([`refined_written`]).
enum Written {
    /// It gives the term this value.
    Answer(Term),
    /// The term is a key a frame set aside registers, and stands as it is spelled.
    SetAside,
    /// Nothing.
    Silent,
}

/// What an equation in force says of `term` by a spelling it was recorded under, `term` as it stands or another spelling of it ([`refined_spelling`]): the lookup both probe points make, recorded for a settlement under way. The certifier's `refined_written`, asked at the certifier's two points: before a term is taken apart, and at each form reduction stops at.
///
/// **A form is asked about again where reduction stops at it**, since a step can end on a key it did not begin on, and a step that stops is not taken round the loop to the first point. `Le(s + l, len b)` instantiated at a call is `NatLe(0 + n, len b)`, whose sum folds to `n` only inside `reduce_intrinsic`, and every window bound in the language has that shape.
///
/// **The written keys alone.** A guard is recorded as written ([`key_spelling`]), so `10 <= Bytes/length(b)` registers `10 <= /sys/Bytes/length(b)`, and a term in that spelling is answered here for one hash. Where a form is another spelling of the guard — its `/sys` global unfolded to an intrinsic, a sum cancelled — nothing here reduces a key to find out: it is met where reduction stops, against each entry's reduced spelling ([`refined_reduct`]), as the certifier meets it.
///
/// **A key a frame set aside registers stands as it is spelled**, its value being out of view, as a `Var` key already stands: a spelling committed where the guard is set aside (`solve_at_birth`'s) stays a term the guard can fire on where it stands, the registered form and never the unfolded body. What stands is the probe as spelled and never the key, which is spelled at instances of its own.
fn refined_written(context: &mut Context, term: &Term) -> Written {
    if !context.has_scrutinee_refinements() {
        return Written::Silent;
    }
    // What a settlement recording its probes asks, whatever answers it: one height up, the equation that height adds is asked the same.
    context.record_written(term);

    // Gated cheaply, on a refined head or slot, before the term is keyed and looked up.
    if let Some(head) = KeyHead::of(term)
        && context.scrutinee_head_refined(head)
    {
        let key = key_spelling(context, term);

        // A key a frame set aside registers answers `None` here, so this serves only what stands — the caller's own arm, and within a judgment made where a metavariable was born that birth's arms and the judged term's own.
        if let Some(value) = context.scrutinee_reduct(&key) {
            return Written::Answer(value);
        }
        if context.is_key_set_aside(&key) {
            return Written::SetAside;
        }
    }

    match refined_spelling(context, term) {
        Some(value) => Written::Answer(value),
        None => Written::Silent,
    }
}

/// The span a refinement probe at a stuck reduct opens.
pub const REDUCE_REFINED_REDUCT: &str = "reduce::refined_reduct";

/// The refinement probe at a stuck reduct: an entry's *reduced* spelling, where the written one missed.
///
/// **The certifier's `refined_reduct`, so that the two checkers look in the same places.** Every other lookup here asks a key as it was written, so without this a stuck form reduction reached *through* the guard's definition would never meet it: under `match small(k) | true => …`, with `small(n) = n < 10`, the arm's hypothesis `Holds(k < 10)` is the guard itself one definition down, the certifier answers it `true`, and the elaborator would refuse it. A field checked before its struct's parameter is inferred meets the same miss later, parked already unfolded to `?k < 10` and retried as `k < 10`.
///
/// So each entry is compared at the form reduction itself gives it — weak-head, operands canonical where it is a tagged comparison, solved metavariables materialized — exactly as the certifier settles and compares, a spelling found by its hash up to its universes and held at the probe's instance where it is the form ([`hold_at_one_instance`]). A reduct's dual and its spelling across the successor seam are the shared rule's to answer ([`answered`]), so no spelling but the probe's own is compared with a reduct here. The settled spellings are asked first, newest first, and only when none answers is the newest entry not yet asked settled, one at a time, until one answers or none is left: a settlement is the one cost here, and a probe an already-settled spelling answers pays none.
///
/// **What decides whether to settle at all is the certifier's filter**: an entry is a candidate only if the probe reads no local its key does not, as conversion reads it (`curios_analysis::could_answer`). Without it, every stuck form under a binder some other judgment opened would settle some key in any arm. And the probe must bear a local itself, as the certifier's must: a local-free term has nothing an arm's equation could be about that reduction would not already have decided.
///
/// **A local inside a metavariable's spine is none the probe bears, solved or not.** The spine names every local in scope where the metavariable was born, so the filter would admit a form that names a local only there for every entry over those locals, and each would be settled for a form the certifier never probes: the metavariable is the unifier's to solve and no reduct of any key, and a form holding it, as `Option(?A)` is compared while a catch-all's `Option/none()` waits for its type argument, is one the certifier is handed only with the solution in its place. So the form is read as the certifier is handed it, its solved metavariables spelled as their solutions — a filled recursive slot as its member's name — and is probed only where it names a local outside an unsolved one's occurrence (`locals_outside_spines`); where a solution lands, its spelling is reduced again, and probed. A form whose locals all stand in the spines of solved ones names none so read, whether or not a metavariable is left in it: `Le(?T)`, which an operator's witness is resolved at, is `Le(Nat)` once its operands have solved `?T`, and is reduced again at every operator under every arm around it.
///
/// **A settlement that records what it asks records the form** whichever entries are in view (`Frames::begin_probes`): one height up the equation that height adds may be in view where none was, and the form is one the reduction asks it of there. A form whose locals stand only in a metavariable's spine is recorded as asked about, where reduction stopped at it ([`refined_written`]), and put to no reduced spelling at any height.
fn refined_reduct(context: &mut Context, value: &Term) -> Result<Option<Term>, ReduceError> {
    if !context.has_scrutinee_refinements() || !value.has_local_free() {
        return Ok(None);
    }
    let recording = context.records_probes();
    if !recording && context.visible_scrutinee_entries().next().is_none() {
        return Ok(None);
    }
    profile!(REDUCE_REFINED_REDUCT);

    let probe = reduct_spelling(context, value)?;
    let spelled = context.certifier_spelled(&probe);
    if locals_outside_spines(&spelled).is_empty() {
        return Ok(None);
    }
    // The binders the form names that are proofs, which the filter in front of every entry passes over.
    let proofs = proofs_named(context, &probe)?;
    let in_view = entries_in_view(context);
    let admitted = admitted(context, &probe, &proofs, &in_view)?;
    // What a settled spelling's threshold must be for the shared rule to be asked of it.
    let thresholds = probe_thresholds(&mut Reading(&mut *context), &probe)?;
    let form = Form {
        value,
        probe: &probe,
        thresholds: &thresholds,
    };
    let answer = put_to_spellings(context, &form, &in_view, &admitted);
    if recording {
        // The entries the scan read: the admitted ones settled where it ended. One it left unsettled it never read, and one height up, with what it read standing, it reaches the answer it reached before it.
        let read = admitted
            .into_iter()
            .map(|at| &in_view[at])
            .filter(|entry| context.settled_key(&entry.name).is_some())
            .map(|entry| entry.name.clone())
            .collect();
        context.record_stuck(Stuck {
            probe,
            thresholds,
            read,
        });
    }

    answer
}

/// A stuck form as a probe puts it to the entries in view.
struct Form<'f> {
    /// The form as reduction left it.
    value: &'f Term,
    /// Its spelling ([`reduct_spelling`]).
    probe: &'f Term,
    /// The thresholds it meets a settled spelling at (`curios_analysis::probe_thresholds`).
    thresholds: &'f Thresholds,
}

/// An entry in view as a probe's scan reads it.
struct InView {
    /// The entry, as the frames name it.
    name: EntryName,
    /// The scrutinee it was recorded on.
    original: Term,
    /// The value its arm assumes.
    value: Term,
}

/// The entries in view in the order a probe's scan reads them, the certifier's: the innermost frame's first and, within a frame, the newest equation's first, the spellings of one equation as they were registered. Read newest first, the equation a height adds, whose own spelling [`kept_spelling`] may settle, has had its turn wherever the filter admits it.
fn entries_in_view(context: &Context) -> Vec<InView> {
    let mut entries = context
        .visible_scrutinee_entries()
        .map(|(name, entry)| {
            let position = (name.depth(), name.equation());
            let in_view = InView {
                name,
                original: entry.original.clone(),
                value: entry.value.clone(),
            };
            (position, in_view)
        })
        .collect::<Vec<_>>();
    // Stable, so one equation's spellings keep their order.
    entries.sort_by_key(|(position, _)| Reverse(*position));

    entries.into_iter().map(|(_, in_view)| in_view).collect()
}

/// The scan [`refined_reduct`] puts the stuck form `form` to, `in_view` being the entries in view ([`entries_in_view`]) and `admitted` the places among them of those the filter admitted for it: the settled spellings first, newest first, then each unsettled admitted entry as it is settled, newest first, until one answers or none is left.
///
/// **Each entry is read once, and its spelling where its turn comes.** A settlement settles no other entry's spelling at the height in view but the newest equation's own, which has had its turn wherever the filter admits it. A comparison that declines is to leave what a spelling rests on as it was ([`hold_at_one_instance`]), and none is known to move it within a pass; an entry's spelling is read again where its turn comes all the same, a lookup, so one that did not stand would be settled there and not passed over.
fn put_to_spellings(
    context: &mut Context,
    form: &Form,
    in_view: &[InView],
    admitted: &[usize],
) -> Result<Option<Term>, ReduceError> {
    if in_view.is_empty() {
        return Ok(None);
    }
    let unsettled = match settled_pass(context, form, in_view, admitted)? {
        Pass::Answer(answer) => return Ok(Some(answer)),
        Pass::Unsettled(unsettled) => unsettled,
    };
    for entry in unsettled {
        if context.settled_key(&entry.name).is_none() {
            settle(context, &entry.name, &entry.original)?;
        }
        let Some(Some(settled)) = context.settled_key(&entry.name) else {
            continue;
        };
        if settled.reduct.hash_up_to_universes() == form.probe.hash_up_to_universes()
            && hold_at_one_instance(context, form.probe, &settled.reduct)?
        {
            return Ok(Some(entry.value.clone()));
        }
        if let Some(answer) = answered(context, form, entry, &settled)? {
            return Ok(Some(answer));
        }
    }

    // A spelling in view that a solution could move may answer the form once one lands, so the stuck reduct taken across it is one a later solution can change, as one taken across a declined question is.
    if in_view
        .iter()
        .any(|entry| context.settled_key_moves(&entry.name))
    {
        context.note_declined();
    }
    // What a lookup that asked conversion would have been put to: the entries this stuck form could be the term of, each settled and none answering.
    if let asked @ 1.. = admitted.len() {
        sample!("reduce::missed_lookup", asked);
    }
    Ok(None)
}

/// A stuck operation folded once more over its operands as classed, its opaque atoms by the elaborator's own conversion and the operations among them by their own readers, where that decides more than the fold did (`curios_analysis::refold`) — the certifier's `refolded`, at the certifier's point, once every equation in force has been asked of the stuck form, and under the certifier's two conditions: only of a term that names a local, and never by plain reduction ([`Context::plainly`]).
///
/// Two atoms are one here only where they convert with nothing committed, so a fold over an atom still waiting on a metavariable stays stuck and is taken again once it is solved.
///
/// **What a stuck fold's walk found is kept for the fold above it**, as the certifier keeps it: each operand's classification is looked up ([`Context::classification`]) and extended, and the operation's own is filed where its fold stands ([`Context::keep_classification`]).
fn refolded(context: &mut Context, folded: &Term) -> Result<Option<Term>, ReduceError> {
    if context.plain() || !folded.has_local_free() {
        return Ok(None);
    }
    let Subterm::Intrinsic(operation) = &**folded else {
        return Ok(None);
    };
    // What each operand's own stuck fold found, so the walk extends it rather than walking the operand again.
    let kept = read_operands(operation)
        .iter()
        .map(|operand| context.classification(operand))
        .collect::<Vec<_>>();
    let declined = context.declined();
    let mut within = atoms_within(context, operation, &kept)?;
    match within.classable() {
        true => {
            // What a stuck fold puts to conversion: the atoms it pairs, where some two may be one.
            sample!("reduce::classable_fold", within.atoms());
            asked_within(context, &mut within)?;
        }
        // Nothing is put to conversion, and the readers still class the operation's nodes.
        false => within.open(),
    }
    let (taken, classification) = refold(context, operation, within, &kept)?;
    if taken.is_none()
        && let Some(classification) = classification
    {
        context.keep_classification(folded.clone(), classification, declined);
    }
    Ok(taken)
}

/// What the shared rule says of a stuck reduct against `entry`, an admitted entry settled as `settled`: a term the carriers' readers hold equal to an entry's reduced spelling, or to that spelling negated, is the entry's term (`curios_analysis::answers`). The certifier asks the same function at the same point, of the same entries: one whose threshold the probe's `thresholds` do not meet is passed over unread, the rule being silent of it.
///
/// Read at the spellings as reduction left them, which the readers compare as written, and declined where the two disagree on an instance both sides have decided and conversion compares ([`levels_clash_to_conversion`]): past a key the certifier answers by asking its conversion, to which a level a nominal family is irrelevant in is no difference.
fn answered(
    context: &mut Context,
    form: &Form,
    entry: &InView,
    settled: &Settled,
) -> Result<Option<Term>, ReduceError> {
    let Form {
        value,
        probe,
        thresholds,
        ..
    } = *form;
    let key = &settled.reduct;
    if !thresholds.meet(settled.threshold.as_ref())
        || levels_clash_to_conversion(context, value, key)?
    {
        return Ok(None);
    }
    // Where the rule hands a question back, the elaborator's conversion answers it — unless reduction is plain, which asks nothing. The certifier's steps, in the certifier's order.
    Ok(
        match answers(&mut Reading(&mut *context), probe, key, &entry.value)? {
            Answered::Value(answer) => Some(answer),
            Answered::Silent => None,
            _ if context.plain() => None,
            Answered::Atoms(atoms) => {
                let mut classes = asked_classes(context, &atoms)?;
                answers_classed(
                    &mut Reading(&mut *context),
                    probe,
                    key,
                    &entry.value,
                    &mut classes,
                )?
            }
            Answered::Whole => {
                asked_scrutinee(context, &entry.name, probe, key)?.then(|| entry.value.clone())
            }
        },
    )
}

/// What an arm that assumes `key` holds says of `term`: `Some(true)` where `term` is `key` to the rule a stuck form is answered by (`curios_analysis::answers`, the pair's atoms classed where the rule hands them back), `Some(false)` where it is `key` negated, and `None` where the arm's equation says nothing of it. Both are read as reduction leaves a stuck form. What the procedure that proves a bound asks before it opens a case split, since a split inside an arm that decides its guard has a case no value reaches.
pub fn answered_guard(
    context: &mut Context,
    term: &Term,
    key: &Term,
) -> Result<Option<bool>, ReduceError> {
    let holds = Term::intrinsic(Intrinsic::Bool(true));
    let answer = match answers(&mut Reading(&mut *context), term, key, &holds)? {
        Answered::Value(answer) => Some(answer),
        Answered::Silent | Answered::Whole => None,
        Answered::Atoms(atoms) => {
            let mut classes = asked_classes(context, &atoms)?;
            answers_classed(&mut Reading(&mut *context), term, key, &holds, &mut classes)?
        }
    };
    Ok(answer.and_then(|answer| answer.as_bool()))
}

/// The entries in view `probe` could be the term of (`curios_analysis::could_answer`), by their places in `in_view`, each asked once a probe by plain reduction: the scrutinee recorded as an entry's original and the probe both read as the certifier spells them ([`Context::certifier_spelling`]), as the certifier's own filter reads its own. A solved metavariable stands over a spine of every local in scope where it was born — a guard written through a concept holds its witness as one — so left standing it reads as naming them all, and the filter would pass what the certifier's does not. A local definition left named reads the other way, on either side: under `let n = m + 0`, a guard over `n` names no `m`, and a form over `m` would be put to no equation, and a form over `n` names no `m` where the guard is read over it, where the certifier, which holds both by value, answers each.
fn admitted(
    context: &mut Context,
    probe: &Term,
    proofs: &[Free],
    in_view: &[InView],
) -> Result<Vec<usize>, ReduceError> {
    let originals = in_view.iter().map(|entry| entry.original.clone()).collect();

    admitted_among(context, probe, proofs, originals)
}

/// [`admitted`] among the entries recorded on `originals` alone, by their places, read in the view [`admitted`] reads every entry in: every equation withheld, and each variable an arm in view refines as it refines it.
fn admitted_among(
    context: &mut Context,
    probe: &Term,
    proofs: &[Free],
    originals: Vec<Term>,
) -> Result<Vec<usize>, ReduceError> {
    if context.visible_scrutinee_entries().next().is_none() {
        return Ok(Vec::new());
    }
    let keys = originals
        .iter()
        .map(|original| context.certifier_spelled(original))
        .collect::<Vec<_>>();
    let candidate = context.certifier_spelled(probe);
    // Read with every equation withheld and asking nothing, as the certifier reads it: a part the filter reduces is a reduction no probe interrupts, so probes do not nest as deep as the form goes.
    context.with_every_equation_withheld(|context| {
        context.plainly(|context| could_answer(context, &keys, &candidate, proofs))
    })
}

/// The binders `probe` names that are themselves proofs: assumed at a proposition, so conversion reads them nowhere, and a stuck form naming one a scrutinee does not may still be that scrutinee's term. The certifier's `proofs_named`, by the elaborator's own classifier: the filter this answers for passes them over (`curios_analysis::could_answer`).
///
/// Each binder is asked once and remembered for the declaration, by plain reduction, and counted not a proof while it is being asked: the entry that says so stands for the asking alone and is taken back however the question ends, so one the budget ends leaves no answer behind. One whose type still holds an unsolved metavariable is not known to be a proof and is asked again, since a solution may make it one; and an answer a solution gave goes with a rollback of it (`Caches::invalidate_for_rollback`).
fn proofs_named(context: &mut Context, probe: &Term) -> Result<Vec<Free>, ReduceError> {
    let mut proofs = Vec::new();
    for name in probe.mentions().locals() {
        let proof = match context.cached_proof(name) {
            Some(proof) => proof,
            None => {
                let Some(type_) = context.assumption(name).cloned() else {
                    continue;
                };
                if context.any_unsolved([&type_]) {
                    continue;
                }
                context.remember_proof(*name, false);
                let asked = context
                    .plainly(|context| is_prop(context, &type_))
                    .probed_refusal();
                context.forget_proof(name);
                let proof = asked?.unwrap_or(false);
                context.remember_proof(*name, proof);
                proof
            }
        };
        if proof {
            proofs.push(*name);
        }
    }
    Ok(proofs)
}

/// Which of `atoms` are one, as reduction asks of a stuck form beside an equation's scrutinee: each question put to the elaborator's conversion as a classing puts it ([`asked_of_atoms`]), a join it finds committed, by plain reduction ([`Context::plainly`]). A comparison with no value at the type level is that the two are not known to be one.
fn asked_classes(context: &mut Context, atoms: &[Term]) -> Result<Classes, ReduceError> {
    profile!("reduce::asked_classes");
    context.note_question();
    context.plainly(|context| {
        classing(context, atoms, |context, asked| {
            Ok(asked_of_atoms(context, asked)
                .probed()?
                .unwrap_or(ClassFound::Apart))
        })
    })
}

/// The atoms a stuck fold still has to class, classed among what its operands' classifications kept, each question put to the elaborator's conversion as [`asked_classes`] puts it.
fn asked_within(context: &mut Context, within: &mut Within) -> Result<(), ReduceError> {
    profile!("reduce::asked_within");
    context.note_question();
    let hearing = context.hearing();
    context.plainly(|context| {
        within.class(hearing.as_deref(), |asked| {
            recurse(|| {
                Ok(asked_of_atoms(context, asked)
                    .probed()?
                    .unwrap_or(ClassFound::Apart))
            })
        })
    })
}

/// Whether `term` is the scrutinee of `entry`, whose reduced spelling is `key`, as reduction asks conversion of two stuck forms that are no operations of the algebra: compared in the view the spelling was settled in ([`Context::settling`]), since under its own equation the key reduces to the case value.
///
/// **The two are put to conversion whole, as a classing puts two atoms** ([`asked_of_atoms`]), and as the certifier compares them. Each written call of a universe-polymorphic definition takes an instance of its own, and a comparison that commits nothing answers no to two instances still open, so two calls of a recursive one would never be one here however their arguments stand: where an open level or sort stood between the two, they are joined where that makes them one, the join committed as a key's hit commits its two ([`hold_at_one_instance`]), so the certifier compares them at the levels they close at.
fn asked_scrutinee(
    context: &mut Context,
    entry: &EntryName,
    term: &Term,
    key: &Term,
) -> Result<bool, ReduceError> {
    profile!("reduce::asked_scrutinee");
    context.note_question();
    let height = context.scrutinee_height();
    context.plainly(|context| {
        context.settling(entry, height, |context| {
            let put = |context: &mut Context, asked| -> Result<ClassFound, ReduceError> {
                Ok(asked_of_atoms(context, asked)
                    .probed()?
                    .unwrap_or(ClassFound::Apart))
            };
            Ok(match put(context, ClassAsked::One(term, key))? {
                ClassFound::Withheld => {
                    put(context, ClassAsked::Joined(term, slice::from_ref(key)))? == ClassFound::One
                }
                found => found == ClassFound::One,
            })
        })
    })
}

/// The elaborator as the conversion chain's driver where no comparison stands open, which is how a case equation's lookup reads the chain's readers from inside reduction. It substitutes the metavariables already solved, as the comparing driver does, and has no packed-literal view, since that view hands goals to a queue a lookup does not hold.
struct Reading<'a, 's>(&'a mut Context<'s>);

impl Reducer for Reading<'_, '_> {
    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Reducer::unfold_kept(self.0, term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        Reducer::reduce(self.0, term)
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        Reducer::reduce_forced(self.0, term)
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        Reducer::spend(self.0, cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        Reducer::fresh_binder(self.0, hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        Reducer::hearing(self.0)
    }
}

impl IntrinsicDriver for Reading<'_, '_> {
    fn prepare(&mut self, intrinsic: Intrinsic) -> Intrinsic {
        let solved = zonk_solved_term_metas(self.0, &Term::intrinsic(intrinsic.clone()));
        match &*solved {
            Subterm::Intrinsic(solved) => solved.clone(),
            _ => intrinsic,
        }
    }

    fn solving_view(&mut self, _: &Intrinsic, _: &Intrinsic) -> Option<bool> {
        None
    }

    fn syntax(&self) -> SyntaxRegistry {
        self.0.syntax()
    }
}

/// What a scan's pass over the entries in view found for a stuck form.
enum Pass<'e> {
    /// A settled spelling answers: the value it gives the form.
    Answer(Term),
    /// None does, and these are the admitted entries with no spelling at the height in view, newest first.
    Unsettled(Vec<&'e InView>),
}

/// The span a scan's pass over the entries in view opens, once a probe.
pub const REDUCE_SCAN: &str = "reduce::scan";

/// A scan's one pass over `in_view`, before a settlement is paid for, which is the certifier's order: each settled spelling compared with the form's by their cached hashes up to their universes, and where the two are equal held to one instance ([`hold_at_one_instance`]); then each settled one among `admitted` put to the rule both reducers share ([`answered`]).
///
/// **Its span is opened once a probe**, so its calls beside [`REDUCE_REFINED_REDUCT`]'s tell a scan that passes over the entries again.
fn settled_pass<'e>(
    context: &mut Context,
    form: &Form,
    in_view: &'e [InView],
    admitted: &[usize],
) -> Result<Pass<'e>, ReduceError> {
    profile!(REDUCE_SCAN);
    for entry in in_view {
        if let Some(Some(settled)) = context.settled_key(&entry.name)
            && settled.reduct.hash_up_to_universes() == form.probe.hash_up_to_universes()
            && hold_at_one_instance(context, form.probe, &settled.reduct)?
        {
            return Ok(Pass::Answer(entry.value.clone()));
        }
    }
    let mut unsettled = Vec::new();
    for entry in admitted.iter().map(|at| &in_view[*at]) {
        match context.settled_key(&entry.name) {
            Some(Some(settled)) => {
                if let Some(answer) = answered(context, form, entry, &settled)? {
                    return Ok(Pass::Answer(answer));
                }
            }
            Some(None) => {}
            None => unsettled.push(entry),
        }
    }

    Ok(Pass::Unsettled(unsettled))
}

/// Settle the reduced spelling of `entry` at the height in view ([`Context::scrutinee_height`]), brought to [`reduct_spelling`]'s form. Its own spelling, up to its own bound ([`Context::own_bound`]), is its spelling as written reduced with its frame's equations from its own on, and every frame inside it, withheld; past it, its spelling again is its own reduced on with its equation alone withheld ([`Context::settling`]), its own settled first where no probe has asked for it.
///
/// **Settled again from its own spelling, never from its key**, as the certifier settles one. Its own spelling is what its key reduces to with nothing of the arms inside in view, so reducing it on with them in view is the key's settlement there, and where their equations answer no stuck part of it, one walk of a term already stuck. From the key, a proof would unfold every guard again at every arm inside it.
///
/// **Withheld for the certifier's two reasons.** The entry's own frame holds the equation being settled, which reducing its key would meet at the first probe and answer with the case value it is assuming; and an inner frame retracts before the entry does, so a spelling resting on one would outlive its justification. The frames outside are equations the entry may rest on, and `Frames::withhold_refinements_from` leaves them live; so are the equations its own frame registered before it, which stand as long as it does and which the certifier, withholding from the equation's position, reads (`Frames::withhold_from_equation`).
///
/// **Bounded by the declaration's budget alone**, as the certifier's settlement is. What a settlement spends reads what the tables remember, a hit being free, so a ceiling below the budget would make whether an entry settles follow when the tables were last cleared, and with it what the program elaborates to. A guard over a subject an accumulation built reduces that accumulation, which the declaration pays for as it pays for any reduction it asks. The certifier settles each entry once, and so does the elaborator while what its key reduces to cannot have changed: it settles one again where what the spelling rests on has moved — a solution it read unwound, a level it holds rewritten, an answer it was given withdrawn, the definitions in view changed at once, or a solution landed where it held an unsolved metavariable (`Frame::scrutinee_spellings`). A refusal settles the entry as having no reduced spelling, so it is paid once; exhaustion of the declaration propagates.
///
/// **Kept, not reduced, one height up from a spelling again the height moves nothing of** ([`kept_spelling`]), as the certifier keeps one: a match settles each entry above its arms once past its own spelling, and again only where an arm's equation reaches it.
///
/// **To count settlements.** Under `profile` each call opens a `reduce::settle` span carrying its key, its frame and its height. In the trace `cargo xbench sit prelude_build_measurements --profile <PATH>` writes, a span is nested where another `reduce::settle` span is open on its thread as it opens, and one inside a `declaration` span is a repeat where an earlier one in that span carried its frame and key.
fn settle(context: &mut Context, entry: &EntryName, original: &Term) -> Result<(), ReduceError> {
    let own = context.own_bound(entry);
    let height = context.scrutinee_height();
    if height <= own {
        return settle_at(context, entry, original, own);
    }
    settle_again(context, entry, original, height)
}

/// [`settle`] past the entry's own height: kept from the spelling one height down where the height moves nothing of it ([`kept_spelling`]), and otherwise its own spelling reduced on in the view of `height`, its own settled first where no probe has asked for it.
fn settle_again(
    context: &mut Context,
    entry: &EntryName,
    original: &Term,
    height: Height,
) -> Result<(), ReduceError> {
    recurse(|| {
        if let Some(kept) = kept_spelling(context, entry, height)? {
            context.record_settled_key_again(entry.clone(), height, kept);
            return Ok(());
        }
        let own = context.own_bound(entry);
        if context.settled_own_key(entry).is_none() {
            settle_at(context, entry, original, own)?;
        }
        match context.settled_own_key(entry) {
            Some(Some(spelled)) => settle_at(context, entry, &spelled.reduct, height),
            _ => {
                // Its own spelling refused, so there is nothing to reduce on from, and its spelling again refuses with it.
                let footing = context.footing(false, None, original.has_universe_meta(), false);
                let unchanged = spelled_below(context, entry, height) == Some(None);
                context.record_settled_key_again(
                    entry.clone(),
                    height,
                    SpelledAgain::new(None, None, footing, Rc::default(), unchanged),
                );
                Ok(())
            }
        }
    })
}

/// The spelling of `entry` one equation short of `height`, past its own, as [`Context::settled_key_at`] reads it there: its own spelling where that height is its own, and what was settled or kept there otherwise.
fn spelled_below(context: &Context, entry: &EntryName, height: Height) -> Option<Option<Term>> {
    let below = context.height_below(height);
    context
        .settled_key_at(entry, below)
        .map(|settled| settled.map(|settled| settled.reduct))
}

/// The spelling of `entry` at `height`, past its own, where it is its spelling one equation short of it: kept, with nothing reduced. The certifier's `kept_spelling`, at the elaborator's heights. `None` where it is not, and where no probe has asked for the spelling one equation short, which leaves it to be settled as before: kept only from what a probe has asked, a kept spelling stands where a settlement would have been paid, and keeping reduces nothing a settlement would not.
///
/// **One height up, a settlement again is the same reduction where the equation the height adds answers none of the forms it asks and every entry it reads stands as it did**: the spelling at `height` is the entry's own spelling reduced on with every equation shown at `height` but its own in view, each read one equation short, and the one a height down is the same reduction without the equation `height` adds, each read a further equation short. A height that adds anything beside one equation — a frame shown whole that refines a variable besides — is settled, and so is the first height past the entry's own, and every height while an arm withholds or restates an entry registered outside it, since the entries in force at a height are then not the ones a spelling there was settled with.
fn kept_spelling(
    context: &mut Context,
    entry: &EntryName,
    height: Height,
) -> Result<Option<SpelledAgain>, ReduceError> {
    let below = context.height_below(height);
    if below <= context.own_bound(entry) || context.sets_entries_aside() {
        return Ok(None);
    }
    let Some(added) = context.added_alone(height) else {
        return Ok(None);
    };
    let Some(spelled) = context.spelled_again(entry, below) else {
        return Ok(None);
    };
    let probes = spelled.probes().clone();

    let questions = context.questions();
    let declined = context.declined();
    if context.settling(entry, height, |context| {
        answers_a_probe(context, &added, &probes)
    })? {
        return Ok(None);
    }
    for stuck in probes.stopped() {
        for other in &stuck.read {
            if !stands_one_height_down(context, other, below) {
                return Ok(None);
            }
        }
    }

    // What the test read beside the spelling a height down: the questions it asked, and one declined on the way.
    let levels = (context.declined() != declined).then(|| context.universe_state());
    let asked = context.questions() != questions;
    let footing = spelled
        .spelling()
        .footing()
        .joined(context.footing(false, levels, false, asked));

    Ok(Some(spelled.kept(footing)))
}

/// Whether the entries `added`, each by its name beside what it holds, may answer one of `probes` in the view in force, as the reduction that recorded them would have met them there: by a key, a form asked about as it stands or a dual of one, found by its hash up to its universes; or where the filter admits a stuck form for one, by its own reduced spelling being the form up to its universes, or by what the shared rule says of the two (`curios_analysis::answers`), a question it hands back being one the entry may answer, settling that spelling where no probe has.
///
/// **A may, and never a hit.** A yes settles the spelling again, which a no would have kept, so it asks the first of the three questions a reader asks of two spellings, whether they could be one, by their hashes, and a collision costs one settlement.
fn answers_a_probe(
    context: &mut Context,
    added: &[(EntryName, ScrutineeEntry)],
    probes: &Probes,
) -> Result<bool, ReduceError> {
    for asked in probes.asked() {
        let mut spellings = vec![key_spelling(context, asked).hash_up_to_universes()];
        if let Subterm::Intrinsic(intrinsic) = &**asked {
            spellings.extend(probe_spellings(intrinsic).map(|(spelling, _)| {
                key_spelling(context, &Term::intrinsic(spelling)).hash_up_to_universes()
            }));
        }
        if added
            .iter()
            .any(|(_, entry)| spellings.contains(&entry.key.hash_up_to_universes()))
        {
            return Ok(true);
        }
    }

    for stuck in probes.stopped() {
        let proofs = proofs_named(context, &stuck.probe)?;
        let admitted = admitted_among(
            context,
            &stuck.probe,
            &proofs,
            added
                .iter()
                .map(|(_, entry)| entry.original.clone())
                .collect(),
        )?;
        for (name, entry) in admitted.iter().map(|at| &added[*at]) {
            if context.settled_key(name).is_none() {
                settle(context, name, &entry.original)?;
            }
            let Some(Some(settled)) = context.settled_key(name) else {
                continue;
            };
            if settled.reduct.hash_up_to_universes() == stuck.probe.hash_up_to_universes() {
                return Ok(true);
            }
            if !stuck.thresholds.meet(settled.threshold.as_ref()) {
                continue;
            }
            // The steps [`answered`] takes, but for a whole comparison, which may hold two instances at one and is counted an answer unasked.
            let answer = match answers(
                &mut Reading(&mut *context),
                &stuck.probe,
                &settled.reduct,
                &entry.value,
            )? {
                Answered::Value(_) | Answered::Whole => true,
                Answered::Silent => false,
                _ if context.plain() => false,
                Answered::Atoms(atoms) => {
                    let mut classes = asked_classes(context, &atoms)?;
                    answers_classed(
                        &mut Reading(&mut *context),
                        &stuck.probe,
                        &settled.reduct,
                        &entry.value,
                        &mut classes,
                    )?
                    .is_some()
                }
            };
            if answer {
                return Ok(true);
            }
        }
    }

    Ok(false)
}

/// Whether `entry` is spelled at `height` as it is one equation short of it: at its own spelling both, or settled again or kept at `height` to the spelling beneath it. One no probe has asked for there is not known to stand.
fn stands_one_height_down(context: &Context, entry: &EntryName, height: Height) -> bool {
    // A spelling again is a lookup and the own bound a count over the entry's frame, so the lookup is asked first: a spelling kept asks this of every entry its scan read.
    context
        .spelled_again(entry, height)
        .is_some_and(|again| again.unchanged())
        || height <= context.own_bound(entry)
}

/// [`settle`] at `height`: `start`, the entry's spelling as written at its own height and its own reduced spelling past it, reduced in the view [`Context::settling`] gives the height, and recorded beside what it rests on.
fn settle_at(
    context: &mut Context,
    entry: &EntryName,
    start: &Term,
    height: Height,
) -> Result<(), ReduceError> {
    // The term reduced and its frame are what a hunt for repeated settlements needs: the same pair recurring at an entry's own height is the entry settled anew, and its slowest slices, ordered by a query of the trace, name the keys that pay. The height tells one settled again under an arm from one settled anew. The term is written in Curios/Core, which names every global in full and reads back as the term, and a trace writes a key's text once however often it is settled.
    profile!(
        "reduce::settle",
        key = %start.spelled(&Rc::new(Spelling::core_text(&context.syntax()))),
        frame = entry.depth(),
        height = ?height
    );
    let declined = context.declined();
    let questions = context.questions();
    // Recorded for a spelling again, and recorded apart for an own spelling, so what its key reduced through is no spelling's again it was settled inside.
    context.begin_probes();
    let settled = context.settling(entry, height, |context| {
        reduce(context, start.clone())
            .and_then(|reduct| reduct_spelling(context, &reduct))
            .and_then(|spelled| {
                let threshold = equation_threshold(&mut Reading(&mut *context), &spelled)?;
                Ok((spelled, threshold))
            })
            .probed()
    });
    let probes = Rc::new(context.end_probes());

    // What a solution still to land could change: a key reducing through a metavariable, or stuck on one.
    let unsolved = !zonk_solved_term_metas(context, start).metavars().is_empty();
    // And what either solver could: a question declined for a commit while the key was reduced.
    let levels = (context.declined() != declined).then(|| context.universe_state());
    // And what a withdrawal of level constraints could: an answer conversion gave while the key was reduced.
    let asked = context.questions() != questions;
    // A spelling again is read beside the own spelling it was reduced on from, which a settlement anew of that one replaces.
    let again = (height > context.own_bound(entry)).then(|| start.clone());

    let (settled, footing, outcome) = match settled {
        Ok(reduct) => {
            let unsolved = unsolved
                || reduct
                    .as_ref()
                    .is_some_and(|(spelled, _)| !spelled.metavars().is_empty());
            // And what a rewrite of levels could: a universe metavariable the key or its spelling holds.
            let universes = start.has_universe_meta()
                || reduct
                    .as_ref()
                    .is_some_and(|(spelled, _)| spelled.has_universe_meta());
            let footing = context.footing(unsolved, levels, universes, asked);
            let settled = reduct.map(|(spelled, threshold)| Settled {
                reduct: spelled,
                threshold,
            });
            (settled, footing, Ok(()))
        }
        Err(error) => {
            let footing = context.footing(unsolved, levels, start.has_universe_meta(), asked);
            (None, footing, Err(error))
        }
    };
    match again {
        Some(from) => {
            let unchanged = spelled_below(context, entry, height)
                == Some(settled.as_ref().map(|settled| settled.reduct.clone()));
            context.record_settled_key_again(
                entry.clone(),
                height,
                SpelledAgain::new(Some(from), settled, footing, probes, unchanged),
            );
        }
        None => context.record_settled_key(entry, settled, footing),
    }

    outcome
}

/// The spelling a reduct is compared in: its operands in weak-head normal form where it is a tagged comparison — a connective's right operand behind a stuck left is otherwise left as written, and the two sides would differ by exactly the fold this probe exists to see through — and its solved metavariables materialized. Its levels and sorts as written: a hit holds it at the instance of the form it is compared with.
///
/// The certifier's `canonical_operands`, gated the same way, on a `head_key` rather than on every intrinsic.
fn reduct_spelling(context: &mut Context, term: &Term) -> Result<Term, ReduceError> {
    // A call reduction kept is read at the stuck form its unfolding is, the form a probe reaches before the call is kept, so a key spelled through one definition meets a probe spelled through another where their unfoldings are one.
    let term = unfold_kept_call(context, term.clone())?;
    let spelled = match (&*term, term.head_key()) {
        (Subterm::Intrinsic(intrinsic), Some(_)) => canonical_operands(context, intrinsic)?,
        _ => term,
    };

    // A variable an arm in force refined is spelled as its value, as a key is ([`key_spelling`]): reduction reads one through its refinement only where it meets it at a head.
    Ok(context.spelled_as_refined(&zonk_solved_term_metas(context, &spelled)))
}

/// Reduce `term` until its head constructor is stable.
///
/// Reduction re-enters itself once per operand of a nested intrinsic, once per link of a spine peel, and once per level of a match tower, so a *data*-shaped term puts its depth on the native stack even though its unrolling does not. Running inside [`recurse`] rather than aborting is what keeps [`DEFAULT_BUDGET`](crate::DEFAULT_BUDGET) the only bound that decides whether a term reduces: a stack limit would make acceptance depend on the host's stack size and on frame sizes the optimizer chose, which is exactly the machine-dependence the step budget exists to keep out of the answer.
///
/// A budget that bounded *steps* alone would leave the memory such a walk allocates unbounded: a runaway type-level computation would run until the budget stopped it, allocating as it went. A transition costs one unit, a construction costs what it builds, and the [`Cost::FRAME`] charged at this bracket prices the native frame a level takes — so the stack this walk grows into is bounded by the same number that bounds how far it reduces, and both are facts about the program rather than about the host. `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md` carries the decision.
pub fn reduce(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    // The level itself, charged when it is a new peak — the certifier's `whnf` charges the same row the same way. See [`Context::enter_level`] and [`Cost::FRAME`].
    context.enter_level()?;
    let reduct = recurse(|| reduce_within(context, term));
    context.leave_level();

    reduct
}

fn reduce_within(context: &mut Context, mut term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own reduct, asked of no table ([`weak_head_value`]).
    if weak_head_value(&term) {
        return Ok(term);
    }
    if let Some(cached) = context.cached_reduced(&term) {
        return Ok(cached);
    }

    // A closed term takes the machine: same rules, same counter, machine depth instead of one native frame per element. Stored under the same cache entry a strategy-derived reduct would be.
    if accelerable(&term) {
        let entry = term.clone();
        let result = reduce_closed(context, term, Demand::Whnf)?;
        context.reduce(entry, &result);

        return Ok(result);
    }

    // The term as its solutions spell it takes the machine where the term as written does not ([`solved_spelling`]). Remembered under both spellings, so asking again of the written one is a lookup and not the walk that spells the other.
    if let Some(solved) = solved_spelling(context, &term) {
        let result = reduce_within(context, solved)?;
        context.reduce(term, &result);

        return Ok(result);
    }

    let entry = term.clone();
    // How many questions had been declined for a commit when this reduction began: its reduct is remembered only where none was since ([`remember`]).
    let declined = context.declined();
    // Whether the loop is continuing from an answer the reduced spellings gave. See the `Reduce::Break` arm below.
    let mut answered = false;
    // The call the loop has unfolded since it last made progress, handed back where what it unfolds to is a stuck `match` ([`kept_call`]).
    let mut call = None;

    loop {
        context.spend(Cost::STEP)?;
        if call.is_none() && is_call(&term) {
            call = Some(term.clone());
        }
        // Whether a step from here only unfolds what stands — a call's head, a `let`, a name — rather than taking an arm or a field, which is progress past the call.
        let unfolds = matches!(
            &*term,
            Subterm::Apply(_)
                | Subterm::Let(_)
                | Subterm::Instance(_)
                | Subterm::Var(_)
                | Subterm::Metavar(_)
        );

        let step = 'step: {
            // The first of the two points the equations in force are asked at: before the term is taken apart, so an answer does not wait on affording its reduction.
            match refined_written(context, &term) {
                Written::Answer(value) => break 'step Reduce::Continue(value),
                Written::SetAside => break 'step Reduce::Break(term.clone()),
                Written::Silent => {}
            }

            let closed = !term.has_local_free() && !term.has_metavar();
            // An intrinsic's allocation, for a fold that leaves it as it was to hand back ([`Term::rebuilt`]).
            let intrinsic = matches!(&*term, Subterm::Intrinsic(_)).then(|| term.clone());
            match Term::unwrap_or_clone(term) {
                Subterm::Intrinsic(written) => Reduce::Break(
                    intrinsic
                        .expect("an intrinsic's allocation is kept")
                        .rebuilt(reduce_intrinsic(context, &written)?),
                ),
                // The scrutinee is reduced by a nested call, so a tower of matches over a deep closed spine costs one native frame per link. That is data-shaped depth, which is what [`recurse`] at the entry point is for. The nested call probes and stores the reduction cache under the scrutinee itself, so a warm scrutinee needs no special case here.
                Subterm::Match(m) => {
                    // A match the instance it states decides does not reduce its scrutinee, and reads nothing of it: a match that states one eliminates a proposition, whose closed proofs are total and are its one constructor. Closed, it is its arm: at no payload where the arm names none, as the closed machine takes it, and at the payload the stated instance's indices say where it names one. Open, stating an instance of a proposition whose indices pin its payload, it is its arm at that payload where the instance is the one the constructor builds there, and stands where it is not. A match that states none is reduced by its scrutinee's value, a match on data among them, whose closed scrutinee may be a loop no checker unfolds.
                    let fired = match m.cases.sole_arm() {
                        None => None,
                        Some((tag, arm)) => {
                            let payload = match (closed, m.cases.stated()) {
                                (true, Some(_)) if m.cases.unread().is_some() => {
                                    Some(Some(Vec::new()))
                                }
                                (_, None) => None,
                                (true, Some(instance)) => match stated(context, instance, tag)? {
                                    Said::Stated(stated) => Some(Some(stated.payload)),
                                    Said::Open => Some(None),
                                    Said::Silent => None,
                                },
                                (false, Some(instance)) => unread_payload(context, instance, tag)?,
                            };

                            match payload {
                                None => None,
                                Some(None) => {
                                    Some(Reduce::Break(Term::from(Subterm::Match(m.clone()))))
                                }
                                Some(Some(_)) if m.cases.unread().is_some() => {
                                    m.cases.unread().map(Reduce::Continue)
                                }
                                Some(Some(payload)) if payload.len() == arm.arity() => Some(
                                    Reduce::Continue(arm.open(&payload.iter().collect::<Vec<_>>())),
                                ),
                                Some(Some(_)) => None,
                            }
                        }
                    };

                    match fired {
                        Some(step) => step,
                        None => {
                            let value = reduce(context, m.head)?;
                            let forced = force_rec(context, value)?;

                            match reduce_match(
                                scrutinee_read(context, &m.cases, forced)?,
                                m.goal,
                                m.cases,
                            ) {
                                Reduce::Break(stuck) => match tested(context, &stuck)? {
                                    Some(arm) => Reduce::Continue(arm),
                                    None => Reduce::Break(stuck),
                                },
                                step => step,
                            }
                        }
                    }
                }
                Subterm::Apply(apply) => reduce_apply(context, apply)?,
                Subterm::Proj(proj) => reduce_proj(context, proj)?,
                Subterm::Func(func) => reduce_func_eta(context, func)?,
                Subterm::Let(let_) => reduce_let(context, let_)?,
                Subterm::Var(var) => reduce_var(context, var),
                Subterm::Metavar(metavar) => reduce_metavar(context, metavar),
                Subterm::Instance(instance) => reduce_instance(context, instance)?,
                // `InductType`/`Variant` and `StructType`/`Struct` are intrinsic normal forms, like `Tuple`: their sub-terms are not reduced in WHNF.
                //
                // A written form is stuck too. One reaches here: `elaborate_apply` substitutes a *postponed* argument's raw term into the remaining telescope and the result type (that raw spelling is load-bearing — beta-reducing it through the result is what lets `expect` pin the metavariables the postponed slot is waiting on), so a lambda whose body projects by label brings a written projection onto a not-yet-solved head, which no earlier pass could have resolved. Stuck, the conversion it sits under fails as an ordinary mismatch at its origin extent, or succeeds once the slot is settled and re-opened.
                term => Reduce::Break(term.into()),
            }
        };

        match step {
            Reduce::Continue(next) => {
                if !unfolds {
                    call = None;
                }
                term = next;
            }
            // A stuck form standing under an arm's equation *is* that case's value. The second of the two points, which does not go round to the first: that one asks about a term before it is taken apart, this one about a form reduction stopped at, and taken round it would be taken apart again without end. The certifier's steps, in the certifier's order: the written spellings, then the entries' reduced ones, then a fold over classed atoms.
            //
            // **An answer a reduced spelling gave is final**: reduction goes on from it and puts what it comes to to no reduced spelling. That is a rule rather than an observation: a reduced spelling can itself be a case value, where equations outside an entry decide its key, whose spelling then settles to that value. Asked again, such a value would answer itself, which the loop would take for progress until the budget ran out, and two entries spelled as each other's values would trade it back and forth the same way. The written spellings are asked at every stop, no key being a constructor, and so is the fold, which no equation answers.
            Reduce::Break(result) => {
                let refined = match refined_written(context, &result) {
                    Written::Answer(value) => Some(value),
                    Written::SetAside | Written::Silent if !answered => {
                        let refined = refined_reduct(context, &result)?;
                        answered = refined.is_some();
                        refined
                    }
                    Written::SetAside | Written::Silent => None,
                };
                // Where no equation answers, a fold the elaborator's own conversion decides is reduced on. Asked after every equation, where the certifier's reducer asks, so the two take one answer where an equation and a fold both have one — which only an arm no value reaches can make differ.
                let next = match refined {
                    Some(value) => Some(value),
                    None => refolded(context, &result)?,
                };
                match next {
                    Some(value) => {
                        call = None;
                        term = value;
                    }
                    None => {
                        let result = kept_call(call.as_ref(), result);
                        remember(context, declined, entry, &result);
                        return Ok(result);
                    }
                }
            }
        }
    }
}

/// What reduction hands back for a `call` it unfolded to `reduct` since it last made progress: `call` itself where `reduct` is the stuck `match` its unfolding ends on, and `reduct` otherwise. A recursive member's call is kept folded where its unfolding sticks again ([`Unfolded`]); this is that rule for every definition, so what reduction hands back of a call follows neither whether its definition names itself nor whether the call was reached at the root, past a field or an arm, or as an operand a fold forces, and a pair a stuck term is taken apart into holds the call the problem wrote. The call kept is the first one unfolded since the last arm, field or answer: one its unfolding makes on the way is a helper the problem never wrote. The certifier's `whnf` keeps one by the same test.
///
/// A recursive item's member is defined as its group's projection, so a call of it steps to the member's call, a normal form here, and never to the `match` its body is stuck on: the member's rule keeps it ([`force_rec`]).
fn kept_call(call: Option<&Term>, reduct: Term) -> Term {
    match (call, &*reduct) {
        (Some(call), Subterm::Match(_)) => call.clone(),
        _ => reduct,
    }
}

/// Whether `term` is a call of a global definition, the one shape [`kept_call`] keeps, and which a reader of what a stuck form waits on reads as it reads a folded recursive call.
pub fn is_call(term: &Term) -> bool {
    matches!(&**term, Subterm::Apply(_)) && matches!(&**term.call_root(), Subterm::Instance(_))
}

/// One unfolding of a call [`kept_call`] kept, reduced: `None` for any other term, a call of a global no value stands for among them. Taken where the call meets a reader of what its unfolding is — conversion against another shape, a reader of a stuck `match`'s inside — as a recursive member's folded call is forced there.
pub fn kept_unfolding(context: &mut Context, term: &Term) -> Result<Option<Term>, ReduceError> {
    let Subterm::Apply(apply) = &**term else {
        return Ok(None);
    };
    if !is_call(term) {
        return Ok(None);
    }
    match unfold_rec_apply(context, apply.clone())? {
        Some(unfolded) => Ok(Some(reduce(context, unfolded)?)),
        None => Ok(None),
    }
}

/// `term` past every call [`kept_call`] kept, each unfolded ([`kept_unfolding`]) until the form its unfolding reduces to: the stuck `match` a reader of its inside reads.
pub fn unfold_kept_call(context: &mut Context, mut term: Term) -> Result<Term, ReduceError> {
    while let Some(unfolded) = kept_unfolding(context, &term)? {
        term = unfolded;
    }
    Ok(term)
}

/// Remember `result` as `entry`'s reduct, unless a question was declined for a commit since `declined` was read, where the reduction began.
///
/// **A reduct taken across a declined question is one the solver can change.** The question was answered no because answering yes would have committed a solution or a level constraint (`same_uncommitted`), so the same reduction, taken once the solver has moved, may reach further. Remembered, the stuck reduct would stand for the declaration and what the elaborator accepts would follow the order its terms were reduced in. A reduct no rule of reduction read a level for is remembered as before.
fn remember(context: &mut Context, declined: u64, entry: Term, result: &Term) {
    if context.declined() == declined {
        context.reduce(entry, result);
    }
}

/// Reduce `term` to a deep normal form for **diagnostic display**: every position is taken to weak-head normal form and its sub-terms recursively normalized, opening the type-former binders (`FuncType`/`Func`/`TupleType`) under fresh variables.
///
/// `reduce` alone stops at the head: an inductive type's indices are not sub-reduced, so a concept-method projection standing in an index position — `Vec(Nat, Add/add(0, 1))`, spelled `Vec(Nat, (sys/witness~0).0(0, 1))` once resolution has picked the intrinsic witness — survives verbatim into a type-mismatch message. Normalizing the index collapses it to the value it denotes (`Vec(Nat, 1)`), or, when an operand is symbolic, to the underlying operator intrinsic (`Vec(Nat, n + m)`) the printer spells infix.
///
/// Display-only and best-effort: the result is never fed back into the certifier, and an exhausted step budget propagates so callers can fall back to the un-normalized spelling. The binder-heavy stuck forms (`Rec`, `Match`) keep their WHNF shape rather than being reduced under their own binders — they seldom carry the arithmetic this targets, and opening every case arm buys a diagnostic nothing.
///
/// A name whose unfolding stalls at one of those forms keeps its name. `double(n)` over a `rec` unfolds to the folded call's canonical neutral — a `RecProj`-headed application — and a `match`-defined function applied to a variable unfolds to a stuck `Match`; the printer has no name for either, so it spells the whole body, a recursive group twice over, once per reference, and the reader's `n` is renamed against the binders the body brought in. The body says nothing the name does not, so the head stays as written and only the arguments normalize. A method's call is a name too: its head is the witness resolution picked, projected, which the report writes as the method's call by its path, so `Ord/ord(a, b)` at `Nat` stays as its reader wrote it where it would be spelled as `Nat`'s comparison, a `match` on `a < b`. A stuck call an arm built, headed by its group's projection where its author wrote the name, keeps its head for the same reason: normalized alone, the projection is forced to its member's body and the call is spelled as that body applied. A name whose unfolding reaches an operation of `/sys` the report's reader writes by no name keeps its name too (`unwritten_unfolding`): the reduct has no spelling where the reader stands, and a term with one such name is shown whole as the compiler holds it. A name that unfolds to something that *computed* — a literal, a constructor, a type former — still unfolds, which is what the witness-collapse and `2 + 3` fixtures in `curios/src/tests/runtime/diagnostic.rs` and `curios-pipeline/src/tests/diagnostic.rs` hold.
///
/// **A term is normalized once per display.** A report shows types elaboration built, and a type is a graph — sixty lines of `let`, each pairing the one before it with itself, state a type of sixty-one nodes — so a walk that normalized every occurrence would rebuild the type's tree, which no budget stops: a remembered reduct is free and a level is charged only where it is a new peak. Every position recurses through `normalize_known`, which keeps what this display has normalized. An answer stays true for the whole display, since the walk changes nothing a normal form reads — no definition, refinement or solution — and every term it is asked about is closed: a binder is opened to a fresh variable before its scope is entered, so two terms that are equal here denote the same thing.
pub fn normalize(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    normalize_known(context, &mut HashMap::new(), term)
}

/// [`normalize`] beside the terms this display has already normalized.
fn normalize_known(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    term: Term,
) -> Result<Term, ReduceError> {
    // Only a closed term is kept: one with a loose index means what the binder around it makes it mean. None reaches here, a binder being opened before its scope is entered, so this states the rule where it is relied on.
    let kept = term.closed();
    if kept && let Some(normal) = known.get(&term) {
        return Ok(normal.clone());
    }

    // Charged and guarded as `zonk_term` is: a level is a peak of depth the budget prices ([`Cost::FRAME`]), and the walk runs inside [`recurse`] so a deep term buys depth with heap rather than overflowing the native stack. Display-only or not, this walk is a route into unbounded computation — a term ten thousand applications deep, or a solution that reaches itself, would otherwise send it down the main thread's stack until the process aborted with no diagnostic at all, which is the one outcome a *diagnostic* walk must not have. Charged, the declaration's budget refuses the walk and the caller falls back to the un-normalized spelling, as its contract already allows.
    context.enter_level()?;
    let normalized = recurse(|| normalize_level(context, known, term.clone()));
    context.leave_level();

    let normalized = normalized?;
    if kept {
        known.insert(term, normalized.clone());
    }

    Ok(normalized)
}

/// The one choke point of the normalization walk, under the level [`normalize`] charged.
fn normalize_level(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    term: Term,
) -> Result<Term, ReduceError> {
    let reduced = reduce_forced(context, term.clone())?;
    if stalled_unfolding(&term, &reduced) || unwritten_unfolding(context, &term, &reduced) {
        return normalize_arguments(context, known, term);
    }
    let extent = reduced.extent();

    let inner = match Term::unwrap_or_clone(reduced) {
        Subterm::Apply(Apply { head, arguments }) => Subterm::Apply(Apply {
            // A folded recursive call reduction left standing keeps its head, as a name whose unfolding stalls keeps its name: normalized alone, the head is forced to its member's body, a lambda applied where it stands, and the refold after this walk names a group and no body.
            head: match head.is_folded() {
                true => normalize_arguments(context, known, head)?,
                false => normalize_known(context, known, head)?,
            },
            arguments: normalize_argument_vec(context, known, arguments)?,
        }),
        // A folded call projected by a field keeps its head, as an applied one does.
        Subterm::Proj(Proj { head, field }) => Subterm::Proj(Proj {
            head: match head.is_folded() {
                true => normalize_arguments(context, known, head)?,
                false => normalize_known(context, known, head)?,
            },
            field,
        }),
        Subterm::InductType(InductType {
            name,
            universes,
            params,
            indices,
        }) => Subterm::InductType(InductType {
            name,
            universes,
            params: normalize_each(context, known, params)?,
            indices: normalize_each(context, known, indices)?,
        }),
        Subterm::StructType(StructType {
            name,
            universes,
            params,
        }) => Subterm::StructType(StructType {
            name,
            universes,
            params: normalize_each(context, known, params)?,
        }),
        Subterm::Variant(Variant {
            name,
            universes,
            params,
            tag,
            payload,
        }) => Subterm::Variant(Variant {
            name,
            universes,
            params: normalize_each(context, known, params)?,
            tag,
            payload: normalize_each(context, known, payload)?,
        }),
        Subterm::Struct(Struct {
            name,
            universes,
            params,
            fields,
        }) => Subterm::Struct(Struct {
            name,
            universes,
            params: normalize_each(context, known, params)?,
            fields: normalize_each(context, known, fields)?,
        }),
        Subterm::Tuple(Tuple { fields }) => Subterm::Tuple(Tuple {
            fields: normalize_each(context, known, fields)?,
        }),
        Subterm::FuncType(func_type) => Subterm::FuncType(FuncType {
            telescope: normalize_telescope(context, known, func_type.telescope)?,
        }),
        Subterm::Func(func) => Subterm::Func(Func {
            telescope: normalize_telescope(context, known, func.telescope)?,
        }),
        Subterm::TupleType(TupleType { telescope }) => Subterm::TupleType(TupleType {
            telescope: normalize_tuple_telescope(context, known, telescope)?,
        }),
        Subterm::Metavar(Metavar { id, spine, origin }) => Subterm::Metavar(Metavar {
            id,
            spine: normalize_each(context, known, spine.iter().cloned().collect())?.into(),
            origin,
        }),
        // Leaves (`Type`/`Prop`/`Var`/`Intrinsic`, the last already carrying reduced operands) and the binder-heavy stuck forms (`Let`/`Rec`/`Match`) keep their weak-head normal shape. A stuck `Instance` is both at once: its head is a variable or an already-stuck projection, so there is nothing under it to normalize.
        other => other,
    };

    Ok(match extent {
        Some(extent) => Term::placed(extent, inner),
        None => Term::from(inner),
    })
}

fn normalize_each(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    terms: Vec<Term>,
) -> Result<Vec<Term>, ReduceError> {
    terms
        .into_iter()
        .map(|t| normalize_known(context, known, t))
        .collect()
}

fn normalize_argument_vec(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    arguments: Vec<Argument>,
) -> Result<Vec<Argument>, ReduceError> {
    arguments
        .into_iter()
        .map(|argument| {
            Ok(Argument {
                term: normalize_known(context, known, argument.term)?,
                plicity: argument.plicity,
            })
        })
        .collect()
}

/// The head of an application, or the term itself: the position a name sits in, and the position a stuck form shows at. An instance is not looked through — the name it holds is no term — so a caller asking about the head's shape matches `Instance` beside the bare name.
pub fn applied_head(term: &Term) -> &Term {
    match &**term {
        Subterm::Apply(Apply { head, .. }) => head,
        _ => term,
    }
}

/// Whether `head` is a name a report writes as its reader does: a variable, a definition's instance, or a method projected off one, which the report writes as the method's call by its path (`written`).
fn named(head: &Term) -> bool {
    match &**head {
        Subterm::Var(_) | Subterm::Instance(_) => true,
        Subterm::Proj(Proj { head, .. }) => {
            matches!(&**head, Subterm::Var(_) | Subterm::Instance(_))
        }
        _ => false,
    }
}

/// Whether reducing `written` to `reduced` only unfolded a name ([`named`]) into one of the binder-heavy stuck forms — a folded recursive call or recursive group, a stuck `match`, a lambda or a `let`, bare or at the head of an application. `double(n)` over a `rec` is the paradigm: the name unfolds to the folded call's canonical neutral, which spells as the whole group and says nothing the name did not; and `Ord/ord(a, b)` at `Nat` unfolds to `Nat`'s comparison, a `match` on `a < b` its reader never wrote. [`normalize`] keeps the name for display.
fn stalled_unfolding(written: &Term, reduced: &Term) -> bool {
    named(applied_head(written))
        && matches!(
            &**applied_head(reduced),
            Subterm::Rec(_) | Subterm::Match(_) | Subterm::Func(_) | Subterm::Let(_)
        )
}

/// Whether reducing `written` to `reduced` unfolded a name ([`named`]) into an operation of `/sys` the report's reader writes by no name ([`Context::reader_writes`]): the declaration `/sys` writes the operation by, which a printer would name it by ([`intrinsic_form`]), is one no path the reader may write leads to. `Flt/rounded/add(Rounding/toward_zero(), a, b)` is the paradigm: `/std` dispatches on the rounding to an addition it exports by no name, so the reduct has no spelling where the call has one. [`normalize`] keeps the name for display.
fn unwritten_unfolding(context: &Context, written: &Term, reduced: &Term) -> bool {
    if !named(applied_head(written)) {
        return false;
    }
    let Subterm::Intrinsic(operation) = &**reduced else {
        return false;
    };

    match intrinsic_form(operation.clone(), false, |_| false) {
        IntrinsicForm::Named(path) => {
            !context.reader_writes(&intrinsic_global(context.syntax().roots.sys, path))
        }
        IntrinsicForm::Call { path, .. } | IntrinsicForm::Proved { path, .. } => {
            !context.reader_writes(&intrinsic_global(context.syntax().roots.sys, &path))
        }
        _ => false,
    }
}

/// [`normalize`] with the head held as written: the arguments are normalized, the name is not unfolded.
fn normalize_arguments(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    term: Term,
) -> Result<Term, ReduceError> {
    let extent = term.extent();

    let inner = match Term::unwrap_or_clone(term) {
        Subterm::Apply(Apply { head, arguments }) => Subterm::Apply(Apply {
            head,
            arguments: normalize_argument_vec(context, known, arguments)?,
        }),
        other => other,
    };

    Ok(match extent {
        Some(extent) => Term::placed(extent, inner),
        None => Term::from(inner),
    })
}

/// Normalize a function/Π telescope (`Func`/`FuncType`): each parameter type, then the body, every one opened under fresh variables standing for the binders before it and re-closed under their labels — the display-side counterpart of [`convert`](mod@crate::convert)'s `compare_func_type` walk.
fn normalize_telescope(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    telescope: Telescope<Term>,
) -> Result<Telescope<Term>, ReduceError> {
    normalize_members(context, known, &telescope, normalize_known)
}

/// Normalize a Σ telescope (`TupleType`): its field types, exactly like [`normalize_telescope`]. The `Done` body is `()`, carrying nothing to reduce.
fn normalize_tuple_telescope(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    telescope: Telescope<()>,
) -> Result<Telescope<()>, ReduceError> {
    normalize_members(context, known, &telescope, |_, _, ()| Ok(()))
}

/// Each entry normalized under a fresh variable per binder before it, in one walk, each under the mark it had, and the payload opened at all of them and handed to `payload`: what the two normalizers rebuild with one pass of `Telescope::build_marked`, rather than recursing into the reopened rest and re-closing every level.
fn normalize_members<B: Bound>(
    context: &mut Context,
    known: &mut HashMap<Term, Term>,
    telescope: &Telescope<B>,
    payload: impl FnOnce(&mut Context, &mut HashMap<Term, Term>, B) -> Result<B, ReduceError>,
) -> Result<Telescope<B>, ReduceError> {
    let mut entries = Vec::new();
    let mut cursor = telescope.cursor();

    while let Some(Entry {
        mark, domain: ty, ..
    }) = cursor.entry()
    {
        let ty = normalize_known(context, known, ty)?;
        entries.push((mark, cursor.advance_fresh(|hint| context.fresh(hint)), ty));
    }

    let body = cursor.body().expect("a cursor past every entry");
    Ok(Telescope::build_marked(
        entries,
        payload(context, known, body)?,
    ))
}
