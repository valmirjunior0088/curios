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
        contracted_redexes, hold_at_one_instance, zonk_solved_term_metas,
    },
    crate::{
        Binders, Error, SortReader, apply_param_types, is_prop, is_prop_to, locals_outside_spines,
        looked_up, one_once_joined, quality_of, reduce_with, same_uncommitted, sort_of,
        unfolded_with, written_sort_of,
    },
    curios_common::recurse,
    curios_core::{
        Advance, Applications, Apply, Argument, Atom, Bound, Build, ClosedHost, ClosedMemo, Cost,
        Demand, Entry, Exhaustion, Free, Func, FuncType, Global, Hearing, InductDecl, InductType,
        Intrinsic, Match, Member, Mention, Metavar, Operand, Polarity, Probe, Produced, Proj,
        Quality, RecursionAt, ReduceError, Reducer, Sort, Struct, StructDecl, StructType, Subterm,
        Telescope, Term, Tuple, TupleType, UniverseConstraintOrigin, UniverseParam, Universes,
        Variance, Variant, accelerable, project_literal, reduce_closed, universe_params,
        weak_head_value,
    },
    curios_rules::{
        Answered, Driver, EquationInView, HeldHeads, Judge, ReadsProofs, ReductionDriver, Reducts,
        RefinedWritten, WeakHeadHost, answers, built_by_a_call, canonical_operands,
        case_target_indices, contracted, could_answer, first_not_an_arms_own, force,
        leaves_the_filter, pinned_instance, reads_as_settled, reduce_folded, step_let,
        sticks_further_on, told_by_their_keys, unfold_kept_call, unfold_rec_apply, weak_head,
        widens_the_filter,
    },
    curios_surface::{
        IntrinsicForm, IntrinsicOperand, Spellable, Spelling, intrinsic_form, intrinsic_global,
    },
    curios_tracing::{profile, sample},
    std::{
        collections::{BTreeSet, HashMap},
        rc::Rc,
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

    fn payload_proofs(&self, family: &Global, tag: &Atom) -> Option<Vec<bool>> {
        self.payload_proofs(family, tag)
    }

    fn closed_memo(&mut self) -> &mut ClosedMemo {
        self.closed_memo_mut()
    }
}

/// `term` as its solutions spell it, where that is in the closed machine's domain and `term` as written is not: closed, and every metavariable it holds solved.
///
/// **A solved metavariable is not an open one.** A hidden member unification has solved — the `@A` of `/std/Parse/run`, of `/std/Eq` — is spelled as its metavariable until its declaration is zonked, and the certifier is handed the term with the solution in its place. Asked of the term as written, the gate declines every closed claim that leaves a member to inference: the recursive strategy reduces it from the top, the machine run on each closed piece it meets under a memo of its own, and answers by name where the machine answers by value, a constructor over everything it left unentered, which the solver then commits a metavariable to and re-validation types whole.
///
/// **Substituted only where a run or a remembered reduct follows.** A term over a free variable, or over a metavariable left open, is the recursive strategy's as written, and [`solved_through`] tells before anything is substituted, so the walk that writes the solutions in is paid by a term the machine then takes. One an equation in view may answer is the recursive strategy's ([`Context::of_the_scope`]), and is told to be so by the names its solutions write in.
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
/// **A reduct is handed over with its solved metavariables substituted.** A fold pairs by identity — a summand with a summand, a factor with a factor — and reduction opens nothing inside a stuck call, where an operator still reaches its concept through a witness metavariable of its own, solved and not yet spliced: two occurrences of `f(a + b)` are two terms until both are substituted. The certifier is handed substituted terms, so read as they stand the elaborator alone would refuse what a fold decides.
impl Reducer for Context<'_> {
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.member_at(name, universes)
    }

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

    fn equations_in_force(&self) -> bool {
        self.has_scrutinee_refinements()
    }
}

/// The elaborator's strategy as the steps both reductions take alike enter it again ([`ReductionDriver`]).
impl ReductionDriver for Context<'_> {
    fn whnf(&mut self, term: Term) -> Result<Term, ReduceError> {
        reduce(self, term)
    }

    fn force_rec(&mut self, term: Term) -> Result<Term, ReduceError> {
        force_rec(self, term)
    }
}

/// What the weak-head loop both checkers run asks of the elaborator ([`WeakHeadHost`]).
impl WeakHeadHost for Context<'_> {
    fn of_the_scope(&self, term: &Term) -> bool {
        Context::of_the_scope(self, term)
    }

    fn enter_level(&mut self) -> Result<(), ReduceError> {
        Context::enter_level(self)
    }

    fn leave_level(&mut self) {
        Context::leave_level(self);
    }

    fn refined_written(&mut self, term: &Term) -> RefinedWritten {
        refined_written(self, term)
    }

    fn refined_reduct(&mut self, value: &Term) -> Result<Option<Term>, ReduceError> {
        refined_reduct(self, value)
    }

    fn stated_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
        Ok(match stated(self, instance, tag)? {
            Said::Stated(stated) => Some(Some(stated.payload)),
            Said::Open => Some(None),
            Said::Silent => None,
        })
    }

    fn unread_payload(
        &mut self,
        instance: &Term,
        tag: &Atom,
    ) -> Result<Option<Option<Vec<Term>>>, ReduceError> {
        unread_payload(self, instance, tag)
    }

    fn stands_for(&self, name: &Term) -> Option<Term> {
        match &**name {
            Subterm::Var(var) => self.var_reduct(var.as_free()?).cloned(),
            // A recursive slot is read once its group is settled and descends (`Settling`), and stands for nothing until then, filled or not: a member's name is defined as its slot, so this is where every reading of a member in its group's signatures and bodies is gated.
            Subterm::Metavar(metavar) if !self.is_withheld_rec_slot(metavar.id) => {
                // Resolution rewrites the (birth-named) solution through the occurrence's spine, so a solution mentioning a sibling binder lands on whatever that binder corresponds to here.
                self.resolve_metavar(metavar)
            }
            _ => None,
        }
    }

    fn declared_value(&self, name: &Global, universes: &Universes) -> Option<Term> {
        self.value_at(name, universes).cloned()
    }
}

/// The elaborator's side of the shared-analysis seam.
///
/// Both methods are `typing`'s wrappers: they exist so a failure reaches the user as a placed diagnostic naming the offending term rather than as a bare `ReduceError`, which is precisely the split [`Driver::Error`] formalizes.
impl Driver for Context<'_> {
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.member_at(name, universes)
    }

    type Error = Error;

    /// Plain reduction, as the seam asks: a shared analysis borrows no opinion of the elaborator's conversion through the term it reads. A call reduction kept is unfolded to the stuck `match` its unfolding is, the form every analysis reads a type in. A sort is handed over with its quality as far as it is solved: what a use of a declaration over a `Sort` states is a metavariable until the declaration around the use closes, and a recursion is graded before that.
    fn force(&mut self, term: &Term) -> Result<Term, Self::Error> {
        let forced = self.plainly(|context| {
            let reduced = reduce_with(context, term)?;
            unfolded_with(context, &reduced)
        })?;

        Ok(match &*forced {
            Subterm::Sort(Sort { quality, level }) => {
                Term::sort_at(self.universes().quality(*quality), level.clone())
            }
            _ => forced,
        })
    }

    /// [`Driver::force`]: the elaborator grades only by walks minting every binder they grade (`group_totality`), an item's and a group's as it settles, so no equation in force names one.
    fn force_graded(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Driver::force(self, term)
    }

    /// `term` with its solved metavariables substituted first, as every reduct of this strategy's is handed over.
    fn reduce_graded(&mut self, term: &Term, reducts: &mut Reducts) -> Result<Term, Self::Error> {
        self.plainly(|context| {
            let solved = zonk_solved_term_metas(context, term);

            reduce_folded(context, reducts, solved).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(term.clone(), refusal)
                })
            })
        })
    }

    /// [`Driver::reduce_graded`]: the walk the elaborator grades by keeps a name of its own for a binder of a lambda applied on the spot, which this context knows nothing of.
    fn reduce_written(&mut self, type_: &Term, reducts: &mut Reducts) -> Result<Term, Self::Error> {
        self.reduce_graded(type_, reducts)
    }

    fn assumption(&self, name: &Free) -> Option<&Term> {
        Context::assumption(self, name)
    }

    /// Its solved metavariables materialized, for the reason [`Driver::refined`] gives, and one not solved yet naming nothing: a type nobody wrote is one until its first use says what it is, and the certifier, which is handed the type whole, has the last word on what an arm solved meanwhile.
    fn named_by_the_type(&self, name: &Free) -> Vec<Free> {
        Context::assumption(self, name)
            .into_iter()
            .flat_map(|type_| locals_outside_spines(&zonk_solved_term_metas(self, type_)))
            .collect()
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

    fn of_the_scope(&self, term: &Term) -> bool {
        WeakHeadHost::of_the_scope(self, term)
    }

    fn held_kept(&self, recursion: &RecursionAt) -> Option<HeldHeads> {
        Context::held_kept(self, recursion)
    }

    fn keep_held(&mut self, recursion: RecursionAt, held: HeldHeads) {
        Context::keep_held(self, recursion, held);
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
    /// Classified as the type is written, which is what the certifier checks a solution at, the two sorts held to one quality: a quality left to a caller or to inference fits only itself, which is what the certifier finds at each assignment it judges the declaration at. The levels are this checker's to infer: the relation the answer needs is recorded where the store stays consistent with it (`UniverseSolver::settle_leq`), so the declaration's scheme states it and the certifier, which decides under that scheme, answers alike.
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
        let below = written_sort_of(self, type_).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(type_.clone(), refusal)
            })
        })?;
        // A type no sort is read of is not known to sit below any universe.
        let Some(below) = below else {
            return Ok(false);
        };

        Ok(below.quality == above
            && self.universes_mut().settle_leq(
                below.level,
                upper,
                UniverseConstraintOrigin::Converted,
            ))
    }

    /// Read off the quality alone (`quality_of`). One left to a caller or not solved yet is neither: the certifier judges the declaration at `Prop` too.
    fn is_proposition(&mut self, type_: &Term) -> Result<Option<bool>, Self::Error> {
        let Some(quality) = quality_of(self, type_)? else {
            return Ok(None);
        };
        SortReader::IsProposition.answering(self, quality);

        Ok(match quality {
            Quality::Prop => Some(true),
            Quality::Type => Some(false),
            Quality::Param(_) | Quality::Meta(_) => None,
        })
    }

    /// Typing's reduction, outside `Context::plainly`: a missed equation and a one-arm match of a proposition are asked of this checker's conversion.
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

    /// The declaration's own budget, the refusal naming `term`.
    fn charge(&mut self, cost: Cost, term: &Term) -> Result<(), Self::Error> {
        Context::spend(self, cost).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(term.clone(), refusal)
            })
        })
    }

    /// The level counted with the reductions' own, the refusal naming `term`.
    fn level<R>(
        &mut self,
        term: &Term,
        walk: impl FnOnce(&mut Self) -> Result<R, Self::Error>,
    ) -> Result<R, Self::Error> {
        Context::enter_level(self).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(term.clone(), refusal)
            })
        })?;
        let walked = recurse(|| walk(self));
        Context::leave_level(self);

        walked
    }

    /// The parameters entered in a frame of their own, as every walk of the elaborator's enters a member it opens, by `Context::enter`.
    fn under_parameters<R>(
        &mut self,
        telescope: &Telescope<Term, Term>,
        walk: impl FnOnce(&mut Self, Vec<Argument>, Term) -> R,
    ) -> R {
        self.with_frame(|context| {
            let mut cursor = telescope.cursor();
            let mut arguments = Vec::new();
            while let Some(Entry { mark, domain, .. }) = cursor.entry() {
                let parameter = cursor.advance_fresh(|hint| context.fresh(hint));
                context.enter(&parameter, &domain, mark);
                arguments.push(Argument {
                    term: Term::free_var(&parameter),
                    plicity: mark,
                });
            }
            let answer = cursor.body().expect("a cursor past every entry");

            walk(context, arguments, answer)
        })
    }
}

/// Which parts of a stuck form the elaborator's conversion reads nowhere, for the filter in front of an arm's equation: each part at the type that conversion compares it at (`Context::parts_at_types`) where `is_prop`, asked plainly, holds it a proposition. The certifier's `proof_parts`, by the elaborator's own lookups; a refusal that is no exhaustion of the budget is that no part is known to be a proof.
impl ReadsProofs for Context<'_> {
    fn proof_parts(&mut self, term: &Term) -> Result<Vec<usize>, ReduceError> {
        let mut proofs = Vec::new();
        for (part, type_) in self.parts_at_types(term)? {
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

    fn built_by_a_call(&self, term: &Term) -> Option<Term> {
        built_by_a_call(self, term)
    }

    fn names_a_loop(&self, term: &Term) -> bool {
        Context::names_a_loop(self, term)
    }
}

impl Context<'_> {
    /// Each part of `term` whose position states a type, by its identity, beside that type, which is the one conversion compares the part at: an application's arguments at its head's function type (`apply_param_types`), a constructor's parameters and a type former's parameters and indices at its family's arity, a structure type's parameters at its declaration's, a constructor's payload and a struct literal's fields at the declaration's telescope, each opened at the parts before it, and an operation's operands at its signature. A part no position types is none of them.
    pub(crate) fn parts_at_types(
        &mut self,
        term: &Term,
    ) -> Result<Vec<(usize, Term)>, ReduceError> {
        Ok(match &**term {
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
                let signature = operation.signature();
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
        })
    }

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

/// Force a recursive call in WHNF position. The main loop treats one as a normal form, so an eliminator that demands its value unfolds it here and re-reduces, repeating if what it opens on is another. A non-productive recursion spins until the step budget runs out.
///
/// The force either reaches a value some eliminator can absorb or keeps a call it unfolded. What it keeps is decided by whether an unfolding got anywhere, and there are three ways for it to have done so: a **head constructor** is progress by productivity, a reduct **free of the group** is progress by termination, and **another call** is progress by computation, its match taken apart. So of the calls it unfolds, the force keeps the last whose group the neutral form it ends on still names, and that form where it names none: what is discarded is the unfolding of the call kept, which is its body stuck at the call's arguments, and which a reader would read again on every path that reaches it where it reads the call once, by its group.
///
/// Testing the head alone would conflate *neutral because stuck* with *neutral because that is the answer*: `go(0, acc)` reduces correctly to `acc`, and throwing that bare `Var` away would make the base case of any lemma about an accumulator unprovable in decided form. Testing occurrence alone would conflate *restuck* with *productive* and discard `cons(x, go(k, …))`. Each half is load-bearing over the fixed prelude, where thousands of decisions reach each arm.
///
/// **Every group is asked alike**, the forced term's own and each one the chain reaches. Asking only whether the forced term's own comes back hands back the call the chain began with, whatever arms it took on the way: `rank(next(r), next(s))` is `rank(r, s)`, and handed back it would convert with nothing it computes to. The call kept is the first a force of it would unfold, so the rule is idempotent — `force(force(t)) = force(t)` — and what it decides is completeness, not whether the reducer stops; the budget spent per iteration already does that. The certifier's `force` keeps the same, and so does the closed machine, by a guard a call.
///
/// A call of a definition the main loop kept (`kept_call`) is its own forced form, neutral as the stuck `match` it unfolds to is: a folded call, as `documentation/design/soundness/conversion-recurrence.md` states one.
fn force_rec(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own forced form, asked of no table ([`weak_head_value`]).
    if weak_head_value(&term) {
        return Ok(term);
    }

    // A closed term takes the machine at the eliminator's demand; the recursive strategy ([`force`]) is for everything the gate declines.
    //
    // The forced value is remembered apart from the reducts ([`Context::remember_forced`]) unless it is a folded recursive spelling. Plain reduction leaves a recursive call folded where forcing unfolds it, so a plain probe served a forced value would answer by whether a forced demand had run first. Without this store the elaborator would re-run the machine for every position that demands the same closed value — checking, conversion and re-validation each paying a `Str` literal's full scan while the certifier replays its memo.
    if accelerable(&term) && !context.of_the_scope(&term) {
        // A forced value answers first. A reduct that is no folded spelling is its own forced form and answers too; one that is has nothing to serve, and the machine runs.
        if let Some(cached) = context.cached_forced(&term).or_else(|| {
            context
                .cached_reduced(&term)
                .filter(|cached| Reducer::called_member(context, cached).is_none())
        }) {
            return Ok(cached);
        }
        let entry = term.clone();
        let result = reduce_closed(context, term, Demand::Forced)?;
        if Reducer::called_member(context, &result).is_none() {
            context.remember_forced(entry, &result);
        }

        return Ok(result);
    }

    // The same demand of the term as its solutions spell it ([`solved_spelling`]), which the gate above takes.
    if let Some(solved) = solved_spelling(context, &term) {
        return force_rec(context, solved);
    }

    force(context, term)
}

/// Reduce to WHNF and then force a recursive call at its head: used wherever an eliminator (`match`/application/projection) demands a value.
pub fn reduce_forced(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    let reduced = reduce(context, term)?;
    force_rec(context, reduced)
}

/// [`reduce_forced`] with what the calls at the head of `term` are handed substituted as it was written, whether or not `term` is closed. The machine a closed term takes evaluates an argument before it binds it ([`reduce_closed`]), so of `Same(sum(a, b), c)` it answers a proposition of two values, and a display that keeps a call for its reader ([`normalize_for`]) has none left to keep.
///
/// The answer is filed in no table: a closed term has one remembered reduct, the machine's.
pub fn reduce_by_name(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    let term = solved_spelling(context, &term).unwrap_or(term);
    if weak_head_value(&term) || !accelerable(&term) || context.of_the_scope(&term) {
        return reduce_forced(context, term);
    }
    context.enter_level()?;
    let reduct = recurse(|| weak_head(context, term));
    context.leave_level();

    force(context, reduct?)
}

/// The *cheap* refinement key: `term` as the certifier is handed it ([`Context::certifier_spelling`]), its metavariable solutions materialized, each local definition it names read by value and each variable an arm in force refined read as its value, with every argument, level and sort otherwise left as written.
///
/// Nothing is reduced to record a guard or to ask its key: reducing each argument would make *recording* a refinement cost whatever its operands cost to evaluate, so a guard over an expensive operand would pay for the very computation it was written to avoid, when the arm is entered and before any probe happens; `10 <= Bytes/length(built)` would force `built` to register a fact about it. An occurrence spelled otherwise than the guard was is met where the certifier meets it, at the stuck form reduction leaves it as, against the entry's reduced spelling ([`refined_reduct`]).
///
/// Zonking stays eager because it is cheap by construction: the walk returns at a cached `has_metavar` bit.
///
/// **The levels are kept, and a key is found past them.** Every polymorphic occurrence mints fresh universe metavariables (`UniverseSolver::instantiate`) and this walk materializes *term* metas only, so two occurrences of one scrutinee are two spellings apart in their levels, and a table that found a key only as it is spelled would split them: the prelude would stop elaborating at `/std/List.crs`'s `match i < len(a)`, whose `true` arm supplies `/sys/List/get`'s implicit `ok` by exactly this refinement. So a frame finds its entries by a key's hash up to its levels and sorts (`Equations`), and asks of each candidate what its reader needs: a hit holds the two spellings at one instance (`Context::scrutinee_reduct`), a registration asks whether they are one now ([`at_one_instance`](crate::at_one_instance)), and a key a frame set aside whether they could be (`Context::is_key_set_aside`). None holds two spellings one for being one up to their levels: `Type u` embeds a level in a term, so two instances of one applied definition can reduce to different values, which is why `curios-cert`'s key keeps its universes (`Scope::refine`, with `recheck::universes_tests::a_case_equation_does_not_refine_an_occurrence_at_another_universe_instance` as the fixture).
///
/// The asymmetry with the certifier is *when*, not what. The rule is not in dispute — identify only terms already definitionally equal — and the certifier states it exactly because it judges a module whose levels are settled. This key is computed while they are still being solved: an arm records it on entry and it is then probed for as long as the arm stands, with metavariables solved in between. So "concrete levels kept apart, open ones held together" cannot be a property of a key at all; it is a property of a *comparison*, and the only step that happens after solving is the read. `Context::scrutinee_reduct` makes it there, by committing a hit's two spellings to one instance and declining the hit where they cannot be: the two then close together or the declaration is refused where its levels close, and a term the elaborator refined is one the certifier's key answers.
///
/// **By value, at a registration and at a probe alike.** The certifier reads a guard and a question with a `let`'s value for its name and a case's solution for its variable, so two names of one scrutinee are one key, and of two equations over it the inner answers whichever name each was written under. An equation an arm restates is keyed again there ([`Context::restate_equations`]).
pub fn key_spelling(context: &Context, term: &Term) -> Term {
    context.certifier_spelled(term)
}

/// `term` as the arm in view writes it: its metavariable solutions materialized and each variable an arm in force refined read as its value, a local definition kept under its name. What a goal is read in, and a guard's facts, which are stated over the names a proof is written with.
pub fn arm_spelling(context: &Context, term: &Term) -> Term {
    context.spelled_as_refined(&zonk_solved_term_metas(context, term))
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

/// What `instance`, the instance a match states that it eliminates ([`Cases::stated`](curios_core::Cases::stated)), says of `tag`'s payload: the payload its indices state, where it is an instance of a proposition whose indices pin every component. Nothing is read but the match: no binder is looked up, so what a match says moves with a substitution into it and with nothing else, as the certifier's reading does.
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
    if !result_sort.is_prop() {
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

/// What a match with one arm and no catch-all ([`Cases::sole_arm`](curios_core::Cases::sole_arm)) binds, its scrutinee not reduced: `None` where the rule does not speak and the scrutinee is reduced as for any other match, the payload where the match fires, and no payload where it stands.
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

/// What an equation in force says of `term` by a spelling it was recorded under, `term` as it stands: the lookup both probe points make, recorded for a settlement under way. The certifier's `refined_written`, asked at the certifier's two points: before a term is taken apart, and at each form reduction stops at.
///
/// **A form is asked about again where reduction stops at it**, since a step can end on a key it did not begin on, and a step that stops is not taken round the loop to the first point. `Le(s + l, len b)` instantiated at a call is `NatLe(0 + n, len b)`, whose sum folds to `n` only inside `reduce_intrinsic`, and every window bound in the language has that shape.
///
/// **The keys alone.** A guard is recorded with nothing of it reduced ([`key_spelling`]), so `10 <= Bytes/length(b)` registers `10 <= /sys/Bytes/length(b)`, and a term in that spelling is answered here for one hash. Where a form is another spelling of the guard — its `/sys` global unfolded to an intrinsic, a sum cancelled — nothing here reduces a key to find out: it is met where reduction stops, against each entry's reduced spelling ([`refined_reduct`]), as the certifier meets it.
///
/// **A key a frame set aside registers stands as it is spelled**, its value being out of view, as a `Var` key already stands: a spelling committed where the guard is set aside (`solve_at_birth`'s) stays a term the guard can fire on where it stands, the registered form and never the unfolded body. What stands is the probe as spelled and never the key, which is spelled at instances of its own.
fn refined_written(context: &mut Context, term: &Term) -> RefinedWritten {
    if !context.has_scrutinee_refinements() {
        return RefinedWritten::Silent;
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
            return RefinedWritten::Answer(value);
        }
        // An operator is worked out there: what it comes to may be read where its spelling is not, as `k + 1` is a successor.
        if !matches!(head, KeyHead::SlotCall(_) | KeyHead::Match) && context.is_key_set_aside(&key)
        {
            return RefinedWritten::SetAside;
        }
    }

    RefinedWritten::Silent
}

/// The span a refinement probe at a stuck reduct opens.
pub const REDUCE_REFINED_REDUCT: &str = "reduce::refined_reduct";

/// The refinement probe at a stuck reduct: an entry's *reduced* spelling, where the written one missed.
///
/// **The certifier's `refined_reduct`, so that the two checkers look in the same places.** Every other lookup here asks a key as it was written, so without this a stuck form reduction reached *through* the guard's definition would never meet it: under `match small(k) | true => …`, with `small(n) = n < 10`, the arm's hypothesis `Holds(k < 10)` is the guard itself one definition down, the certifier answers it `true`, and the elaborator would refuse it. A field checked before its struct's parameter is inferred meets the same miss later, parked already unfolded to `?k < 10` and retried as `k < 10`.
///
/// So each entry is compared at the form reduction itself gives it — weak-head, operands canonical where it is a tagged comparison, solved metavariables materialized — exactly as the certifier settles and compares, a spelling found by its hash up to its universes and held at the probe's instance where it is the form ([`hold_at_one_instance`]). What else conversion holds equal to a reduct is the shared rule's to ask ([`answered`]), so no spelling but the probe's own is compared with a reduct here. The entries are asked in one order, newest first, each settled where its turn comes, until one answers or none is left ([`put_to_spellings`]): a settlement is the one cost here, paid for an entry where a probe first reaches it, and which entries an earlier probe settled moves no answer.
///
/// **What decides whether to settle at all is the certifier's filter**: an entry is a candidate only if the probe reads no local but its key's and those the entries in view bring in among them, as conversion reads it (`curios_rules::could_answer`). Without it, every stuck form under a binder some other judgment opened would settle some key in any arm. And the probe must be the scope's itself, as the certifier's must ([`Context::of_the_scope`]): any other term has nothing an arm's equation could be about that reduction would not already have decided.
///
/// **A local inside a metavariable's spine is none the probe bears, solved or not.** The spine names every local in scope where the metavariable was born, so the filter would admit a form that names a local only there for every entry over those locals, and each would be settled for a form the certifier never probes: the metavariable is the unifier's to solve and no reduct of any key, and a form holding it, as `Option(?A)` is compared while a catch-all's `Option/none()` waits for its type argument, is one the certifier is handed only with the solution in its place. So the form is read as the certifier is handed it, its solved metavariables spelled as their solutions — a filled recursive slot as its member's name — and is probed only where it names a local outside an unsolved one's occurrence (`locals_outside_spines`); where a solution lands, its spelling is reduced again, and probed. A form whose locals all stand in the spines of solved ones names none so read, whether or not a metavariable is left in it: `Le(?T)`, which an operator's witness is resolved at, is `Le(Nat)` once its operands have solved `?T`, and is reduced again at every operator under every arm around it.
///
/// **No reduced spelling is asked in a view without the loops' equations** ([`Context::withholds_loops`]), as the certifier asks none: those a scan reads were settled with them in view.
///
/// **A settlement that records what it asks records the form** whichever entries are in view (`Frames::begin_probes`): one height up the equation that height adds may be in view where none was, and the form is one the reduction asks it of there. A form whose locals stand only in a metavariable's spine is recorded as asked about, where reduction stopped at it ([`refined_written`]), and put to no reduced spelling at any height.
fn refined_reduct(context: &mut Context, value: &Term) -> Result<Option<Term>, ReduceError> {
    if !context.has_scrutinee_refinements()
        || context.withholds_loops()
        || !context.of_the_scope(value)
    {
        return Ok(None);
    }
    let recording = context.records_probes();
    if !recording && !context.shows_an_equation() {
        return Ok(None);
    }
    profile!(REDUCE_REFINED_REDUCT);

    let probe = reduct_spelling(context, value)?;
    if locals_outside_spines(&probe).is_empty() && !context.names_a_loop_in_view(&probe) {
        return Ok(None);
    }
    // The binders the form names that are proofs, which the filter in front of every entry passes over.
    let proofs = proofs_named(context, &probe)?;
    let in_view = entries_in_view(context);
    let admitted = admitted(context, &probe, &proofs, &in_view)?;
    let scan = put_to_spellings(context, &probe, &in_view, &admitted);
    if recording {
        // The entries the scan read: the admitted ones up to where it ended, each settled as its turn came. One past them it never read, though an earlier scan settled it, and one height up, with what it read standing, it reaches the answer it reached before it.
        let read = admitted[..scan.read]
            .iter()
            .map(|at| &in_view[*at])
            .filter(|entry| context.settled_key(&entry.name).is_some())
            .map(|entry| entry.name.clone())
            .collect();
        context.record_stuck(Stuck { probe, read });
    }

    scan.answer
}

/// What a scan over the entries in view came to.
struct Scan {
    /// The value the first entry whose spelling is the form's gives it, `None` where none is, or the refusal the scan ended at.
    answer: Result<Option<Term>, ReduceError>,
    /// How many of the admitted entries it read, the one it ended at among them.
    read: usize,
}

/// An entry in view as a probe's scan reads it.
struct InView {
    /// The entry, as the frames name it.
    name: EntryName,
    /// The key it is held under, which its reduced spelling is settled from.
    key: Term,
    /// The value its arm assumes.
    value: Term,
}

/// The entries in view in the order a probe's scan reads them, the certifier's: the innermost frame's first and, within a frame, the newest equation's first, the spellings of one equation as they were registered. Read newest first, the equation a height adds, whose own spelling [`kept_spelling`] may settle, has had its turn wherever the filter admits it.
fn entries_in_view(context: &Context) -> Vec<InView> {
    context
        .visible_scrutinee_entries()
        .map(|(name, entry)| InView {
            name,
            key: entry.key.clone(),
            value: entry.value.clone(),
        })
        .collect()
}

/// The span a scan over the entries in view opens, once a probe.
pub const REDUCE_SCAN: &str = "reduce::scan";

/// The scan [`refined_reduct`] puts the stuck form `probe` to, `in_view` being the entries in view ([`entries_in_view`]) and `admitted` the places among them of those the filter admitted for it: each in turn, newest first, which is the certifier's order, its spelling settled where its turn comes, until one answers or none is left. A settled spelling is compared with the form's by their cached hashes up to their universes, and where the two are one spelling the levels are joined; else the rule both reducers share is asked.
///
/// **In one order, whatever was asked before.** A spelling an earlier probe settled is asked where its entry stands among the admitted ones and no sooner, so which are settled decides nothing: while the solver stands as it does, a form put to the same entries in the same view has the same answer, the newest entry's that gives one.
///
/// **Each entry is read once.** A settlement settles no other entry's spelling at the height in view but the newest equation's own, which has had its turn wherever the filter admits it. A comparison that declines is to leave what a spelling rests on as it was ([`hold_at_one_instance`]), and none is known to move it within a scan; an entry's spelling is read where its turn comes all the same, a lookup, so one that did not stand would be settled there and not passed over.
///
/// **Its span is opened once a probe**, so its calls beside [`REDUCE_REFINED_REDUCT`]'s tell a scan that passes over the entries again.
fn put_to_spellings(
    context: &mut Context,
    probe: &Term,
    in_view: &[InView],
    admitted: &[usize],
) -> Scan {
    if in_view.is_empty() {
        return Scan {
            answer: Ok(None),
            read: 0,
        };
    }
    profile!(REDUCE_SCAN);
    for (at, entry) in admitted.iter().map(|at| &in_view[*at]).enumerate() {
        match asked_in_turn(context, probe, entry) {
            Ok(None) => {}
            // Returned with no note of the open spellings before it. Where this entry's spelling stands as it did one height down, it answered the form while each entry before it was settled, so none of those comes to be the form by its reduced spelling, whatever a solution fills; where it is spelled through one of them, what it answers is asked again once a solution lands.
            answer => {
                return Scan {
                    answer,
                    read: at + 1,
                };
            }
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
    Scan {
        answer: Ok(None),
        read: admitted.len(),
    }
}

/// What `entry` answers the stuck form `probe` with, its spelling settled first where no probe has asked for it at the height in view: its value where the spelling is the form's, found by their hashes up to their universes and held at the probe's instance, or where the shared rule says so, and `None` where it is another's or settling it refused.
fn asked_in_turn(
    context: &mut Context,
    probe: &Term,
    entry: &InView,
) -> Result<Option<Term>, ReduceError> {
    if context.settled_key(&entry.name).is_none() {
        settle(context, &entry.name, &entry.key)?;
    }
    let Some(Some(settled)) = context.settled_key(&entry.name) else {
        return Ok(None);
    };
    let answers = settled.reduct.hash_up_to_universes() == probe.hash_up_to_universes()
        && hold_at_one_instance(context, probe, &settled.reduct)?
        || answered(context, probe, entry, &settled, true)?;

    Ok(answers.then(|| entry.value.clone()))
}

/// Whether the stuck reduct `probe` is the scrutinee of `entry`, an admitted entry settled as `settled`: the shared rule's answer (`curios_rules::answers`), and where the rule asks conversion, the elaborator's own, of the two and of their types ([`asked_scrutinee`]) — unless reduction is plain, which asks nothing, or the form is a call asked about where it is stuck (`curios_rules::sticks_further_on`). The certifier takes the same steps, in the same order, of the same entries.
///
/// The levels a question joins are `kept` where the answer is taken, and left where the question is only whether the entry may answer ([`answers_a_probe`]).
fn answered(
    context: &mut Context,
    probe: &Term,
    entry: &InView,
    settled: &Settled,
    kept: bool,
) -> Result<bool, ReduceError> {
    match answers(probe, &settled.reduct) {
        Answered::Key => Ok(true),
        Answered::Silent => Ok(false),
        Answered::Asked
            if context.plain() || sticks_further_on(context, probe, &settled.reduct) =>
        {
            Ok(false)
        }
        Answered::Asked => asked_scrutinee(context, entry, probe, &settled.reduct, kept),
    }
}

/// Whether an arm on `key` answers `term`: whether `term` is `key` to the rule a stuck form is answered by (`curios_rules::answers`), the elaborator's conversion asked where the rule asks it, by plain reduction and with nothing committed. Both are read as reduction leaves a stuck form. What the procedure that proves a bound asks before it opens a case split, since a split inside an arm on its own guard has a case no value reaches.
pub fn answers_guard(context: &mut Context, term: &Term, key: &Term) -> Result<bool, ReduceError> {
    if matches!(answers(term, key), Answered::Asked) {
        context.note_question();
    }

    context.plainly(|context| held_by_form(context, term, key, false))
}

/// Whether `term` is `key`, two forms as reduction leaves them of which nobody has said that they are of one type: the shared rule's answer (`curios_rules::answers`), and where it has conversion asked, a yes of the elaborator's to the two and to their types ([`formed_type`]), each once its open levels are joined, the joins `kept` where they are asked to be ([`one_once_joined`]). The certifier's function of the same name is this one.
///
/// A type a metavariable still stands in is told apart from none: the certifier, handed the finished terms, holds the two to it.
///
/// **An answer of no keeps no join.** The two are joined before their types are asked, so a yes to the two that their types deny is withdrawn with the levels it joined: left standing, they would hold a call to the levels of an equation that answers nothing of it.
fn held_by_form(
    context: &mut Context,
    term: &Term,
    key: &Term,
    kept: bool,
) -> Result<bool, ReduceError> {
    match answers(term, key) {
        Answered::Key => return Ok(true),
        Answered::Silent => return Ok(false),
        Answered::Asked => {}
    }
    context.kept_where(
        |context| held_at_their_types(context, term, key, kept),
        |held| *held,
    )
}

/// Whether conversion holds `term` and `key` one, and their types with them, what it joined on the way to a no still standing.
fn held_at_their_types(
    context: &mut Context,
    term: &Term,
    key: &Term,
    kept: bool,
) -> Result<bool, ReduceError> {
    let one = |context: &mut Context, this: &Term, that: &Term| {
        Ok::<_, ReduceError>(
            one_once_joined(context, this, that, kept)
                .probed()?
                .unwrap_or(false),
        )
    };
    // The types last, since most questions are answered no.
    if !one(context, term, key)? {
        return Ok(false);
    }
    let (Some(this), Some(that)) = (formed_type(context, term)?, formed_type(context, key)?) else {
        return Ok(false);
    };
    if context.any_unsolved([&this, &that]) {
        return Ok(true);
    }

    one(context, &this, &that)
}

/// The type `term`, as reduction leaves it, states by its form, as the certifier's function of the same name reads it. `None` for a function and a tuple, whose types are their parts' to state.
fn formed_type(context: &mut Context, term: &Term) -> Result<Option<Term>, ReduceError> {
    Ok(match &**term {
        former if former.is_type_former() || matches!(former, Subterm::Sort(_)) => {
            Some(Term::type_ground())
        }
        Subterm::Intrinsic(intrinsic) => match intrinsic.signature().produced {
            Produced::Fixed(produced) => Some(produced),
            Produced::Sort => None,
        },
        Subterm::Struct(Struct {
            name,
            universes,
            params,
            ..
        }) => Some(Term::struct_type_at(
            *name,
            universes.clone(),
            params.clone(),
        )),
        _ => looked_up(context, &Binders::default(), term)
            .probed()?
            .flatten(),
    })
}

/// Whether the equation of the arm on the guard `name` names, in view, is put to `term` at all: whether `term`, as reduction leaves it, could be what that equation answers ([`admitted`]). The filter both checkers keep in front of every equation, asked by the procedure that proves a bound before it writes a proof only that equation makes check.
pub fn may_answer(
    context: &mut Context,
    name: &EntryName,
    term: &Term,
) -> Result<bool, ReduceError> {
    let in_view = entries_in_view(context);
    let guard = in_view
        .iter()
        .find(|entry| entry.name == *name)
        .expect("a guard being read is in view");
    let asked = [Filtered::new(
        context,
        &guard.name,
        &guard.key,
        &guard.value,
    )];
    let in_view = filtered_in_view(context, &in_view);
    let proofs = proofs_named(context, term)?;

    Ok(!admitted_among(context, term, &proofs, &asked, &in_view)?.is_empty())
}

/// The entries in view `probe` could be the term of (`curios_rules::could_answer`), by their places in `in_view`, each asked once a probe by plain reduction: an entry's key and the probe both read as the certifier spells them ([`Context::certifier_spelling`]), as the certifier's own filter reads its own. A solved metavariable stands over a spine of every local in scope where it was born — a guard written through a concept holds its witness as one — so left standing it reads as naming them all, and the filter would pass what the certifier's does not. A local definition left named reads the other way, on either side: under `let n = m + 0`, a guard over `n` names no `m`, and a form over `m` would be put to no equation, and a form over `n` names no `m` where the guard is read over it, where the certifier, which holds both by value, answers each.
fn admitted(
    context: &mut Context,
    probe: &Term,
    proofs: &[Free],
    in_view: &[InView],
) -> Result<Vec<usize>, ReduceError> {
    if !context.shows_an_equation() {
        return Ok(Vec::new());
    }
    let in_view = filtered_in_view(context, in_view);

    admitted_among(context, probe, proofs, &in_view, &in_view)
}

/// An entry as the filter reads it: which equation it spells, two entries of one equation being one, and its key and its value as the certifier spells them.
struct Filtered {
    equation: [usize; 2],
    key: Term,
    value: Term,
}

impl Filtered {
    fn new(context: &Context, name: &EntryName, key: &Term, value: &Term) -> Self {
        Self {
            equation: [name.depth(), name.equation()],
            key: context.certifier_spelled(key),
            value: context.certifier_spelled(value),
        }
    }

    fn read(&self) -> EquationInView<'_> {
        EquationInView {
            equation: self.equation,
            key: &self.key,
            value: &self.value,
        }
    }
}

/// The entries `in_view` as the filter reads them, in their order.
fn filtered_in_view(context: &Context, in_view: &[InView]) -> Vec<Filtered> {
    in_view
        .iter()
        .map(|entry| Filtered::new(context, &entry.name, &entry.key, &entry.value))
        .collect()
}

/// [`admitted`] among the entries `asked` alone, by their places there, read in the view [`admitted`] reads every entry in: every equation withheld, and each variable an arm in view refines as it refines it.
fn admitted_among(
    context: &mut Context,
    probe: &Term,
    proofs: &[Free],
    asked: &[Filtered],
    in_view: &[Filtered],
) -> Result<Vec<usize>, ReduceError> {
    if !context.shows_an_equation() {
        return Ok(Vec::new());
    }
    let withheld = filtered_withheld_alone(context);
    let [asked, in_view, withheld] = [asked, in_view, &withheld]
        .map(|entries| entries.iter().map(Filtered::read).collect::<Vec<_>>());
    let candidate = context.certifier_spelled(probe);
    // Read with every equation withheld and asking nothing, as the certifier reads it: a part the filter reduces is a reduction no probe interrupts, so probes do not nest as deep as the form goes.
    context.with_every_equation_withheld(|context| {
        context.plainly(|context| {
            could_answer(context, &asked, &in_view, &withheld, &candidate, proofs)
        })
    })
}

/// The equation the view in force withholds alone (`Context::withheld_alone`), as the filter reads its entries.
fn filtered_withheld_alone(context: &Context) -> Vec<Filtered> {
    context
        .withheld_alone()
        .into_iter()
        .map(|(equation, entry)| Filtered {
            equation,
            key: context.certifier_spelled(&entry.key),
            value: context.certifier_spelled(&entry.value),
        })
        .collect()
}

/// The binders `probe` names that are themselves proofs: assumed at a proposition, so conversion reads them nowhere, and a stuck form naming one a scrutinee does not may still be that scrutinee's term. The certifier's `proofs_named`, by the elaborator's own classifier: the filter this answers for passes them over (`curios_rules::could_answer`).
///
/// Each binder is asked by plain reduction until a sort is read of its type, and that answer is remembered until an arm opens or closes, which may say otherwise of the type. It is counted not a proof while it is being asked: the entry that says so stands for the asking alone and is taken back however the question ends, so one the budget ends leaves no answer behind. One no sort is read of is not known to be a proof here and is asked again, since an arm's equation that decides the sort may be withheld where this is asked and in force where it is next. So is one whose type holds an unsolved metavariable, or is of a sort whose quality is unsolved, since a solution may make it a proof; and an answer a solution gave goes with a rollback of it (`Caches::invalidate_for_rollback`).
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
                    .plainly(|context| sort_of(context, &type_))
                    .probed_refusal();
                context.forget_proof(name);
                let Some(sort) = asked?.flatten() else {
                    continue;
                };
                let proof = is_prop_to(&sort, context, SortReader::IsProp);
                if !matches!(sort.quality, Quality::Meta(_)) {
                    context.remember_proof(*name, proof);
                }
                proof
            }
        };
        if proof {
            proofs.push(*name);
        }
    }
    Ok(proofs)
}

/// Whether `term` is the scrutinee of `entry`, whose reduced spelling is `key`, as reduction asks conversion of two stuck forms: compared in the view the spelling was settled in ([`Context::settling`]), since under its own equation the key reduces to the case value.
///
/// **The two are put to conversion whole**, as the certifier compares them, and once their open levels are joined ([`one_once_joined`]). The join is `kept` where the answer is taken, as a key's hit commits its two ([`hold_at_one_instance`]), so the certifier compares them at the levels they close at; and left where the question is only whether the entry may answer ([`answers_a_probe`]).
///
/// **Each question holds a yes to the types of the two** ([`held_by_form`]), as the certifier's does.
///
/// **The key is read as it was settled where that is what reducing it gives** ([`reads_as_settled`]): filed as its own reduct in the question's view, as the certifier files it.
///
/// **Answered no with an equation of a loop in view, it is asked again with those withheld** ([`Context::settling_without_loops`]), of the scrutinee as it was recorded and for the certifier's reason: plain reduction meets an equation by its spelling alone, so one of two spellings of a call an arm knows is its value there and the other the call still.
fn asked_scrutinee(
    context: &mut Context,
    entry: &InView,
    term: &Term,
    key: &Term,
    kept: bool,
) -> Result<bool, ReduceError> {
    profile!("reduce::asked_scrutinee");
    context.note_question();
    let height = context.scrutinee_height();
    // Filed as its own reduct, a spelling a solution could move would answer past that solution, in a table kept across one.
    let moves = context.settled_key_moves(&entry.name);
    context.plainly(|context| {
        let (held, of_a_loop) = context.settling(&entry.name, height, |context| {
            if !moves
                && reads_as_settled(
                    key,
                    context
                        .visible_scrutinee_entries()
                        .map(|(_, entry)| &entry.value),
                )
            {
                context.reduce(key.clone(), key);
            }

            let held = held_by_form(context, term, key, kept)?;
            Ok((held, context.speaks_of_a_loop()))
        })?;
        if held || !of_a_loop {
            return Ok(held);
        }

        context.settling_without_loops(&entry.name, height, |context| {
            let term = reduce(context, term.clone())?;
            let key = reduce(context, entry.key.clone())?;

            held_by_form(context, &term, &key, kept)
        })
    })
}

/// Settle the reduced spelling of `entry` at the height in view ([`Context::scrutinee_height`]), brought to [`reduct_spelling`]'s form. Its own spelling, up to its own bound ([`Context::own_bound`]), is its key reduced with its frame's equations from its own on, and every frame inside it, withheld; past it, its spelling again is its own reduced on with its equation alone withheld ([`Context::settling`]), its own settled first where no probe has asked for it.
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
fn settle(context: &mut Context, entry: &EntryName, key: &Term) -> Result<(), ReduceError> {
    let own = context.own_bound(entry);
    let height = context.scrutinee_height();
    let left = context.remaining_budget();
    let settled = match height <= own {
        true => settle_at(context, entry, key, own),
        false => settle_again(context, entry, key, height),
    };
    // What ran out before this settlement began ran out on something else.
    if left > 0 && settled.as_ref().is_err_and(ReduceError::is_exhausted) {
        context.note_spent_on(entry);
    }

    settled
}

/// [`settle`] past the entry's own height: kept from the spelling one height down where the height moves nothing of it ([`kept_spelling`]), and otherwise its own spelling reduced on in the view of `height`, its own settled first where no probe has asked for it.
fn settle_again(
    context: &mut Context,
    entry: &EntryName,
    key: &Term,
    height: Height,
) -> Result<(), ReduceError> {
    recurse(|| {
        // What the test for keeping asks is no step of a settlement it is paid for inside, so it is recorded apart, as a settlement again records its own.
        context.begin_probes();
        let kept = kept_spelling(context, entry, height);
        context.end_probes();
        if let Some(kept) = kept? {
            context.record_settled_key_again(entry.clone(), height, kept);
            return Ok(());
        }
        let own = context.own_bound(entry);
        if context.settled_own_key(entry).is_none() {
            settle_at(context, entry, key, own)?;
        }
        match context.settled_own_key(entry) {
            Some(Some(spelled)) => settle_at(context, entry, &spelled.reduct, height),
            _ => {
                // Its own spelling refused, so there is nothing to reduce on from, and its spelling again refuses with it.
                let footing = context.footing(false, None, key.has_universe_meta(), false);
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
/// **One height up, a settlement again is the same reduction where the equation the height adds answers none of the forms it asks and every entry it reads stands as it did**: the spelling at `height` is the entry's own spelling reduced on with every equation shown at `height` but its own in view, each read one equation short, and the one a height down is the same reduction without the equation `height` adds, each read a further equation short. A height that adds anything beside one equation — a frame shown whole that refines a variable besides — is settled, and so is the first height past the entry's own.
fn kept_spelling(
    context: &mut Context,
    entry: &EntryName,
    height: Height,
) -> Result<Option<SpelledAgain>, ReduceError> {
    let below = context.height_below(height);
    if below <= context.own_bound(entry) {
        return Ok(None);
    }
    let Some(added) = context.added_alone(height) else {
        return Ok(None);
    };
    // The first equation of a loop in view: one height down a form that names a loop was put to no equation, so none was recorded.
    if added.iter().any(|(_, entry)| entry.of_a_loop)
        && !context.settling(entry, below, |context| context.speaks_of_a_loop())
    {
        return Ok(None);
    }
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

/// Whether the entries `added`, each by its name beside what it holds, may answer one of `probes` in the view in force, as the reduction that recorded them would have met them there: by a key, a form asked about as it stands, found by its hash up to its universes; or where the filter admits a stuck form for one, by its own reduced spelling being the form up to its universes, or by what [`answered`] says of the two, a question it puts to conversion keeping no join, settling that spelling where no probe has.
///
/// **A may, and never a hit.** A yes settles the spelling again, which a no would have kept, so it asks the first of the three questions a reader asks of two spellings, whether they could be one, by their hashes, and a collision costs one settlement.
fn answers_a_probe(
    context: &mut Context,
    added: &[(EntryName, ScrutineeEntry)],
    probes: &Probes,
) -> Result<bool, ReduceError> {
    for asked in probes.asked() {
        let spelling = key_spelling(context, asked).hash_up_to_universes();
        if added
            .iter()
            .any(|(_, entry)| entry.key.hash_up_to_universes() == spelling)
        {
            return Ok(true);
        }
    }

    let asked = added
        .iter()
        .map(|(name, entry)| Filtered::new(context, name, &entry.key, &entry.value))
        .collect::<Vec<_>>();
    // The entries in view as the filter reads them, each spelled anew in the view this is asked in, so read only where the equation added does not tell by itself: each spelling above an arm is asked this at every arm.
    let mut in_view = None::<Vec<Filtered>>;
    if !asked
        .iter()
        .all(|entry| leaves_the_filter(&*context, &entry.value))
    {
        let in_view = &*in_view.insert(filtered_in_view(context, &entries_in_view(context)));
        for entry in &asked {
            let others = in_view
                .iter()
                .filter(|other| other.equation != entry.equation)
                .map(|other| &other.key);
            let forms = probes.stopped().iter().map(|stuck| &stuck.probe);
            if widens_the_filter(&entry.value, others.chain(forms)) {
                return Ok(true);
            }
        }

        // The step up turns off the forms the filter admits by what the equations bring in: every equation before the one it adds could be an arm's own, and that one could not.
        if !probes.stopped().is_empty() {
            let withheld = filtered_withheld_alone(context);
            let recorded = [in_view, &withheld, &asked]
                .into_iter()
                .flatten()
                .map(Filtered::read)
                .collect::<Vec<_>>();
            let first = first_not_an_arms_own(&*context, &recorded);
            if first.is_some_and(|first| asked.iter().any(|entry| entry.equation == first)) {
                return Ok(true);
            }
        }
    }

    for stuck in probes.stopped() {
        let proofs = proofs_named(context, &stuck.probe)?;
        let candidate = context.certifier_spelled(&stuck.probe);
        let read = asked.iter().map(Filtered::read).collect::<Vec<_>>();
        let admitted = match told_by_their_keys(&*context, &read, &candidate, &proofs) {
            Some(admitted) => admitted,
            None => {
                let in_view = in_view
                    .get_or_insert_with(|| filtered_in_view(context, &entries_in_view(context)));
                admitted_among(context, &stuck.probe, &proofs, &asked, in_view)?
            }
        };
        for (name, entry) in admitted.iter().map(|at| &added[*at]) {
            if context.settled_key(name).is_none() {
                settle(context, name, &entry.key)?;
            }
            let Some(Some(settled)) = context.settled_key(name) else {
                continue;
            };
            if settled.reduct.hash_up_to_universes() == stuck.probe.hash_up_to_universes() {
                return Ok(true);
            }
            // A question asked here joins nothing: the settlement a yes pays for asks it again.
            let entry = InView {
                name: name.clone(),
                key: entry.key.clone(),
                value: entry.value.clone(),
            };
            if answered(context, &stuck.probe, &entry, &settled, false)? {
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
        key = &start.spelled(&Rc::new(Spelling::core_text(&context.syntax()))),
        frame = entry.depth(),
        height = &format_args!("{height:?}")
    );
    let declined = context.declined();
    let questions = context.questions();
    // Recorded for a spelling again, and recorded apart for an own spelling, so what its key reduced through is no spelling's again it was settled inside.
    context.begin_probes();
    let settled = context.settling(entry, height, |context| {
        reduce(context, start.clone())
            .and_then(|reduct| reduct_spelling(context, &reduct))
            .probed()
    });
    let probes = Rc::new(context.end_probes());
    // A run out records nothing: that the key has no spelling is what was not found out, and a question on a small allowance may run out where the declaration goes on, which asks again.
    let reduct = settled?;

    // What a solution still to land could change: a key reducing through a metavariable, or stuck on one.
    let unsolved = !zonk_solved_term_metas(context, start).metavars().is_empty();
    // And what either solver could: a question declined for a commit while the key was reduced.
    let levels = (context.declined() != declined).then(|| context.universe_state());
    // And what a withdrawal of level constraints could: an answer conversion gave while the key was reduced.
    let asked = context.questions() != questions;
    // A spelling again is read beside the own spelling it was reduced on from, which a settlement anew of that one replaces.
    let again = (height > context.own_bound(entry)).then(|| start.clone());

    let unsolved = unsolved
        || reduct
            .as_ref()
            .is_some_and(|spelled| !spelled.metavars().is_empty());
    // And what a rewrite of levels could: a universe metavariable the key or its spelling holds.
    let universes = start.has_universe_meta()
        || reduct
            .as_ref()
            .is_some_and(|spelled| spelled.has_universe_meta());
    let footing = context.footing(unsolved, levels, universes, asked);
    let settled = reduct.map(|reduct| Settled { reduct });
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

    Ok(())
}

/// The spelling a reduct is compared in: its operands in weak-head normal form where it is a tagged comparison ([`canonical_operands`]), so that two sides differ by no fold this probe exists to see through, and its solved metavariables materialized. Its levels and sorts as written: a hit holds it at the instance of the form it is compared with.
fn reduct_spelling(context: &mut Context, term: &Term) -> Result<Term, ReduceError> {
    let spelled = canonical_operands(context, term)?;

    // Spelled as a key is ([`key_spelling`]): reduction reads a local definition or a refinement only where it meets one at a head.
    Ok(key_spelling(context, &spelled))
}

/// Reduce `term` until its head constructor is stable.
///
/// A recursive member's call is such a form and stays folded, even where it computes a former, so this is asked of a term, and a type whose shape is read is asked of [`reduce_forced`].
///
/// Reduction re-enters itself once per operand of a nested intrinsic, once per link of a spine peel, and once per level of a match tower, so a *data*-shaped term puts its depth on the native stack even though its unrolling does not. Running inside [`recurse`] rather than aborting is what keeps [`DEFAULT_BUDGET`](curios_core::DEFAULT_BUDGET) the only bound that decides whether a term reduces: a stack limit would make acceptance depend on the host's stack size and on frame sizes the optimizer chose, which is exactly the machine-dependence the step budget exists to keep out of the answer.
///
/// A budget that bounded *steps* alone would leave the memory such a walk allocates unbounded: a runaway type-level computation would run until the budget stopped it, allocating as it went. A transition costs one unit, a construction costs what it builds, and the [`Cost::FRAME`] charged at this bracket prices the native frame a level takes — so the stack this walk grows into is bounded by the same number that bounds how far it reduces, and both are facts about the program rather than about the host. `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md` carries the decision.
pub fn reduce(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    // The level itself, charged when it is a new peak — the certifier's `whnf` charges the same row the same way. See [`Context::enter_level`] and [`Cost::FRAME`].
    context.enter_level()?;
    let reduct = recurse(|| reduce_within(context, term));
    context.leave_level();

    reduct
}

fn reduce_within(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    // A weak-head value is its own reduct, asked of no table ([`weak_head_value`]).
    if weak_head_value(&term) {
        return Ok(term);
    }
    if let Some(cached) = context.cached_reduced(&term) {
        return Ok(cached);
    }

    // A closed term takes the machine: same rules, same counter, machine depth instead of one native frame per element. Stored under the same cache entry a strategy-derived reduct would be.
    if accelerable(&term) && !context.of_the_scope(&term) {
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
    // How many questions had been declined for a commit when this reduction began: its reduct is remembered for good only where none was since, and until either solver moves where one was.
    let declined = context.declined();
    let questions = context.questions();
    let unsolved = context.unsolved_met();
    let value = weak_head(context, term)?;
    // A metavariable reduction stops at is one no solution has reached, and what every form that asked for it waits on.
    if matches!(&*value, Subterm::Metavar(_)) {
        context.note_unsolved();
    }
    let waits = context.unsolved_met() != unsolved;
    match (context.declined() == declined, waits) {
        (true, false) => context.reduce(entry, &value),
        (true, true) => context.reduce_waiting(entry, &value),
        (false, _) => {
            let asked = context.questions() != questions;
            context.reduce_standing(entry, &value, asked);
        }
    }

    Ok(value)
}

/// One unfolding of a call `kept_call` kept, reduced: `None` for any other term, a call of a global no value stands for among them. Taken where the call meets a reader of what its unfolding is — conversion against another shape, a reader of a stuck `match`'s inside — as a recursive member's folded call is forced there.
pub fn kept_unfolding(context: &mut Context, term: &Term) -> Result<Option<Term>, ReduceError> {
    let Subterm::Apply(apply) = &**term else {
        return Ok(None);
    };
    // A member's call is no call the main loop unfolded, and stands folded as it does everywhere.
    if !term.is_call() || Reducer::called_member(context, term).is_some() {
        return Ok(None);
    }
    match unfold_rec_apply(context, apply.clone())? {
        Some(unfolded) => Ok(Some(reduce(context, unfolded)?)),
        None => Ok(None),
    }
}

/// Reduce `term` to a deep normal form for **diagnostic display**: every position is taken to weak-head normal form and its sub-terms recursively normalized, opening the type-former binders (`FuncType`/`Func`/`TupleType`) under fresh variables.
///
/// `reduce` alone stops at the head: an inductive type's indices are not sub-reduced, so a concept-method projection standing in an index position — `Vec(Nat, Add/add(0, 1))`, spelled `Vec(Nat, (sys/witness~0).0(0, 1))` once resolution has picked the intrinsic witness — survives verbatim into a type-mismatch message. Normalizing the index collapses it to the value it denotes (`Vec(Nat, 1)`), or, when an operand is symbolic, to the underlying operator intrinsic (`Vec(Nat, n + m)`) the printer spells infix.
///
/// Display-only and best-effort: the result is never fed back into the certifier, and an exhausted step budget propagates so callers can fall back to the un-normalized spelling. The binder-heavy stuck form, a `Match`, keeps their WHNF shape rather than being reduced under their own binders — they seldom carry the arithmetic this targets, and opening every case arm buys a diagnostic nothing.
///
/// A name whose unfolding stalls at one of those forms keeps its name. A call whose unfolding is stuck is handed back as the call it is, whose head, met bare, unfolds to the lambda its body is; and a `match`-defined function a `let` binds, applied to a variable, unfolds to a stuck `Match`. The printer has no name for either, so it would spell the whole body, the reader's `n` renamed against the binders the body brought in. The body says nothing the name does not, so the head stays as written and only the arguments normalize. A method's call is a name too: its head is the witness resolution picked, projected, which the report writes as the method's call by its path, so `Ord/ord(a, b)` at `Nat` stays as its reader wrote it where it would be spelled as `Nat`'s comparison, a `match` on `a < b`. A stuck call an arm built keeps its head for the same reason: normalized alone, the name is forced to its member's body and the call is spelled as that body applied. A name that unfolds to something that *computed* — a literal, a constructor, a type former — still unfolds, which is what the witness-collapse and `2 + 3` fixtures in `curios/src/tests/runtime/diagnostic.rs` and `curios-pipeline/src/tests/diagnostic.rs` hold.
///
/// **A term is normalized once per display.** A report shows types elaboration built, and a type is a graph — sixty lines of `let`, each pairing the one before it with itself, state a type of sixty-one nodes — so a walk that normalized every occurrence would rebuild the type's tree, which no budget stops: a remembered reduct is free and a level is charged only where it is a new peak. Every position recurses through `normalize_known`, which keeps what this display has normalized. An answer stays true for the whole display, since the walk changes nothing a normal form reads — no definition, refinement or solution — and every term it is asked about is closed: a binder is opened to a fresh variable before its scope is entered, so two terms that are equal here denote the same thing.
pub fn normalize(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    normalize_known(context, &mut Known::folding(true), term)
}

/// [`normalize`], with each call standing as it is held where what it comes to is not its reader's to write and the call is, as `writes` answers: a value of a representation closed to them, a field read off one, an operation or a declaration they reach by no name. What a call comes to is asked about with the calls in it kept, so the call stands only where keeping those leaves no term of theirs. So each is reduced by name ([`reduce_by_name`]): a call handed to another is met as the call it is.
pub fn normalize_for(
    context: &mut Context,
    term: Term,
    writes: fn(&mut Context<'_>, &Term) -> bool,
) -> Result<Term, ReduceError> {
    let mut known = Known {
        writes: Some(writes),
        ..Known::folding(true)
    };

    normalize_known(context, &mut known, term)
}

/// `term` reduced at every part with nothing kept folded for a reader: what a judgement weighs, where [`normalize`] is a report's. A name stands only where no reduction unfolds it, and a stuck form keeps its weak-head shape as there.
pub fn normalize_whole(context: &mut Context, term: Term) -> Result<Term, ReduceError> {
    normalize_known(context, &mut Known::folding(false), term)
}

/// `term` with each part that names `name` reduced as [`normalize_whole`] reduces one, and every other part as it is written: what is left of the name once what computes it away has run. Where `first` is asked, a part whose head loses the name on the way is the first form it takes without it ([`first_past`]).
pub fn normalize_past(
    context: &mut Context,
    term: Term,
    name: &Mention,
    first: bool,
) -> Result<Term, ReduceError> {
    let mut known = Known {
        past: Some(*name),
        first,
        ..Known::folding(false)
    };

    normalize_known(context, &mut known, term)
}

/// The first form `term` takes on the way to its head that does not name `name`, with everything beneath it as it is written, or `None` where it stops before one.
///
/// **Reduced no further, since further may leave what an arm says.** `both(pred(n + 1), j).0` is `pred(n + 1)` a step before it is `n`, and under an arm that takes `n + 1` for `j + 1` the first is `j` and the second is not.
///
/// **Along the head alone**: what a `match` or a projection takes apart is reduced, and a `match` that stays stuck is left to the call it stands for. No guard is asked of a form on the way, so this is for a term whose value will not do.
fn first_past(
    context: &mut Context,
    term: &Term,
    name: &Mention,
) -> Result<Option<Term>, ReduceError> {
    let mut term = term.clone();
    while term.mentions_name(name) {
        context.spend(Cost::STEP)?;
        let next = match &*term {
            Subterm::Apply(apply) => unfold_rec_apply(context, apply.clone())?,
            Subterm::Let(let_) => Some(step_let(context, let_.clone())?),
            Subterm::Proj(Proj { head, field }) => {
                project_literal(field, reduce_forced(context, head.clone())?).ok()
            }
            // One that states its instance may be decided without its scrutinee, which is reduction's to say.
            Subterm::Match(Match { head, goal, cases }) if cases.stated().is_none() => {
                contracted(&Term::from(Subterm::Match(Match {
                    head: reduce_forced(context, head.clone())?,
                    goal: goal.clone(),
                    cases: cases.clone(),
                })))
            }
            _ => None,
        };
        let Some(next) = next else {
            return Ok(None);
        };
        term = next;
    }

    Ok(Some(term))
}

/// What one normalization holds as it walks.
struct Known {
    /// The closed terms it has normalized, each beside its normal form.
    terms: HashMap<Term, Term>,
    /// Whether a name is kept where its unfolding says nothing a report's reader wrote ([`stalled_unfolding`]).
    folds: bool,
    /// Whether the report's reader writes a term, where a call is kept by what it comes to ([`normalize_for`]).
    writes: Option<fn(&mut Context<'_>, &Term) -> bool>,
    /// The name whose parts alone are reduced ([`normalize_past`]), where one is.
    past: Option<Mention>,
    /// Whether such a part is the first form its head takes without the name, where it takes one ([`first_past`]).
    first: bool,
}

impl Known {
    fn folding(folds: bool) -> Self {
        Self {
            terms: HashMap::new(),
            folds,
            writes: None,
            past: None,
            first: false,
        }
    }
}

/// [`normalize`] beside the terms this display has already normalized.
fn normalize_known(
    context: &mut Context,
    known: &mut Known,
    term: Term,
) -> Result<Term, ReduceError> {
    if let Some(name) = &known.past
        && !term.mentions_name(name)
    {
        return Ok(term);
    }

    // Only a closed term is kept: one with a loose index means what the binder around it makes it mean. None reaches here, a binder being opened before its scope is entered, so this states the rule where it is relied on.
    let kept = term.closed();
    if kept && let Some(normal) = known.terms.get(&term) {
        return Ok(normal.clone());
    }

    // Charged and guarded as `zonk_term` is: a level is a peak of depth the budget prices ([`Cost::FRAME`]), and the walk runs inside [`recurse`] so a deep term buys depth with heap rather than overflowing the native stack. Display-only or not, this walk is a route into unbounded computation — a term ten thousand applications deep, or a solution that reaches itself, would otherwise send it down the main thread's stack until the process aborted with no diagnostic at all, which is the one outcome a *diagnostic* walk must not have. Charged, the declaration's budget refuses the walk and the caller falls back to the un-normalized spelling, as its contract already allows.
    context.enter_level()?;
    let normalized = recurse(|| normalize_level(context, known, term.clone()));
    context.leave_level();

    let normalized = normalized?;
    if kept {
        known.terms.insert(term, normalized.clone());
    }

    Ok(normalized)
}

/// The one choke point of the normalization walk, under the level [`normalize`] charged.
fn normalize_level(
    context: &mut Context,
    known: &mut Known,
    term: Term,
) -> Result<Term, ReduceError> {
    let reduced = match known.writes {
        Some(_) => reduce_by_name(context, term.clone())?,
        None => {
            if known.first
                && let Some(name) = known.past
                && let Some(past) = first_past(context, &term, &name)?
            {
                return Ok(past);
            }
            reduce_forced(context, term.clone())?
        }
    };
    if known.folds && stalled_unfolding(&term, &reduced) {
        return normalize_arguments(context, known, term);
    }
    let extent = reduced.extent();

    let inner = match Term::unwrap_or_clone(reduced) {
        Subterm::Apply(Apply { head, arguments }) => Subterm::Apply(Apply {
            // A folded recursive call reduction left standing keeps its head, as a name whose unfolding stalls keeps its name: normalized alone, the head is forced to its member's body, a lambda applied where it stands.
            head: match Reducer::called_member(context, &head).is_some() {
                true => normalize_arguments(context, known, head)?,
                false => normalize_known(context, known, head)?,
            },
            arguments: normalize_argument_vec(context, known, arguments)?,
        }),
        // A folded call projected by a field keeps its head, as an applied one does.
        Subterm::Proj(Proj { head, field }) => Subterm::Proj(Proj {
            head: match Reducer::called_member(context, &head).is_some() {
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
        // Reduction takes a list's elements to their heads and no further, so each is a value whose own parts are as they were written. An operation's operands stay so: its form is what a report shows it was asked of.
        Subterm::Intrinsic(intrinsic @ Intrinsic::List { .. }) => Subterm::Intrinsic(
            intrinsic
                .try_map(&mut |operand: &Term| normalize_known(context, known, operand.clone()))?,
        ),
        // A type former is its own weak-head form and holds its operand as it was written, which is what a report shows; what a judgement weighs is what the operand comes to.
        Subterm::Intrinsic(
            former @ (Intrinsic::ListType(_) | Intrinsic::BoxType(_) | Intrinsic::IoType(_)),
        ) if !known.folds => Subterm::Intrinsic(
            former
                .try_map(&mut |operand: &Term| normalize_known(context, known, operand.clone()))?,
        ),
        // Leaves (`Type`/`Prop`/`Var`, and any other `Intrinsic`, which already carries reduced operands) and the binder-heavy stuck forms (`Let`/`Match`) keep their weak-head normal shape. A stuck `Instance` is both at once: its head is a variable or an already-stuck projection, so there is nothing under it to normalize.
        other => other,
    };

    let normal = match extent {
        Some(extent) => Term::placed(extent, inner),
        None => Term::from(inner),
    };

    theirs_to_write(context, known, term, normal)
}

/// What a display shows of `term`, whose normal form is `normal`: that, but the call where the display asks what its reader writes ([`normalize_for`]), `term` calls a name ([`named`]), and of the two only the call is theirs. The call stands as it is held, each redex in it that unfolds no name contracted ([`contracted_redexes`]), and its arguments are normalized only where the reader does not write it so: one they wrote in a few words may come to a value of any size. Where neither is theirs, the normal form stands, which says what the call came to.
fn theirs_to_write(
    context: &mut Context,
    known: &mut Known,
    term: Term,
    normal: Term,
) -> Result<Term, ReduceError> {
    let Some(writes) = known.writes else {
        return Ok(normal);
    };
    if !named(applied_head(&term)) || normal == term || writes(context, &normal) {
        return Ok(normal);
    }
    let held = contracted_redexes(context, &term)?;
    if writes(context, &held) {
        return Ok(held);
    }
    let kept = normalize_arguments(context, known, term)?;

    Ok(match writes(context, &kept) {
        true => kept,
        false => normal,
    })
}

fn normalize_each(
    context: &mut Context,
    known: &mut Known,
    terms: Vec<Term>,
) -> Result<Vec<Term>, ReduceError> {
    terms
        .into_iter()
        .map(|t| normalize_known(context, known, t))
        .collect()
}

fn normalize_argument_vec(
    context: &mut Context,
    known: &mut Known,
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

/// Whether reducing `written` to `reduced` only unfolded a name ([`named`]) into one of the binder-heavy stuck forms — a stuck `match`, a lambda or a `let`, bare or at the head of an application. `Ord/ord(a, b)` at `Nat` unfolds to `Nat`'s comparison, a `match` on `a < b` its reader never wrote. [`normalize`] keeps the name for display.
fn stalled_unfolding(written: &Term, reduced: &Term) -> bool {
    named(applied_head(written))
        && matches!(
            &**applied_head(reduced),
            Subterm::Match(_) | Subterm::Func(_) | Subterm::Let(_)
        )
}

/// Whether the report's reader writes `operation` where they stand: by the grammar's own form — an operator, a literal — or by the declaration of `/sys` a printer names it by ([`intrinsic_form`]), where some path the reader may write leads there ([`Context::reader_writes`]). A handle the host minted at run time no source spells.
pub fn writes_operation<T: IntrinsicOperand>(context: &Context, operation: &Intrinsic<T>) -> bool {
    match intrinsic_form(operation.clone(), |_| false) {
        IntrinsicForm::Named(path) => {
            context.reader_writes(&intrinsic_global(context.syntax().roots.sys, path))
        }
        IntrinsicForm::Call { path, .. } | IntrinsicForm::Proved { path, .. } => {
            context.reader_writes(&intrinsic_global(context.syntax().roots.sys, &path))
        }
        IntrinsicForm::Infix(..)
        | IntrinsicForm::Bool(_)
        | IntrinsicForm::Nat(_)
        | IntrinsicForm::NatAbove { .. }
        | IntrinsicForm::Byte(_)
        | IntrinsicForm::Int(_)
        | IntrinsicForm::Flt(_)
        | IntrinsicForm::Bytes(_)
        | IntrinsicForm::List(_) => true,
        IntrinsicForm::Handle(_) => false,
    }
}

/// [`normalize`] with the head held as written: the arguments are normalized, the name is not unfolded.
fn normalize_arguments(
    context: &mut Context,
    known: &mut Known,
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
    known: &mut Known,
    telescope: Telescope<Term>,
) -> Result<Telescope<Term>, ReduceError> {
    normalize_members(context, known, &telescope, normalize_known)
}

/// Normalize a Σ telescope (`TupleType`): its field types, exactly like [`normalize_telescope`]. The `Done` body is `()`, carrying nothing to reduce.
fn normalize_tuple_telescope(
    context: &mut Context,
    known: &mut Known,
    telescope: Telescope<()>,
) -> Result<Telescope<()>, ReduceError> {
    normalize_members(context, known, &telescope, |_, _, ()| Ok(()))
}

/// Each entry normalized under a fresh variable per binder before it, in one walk, each under the mark it had, and the payload opened at all of them and handed to `payload`: what the two normalizers rebuild with one pass of `Telescope::build_marked`, rather than recursing into the reopened rest and re-closing every level.
fn normalize_members<B: Bound>(
    context: &mut Context,
    known: &mut Known,
    telescope: &Telescope<B>,
    payload: impl FnOnce(&mut Context, &mut Known, B) -> Result<B, ReduceError>,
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
