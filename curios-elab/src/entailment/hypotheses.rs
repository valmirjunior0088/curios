//! A bound asked again with the facts of the arms around it as hypotheses, where the search that reads them as the arms do has refused it.
//!
//! An arm's fact is an equation reduction applies: one answer at a time, at one height, in one order, so what the search reads of a guard depends on which matches stand around it and in which order. Asked here, no fact is in force and each is a hypothesis, and what is proved is the function of them, applied where the bound stands:
//!
//! ```text
//! ((xs: List(Nat), w: Nat, g: Holds(length(xs) < 10), e: Eq()(length(xs), w + 1)) -> Holds(w <= 8) => proof)(xs, w, Eq/refl(), Eq/refl())
//! ```
//!
//! Nothing rewrites inside it, so the two checkers read it alike and the order of the matches says nothing. It is asked as if no frame of the scope stood, with what the function takes assumed and nothing else, so no arm is in force there and none keeps a term it matched from computing. It is what a split is ([`split`](super::split)): every fact proved from an argument, and none by what an arm's equation answers.
//!
//! **A fact is handed over at the spelling its equation is recorded under**, by reflexivity, which the certifier answers from the equation as it is written. The nearest comes first, the order the search opens guards' splits in, and of two under one spelling the inner one alone, which answers for it. A test that failed is handed over as its negation holding, the form the search reads.
//!
//! **A proof a fact or the bound holds is handed over too.** `List/get(xs, i) < 10` holds a proof of `i < List/length(xs)`, which an arm outside gives and nothing does here. Each is put for a variable at the proposition its place states, and two proofs of one proposition are one value, so nothing is lost by it. The variable is there for the function to check, and the search reads no fact off it ([`Hypotheses::proved`]).
//!
//! **Nothing is asked while anything waits.** A bound refused in a scope that holds an unsolved metavariable, or that holds one itself, is asked again once it is solved, and may be proved then as it would be with no asking of this kind: so the bound is asked here only where its refusal stands.
//!
//! **An arm no value reaches keeps its refusal.** Its facts contradict one another and would prove any bound, and what its reader is told is that the arm is never taken. So a proof is given up where every equation in force, those an inner one answers for among them, proves `False`, unless `False` is the bound by its name, as `prove(@False)` and a case no arm takes ask for it.
//!
//! **It answers a proof or leaves the refusal as it was found.** So does what does not check, and what names a member of the recursion it is asked in. It is asked beside the declaration's budget, on an allowance all the declaration's bounds share ([`HYPOTHESES_PART`](crate::HYPOTHESES_PART)), and one run out is said beside the refusal: it is no evidence that the bound does not follow.

use {
    super::{
        Again, Entailed, Trivial, case_of, entail, names, reflexivity_of, stated,
        trivially_inhabited,
    },
    crate::{
        Context, Error, HeldFrames, Mode, abstract_occurrences, children, elaborate, is_prop,
        reduce_with, zonk_solved_term_metas,
    },
    curios_common::recurse,
    curios_core::{
        Bound, Build, Exhaustion, Free, Global, Intrinsic, Probe, Subterm, Term,
        Universes,
    },
    curios_surface::{Lowered, embed},
    curios_tracing::profile,
    std::collections::HashSet,
};

/// An equation in force, a scrutinee and its case, each as the certifier is handed it.
struct Fact {
    scrutinee: Term,
    case: Term,
    /// Whether the equation is what its spelling is answered by: the innermost under it.
    answers: bool,
}

/// A parameter of the function, beside what it is applied to where the bound stands.
struct Parameter {
    binder: Free,
    type_: Term,
    argument: Term,
}

/// A proof of `bound` from the facts in force as hypotheses, or what asking for one came to, and `None` where it is not asked: no fact is in force, or the bound or its scope waits on a metavariable.
pub fn from_hypotheses(
    context: &mut Context,
    bound: &Term,
) -> Result<Option<Result<Term, Again>>, Error> {
    if context.visible_scrutinee_entries().next().is_none() {
        return Ok(None);
    }
    let frames = context.hold_frames();
    if context.any_unsolved(frames.terms().chain([bound])) {
        return Ok(None);
    }

    profile!("entailment::from_hypotheses");
    let mark = context.solution_mark();
    let recorded = context.checked_mark();
    let asked = context.on_hypotheses(|context| {
        let facts = in_force(context);
        let locals = locals(context)?;
        let bound = context.certifier_spelling(bound);

        context.standing_alone_on(&HeldFrames::default(), |context| {
            context.with_frame(|context| {
                Hypotheses::over(context, locals, recorded).asked(context, &facts, &bound)
            })
        })
    });
    let asked = match asked {
        Ok(Some(proof)) => Ok(Ok(proof)),
        Ok(None) => Ok(Err(Again::Refused)),
        Err(error) if error.is_exhausted() => {
            Ok(Err(Again::RanOut(context.hypotheses_allowance())))
        }
        Err(error) => Err(error),
    };
    match &asked {
        // The binders the proof reads are used, though the author wrote no reference to them.
        Ok(Ok(proof)) => context.credit(proof),
        Ok(Err(_)) | Err(_) => {
            context.rollback_solutions(mark);
            context.truncate_checked(recorded);
        }
    }
    context.end_solutions(mark);

    asked.map(Some)
}

/// The equations in force, nearest first.
fn in_force(context: &Context) -> Vec<Fact> {
    let entries = context
        .visible_scrutinee_entries()
        .map(|(_, entry)| (entry.original.clone(), entry.value.clone()))
        .collect::<Vec<_>>();
    let mut met = HashSet::new();
    entries
        .into_iter()
        .map(|(scrutinee, case)| {
            let scrutinee = context.certifier_spelling(&scrutinee);
            Fact {
                answers: met.insert(scrutinee.hash_up_to_universes()),
                case: context.certifier_spelling(&case),
                scrutinee,
            }
        })
        .collect()
}

/// The locals a hypothesis may name, in scope order, each beside its type as the certifier is handed it. A local definition and a variable an arm solved are read by value, so neither is one, but for a definition that is a proof: what it proves is a hypothesis, and which proof it is says nothing.
fn locals(context: &mut Context) -> Result<Vec<(Free, Term)>, Error> {
    let mut locals = Vec::new();
    for (name, type_) in context.birth_telescope().iter() {
        let by_value = match context.definition_body(name).is_some() {
            true => !is_prop(context, type_)?,
            false => context.refinement_of(name).is_some(),
        };
        if !by_value {
            locals.push((*name, context.certifier_spelling(type_)));
        }
    }

    Ok(locals)
}

/// What the function takes: the locals, each proof put for a variable, and each fact.
struct Hypotheses {
    /// What was recorded where the asking began: what it elaborates on the way to the function is no part of the program but where the function holds it.
    recorded: usize,
    parameters: Vec<Parameter>,
    /// Each proof met, beside the variable put for it.
    replaced: Vec<(Term, Free)>,
}

impl Hypotheses {
    /// `locals`, assumed where the context stands.
    fn over(context: &mut Context, locals: Vec<(Free, Term)>, recorded: usize) -> Self {
        let parameters = locals
            .into_iter()
            .map(|(name, type_)| {
                context.assume(&name, &type_);

                Parameter {
                    binder: name,
                    type_,
                    argument: Term::free_var(&name),
                }
            })
            .collect();

        Self {
            recorded,
            parameters,
            replaced: Vec::new(),
        }
    }

    /// The function that proves `bound` from `facts`, none of which is in force where the context stands.
    fn asked(
        mut self,
        context: &mut Context,
        facts: &[Fact],
        bound: &Term,
    ) -> Result<Option<Term>, Error> {
        for fact in facts.iter().filter(|fact| fact.answers) {
            self.take(context, fact)?;
        }
        let bound = self.spelled(context, bound)?;
        let Some(proof) = self.proved(context, &bound)? else {
            return Ok(None);
        };

        let empty = Global::Authored(context.syntax().proof.false_type.qualifier());
        if !names(&bound, empty) {
            // Assumed for the question alone: nothing hands one over, and the proof is found already.
            for fact in facts.iter().filter(|fact| !fact.answers) {
                self.take(context, fact)?;
            }
            let empty = Term::instance(empty, Universes::default());
            if self.proved(context, &empty)?.is_some() {
                return Ok(None);
            }
        }

        self.applied(context, bound, proof)
    }

    /// A proof of `bound` where the context stands, by the fill or by the search, or `None` where neither gives one.
    ///
    /// **A proof put for a variable is no fact.** Where a bound is not asked again, a proof that stands in a term states nothing: it was found for the call that takes it, out of what may be closed to whoever asks, and whoever wants it read names it. So the search is told which variables are put for proofs, and for which: it reads nothing off one, and reads a call that holds one as holding the proof.
    fn proved(&self, context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
        let proofs = self
            .replaced
            .iter()
            .map(|(proof, binder)| (*binder, proof.clone()))
            .collect();

        context.with_asking_again(proofs, |context| {
            Ok(match trivially_inhabited(context, bound)? {
                Trivial::Proof(proof) => Some(proof),
                Trivial::Reduct(reduced) => match entail(context, bound, &reduced)? {
                    Entailed::Proved(proof) => Some(proof),
                    Entailed::Refused(_) => None,
                },
            })
        })
    }

    /// Assume `fact`, and be handed it by reflexivity. Nothing where it does not elaborate as a statement of its own, as one over a local left out does not.
    fn take(&mut self, context: &mut Context, fact: &Fact) -> Result<(), Error> {
        let scrutinee = self.spelled(context, &fact.scrutinee)?;
        let case = self.spelled(context, &fact.case)?;
        let written = match &*case {
            Subterm::Intrinsic(Intrinsic::Bool(holds)) => {
                case_of(context, embed(&scrutinee), *holds)
            }
            _ => equation(context, &scrutinee, &case),
        };
        let Some(type_) = stated(context, &written)? else {
            return Ok(());
        };
        let type_ = zonk_solved_term_metas(context, &type_);
        let reduced = reduce_with(context, &type_)?;
        let argument = self.outside(&reflexivity_of(context, &reduced));
        self.assume(context, type_, argument);

        Ok(())
    }

    /// `term` with each proof it holds put for a variable at the proposition its place states, the ones that proposition holds before it. A proof under a binder of `term`'s is at no proposition a parameter could state, and stays.
    fn spelled(&mut self, context: &mut Context, term: &Term) -> Result<Term, Error> {
        let mut read = HashSet::new();
        let mut pending = vec![term.clone()];
        while let Some(part) = pending.pop() {
            if !read.insert(part.identity()) {
                continue;
            }
            // Under a binder of `term`'s no part is asked its type, and where reduction refuses the question none is known: such a part is read into and put for nothing.
            let typed = match part.reach() {
                0 => context.parts_at_types(&part).probed().map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::reduce_exhausted(part.clone(), refusal)
                    })
                })?,
                _ => None,
            };
            for child in children(&part) {
                let type_ = typed.as_deref().and_then(|typed| {
                    typed
                        .iter()
                        .find(|(identity, _)| *identity == child.identity())
                        .map(|(_, type_)| type_)
                });
                match type_ {
                    // One that is a variable already, or proves a closed proposition, checks as it stands.
                    Some(type_)
                        if child.reach() == 0
                            && !matches!(&*child, Subterm::Var(_))
                            && type_.has_local_free()
                            && is_prop(context, type_)? =>
                    {
                        self.put(context, &child, type_)?;
                    }
                    _ => pending.push(child),
                }
            }
        }

        Ok(abstract_occurrences(term, &self.replaced))
    }

    /// Put `proof`, of `type_`, for a variable, where it is not already.
    fn put(&mut self, context: &mut Context, proof: &Term, type_: &Term) -> Result<(), Error> {
        if self.replaced.iter().any(|(met, _)| met == proof) {
            return Ok(());
        }
        let type_ = recurse(|| self.spelled(context, type_))?;
        let binder = self.assume(context, type_, proof.clone());
        // Ahead of the ones it holds, so that it is put for its variable whole.
        self.replaced.insert(0, (proof.clone(), binder));

        Ok(())
    }

    fn assume(&mut self, context: &mut Context, type_: Term, argument: Term) -> Free {
        let binder = context.fresh(None);
        context.assume(&binder, &type_);
        self.parameters.push(Parameter {
            binder,
            type_,
            argument,
        });

        binder
    }

    /// `term`, over the variables put for proofs, as it reads where the bound stands.
    fn outside(&self, term: &Term) -> Term {
        let proofs = self
            .replaced
            .iter()
            .map(|(proof, binder)| (*binder, proof.clone()))
            .collect::<Vec<_>>();

        term.substitute(&proofs)
    }

    /// `proof` of `bound` as a function of the parameters it names, applied to what each is where the bound stands: `None` where it names a member of the recursion being elaborated, or does not check as a function. The result is bound at the type the bound is asked at, so what the function answers is spelled as its place is.
    ///
    /// The function is checked here, where no arm stands, and its arguments nowhere: a fact's reflexivity is answered by the equation as it is written, and conversion here answers a sum by an outer arm's equation before it looks the sum up as written.
    fn applied(
        self,
        context: &mut Context,
        bound: Term,
        proof: Term,
    ) -> Result<Option<Term>, Error> {
        let proof = zonk_solved_term_metas(context, &proof);
        let ended = context.fresh(None);
        let body = Term::let_(
            &ended,
            bound,
            abstract_occurrences(&proof, &self.replaced),
            Term::free_var(&ended),
        );

        // Of the parameters, those the body names, and those their types do.
        let mut named = body.mentions().locals().copied().collect::<HashSet<_>>();
        let mut kept = Vec::new();
        for parameter in self.parameters.into_iter().rev() {
            if named.contains(&parameter.binder) {
                named.extend(parameter.type_.mentions().locals().copied());
                kept.push(parameter);
            }
        }
        kept.reverse();

        let function = Term::func(
            kept.iter()
                .map(|parameter| (parameter.binder, parameter.type_.clone())),
            body,
        );

        if names_a_member(context, &function) {
            return Ok(None);
        }
        context.truncate_checked(self.recorded);
        let checked = context
            .with_oracle(|context| elaborate(context, &embed(&function), Mode::Infer))
            .probed()?;

        Ok(checked.map(|(function, _)| {
            Term::apply(
                zonk_solved_term_metas(context, &function),
                kept.into_iter().map(|parameter| parameter.argument),
            )
        }))
    }
}

/// `Eq()(scrutinee, case)`.
fn equation(context: &Context, scrutinee: &Term, case: &Term) -> Lowered {
    let family = super::global(context.syntax().equality.family);

    Lowered::apply(
        Lowered::apply(family, Vec::<Lowered>::new()),
        [embed(scrutinee), embed(case)],
    )
}

/// Whether `term` names a member of the recursion being elaborated. A proof that calls one is asked whether that call descends, as any call is, and its reader never wrote it, so such a proof is not kept.
fn names_a_member(context: &Context, term: &Term) -> bool {
    context
        .group_members()
        .iter()
        .any(|(_, member)| term.mentions_free(member))
}
