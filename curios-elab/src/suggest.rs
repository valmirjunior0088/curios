//! Candidate suggestions for unsolved written goals — the `? ≈` lines of a goal report.
//!
//! Two families, both computed by machinery elaboration already runs. *Local fits*: a scope binder whose type may stand at the goal type, asked as `check` asks it and with nothing committed, and a constructor the goal's indices admit (the shared `invert_indices` unifier match elaboration runs for omitted arms, here for the opposite verdict). *Application fits*: a function from the goal's scope, the entry module's definitions, the globals the module already references, or the bindings its `use` declarations imported, whose instantiated output type may stand at the goal — the witness-table instantiation generalized to an arbitrary candidate, so arguments the unification pins display filled (`mk(3)`). An explicit slot the output leaves unpinned is then offered each scope binder in turn, and the first whose type fits is taken — `Eq/sym(h)` for `Eq()(7, k)` from `h : Eq()(k, 7)` — since a lemma's proof argument is never determined by the goal and almost always *is* a hypothesis in scope. Suggestions are observation-only text the compiler re-checks when the author pastes them, so a wrong candidate costs nothing and checking semantics are untouched.
//!
//! A fit is kept only when it says something: a candidate whose head has explicit parameters, none of which the goal pinned or the scope filled, is `Eq/sym(?)` — true of every equation, and an arity rather than a suggestion — so it is dropped. A head whose result is one of its own parameters meets every goal once that parameter is solved to it, so `List/get(?, i)` is dropped too, and such a head is kept only with every explicit argument written. And a fit whose output conversion is undecided is kept when its blockers are exactly the explicit slots still open: `Eq/cong(?, ih)` has its hypothesis placed and its function genuinely unknown, which is the refinement a reader wants, where the same hole-free candidate would have had to convert outright. Pool 1 admits a holed constructor on the same reasoning.
//!
//! Every attempt runs inside the `solution_mark`/`rollback_solutions` bracket, and a hit is materialized (committed solutions spliced) *before* rollback — the pinned values the display shows would otherwise die with the transaction. Any error skips its candidate: the pass is infallible. Attempts are capped at [`ATTEMPTS`] per goal and the rendered list at [`CANDIDATES`], ranked complete-first, then fewest holes, then pool order.
//!
//! A candidate spells only explicit arguments — hidden slots re-infer when the author pastes it, exactly as they would when writing it by hand — save a hidden bound the fit leaves open that what fills an omitted one does not prove where the goal stands, written `@?` as a hole of its own, so a complete fit carries no obligation its paste would be refused for; with one shared hole, a metavariable nothing solves and a report prints `?`, standing in for each explicit slot the attempt left unsolved. A hole-free constructor fit must additionally survive [`verifies`], a sandboxed oracle check in the goal's own scope, because index inversion refuses positions it cannot decide and `Solved` alone is not a fit; an application fit needs no second check, since the conversion that established it is definitive. Either way the paste-and-recheck promise is a machine guarantee. Representation privacy is deliberately not consulted: a candidate for a sealed type outside its module simply fails the author's re-check.
//!
//! A goal that is a bound — one at a proposition — is answered by what would have filled it had it been left out (`answered`): its reduct's one inhabitant, then the procedure that proves a bound from the facts in scope ([`crate::entail`]), in the same sandbox. A bound that holds is offered as `prove()`, the library's door to that procedure, which asks it again where the fit is pasted, and the report names the facts in scope beside it; the proof the procedure wrote is no fit, since it need not read back. A bound refused keeps the procedure's refusal for the report, which then says beside the goal what it says beside an omitted bound.
//!
//! The whole pass runs under the goal's own scope — its birth telescope assumed into a frame — because the report runs on the bare context after elaboration, and a metavariable minted there is born closed: a solution mentioning a scope binder (`mk(k)` against `Eq()(k, k)`) then fails the solver's scope check and the fit silently postpones. Under the frame the fit's metavariables carry the telescope as their birth context, so the same solution inverts. Without it, only a closed goal would see an application fit — which is every goal outside a function body, and almost no goal in a proof.

use {
    super::{
        Answer, Context, Entailed, Error, HeldFrames, Outcome, Problem, Trivial, check,
        convert_outcome, entail, facts_in_scope, is_prop, open_payload, plain_labels, proved_there,
        reduce_with, subsume_outcome, trivially_inhabited, zonk_solved_term_metas,
    },
    curios_analysis::{Invert, invert_indices},
    curios_common::Plicity,
    curios_core::{
        Apply, Build, Entry, Entrypoint, Free, Global, InductType, Item, StructType, Subterm, Term,
    },
    curios_surface::{Lowered, StructEntry, embed},
    std::collections::{BTreeMap, BTreeSet, HashMap, HashSet},
};

/// The rendered candidate cap per goal.
const CANDIDATES: usize = 3;

/// The attempt cap per goal across the application-fit pools — a hard bound on error-path work, not a completeness promise.
const ATTEMPTS: usize = 128;

/// What a goal's report offers: the candidates that fit it, and — where the goal is a bound — what the procedure that would have filled it says of it.
pub struct Suggestions {
    pub candidates: Vec<Lowered>,
    pub answer: Option<Answer>,
}

/// A found fit: the display term, its residual hole count, and its pool rank (scope values, constructors, scope functions, module definitions, referenced globals, imported bindings — in that order).
struct Candidate {
    term: Lowered,
    holes: usize,
    pool: usize,
}

/// Suggest candidates for one unsolved goal, from its birth record (the frozen `telescope`, the `refinements` of the arms it was written in, and the expected `goal_type`), the unit's items as they elaborated and a program's entry (the application-fit pools), and the goal's owning definition (excluded from those pools: suggesting the definition a goal sits inside would be circular for a plain `let`). Deterministic and never failing; an attempt that errors contributes nothing.
///
/// The refinements are reinstalled beside the telescope, so a fit that holds only under the arm's guard — `Eq/refl()` at `Eq()(b, true)` in the `true` arm of `match b` — is found and verified as a paste at the goal would be checked.
pub fn suggest_candidates(
    context: &mut Context,
    telescope: &[(Free, Term)],
    born: &HeldFrames,
    goal_type: &Term,
    written: &[Item],
    entry: Option<&Entrypoint>,
    owner: Option<&Global>,
) -> Suggestions {
    context.standing_on(born, |context| {
        for (name, type_) in telescope {
            context.assume(name, type_);
        }
        // A fit is pasted as it is written, so a binder no name reaches is offered in none.
        let reached = reached_by_name(telescope);
        let telescope = telescope
            .iter()
            .filter(|(name, _)| reached.contains(name))
            .cloned()
            .collect::<Vec<_>>();
        suggest_in_scope(context, &telescope, goal_type, written, entry, owner)
    })
}

/// The binders of `telescope` a name written past the last of them reaches: each that has one, but where a later binder took it.
pub fn reached_by_name<'t>(telescope: impl IntoIterator<Item = &'t (Free, Term)>) -> HashSet<Free> {
    let mut reached = HashMap::new();
    for (name, _) in telescope {
        if let Some(hint) = name.hint_symbol() {
            reached.insert(hint, *name);
        }
    }

    reached.into_values().collect()
}

/// [`suggest_candidates`] with the goal's telescope already assumed into the current frame, `telescope` the binders of it a name reaches.
fn suggest_in_scope(
    context: &mut Context,
    telescope: &[(Free, Term)],
    goal_type: &Term,
    written: &[Item],
    entry: Option<&Entrypoint>,
    owner: Option<&Global>,
) -> Suggestions {
    let mut candidates: Vec<Candidate> = Vec::new();

    // Pool 0 as well — the bound's answer, where the goal is one. A bound that holds is offered as the call that proves it again where it is pasted, ahead of every other fit.
    let answer = answered(context, goal_type);
    let holds = matches!(answer, Some(Answer::Follows(_)));
    if holds {
        let door = context.syntax().entailment.prove;
        let door = Global::Authored(door.qualifier());
        if context.proof_may_apply(&door) {
            candidates.push(Candidate {
                term: Lowered::apply(Lowered::written(door), Vec::<Lowered>::new()),
                holes: 0,
                pool: 0,
            });
        }
    }
    // One shared hole per goal, a metavariable nothing solves, so every unsolved slot spells the same bare `?`.
    let hole = Lowered::hole(context.mint_metavar());
    // A hidden bound a fit leaves open is written `@?`: a hole at a hidden position reads as `@_`, a place elaboration fills, so it is a goal's.
    let bound = Lowered::goal(context.mint_metavar());

    // Pool 0 — scope fits: a binder whose type may stand at the goal type is itself a candidate.
    for (name, type_) in telescope {
        if fits(context, type_, goal_type) {
            candidates.push(Candidate {
                term: Lowered::free_var(name),
                holes: 0,
                pool: 0,
            });
        }
    }

    // Pool 1 — constructor and struct-literal fits on the reduced goal type.
    if let Ok(reduced) = reduce_with(context, goal_type) {
        constructor_fits(context, goal_type, &reduced, &hole, &mut candidates);
    }

    // Pools 2–5 — application fits: scope binders with function types, then the module's own definitions, then the globals its items reference, then the bindings its `use` declarations imported. The imports come last so the attempt cap truncates them first: a program imports far more than it mentions.
    let mut attempts = 0usize;
    for (name, type_) in telescope {
        if attempts >= ATTEMPTS {
            break;
        }
        attempts += 1;
        if let Some((term, holes)) = apply_fit(
            context,
            telescope,
            &Lowered::free_var(name),
            type_,
            goal_type,
            &hole,
            &bound,
        ) {
            candidates.push(Candidate {
                term,
                holes,
                pool: 2,
            });
        }
    }
    // A member of the recursion the goal stands in is in the scope already, and is written as the declaration it is.
    let members = context
        .members_named()
        .iter()
        .filter(|(local, _)| telescope.iter().any(|(name, _)| name == local))
        .map(|(_, member)| *member)
        .collect::<BTreeSet<_>>();
    for (pool, name) in module_pool(context, written, entry, owner) {
        if members.contains(&name) {
            continue;
        }
        if attempts >= ATTEMPTS {
            break;
        }
        attempts += 1;
        let head = Lowered::written(name);
        // A candidate is a use of its declaration, so its type is read at an instance of its own, as an occurrence's is: the levels and the sorts the declaration leaves to a caller are the goal's to state. The instance goes with the attempt.
        let mark = context.solution_mark();
        let fit = match context.instantiate_declaration(&name, None) {
            Ok(Some((type_, _))) => {
                apply_fit(context, telescope, &head, &type_, goal_type, &hole, &bound)
            }
            Ok(None) | Err(_) => None,
        };
        context.rollback_solutions(mark);
        context.end_solutions(mark);
        if let Some((term, holes)) = fit {
            candidates.push(Candidate { term, holes, pool });
        }
    }

    // Complete fits first, then fewest holes, then pool order; discovery order breaks the remaining ties (the sort is stable). Structural dedup follows: a referenced global can rediscover a constructor the local pass already found. Where the bound holds, `True/qed()` — the library's name for a proof of what computes, found as a referenced global — is seen already: `prove()` stands for it.
    candidates.sort_by_key(|candidate| (candidate.holes, candidate.pool));
    let mut seen: Vec<Lowered> = Vec::new();
    if holds {
        let qed = Global::Authored(context.syntax().proof.true_qed.qualifier());
        seen.push(Lowered::apply(Lowered::written(qed), Vec::<Lowered>::new()));
    }
    let candidates = candidates
        .into_iter()
        .filter(|candidate| {
            if seen.contains(&candidate.term) {
                false
            } else {
                seen.push(candidate.term.clone());
                true
            }
        })
        .take(CANDIDATES)
        .map(|candidate| candidate.term)
        .collect();
    Suggestions { candidates, answer }
}

/// Whether a hidden member of type `domain` a fit leaves open is a bound nothing proves where the goal stands: one the fit writes open rather than leave for its paste to be refused at.
fn unproved_bound(context: &mut Context, domain: &Term) -> bool {
    let domain = zonk_solved_term_metas(context, domain);
    matches!(is_prop(context, &domain), Ok(true)) && !proved_there(context, &domain)
}

/// What would have filled the goal says of it, where the goal is a bound: one at a proposition, asked as an omitted one is filled — its reduct's one inhabitant, then the procedure that proves a bound from the facts in scope — with nothing committed. That it holds, with the facts in scope a report names beside it, or the procedure's refusal; `None` where the goal is no proposition, or one the procedure reads nothing in and nothing proves.
fn answered(context: &mut Context, goal_type: &Term) -> Option<Answer> {
    if !matches!(is_prop(context, goal_type), Ok(true)) {
        return None;
    }
    let mark = context.solution_mark();
    let answer = (|| -> Result<Option<Answer>, Error> {
        if let Trivial::Reduct(reduced) = trivially_inhabited(context, goal_type)? {
            match entail(context, goal_type, &reduced)? {
                Entailed::Proved(_) => {}
                Entailed::Refused(refused) if !refused.is_silent() => {
                    return Ok(Some(Answer::Refused(refused)));
                }
                Entailed::Refused(_) => return Ok(None),
            }
        }
        Ok(Some(Answer::Follows(facts_in_scope(context)?)))
    })();
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    answer.ok().flatten()
}

/// Pools 3 to 5: the unit's own definitions, then every other global its items reference, then every binding in scope of the owning definition through a `use` that neither earlier pool holds, each a name the context holds a type for. The goal's owning definition is excluded.
///
/// `written` is read for the names it declares and the names its terms mention, never for a type: an item that wrote a goal is among them as it elaborated, in a state of its own, and its type is the context's to give, as every other item's is ([`Context::publish_held`]).
fn module_pool(
    context: &Context,
    written: &[Item],
    entry: Option<&Entrypoint>,
    owner: Option<&Global>,
) -> Vec<(usize, Global)> {
    let mut pool = Vec::new();
    let mut own = BTreeSet::new();

    // Each name the unit wrote a definition, a `foreign` or a declaration's former under, with the terms it is read by: a former's are what its entry makes.
    let declared = written
        .iter()
        .flat_map(|item| {
            let stated = item
                .schemes()
                .into_iter()
                .map(|(name, _, stated)| (name, stated));
            let formers = item
                .formers()
                .into_iter()
                .map(|former| (former.name, vec![former.type_, former.body]));
            stated.chain(formers).collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    for (name, _) in &declared {
        own.insert(*name);
        if Some(name) != owner && context.declared_type(name).is_some() {
            pool.push((3, *name));
        }
    }

    let mut referenced = BTreeSet::new();
    let mut collect = |term: &Term| referenced.extend(term.mentions().declarations().copied());
    for term in declared.iter().flat_map(|(_, stated)| stated) {
        collect(term);
    }
    if let Some(entry) = entry {
        collect(&entry.body);
    }
    for global in &referenced {
        if own.contains(global) || Some(global) == owner {
            continue;
        }
        if context.declared_type(global).is_some() {
            pool.push((4, *global));
        }
    }

    // The imports in scope where the goal's definition was written — not the unit's, since `use` binds from its own position to the end of its body and a candidate offered above its import would not paste there. A global imported twice in one scope is tried once.
    let mut imported = BTreeSet::new();
    for import in context.imports().in_scope_at(owner) {
        let global = &import.global;
        if own.contains(global)
            || referenced.contains(global)
            || Some(global) == owner
            || !imported.insert(*global)
        {
            continue;
        }
        if context.declared_type(global).is_some() {
            pool.push((5, *global));
        }
    }

    pool
}

/// Run `attempt` as a transaction of its own and take back every solution it committed, whatever it answers: an attempt asks, and what it found is materialized in its answer before the solutions go.
fn retracted<T>(context: &mut Context, attempt: impl FnOnce(&mut Context) -> T) -> T {
    let mark = context.solution_mark();
    let answer = attempt(context);
    context.rollback_solutions(mark);
    context.end_solutions(mark);

    answer
}

/// Whether a term of type `type_` may stand where `goal_type` is wanted, with nothing committed: what `check` would say of it, so a candidate that fits by subsumption — a predicate where a family into `Type` is wanted — is offered.
fn fits(context: &mut Context, type_: &Term, goal_type: &Term) -> bool {
    let outcome = retracted(context, |context| {
        subsume_outcome(context, type_, goal_type, None, None)
    });

    matches!(outcome, Ok(Outcome::Converts))
}

/// One application attempt: when `head_type` reduces to a function type, instantiate its telescope with fresh metavariables, probe the instantiated output against the goal, offer each explicit slot the output left unpinned to the scope's binders, and hand back the applied candidate with its hole count when the fit is definite, or undecided on exactly the holes — materialized before rollback, so pinned arguments display filled. Hidden slots are omitted from the spelling (they re-infer on paste) but a bound nothing proves where the goal stands, which spells `bound`; an unsolved explicit slot spells the shared hole.
///
/// The output is probed *before* any slot is filled, so a slot the goal determines keeps the goal's value (`mk(3)` against `Eq()(3, 3)` with a `k : Nat` in scope stays `mk(3)`, not `mk(k)`), and a binder is offered only to what the goal left open. The first binder whose type fits a slot is taken, in binding order; a later hypothesis that would also have fit is not a second candidate, since the cap is three lines and the reader can see the scope. Every trial is its own transaction inside the attempt's, so a rejected binder leaves no solution behind for the next.
fn apply_fit(
    context: &mut Context,
    telescope: &[(Free, Term)],
    head: &Lowered,
    head_type: &Term,
    goal_type: &Term,
    hole: &Lowered,
    bound: &Lowered,
) -> Option<(Lowered, usize)> {
    let Ok(reduced) = reduce_with(context, head_type) else {
        return None;
    };
    let Subterm::FuncType(head_func_type) = &*reduced else {
        return None;
    };
    let params = &head_func_type.telescope;
    let plicities = head_func_type.plicities();
    let plicities = plicities.as_slice();

    retracted(context, |context| {
        let mut args: Vec<(Term, Term)> = Vec::new();
        let mut cursor = params.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let arg = context.fresh_hole_metavar(domain.clone(), None);
            cursor.advance(arg.clone());
            args.push((arg, domain));
        }
        let args = args.as_slice();
        let output = &cursor.body().expect("a cursor past every entry");

        let unsolved = |context: &Context, arg: &Term| context.any_unsolved([arg]);

        // A lemma whose result type is headed by one of its own parameters — `subst`'s `P(y)` — meets any goal at all once its proof slot is filled, by the imitation `P := (_) => goal`. Such a fit says nothing unless the conversion decides it outright, so an undecided one is refused below. The head is what the whole application spine is applied to, a parameter's metavariable there: a family's node, `Eq(@B)(f(x), f(y))`, is rigid, and the arguments it holds are arguments like any other.
        let mut spine = output;
        while let Subterm::Apply(Apply { head: inner, .. }) = &**spine {
            spine = inner;
        }
        let flex_result = matches!(&**spine, Subterm::Metavar(_))
            && spine
                .metavars()
                .into_iter()
                .any(|id| args.iter().any(|(arg, _)| arg.metavars().contains(&id)));

        // The goal first: what it pins, it pins.
        let mut outcome = subsume_outcome(context, output, goal_type, None, None).ok()?;
        if matches!(outcome, Outcome::Mismatch(_)) {
            return None;
        }

        // Then the scope, for each explicit slot still open, in slot order. A binder fits a slot when its type converts to the slot's domain and the slot's metavariable then converts to the binder — two committed conversions, so the domain's own metavariables (`x` and `y` in `p : Eq()(x, y)`) pin from the hypothesis and the output is re-probed below with them in hand.
        let mut filled = false;
        for (arg, domain) in args
            .iter()
            .zip(plicities)
            .filter_map(|(slot, plicity)| (*plicity == Plicity::Explicit).then_some(slot))
        {
            if !unsolved(context, arg) {
                continue;
            }
            for (name, type_) in telescope {
                let trial = context.solution_mark();
                let domain = zonk_solved_term_metas(context, domain);
                let binder = Term::free_var(name);
                let fits = matches!(
                    subsume_outcome(context, type_, &domain, None, None),
                    Ok(Outcome::Converts)
                ) && matches!(
                    convert_outcome(context, &domain, arg, &binder),
                    Ok(Outcome::Converts)
                );
                if fits {
                    context.end_solutions(trial);
                    filled = true;
                    break;
                }
                context.rollback_solutions(trial);
                context.end_solutions(trial);
            }
        }
        if filled || matches!(outcome, Outcome::Blocked(_)) {
            outcome = subsume_outcome(context, output, goal_type, None, None).ok()?;
        }

        let mut holes = 0usize;
        let mut written = true;
        let mut pinned = 0usize;
        let mut hole_ids = BTreeSet::new();
        let mut kept: Vec<(Plicity, Lowered)> = Vec::new();
        for ((arg, domain), plicity) in args.iter().zip(plicities) {
            let arg = zonk_solved_term_metas(context, arg);
            let open = unsolved(context, &arg);
            match (plicity, open) {
                // A hidden bound the fit leaves open is what fills an omitted one asked where the goal stands: one it proves is left out, to be filled again where the fit is pasted, and one it does not is a hole written under its mark, so a fit is complete only where every obligation it carries is met.
                (Plicity::Implicit, true) if unproved_bound(context, domain) => {
                    holes += 1;
                    hole_ids.extend(arg.metavars());
                    kept.push((Plicity::Implicit, bound.clone()));
                }
                // Any other hidden slot re-infers on paste, solved or not.
                (Plicity::Implicit | Plicity::Witness, _) => {}
                (Plicity::Explicit, true) => {
                    holes += 1;
                    written = false;
                    hole_ids.extend(arg.metavars());
                    kept.push((Plicity::Explicit, hole.clone()));
                }
                (Plicity::Explicit, false) => {
                    pinned += 1;
                    kept.push((Plicity::Explicit, embed(&arg)));
                }
            }
        }

        // A head whose result is one of its own parameters meets any goal once that parameter is solved to it, so it says something only where its explicit arguments are all written, the parameter then set by them: `List/get(?, i)` fits every goal, and `List/get(names, i)` the goal its list holds, its bound open or not.
        if flex_result && !written {
            return None;
        }

        match outcome {
            Outcome::Converts => {}
            // Undecided on exactly the open slots is the advisory refinement; undecided on anything else — a hidden slot the goal never reached — is a fit nothing distinguishes from a mismatch.
            Outcome::Blocked(goals) => {
                if holes == 0 || flex_result {
                    return None;
                }
                let blockers: BTreeSet<_> = goals
                    .iter()
                    .flat_map(Problem::terms)
                    .flat_map(|term| zonk_solved_term_metas(context, term).metavars())
                    .filter(|id| context.metavar_solution(*id).is_none())
                    .collect();
                if blockers.is_empty() || !blockers.is_subset(&hole_ids) {
                    return None;
                }
            }
            Outcome::Mismatch(_) => return None,
        }

        // An explicit parameter list nothing pinned is an arity, not a suggestion.
        if holes > 0 && pinned == 0 {
            return None;
        }

        // Each argument kept is solved already, and a hole and an open bound are metavariables nothing solves.
        Some((Lowered::apply_marked(head.clone(), kept), holes))
    })
}

/// Pool 1: constructor fits for an inductive goal, and the literal shape for a struct goal.
fn constructor_fits(
    context: &mut Context,
    goal_type: &Term,
    reduced: &Term,
    hole: &Lowered,
    candidates: &mut Vec<Candidate>,
) {
    match &**reduced {
        Subterm::InductType(InductType {
            name,
            params,
            indices,
            ..
        }) => {
            let Some(induct_decl) = context.induct_decl(name) else {
                return;
            };
            let telescope = induct_decl.indices_at(params);
            let tags: Vec<_> = induct_decl
                .constructors()
                .iter()
                .map(|(tag, param)| (tag.clone(), param.plicities().to_vec()))
                .collect();

            // A constructor candidate is spelled as its value-constructor *function* call — the pasteable form. The family is always an authored global; witnesses declare no inductives.
            let Global::Authored(family) = name else {
                return;
            };

            for (tag, plicities) in tags {
                let Some(ctor_telescope) = context
                    .induct_decl(name)
                    .and_then(|decl| decl.instantiate(&tag, params))
                else {
                    continue;
                };
                let mark = context.solution_mark();
                // The case is opened as a written arm's is, its binders assumed, so inversion solves it as it solves the arm: a binder's solution must fit its variable, which is read at the binder's type.
                let (labels, inverted) = context.with_frame(|context| {
                    let (labels, targets) = open_payload(context, ctor_telescope);
                    let inverted =
                        invert_indices(context, Some(&telescope), indices, &targets, &labels);

                    (labels, inverted)
                });
                let candidate = match inverted {
                    Ok(Invert::Solved {
                        variables: solutions,
                        ..
                    }) => {
                        let solutions: BTreeMap<Free, Term> = solutions.into_iter().collect();
                        // Explicit slots only: a pasted candidate re-infers its implicits, exactly as a written one would. A slot inversion left unsolved becomes a hole.
                        let mut holes = 0usize;
                        let payload: Vec<Lowered> = labels
                            .iter()
                            .zip(&plicities)
                            .filter(|(_, plicity)| **plicity == Plicity::Explicit)
                            .map(|(label, _)| match solutions.get(label) {
                                Some(solution) => embed(&zonk_solved_term_metas(context, solution)),
                                None => {
                                    holes += 1;
                                    hole.clone()
                                }
                            })
                            .collect();
                        let constructor =
                            Lowered::written(Global::Authored(family.with(&tag.as_string())));
                        let built = Lowered::apply(constructor, payload);
                        // Inversion *refuses* positions it cannot decide (metavariable-headed or opaque indices), so `Solved` alone is not a fit. A fully-spelled candidate must survive the definitive gate — a sandboxed check against the goal — which is also what makes the paste-and-recheck promise a machine guarantee. A candidate with visible holes is an advisory refinement and rides on `Impossible` filtering alone.
                        if holes > 0 || verifies(context, &built, goal_type) {
                            Some((built, holes))
                        } else {
                            None
                        }
                    }
                    Ok(Invert::Impossible) | Err(_) => None,
                };
                context.rollback_solutions(mark);
                context.end_solutions(mark);

                if let Some((term, holes)) = candidate {
                    candidates.push(Candidate {
                        term,
                        holes,
                        pool: 1,
                    });
                }
            }
        }
        // A struct-typed goal suggests its literal shape, one hole per plain field.
        Subterm::StructType(StructType { name, params, .. }) => {
            if let Some(struct_decl) = context.struct_decl(name) {
                // As its author writes it: a hole per plain field under its name, every hidden one left to the elaborator.
                let labels = plain_labels(struct_decl.fields());
                let holes = labels.len();
                let fields = labels
                    .into_iter()
                    .map(|label| (StructEntry::Field(label), hole.clone()));
                candidates.push(Candidate {
                    term: Lowered::struct_written(*name, params.iter().map(embed), None, fields),
                    holes,
                    pool: 1,
                });
            }
        }
        _ => {}
    }
}

/// Whether the fully-spelled `candidate` checks against `goal_type` in the goal's own scope — already the current frame, its telescope and refinements installed — the definitive fit gate for a hole-free constructor candidate, and what turns the paste-and-recheck promise into a machine guarantee. Runs as an oracle under the goal's refinements, where a candidate that leaves something waiting fits no more than one refused, inside a transaction: every solution the attempt lands is rolled back.
fn verifies(context: &mut Context, candidate: &Lowered, goal_type: &Term) -> bool {
    let mark = context.solution_mark();
    let verdict = context
        .with_oracle(|context| check(context, candidate, goal_type.clone()))
        .is_ok();
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    verdict
}
