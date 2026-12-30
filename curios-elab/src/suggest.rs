//! Candidate suggestions for unsolved written goals — the `? ≈` lines of a goal report.
//!
//! Two families, both computed by machinery elaboration already runs. *Local fits*: a scope binder whose type may stand at the goal type, asked as `check` asks it and with nothing committed, and a constructor the goal's indices admit (the shared `invert_indices` unifier match elaboration runs for omitted arms, here for the opposite verdict). *Application fits*: a function from the goal's scope, the entry module's definitions, the globals the module already references, the bindings its `use` declarations imported, or the module the goal's type is declared in, whose call is accepted at the goal: read as the author's paste of it is, by the inference any call has, with a hole for each explicit argument, so arguments it solves display filled (`mk(3)`). An explicit slot left open is then offered each scope binder in turn, and the first the call may hold is taken — `Eq/sym(h)` for `Eq()(7, k)` from `h : Eq()(k, 7)` — since a lemma's proof argument is never determined by the goal and almost always *is* a hypothesis in scope. Suggestions are observation-only text the compiler re-checks when the author pastes them, so a wrong candidate costs nothing and checking semantics are untouched.
//!
//! A fit is kept only when it says something: a candidate whose head has explicit parameters, none of which the goal pinned or the scope filled, is `Eq/sym(?)` — true of every equation, and an arity rather than a suggestion — so it is dropped. A head whose result is one of its own parameters meets every goal once that parameter is solved to it, so `List/get(?, i)` is dropped too, and such a head is kept only with every explicit argument written. So is one of the module of the goal's type that nothing else brings: with a hole left it says only that the module has it, and with none it is what makes a value of that type out of what is held, `/std/Path/of_str(s)`. And a call left undecided is kept when what it waits for is exactly the explicit slots still open: `Eq/cong(?, ih)` has its hypothesis placed and its function genuinely unknown, which is the refinement a reader wants, where the same hole-free candidate would have had to convert outright. Pool 1 admits a holed constructor on the same reasoning.
//!
//! Every attempt is asked as a report asks ([`Context::asking`]), its solutions rolled back, and a hit is materialized (committed solutions spliced) *before* rollback — the pinned values the display shows would otherwise die with the transaction. Any error skips its candidate: the pass is infallible. The calls read are capped at [`ATTEMPTS`] per goal, a name whose result is another type's being passed over before one is ([`asked_by`]), and the rendered list at [`CANDIDATES`], ranked complete-first, then fewest holes, then pool order.
//!
//! A candidate spells only explicit arguments — hidden slots re-infer when the author pastes it, exactly as they would when writing it by hand — save a hidden bound the fit leaves open that what fills an omitted one does not prove where the goal stands, written `@?` as a hole of its own, so a complete fit carries no obligation its paste would be refused for; with one shared hole, a metavariable nothing solves and a report prints `?`, standing in for each explicit slot the attempt left unsolved. A hole-free constructor fit must additionally survive [`verifies`], a sandboxed oracle check in the goal's own scope, because index inversion refuses positions it cannot decide and `Solved` alone is not a fit; an application fit is that check, of the call itself. Either way the paste-and-recheck promise is a machine guarantee. Representation privacy is deliberately not consulted: a candidate for a sealed type outside its module simply fails the author's re-check.
//!
//! A goal that is a bound — one at a proposition — is answered by what would have filled it had it been left out (`answered`): its reduct's one inhabitant, then the procedure that proves a bound from the facts in scope ([`crate::entail`]), in the same sandbox. A bound that holds is offered as `prove()`, the library's door to that procedure, which asks it again where the fit is pasted, and the report names the facts in scope beside it; the proof the procedure wrote is no fit, since it need not read back. A bound refused keeps the procedure's refusal for the report, which then says beside the goal what it says beside an omitted bound.
//!
//! The whole pass runs under the goal's own scope — its birth telescope assumed into a frame — because the report runs on the bare context after elaboration, and a metavariable minted there is born closed: a solution mentioning a scope binder (`mk(k)` against `Eq()(k, k)`) then fails the solver's scope check and the fit silently postpones. Under the frame the fit's metavariables carry the telescope as their birth context, so the same solution inverts. Without it, only a closed goal would see an application fit — which is every goal outside a function body, and almost no goal in a proof.

use {
    super::{
        Answer, Context, Entailed, Error, Expectation, HeldFrames, MetaEntry, Mode, Outcome,
        Trivial, called_at, check, elaborate, entail, facts_in_scope, is_prop, open_payload,
        plain_labels, reduce_with, subsume_outcome, trivially_inhabited, zonk_solved_term_metas,
    },
    curios_common::Plicity,
    curios_core::{
        Apply, Build, Entrypoint, Free, Global, HeadKey, InductType, Item, MetavarId, StructType,
        Subterm, Term,
    },
    curios_rules::{Invert, invert_indices},
    curios_surface::{Lowered, StructEntry, embed},
    std::collections::{BTreeMap, BTreeSet, HashMap, HashSet},
};

/// The rendered candidate cap per goal.
const CANDIDATES: usize = 3;

/// The calls read per goal across the application-fit pools, at most: a bound on error-path work, not a completeness promise. A name passed over for its result ([`asked_by`]) has had no call read, so what a program imports beside what could answer the goal takes nothing from what could.
const ATTEMPTS: usize = 128;

/// The rank of what the module of the goal's type declares and no other pool holds: the last among fits as complete, after every one of a name its reader has at hand.
const BESIDE: usize = 6;

/// What a goal's report offers: the candidates that fit it, and — where the goal is a bound — what the procedure that would have filled it says of it.
pub struct Suggestions {
    pub candidates: Vec<Lowered>,
    pub answer: Option<Answer>,
}

/// A found fit: the display term, its residual hole count, and its pool rank (scope values, constructors, scope functions, module definitions, referenced globals, imported bindings, and what else the module of the goal's type declares — in that order).
struct Candidate {
    term: Lowered,
    holes: usize,
    pool: usize,
}

/// Suggest candidates for one unsolved goal, from its birth record (the frozen `telescope`, the `refinements` of the arms it was written in, and the expected `goal_type`), the unit's items as they elaborated and a program's entry (the application-fit pools), and the goal's owning definition (excluded from those pools: suggesting the definition a goal sits inside would be circular for a plain `def`). Deterministic and never failing; an attempt that errors contributes nothing.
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
        let reached = reached_by_name(context, telescope);
        let telescope = telescope
            .iter()
            .filter(|(name, _)| reached.contains(name))
            .cloned()
            .collect::<Vec<_>>();
        suggest_in_scope(context, &telescope, goal_type, written, entry, owner)
    })
}

/// The binders of `telescope` a name written past the last of them reaches: each that has one, but where a later binder took it. A local that stands for a member of a recursion is reached as the declaration it is, by a path no binder takes, where its reader writes one ([`Context::reader_writes`]).
pub fn reached_by_name<'t>(
    context: &Context,
    telescope: impl IntoIterator<Item = &'t (Free, Term)>,
) -> HashSet<Free> {
    let mut reached = HashSet::new();
    let mut named = HashMap::new();
    for (name, _) in telescope {
        // What a function elaboration wrote takes is written by no reader, and takes no name from one.
        if context.handed(name).is_some() {
            continue;
        }
        match context.member_named(name) {
            Some(member) => {
                if context.reader_writes(member) {
                    reached.insert(*name);
                }
            }
            None => {
                if let Some(hint) = name.hint_symbol() {
                    named.insert(hint, *name);
                }
            }
        }
    }
    reached.extend(named.into_values());

    reached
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
        let door = Global::Authored(door.authored());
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
    let reduced = reduce_with(context, goal_type).ok();
    if let Some(reduced) = &reduced {
        constructor_fits(
            context,
            telescope,
            goal_type,
            reduced,
            &hole,
            &bound,
            &mut candidates,
        );
    }
    // What makes a value of the type is asked for only where no value in scope stands at the goal as it is: past one, `/std/Str/to_lower(s)` says of a text held only that there are functions of a text.
    let made = candidates.iter().all(|candidate| candidate.pool != 0);
    let family = match reduced.as_deref() {
        Some(
            Subterm::InductType(InductType { name, .. })
            | Subterm::StructType(StructType { name, .. }),
        ) if made => Some(*name),
        _ => None,
    };

    // Pools 2–6 — application fits: scope binders with function types, then the module's own definitions, then the globals its items reference, then the bindings its `use` declarations imported, then what else the module of the goal's type declares. The imports are tried last so the attempt cap truncates them first: a program imports far more than it mentions.
    let mut heads = telescope
        .iter()
        .map(|(name, _)| (2, Lowered::free_var(name)))
        .collect::<Vec<_>>();
    // A member of the recursion the goal stands in is in the scope already, and is written as the declaration it is.
    let members = telescope
        .iter()
        .filter_map(|(name, _)| context.member_named(name).copied())
        .collect::<BTreeSet<_>>();
    for (pool, name) in module_pool(context, written, entry, owner, family.as_ref()) {
        // A fit is pasted as it is written, so a declaration its reader writes by no name is offered in none.
        if !members.contains(&name) && context.reader_writes(&name) {
            heads.push((pool, Lowered::written(name)));
        }
    }
    let mut attempts = 0usize;
    for (pool, head) in heads {
        if attempts == ATTEMPTS {
            break;
        }
        let Some(mut asked) = asked_by(context, &head, reduced.as_ref()) else {
            continue;
        };
        asked.wholly |= pool == BESIDE;
        attempts += 1;
        let fit = apply_fit(context, telescope, &head, &asked, goal_type, &hole, &bound);
        if let Some((term, holes)) = fit {
            candidates.push(Candidate { term, holes, pool });
        }
    }

    // Complete fits first, then fewest holes, then pool order; discovery order breaks the remaining ties (the sort is stable). Structural dedup follows: a referenced global can rediscover a constructor the local pass already found. Where the bound holds, `True/qed()` — the library's name for a proof of what computes, found as a referenced global — is seen already: `prove()` stands for it.
    candidates.sort_by_key(|candidate| (candidate.holes, candidate.pool));
    let mut seen: Vec<Lowered> = Vec::new();
    if holds {
        let qed = Global::Authored(context.syntax().proof.true_qed.authored());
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

/// What would have filled the goal says of it, where the goal is a bound: one at a proposition, asked as an omitted one is filled — its reduct's one inhabitant, then the procedure that proves a bound from the facts in scope — with nothing committed. That it holds, with the facts in scope a report names beside it, or the procedure's refusal; `None` where the goal is no proposition, or one the procedure reads nothing in and nothing proves.
pub fn answered(context: &mut Context, goal_type: &Term) -> Option<Answer> {
    if !matches!(is_prop(context, goal_type), Ok(true)) {
        return None;
    }
    let answer = context.retracting(|context| {
        if let Trivial::Reduct(reduced) = trivially_inhabited(context, goal_type)? {
            match entail(context, goal_type, &reduced)? {
                Entailed::Proved(_) => {}
                Entailed::Refused(refused) if !refused.is_silent() => {
                    return Ok(Some(Answer::Refused(refused)));
                }
                Entailed::Refused(_) => return Ok(None),
            }
        }
        Ok::<_, Error>(Some(Answer::Follows(facts_in_scope(context)?)))
    });

    answer.ok().flatten()
}

/// Pools 3 to 6: the unit's own definitions, then every other global its items reference, then every binding in scope of the owning definition through a `use` that neither earlier pool holds, each a name the context holds a type for, then what else the units in scope hold in the module of `family`, the goal's type ([`Context::in_module_of`]). The goal's owning definition is excluded.
///
/// `family` is `None` for a type no declaration names, an intrinsic's or a function's, which stands in no module. One the unit itself declares brings nothing: what stands beside it is among the unit's own definitions.
///
/// `written` is read for the names it declares and the names its terms mention, never for a type: an item that wrote a goal is among them as it elaborated, in a state of its own, and its type is the context's to give, as every other item's is ([`Context::publish_held`]).
fn module_pool(
    context: &mut Context,
    written: &[Item],
    entry: Option<&Entrypoint>,
    owner: Option<&Global>,
    family: Option<&Global>,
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

    // The imports in scope where the goal's definition was written — not the unit's, since `use` binds from its own position to the end of its body, and a pool holds what its reader has at hand there. A fit above its import would compile, spelled by its absolute path, as one out of any module of the library would, and none of those is offered. A global imported twice in one scope is tried once, and each in the order of their paths, so the order the `use` lines are written in decides nothing.
    let imported = context
        .imports()
        .in_scope_at(owner)
        .map(|import| import.global)
        .filter(|global| {
            !own.contains(global) && !referenced.contains(global) && Some(global) != owner
        })
        .collect::<BTreeSet<_>>();
    for global in &imported {
        if context.declared_type(global).is_some() {
            pool.push((5, *global));
        }
    }

    // The module of the goal's type is a few names, and they are what makes a value of it, so they are tried ahead of the others, each at the rank it has: the attempt cap leaves them in however many names the unit declares and imports.
    let beside = family
        .map(|family| context.in_module_of(family))
        .iter()
        .flat_map(|beside| beside.scope.iter().copied())
        .collect::<BTreeSet<_>>();
    for global in &beside {
        if !referenced.contains(global) && !imported.contains(global) {
            pool.push((BESIDE, *global));
        }
    }
    pool.sort_by_key(|(_, global)| !beside.contains(global));

    pool
}

/// Whether a term of type `type_` may stand where `goal_type` is wanted, with nothing committed: what `check` would say of it, so a candidate that fits by subsumption — a predicate where a family into `Type` is wanted — is offered.
fn fits(context: &mut Context, type_: &Term, goal_type: &Term) -> bool {
    let outcome =
        context.asking_comparison(|context| subsume_outcome(context, type_, goal_type, None, None));

    matches!(outcome, Ok(Outcome::Converts))
}

/// What the head of a call asks of it.
struct Asked {
    /// The marks of its slots, in order.
    marks: Vec<Plicity>,
    /// Whether it says something only with its explicit arguments all written. So it is where its result is one of its own parameters, applied or not, as `subst`'s `P(y)` is and `List/get`'s `T`: such a call meets any goal once that parameter is solved to it, and the parameter is then set by them. A family's node, `Eq(@B)(f(x), f(y))`, is no parameter's, and the arguments it holds are arguments like any other.
    wholly: bool,
}

/// What a call of `head` is asked for, where `head` is a function whose result could stand at `goal`, the goal's type weak-head normal, by what the two are headed by ([`former_of`]). A result still open at its head, as a parameter's or a bound's is, could stand at any.
fn asked_by(context: &mut Context, head: &Lowered, goal: Option<&Term>) -> Option<Asked> {
    let asked = context.asking(|context| {
        context.with_frame(|context| {
            let (called, type_) = elaborate(context, head, Mode::Infer)?;
            let function = called_at(context, &called, &type_)?;
            let (parameters, result) =
                function
                    .telescope
                    .walk_producing::<_, Error>(|_, hint, domain| {
                        let parameter = context.fresh(hint);
                        context.assume(&parameter, &domain);

                        Ok(Term::free_var(&parameter))
                    })?;
            let mut spine = &result;
            while let Subterm::Apply(Apply { head, .. }) = &**spine {
                spine = head;
            }
            let wholly = parameters.contains(spine);
            let answered = former_of(&reduce_with(context, &result)?);
            let apart = goal
                .and_then(former_of)
                .zip(answered)
                .is_some_and(|(goal, answered)| goal != answered);

            Ok((!apart).then(|| Asked {
                marks: function.plicities(),
                wholly,
            }))
        })
    });

    asked.ok().flatten()
}

/// What a type is headed by.
#[derive(PartialEq)]
enum Former {
    Sort,
    Function,
    Keyed(HeadKey),
}

/// What `type_`, weak-head normal, is headed by: `None` where its head is open, a parameter or a call that waits on one. No two types of two formers are one.
fn former_of(type_: &Term) -> Option<Former> {
    match &**type_ {
        Subterm::Sort(_) => Some(Former::Sort),
        Subterm::FuncType(_) => Some(Former::Function),
        _ => HeadKey::of_whnf(type_).map(Former::Keyed),
    }
}

/// A call as elaboration read it, every solution it came to spelled in what it holds.
struct Read {
    /// Its arguments, in order, each under its mark.
    arguments: Vec<(Plicity, Argued)>,
    /// The metavariables its terms still wait on to be held to their types.
    waiting: BTreeSet<MetavarId>,
}

/// What stands in a slot of a call read ([`Read`]).
enum Argued {
    /// An explicit argument, given or solved.
    Given(Term),
    /// An explicit argument with a part nothing solved.
    Open(BTreeSet<MetavarId>),
    /// A hidden bound nothing proves where the goal stands.
    Owed,
    /// Any other hidden argument, which is left to elaboration, and whether elaboration filled it.
    Hidden { filled: bool },
}

impl Read {
    /// Whether the call is decided, but for what its open arguments are still to say.
    fn is_decided(&self) -> bool {
        self.waiting.iter().all(|id| {
            self.arguments
                .iter()
                .any(|(_, argued)| matches!(argued, Argued::Open(open) if open.contains(id)))
        })
    }
}

/// The call of `head` with `given` as its explicit arguments, a hole where there is none, read as the author's paste of it is: checked at `goal_type`, or with nothing expected of it where there is none. `None` where it is refused. Nothing of the reading is left behind.
fn read_call(
    context: &mut Context,
    head: &Lowered,
    asked: &Asked,
    given: &[Option<Free>],
    goal_type: Option<&Term>,
) -> Option<Read> {
    let holes = given
        .iter()
        .map(|_| context.mint_metavar())
        .collect::<Vec<_>>();
    let explicit = given.iter().zip(&holes).map(|(given, hole)| match given {
        Some(name) => Lowered::free_var(name),
        None => Lowered::hole(*hole),
    });
    let call = Lowered::apply(head.clone(), explicit.collect::<Vec<_>>());
    let mode = match goal_type {
        Some(goal_type) => Mode::Check(Expectation::own(goal_type.clone())),
        None => Mode::Infer,
    };

    let mut read = None;
    let verdict = context.asking(|context| {
        let (call, _) = elaborate(context, &call, mode)?;
        read = Some(as_read(context, asked, given, &holes, &call));

        Ok(())
    });

    match verdict {
        Err(error) if !error.is_undecided() => None,
        Ok(()) | Err(_) => read,
    }
}

/// [`Read`] of `call`, just elaborated, of `given` as its explicit arguments and `holes` where there is none.
fn as_read(
    context: &Context,
    asked: &Asked,
    given: &[Option<Free>],
    holes: &[MetavarId],
    call: &Term,
) -> Read {
    let mut explicit = given.iter().zip(holes);
    let arguments = asked
        .marks
        .iter()
        .enumerate()
        .map(|(slot, mark)| {
            let argued = match mark {
                Plicity::Explicit => {
                    let (given, hole) = explicit.next().expect("an explicit slot is given a place");
                    match given {
                        Some(name) => Argued::Given(Term::free_var(name)),
                        None => solved(context, *hole),
                    }
                }
                Plicity::Implicit | Plicity::Witness => hidden(context, call, slot),
            };

            (*mark, argued)
        })
        .collect();
    Read {
        arguments,
        waiting: context.own_terms_wait_on(),
    }
}

/// What the hole `hole`, born where the goal stands, was solved to there.
fn solved(context: &Context, hole: MetavarId) -> Argued {
    let Some(solution) = context.metavar_solution(hole) else {
        return Argued::Open(BTreeSet::from([hole]));
    };
    let solution = zonk_solved_term_metas(context, solution);
    let open = solution.metavars();

    match open.is_empty() {
        true => Argued::Given(solution),
        false => Argued::Open(open),
    }
}

/// What stands at the hidden slot `slot` of `call`. A former of `/sys` is elaborated to its node, which has no hidden slot.
fn hidden(context: &Context, call: &Term, slot: usize) -> Argued {
    let Subterm::Apply(Apply { arguments, .. }) = &**call else {
        return Argued::Hidden { filled: true };
    };
    let argument = &arguments[slot].term;
    if let Subterm::Metavar(metavar) = &**argument
        && context.metavar_solution(metavar.id).is_none()
        && context
            .metavar_entry(metavar.id)
            .is_some_and(MetaEntry::proposition)
    {
        return Argued::Owed;
    }

    Argued::Hidden {
        filled: !context.any_unsolved([argument]),
    }
}

/// One application attempt: the call of `head`, read as the author's paste of it is ([`read_call`]). Every explicit argument is a hole at first, so what the goal pins it pins: `mk(3)` against `Eq()(3, 3)` with a `k : Nat` in scope stays `mk(3)`, not `mk(k)`. Each explicit slot the goal left open, in slot order, is then offered the scope's binders, in binding order, and takes the first that fits: one the call holds with nothing left waiting, read at the goal or, where the goal waits for a slot still open, with nothing expected of it, and with which a call decided without it is still decided. A later hypothesis that would also have fit is not a second candidate, since the cap is three lines and the reader can see the scope.
///
/// Answers the candidate with its hole count where the call is decided but for its holes. Its hidden slots are left out, to be filled again on paste, but a bound nothing proves where the goal stands, which spells `bound`; an open explicit slot spells the shared `hole`, which holds a hidden one's place as `@_`. `asked` is what the head asks of a call ([`asked_by`]).
fn apply_fit(
    context: &mut Context,
    telescope: &[(Free, Term)],
    head: &Lowered,
    asked: &Asked,
    goal_type: &Term,
    hole: &Lowered,
    bound: &Lowered,
) -> Option<(Lowered, usize)> {
    let explicit = asked
        .marks
        .iter()
        .filter(|mark| **mark == Plicity::Explicit)
        .count();
    let mut given = vec![None; explicit];
    let mut read = read_call(context, head, asked, &given, Some(goal_type))?;
    for slot in 0..explicit {
        let mut arguments = read
            .arguments
            .iter()
            .filter(|(mark, _)| *mark == Plicity::Explicit);
        if !matches!(arguments.nth(slot), Some((_, Argued::Open(_)))) {
            continue;
        }
        for (name, _) in telescope {
            given[slot] = Some(*name);
            if let Some(placed) = read_call(context, head, asked, &given, Some(goal_type))
                && (placed.is_decided() || !read.is_decided())
                && (placed.waiting.is_empty()
                    || read_call(context, head, asked, &given, None)
                        .is_some_and(|alone| alone.waiting.is_empty()))
            {
                read = placed;
                break;
            }
            given[slot] = None;
        }
    }

    // Undecided on exactly the open slots is the advisory refinement; undecided on anything else, a hidden slot the goal never reached, is a fit nothing distinguishes from a mismatch.
    if !read.is_decided() {
        return None;
    }

    let mut holes = 0usize;
    let mut written = 0usize;
    let mut unfilled = false;
    let mut kept = Vec::new();
    // Read from the last: a hidden argument left out holds its place where one of its run is written after it, since the hidden ones written are the first of their run.
    let mut holds_place = false;
    for (mark, argued) in read.arguments.iter().rev() {
        let argument = match argued {
            Argued::Given(argument) => {
                written += 1;
                holds_place = false;
                embed(argument)
            }
            Argued::Open(_) => {
                holes += 1;
                holds_place = false;
                hole.clone()
            }
            Argued::Owed => {
                holes += 1;
                holds_place = true;
                bound.clone()
            }
            Argued::Hidden { filled } => {
                unfilled |= !filled;
                if !holds_place {
                    continue;
                }
                hole.clone()
            }
        };
        kept.push((*mark, argument));
    }
    kept.reverse();
    // Where every argument is written, nothing the author adds fills a hidden one elaboration did not.
    if holes == 0 && unfilled {
        return None;
    }
    if asked.wholly && (written < explicit || !read.waiting.is_empty()) {
        return None;
    }

    // An explicit parameter list nothing pinned is an arity, not a suggestion.
    if holes > 0 && written == 0 {
        return None;
    }

    Some((Lowered::apply_marked(head.clone(), kept), holes))
}

/// Pool 1: constructor fits for an inductive goal, and the literal shape for a struct goal. A constructor inversion leaves a hole in, or the gate refuses, as it does one whose bound nothing proves there, is read as any call is too ([`apply_fit`]), which reads a record as its fields and writes `bound` where a bound is owed: of the two, the fit with fewer holes. Such a hole is filled by what the goal says of it and by nothing of the scope, which says nothing of it.
fn constructor_fits(
    context: &mut Context,
    scope: &[(Free, Term)],
    goal_type: &Term,
    reduced: &Term,
    hole: &Lowered,
    bound: &Lowered,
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
                let (left, inverted) = context.retracting(|context| {
                    // The case is opened as a written arm's is, its binders assumed, so inversion solves it as it solves the arm: a binder's solution must fit its variable, which is read at the binder's type.
                    let (labels, targets, inverted) = context.with_frame(|context| {
                        let (labels, targets) = open_payload(context, ctor_telescope);
                        let inverted =
                            invert_indices(context, Some(&telescope), indices, &targets, &labels);

                        (labels, targets, inverted)
                    });
                    let mut left = None;
                    let inverted = match inverted {
                        Ok(Invert::Solved(solved)) => {
                            let solutions: BTreeMap<Free, Term> =
                                solved.solutions.into_iter().collect();
                            // An index the constructor states as a payload alone is that payload, as the goal spells it: inversion reads it reduced, and a call of the constructor, which the later pools try, is solved to the goal's spelling.
                            let spelled = |label: &Free| {
                                targets
                                    .iter()
                                    .position(|target| *target == Term::free_var(label))
                                    .map(|at| &indices[at])
                            };
                            // Explicit slots only: a pasted candidate re-infers its implicits, exactly as a written one would. A slot inversion left unsolved becomes a hole.
                            let mut holes = 0usize;
                            let payload: Vec<Lowered> = labels
                                .iter()
                                .zip(&plicities)
                                .filter(|(_, plicity)| **plicity == Plicity::Explicit)
                                .map(|(label, _)| match solutions.get(label) {
                                    Some(solution) => embed(&zonk_solved_term_metas(
                                        context,
                                        spelled(label).unwrap_or(solution),
                                    )),
                                    None => {
                                        holes += 1;
                                        hole.clone()
                                    }
                                })
                                .collect();
                            let constructor =
                                Lowered::written(Global::Authored(family.member(&tag.as_string())));
                            let built = Lowered::apply(constructor.clone(), payload);
                            // Inversion *refuses* positions it cannot decide (metavariable-headed or opaque indices), so `Solved` alone is not a fit. A fully-spelled candidate must survive the definitive gate — a sandboxed check against the goal — which is also what makes the paste-and-recheck promise a machine guarantee. A candidate with visible holes is an advisory refinement and rides on `Impossible` filtering alone.
                            let whole = holes == 0;
                            let fits = !whole || verifies(context, &built, goal_type);
                            if !whole || !fits {
                                let scope = if whole { scope } else { &[] };
                                left = Some((constructor, scope));
                            }
                            fits.then_some((built, holes))
                        }
                        Ok(Invert::Impossible) | Err(_) => None,
                    };

                    (left, inverted)
                });

                let applied = left.and_then(|(head, scope)| {
                    let asked = asked_by(context, &head, Some(reduced))?;

                    apply_fit(context, scope, &head, &asked, goal_type, hole, bound)
                });
                let candidate = [inverted, applied]
                    .into_iter()
                    .flatten()
                    .min_by_key(|(_, holes)| *holes);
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

/// Whether the fully-spelled `candidate` checks against `goal_type` in the goal's own scope — already the current frame, its telescope and refinements installed — the definitive fit gate for a hole-free constructor candidate, and what turns the paste-and-recheck promise into a machine guarantee. Asked as a report asks, so a candidate that leaves something waiting fits no more than one refused, and nothing of the attempt is left behind. A bound the prover refuses is a hole nothing waits on, which no question that asks only what waits is told of, so the term is read for one ([`Context::leaves_open`]), but where the goal's own type is still open, whose holes the term then has.
fn verifies(context: &mut Context, candidate: &Lowered, goal_type: &Term) -> bool {
    context
        .asking(|context| {
            let term = check(context, candidate, goal_type.clone())?;

            Ok(!context.leaves_open(&term)? || context.any_unsolved([goal_type]))
        })
        .is_ok_and(|whole| whole)
}
