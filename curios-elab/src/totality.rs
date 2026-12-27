//! The elaborator's driver for the shared size-change totality analysis.
//!
//! The analysis itself lives in `curios-analysis/src/totality.rs` (see that module for the size-change principle and its rationale) and is run by both checkers; what belongs here is the driving, a declaration at a time as each is published: classifying its definitions against the group verdicts, with the partiality of what they mention folded in, and seeding the two erased-half obligations — type totality from its written type positions, proof totality from the proof positions its elaboration recorded.
//!
//! Rejection is a **classification, not an error**. `/std/Json/decode`'s parsers are nullary and productive; none passes this check and none needs to. They stay usable everywhere erasure keeps them. Only [`crate::check_type_totality`] and [`crate::check_proof_totality`] turn a `Partial` classification into a rejection, and only for the positions that erase.

mod reach;
use reach::*;

#[cfg(test)]
mod tests;

use {
    super::{
        Binders, Cause, Context, ErasedSite, Error, Followed, Hop, Opened, SettledPlace, ZonkPass,
        declared_quality, is_proof_in, pending, proof_position, reduce_forced,
        zonk_solved_term_metas,
    },
    curios_analysis::{
        Erased, Undescended, blocker, codomain, group_totality, reached_as_reduced, undescended,
        yields_a_sort_where,
    },
    curios_common::strongly_connected,
    curios_core::{
        Definition, Definitions, Enter, Extent, Free, Global, Item, MetavarId, Probe, Quality,
        RecGroup, RecMember, Subterm, Term, Totality,
    },
    curios_tracing::{profile, sample},
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        ops::ControlFlow,
        rc::Rc,
    },
};

/// The verdict of each definition of one item ([`verdicts`]).
struct Verdicts {
    /// Each one's totality, and `None` for one whose verdict waits on a goal.
    totalities: BTreeMap<Global, Option<Totality>>,
    /// What raised each verdict to `Partial` by reaching, as it was raised: a definition filed not known to terminate before it, so the reasons a report follows end.
    reached: BTreeMap<Global, Global>,
}

/// The verdict of each of `definitions`, one item's, whose own recursion comes to `group`, by the declarations `named` gives of each.
///
/// One is `Unfounded` where the recursion does not descend, and short of that `Partial` where it names anything not known to terminate, a sibling among them. Short of both it waits where it names one whose verdict waits, since what fills the goal may not terminate; one that is partial already is so whatever fills it. Everything named outside the item has finished, so each such name has a verdict or waits, and the siblings are iterated, since each may name the others.
fn verdicts(
    context: &Context,
    definitions: &[Definition],
    group: Totality,
    named: impl Fn(&Definition) -> BTreeSet<Global>,
) -> Result<Verdicts, Error> {
    let own = definitions
        .iter()
        .map(|definition| definition.name)
        .collect::<BTreeSet<_>>();
    let unfounded = !group.is_total();
    let mut totalities = BTreeMap::new();
    let mut reached = BTreeMap::new();
    let mut mentions = Vec::with_capacity(definitions.len());
    for definition in definitions {
        let named = named(definition);
        let (mut partial, mut waits) = (false, false);
        for name in named.difference(&own) {
            match context.definition_totality(name)? {
                Some(totality) if totality.is_total() => {}
                Some(_) => {
                    partial = true;
                    break;
                }
                None => waits = true,
            }
        }
        if !unfounded && partial {
            let not_total = |name: &Global| {
                !own.contains(name)
                    && context
                        .filed_totality(name)
                        .is_some_and(|totality| !totality.is_total())
            };
            reached.extend(first_written(definition, not_total).map(|to| (definition.name, to)));
        }
        let totality = match (unfounded, partial, waits) {
            (true, _, _) => Some(Totality::Unfounded),
            (false, true, _) => Some(Totality::Partial),
            (false, false, true) => None,
            (false, false, false) => Some(Totality::Total),
        };
        totalities.insert(definition.name, totality);
        mentions.push((definition, named));
    }
    loop {
        let mut changed = false;
        for (definition, named) in &mentions {
            let held = totalities[&definition.name];
            let not_total = |other: &Global| {
                totalities
                    .get(other)
                    .is_some_and(|other| other.is_some_and(|other| !other.is_total()))
            };
            let waits = |other: &Global| totalities.get(other).is_some_and(Option::is_none);
            // A sibling not known to terminate raises a verdict short of `Partial`, and one that waits a verdict that does not yet.
            let short = held.is_none_or(Totality::is_total);
            let raised = if short && named.iter().any(not_total) {
                let to = first_written(definition, not_total);
                reached.extend(to.map(|to| (definition.name, to)));
                Some(Totality::Partial)
            } else if short && held.is_some() && named.iter().any(waits) {
                None
            } else {
                continue;
            };
            totalities.insert(definition.name, raised);
            changed = true;
        }
        if !changed {
            break;
        }
    }

    Ok(Verdicts {
        totalities,
        reached,
    })
}

/// Record a verdict of each of `definitions`, one item's, as it is defined, `group` being what its recursion comes to, by the rule [`classify_totality`] states, a proof by its mentions, since nothing has marked it yet: what the rest of the item's elaboration reads it by, so a bound that names one is refused by name before it is reduced. The verdict every other declaration reads is the one [`classify_totality`] records as the item is published.
///
/// All at once, since each may name the others: taken one after another, one would be read before it had a verdict.
pub fn record_definition_totalities(
    context: &mut Context,
    definitions: &[Definition],
    group: Totality,
) -> Result<(), Error> {
    let Verdicts { totalities, .. } = verdicts(context, definitions, group, Definition::mentions)?;
    for (name, totality) in totalities {
        context.file_totality(&name, totality);
    }

    Ok(())
}

/// Where `term` names `name`: the first occurrence that kept a position, outermost first, each node of its graph visited once, and the term's own position where no occurrence kept one. An occurrence at universe levels is its instance, which carries the position the name was written at.
///
/// Where a totality refusal is placed: at the name it blames, which the reader can change, rather than at the whole of the position that reaches it.
fn occurrence(term: &Term, name: &Global) -> Option<Extent> {
    let found = term.try_walk(
        &mut HashSet::new(),
        |seen: &mut HashSet<Term>, term| {
            let named = match &**term {
                Subterm::Instance(instance) => Some(instance.name),
                _ => None,
            };
            match (named, term.extent()) {
                (Some(named), Some(extent)) if named == *name => ControlFlow::Break(extent),
                _ if seen.insert(term.clone()) => ControlFlow::Continue(Enter::Descend),
                _ => ControlFlow::Continue(Enter::Skip(())),
            }
        },
        |_, _, _| (),
    );

    match found {
        ControlFlow::Break(extent) => Some(extent),
        ControlFlow::Continue(()) => term.extent(),
    }
}

/// The refusal of a position erasure deletes, `site`, that reaches `offender`, a definition not known to terminate: in erasure's words where `offender` is a value that reads itself outside a lambda ([`reads_itself`]), since what it breaks is that rule, and as not known to terminate otherwise, followed to why by what each definition's record says ([`followed`]). Placed by the caller at the read that reaches it, beside the declaration's note.
fn reaching(context: &Context, erased: Erased, site: ErasedSite, offender: Global) -> Error {
    match reads_itself(context, &offender) {
        true => Error::EvaluationCycle {
            members: vec![offender],
        },
        false => Error::PartialInErasedPosition {
            erased,
            site,
            followed: Box::new(followed(context, offender)),
        },
    }
}

/// Why `offender`, a definition not known to terminate, is not, as the records of the definitions it reaches say ([`Cause`]): each reaching the next, to what the last writes that may not return.
fn followed(context: &Context, offender: Global) -> Followed {
    let mut hops = Vec::new();
    let mut name = offender;
    loop {
        match context.definition_cause(&name) {
            Some(Cause::Reaches { name: to, at }) => {
                hops.push(Hop {
                    from: name,
                    to: *to,
                    at: *at,
                });
                name = *to;
            }
            Some(Cause::Diverges(divergence)) => {
                return Followed {
                    offender: Some(offender),
                    hops,
                    divergence: Some(divergence.clone()),
                };
            }
            None => {
                return Followed {
                    offender: Some(offender),
                    hops,
                    divergence: None,
                };
            }
        }
    }
}

/// Why `group`, which does not descend, does not, through the member `through` names where it names one ([`undescended`]): `None` where the budget is spent first.
pub fn circuit_through(
    context: &mut Context,
    group: &RecGroup,
    through: Option<usize>,
) -> Option<Undescended> {
    undescended(context, group, &[through])
        .ok()
        .flatten()
        .and_then(|mut circuits| circuits.pop())
}

/// Whether `name` reads itself outside a lambda: what evaluating it evaluates before it is initialized. Not where it reads itself only under a lambda, a function's body among them, where it is computed the first time it is read.
fn reads_itself(context: &Context, name: &Global) -> bool {
    let Some(term) = context.declaration_term(name).cloned() else {
        return false;
    };
    let found = term.try_walk(
        &mut HashSet::new(),
        |seen: &mut HashSet<Term>, term| match &**term {
            Subterm::Func(_) => ControlFlow::Continue(Enter::Skip(())),
            Subterm::Instance(instance) if instance.name == *name => ControlFlow::Break(()),
            _ if seen.insert(term.clone()) => ControlFlow::Continue(Enter::Descend),
            _ => ControlFlow::Continue(Enter::Skip(())),
        },
        |_, _, _| (),
    );

    found.is_break()
}

/// The first declaration `term` references that is filed as not total, first as written ([`Term::first_declaration`]): the name a bound's refusal is re-read by. One whose verdict waits on a goal is blamed for nothing.
fn partial_offender(context: &Context, term: &Term) -> Option<Global> {
    term.first_declaration(|name| {
        context
            .filed_totality(name)
            .is_some_and(|totality| !totality.is_total())
    })
}

/// An exhausted discharge of `proposition`, re-reported by the partial definition it names when it names one, and the exhaustion itself otherwise: a bound whose subject reaches a definition not known to terminate is refused by that name, as [`bound_over_a_loop`] refuses one a discharge stopped short of. The obligation is `documentation/design/soundness/totality-of-the-erased-program.md`'s.
pub fn exhausted_bound(
    context: &Context,
    error: Error,
    proposition: &Term,
    site: ErasedSite,
) -> Error {
    match (&error, partial_offender(context, proposition)) {
        (Error::ReduceExhausted { .. } | Error::ConvertExhausted { .. }, Some(offender)) => {
            reaching(context, Erased::Proof, site, offender)
        }
        _ => error,
    }
}

/// A bound no proof discharged, refused by the definition not known to terminate that its reduct `reduced` still names, where it names one.
///
/// No checker unfolds a definition whose recursion does not descend, so a bound over one is decided by none, whether or not the definition would have returned at that input, and what proves it is a fact in scope that states it. It is refused so once the search has refused it and neither it nor its scope waits on a metavariable, which a fact may be stated of. A bound whose reduction carried it past every such definition is reported as the undischarged bound it is.
pub fn bound_over_a_loop(context: &Context, reduced: &Term, site: ErasedSite) -> Option<Error> {
    partial_offender(context, reduced)
        .map(|offender| reaching(context, Erased::Proof, site, offender))
}

/// Classify a published item and record each of its definitions' verdict, the one every other declaration reads and the one the unit files ([`crate::Classified::totality`]), with why one is not total ([`crate::Classified::cause`]): the first definition not known to terminate it reaches, as its verdict was raised by it, or what it writes that may not return, the circuit of the group that does not descend.
///
/// The item's own recursion is one verdict: where its group does not descend, every definition it holds is `Unfounded`, a sibling reaching the loop by the name of the member it calls. Short of that, a definition is `Partial` if it is closed over anything not known to terminate ([`Definition::closed_over`]): everything it mentions, and nothing for a proof, which its own check answers for unless it `refused` the item. That is a transitive closure, and it is what makes the verdict a usable summary across declarations and across units: "this definition is partial" means something partial is in its closure, so a value mentioning it inherits the same.
///
/// Runs as the item is published, where its terms are final and meta-free, so no metavariable can be solved to a partial term after the fact. Everything the item mentions outside itself has finished, a declaration elaborating after what it reads, so its verdict is recorded and is a closure already, and the walk stops there: at a predecessor unit's definition, which is why the standard library is not analyzed again on every compilation, and at an earlier declaration's of this unit alike. Among the members of one group the closure is iterated, since each may mention the others. A declaration that holds a written goal is published by its types alone, and its verdict waits: what reads it waits with it, unless it is partial already, and no obligation of either is told until the goal is filled.
pub fn classify_totality(context: &mut Context, item: &Item, refused: bool) -> Result<(), Error> {
    profile!("classify_totality");
    let group = match item {
        Item::Let(_) | Item::Nominal(_) | Item::Foreign(_) => Totality::Total,
        Item::Rec(rec) => group_totality(context, rec.group())?,
    };
    let definitions = item.definitions();
    let Verdicts {
        totalities,
        reached,
    } = verdicts(context, &definitions, group, |definition| match refused {
        true => definition.mentions(),
        false => definition.closed_over(),
    })?;

    // Why each is not total, for a report to follow: a judgment of its own, on a budget restored for it, which files no cause where the budget is spent first.
    context.restore_budget();
    let circuits = match item {
        Item::Rec(rec) if !group.is_total() => {
            let through = (0..definitions.len()).map(Some).collect::<Vec<_>>();
            undescended(context, rec.group(), &through).ok().flatten()
        }
        _ => None,
    };
    let mut causes = BTreeMap::new();
    for (index, definition) in definitions.iter().enumerate() {
        let cause = match (&circuits, reached.get(&definition.name)) {
            (Some(circuits), _) => Some(Cause::Diverges(circuits[index].clone())),
            (None, Some(to)) => Some(Cause::Reaches {
                name: *to,
                at: written_at(definition, to),
            }),
            (None, None) => None,
        };
        causes.insert(definition.name, cause);
    }
    for (name, totality) in totalities {
        context.file_totality(&name, totality);
        context.record_definition_cause(&name, causes.remove(&name).flatten());
    }

    Ok(())
}

/// The first declaration `definition` writes that `picked` chooses, in its body and then in its type ([`Term::first_declaration`]).
fn first_written(
    definition: &Definition,
    mut picked: impl FnMut(&Global) -> bool,
) -> Option<Global> {
    definition
        .body
        .first_declaration(&mut picked)
        .or_else(|| definition.type_.first_declaration(picked))
}

/// Where `definition` writes `name`: in its body where the body names it, and in its type otherwise ([`occurrence`]).
fn written_at(definition: &Definition, name: &Global) -> Option<Extent> {
    match definition.body.first_declaration(|named| named == name) {
        Some(_) => occurrence(&definition.body, name),
        None => occurrence(&definition.type_, name),
    }
}

/// Every way the given positions fail to be total: each definition one reaches that is not, beside the position's place in `positions`.
///
/// A position fails where it reaches a definition whose verdict the obligation `reaches` holds to be a fault. A verdict is a closure already ([`classify_totality`]), so what a position reaches through a total definition is total, and the definitions it reaches are all there is to ask: a type's, the ones it names; a proof's, the ones it reaches as the checkers reduce it ([`reached_as_reduced`]), read so only where the proof names one.
fn faults(
    context: &mut Context,
    positions: &[Position],
    erased: Erased,
    reaches: &dyn Fn(&Global, Totality) -> bool,
) -> Result<Vec<(Global, usize)>, Error> {
    sample!("totality::faults_positions", positions.len());
    let held = |context: &Context, name: &Global| match context.definition_totality(name) {
        Ok(Some(totality)) => reaches(name, totality),
        // A verdict that waits is no fault yet, and what reaches it is told nothing until the goal is filled (`awaiting_goals`). A name not in hand yet voids the attempt, whatever is answered here.
        Ok(None) | Err(_) => false,
    };
    // In the order the positions reach them: a definition a type names at the position that first names it, and one a proof reaches at each that reaches it, since which of them is told is [`report`]'s to choose.
    let mut named = Vec::<(Global, usize)>::new();
    for (index, position) in positions.iter().enumerate() {
        match erased {
            // Each first where it is first written, so a refusal names the definition its reader wrote first whatever the names spell: each search leaves out what the ones before it found.
            Erased::Type => {
                while let Some(found) = position.term.first_declaration(|name| {
                    !named.iter().any(|(seen, _)| seen == name) && held(&*context, name)
                }) {
                    named.push((found, index));
                }
            }
            // A proof is read as reduced: what it reaches only through a redex no run keeps is no fault.
            Erased::Proof => {
                if position
                    .term
                    .first_declaration(|name| held(&*context, name))
                    .is_none()
                {
                    continue;
                }
                if let Some(kept) = reached_as_reduced(context, &position.term, &held)? {
                    named.push((kept, index));
                }
            }
        }
    }

    Ok(named)
}

/// Whether `position`, which reaches `name`, is a call of the circle `name` is not known to terminate for, by the place the walk that found the circle read the call at.
fn goes_round(context: &Context, name: &Global, position: &Term) -> bool {
    let Some(Cause::Diverges(Undescended::Circuit(circuit))) = context.definition_cause(name)
    else {
        return false;
    };

    position
        .extent()
        .is_some_and(|at| circuit.calls.iter().any(|call| call.at == Some(at)))
}

/// The zonk pass both erased-half obligations read through, held across the two of them and across the types they test and the terms they keep.
///
/// Type totality and proof totality are seeded from the *same* [`Context::record_checked`](crate::Context) entries, and each needs the zonked type of every entry and the zonked term of every entry it keeps, so a pass local to either would do the same work twice. The recorded terms are each other's subterms, a type nested in another a recorded type of its own, and one pass zonks a node they share once. Sound to share across the two obligations of one declaration, or of the entry, for the reason either could hold its own — the solution set is final once what they read has been published, or the entry zonked.
///
/// The cost is memory: it is held across both obligations rather than dropped between them.
#[derive(Default)]
pub struct Zonked {
    pass: ZonkPass,
    /// Whether each zonked type reduces to a sort, asked once a type: many recorded terms share one.
    sorts: HashMap<Term, bool>,
}

/// `term` zonked, through `cache`: the two types and two terms the two obligations zonk, each rebuilt from itself, as [`Context::settle_checked`](crate::Context) settles a term.
fn zonked(context: &Context, cache: &mut Zonked, term: &Term) -> Result<Term, Error> {
    cache.pass.zonk(context, term)
}

/// **Type totality**: a type position holds no recursion of its own declaration that does not descend.
///
/// A divergent type breaks type formation, and — through `let Bad : Type = Sink(Bad)` — ties the negative knot strict positivity exists to forbid without ever writing an `induct`. A finished declaration whose recursion does not descend is withheld from reduction ([`Context::withhold_unfounded`]), so a type naming it, or naming one that reaches it, reaches nothing that loops: `Shape(inf)` with `inf` withheld is a stuck application. What is left is the declaration being judged, whose verdict comes only after its elaboration: a member of its own item that does not descend, which its signatures name. Decided for one declaration as it is published, over `definitions` holding its item and the entries it declares, after [`classify_totality`], whose verdicts it reads, and over the terms recorded since `mark`. Nothing is asked of a declaration that is no such recursion, nor of the entry, which declares nothing.
pub fn check_type_totality(
    context: &mut Context,
    definitions: &Definitions,
    mark: usize,
    cache: &mut Zonked,
) -> Result<(), Error> {
    profile!("check_type_totality");
    let own = definitions
        .items
        .iter()
        .flat_map(Item::declared_names)
        .filter(|name| {
            context
                .filed_totality(name)
                .is_some_and(Totality::is_unfounded)
        })
        .collect::<BTreeSet<_>>();
    if own.is_empty() {
        return Ok(());
    }

    let mut positions = type_positions(definitions);
    positions.extend(checked_type_positions(context, mark, cache)?);
    report(context, &positions, Erased::Type, &|name, _| {
        own.contains(name)
    })
}

/// The terms elaboration settled *at a sort* — a term whose type is `Type` or `Prop` is itself a type, wherever it was written.
///
/// This is the half [`type_positions`] structurally cannot reach. That walk is a syntactic reading of where types are *written*: an annotation, a match's goal, a declaration telescope, a definition whose type ends in a sort. A type passed as an *argument* is written nowhere it looks — `annotations` has no case for an application's parameters — so `ignore(@Shape(inf), 5)` would hand a partial value to a type-level function with nothing seeded, while the same type in an annotation is rejected.
///
/// The two seedings are **incomparable**, not nested: the walk sees definition bodies whose type ends in a sort, and no typing judgment classifies those as type positions; this sees type arguments, which no syntactic walk can find without re-deriving the head's telescope. Taking the union costs one pass over already-recorded terms and needs neither.
fn checked_type_positions(
    context: &mut Context,
    mark: usize,
    cache: &mut Zonked,
) -> Result<Vec<Position>, Error> {
    let settled = context.checked()[mark..].to_vec();
    let labels = context.checked_labels(mark, Erased::Type);
    // One site per definition, not per position: many recorded terms were settled in one.
    let mut sites: HashMap<Option<Global>, Rc<ErasedSite>> = HashMap::new();
    let mut positions = Vec::new();
    sample!("totality::checked_entries", settled.len());

    for (term, type_, site) in settled {
        // Once per distinct recorded type rather than once per recorded term — see `checked_proof_positions`, which memoizes the same call for the same reason. This walk reads `checked` rather than draining it, because proof totality's seeding still needs it.
        let type_ = zonked(context, cache, &type_)?;
        // The term *is* a type exactly when its own type is a sort. An instance head is a variable or a projection, never a sort, so a wrapped type is not one.
        let sort = reduces_to_a_sort(context, cache, &type_)?;
        if sort {
            positions.push(Position {
                term: by_value(&zonked(context, cache, &term)?, &labels),
                site: Rc::clone(sites.entry(site).or_insert_with(|| {
                    Rc::new(ErasedSite::Within {
                        definition: site,
                        settled: Some("a type"),
                    })
                })),
            });
        }
    }

    sample!("totality::type_sites", sites.len());
    sample!("totality::checked_type_positions", positions.len());
    Ok(positions)
}

/// Whether `type_` is a sort, as written or once it reduces: a type a definition computes, `U(j + 1)` where `U` matches on its argument, is one the certifier reads as a sort, which reading the written form alone misses. A type that does not reduce is read as none, and a budget that runs out refuses the declaration for it.
fn reduces_to_a_sort(
    context: &mut Context,
    cache: &mut Zonked,
    type_: &Term,
) -> Result<bool, Error> {
    if matches!(&**type_, Subterm::Sort(_)) {
        return Ok(true);
    }
    if let Some(&sort) = cache.sorts.get(type_) {
        return Ok(sort);
    }
    let spent = |refusal| Error::reduce_exhausted(type_.clone(), refusal);
    // A type its head's declaration lands in `Prop` is a proposition, and no proposition is a sort: read as written ([`declared_quality`]), so the type of a lemma a walk decides is not run to learn that the lemma is no type.
    let proposition = declared_quality(context, &Binders::default(), &Opened::default(), type_)
        .probed()
        .map_err(spent)?
        == Some(Some(Quality::Prop));
    let sort = !proposition
        && reduce_forced(context, type_.clone())
            .probed()
            .map_err(spent)?
            .is_some_and(|reduced| matches!(&*reduced, Subterm::Sort(_)));
    cache.sorts.insert(type_.clone(), sort);
    Ok(sort)
}

/// `term` with each local binding it names read as what the binding stands for: what a position reaches is what the certifier reads it by, which a label hides: a `let`'s binding stands for whatever its value reaches. The values name no binding the list holds, each read through the bindings of the blocks enclosing its own ([`Context::checked_labels`]), so one substitution reads them all.
fn by_value(term: &Term, labels: &[(Free, Term)]) -> Term {
    match term.has_local_free() {
        true => term.substitute(labels),
        false => term.clone(),
    }
}

/// **Proof totality**: everything a `Prop`-checked term reaches as the checkers reduce it must be total ([`reached_as_reduced`]).
///
/// A divergent proof proves anything, and erasure deletes it — so the program would go on with what no total term established. Independent of [`check_type_totality`]: neither obligation subsumes the other. Decided where that one is, over the terms recorded since `mark`, which it takes, with the locals assumed since.
pub fn check_proof_totality(
    context: &mut Context,
    mark: usize,
    cache: &mut Zonked,
) -> Result<(), Error> {
    profile!("check_proof_totality");
    // Each local the declaration assumed, opened in the order they were assumed, so at the type it was last assumed at, an arm's restatement over its binder's: what a recorded type headed by one is classed by, the scope that bound it gone. Without it a position at a proposition the declaration binds, `p: P` under `@P: Prop`, reads as no proof.
    let mut opened = Opened::default();
    for (local, type_) in context.checked_assumptions(mark) {
        opened.push(local, zonked(context, cache, &type_)?);
    }
    let positions = checked_proof_positions(context, mark, &mut opened, cache)?;
    report(context, &positions, Erased::Proof, &|_, totality| {
        !totality.is_total()
    })
}

/// Proof totality's seed: every term elaboration settled at a `Prop`-sorted type.
///
/// Takes what [`Context::record_checked`] collected since `mark` and keeps the propositions, each type classed under the locals the declaration assumed, `opened` ([`Context::checked_assumptions`]). This is the whole of proof totality's seeding. There is no walk, because there is nothing to look for — elaboration already decided, for every term in the program, what type that term has, and the only thing a later pass can do with that question is re-derive it, incompletely.
///
/// Two properties follow from the seed rather than from care. **Coverage** is a consequence of elaboration being a typechecker: a position it never settles is a position the program was never typed at. And the **prelude boundary** is a consequence of replay — the archived prefix is defined into the context rather than elaborated, so it settles nothing and seeds nothing, and its verdicts arrive in what its unit filed of them instead ([`classify_totality`]).
///
/// Sort-hood is decided here rather than at the hook because a type may still carry unsolved metavariables while elaborating. Once the declaration is published every solution is materialized, so [`proof_position`] is asked once per *distinct* type, and hash-consing keeps that set far smaller than the term count.
fn checked_proof_positions(
    context: &mut Context,
    mark: usize,
    opened: &mut Opened,
    cache: &mut Zonked,
) -> Result<Vec<Position>, Error> {
    let labels = context.checked_labels(mark, Erased::Proof);
    // Read before the labels go with the terms: what hover answers of a place, and of a written binder, names no local its reader has no name for.
    let unnamed = context.unnamed_labels(mark);
    context.read_sites_through(&unnamed);
    let checked = context.split_checked(mark);
    // What each written place settled at, kept for the declaration's record: the last recorded at a place, which is the term as it stands in what holds it. Every place is one of its own text: what it reads of another declaration is read under no position, of its own unit (`Context::publish`) as of a unit in scope (`Established::published`).
    let mut settled = Vec::<SettledPlace>::new();
    let mut placed = HashMap::<Extent, usize>::new();
    // One site per definition and kind of proof, not per position: many recorded terms were settled in one.
    let mut sites: HashMap<(Option<Global>, &'static str), Rc<ErasedSite>> = HashMap::new();
    let mut memo: HashMap<Term, Option<&'static str>> = HashMap::new();
    let mut positions = Vec::new();

    for (term, type_, site) in checked {
        // `memo` answers `proof_position` once per *zonked* type, as the doc above says: thousands of terms are checked against one type, and types that differ as elaboration wrote them and zonk alike share a verdict.
        //
        // Sound because the solution set is final here: what is read has been published, and `proof_position` sees only zonked — hence metavariable-free — types, so it cannot solve anything that would make an earlier answer stale.
        let type_ = zonked(context, cache, &type_)?;
        if let Some(at) = term.extent() {
            let local = match &*term {
                Subterm::Var(var) => var.as_free().and_then(|free| context.written_of(free)),
                _ => None,
            };
            let entry = SettledPlace {
                at,
                type_: match unnamed.is_empty() {
                    true => type_.clone(),
                    false => by_value(&type_, &unnamed),
                },
                local,
            };
            match placed.get(&at) {
                Some(&index) => settled[index] = entry,
                None => {
                    placed.insert(at, settled.len());
                    settled.push(entry);
                }
            }
        }
        let held = match memo.get(&type_) {
            Some(held) => *held,
            None => {
                let held = profile!("totality::proof_position" => proof_position(context, opened, &type_))?;
                memo.insert(type_, held);
                held
            }
        };
        if let Some(what) = held {
            positions.push(Position {
                term: by_value(&zonked(context, cache, &term)?, &labels),
                site: Rc::clone(sites.entry((site, what)).or_insert_with(|| {
                    Rc::new(ErasedSite::Within {
                        definition: site,
                        settled: Some(what),
                    })
                })),
            });
        }
    }

    sample!("totality::proof_distinct_zonked", memo.len());
    sample!("totality::proof_sites", sites.len());
    sample!("totality::checked_proof_positions", positions.len());
    context.keep_settled(settled);
    Ok(positions)
}

/// The refusal of the first position that fails, or of the first that is a call of the circle its definition goes round ([`goes_round`]): each member of a recursion that does not descend reaches the others, so a member that descends fails as the one that does not, and the call that goes round is what its reader can mend.
fn report(
    context: &mut Context,
    positions: &[Position],
    erased: Erased,
    reaches: &dyn Fn(&Global, Totality) -> bool,
) -> Result<(), Error> {
    let faults = faults(context, positions, erased, reaches)?;
    let round = faults
        .iter()
        .find(|(name, index)| goes_round(context, name, &positions[*index].term));
    let Some((name, index)) = round.or_else(|| faults.first()) else {
        return Ok(());
    };
    let position = &positions[*index];
    let site = ErasedSite::clone(&position.site);

    Err(reaching(context, erased, site, *name).at_opt(occurrence(&position.term, name)))
}

/// A recursive group while it elaborates, a lone witness that may resolve through its own entry a group of one: each member's name is defined as its slot, which stands for nothing until every body is elaborated and, where the group descends, reads through from there on ([`Context::is_withheld_rec_slot`]). A signature or a body reads a member by waiting on its slot, so what a member is worth to its own group follows whether the group descends, never the order its members are written in, and no reduction unfolds a member that may not terminate. The certifier holds the group to the same one answer (`curios-cert`'s `check_group`).
///
/// Type totality is asked here too, in the one place it cannot wait for the post-zonk pass: a group that does not descend may not have a sort in an *extractable* position of a member's type, its codomain after peeling arrows or any component reachable by projection. Parameter positions are exempt, so an ordinary partial polymorphic program keeping `@A : Type` is untouched. It exists because `let Bad: Type = (Bad) -> False;` unfolds without end where its first *use* reads it, long before any whole-module gate runs, and without it the compiler reports a spent budget where it should name the definition. The closure form is what makes the language sound; this is what makes it answer.
pub struct Settling {
    /// Each member's name, which a report says.
    pub declared: Vec<Global>,
    /// Each member's local, defined as its slot.
    pub names: Vec<Free>,
    /// Each member's signature over the names.
    pub types: Vec<Term>,
    pub slots: Vec<MetavarId>,
}

impl Settling {
    /// Once every body is elaborated, and before a slot is filled: filling one wakes what waits on it, which must find it unfolded where it is. A group that does not descend is withheld for good, and refused where a member's type yields a sort as it reads now, named by `site` for the members whose types do. A type that settles nothing yet is asked again once what the bodies parked is retried ([`Settling::close`]): a solution may settle a level a signature holds.
    pub fn settle(
        &self,
        context: &mut Context,
        bodies: &[Term],
        site: &dyn Fn(&[usize]) -> ErasedSite,
    ) -> Result<(), Error> {
        let group = self.group(context, bodies);
        if group_totality(context, &group)?.is_total() {
            for slot in &self.slots {
                context.unfold_rec_slot(*slot);
            }
            return Ok(());
        }
        context.withhold_group(&self.names, &group);
        self.refuse_evaluation_cycle(context, bodies)?;

        self.refuse_where_owed(context, &|_| false, site, &group)
    }

    /// Once what the bodies parked is retried, whether the group descends, judged again over the bodies as they stand now: a solution found since may have given a body a call, so the answer is the certifier's over the terms the group closes to. One that does not descend owes it where a member's type yields a sort, or waits on a member, which may be a sort once that member's value is and never will be.
    pub fn close(
        &self,
        context: &mut Context,
        bodies: &[Term],
        site: &dyn Fn(&[usize]) -> ErasedSite,
    ) -> Result<bool, Error> {
        let group = self.group(context, bodies);
        if group_totality(context, &group)?.is_total() {
            return Ok(true);
        }
        self.refuse_evaluation_cycle(context, bodies)?;
        let names_a_member = |reduced: Option<&Term>| {
            reduced.is_none_or(|reduced| {
                blocker(reduced).is_some_and(|leaf| match &**leaf {
                    Subterm::Metavar(metavar) => self.slots.contains(&metavar.id),
                    _ => self.names.iter().any(|name| leaf.mentions_free(name)),
                })
            })
        };
        self.refuse_where_owed(context, &names_a_member, site, &group)?;

        Ok(false)
    }

    /// Refuse members that evaluate one another as they are initialized, each reading the next outside a lambda, where a type or a proof is among them. Erasure computes neither, so it meets no such cycle; one of values alone is left to it (`curios-erase`'s `EvaluationCycle`), which reads what a value's initializer calls and which of them is forced first.
    ///
    /// Asked of a group that does not descend alone: a member read so is a call that hands on nothing, which no descent passes through.
    fn refuse_evaluation_cycle(&self, context: &mut Context, bodies: &[Term]) -> Result<(), Error> {
        let reads = bodies
            .iter()
            .map(|body| self.read_at_once(&zonk_solved_term_metas(context, body)))
            .collect::<Vec<_>>();
        let components = strongly_connected(0..reads.len(), |member| reads[member].keys().copied());
        for component in components {
            // The first member's read of another of them, or of itself: a component of one that reads itself nowhere is no cycle.
            let first = component[0];
            let Some(at) = reads[first]
                .iter()
                .find_map(|(read, at)| component.contains(read).then_some(*at))
            else {
                continue;
            };
            let mut erased = false;
            for &member in &component {
                erased = erased || is_erased(context, &self.types[member])?;
            }
            if erased {
                let members = component.iter().map(|member| self.declared[*member]);
                return Err(Error::EvaluationCycle {
                    members: members.collect(),
                }
                .at_opt(at));
            }
        }

        Ok(())
    }

    /// The members `body` names outside a lambda, each with where it is first named. A lambda is passed over whole: its body computes a member the first time the function runs, and its domains are types, which nothing evaluates. A type written anywhere else is read with the rest, an implicit argument's and a `let`'s annotation among them, though nothing evaluates it either, so a type that takes no parameter and hands on a function over itself is refused as a cycle.
    fn read_at_once(&self, body: &Term) -> BTreeMap<usize, Option<Extent>> {
        let mut reads = BTreeMap::new();
        let mut seen = HashSet::new();
        body.walk(
            &mut (),
            |_, term| match &**term {
                Subterm::Func(_) => Enter::Skip(()),
                Subterm::Var(var) => {
                    let member = var
                        .as_free()
                        .and_then(|free| self.names.iter().position(|name| name == free));
                    if let Some(member) = member {
                        reads.entry(member).or_insert(term.extent());
                    }
                    Enter::Skip(())
                }
                _ if seen.insert(term.clone()) => Enter::Descend,
                _ => Enter::Skip(()),
            },
            |_, _, _| (),
        );

        reads
    }

    /// The group the members close to over `bodies`, each as it stands now.
    fn group(&self, context: &mut Context, bodies: &[Term]) -> RecGroup {
        RecGroup::closing(
            self.names
                .iter()
                .zip(&self.types)
                .zip(bodies)
                .map(|((label, type_), body)| RecMember {
                    label: *label,
                    type_: type_.clone(),
                    body: zonk_solved_term_metas(context, body),
                })
                .collect(),
        )
    }

    /// Refuse `group` where a member's type yields a sort, `undetermined` saying of a codomain that settles nothing whether it may yet be one, naming the circuit that does not descend where its report is built.
    fn refuse_where_owed(
        &self,
        context: &mut Context,
        undetermined: &dyn Fn(Option<&Term>) -> bool,
        site: &dyn Fn(&[usize]) -> ErasedSite,
        group: &RecGroup,
    ) -> Result<(), Error> {
        let mut extractable = Vec::new();
        for (index, type_) in self.types.iter().enumerate() {
            if yields_a_sort_where(context, type_, undetermined)? {
                extractable.push(index);
            }
        }
        if extractable.is_empty() {
            return Ok(());
        }

        let site = site(&extractable);
        let group = group.clone();
        Err(pending(context, [], move |reporting, []| {
            let divergence = reporting.reporting(|context| circuit_through(context, &group, None));
            Error::PartialInErasedPosition {
                erased: Erased::Type,
                site,
                followed: Box::new(Followed {
                    offender: None,
                    hops: Vec::new(),
                    divergence,
                }),
            }
        }))
    }
}

/// Whether a definition at `type_` is a type or a proof, or a function into either: what erasure deletes, and computes no value of. One whose type settles nothing is neither.
fn is_erased(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    let answers_a_sort =
        codomain(context, type_)?.is_some_and(|codomain| matches!(&*codomain, Subterm::Sort(_)));

    Ok(answers_a_sort || is_proof_in(context, &mut Opened::default(), type_)?)
}
