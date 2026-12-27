//! The elaborator's driver for the shared size-change totality analysis.
//!
//! The analysis itself lives in `curios-analysis/src/totality.rs` (see that module for the size-change principle and its rationale) and is run by both checkers; what belongs here is the driving: a group's verdict once its bodies are elaborated, which says whether its members unfold ([`Settling`]), and each definition's as its declaration is published, with the partiality of what it mentions folded in ([`classify_totality`]).
//!
//! Rejection is a **classification, not an error**. `/std/Json/decode`'s parsers are nullary and productive; none passes this check and none needs to. A definition not shown to end unfolds nowhere, so a type or a proof may name it, and whether its type has a value is the certifier's to ask. What is refused here is no question of termination: a type or a proof that evaluates itself, which nothing would compute.

#[cfg(test)]
mod tests;

use {
    super::{
        Cause, Context, Error, Opened, SettledPlace, ZonkPass, is_proof_in, zonk_solved_term_metas,
    },
    curios_analysis::{Undescended, codomain, group_totality, undescended},
    curios_common::strongly_connected,
    curios_core::{
        Definition, Enter, Extent, Free, Global, Item, MetavarId, RecGroup, RecMember, Subterm,
        Term, Totality,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        ops::ControlFlow,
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

/// Classify a published item and record each of its definitions' verdict, the one every other declaration reads and the one the unit files ([`crate::Classified::totality`]), with why one is not total ([`crate::Classified::cause`]): the first definition not known to terminate it reaches, as its verdict was raised by it, or what it writes that may not return, the circuit of the group that does not descend.
///
/// The item's own recursion is one verdict: where its group does not descend, every definition it holds is `Unfounded`, a sibling reaching the loop by the name of the member it calls. Short of that, a definition is `Partial` if it is closed over anything not known to terminate ([`Definition::closed_over`]): everything it mentions, and nothing for a proof, which nothing runs and no judgment unfolds. That is a transitive closure, and it is what makes the verdict a usable summary across declarations and across units: "this definition is partial" means something partial is in its closure, so a value mentioning it inherits the same.
///
/// Runs as the item is published, where its terms are final and meta-free, so no metavariable can be solved to a partial term after the fact. Everything the item mentions outside itself has finished, a declaration elaborating after what it reads, so its verdict is recorded and is a closure already, and the walk stops there: at a predecessor unit's definition, which is why the standard library is not analyzed again on every compilation, and at an earlier declaration's of this unit alike. Among the members of one group the closure is iterated, since each may mention the others. A declaration that holds a written goal is published by its types alone, and its verdict waits: what reads it waits with it, unless it is partial already.
pub fn classify_totality(context: &mut Context, item: &Item) -> Result<(), Error> {
    profile!("classify_totality");
    let group = match item {
        Item::Let(_) | Item::Nominal(_) | Item::Foreign(_) => Totality::Total,
        Item::Rec(rec) => group_totality(context, rec.group())?,
    };
    let definitions = item.definitions();
    let Verdicts {
        totalities,
        reached,
    } = verdicts(context, &definitions, group, Definition::closed_over)?;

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

/// File what each written place of the declaration just published, or of the entry, settled at, for its record: the terms recorded since `mark`, which it takes.
///
/// Elaboration decided what type every term has where it met it, and recorded it there ([`Context::record_checked`]), so nothing is derived again. Each type is zonked, the solutions being final once the declaration is published, and a local nobody named is read as what it stands for, since a place's reader has no name for it.
pub fn file_settled_places(context: &mut Context, mark: usize) -> Result<(), Error> {
    profile!("file_settled_places");
    // Read before the labels go with the terms: what hover answers of a place, and of a written binder, names no local its reader has no name for.
    let unnamed = context.unnamed_labels(mark);
    context.read_sites_through(&unnamed);
    let checked = context.split_checked(mark);
    let mut pass = ZonkPass::default();
    // The last recorded at a place, which is the term as it stands in what holds it. Every place is one of its own text: what it reads of another declaration is read under no position, of its own unit (`Context::publish`) as of a unit in scope (`Established::published`).
    let mut settled = Vec::<SettledPlace>::new();
    let mut placed = HashMap::<Extent, usize>::new();
    for (term, type_, _) in checked {
        let Some(at) = term.extent() else {
            continue;
        };
        let type_ = pass.zonk(context, &type_)?;
        let local = match &*term {
            Subterm::Var(var) => var.as_free().and_then(|free| context.written_of(free)),
            _ => None,
        };
        let entry = SettledPlace {
            at,
            type_: match unnamed.is_empty() || !type_.has_local_free() {
                true => type_,
                false => type_.substitute(&unnamed),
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
    context.keep_settled(settled);

    Ok(())
}

/// A recursive group while it elaborates, a lone witness that may resolve through its own entry a group of one: each member's name is defined as its slot, which stands for nothing until every body is elaborated and, where the group descends, reads through from there on ([`Context::is_withheld_rec_slot`]). A signature or a body reads a member by waiting on its slot, so what a member is worth to its own group follows whether the group descends, never the order its members are written in, and no reduction unfolds a member that may not terminate. The certifier holds the group to the same one answer (`curios-cert`'s `check_group`).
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
    /// Once every body is elaborated, and before a slot is filled: filling one wakes what waits on it, which must find it unfolded where it is. A group that does not descend is withheld for good, so nothing reads what a member is worth, and is refused where its members evaluate one another as they are initialized and erasure would compute neither ([`Settling::refuse_evaluation_cycle`]).
    pub fn settle(&self, context: &mut Context, bodies: &[Term]) -> Result<(), Error> {
        let group = self.group(context, bodies);
        if group_totality(context, &group)?.is_total() {
            for slot in &self.slots {
                context.unfold_rec_slot(*slot);
            }
            return Ok(());
        }
        context.withhold_group(&self.names, &group);

        self.refuse_evaluation_cycle(context, bodies)
    }

    /// Once what the bodies parked is retried, whether the group descends, judged again over the bodies as they stand now: a solution found since may have given a body a call, so the answer is the certifier's over the terms the group closes to.
    pub fn close(&self, context: &mut Context, bodies: &[Term]) -> Result<bool, Error> {
        let group = self.group(context, bodies);
        if group_totality(context, &group)?.is_total() {
            return Ok(true);
        }
        self.refuse_evaluation_cycle(context, bodies)?;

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
}

/// Whether a definition at `type_` is a type or a proof, or a function into either: what erasure deletes, and computes no value of. One whose type settles nothing is neither.
fn is_erased(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    let answers_a_sort =
        codomain(context, type_)?.is_some_and(|codomain| matches!(&*codomain, Subterm::Sort(_)));

    Ok(answers_a_sort || is_proof_in(context, &mut Opened::default(), type_)?)
}
