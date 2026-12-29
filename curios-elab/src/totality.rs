//! The elaborator's driver for the shared size-change totality analysis.
//!
//! The analysis itself lives in `curios-analysis/src/totality.rs` (see that module for the size-change principle and its rationale) and is run by both checkers; what belongs here is the driving: a group's verdict once its bodies are elaborated, which says whether its members unfold ([`Settling`]), and each definition's as its declaration is published, with the partiality of what it mentions folded in ([`classify_totality`]).
//!
//! Rejection is a **classification, not an error**. `/std/Json/decode`'s parsers are productive; none passes this check and none needs to. A definition not shown to end unfolds nowhere, so a type or a proof may name it. Two things are refused here, and neither for not ending: a loop at a type no value is found of, the value found being the certifier's to type ([`Settling::close`]), and a type or a proof that evaluates itself, which nothing would compute.

#[cfg(test)]
mod tests;

use {
    super::{
        Context, Error, LINT_ALLOWANCE, Opened, SettledPlace, Sighted, SortsMay, ValueAsked,
        ValueFrom, ZonkPass, applied_head, inhabitant, is_proof_in, kept_where_found, no_value,
        reduce_with, sought_value, zonk_naming_slots, zonk_solved_term_metas,
    },
    curios_analysis::{Graded, codomain, graded},
    curios_common::{Plicity, recurse, strongly_connected},
    curios_core::{
        Bound, Build, Definition, Enter, Entry, Exhaustion, Extent, Free, Func, Global, Instance,
        Item, MetavarId, RecGroup, RecMember, Subterm, Term, Totality, Traverse, Visit,
    },
    curios_surface::{Lowered, Node, Transient},
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        rc::Rc,
        slice,
    },
};

/// The verdict of each of `definitions`, one item's, whose own recursion comes to `group`, by the declarations `named` gives of each.
///
/// One is `Unfounded` where the recursion does not descend, and short of that `Partial` where it names anything not shown to end, a sibling among them. Short of both it waits where it names one whose verdict waits, since what fills the goal may not be shown to end; one that is partial already is so whatever fills it. Everything named outside the item has finished, so each such name has a verdict or waits, and the siblings are iterated, since each may name the others.
fn verdicts(
    context: &Context,
    definitions: &[Definition],
    group: Totality,
    named: impl Fn(&Definition) -> BTreeSet<Global>,
) -> Result<BTreeMap<Global, Option<Totality>>, Error> {
    let own = definitions
        .iter()
        .map(|definition| definition.name)
        .collect::<BTreeSet<_>>();
    let unfounded = !group.is_total();
    let mut totalities = BTreeMap::new();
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
        let totality = match (unfounded, partial, waits) {
            (true, _, _) => Some(Totality::Unfounded),
            (false, true, _) => Some(Totality::Partial),
            (false, false, true) => None,
            (false, false, false) => Some(Totality::Total),
        };
        totalities.insert(definition.name, totality);
        mentions.push((definition.name, named));
    }
    loop {
        let mut changed = false;
        for (name, named) in &mentions {
            let held = totalities[name];
            let not_total = |other: &Global| {
                totalities
                    .get(other)
                    .is_some_and(|other| other.is_some_and(|other| !other.is_total()))
            };
            let waits = |other: &Global| totalities.get(other).is_some_and(Option::is_none);
            // A sibling not shown to end raises a verdict short of `Partial`, and one that waits a verdict that does not yet.
            let short = held.is_none_or(Totality::is_total);
            let raised = if short && named.iter().any(not_total) {
                Some(Totality::Partial)
            } else if short && held.is_some() && named.iter().any(waits) {
                None
            } else {
                continue;
            };
            totalities.insert(*name, raised);
            changed = true;
        }
        if !changed {
            break;
        }
    }

    Ok(totalities)
}

/// Record a verdict of each of `definitions`, one item's, as it is defined, `group` being what its recursion comes to, by the rule [`classify_totality`] states, a proof by its mentions, since nothing has marked it yet: what the rest of the item's elaboration reads it by. The verdict every other declaration reads is the one [`classify_totality`] records as the item is published.
///
/// All at once, since each may name the others: taken one after another, one would be read before it had a verdict.
pub fn record_definition_totalities(
    context: &mut Context,
    definitions: &[Definition],
    group: Totality,
) -> Result<(), Error> {
    for (name, totality) in verdicts(context, definitions, group, Definition::mentions)? {
        context.file_totality(&name, totality);
    }

    Ok(())
}

/// Classify a published item and record each of its definitions' verdict, the one every other declaration reads and the one the unit files ([`crate::Classified::totality`]).
///
/// The item's own recursion is one verdict: where its group does not descend, every definition it holds is `Unfounded`, a sibling reaching the loop by the name of the member it calls. Short of that, a definition is `Partial` if it is closed over anything not shown to end ([`Definition::closed_over`]): everything it mentions, and nothing for a proof, which nothing runs and no judgment unfolds. That is a transitive closure, and it is what makes the verdict a usable summary across declarations and across units: "this definition is partial" means something partial is in its closure, so a value mentioning it inherits the same.
///
/// Runs as the item is published, where its terms are final and meta-free, so no metavariable can be solved to a partial term after the fact. Everything the item mentions outside itself has finished, a declaration elaborating after what it reads, so its verdict is recorded and is a closure already, and the walk stops there: at a predecessor unit's definition, which is why the standard library is not analyzed again on every compilation, and at an earlier declaration's of this unit alike. Among the members of one group the closure is iterated, since each may mention the others. A declaration that holds a written goal is published by its types alone, and its verdict waits: what reads it waits with it, unless it is partial already.
pub fn classify_totality(context: &mut Context, item: &Item) -> Result<(), Error> {
    profile!("classify_totality");
    let definitions = item.definitions();
    let group = match item {
        Item::Def(_) | Item::Nominal(_) | Item::Foreign(_) => Totality::Total,
        Item::Rec(rec) => {
            let graded = graded(context, rec.group())?;
            let totality = graded.totality();
            if !totality.is_total() {
                context.record_graded(definitions.iter().map(|held| held.name), graded);
            }

            totality
        }
    };
    let totalities = verdicts(context, &definitions, group, Definition::closed_over)?;

    for (name, totality) in totalities {
        context.file_totality(&name, totality);
    }

    Ok(())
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

    file_places(context, &unnamed, checked)
}

/// [`file_settled_places`] for a declaration, or an entry, that wrote a goal: each place whose type the goals leave closed, read through what is solved by now. A place whose type holds a goal, or what waits on one, is filed at none, since its reader has no name for the hole.
///
/// Where a type cannot be read, none is filed: what is reported here is the goal, and a refusal raised for a place would stand in its stead.
pub fn file_places_around_goals(context: &mut Context, mark: usize) {
    profile!("file_places_around_goals");
    if let Err(_unread) = places_around_goals(context, mark) {
        context.truncate_checked(mark);
    }
}

/// [`file_places_around_goals`], or what reading a type was refused for.
fn places_around_goals(context: &mut Context, mark: usize) -> Result<(), Error> {
    context.restate_checked(mark, |context, held| {
        Ok(zonk_solved_term_metas(context, held))
    })?;
    let unnamed = context.unnamed_labels(mark);
    context.read_sites_through(&unnamed);
    let checked = context
        .split_checked(mark)
        .into_iter()
        .map(|(term, type_)| (term, type_.substitute(&unnamed)))
        .collect::<Vec<_>>();
    // The last recorded at a place stands for it, as where every type is closed, so one left open there leaves the place without a type.
    let open = checked
        .iter()
        .filter_map(|(term, type_)| Some((term.extent()?, type_.has_metavar())))
        .collect::<HashMap<_, _>>();
    let closed = checked
        .into_iter()
        .filter(|(term, _)| term.extent().is_some_and(|at| !open[&at]))
        .filter(|(_, type_)| !type_.has_metavar())
        .collect();

    file_places(context, &[], closed)
}

/// File what each place of `checked` settled at, `unnamed` being what each local nobody named stands for.
fn file_places(
    context: &mut Context,
    unnamed: &[(Free, Term)],
    checked: Vec<(Term, Term)>,
) -> Result<(), Error> {
    let mut pass = ZonkPass::default();
    // The last recorded at a place, which is the term as it stands in what holds it. Every place is one of its own text: what it reads of another declaration is read under no position, of its own unit (`Context::publish`) as of a unit in scope (`Established::published`).
    let mut settled = Vec::<SettledPlace>::new();
    let mut placed = HashMap::<Extent, usize>::new();
    for (term, type_) in checked {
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
                false => type_.substitute(unnamed),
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

/// `settled`, what each place of `closing`, the term a program closes with, settled at, with each form around its tails at the type it has as it is written.
///
/// A compile executes each tail where it stands, so every form around one was elaborated at the program's own type. A block hands on its tail's type and a match its arms', where they are one, so such a form is told that. What follows a `!` hands on its own where the region has it: a rest that ends in `()` is an action only once it is executed, so a form around it has no type as it is written, as a match whose arms are of two has none. A type that names a binder the form holds is none outside it either.
pub fn closing_as_written(closing: &Lowered, settled: Vec<SettledPlace>) -> Vec<SettledPlace> {
    let types = settled
        .iter()
        .map(|place| (place.at, place.type_.clone()))
        .collect::<HashMap<_, _>>();
    let mut forms = HashMap::new();
    type_as_written(closing, &types, None, &mut forms);

    settled
        .into_iter()
        .filter_map(|place| match forms.remove(&place.at) {
            Some(type_) => Some(SettledPlace {
                type_: type_?,
                ..place
            }),
            None => Some(place),
        })
        .collect()
}

/// The type `term`, a tail of a closing term or a form around some, has as it is written ([`closing_as_written`]), `types` being what each place settled at and `region` what the nearest form around `term` was elaborated at, where one stands at a place. That of each form that stands at one is joined to `forms`.
fn type_as_written(
    term: &Lowered,
    types: &HashMap<Extent, Term>,
    region: Option<&Term>,
    forms: &mut HashMap<Extent, Option<Term>>,
) -> Option<Term> {
    let own = term.extent().and_then(|at| types.get(&at));
    let around = own.or(region);
    let type_ = match &**term {
        Node::Core(Subterm::Let(block)) => {
            recurse(|| type_as_written(block.tail().body(), types, around, forms))
        }
        // Its place is that of the value it gives, so it is told no type there.
        Node::Transient(Transient::Bang(bang)) => {
            let Node::Core(Subterm::Func(rest)) = &*bang.continuation else {
                panic!("a continuation is lowered as a function literal");
            };
            let rest = recurse(|| type_as_written(rest.telescope.terminal(), types, region, forms));

            return rest.filter(|rest| region == Some(rest));
        }
        Node::Transient(Transient::Matrix(matrix)) => {
            let arms = matrix
                .rows()
                .filter(|row| !row.is_left_by_a_guard())
                .map(|row| recurse(|| type_as_written(row.body().body(), types, around, forms)))
                .collect::<Vec<_>>();
            let one = arms.windows(2).all(|pair| pair[0] == pair[1]);

            arms.into_iter().next().flatten().filter(|_| one)
        }
        _ => return own.cloned(),
    }
    .filter(|type_| !type_.has_local_free());
    if let Some(at) = term.extent() {
        forms.insert(at, type_.clone());
    }

    type_
}

/// A recursive group while it elaborates, a lone witness that may resolve through its own entry a group of one: each member's name is defined as its slot, which stands for nothing until every body is elaborated and, where the group descends, reads through from there on ([`Context::is_withheld_rec_slot`]). A signature or a body reads a member by waiting on its slot, so what a member is worth to its own group follows whether the group descends, never the order its members are written in, and no reduction unfolds a member not shown to end. The certifier holds the group to the same one answer (`curios-cert`'s `check_group`).
pub struct Settling {
    /// Each member's name, which a report says.
    pub declared: Vec<Global>,
    /// Each member's local, defined as its slot.
    pub names: Vec<Free>,
    /// Each member's signature over the names.
    pub types: Vec<Term>,
    pub slots: Vec<MetavarId>,
    /// Each member's body as it is written, which tells a member the text names from one that only what elaboration filled in does ([`Settling::filled_in`]).
    pub written: Vec<Lowered>,
}

/// What computing the calls only elaboration names may spend, all of a group's together, apart from its declaration's budget ([`Settling::filled_in_computed`]): as much as a lint's question, and one run out leaves the call it is at, and those after it, as calls.
const FILLED_IN_ALLOWANCE: u64 = LINT_ALLOWANCE;

/// Every place a value is had from.
const EVERYWHERE: [ValueFrom; 4] = [
    ValueFrom::AtHand,
    ValueFrom::Arms,
    ValueFrom::Search,
    ValueFrom::ArmsFilled,
];

/// Those that read what a member's body answers, which may be another member.
const IN_ARMS: [ValueFrom; 2] = [ValueFrom::Arms, ValueFrom::ArmsFilled];

/// The members of a group being given values.
///
/// **Each rests on members given a value before it and on no other**, so what a member's arm answers of another is one once that other has one, whatever the two are named, and none goes round to its own. A value is looked for and elaborated once, naming each member it rests on, and what the group states is put together of them ([`Valuing::stated`]).
struct Valuing<'s> {
    settling: &'s Settling,
    bodies: &'s [Term],
    types: Vec<Term>,
    /// The members each one's signature names.
    under: Vec<BTreeSet<usize>>,
    /// The members each one's body names.
    read: Vec<BTreeSet<usize>>,
    /// The value each was given, naming the members it rests on.
    found: Vec<Option<Term>>,
    /// What the group states as each one's inhabitant.
    stated: Vec<Option<Term>>,
    /// After how many choices a search for each stopped, where one stopped short of its end.
    stopped: Vec<Option<usize>>,
    /// Those that have a value, in the order they were given one.
    given: Vec<usize>,
}

impl<'s> Valuing<'s> {
    fn of(context: &Context, settling: &'s Settling, bodies: &'s [Term]) -> Self {
        let types = settling
            .types
            .iter()
            .map(|type_| zonk_solved_term_metas(context, type_))
            .collect::<Vec<_>>();
        let named_in_each =
            |terms: &[Term]| terms.iter().map(|term| settling.named_in(term)).collect();

        Self {
            settling,
            bodies,
            under: named_in_each(&types),
            read: named_in_each(bodies),
            found: vec![None; types.len()],
            stated: vec![None; types.len()],
            stopped: vec![None; types.len()],
            given: Vec::new(),
            types,
        }
    }

    /// Give each member a value, where one is found. Every arm of the group is read before anything is searched for ([`ValueFrom`]). A member given one has the arms that name it read again, and one whose signature names it is asked from there on, so a member is asked as often as there are places, and as often again at most for each member it names.
    fn settle(&mut self, context: &mut Context) -> Result<(), Error> {
        let mut left = (0..self.types.len())
            .flat_map(|member| EVERYWHERE.map(|from| (from, member)))
            .collect::<BTreeSet<_>>();
        while let Some((from, member)) = left.pop_first() {
            if self.found[member].is_some() || !self.may_be_asked(member) {
                continue;
            }
            let sorts = SortsMay::Stand;
            let mut stopped = None;
            let found = kept_where_found(context, |context| {
                match self.look(context, ValueAsked { from, sorts }, member)? {
                    Sighted::Value(value) => {
                        let stated = self.stated(context, member, &value);
                        Ok(stated.map(|stated| (value, stated)))
                    }
                    Sighted::Nothing { stopped: after } => {
                        stopped = after;
                        Ok(None)
                    }
                }
            })?;
            let Some((value, stated)) = found else {
                self.stopped[member] = self.stopped[member].or(stopped);
                continue;
            };
            self.found[member] = Some(value);
            self.stated[member] = Some(stated);
            self.given.push(member);
            for other in (0..self.types.len()).filter(|other| self.found[*other].is_none()) {
                if self.under[other].contains(&member) {
                    left.extend(EVERYWHERE.map(|from| (from, other)));
                } else if self.read[other].contains(&member) {
                    left.extend(IN_ARMS.map(|from| (from, other)));
                }
            }
        }

        Ok(())
    }

    /// Whether each member the signature of `member` names has a value.
    fn may_be_asked(&self, member: usize) -> bool {
        self.under[member]
            .iter()
            .all(|named| self.found[*named].is_some())
    }

    /// What looking for a value of `member` as `asked` comes to.
    fn look(
        &self,
        context: &mut Context,
        asked: ValueAsked,
        member: usize,
    ) -> Result<Sighted, Error> {
        let barred = (0..self.types.len())
            .filter(|other| self.found[*other].is_none())
            .map(|other| self.settling.names[other])
            .collect::<Vec<_>>();
        let type_ = &self.types[member];

        inhabitant(context, asked, &barred, type_, &self.bodies[member])
            .map_err(|error| sought_value(context, &self.settling.declared[member], type_, error))
    }

    /// What the group states as the inhabitant of `member`, given `value`: that value, over its carriers, with a `let` ahead of it for each member it rests on that stands after its own. The certifier assumes the members in the order they stand, so one ahead is named and one after it is stated, once, however many of the others name it.
    ///
    /// `None` where a carrier stands at a type that names one stated so, which is stated within the literal the carrier is a parameter of.
    fn stated(&self, context: &mut Context, member: usize, value: &Term) -> Option<Term> {
        let mut rests_on = Vec::<(usize, &Term)>::new();
        for other in self
            .given
            .iter()
            .rev()
            .copied()
            .filter(|other| *other > member)
        {
            let name = &self.settling.names[other];
            if let Some(found) = &self.found[other]
                && (value.mentions_free(name)
                    || rests_on.iter().any(|(named, found)| {
                        found.mentions_free(name) || self.types[*named].mentions_free(name)
                    }))
            {
                rests_on.push((other, found));
            }
        }
        rests_on.reverse();

        let mut carriers = Vec::new();
        let value = opened_at_carriers(context, value, &mut carriers);
        let bindings = rests_on
            .iter()
            .map(|(other, found)| {
                (
                    self.settling.names[*other],
                    self.types[*other].clone(),
                    opened_at_carriers(context, found, &mut carriers),
                )
            })
            .collect();
        let names_one = |type_: &Term| {
            rests_on
                .iter()
                .any(|(other, _)| type_.mentions_free(&self.settling.names[*other]))
        };

        (!carriers.iter().any(|(_, _, type_)| names_one(type_)))
            .then(|| Term::func_marked(carriers, Term::let_block(bindings, value)))
    }

    /// Why the group is refused, a member of it having no value.
    ///
    /// **A value that a `Sort` stands in the way of is looked for first**, among every member that has none, since what it would do to one is what the author can act on: a pair it would hold one they may hold so by an arm that answers it, and one it would decide is told as any definition's is. The group is refused whatever that comes to, so where it spends the budget the report says that it may leave something out ([`Error::ran_out`]).
    fn refusal(&self, context: &mut Context, graded: &Graded) -> Result<Error, Error> {
        let without = (0..self.types.len())
            .filter(|member| self.found[*member].is_none())
            .collect::<Vec<_>>();
        if context.universes().written_sorts().open > 0 {
            for member in without
                .iter()
                .copied()
                .filter(|one| self.may_be_asked(*one))
            {
                for sorts in [SortsMay::BeOne, SortsMay::BeDecided] {
                    for from in EVERYWHERE {
                        let value = match self.look(context, ValueAsked { from, sorts }, member) {
                            Ok(Sighted::Value(value)) => value,
                            Ok(Sighted::Nothing { .. }) => continue,
                            Err(error) if error.is_exhausted() => {
                                let refused = self.no_value(context, graded, without[0], None);
                                return Ok(refused.ran_out());
                            }
                            Err(error) => return Err(error),
                        };
                        if sorts == SortsMay::BeDecided {
                            context.generalize_written_sorts()?;
                        }

                        return Ok(self.no_value(context, graded, member, Some(&value)));
                    }
                }
            }
        }

        Ok(self.no_value(context, graded, without[0], None))
    }

    /// `member` refused for having no value, `tying` one that would hold two of its sorts one.
    fn no_value(
        &self,
        context: &mut Context,
        graded: &Graded,
        member: usize,
        tying: Option<&Term>,
    ) -> Error {
        no_value(
            context,
            &self.settling.declared[member],
            &self.types[member],
            tying,
            self.stopped[member],
            graded.undescended(Some(member)),
        )
    }
}

/// The value `inhabitant` states, each carrier it rests on a local of its own, put after `carriers`.
fn opened_at_carriers(
    context: &mut Context,
    inhabitant: &Term,
    carriers: &mut Vec<(Plicity, Free, Term)>,
) -> Term {
    let Subterm::Func(Func { telescope }) = &**inhabitant else {
        unreachable!("an inhabitant is a function literal over the carriers it rests on");
    };
    let mut cursor = telescope.cursor();
    while let Some(Entry { mark, domain, .. }) = cursor.entry() {
        let name = context.fresh(None);
        carriers.push((mark, name, domain));
        cursor.advance(Term::free_var(&name));
    }

    cursor.body().expect("a cursor past every entry")
}

/// The closed calls of `members` that stand in `terms`, each once, in the order they stand in, so that which are worked out, where an allowance runs out, follows the text alone: every one, or, `outermost`, those that stand in no other.
fn closed_calls(terms: &[Term], members: &[Free], outermost: bool) -> Vec<Term> {
    let mut calls = Vec::new();
    let mut found = HashSet::new();
    for term in terms {
        term.walk(
            &mut HashSet::new(),
            |seen, term| {
                if !members.iter().any(|name| term.mentions_free(name))
                    || !seen.insert(term.identity())
                {
                    return Enter::Skip(());
                }
                let is_call = term.reach() == 0
                    && matches!(&**applied_head(term), Subterm::Var(var)
                        if var.as_free().is_some_and(|name| members.contains(name)));
                if is_call && found.insert(term.clone()) {
                    calls.push(term.clone());
                }

                match is_call && outermost {
                    true => Enter::Skip(()),
                    false => Enter::Descend,
                }
            },
            |_, _, _| (),
        );
    }

    calls
}

/// `term` with each term `computed` holds spelled as what it holds of it.
fn spelled_as(term: &Term, computed: &Rc<HashMap<Term, Term>>) -> Term {
    let computed = Rc::clone(computed);
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term| computed.get(term).cloned()));

    term.traverse(&mut visit)
}

/// What `call`, a closed call of one of `members`, comes to with each outermost such call inside that worked out in turn, or `None` where it stays the call it is: where one of those does, where a member is named otherwise, where it is a function, which a member short of its arguments comes to, or where it cannot be worked out. `came` holds what each call met so far came to.
///
/// **What it answers does not turn on which call is asked first.** Every call worked out is one the answer needs, so two that need one another have none, whichever is met inside the other. One that stands in the arguments of another is not needed where that one drops it, and is not worked out.
fn comes_to(
    context: &mut Context,
    call: &Term,
    members: &[Free],
    came: &mut HashMap<Term, Option<Term>>,
) -> Option<Term> {
    if let Some(answer) = came.get(call) {
        return answer.clone();
    }
    // One met again inside what it comes to stays a call there, so a type that holds itself has an end.
    came.insert(call.clone(), None);
    let reduct = reduce_with(context, call).ok()?;
    let reduct = zonk_solved_term_metas(context, &reduct);
    if matches!(&*reduct, Subterm::Func(_)) {
        return None;
    }
    let inside = closed_calls(slice::from_ref(&reduct), members, true)
        .into_iter()
        .map(|call| {
            recurse(|| comes_to(context, &call, members, came)).map(|reduct| (call, reduct))
        })
        .collect::<Option<HashMap<_, _>>>()?;
    let reduct = spelled_as(&reduct, &Rc::new(inside));
    if members.iter().any(|name| reduct.mentions_free(name)) {
        return None;
    }
    came.insert(call.clone(), Some(reduct.clone()));

    Some(reduct)
}

/// What a group closes to ([`Settling::close`]).
pub struct Closed {
    /// Each member's body, what is solved of it materialized.
    pub bodies: Vec<Term>,
    /// What each member states as its inhabitant, where the recursion is not shown to end.
    pub inhabitants: Vec<Option<Term>>,
}

impl Settling {
    /// Once every body is elaborated, and before a slot is filled: filling one wakes what waits on it, which must find it unfolded where it is. A group that does not descend is withheld for good, so nothing reads what a member is worth, and is refused where its members evaluate one another as they are initialized and erasure would compute neither ([`Settling::refuse_evaluation_cycle`]).
    pub fn settle(&self, context: &mut Context, bodies: &[Term]) -> Result<(), Error> {
        let graded = self.graded(context, bodies)?;
        let descends = graded.totality().is_total();
        context.note_descent(descends);
        if descends {
            for slot in &self.slots {
                context.unfold_rec_slot(*slot);
            }
            return Ok(());
        }
        context.withhold_group(&self.names, &self.declared, graded);

        self.refuse_evaluation_cycle(context, bodies)
    }

    /// Once what the bodies parked is retried, the bodies the group closes to, and what each member states as its inhabitant ([`inhabitant()`]): none where the group descends, judged again over the bodies as they stand now, since what elaboration filled in may have given a body a call and the answer is the certifier's over the terms the group closes to. Where such a call is all that keeps the group from descending, it is spelled by what it comes to ([`Self::filled_in_computed`]). Of a group that does not, one is found for each ([`Self::inhabited`]), whose levels close with the rest of the declaration's; the group is refused where a member has none ([`Error::NoValue`]).
    pub fn close(&self, context: &mut Context, bodies: &[Term]) -> Result<Closed, Error> {
        let mut graded = self.graded(context, bodies)?;
        let mut closed = bodies
            .iter()
            .map(|body| zonk_solved_term_metas(context, body))
            .collect::<Vec<_>>();
        if !graded.totality().is_total()
            && let Some(computed) = self.filled_in_computed(context, bodies)
        {
            let again = self.graded(context, &computed)?;
            if again.totality().is_total() {
                (closed, graded) = (computed, again);
            }
        }
        let bodies = closed;
        let descends = graded.totality().is_total();
        context.note_descent(descends);
        if descends {
            return Ok(Closed {
                bodies,
                inhabitants: vec![None; self.names.len()],
            });
        }
        self.refuse_evaluation_cycle(context, &bodies)?;
        // Nothing is asked of a declaration refused already: one that holds a goal, one whose levels no assignment meets, and one an argument of which nothing determined, each said as it closes. A search would give such an argument a value nobody wrote.
        let open = self
            .types
            .iter()
            .chain(&bodies)
            .any(|term| zonk_solved_term_metas(context, term).has_metavar());
        if open || context.holds_goals() || !context.universes().consistent() {
            return Ok(Closed {
                bodies,
                inhabitants: vec![None; self.names.len()],
            });
        }
        let inhabitants = self.inhabited(context, &graded, &bodies)?;

        Ok(Closed {
            bodies,
            inhabitants: inhabitants.into_iter().map(Some).collect(),
        })
    }

    /// `bodies`, materialized, with each call of a member that only elaboration names in them spelled by what it comes to: `empty(@Option(Nat))` for `empty(@Option(T(0)))`, and a `let`'s type the same way. `None` where there is none to spell so, or where the members stand for nothing.
    ///
    /// **A body tells the two apart.** A call its text makes names the member, and one a type elaboration filled in holds reads it through its slot, as the signatures are read, or, filled in once the slots hold the bodies, names it in what inference solved. The call alone is spelled otherwise, and all around it stands as it was written.
    ///
    /// **A call is kept, and graded as one, where it comes to no such term**: where a binder of the body stands in it, where what it comes to, with every call inside that worked out in turn, names a member still, or where working that out spends the allowance ([`FILLED_IN_ALLOWANCE`]). Asked only of a group that would otherwise not be shown to end, so it costs nothing anywhere else, and no other group's terms follow what a call computes.
    fn filled_in_computed(&self, context: &mut Context, bodies: &[Term]) -> Option<Vec<Term>> {
        if self
            .slots
            .iter()
            .any(|slot| context.is_withheld_rec_slot(*slot))
        {
            return None;
        }
        // Each slot under a name of its own, which the text cannot have written.
        let filled = self
            .slots
            .iter()
            .map(|_| context.fresh(None))
            .collect::<Vec<_>>();
        let renamed = self
            .names
            .iter()
            .copied()
            .zip(filled.iter().map(Term::free_var))
            .collect::<Vec<_>>();
        let bodies = bodies
            .iter()
            .map(|body| {
                zonk_naming_slots(context, body, &renamed, |id| {
                    match self.slots.iter().position(|slot| *slot == id) {
                        Some(member) => Some(filled[member]),
                        None => context.rec_slot_name(id).copied(),
                    }
                })
            })
            .collect::<Vec<_>>();
        let named = filled
            .iter()
            .copied()
            .zip(self.names.iter().map(Term::free_var))
            .collect::<Vec<_>>();

        let computed = context.aside(FILLED_IN_ALLOWANCE, |context| {
            let mut came = HashMap::new();
            closed_calls(&bodies, &filled, false)
                .into_iter()
                .filter_map(|call| {
                    let stated = call.substitute(&named);

                    comes_to(context, &stated, &self.names, &mut came).map(|reduct| (call, reduct))
                })
                .collect::<HashMap<_, _>>()
        });
        if computed.is_empty() {
            return None;
        }

        let computed = Rc::new(computed);
        Some(
            bodies
                .iter()
                .map(|body| spelled_as(body, &computed).substitute(&named))
                .collect(),
        )
    }

    /// The inhabitant of each member of the group `graded`, the members as they close, which do not descend ([`Valuing`]).
    fn inhabited(
        &self,
        context: &mut Context,
        graded: &Graded,
        bodies: &[Term],
    ) -> Result<Vec<Term>, Error> {
        let mut valuing = Valuing::of(context, self, bodies);
        valuing.settle(context)?;

        match valuing.stated.iter().cloned().collect::<Option<Vec<_>>>() {
            Some(stated) => Ok(stated),
            None => Err(valuing.refusal(context, graded)?),
        }
    }

    /// The members `term` names.
    fn named_in(&self, term: &Term) -> BTreeSet<usize> {
        (0..self.names.len())
            .filter(|member| term.mentions_free(&self.names[*member]))
            .collect()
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
                    filled: self.filled_in(context, &component, &reads),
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

    /// Of the members of `component`, which `reads` has evaluate one another, the first named where no text names it: what a parameter takes out of the cycle, a member that takes one being a function, whose body is read by nothing here. `None` where the text holds a cycle of its own, which is then what is to be mended, and of a witness, which takes no parameter for the asking.
    fn filled_in(
        &self,
        context: &Context,
        component: &[usize],
        reads: &[BTreeMap<usize, Option<Extent>>],
    ) -> Option<Global> {
        let written = component
            .iter()
            .map(|&member| {
                let mut named = BTreeSet::new();
                self.name_at_once(&self.written[member], &mut HashSet::new(), &mut named);
                named.retain(|named| component.contains(named));

                (member, named)
            })
            .collect::<BTreeMap<_, _>>();
        let cycles = strongly_connected(component.iter().copied(), |member| {
            written[&member].iter().copied()
        });
        if cycles
            .iter()
            .any(|cycle| cycle.len() > 1 || written[&cycle[0]].contains(&cycle[0]))
        {
            return None;
        }

        component
            .iter()
            .flat_map(|member| {
                let named = &written[member];
                reads[*member]
                    .keys()
                    .filter(move |read| !named.contains(*read))
            })
            .filter(|read| component.contains(read))
            .map(|read| self.declared[*read])
            .find(|name| !context.is_witness_declaration(name))
    }

    /// Keep in `named` the members `body`, a member's as it is written, names outside a lambda: [`Self::read_at_once`] of the text. A node `walked` holds is read once.
    fn name_at_once(
        &self,
        body: &Lowered,
        walked: &mut HashSet<usize>,
        named: &mut BTreeSet<usize>,
    ) {
        if !walked.insert(body.identity()) {
            return;
        }
        match &**body {
            Node::Core(Subterm::Func(_)) => return,
            Node::Core(Subterm::Instance(Instance { name, .. }))
            | Node::Transient(Transient::Name(name)) => {
                named.extend(self.declared.iter().position(|declared| declared == name));
            }
            _ => {}
        }
        recurse(|| {
            body.any_child_term(&mut |child| {
                self.name_at_once(child, walked, named);
                false
            })
        });
    }

    /// Whether the group the members close to over `bodies` descends, and the calls that say so.
    fn graded(&self, context: &mut Context, bodies: &[Term]) -> Result<Graded, Error> {
        let group = self.group(context, bodies);

        graded(context, &group)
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
