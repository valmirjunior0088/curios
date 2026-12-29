//! Per-item recovery: what a refused item leaves in the context and how it is taken back out, which items its refusal withholds, and how an attempt that read something unfinished is undone to be made again.
//!
//! **A refused item is undone and poisoned; an item that reaches a poisoned name is withheld, and its elaboration reports nothing.** Reaching is [`Item::reaches`]: by mention, by constructing a nominal type and through a registry entry; and three edges no lowered term shows, each met as it is read and answered [`Error::Poisoned`]: a witness a refused or withheld declaration declares, which resolution meets as a poisoned key, the one its signature is spelled at, whether or not it registered; a name the elaboration writes that such a declaration declares, a derivation's helper or a lemma a proof applies, which is met unbound ([`Context::unbound_variable`]); and what a form is read by, an operator's or a numeral's concept ([`Context::withheld_name`]) and the structure of a character or of a string pattern ([`Context::named_structure`]). A bound and a case no arm matches are answered so too where the search for them was denied a refused lemma ([`Refusal::denied`](crate::Refusal::denied)), and neither is what the item would have been refused for after it. The withheld item's report would restate the refusal it depends on, and that is the certifier's precedent: a dependent of a refused declaration says nothing in `curios-cert`'s recheck either.
//!
//! **What is undone** is everything another item could read: the item's declarations, its registry entries, its witness-table entries (each key poisoned in its place), what was recorded of each definition it declares ([`Program::forget_definition`](crate::Program::forget_definition)), the parked work it raised, the terms it recorded with what each settled at, the written binders its proofs read, its universe constraints, and every speculative scope its unwinding left open; and the written sites it opened, which the record of the attempt that stands reads its binders and their classes off, each opened at a type of its own attempt's state; and what its record would file of its text: the words resolved, the types its written places settled at, and the rows watched of its matches of one arm. **What is left** is what nothing reads: term metavariables it minted, which only its own terms mention and no module walk reaches; the universe metas beside them; and the caches, cleared wholesale as for a redefinition.
//!
//! **A void attempt is undone as a refused item is, and poisons nothing.** An attempt that read a declaration not yet elaborated concluded nothing ([`Context::need`]), so it leaves no refusal, no poisoned key and no dependent to withhold: its declaration goes back to what the unit seeded — a concept's edges as lowered, no registry entry of a family or a record, no binding, no table entry, a witness still declared under the key it is spelled at — and is attempted again once what it needed has elaborated.

use {
    crate::{Attempted, Context, Error, GoalSite, SitesMark},
    curios_core::{Declarations, Entrypoint, Global, Item},
    curios_surface::Lowered,
    std::collections::{BTreeSet, HashMap},
};

/// Where a declaration is written in its module, by its item's place, a recursion where its first member is, with the entry after the last item: what an item is kept and a refusal filed under, so both come back in item order whatever order the items elaborated in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct ItemStamp(pub usize);

/// The names whose declarations are refused or withheld: what another item must not reach.
#[derive(Clone)]
pub struct Poison {
    names: BTreeSet<Global>,
}

impl Poison {
    /// Poisoned before the first item: the names a lowering reported broken.
    pub fn seeded(names: BTreeSet<Global>) -> Self {
        Self { names }
    }

    /// Poison every one of `names`, what one declaration declares.
    pub fn declare(&mut self, names: &[Global]) {
        self.names.extend(names);
    }

    fn any(&self, names: &BTreeSet<Global>) -> bool {
        names.iter().any(|name| self.names.contains(name))
    }

    /// Whether `item`, as lowered, declares or reaches a poisoned name — the test before it is elaborated. Free when nothing is poisoned, which is every run that refuses nothing.
    pub fn reaches(&self, item: &Item<Lowered>) -> bool {
        if self.names.is_empty() {
            return false;
        }

        item.declared_names()
            .into_iter()
            .any(|name| self.names.contains(&name))
            || self.any(&item.reaches())
    }

    /// Whether `name` itself is poisoned — asked of a test the tail would schedule, by name, because a test a predecessor unit declared is no item of this module to reach.
    pub fn holds(&self, name: &Global) -> bool {
        self.names.contains(name)
    }

    /// Whether the entry reaches a poisoned name, through its body or its annotation.
    pub fn reaches_entry(&self, entry: &Entrypoint<Lowered>) -> bool {
        !self.names.is_empty() && self.any(&entry.reaches())
    }
}

/// Take a withheld declaration, declaring `names`, out, as [`withdraw`] takes a refused one: it never elaborates, so what is taken is what the unit seeded for it, a concept's edges and a witness's declared key.
///
/// **A withheld witness poisons the key it is spelled at.** It registers nothing, so no table entry stands under its name to poison in its place, and every consumer would report `no witness of C(T) found`: a second record for one mistake, at a declaration with nothing wrong with it. The key is known all the same, since a witness is declared under the key its signature spells before anything elaborates, and [`withdraw`] poisons that.
pub fn withhold(context: &mut Context, names: &[Global]) {
    withdraw(context, names);
}

/// Take `declared` out of every store another item could read: the witness table, poisoning each key a witness held; the witnesses the unit declares and has not elaborated, poisoning the key each was spelled at; the registries; what was recorded of each definition; and the declarations. Asked for a refused item, whose entries its own elaboration registered, and for a withheld one, of which the unit seeded a concept's edges alone.
pub fn withdraw(context: &mut Context, declared: &[Global]) {
    for name in declared {
        for (concept, key, module) in context.remove_witness(name) {
            context.poison_witness_key(concept, key, module);
        }
        context.withdraw_declared_witness(name);
        context.remove_induct(name);
        context.remove_struct(name);
        context.remove_concept(name);
        context.forget_definition(name);
        context.forget(name);
    }
}

/// Where an attempt at an item began, so what it wrote can be taken back when it is refused or void, or refused and then found void.
#[derive(Clone, Copy)]
pub struct ItemMark {
    checked: usize,
    resolved: usize,
    exposed: usize,
    settled: usize,
    credited: usize,
    lone_arms: usize,
    sites: SitesMark,
}

impl ItemMark {
    /// Remember what an attempt beginning here may have to give back.
    pub fn begin(context: &Context) -> Self {
        Self {
            checked: context.checked_mark(),
            resolved: context.resolved_mark(),
            exposed: context.exposed_mark(),
            settled: context.settled_mark(),
            credited: context.credited_mark(),
            lone_arms: context.lone_arms_mark(),
            sites: context.sites_mark(),
        }
    }

    /// What a refusal and a void attempt alike take back before their declarations: the terms recorded with what each settled at, the words resolved, what it states that opens a kept representation, the places settled, the binders its proofs read, the rows of matches of one arm watched, the written sites opened, and the parked work.
    fn unwind(self, context: &mut Context) {
        context.truncate_resolved(self.resolved);
        context.truncate_settled(self.settled);
        context.truncate_sites(self.sites);
        self.release(context);
    }

    /// What [`ItemMark::unwind`] takes back beside what the item's text says: the terms recorded, what it states that opens a kept representation, the binders its proofs read, the rows watched and the parked work.
    fn release(self, context: &mut Context) {
        context.truncate_checked(self.checked);
        context.truncate_exposed(self.exposed);
        context.truncate_credited(self.credited);
        context.truncate_lone_arms(self.lone_arms);
        context.take_parked();
        // The wake signals the item's solutions raised, now that nothing is parked to wake.
        context.wake_parked();
    }

    /// Take out an item that wrote a goal and cannot be published by its types alone: undone as a refused one is, but for what its text says, which its record answers with.
    pub fn take_out(self, context: &mut Context, declared: &[Global]) {
        self.release(context);
        withdraw(context, declared);
        Self::close(context);
    }

    /// Close the universe stores as a successful boundary closes them, then abandon every speculative scope the unwinding left open: the brackets on the resolution cycle release by hand on their success paths, and an error unwinds past every one of them, so this is the one place a scope can be closed with no rollback pending.
    fn close(context: &mut Context) {
        context.finish_universe_transaction();
        context.abandon_speculation();
    }

    /// Undo what a refused item wrote since [`ItemMark::begin`] and take its declarations out — see the module documentation for what is undone and what is left.
    pub fn undo(self, context: &mut Context, declared: &[Global]) {
        self.unwind(context);
        withdraw(context, declared);
        Self::close(context);
    }

    /// Undo an attempt that read something unfinished: what [`ItemMark::undo`] takes back, with nothing poisoned and the declarations left as `declarations` seeded them, for the attempt to be made again.
    pub fn void(
        self,
        context: &mut Context,
        declarations: &Declarations<Lowered>,
        declared: &[Global],
    ) {
        self.unwind(context);
        for name in declared {
            context.remove_witness(name);
            context.remove_induct(name);
            context.remove_struct(name);
            context.remove_concept(name);
            context.forget_definition(name);
            context.forget(name);
        }
        // As `declarations` seeded them: the edges each lowered concept carries, a family's entry and a record's being registered by the attempt that elaborates them.
        let seeded = declarations
            .nominals()
            .filter(|(name, _)| declared.contains(name));
        for (name, nominal) in seeded {
            if let Some(concept) = nominal.concept() {
                context
                    .register_concept(name, concept.clone())
                    .expect("the entry was just taken out");
            }
        }
        Self::close(context);
    }
}

/// A declaration that wrote goals: the state it elaborated in, which alone knows them, and its item as it elaborated, with where it holds them.
pub struct Holding {
    pub state: Attempted,
    pub item: Item,
    pub sites: Vec<GoalSite>,
}

/// A refusal, with the state its declaration was attempted in where a mismatch of it waits to be asked of the unit's own functions ([`Error::asks_own`]): the state alone knows the two types, as a goal's does its goal ([`Holding`]).
pub struct Refused {
    error: Error,
    state: Option<Attempted>,
}

impl Refused {
    /// Whether a mismatch of it waits for every declaration to finish.
    pub fn waits(&self) -> bool {
        self.state.is_some()
    }

    /// The refusal, what waited of it asked now that every declaration has finished ([`Error::ask_own`]).
    pub fn asked(self, context: &mut Context) -> Error {
        let Self { mut error, state } = self;
        if let Some(state) = state {
            context.within(state, |context| error.ask_own(context));
        }

        error
    }
}

/// What a unit's walk came to, in item order ([`Survivors::into_parts`]).
pub struct Survived {
    pub items: Vec<Item>,
    pub refusals: Vec<Refused>,
    pub held: Vec<Holding>,
}

/// The items elaborated so far, with the refusals recorded against their positions.
#[derive(Default)]
pub struct Survivors {
    kept: Vec<(ItemStamp, Item)>,
    /// Where `kept` holds the item declaring each name.
    declaring: HashMap<Global, usize>,
    refusals: Vec<(ItemStamp, Refused)>,
    held: Vec<Holding>,
}

impl Survivors {
    /// Keep an item that elaborated.
    pub fn keep(&mut self, stamp: ItemStamp, item: Item) {
        for name in item.declared_names() {
            self.declaring.insert(name, self.kept.len());
        }
        self.kept.push((stamp, item));
    }

    /// Keep a declaration that wrote goals for their report. No item is produced for one that holds a goal: a unit that holds a goal is refused for the goal, whatever else it holds.
    pub fn hold(&mut self, holding: Holding) {
        self.held.push(holding);
    }

    /// Record `error` as `stamp`'s refusal, taking the state of its attempt from `context` where a question of it waits ([`Refused`]) — unless it says the item read what a refused declaration declares ([`Error::Poisoned`]), which is a dependent's silence rather than a report.
    pub fn refuse(&mut self, context: &mut Context, stamp: ItemStamp, error: Error) {
        if !matches!(error.raised(), Error::Poisoned) {
            let state = error.asks_own().then(|| context.set_aside());
            self.refusals.push((stamp, Refused { error, state }));
        }
    }

    /// The kept item declaring `name`, where one does.
    pub fn item(&self, name: &Global) -> Option<&Item> {
        self.declaring.get(name).map(|kept| &self.kept[*kept].1)
    }

    /// The kept items and the refusals, each in item order — the entry's refusal after every item's — with the declarations that wrote goals, whose reports are ordered where they are made. Items elaborate when they are asked for, so the order they were kept in is not the module's.
    pub fn into_parts(mut self) -> Survived {
        self.kept.sort_by_key(|(stamp, _)| *stamp);
        self.refusals.sort_by_key(|(stamp, _)| *stamp);

        Survived {
            items: self.kept.into_iter().map(|(_, item)| item).collect(),
            refusals: self
                .refusals
                .into_iter()
                .map(|(_, refused)| refused)
                .collect(),
            held: self.held,
        }
    }
}
