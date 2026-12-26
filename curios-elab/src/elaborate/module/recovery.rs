//! Per-item recovery: what a refused item leaves in the context and how it is taken back out, which items its refusal withholds, and how an attempt that read something unfinished is undone to be made again.
//!
//! **A refused item is undone and poisoned; an item that reaches a poisoned name is withheld, and its elaboration reports nothing.** Reaching is [`Item::reaches`]: by mention, by constructing a nominal type and through a registry entry; and two edges no lowered term shows, each met as it is read and answered [`Error::Poisoned`]: a witness a refused or withheld declaration declares, which resolution meets as a poisoned key, the one its signature is spelled at, whether or not it registered, and a name the elaboration writes that such a declaration declares, a derivation's helper or a lemma a proof applies, which is met unbound ([`Context::unbound_variable`]). The withheld item's report would restate the refusal it depends on, and that is the certifier's precedent: a dependent of a refused declaration says nothing in `curios-cert`'s recheck either.
//!
//! **What is undone** is everything another item could read: the item's declarations, its registry entries, its witness-table entries (each key poisoned in its place), what was recorded of each definition it declares ([`Program::forget_definition`](crate::Program::forget_definition)), the parked work it raised, the terms it recorded for the erasure obligations, the written binders its proofs read, its universe constraints, and every speculative scope its unwinding left open; and the written sites it opened, which the record of the attempt that stands reads its binders and their classes off, each opened at a type of its own attempt's state; and what its record would file of its text: the words resolved, the types its written places settled at, and the rows watched of its matches of one arm. **What is left** is what nothing reads: term metavariables it minted, which only its own terms mention and no module walk reaches; the universe metas beside them; and the caches, cleared wholesale as for a redefinition.
//!
//! **A void attempt is undone as a refused item is, and poisons nothing.** An attempt that read a declaration not yet elaborated concluded nothing ([`Context::need`]), so it leaves no refusal, no poisoned key and no dependent to withhold: its declaration goes back to what the unit seeded — a concept's edges as lowered, no registry entry of a family or a record, no binding, no table entry, a witness still declared under the key it is spelled at — and is attempted again once what it needed has elaborated.

use {
    crate::{Attempted, Context, Error, GoalSite},
    curios_core::{Definitions, Entrypoint, Global, Item},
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
    settled: usize,
    credited: usize,
    site: Option<Global>,
    lone_arms: usize,
    sites: usize,
}

impl ItemMark {
    /// Remember what an attempt beginning here may have to give back.
    pub fn begin(context: &Context) -> Self {
        Self {
            checked: context.checked_mark(),
            resolved: context.resolved_mark(),
            settled: context.settled_mark(),
            credited: context.credited_mark(),
            site: context.checked_site(),
            lone_arms: context.lone_arms_mark(),
            sites: context.sites_mark(),
        }
    }

    /// What a refusal and a void attempt alike take back before their declarations: the terms recorded for the erasure obligations, the words resolved, the places settled, the binders its proofs read, the rows of matches of one arm watched, the written sites opened, and the parked work.
    fn unwind(self, context: &mut Context) {
        context.truncate_checked(self.checked);
        context.truncate_resolved(self.resolved);
        context.truncate_settled(self.settled);
        context.truncate_credited(self.credited);
        context.truncate_lone_arms(self.lone_arms);
        context.truncate_sites(self.sites);
        context.restore_checked_site(self.site);
        context.take_parked();
        // The wake signals the item's solutions raised, now that nothing is parked to wake.
        context.wake_parked();
    }

    /// Close the universe stores as a successful boundary closes them, then abandon every speculative scope the unwinding left open: the brackets on the resolution cycle release by hand on their success paths, and an error unwinds past every one of them, so this is the one place a scope can be closed with no rollback pending.
    fn close(context: &mut Context) {
        context.finish_universe_transaction();
        context.abandon_universe_speculation();
    }

    /// Undo what a refused item wrote since [`ItemMark::begin`] and take its declarations out — see the module documentation for what is undone and what is left.
    pub fn undo(self, context: &mut Context, declared: &[Global]) {
        self.unwind(context);
        withdraw(context, declared);
        Self::close(context);
    }

    /// Undo an attempt that read something unfinished: what [`ItemMark::undo`] takes back, with nothing poisoned and the declarations left as `definitions` seeded them, for the attempt to be made again.
    pub fn void(
        self,
        context: &mut Context,
        definitions: &Definitions<Lowered>,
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
        // As `definitions` seeded them: the edges each lowered concept carries, a family's entry and a record's being registered by the attempt that elaborates them.
        let seeded = definitions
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

/// What a unit's walk came to, in item order ([`Survivors::into_parts`]).
pub struct Survived {
    pub items: Vec<Item>,
    pub refusals: Vec<Error>,
    pub obligations: Vec<Error>,
    pub held: Vec<Holding>,
}

/// The items elaborated so far, with the refusals and the broken erasure obligations recorded against their positions.
#[derive(Default)]
pub struct Survivors {
    kept: Vec<(ItemStamp, Item)>,
    /// Where `kept` holds the item declaring each name.
    declaring: HashMap<Global, usize>,
    refusals: Vec<(ItemStamp, Error)>,
    obligations: Vec<(ItemStamp, Error)>,
    held: Vec<Holding>,
}

impl Survivors {
    /// Keep an item that elaborated, with the erasure obligations it breaks: reported, and no refusal, since the item stands for the certifier to judge.
    pub fn keep(&mut self, stamp: ItemStamp, item: Item, obligations: Vec<Error>) {
        for name in item.declared_names() {
            self.declaring.insert(name, self.kept.len());
        }
        self.kept.push((stamp, item));
        self.obligations
            .extend(obligations.into_iter().map(|error| (stamp, error)));
    }

    /// Keep a declaration that wrote goals for their report. No item is produced for one that holds a goal: a unit that holds a goal is refused for the goal, whatever else it holds.
    pub fn hold(&mut self, holding: Holding) {
        self.held.push(holding);
    }

    /// Record `error` as `stamp`'s refusal — unless it says the item read what a refused declaration declares ([`Error::Poisoned`]), which is a dependent's silence rather than a report.
    pub fn refuse(&mut self, stamp: ItemStamp, error: Error) {
        if !matches!(error.raised(), Error::Poisoned) {
            self.refusals.push((stamp, error));
        }
    }

    /// The kept item declaring `name`, where one does.
    pub fn item(&self, name: &Global) -> Option<&Item> {
        self.declaring.get(name).map(|kept| &self.kept[*kept].1)
    }

    /// [`Survivors::item`], where the item breaks no erasure obligation.
    pub fn unbroken(&self, name: &Global) -> Option<&Item> {
        let (stamp, item) = &self.kept[*self.declaring.get(name)?];

        self.obligations
            .iter()
            .all(|(broken, _)| broken != stamp)
            .then_some(item)
    }

    /// The declarations that wrote goals.
    pub fn held(&self) -> &[Holding] {
        &self.held
    }

    /// Leave untold the obligations of the items written at `places`: those of a declaration that reads one holding a goal, which are judged once the goal is filled.
    pub fn hold_back(&mut self, places: &BTreeSet<usize>) {
        self.obligations
            .retain(|(stamp, _)| !places.contains(&stamp.0));
    }

    /// The kept items, the refusals and the broken obligations, each in item order — the entry's refusal after every item's — with the declarations that wrote goals, whose reports are ordered where they are made. Items elaborate when they are asked for, so the order they were kept in is not the module's.
    pub fn into_parts(mut self) -> Survived {
        self.kept.sort_by_key(|(stamp, _)| *stamp);
        self.refusals.sort_by_key(|(stamp, _)| *stamp);
        self.obligations.sort_by_key(|(stamp, _)| *stamp);

        Survived {
            items: self.kept.into_iter().map(|(_, item)| item).collect(),
            refusals: self.refusals.into_iter().map(|(_, error)| error).collect(),
            obligations: self
                .obligations
                .into_iter()
                .map(|(_, error)| error)
                .collect(),
            held: self.held,
        }
    }
}
