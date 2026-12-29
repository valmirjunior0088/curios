//! Which of a unit's items the `unused-declaration` lint's roots reach, decided by a walk from every root where the unit is lowered whole, and kept with the unit so a lowering over it decides again only what its edit could have moved ([`Reachability`]). What the lint holds of and what it says is [`lint`](super::lint)'s.
//!
//! **Over a baseline, decided by a search, not a count.** An item is live where a root reaches it, so an item an edit could have moved — one lowered now, one whose readers or edges changed, one whose name an export now shows or no longer does — is decided by searching back through its readers for a root or an item already decided live. A search that runs out finds every item it passed dead too, since a root reaching one of them would reach the item. What changed of an item's liveness moves the items its edges reach, which are decided again in turn, so the lint's dead items are the ones a whole walk finds.

use {
    super::{
        Gone, LoweredItem, PublicInterface, Records, Table, is_reportable, kept,
        unused_declaration, unused_module,
    },
    curios_common::{Mount, Persistent, Qualifier, Sorted, Span},
    curios_surface::{LineName, LineNamed, LineRole, Lint, Lowered},
    curios_tracing::profile,
    std::{
        collections::{BTreeSet, HashMap, HashSet},
        rc::Rc,
    },
};

/// What reaches each of a unit's items: see the module documentation.
#[derive(Clone, Default)]
pub struct Reachability {
    /// The first name of every item no root reaches.
    dead: Persistent<curios_core::Global, ()>,
    /// The first names of the items whose edges reach each name.
    readers: Persistent<curios_core::Global, Vec<curios_core::Global>>,
    /// The modules a consumer outside the unit reaches through public children from a prefix the unit claims, whose bindings are roots.
    open: Rc<BTreeSet<Qualifier>>,
    /// The names the entry's terms name, each a root.
    entry: Rc<BTreeSet<curios_core::Global>>,
    /// The names the procedure that proves a bound may write into a proof, each a root ([`prover_roots`](super::prover_roots)).
    prover: Rc<BTreeSet<curios_core::Global>>,
    /// How many definitions each module declares that it stands for, by the module: those the lint may report, and the witnesses and tests, which it never does ([`Items::standing`]).
    standing: Sorted<Qualifier, usize>,
}

/// What the unit's reader is told of what no root reaches ([`Reachability::lints`]).
pub struct Told {
    pub lints: Vec<Lint>,
    /// The modules told whole, whose subtrees go with them.
    pub modules: BTreeSet<Qualifier>,
}

/// A unit's items as the lint reads them, by place: what each declares and what was taken of it where it was lowered.
#[derive(Clone, Copy)]
pub struct Items<'u> {
    pub items: &'u curios_core::Items<Lowered>,
    pub places: &'u curios_core::Places,
    pub records: &'u Records,
}

/// What one edit changed of what an item's liveness reads ([`Reachability::revised`]): `gone` holds the baseline's declarations the walk did not keep, with the names they declared, `made` the places of the items lowered now, `renamed` each kept witness named otherwise, `exported` every name whose exports may have changed, `entry` what the entry's terms name now, and `prover` what the procedure that proves a bound may write now.
pub struct Edit<'e> {
    pub gone: &'e [Gone<'e>],
    pub made: &'e [usize],
    pub renamed: &'e [(curios_core::Global, curios_core::Global)],
    pub exported: &'e BTreeSet<Qualifier>,
    pub entry: BTreeSet<curios_core::Global>,
    pub prover: BTreeSet<curios_core::Global>,
}

impl<'u> Items<'u> {
    /// What was taken of the item at `place` where it was lowered.
    pub fn facts(&self, place: usize) -> &'u LoweredItem {
        let (first, record) = self
            .records
            .before(position(place) + 1)
            .expect("every item is a declaration's");
        let mut at = place_of(first);
        let mut index = 0;
        while at != place {
            at = self
                .items
                .place_after(at)
                .expect("a declaration's items stand together");
            index += 1;
        }

        &record.facts()[index]
    }

    /// The place of the item declaring `name`, where the unit declares it.
    fn place(&self, name: &curios_core::Global) -> Option<usize> {
        self.places.place(name).map(|place| place.item())
    }

    fn first(&self, place: usize) -> curios_core::Global {
        *self
            .items
            .first_name(place)
            .expect("an item declares a name")
    }

    /// Whether the item at `place` is a root wherever it stands: a test, a witness, or a declaration a `_` keeps unused.
    fn rooted(&self, place: usize) -> bool {
        self.items.declared(place).iter().any(|(_, declared)| {
            matches!(
                declared,
                curios_core::Declared::Witness | curios_core::Declared::Test
            )
        }) || self
            .reportable(place)
            .iter()
            .any(|(_, name)| name.qualifier().is_some_and(kept))
    }

    /// The names of the item at `place` the lint may report, each a module's: those of the definitions a reader wrote under their own name.
    fn reportable(&self, place: usize) -> Vec<(usize, curios_core::Global)> {
        self.items
            .declared(place)
            .into_iter()
            .enumerate()
            .filter(|(_, (_, declared))| is_reportable(*declared))
            .map(|(index, (name, _))| (index, name))
            .collect()
    }

    /// The module of each definition of the item at `place` that its module stands for: one the lint may report, a witness or a test. A module every one of these of which is dead holds nothing anyone reads, where one holding a live witness is read by whatever resolves to it.
    fn standing(&self, place: usize) -> Vec<Qualifier> {
        self.items
            .declared(place)
            .into_iter()
            .filter(|(_, declared)| {
                is_reportable(*declared)
                    || matches!(
                        declared,
                        curios_core::Declared::Witness | curios_core::Declared::Test
                    )
            })
            .map(|(name, _)| module_of(&name))
            .collect()
    }
}

/// Whether `module`, or a module it exports, hands on what stands outside it: a `pub use` of another module's, which an import through it may read, where no reference says that it did. What a module it keeps private hands on is read from within `module` alone, and goes with it.
fn hands_on(public: &Table<PublicInterface>, module: &Qualifier) -> bool {
    let mut seen = BTreeSet::new();
    let mut pending = vec![*module];
    while let Some(at) = pending.pop() {
        if !seen.insert(at) {
            continue;
        }
        let Some(held) = public.get(&at) else {
            continue;
        };
        // A declaration stands in the scope above its name: one beside `module` that bears its name is at its very path, and is none of it.
        let scope_outside = held
            .children
            .values()
            .any(|entry| !entry.target.is_within(module));
        let declaration_outside = held
            .bindings
            .values()
            .any(|entry| !entry.target.without_last().is_within(module));
        if scope_outside || declaration_outside {
            return true;
        }
        pending.extend(held.children.values().map(|entry| entry.target));
    }

    false
}

/// The modules a consumer outside the unit reaches through public children from `own`'s prefixes.
fn open_modules(public: &Table<PublicInterface>, own: &[Mount]) -> BTreeSet<Qualifier> {
    let mut open = BTreeSet::new();
    let mut pending = own.iter().map(|mount| mount.prefix).collect::<Vec<_>>();
    while let Some(module) = pending.pop() {
        if !open.insert(module) {
            continue;
        }
        if let Some(interface) = public.get(&module) {
            pending.extend(interface.children.values().map(|entry| entry.target));
        }
    }

    open
}

/// The names `entry`'s terms name.
pub fn entry_names(
    entry: Option<&curios_core::Entrypoint<Lowered>>,
) -> BTreeSet<curios_core::Global> {
    entry
        .map(curios_core::Entrypoint::reaches)
        .unwrap_or_default()
}

/// The module a definition's name is declared in: what the lint folds a module by, since a declaration may bear the name of a module beside it and stands in neither it nor what it holds.
pub fn module_of(name: &curios_core::Global) -> Qualifier {
    match name {
        curios_core::Global::Authored(name) => name.without_last(),
        curios_core::Global::Witness(id) => *id.module(),
    }
}

impl Reachability {
    /// What reaches each item of `items`, the items of a unit whose export view is `public`, which claims `own`, whose entry's terms name `entry`, and in which the procedure that proves a bound may write `prover`: every item's edges read backwards, and the items its roots reach.
    pub(super) fn of(
        items: Items<'_>,
        public: &Table<PublicInterface>,
        own: &[Mount],
        entry: BTreeSet<curios_core::Global>,
        prover: BTreeSet<curios_core::Global>,
    ) -> Self {
        profile!("reachability::of");
        let open = open_modules(public, own);
        let mut gathered = HashMap::<curios_core::Global, Vec<curios_core::Global>>::new();
        let mut standing = HashMap::<Qualifier, usize>::new();
        let mut pending = Vec::new();
        for place in items.items.places() {
            let first = items.first(place);
            for name in &items.facts(place).reaches {
                gathered.entry(*name).or_default().push(first);
            }
            for module in items.standing(place) {
                *standing.entry(module).or_default() += 1;
            }
            if items.rooted(place) {
                pending.push(place);
            }
        }
        for module in &open {
            if let Some(interface) = public.get(module) {
                for entry in interface.bindings.values() {
                    pending.extend(items.place(&curios_core::Global::Authored(entry.target)));
                }
            }
        }
        pending.extend(
            entry
                .iter()
                .chain(&prover)
                .filter_map(|name| items.place(name)),
        );
        let mut reached = HashSet::new();
        while let Some(place) = pending.pop() {
            if !reached.insert(place) {
                continue;
            }
            pending.extend(
                items
                    .facts(place)
                    .reaches
                    .iter()
                    .filter_map(|name| items.place(name)),
            );
        }

        let mut state = Self {
            open: Rc::new(open),
            entry: Rc::new(entry),
            prover: Rc::new(prover),
            ..Self::default()
        };
        for place in items.items.places() {
            if !reached.contains(&place) {
                state.dead.insert(items.first(place), ());
            }
        }
        #[expect(
            clippy::iter_over_hash_type,
            reason = "a persistent map holds the same entries whatever order they arrive in"
        )]
        for (name, read) in gathered {
            state.readers.insert(name, read);
        }
        #[expect(
            clippy::iter_over_hash_type,
            reason = "a sorted map holds the same entries whatever order they arrive in"
        )]
        for (module, count) in standing {
            state.standing.insert(module, count);
        }

        state
    }

    /// These, of a baseline whose items were `then`, made what reaches each of `now`'s, a version of them, over what `edit` changed. The modules open to a consumer are the baseline's: where an edit may have moved one, the caller decides every item again ([`Reachability::of`]).
    pub(super) fn revised(
        &self,
        then: Items<'_>,
        now: Items<'_>,
        edit: Edit<'_>,
        audiences: &dyn Fn(&Qualifier) -> Vec<(Qualifier, String)>,
    ) -> Self {
        profile!("reachability::revised");
        let Edit {
            gone,
            made,
            renamed,
            exported,
            entry,
            prover,
        } = edit;
        let mut state = self.clone();
        let mut candidates = Vec::<curios_core::Global>::new();

        // The edges and the counts of what was taken away, then of what was lowered now.
        for gone in gone {
            for &place in &gone.places {
                let first = then.first(place);
                for name in &then.facts(place).reaches {
                    state.unread(name, &first);
                    candidates.push(*name);
                }
                for module in then.standing(place) {
                    state.count(module, false);
                }
                state.dead.remove(&first);
            }
        }
        for &place in made {
            let first = now.first(place);
            for name in &now.facts(place).reaches {
                state.read(name, first);
                candidates.push(*name);
            }
            for module in now.standing(place) {
                state.count(module, true);
            }
            candidates.push(first);
        }
        // A kept witness named otherwise reads what it read under the name it takes now.
        for (then_name, now_name) in renamed {
            let Some(place) = now.place(now_name) else {
                continue;
            };
            if now.first(place) != *now_name {
                continue;
            }
            for name in &now.facts(place).reaches {
                state.unread(name, then_name);
                state.read(name, *now_name);
            }
        }
        candidates.extend(
            exported
                .iter()
                .map(|name| curios_core::Global::Authored(*name)),
        );
        candidates.extend(
            state
                .entry
                .symmetric_difference(&entry)
                .copied()
                .collect::<Vec<_>>(),
        );
        state.entry = Rc::new(entry);
        candidates.extend(
            state
                .prover
                .symmetric_difference(&prover)
                .copied()
                .collect::<Vec<_>>(),
        );
        state.prover = Rc::new(prover);

        // Each candidate decided, and what its liveness moved decided after it.
        let root = |place: usize, state: &Self| {
            now.rooted(place)
                || now.items.names(place).iter().any(|name| {
                    state.entry.contains(name)
                        || state.prover.contains(name)
                        || name.qualifier().is_some_and(|path| {
                            audiences(path)
                                .iter()
                                .any(|(module, _)| state.open.contains(module))
                        })
                })
        };
        let mut decided = HashMap::<curios_core::Global, bool>::new();
        let mut pending = candidates
            .iter()
            .filter_map(|name| now.place(name))
            .collect::<Vec<_>>();
        while let Some(place) = pending.pop() {
            let first = now.first(place);
            if decided.contains_key(&first) {
                continue;
            }
            let (live, passed) = state.search(place, now, &decided, &root);
            let changed = passed.iter().filter(|(first, _)| {
                decided.insert(*first, live);
                state.dead.contains_key(first) == live
            });
            let moved = changed.map(|(_, place)| *place).collect::<Vec<_>>();
            for place in moved {
                let first = now.first(place);
                match live {
                    true => {
                        state.dead.remove(&first);
                    }
                    false => state.dead.insert(first, ()),
                }
                pending.extend(
                    now.facts(place)
                        .reaches
                        .iter()
                        .filter_map(|name| now.place(name)),
                );
            }
        }

        state
    }

    /// Whether a root reaches the item at `place` of `items`, searching back through its readers, beside the first name and place of each item passed: the item alone where it is live, and every item the search passed where it is not.
    fn search(
        &self,
        place: usize,
        items: Items<'_>,
        decided: &HashMap<curios_core::Global, bool>,
        root: &dyn Fn(usize, &Self) -> bool,
    ) -> (bool, Vec<(curios_core::Global, usize)>) {
        let start = (items.first(place), place);
        let mut passed = vec![start];
        let mut seen = HashSet::from([start.0]);
        let mut index = 0;
        while let Some(&(first, at)) = passed.get(index) {
            index += 1;
            if decided.get(&first) == Some(&true) || root(at, self) {
                return (true, vec![start]);
            }
            for name in items.items.names(at) {
                for reader in self.readers.get(&name).into_iter().flatten() {
                    if decided.get(reader) == Some(&false) || !seen.insert(*reader) {
                        continue;
                    }
                    if let Some(place) = items.place(reader) {
                        passed.push((*reader, place));
                    }
                }
            }
        }

        (false, passed)
    }

    fn read(&mut self, name: &curios_core::Global, reader: curios_core::Global) {
        let mut held = self.readers.get(name).cloned().unwrap_or_default();
        held.push(reader);
        self.readers.insert(*name, held);
    }

    fn unread(&mut self, name: &curios_core::Global, reader: &curios_core::Global) {
        let Some(held) = self.readers.get(name) else {
            return;
        };
        let mut held = held.clone();
        if let Some(at) = held.iter().position(|held| held == reader) {
            held.remove(at);
        }
        match held.is_empty() {
            true => {
                self.readers.remove(name);
            }
            false => self.readers.insert(*name, held),
        }
    }

    fn count(&mut self, module: Qualifier, more: bool) {
        let held = self.standing.get(&module).copied().unwrap_or_default();
        let count = match more {
            true => held + 1,
            false => held.saturating_sub(1),
        };
        match count {
            0 => {
                self.standing.remove(&module);
            }
            count => self.standing.insert(module, count),
        }
    }

    /// The `unused-declaration` lints of `items`, read off the items these say no root reaches: each dead declaration a reader wrote, and each private module that stands for nothing live and hands nothing on ([`hands_on`]), once, its subtree folded into it. `public` is the unit's export view, `child` gives whether a module declares a child of a label public, `mod_spans` where each module was written, and `place_module` where in its parent's namespace a module's lint stands.
    pub(super) fn lints(
        &self,
        items: Items<'_>,
        public: &Table<PublicInterface>,
        child: &dyn Fn(&Qualifier, &str) -> Option<bool>,
        mod_spans: &HashMap<Qualifier, Span>,
        place_module: &dyn Fn(&Qualifier) -> Option<curios_core::Extent>,
    ) -> Told {
        // Every dead reportable name, and the ones a reader wrote, with where each is written.
        let mut dead_names = Vec::new();
        let mut written = Vec::new();
        for (first, ()) in self.dead.iter() {
            let Some(place) = items.place(first) else {
                continue;
            };
            let facts = items.facts(place);
            for (index, name) in items.reportable(place) {
                dead_names.push(name);
                let Some(label) = facts
                    .definitions
                    .get(index)
                    .and_then(|declared| declared.label)
                else {
                    continue;
                };
                written.push((name, label));
            }
        }

        // Every module the lint may fold: one holding a declaration it reports.
        let mut modules = written
            .iter()
            .filter_map(|(name, _)| name.qualifier())
            .flat_map(|path| {
                let mut ancestors = Vec::new();
                let mut module = path.without_last();
                while !module.is_root() {
                    ancestors.push(module);
                    module = module.without_last();
                }
                ancestors
            })
            .filter(|module| mod_spans.contains_key(module))
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect::<Vec<_>>();
        modules.sort_by_key(|module| module.segments().len());
        let mut dead_modules = BTreeSet::new();
        for module in modules {
            let private = child(&module.without_last(), module.last()) == Some(false);
            let within = |name: &curios_core::Global| module_of(name).is_within(&module);
            let total = self.standing_within(&module);
            let dead = dead_names.iter().filter(|name| within(name)).count();
            let has_dead = written.iter().any(|(name, _)| within(name));
            let folded = dead_modules
                .iter()
                .any(|dead: &Qualifier| module.is_within(dead));
            if private && has_dead && total == dead && !folded && !hands_on(public, &module) {
                dead_modules.insert(module);
            }
        }

        let mut lints = dead_modules
            .iter()
            .map(|module| {
                // `pub` would hand out nothing of a module that exports nothing.
                let exports = public
                    .get(module)
                    .is_some_and(|held| !held.bindings.is_empty() || !held.children.is_empty());
                let opens = exports && self.open.contains(&module.without_last());
                unused_module(module, place_module(module), opens)
            })
            .collect::<Vec<_>>();
        lints.extend(
            written
                .iter()
                .filter(|(name, _)| {
                    let declaring = module_of(name);
                    !dead_modules.iter().any(|dead| declaring.is_within(dead))
                })
                .map(|(name, label)| {
                    unused_declaration(name, *label, self.open.contains(&module_of(name)))
                }),
        );

        Told {
            lints,
            modules: dead_modules,
        }
    }

    /// Where each `use` line of `lines` writes a selection that names nothing once what is told is deleted: everything it names is dead, a declaration with its item, and a module where `modules`, those told whole, hold it. Whoever reads such a selection is dead too, and what an open module hands on is a root, so neither is asked. A line in a module told whole goes with it.
    pub(super) fn dead_selections<'l>(
        &self,
        items: Items<'_>,
        modules: &BTreeSet<Qualifier>,
        lines: impl Iterator<Item = &'l LineName>,
    ) -> Vec<curios_core::Extent> {
        let told = |module: &Qualifier| modules.iter().any(|told| module.is_within(told));
        // A selection naming a declaration and a module writes both at its one place, one after the other.
        let mut selections = Vec::<(curios_core::Extent, bool)>::new();
        for line in lines {
            if !matches!(line.role, LineRole::Brings { .. })
                || matches!(line.at.anchor.anchored(), curios_core::Anchored::Namespace(body) if told(body))
            {
                continue;
            }
            let dead = match &line.names {
                LineNamed::Declaration(name) => items
                    .place(name)
                    .is_some_and(|place| self.dead.contains_key(&items.first(place))),
                LineNamed::Module(module) => told(module),
            };
            match selections.last_mut() {
                Some((at, all)) if *at == line.at => *all &= dead,
                _ => selections.push((line.at, dead)),
            }
        }

        selections
            .into_iter()
            .filter(|(_, dead)| *dead)
            .map(|(at, _)| at)
            .collect()
    }

    /// How many definitions `module` and every module under it stand for ([`Items::standing`]).
    fn standing_within(&self, module: &Qualifier) -> usize {
        let mut total = self.standing.get(module).copied().unwrap_or_default();
        let mut at = *module;
        while let Some((next, count)) = self.standing.after(&at) {
            if !next.is_within(module) {
                break;
            }
            total += count;
            at = *next;
        }

        total
    }
}

/// A place as a record's key.
fn position(place: usize) -> i64 {
    i64::try_from(place).expect("a place is counted in an i64")
}

/// The place a record's key is.
fn place_of(position: i64) -> usize {
    usize::try_from(position).expect("a place is not negative")
}
