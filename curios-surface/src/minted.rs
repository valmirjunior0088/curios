//! What a unit's lowering minted and found, declaration by declaration ([`Minted`]): the table lowering hands elaboration beside the module, each declaration's entry a [`Mints`].
//!
//! It is this crate's and not Core's: lowering writes it, elaboration reads it, and no stage after elaboration has a use for it, so the trusted representation carries none of it.

use {
    crate::Lint,
    curios_common::{Blob, Digest, InKeyOrder, Qualifier, Records, Sorted},
    curios_core::{Binds, Extent, Free, Global, Unread, Unresolved, WrittenBinder},
    std::{
        collections::{BTreeMap, HashMap},
        rc::Rc,
        sync::LazyLock,
    },
};

/// What the lowering of one source declaration minted and found, within the declaration: the binder identities it minted, which the elaborator's counter starts above so nothing it mints is an identity a lowered term already holds, and the sites and facts elaboration reads beside it. Its holes and sorts it mints none of: each is a transient whose metavariable, level or quality elaboration mints ([`Transient::Hole`](crate::Transient::Hole), [`Transient::Sort`](crate::Transient::Sort)).
#[derive(Debug, Clone, Default, PartialEq)]
#[curios_archive::archived]
pub struct Mints {
    /// The module the declaration is written in, its island: where a reader of the names it declares stands, and whom a private representation it declares is open to, which is every module within this one. The entry's is where the unit's lowering stood at its close, and no reader asks it: an entry declares no name, and its reader stands at the root. Held here because a name does not say it: a constructor is named under its family and a witness by no path, each written where its declaration is, and an elaborated item states none, so no stage after elaboration answers for one.
    pub island: Qualifier,
    /// Binder identities. A lowered scope is closed before the elaborator sees it, so the ones that survive into a lowered term are the unbound names — each lowered to a free local that elaboration must report rather than find bound.
    pub binders: u64,
    /// Why each of those names resolved to nothing, by the binder it lowered to: what elaboration reports where it meets the binder ([`Unresolved`]). Held here, with the counter the binder was minted from, because a binder's index means something within its declaration alone: a table of the unit's would have two declarations answer for one another's names. Empty for every declaration of a unit that compiles.
    pub unbound: BTreeMap<Free, Unresolved>,
    /// Every written site of the declaration no written name reads, each by the definition it is written in ([`Unread`]): what elaboration decides the binder lints from where it files the declaration's record, beside what the proofs it wrote read. Held here, as `unbound` is, because a written binder's place means something within its declaration alone.
    pub unread: Vec<Unread>,
    /// Where each written binder of the declaration stands, read or not, and what it binds ([`Binds`]): what a place answers it is bound at, and answers it as. Held here, as `unread` is, because a written binder's place means something within its declaration alone.
    pub written: Vec<(WrittenBinder, Extent, Binds)>,
    /// Each written binder of the declaration that states no type where its form takes one: a lambda's parameter or a `let`'s binder written as a name with no annotation. What a type hint stands beside, where a reader could write the type the binder was opened at. Held here, as `written` is.
    pub untyped: Vec<WrittenBinder>,
    /// Every use of a written binder that hides what the module's scope binds under its name ([`Hiding`]): what a mismatch at the use names beside its report. Held here, as `written` is.
    pub hides: Vec<Hiding>,
    /// Where each bare name of the declaration is written that the module's scope resolved, whatever binds it there: what a place's answer at the name states the `use` line of, where one brought the binding ([`Imports::bringing`](crate::Imports::bringing)). Held here, as `hides` is: the name's place and never the line's, so a declaration kept while a line above it is edited holds what a whole lowering of it holds, and every bare name the scope answered, so a lowering is a function of its text and the names it resolved.
    pub bare: Vec<Extent>,
    /// Every name the lowering resolved into a node rather than into a term, where it is written: a literal's or a structure pattern's head, which no lowered term holds at its place. What a place's answer reads beside the names its terms write. Held here, as `written` is.
    pub named: Vec<(Extent, Global)>,
    /// Every segment of a path that reaches a module a `mod` line declares, where it is written, with the module: what a place's answer reads of a module. A segment reaching a declaration's namespace — a family's constructors, a concept's methods — is a name of the declaration (`named`). Held here, as `written` is.
    pub modules: Vec<(Extent, Qualifier)>,
    /// Every contextual word that opened a member of the declaration, where it is written: `and` before a group's later member, `test`, `concept` or `satisfy` at an item's head, which a question about a file classes as the language's. Held here, as `modules` is, since no lowered term stands where a word is written.
    pub words: Vec<Extent>,
    /// The lints the lowering decided of the declaration, whose last fact is the text as written: a final arm's binder that renames the name its match's head is (`renaming-binder`). Held here, beside the sites elaboration decides the rest from, as the declaration's record of what its lowering found.
    pub lints: Vec<Lint>,
}

impl Mints {
    /// These mints with every written site of a definition `names` maps re-keyed to the name it maps it to: a witness's, lowered under its place in its module and then named by what its signature spells.
    pub fn renamed(&self, names: &BTreeMap<Global, Global>) -> Self {
        Self {
            unread: self.unread.iter().map(|site| site.renamed(names)).collect(),
            written: self
                .written
                .iter()
                .map(|(binder, at, binds)| (binder.renamed(names), *at, *binds))
                .collect(),
            untyped: self
                .untyped
                .iter()
                .map(|binder| binder.renamed(names))
                .collect(),
            named: self
                .named
                .iter()
                .map(|(at, named)| (*at, names.get(named).copied().unwrap_or(*named)))
                .collect(),
            ..self.clone()
        }
    }
}

/// A use of a written binder that hides what the module's scope binds under its name: where the use stands, where the binder does, and the declaration the module's scope binds there, which the use does not reach.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub struct Hiding {
    pub at: Extent,
    pub bound: Extent,
    pub hides: Global,
}

/// What one unit's lowering minted, declaration by declaration — the whole of what the lowering hands elaboration beside the module.
///
/// **Within the declaration, never across declarations.** Every counter starts at zero for each source declaration, and the items one declaration lowers to — a type former with its constructors — share its identities and its keys, a written type copied into several of them being one sort. So what a declaration's lowered form holds depends on nothing written before it, and neither does what its elaboration mints above it: an edit to one declaration renumbers no other. No stored term carries a local, a metavariable or a universe metavariable (`validate_stored_identities`, `validate_universes`), so nothing another declaration or a predecessor minted can meet a declaration's walk.
///
/// **Beside the module, never on it.** What it holds is read where elaboration begins a declaration's attempt and where it reports and lints the declaration, and means nothing to any stage after it; carried on the [`Definitions`](curios_core::Definitions) every stage shares, it would be a field each later one had to prove empty, and one the certifier could reach.
///
/// **By name, persistent**, so what a unit lowered over a baseline minted is the baseline's with the names of what it lowered again placed again; the names of one declaration share its entry.
///
/// **The declarations of each module a blob of its own**, stored apart from the unit ([`Records`]): the unit's own report, its lints, a question about a place of its text and its own recompile read them, and a unit compiled after it reads where each declaration is written alone ([`Islands`]).
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Minted {
    /// What the declaration each top-level name was lowered from minted.
    pub from: Sorted<Global, Rc<Mints>>,
    /// What the entry minted, the term a program closes with.
    pub entry: Mints,
}

impl Minted {
    /// What the declaration `name` was lowered from minted. A name no lowering recorded — a module built by hand — minted nothing, and its island is asked by [`Minted::island`], never read off this.
    pub fn of(&self, name: &Global) -> &Mints {
        static NOTHING: LazyLock<Mints> = LazyLock::new(Mints::default);

        self.from.get(name).map_or(&NOTHING, Rc::as_ref)
    }

    /// The module `name` is declared in: the one the declaration it was lowered from is written in ([`Mints::island`]), or, for a name no lowering recorded, where the name itself stands ([`island_as_named`]).
    pub fn island(&self, name: &Global) -> Qualifier {
        self.from
            .get(name)
            .map_or_else(|| island_as_named(name), |mints| mints.island)
    }

    /// The entry the declaration `name` was lowered from shares among its names, where a lowering recorded one.
    pub fn shared(&self, name: &Global) -> Option<&Rc<Mints>> {
        self.from.get(name)
    }

    /// Record that a declaration lowered to `names` minted `mints`.
    pub fn declare(&mut self, mints: &Rc<Mints>, names: impl IntoIterator<Item = Global>) {
        for name in names {
            self.from.insert(name, Rc::clone(mints));
        }
    }

    /// Record what each name `names` maps was lowered from under the name it maps it to instead, every written site re-keyed through the whole map.
    ///
    /// **The names of one declaration share its entry, so they are renamed together**: two witnesses declared as one group each hold the other's sites, and an entry re-keyed for one name at a time would leave the other under the name it no longer has. Each entry is re-keyed once, and every name holding it, renamed or not, holds the result. Every renamed name is taken out before any is placed, since a witness may take the name another held.
    pub fn rename(&mut self, names: &BTreeMap<Global, Global>) {
        let held = names
            .keys()
            .filter_map(|name| self.from.remove(name).map(|mints| (*name, mints)))
            .collect::<Vec<_>>();
        let mut entries: Vec<(Rc<Mints>, Rc<Mints>)> = Vec::new();
        for (_, mints) in &held {
            if !entries.iter().any(|(was, _)| Rc::ptr_eq(was, mints)) {
                entries.push((Rc::clone(mints), Rc::new(mints.renamed(names))));
            }
        }
        let now = |mints: &Rc<Mints>| {
            entries
                .iter()
                .find(|(was, _)| Rc::ptr_eq(was, mints))
                .map(|(_, now)| Rc::clone(now))
        };
        let kept = self
            .from
            .iter()
            .filter_map(|(name, mints)| now(mints).map(|now| (*name, now)))
            .collect::<Vec<_>>();
        for (name, now) in kept {
            self.from.insert(name, now);
        }
        for (name, mints) in held {
            let entry = now(&mints).expect("every held entry is re-keyed");
            self.from.insert(names[&name], entry);
        }
    }

    /// Forget what `name` was lowered from.
    pub fn forget(&mut self, name: &Global) {
        self.from.remove(name);
    }

    /// Every name a lowering recorded, with what its declaration minted, in the names' order.
    pub fn each(&self) -> impl Iterator<Item = (&Global, &Mints)> {
        self.from.iter().map(|(name, mints)| (name, &**mints))
    }
}

/// The island of a name no lowering recorded, in a module built by hand or read from Curios/Core, which states none: where the name itself stands, a witness in the module its identity names and any other name in its parent.
pub fn island_as_named(name: &Global) -> Qualifier {
    match name {
        Global::Authored(path) => path.without_last(),
        Global::Witness(id) => *id.module(),
    }
}

/// What the declarations written in one module minted, as a cabinet keeps it, a blob of its own: each declaration's entry once, in the order its first name has among the names, and each name with the entry of its declaration by that order.
#[derive(Default)]
#[curios_archive::archived]
struct ModuleMints {
    declarations: Vec<Mints>,
    from: Vec<(Global, u32)>,
}

impl ModuleMints {
    /// The blob these entries are stored as: their archive, and the digest of it.
    fn blob(&self) -> Result<Blob, String> {
        curios_archive::to_bytes(self).map(|bytes| Blob::of(bytes.to_vec()))
    }
}

/// What a lowering minted, restored out of what a unit stores of it: what the entry minted, and the declarations of each module a blob of its own, the names of one declaration sharing its entry again.
impl Records for Minted {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut minted = Self {
            from: Sorted::new(),
            entry: curios_archive::from_bytes::<Mints>(table)?,
        };
        for blob in entries {
            let ModuleMints { declarations, from } =
                curios_archive::from_bytes::<ModuleMints>(blob.bytes.as_slice())?;
            let declarations = declarations.into_iter().map(Rc::new).collect::<Vec<_>>();
            for (name, ordinal) in from {
                let mints = declarations
                    .get(ordinal as usize)
                    .ok_or("a name of a declaration no table holds")?;
                minted.from.insert(name, Rc::clone(mints));
            }
        }

        Ok(minted)
    }
}

impl Minted {
    /// What the declarations of each module minted, as a cabinet keeps it, by the modules.
    fn modules(&self) -> impl Iterator<Item = ModuleMints> {
        let mut modules = BTreeMap::<Qualifier, ModuleMints>::new();
        let mut ordinals = HashMap::new();
        for (name, mints) in self.from.iter() {
            let module = modules.entry(mints.island).or_default();
            let ordinal = *ordinals.entry(Rc::as_ptr(mints)).or_insert_with(|| {
                module.declarations.push((**mints).clone());
                u32::try_from(module.declarations.len() - 1)
                    .expect("a module's declarations are counted in a u32")
            });
            module.from.push((*name, ordinal));
        }

        modules.into_values()
    }

    /// The bytes of this table's own part, beside the blob of each module's declarations: what the entry minted.
    pub fn table(&self) -> Result<Vec<u8>, String> {
        curios_archive::to_bytes(&self.entry).map(|bytes| bytes.to_vec())
    }

    /// The digest of each module's declarations as a unit names them, in the order of the modules.
    pub fn digests(&self) -> Result<Vec<Digest>, String> {
        self.modules()
            .map(|module| module.blob().map(|blob| blob.digest))
            .collect()
    }

    /// The modules' declarations `wanted` asks for, as the blobs a cabinet keeps them as, made now.
    pub fn blobs(&self, wanted: &dyn Fn(&Digest) -> bool) -> Result<Vec<Blob>, String> {
        let mut blobs = Vec::new();
        for module in self.modules() {
            let blob = module.blob()?;
            if wanted(&blob.digest) {
                blobs.push(blob);
            }
        }

        Ok(blobs)
    }

    /// The module each declaration is written in, gathered by name: what a later unit asks of it, with nothing else of it read.
    pub fn islands(&self) -> Islands {
        let mut elsewhere = Sorted::new();
        for (name, mints) in self.from.iter() {
            if mints.island != island_as_named(name) {
                elsewhere.insert(*name, mints.island);
            }
        }

        Islands { elsewhere }
    }
}

/// The module each name a unit declares is declared in ([`Mints::island`]), gathered from what its lowering minted ([`Minted::islands`]) where the unit is made: what a unit compiled after it and a reader of one of its definitions ask, and the one part of what a lowering mints that is stored with the unit.
///
/// **A name is held where its declaration is written elsewhere than the name stands**: a constructor and a concept's method, whose names stand in their declaration's own namespace. Every other name is declared where it stands ([`island_as_named`]), as each name of a unit no lowering wrote is.
#[derive(Debug, Clone, Default, PartialEq)]
#[curios_archive::archived]
pub struct Islands {
    #[archived_with(InKeyOrder)]
    elsewhere: Sorted<Global, Qualifier>,
}

impl Islands {
    /// The module `name` is declared in.
    pub fn of(&self, name: &Global) -> Qualifier {
        self.elsewhere
            .get(name)
            .copied()
            .unwrap_or_else(|| island_as_named(name))
    }
}
