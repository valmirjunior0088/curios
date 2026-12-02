//! Name types for the `core` stage.
//!
//! A name here distinguishes one binding from another and renders for a human. It is not a place to store facts: nothing branches on a name's characters, its prefix, or its collation order. Where a consumer needs structure — which module a definition belongs to, which inductive a constructor came from — that structure is carried as a value by the site that knew it, never recovered by taking a name apart.
//!
//! The rule holds because the *capability* is absent, not because every site remembers it. A spelling carrying structured facts is an undocumented wire format between stages, each fact recovered by a hand-rolled parser whose correctness rests on an invariant stated nowhere near the parse; `README.md` records what that cost. The types below unmerge the facts: [`Free`] discriminates global from local, [`Global`] discriminates an authored path from an anonymous witness, and [`Mint`] separates a binder's identity from its display hint. No path leads from a `Free` to a `&str` except through the printer, so reintroducing behavior-from-spelling means adding a method to a name type — which cannot happen by accident and appears in review as what it is. That is the property to preserve when extending this vocabulary.
//!
//! **A minted identity is private to the declaration that minted it.** A local's index and a metavariable's id are positions in counters that start at zero for each source declaration ([`Minted`]); and the place a witness whose signature spells no key is lowered under counts within the module that declares it ([`WitnessId`]). So none may outlive the compilation that assigned it: a scope remembers a binder's hint and never its identity (`Label`), a stored term carries no local and no metavariable (`validate_stored_identities`), and the certifier refuses a module mentioning a local it was not handed (`free_locals_of`). What crosses from one compilation to another is a [`Global`], whose meaning is its path.

#[cfg(test)]
mod tests;

use {
    crate::{
        Binds, Extent, Lint, UniverseSeed, Unread, Unresolved, WitnessId, WitnessKey,
        WrittenBinder, WrittenSort,
    },
    curios_common::{
        Blob, Digest, Filed, InKeyOrder, InfixOp, Plicity, Qualifier, Records, Sorted, Symbol, name,
    },
    std::{
        borrow::Borrow,
        cmp::Ordering,
        collections::{BTreeMap, HashMap},
        fmt, hash,
        rc::Rc,
    },
};

name!(Atom; archive);

/// A local binder's identity: a dense index, plus the hint it renders under — what its author called it, and none where the compiler introduced the binder or its author left it unnamed.
///
/// The index alone is the identity. The hint is display metadata, excluded from equality, ordering, and hashing exactly as a [`Term`](crate::Term)'s span and a [`Scope`](crate::Scope)'s binder names already are — so a hint can neither make two binders collide nor split one binder in two. Carrying it on the identity rather than only at the binding site means a diagnostic can name a variable wherever the occurrence turns up, instead of recovering the written name by cutting a minted spelling apart.
#[derive(Debug, Clone, Copy)]
#[curios_archive::archived]
pub struct Mint {
    index: u64,
    hint: Option<Symbol>,
    /// Where the binder sits among its declaration's written binders, when the lowering wrote it — diagnostic metadata excluded from identity as the hint is, which the scope closing over the binder remembers so a lint can be credited with a proof's reads.
    written: Option<u32>,
}

impl Mint {
    pub(crate) fn new(index: u64, hint: Option<&str>) -> Self {
        Self {
            index,
            hint: hint.map(Symbol::new),
            written: None,
        }
    }

    /// What this binder was called where it was written, if anything — a rendering aid with no bearing on identity.
    ///
    /// Crate-private, so no path leads from a `Free` to a spelling outside the stage that renders it. The variant itself stays public — downstream code holds and compares binders — but it cannot look inside one. The index is read only to compare it ([`Mint::index`]). An order among terms reads it so too, by which of two identities was minted first, and never by its value, which counts every binder minted before it: a structural hash reads the value, and serves hash tables alone.
    pub(crate) fn hint(&self) -> Option<&'static str> {
        self.hint.map(|hint| hint.as_str())
    }

    /// The hint as the interned symbol it is kept as, for a scope that remembers it without re-interning its spelling.
    pub(crate) fn hint_symbol(&self) -> Option<Symbol> {
        self.hint
    }

    /// Where the binder sits among its declaration's written binders, when the lowering wrote it.
    pub(crate) fn written(&self) -> Option<u32> {
        self.written
    }
}

impl PartialEq for Mint {
    fn eq(&self, other: &Self) -> bool {
        self.index == other.index
    }
}

impl Eq for Mint {}

impl PartialOrd for Mint {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Mint {
    fn cmp(&self, other: &Self) -> Ordering {
        self.index.cmp(&other.index)
    }
}

impl hash::Hash for Mint {
    fn hash<H: hash::Hasher>(&self, state: &mut H) {
        self.index.hash(state);
    }
}

/// A top-level definition's identity: an authored path, or a compiler-generated definition that has no source name at all.
///
/// The two cases are a sum rather than a qualifier with an optional disambiguator, because a witness's declaring module is not its name. Folding both into one field would make [`Qualifier`] mean "module plus the item's own name" for one case and "the declaring module alone" for the other — one field with two readings, which is the defect this vocabulary exists to remove.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(derive(PartialEq, Eq, PartialOrd, Ord, Hash))]
pub enum Global {
    /// A name a programmer wrote, at its resolved module path.
    Authored(Qualifier),
    /// A `satisfy` declaration. Witnesses are anonymous by design, so this is an identity rather than a manufactured name; the declaring module a diagnostic reports comes from `Definition::island`.
    ///
    /// The identity is the declaring module with what the declaration witnesses there, its concept and the key its signature is spelled at — see [`WitnessId`].
    Witness(WitnessId),
}

impl Global {
    /// This name as the compiler holds it, in full: what a dump, a certifier refusal and an erased program's debug name print, being read about the compiler. A report names a declaration through its reader's spelling (`curios-surface`'s `Spelling`), which is why a `Global` has no `Display` and this is asked for by name.
    pub fn faithful(&self) -> Faithful<'_, Self> {
        Faithful(self)
    }

    /// The concept and the key this name states, where it is a witness's that spells them ([`WitnessId::spelled`]).
    pub fn witness_key(&self) -> Option<(Global, WitnessKey)> {
        match self {
            Global::Witness(id) => id.spelled(),
            Global::Authored(_) => None,
        }
    }

    /// The module path a programmer wrote this name at, if they wrote one.
    pub fn qualifier(&self) -> Option<&Qualifier> {
        match self {
            Global::Authored(qualifier) => Some(qualifier),
            Global::Witness(_) => None,
        }
    }

    /// The written path as a test's report line, the runner's records and `wonder --tests` all spell it — empty for a witness, which is anonymous by design.
    ///
    /// Shared rather than restated, because the tail baked into the test program, the records the CLI filters on and the paths `wonder --tests` prints are one identity read three times: `documentation/usage.md` states that a path means the same thing whichever subcommand asks, and this is what makes that true rather than merely intended.
    pub fn path(&self) -> String {
        self.qualifier().map(Qualifier::join).unwrap_or_default()
    }
}

/// Who an inserted metavariable's call site was applying — the identity a report names, rather than the text it renders to.
///
/// **Three facts, three variants.** Written into one `String` slot — a function's flattened path, a witness's, an operator's bare symbol — they would be told apart on the error path by trying `InfixOp::from_symbol` and scanning every registered witness for a matching *rendered* name: behavior recovered from spelling, which this module exists to prevent. And a callee captured as text would never meet the shorten map or the import spellings, so a report could name `/sys/Nat/to_byte` — a path no program is permitted to write.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum CalleeId {
    /// A function or constructor the program names — a declaration, or a local binder holding one. A local carries no path to shorten, so only a declaration meets the spelling tables.
    Function(Mention),
    /// A constructor, carried as the declaration it belongs to together with its own tag, because that pair is how a program writes one: a bare tag is not a name in scope, and the declaration alone does not say which constructor.
    Constructor { owner: Global, tag: String },
    /// A witness, which is anonymous by design: carried as its own identity, and named by concept and key when a report renders it.
    Witness(Global),
    /// A concept's method named by its path, carried as its concept with the field's label, because that pair is how a program writes one: the method is the concept's field, and no declaration is named by its path.
    Method { concept: Global, field: String },
    /// An infix operator, which has no path to render at all.
    Operator(InfixOp),
    /// A head with no name to report: a projection out of a recursive group, or a computed function. Reported as `<function>`.
    Anonymous,
    /// A structure, where a literal of it left a hidden field to be filled: the slot is a field and is written in braces, which a report must say where a function's would say an argument.
    Structure(Global),
}

/// A slot of a callee a term fills, written or inserted: the callee as its identity, the parameter's name where the slot has one — a `use` slot has none — the mark the slot takes, and its position among the slots of that mark, from zero. What a report names a slot by, spelled where its reader stands: `checked as \`s\`, the 2nd argument of \`pair\``, `the implicit argument \`F\` of \`ap\``.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct ArgumentSite {
    pub callee: CalleeId,
    pub parameter: Option<Symbol>,
    pub plicity: Plicity,
    pub position: usize,
}

/// What the lowering of one source declaration minted in each space elaboration goes on minting in: counts within the declaration, which the elaborator's counters start above so nothing it mints is an identity a lowered term already holds, and a seed per universe level, which the solver starts from.
#[derive(Debug, Clone, Default, PartialEq)]
#[curios_archive::archived]
pub struct Mints {
    /// Binder identities. A lowered scope is closed before the elaborator sees it, so the ones that survive into a lowered term are the unbound names — each lowered to a free local that elaboration must report rather than find bound.
    pub binders: u64,
    /// Why each of those names resolved to nothing, by the binder it lowered to: what elaboration reports where it meets the binder ([`Unresolved`]). Held here, with the counter the binder was minted from, because a binder's index means something within its declaration alone: a table of the unit's would have two declarations answer for one another's names. Empty for every declaration of a unit that compiles.
    pub unbound: BTreeMap<Free, Unresolved>,
    /// Term metavariables, one per hole the lowering left for elaboration to solve.
    pub metavariables: u64,
    /// One seed per universe level the lowering minted, by its id: the role the solver reads the level's provenance off, and where it was written. Every copy of one written `Type` shares a level, so there are as many seeds as written types, not as occurrences.
    pub universes: Vec<UniverseSeed>,
    /// Where each `Sort` the declaration writes stands, by the id of the quality metavariable the lowering gave it: a quality its elaboration closes as a parameter of the declaration, where nothing of the declaration decides it. Every copy of one written `Sort` shares a quality, as a written `Type` shares a level.
    pub qualities: Vec<Option<WrittenSort>>,
    /// Every written site of the declaration no written name reads, each by the definition it is written in ([`Unread`]): what elaboration decides the binder lints from where it files the declaration's record, beside what the proofs it wrote read. Held here, as `unbound` is, because a written binder's place means something within its declaration alone.
    pub unread: Vec<Unread>,
    /// Where each written binder of the declaration stands, read or not, and what it binds ([`Binds`]): what a place answers it is bound at, and answers it as. Held here, as `unread` is, because a written binder's place means something within its declaration alone.
    pub written: Vec<(WrittenBinder, Extent, Binds)>,
    /// Each written binder of the declaration that states no type where its form takes one: a lambda's parameter or a `let`'s binder written as a name with no annotation. What a type hint stands beside, where a reader could write the type the binder was opened at. Held here, as `written` is.
    pub untyped: Vec<WrittenBinder>,
    /// Every use of a written binder that hides what the module's scope binds under its name ([`Hiding`]): what a mismatch at the use names beside its report. Held here, as `written` is.
    pub hides: Vec<Hiding>,
    /// Where each bare name of the declaration is written that the module's scope resolved, whatever binds it there: what a place's answer at the name states the `use` line of, where one brought the binding ([`Imports::bringing`]). Held here, as `hides` is: the name's place and never the line's, so a declaration kept while a line above it is edited holds what a whole lowering of it holds, and every bare name the scope answered, so a lowering is a function of its text and the names it resolved.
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
    /// These mints with every written site of a definition `names` maps re-keyed to the name it maps it to: a witness's, whose name is given anew by every lowering.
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
/// **Within the declaration, never across declarations.** Every counter starts at zero for each source declaration, and the items one declaration lowers to — a type former with its constructors, a concept with its method wrappers — share its identities, a written type copied into several of them being one level. So what a declaration's lowered form holds depends on nothing written before it, and neither does what its elaboration mints above it: an edit to one declaration renumbers no other. No stored term carries a local, a metavariable or a universe metavariable (`validate_stored_identities`, `validate_universes`), so nothing another declaration or a predecessor minted can meet a declaration's walk.
///
/// **Beside the module, never on it.** A seed is read once, where elaboration seeds its solver, and means nothing to any stage after it; carried on the [`Definitions`](crate::Definitions) every stage shares, it would be a field each later one had to prove empty, and one the certifier could reach.
///
/// **By name, persistent**, so what a unit lowered over a baseline minted is the baseline's with the names of what it lowered again placed again; the names of one declaration share its entry.
#[derive(Debug, Clone, Default, PartialEq)]
#[curios_archive::archived]
pub struct Minted {
    /// What the declaration each top-level name was lowered from minted.
    #[archived_with(ByDeclaration)]
    pub from: Sorted<Global, Rc<Mints>>,
    /// What the entry minted, the term a program closes with.
    pub entry: Mints,
}

impl Minted {
    /// What the declaration `name` was lowered from minted. A name no lowering recorded — a module built by hand — minted nothing.
    pub fn of(&self, name: &Global) -> &Mints {
        static NOTHING: Mints = Mints {
            binders: 0,
            unbound: BTreeMap::new(),
            metavariables: 0,
            universes: Vec::new(),
            qualities: Vec::new(),
            unread: Vec::new(),
            written: Vec::new(),
            untyped: Vec::new(),
            hides: Vec::new(),
            bare: Vec::new(),
            named: Vec::new(),
            modules: Vec::new(),
            words: Vec::new(),
            lints: Vec::new(),
        };

        self.from.get(name).map_or(&NOTHING, Rc::as_ref)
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

/// [`Minted`]'s table as it is stored: each declaration's entry once, in the order its first name has among the names, and each name with the entry of its declaration by that order.
#[curios_archive::archived]
pub struct StoredMints {
    declarations: Vec<Mints>,
    from: Vec<(Global, u32)>,
}

/// How [`Minted`]'s table is archived: as a [`StoredMints`], one entry for each declaration however many names share it, restored shared again.
pub struct ByDeclarationProxy;

/// The field adapter: `#[archived_with(ByDeclaration)]`.
pub type ByDeclaration = curios_archive::Via<ByDeclarationProxy>;

impl curios_archive::Proxy<Sorted<Global, Rc<Mints>>> for ByDeclarationProxy {
    type Archivable = StoredMints;

    fn to_archivable(from: &Sorted<Global, Rc<Mints>>) -> impl Borrow<StoredMints> {
        let mut stored = StoredMints {
            declarations: Vec::new(),
            from: Vec::with_capacity(from.len()),
        };
        let mut ordinals = HashMap::new();
        for (name, mints) in from.iter() {
            let ordinal = *ordinals.entry(Rc::as_ptr(mints)).or_insert_with(|| {
                stored.declarations.push((**mints).clone());
                u32::try_from(stored.declarations.len() - 1)
                    .expect("a unit's declarations are counted in a u32")
            });
            stored.from.push((*name, ordinal));
        }

        stored
    }

    fn from_archivable(stored: StoredMints) -> Result<Sorted<Global, Rc<Mints>>, String> {
        let declarations = stored
            .declarations
            .into_iter()
            .map(Rc::new)
            .collect::<Vec<_>>();
        let mut from = Sorted::new();
        for (name, ordinal) in stored.from {
            let mints = declarations
                .get(ordinal as usize)
                .ok_or("a name of a declaration no table holds")?;
            from.insert(name, Rc::clone(mints));
        }

        Ok(from)
    }
}

/// A free variable's identity: a binder some scope opened. A declaration is no variable — a term names one by its instance ([`Instance`](crate::Instance)) or, before elaboration, as it is written ([`Transient::Name`](crate::Transient::Name)) — so a name a term mentions is a [`Mention`], of which a free variable is one kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(derive(PartialEq, Eq, PartialOrd, Ord, Hash))]
pub struct Free(Mint);

impl Free {
    /// A local binder with identity `index`, rendering as `hint`.
    ///
    /// An index means something within the declaration that minted it and nowhere else: the lowering and the elaborator share one space per declaration, the elaborator's counter starting above the lowering's count ([`Mints::binders`]). Of the terms that are stored, the types a declaration's record keeps of its written places and its written binders alone carry one. There it is the local's place in the order the type's locals first appear in it, which tells two of one hint apart within that type and means nothing outside it.
    pub fn local(index: u64, hint: Option<&str>) -> Self {
        Free(Mint::new(index, hint))
    }

    /// [`Free::local`] for a binder written in source, at `written` among its declaration's written binders. A local opened from its scope is no such binder: the place stays with the scope, for whoever opens it to read.
    pub fn local_written(index: u64, hint: Option<&str>, written: u32) -> Self {
        Free(Mint {
            written: Some(written),
            ..Mint::new(index, hint)
        })
    }

    /// [`Free::local`] for a caller that already holds the hint as a symbol — a printer reopening a scope under the hint it remembers.
    pub fn local_hinted(index: u64, hint: Option<Symbol>) -> Self {
        Free(Mint {
            index,
            hint,
            written: None,
        })
    }

    /// This local under the identity `index`, its hint and its written place kept.
    pub fn numbered(&self, index: u64) -> Self {
        Free(Mint { index, ..self.0 })
    }

    /// The raw counter behind the binder's identity.
    ///
    /// What a checker minting binders of its own must stay clear of: the certifier raises its counter above every local it is handed (`Certifier::assume`), and refuses a module or entry mentioning one it was not.
    pub fn index(&self) -> u64 {
        self.0.index
    }

    /// Whether source can spell this binder: whether it has a written hint. A hintless local is compiler-minted — an anonymous or invented binder no written expression can reference — so a diagnostic spells it `_` rather than offering it as something to paste.
    pub fn nameable(&self) -> bool {
        self.0.hint().is_some()
    }

    /// What a diagnostic should call this, if there is anything better than its rendered form: its minting hint.
    pub fn hint(&self) -> Option<&str> {
        self.0.hint()
    }

    /// [`Free::hint`] as the interned symbol it is kept as.
    pub fn hint_symbol(&self) -> Option<Symbol> {
        self.0.hint_symbol()
    }

    /// Where this binder sits among its declaration's written binders, when the lowering wrote it.
    pub(crate) fn written(&self) -> Option<u32> {
        self.0.written()
    }

    /// This binder as the compiler holds it — see [`Global::faithful`]: its hint and index.
    pub fn faithful(&self) -> Faithful<'_, Self> {
        Faithful(self)
    }
}

/// A name a term mentions: a declaration it names, or a free variable.
///
/// Ordered declarations first, then the locals by mint, so a set of them reads its locals from the least without passing the declarations.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(derive(PartialEq, Eq, PartialOrd, Ord, Hash))]
pub enum Mention {
    Declaration(Global),
    Local(Free),
}

impl From<Free> for Mention {
    fn from(local: Free) -> Self {
        Mention::Local(local)
    }
}

impl From<Global> for Mention {
    fn from(declaration: Global) -> Self {
        Mention::Declaration(declaration)
    }
}

impl From<&Free> for Mention {
    fn from(local: &Free) -> Self {
        Mention::Local(*local)
    }
}

impl From<&Global> for Mention {
    fn from(declaration: &Global) -> Self {
        Mention::Declaration(*declaration)
    }
}

impl From<&Mention> for Mention {
    fn from(mention: &Mention) -> Self {
        *mention
    }
}

impl Mention {
    /// The declaration this names, if it names one.
    pub fn as_declaration(&self) -> Option<&Global> {
        match self {
            Mention::Declaration(declaration) => Some(declaration),
            Mention::Local(_) => None,
        }
    }

    /// The free variable this is, if it is one.
    pub fn as_local(&self) -> Option<&Free> {
        match self {
            Mention::Local(local) => Some(local),
            Mention::Declaration(_) => None,
        }
    }
}

/// A name spelled as the compiler holds it — see [`Global::faithful`].
#[derive(Debug, Clone, Copy)]
pub struct Faithful<'a, T>(&'a T);

/// The archived form keeps the live identity law: the hint is not read.
///
/// A key set that could occur has at most one entry per index — two mints with the same index are one value — so this also agrees with the structural order on every map that survives a round trip.
///
/// Both halves are written by hand for that reason, and **a third comparison surface on [`Mint`] must be written by hand too — a derive there is the bug this note exists to prevent.** A derived comparison reads the hint, so the live and archived orderings would disagree only on maps that round-trip, with nothing to surface the divergence.
mod archived_mint {
    use {
        super::ArchivedMint,
        std::{cmp::Ordering, hash},
    };

    impl PartialEq for ArchivedMint {
        fn eq(&self, other: &Self) -> bool {
            self.index == other.index
        }
    }

    impl Eq for ArchivedMint {}

    impl PartialOrd for ArchivedMint {
        fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
            Some(self.cmp(other))
        }
    }

    impl Ord for ArchivedMint {
        fn cmp(&self, other: &Self) -> Ordering {
            self.index.cmp(&other.index)
        }
    }

    impl hash::Hash for ArchivedMint {
        fn hash<H: hash::Hasher>(&self, state: &mut H) {
            self.index.hash(state);
        }
    }
}

impl fmt::Display for Mint {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.hint {
            Some(hint) => write!(formatter, "{hint}#{}", self.index),
            None => write!(formatter, "#{}", self.index),
        }
    }
}

impl fmt::Display for Faithful<'_, Global> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            Global::Authored(qualifier) => formatter.write_str(&qualifier.join()),
            Global::Witness(id) => write!(formatter, "{id}"),
        }
    }
}

impl fmt::Display for Faithful<'_, Free> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", self.0.0)
    }
}

/// One thing a `use` brought into a lexical scope, as it was written. Core holds only canonical names; the spelling is the text stage's, and it is what a goal report's candidate must be displayed under to be pasteable.
///
/// **A module is recorded as the module, never as its members.** `use /std/{Eq}` puts every public binding of `/std/Eq` in scope, spelled through the label, and which bindings those are is the module's to say, once (`Imports::members`): an entry for each of them here would restate one module's interface in every scope that imports it, and a declaration added to the module would change what every one of those scopes stores.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Import {
    /// A binding, under the path the reader wrote it as: `/std/Eq/cong` as `cong` after a glob or a selector.
    Binding { global: Global, spelling: String },
    /// A module, under the label it came in as: `/std/Eq` as `Eq` after `use /std/{Eq}`.
    Module { module: Qualifier, label: String },
}

/// One binding in scope, with the spelling it resolves under there: an imported binding as it was written, or a member of an imported module through the module's label.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Imported<'a> {
    pub global: Global,
    /// The label of the module the binding is reached through, where it is.
    pub through: Option<&'a str>,
    pub written: &'a str,
}

impl Imported<'_> {
    /// The path a reader writes the binding as: `cong`, or `Eq/cong` through the module's label.
    pub fn spelling(&self) -> String {
        match self.through {
            Some(label) => [label, "/", self.written].concat(),
            None => self.written.to_string(),
        }
    }
}

/// What a unit's `use` declarations brought into scope, and where. `use` is point-of-use: it binds from its own position to the end of the module body it is written in, and a nested module body starts with nothing. So each definition records the imports in scope where it was written, and the entrypoint tail records its own — what a goal inside either may be offered, spelled as it resolves there.
///
/// **By module body, persistent**: a body's imports are its own, so what a unit lowered over a baseline brought into scope is the baseline's with the bodies it lowered again placed again.
///
/// **Each body's imports and each module's offer a blob of its own** ([`ImportsEntry`]), stored apart and handed back where the scopes are restored ([`Records`]): what is archived with the unit is where each definition was written.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Imports {
    /// Each module body's imports, in the order its `use` declarations bring them in, by the body. A body that imports nothing holds none.
    #[archived_skip]
    bodies: Sorted<Qualifier, Rc<Filed<Vec<Import>>>>,
    /// Per definition, where it was written.
    #[archived_with(InKeyOrder)]
    by_item: Sorted<Global, InScope>,
    /// Where the entrypoint tail was written: the end of the root body.
    tail: InScope,
    /// The public bindings of each module an entry imports: each label with what it resolves to, by label.
    #[archived_skip]
    members: Sorted<Qualifier, Rc<Filed<Offer>>>,
    /// What each module body's `use` and `mod` lines name, where they write it ([`LineName`]), by the body: a blob of its own, apart from the body's imports, so a line's place moving moves nothing a scope reads. A body whose lines name nothing holds none.
    #[archived_skip]
    lines: Sorted<Qualifier, Rc<Filed<Vec<LineName>>>>,
}

/// A name a `use` or a `mod` line of a module body writes, where it stands in the line's text ([`Imports::lines`]): what it names, and what it is to the line ([`LineRole`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct LineName {
    pub at: Extent,
    pub names: LineNamed,
    pub role: LineRole,
}

/// What a name a line writes is to the line ([`LineName`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum LineRole {
    /// A segment of the path a `use` line walks to what it selects.
    Reaches,
    /// What a `use` line selects, or the module a glob's path names: the body's imports the selection made ([`Imports::body`]), from `from` up to `to`, the first it did not make, which bring the names it puts in scope.
    Brings { from: u32, to: u32 },
    /// The module a `mod` line declares.
    Declares,
}

/// What a name a line writes names ([`LineName`]): a declaration — a binding a selector imports, or the family or the concept whose namespace a segment reaches — or a module.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum LineNamed {
    Declaration(Global),
    Module(Qualifier),
}

/// What an imported module offers: each public label with what it resolves to, by label.
pub type Offer = Vec<(String, Global)>;

/// An entry of a unit's import scopes as a cabinet keeps it, a blob of its own bytes: a module body's imports, or what an imported module offers.
#[curios_archive::archived]
pub enum ImportsEntry {
    Body(Qualifier, Vec<Import>),
    Members(Qualifier, Offer),
    Lines(Qualifier, Vec<LineName>),
}

impl ImportsEntry {
    /// The blob this entry is stored as: its archive, and the digest of it.
    fn blob(&self) -> Result<Blob, String> {
        curios_archive::to_bytes(self).map(|bytes| Blob::of(bytes.to_vec()))
    }
}

/// Import scopes restored out of what a unit stores of them: where each definition was written, archived with the unit, and each body's imports and each module's offer a blob of its own, restored beside the digest it was found by.
impl Records for Imports {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut imports = curios_archive::from_bytes::<Imports>(table)?;
        for blob in entries {
            match curios_archive::from_bytes::<ImportsEntry>(blob.bytes.as_slice())? {
                ImportsEntry::Body(body, held) => {
                    imports
                        .bodies
                        .insert(body, Rc::new(Filed::stored(held, blob.digest)));
                }
                ImportsEntry::Members(module, offered) => {
                    imports
                        .members
                        .insert(module, Rc::new(Filed::stored(offered, blob.digest)));
                }
                ImportsEntry::Lines(body, lines) => {
                    imports
                        .lines
                        .insert(body, Rc::new(Filed::stored(lines, blob.digest)));
                }
            }
        }

        Ok(imports)
    }
}

/// Where a definition was written, as far as what is in scope there goes: its module body, and how many of the body's imports stand before it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct InScope {
    pub body: Qualifier,
    pub count: u32,
}

impl Imports {
    /// The imports in scope at `owner`'s definition, or at the entrypoint tail for a goal no definition owns, in the order they were written. A definition the lowering never snapshotted — one it synthesized, which no written goal can sit in — falls back to the tail's view.
    fn at(&self, owner: Option<&Global>) -> &[Import] {
        let in_scope = owner
            .and_then(|owner| self.by_item.get(owner))
            .unwrap_or(&self.tail);
        let body = self
            .bodies
            .get(&in_scope.body)
            .map_or(&[][..], |body| body.as_slice());

        &body[..body.len().min(in_scope.count as usize)]
    }

    /// The bindings in scope at `owner`'s definition, or at the entrypoint tail for a goal no definition owns, each under every spelling a `use` gave it there and in the order the `use`s were written: a module's members where the module was imported, by label. One binding may be listed under several spellings, all of which resolve; a reader is shown the shortest, which the text stage picks (`curios-module`'s `spell`).
    pub fn in_scope_at(&self, owner: Option<&Global>) -> impl Iterator<Item = Imported<'_>> {
        self.at(owner)
            .iter()
            .flat_map(|import| self.brought(import))
    }

    /// The modules in scope at `owner`'s definition, or at the entrypoint tail: each with the label a `use` brought it in under, which a path through it begins with.
    pub fn modules_at(&self, owner: Option<&Global>) -> impl Iterator<Item = (&Qualifier, &str)> {
        self.at(owner).iter().filter_map(|import| match import {
            Import::Module { module, label } => Some((module, label.as_str())),
            Import::Binding { .. } => None,
        })
    }

    /// Every import some body of the unit holds, body by body.
    pub fn entries(&self) -> impl Iterator<Item = &Import> {
        self.bodies.iter().flat_map(|(_, body)| body.iter())
    }

    /// Every module body that holds an import.
    pub fn bodies(&self) -> impl Iterator<Item = &Qualifier> {
        self.bodies.iter().map(|(body, _)| body)
    }

    /// The digest of each body's imports and of each module's offer, in the order a unit names them: each body's by the body, then each module's by the module. The one each was restored with or first filed under, and its blob's otherwise.
    pub fn digests(&self) -> Result<Vec<Digest>, String> {
        let bodies = self.bodies.iter().map(|(body, held)| {
            held.digest(|imports| {
                ImportsEntry::Body(*body, imports.clone())
                    .blob()
                    .map(|blob| blob.digest)
            })
        });
        let members = self.members.iter().map(|(module, held)| {
            held.digest(|offered| {
                ImportsEntry::Members(*module, offered.clone())
                    .blob()
                    .map(|blob| blob.digest)
            })
        });
        let lines = self.lines.iter().map(|(body, held)| {
            held.digest(|lines| {
                ImportsEntry::Lines(*body, lines.clone())
                    .blob()
                    .map(|blob| blob.digest)
            })
        });

        bodies.chain(members).chain(lines).collect()
    }

    /// The entries `wanted` asks for, as the blobs a cabinet keeps them as, each archived now.
    pub fn blobs(&self, wanted: &dyn Fn(&Digest) -> bool) -> Result<Vec<Blob>, String> {
        let digests = self.digests()?;
        let entries = self
            .bodies
            .iter()
            .map(|(body, held)| ImportsEntry::Body(*body, Vec::clone(held)))
            .chain(
                self.members
                    .iter()
                    .map(|(module, held)| ImportsEntry::Members(*module, Vec::clone(held))),
            )
            .chain(
                self.lines
                    .iter()
                    .map(|(body, held)| ImportsEntry::Lines(*body, Vec::clone(held))),
            );

        digests
            .iter()
            .zip(entries)
            .filter(|(digest, _)| wanted(digest))
            .map(|(_, entry)| entry.blob())
            .collect()
    }

    /// The imports the module body `body` holds, in the order they were written.
    pub fn body(&self, body: &Qualifier) -> &[Import] {
        self.bodies
            .get(body)
            .map_or(&[][..], |body| body.as_slice())
    }

    /// What the `use` and `mod` lines of the module body `body` name, in the order they are written.
    pub fn lines(&self, body: &Qualifier) -> &[LineName] {
        self.lines
            .get(body)
            .map_or(&[][..], |lines| lines.as_slice())
    }

    /// The name of the `use` line that brought the binding `label` into scope at `owner`'s definition, or at the entrypoint tail: the selection, or the glob's module, whose imports hold the binding a bare `label` resolves to there ([`LineRole::Brings`]). `None` where no `use` line of the body brought one.
    pub fn bringing(&self, owner: Option<&Global>, label: &str) -> Option<&LineName> {
        let body = owner
            .and_then(|owner| self.by_item.get(owner))
            .unwrap_or(&self.tail)
            .body;
        let index = self.at(owner).iter().position(
            |import| matches!(import, Import::Binding { spelling, .. } if spelling == label),
        )?;
        let index = u32::try_from(index).ok()?;

        self.lines(&body).iter().find(
            |line| matches!(line.role, LineRole::Brings { from, to } if from <= index && index < to),
        )
    }

    /// The greatest body whose lines name something, in the modules' order.
    pub fn last_lined(&self) -> Option<&Qualifier> {
        self.lines.last().map(|(body, _)| body)
    }

    /// The greatest body below `body` whose lines name something, in the modules' order.
    pub fn lined_before(&self, body: &Qualifier) -> Option<&Qualifier> {
        self.lines.before(body).map(|(body, _)| body)
    }

    /// Every name some body's lines write, body by body.
    pub fn every_line(&self) -> impl Iterator<Item = &LineName> {
        self.lines.iter().flat_map(|(_, lines)| lines.iter())
    }

    /// Record that the `use` and `mod` lines of the module body `body` name `lines`, in place of what they named.
    pub fn hold_lines(&mut self, body: Qualifier, lines: Vec<LineName>) {
        match lines.is_empty() {
            true => {
                self.lines.remove(&body);
            }
            false => self.lines.insert(body, Rc::new(Filed::new(lines))),
        }
    }

    /// Forget what `module` offers, no body importing it any longer.
    pub fn withdraw(&mut self, module: &Qualifier) {
        self.members.remove(module);
    }

    /// Every binding some scope of the unit has imported, under each spelling it was imported by.
    pub fn everywhere(&self) -> impl Iterator<Item = Imported<'_>> {
        self.entries().flat_map(|import| self.brought(import))
    }

    /// Record that the module body `body` holds `imports`, in the order they were written, in place of what it held.
    pub fn hold(&mut self, body: Qualifier, imports: Vec<Import>) {
        match imports.is_empty() {
            true => {
                self.bodies.remove(&body);
            }
            false => self.bodies.insert(body, Rc::new(Filed::new(imports))),
        }
    }

    /// Record that the definition `owner` was written at `in_scope`.
    pub fn scope(&mut self, owner: Global, in_scope: InScope) {
        self.by_item.insert(owner, in_scope);
    }

    /// Record that the entrypoint tail was written at `in_scope`.
    pub fn scope_tail(&mut self, in_scope: InScope) {
        self.tail = in_scope;
    }

    /// Where `owner` was written, where it was recorded.
    pub fn scoped(&self, owner: &Global) -> Option<InScope> {
        self.by_item.get(owner).copied()
    }

    /// Record where `owner` was written under `renamed` instead.
    pub fn rename(&mut self, owner: &Global, renamed: Global) {
        if let Some(in_scope) = self.by_item.remove(owner) {
            self.by_item.insert(renamed, in_scope);
        }
    }

    /// Forget where `owner` was written.
    pub fn forget(&mut self, owner: &Global) {
        self.by_item.remove(owner);
    }

    /// Record that `module`, an imported module, offers `members`, by label, in place of what it offered.
    pub fn offer(&mut self, module: Qualifier, members: Vec<(String, Global)>) {
        self.members.insert(module, Rc::new(Filed::new(members)));
    }

    /// The bindings `import` brings into scope: itself, or the members of the module it names.
    pub fn brought<'a>(&'a self, import: &'a Import) -> impl Iterator<Item = Imported<'a>> {
        let (binding, members) = match import {
            Import::Binding { global, spelling } => (
                Some(Imported {
                    global: *global,
                    through: None,
                    written: spelling,
                }),
                None,
            ),
            Import::Module { module, label } => (
                None,
                self.members.get(module).map(|members| (label, &***members)),
            ),
        };

        binding
            .into_iter()
            .chain(members.into_iter().flat_map(|(label, members)| {
                members.iter().map(move |(written, global)| Imported {
                    global: *global,
                    through: Some(label),
                    written,
                })
            }))
    }
}

/// How a unit's names can be written, and where: what each definition's `use` lines brought into scope, and every absolute path a unit of its scope gives each global — its declaration path and each re-export, with the subtrees whose modules may name it. The text stage makes one where a report asks, because only the text stage sees re-exports and visibility, and no unit stores one; a report reads it to spell a global the way resolution would find it from where the reader stands, by the text stage's `spell`: the reverse of resolution is written beside it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Spellings {
    pub imports: Imports,
    /// The paths each unit in scope gives a global, in dependency order, the reader's own unit last.
    pub units: Vec<UnitPaths>,
    /// The prefixes in scope the reader's unit may not name: a path under one is written nowhere in it.
    pub closed: Vec<Qualifier>,
}

/// Each global's paths in one unit — a declaration of the unit's own at its own path first, then each path a module of the unit exports it at, by path: persistent, so a unit compiled over another holds the other's with the paths of what changed replaced.
pub type Paths = Sorted<Global, Rc<Vec<WritablePath>>>;

/// The absolute paths one unit gives each global, as a reader's unit holds them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnitPaths {
    /// Each global's paths in the unit ([`Paths`]). Made once for the unit and shared by every reader, so nothing in it is a reader's.
    pub paths: Rc<Paths>,
    /// Each module the unit exports at a path other than its own: a module exported carries its public members with it, so a member is reached from the export's path down as it is from its own module's.
    pub modules: Rc<Vec<ModuleExport>>,
    /// Whether the unit is the reader's own, where a module may also reach a path relatively, through its own declarations.
    pub own: bool,
}

/// One path a unit exports a module at, other than the module's own, and who may write it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModuleExport {
    pub module: Qualifier,
    pub at: WritablePath,
}

/// One absolute path reaching a global, and who may write it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WritablePath {
    pub path: Qualifier,
    /// The subtree roots whose modules may name the path — a non-`pub` declaration's own module, a `pub` one's module's audience.
    pub audience: Vec<Qualifier>,
}
