//! Name types for the `core` stage.
//!
//! A name here distinguishes one binding from another and renders for a human. It is not a place to store facts: nothing branches on a name's characters, its prefix, or its collation order. Where a consumer needs structure — which module a definition belongs to, which inductive a constructor came from — that structure is carried as a value by the site that knew it, never recovered by taking a name apart.
//!
//! The rule holds because the *capability* is absent, not because every site remembers it. A spelling carrying structured facts is an undocumented wire format between stages, each fact recovered by a hand-rolled parser whose correctness rests on an invariant stated nowhere near the parse; `README.md` records what that cost. The types below unmerge the facts: [`Free`] discriminates global from local, [`Global`] discriminates an authored path from an anonymous witness, and [`Mint`] separates a binder's identity from its display hint. A `Free` yields no text but its display hint ([`Free::hint`]), so reintroducing behavior-from-spelling means adding a method to a name type — which cannot happen by accident and appears in review as what it is. That is the property to preserve when extending this vocabulary.
//!
//! **A minted identity is private to the declaration that minted it.** A local's index and a metavariable's id are positions in counters that start at zero for each source declaration (`curios-surface`'s `Minted`); and the place a witness whose signature spells no key is lowered under counts within the module that declares it ([`WitnessId`]). So none may outlive the compilation that assigned it: a scope remembers a binder's hint and never its identity (`Label`), and the certifier refuses a module a term of which holds a local or a metavariable (`unfinished_of`), so no stored term, which is one it accepted, carries either. What crosses from one compilation to another is a [`Global`], whose meaning is its path.

#[cfg(test)]
mod tests;

use {
    crate::{WitnessId, WitnessKey},
    curios_common::{Authored, InfixOp, Plicity, Symbol, name},
    std::{cmp::Ordering, fmt, hash},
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
}

impl Mint {
    pub(crate) fn new(index: u64, hint: Option<&str>) -> Self {
        Self {
            index,
            hint: hint.map(Symbol::new),
        }
    }

    /// What this binder was called where it was written, if anything — a rendering aid with no bearing on identity.
    ///
    /// Read outside this crate through [`Free::hint`]. The index is read only to compare it. An order among terms reads it so too, by which of two identities was minted first, and never by its value, which counts every binder minted before it: a structural hash reads the value, and serves hash tables alone.
    pub(crate) fn hint(&self) -> Option<&'static str> {
        self.hint.map(|hint| hint.as_str())
    }

    /// The hint as the interned symbol it is kept as, for a scope that remembers it without re-interning its spelling.
    pub(crate) fn hint_symbol(&self) -> Option<Symbol> {
        self.hint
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
/// The two cases are a sum rather than a path with an optional disambiguator, because a witness's declaring module is not its name. Folding both into one field would make the path mean "module plus the item's own name" for one case and "the declaring module alone" for the other — one field with two readings, which is the defect this vocabulary exists to remove.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(key)]
pub enum Global {
    /// A name a programmer wrote, in the scope it was resolved to stand in.
    Authored(Authored),
    /// A `satisfy` declaration. Witnesses are anonymous by design, so this is an identity rather than a manufactured name; the declaring module a diagnostic reports is the identity's own.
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

    /// The name a programmer wrote, if they wrote one.
    pub fn authored(&self) -> Option<&Authored> {
        match self {
            Global::Authored(name) => Some(name),
            Global::Witness(_) => None,
        }
    }

    /// The constructor or the method `label` of the family or the concept this names. `None` for a witness, which has no members.
    pub fn member(&self, label: &str) -> Option<Global> {
        Some(Global::Authored(self.authored()?.member(label)))
    }

    /// The family this names a constructor of, or the concept it names a method of ([`Authored::owner`]). `None` for a witness, which stands in none.
    pub fn owner(&self) -> Option<Global> {
        self.authored()?.owner().map(Global::Authored)
    }

    /// The written path as a test's report line, the runner's records and `wonder --tests` all spell it — empty for a witness, which is anonymous by design.
    ///
    /// Shared rather than restated, because the tail baked into the test program, the records the CLI filters on and the paths `wonder --tests` prints are one identity read three times: `documentation/usage.md` states that a path means the same thing whichever subcommand asks, and this is what makes that true rather than merely intended.
    pub fn path(&self) -> String {
        self.authored().map(Authored::join).unwrap_or_default()
    }
}

/// Who an inserted metavariable's call site was applying — the identity a report names, rather than the text it renders to.
///
/// **Three facts, three variants.** Written into one `String` slot — a function's flattened path, a witness's, an operator's bare symbol — they would be told apart on the error path by trying `InfixOp::from_symbol` and scanning every registered witness for a matching *rendered* name: behavior recovered from spelling, which this module exists to prevent. And a callee captured as text would never meet the shorten map or the import spellings, so a report could name `/sys/Byte/of_nat` — a path no program is permitted to write.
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
    /// A head with no name to report: a computed function, which a report says in words.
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

/// A free variable's identity: a binder some scope opened. A declaration is no variable — a term names one by its instance ([`Instance`](crate::Instance)) — so a name a term mentions is a [`Mention`], of which a free variable is one kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(key)]
pub struct Free(Mint);

impl Free {
    /// A local binder with identity `index`, rendering as `hint`.
    ///
    /// An index means something within the declaration that minted it and nowhere else: the lowering and the elaborator share one space per declaration, the elaborator's counter starting above the lowering's count (`curios-surface`'s `Mints::binders`). Of the terms that are stored, the types a declaration's record keeps of its written places and its written binders alone carry one. There it is the local's place in the order the type's locals first appear in it, which tells two of one hint apart within that type and means nothing outside it.
    pub fn local(index: u64, hint: Option<&str>) -> Self {
        Free(Mint::new(index, hint))
    }

    /// [`Free::local`] for a caller that already holds the hint as a symbol — a printer reopening a scope under the hint it remembers.
    pub fn local_hinted(index: u64, hint: Option<Symbol>) -> Self {
        Free(Mint { index, hint })
    }

    /// This local under the identity `index`, its hint kept.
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

    /// This binder as the compiler holds it — see [`Global::faithful`]: its hint and index.
    pub fn faithful(&self) -> Faithful<'_, Self> {
        Faithful(self)
    }
}

/// A name a term mentions: a declaration it names, or a free variable.
///
/// Ordered declarations first, then the locals by mint, so a set of them reads its locals from the least without passing the declarations.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(key)]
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
            Global::Authored(name) => formatter.write_str(&name.join()),
            Global::Witness(id) => write!(formatter, "{id}"),
        }
    }
}

impl fmt::Display for Faithful<'_, Free> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}", self.0.0)
    }
}
